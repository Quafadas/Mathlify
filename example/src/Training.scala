package mathlify.example

import mathlify.*
import mathlify.VecxtBackend.given
import vecxt.all.*

/** Trains the parameters of a formula by gradient descent. */
object Training:
  type Arrays = Map[String, NDArray[Double]]

  /** The pasted rows: the last column is y, and the others are x. */
  case class Data(rows: Vector[Vector[Double]]):
    val inputs: Int = rows.head.size - 1
    val y: Vector[Double] = rows.map(_.last)
    val arrays: Arrays = Map(
      "x" -> NDArray((0 until inputs).flatMap(j => rows.map(_(j))).toArray, Array(rows.size, inputs)), // vecxt stores a column at a time
      "y" -> NDArray(y.toArray, Array(rows.size))
    )
  end Data

  /** @param asked
    *   the indices whose size isn't given by the data, with the size used
    */
  case class Problem(data: Data, loss: Core, prediction: Core, start: Arrays, indices: Map[String, String], asked: List[(String, Int)])

  /** @param losses
    *   the loss before the first step, and after each one
    */
  case class State(problem: Problem, parameters: Arrays, gradient: Arrays, losses: Vector[Double], predictions: Vector[Double]):
    def loss: Double = losses.last
    def steps: Int = losses.size - 1
  end State

  val defaultSize = 4

  def parseData(text: String): Either[String, Data] =
    val lines = text.linesIterator.map(_.trim).zipWithIndex.filter(_._1.nonEmpty).map((line, n) => (n + 1, line.split("[,;\\s]+").toVector)).toVector
    val isHeader = lines.headOption.exists((_, cells) => cells.forall(_.toDoubleOption.isEmpty))
    val rows = if isHeader then lines.tail else lines
    val width = rows.headOption.fold(0)(_._2.size)
    if rows.isEmpty then Left("Paste some rows of numbers")
    else if width < 2 then Left("Each row needs at least two numbers: the inputs, then y")
    else
      val parsed = rows.map { (n, cells) =>
        cells.find(_.toDoubleOption.forall(v => v.isNaN || v.isInfinite)) match
          case Some(bad)                   => Left(s"Line $n: '$bad' is not a number")
          case None if cells.size != width => Left(s"Line $n has ${cells.size} numbers, but the first row has $width")
          case None                        => Right(cells.map(_.toDouble))
      }
      parsed.collectFirst { case Left(m) => m }.toLeft(Data(parsed.collect { case Right(row) => row }))
    end if
  end parseData

  def parseFormula(text: String): Either[String, Core] = AsciiMath.translate(text).flatMap(Core.elaborate(_))

  /** Each use of a variable, with its indices. */
  private def uses(expr: Core): List[(String, List[Core.Axis])] = expr match
    case Core.Lit(_)           => Nil
    case Core.Var(name)        => List(name -> Nil)
    case Core.Indexed(base, a) => List(base -> a)
    case Core.SumOver(_, body) => uses(body)
    case Core.Index(_, _)      => Nil
    case Core.Unary(_, arg)    => uses(arg)
    case Core.Binary(_, l, r)  => uses(l) ++ uses(r)

  /** The shape of every parameter. Sizes come from the data where an index is shared with it, and otherwise from `chosen`. */
  private def parameterShapes(uses: List[(String, List[Core.Axis])], data: Data, chosen: Map[String, Int]): (Map[String, List[Int]], List[(String, Int)]) =
    // An axis of a variable, and the index it is written with, have the same size
    type Place = (String, Int) | Core.Axis
    val links: List[(Place, Place)] = uses.flatMap((name, axes) => axes.zipWithIndex.map((axis, k) => ((name, k), axis)))

    @annotation.tailrec
    def spread(known: Map[Place, Int]): Map[Place, Int] =
      val more = links.flatMap((a, b) => known.get(a).map(b -> _) ++ known.get(b).map(a -> _)).filterNot((place, _) => known.contains(place))
      if more.isEmpty then known else spread(more.toMap ++ known)
      end if
    end spread

    @annotation.tailrec
    def fill(known: Map[Place, Int], asked: List[(String, Int)]): (Map[Place, Int], List[(String, Int)]) =
      uses.flatMap(_._2).find(!known.contains(_)) match
        case None       => (known, asked)
        case Some(axis) =>
          val size = chosen.getOrElse(axis.name, defaultSize)
          fill(spread(known.updated(axis, size)), (asked :+ (axis.name -> size)).distinct)
    end fill

    val fromData: Map[Place, Int] = data.arrays.flatMap((name, a) => a.shape.toList.zipWithIndex.map((size, k) => (name, k) -> size))
    val (known, asked) = fill(spread(fromData), Nil)
    val shapes = uses.reverse.collect { case (name, axes) if !data.arrays.contains(name) => name -> axes.indices.toList.map(k => known((name, k))) }
    (shapes.toMap, asked)
  end parameterShapes

  /** Work out the parameters of `loss`, and give them random values. */
  def start(data: Data, loss: Core, prediction: Core, sizes: Map[String, Int], seed: Int): Either[String, State] =
    val used = uses(loss)
    val (shapes, asked) = parameterShapes(used, data, sizes)
    if shapes.isEmpty then Left("The loss has no parameters to train: every letter other than x and y is one")
    else
      val random = scala.util.Random(seed)
      val values = shapes.toList
        .sortBy(_._1)
        .map { (name, shape) =>
          def value() = random.nextDouble() - 0.5
          name -> (if shape.isEmpty then NDArray.scalar(value()) else NDArray(Array.fill(shape.product)(value()), shape.toArray))
        }
        .toMap
      val indices = used.reverse.collect { case (name, axes) if axes.nonEmpty => name -> axes.map(_.name).mkString }.toMap
      evaluate(Problem(data, loss, prediction, values, indices, asked), values, Vector.empty)
    end if
  end start

  private def evaluate(problem: Problem, parameters: Arrays, losses: Vector[Double]): Either[String, State] =
    val env = parameters ++ problem.data.arrays
    for
      g <- TensorReverseDiff.gradient(problem.loss, env, wrt = Some(parameters.keySet)).left.map(m => s"Loss: $m")
      p <- TensorBackend.eval(problem.prediction, env).left.map(m => s"Prediction: $m")
      rows = problem.data.rows.size
      _ <- Either.cond(p.shape.toList == List(rows), (), s"Prediction: this should give one number for each of the $rows rows, so its only index outside a sum should be i")
    yield State(problem, parameters, g.partials, losses :+ g.value.data(0), p.toArray.toVector)
    end for
  end evaluate

  /** Move every parameter a little way downhill. */
  def step(state: State, learningRate: Double): Either[String, State] =
    val moved = state.parameters.map((name, p) => name -> (p - state.gradient(name) * learningRate))
    evaluate(state.problem, moved, state.losses).flatMap { next =>
      Either.cond(next.loss.isFinite, next, s"The loss became too large at step ${next.steps}. Try a smaller learning rate, then reset.")
    }
  end step
end Training
