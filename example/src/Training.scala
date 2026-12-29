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

  /** What a line of the network does.
    *
    * @param trains
    *   the parameters that this line is the first to use
    * @param uses
    *   the data and earlier lines that it uses
    * @param rowAxis
    *   which axis of the result, if any, has one position for each row of data
    */
  case class Layer(line: Line, trains: List[String], uses: List[String], rowAxis: Option[Int])

  /** @param asked
    *   the indices whose size isn't given by the data, with the size used
    */
  case class Problem(data: Data, layers: List[Layer], indices: Map[String, String], asked: List[(String, Int)]):
    val lines: List[Line] = layers.map(_.line)
  end Problem

  /** The name of a number, such as p, or the third number in h. */
  case class Label(name: String, position: Option[Int] = None)

  /** @param losses
    *   the loss before the first step, and after each one
    * @param values
    *   the value of each line. The last is the loss.
    */
  case class State(problem: Problem, parameters: Arrays, gradient: Arrays, losses: Vector[Double], values: List[NDArray[Double]]):
    def loss: Double = losses.last
    def steps: Int = losses.size - 1

    /** The results that have numbers for each row of data: the name of each number, and its value in every row. */
    def perRow: List[List[(Label, Vector[Double])]] =
      problem.layers.zip(values).dropRight(1).collect {
        case (Layer(line, _, _, Some(axis)), value) if value.ndim <= 2 =>
          val name = line.name.getOrElse("")
          val rows = 0 until value.shape(axis)
          if value.ndim == 1 then List(Label(name) -> rows.map(value(_)).toVector)
          else (0 until value.shape(1 - axis)).toList.map(k => Label(name, Some(k + 1)) -> rows.map(i => if axis == 0 then value(i, k) else value(k, i)).toVector)
          end if
      }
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

  /** Work out the parameters of the network, and give them random values. The last line is the loss. */
  def start(data: Data, lines: List[Line], sizes: Map[String, Int], seed: Int): Either[String, State] =
    val used = IndexNotation.uses(lines)
    val (all, asked) = IndexNotation.shapes(used, data.arrays.view.mapValues(_.shape.toList).toMap)(_._2.name, sizes.getOrElse(_, defaultSize))
    val parameters = Line.freeVars(lines).filterNot(data.arrays.contains)
    val rowAxes = IndexNotation.alignedWith(lines, Set("x" -> 0, "y" -> 0))
    val layers = lines.zipWithIndex.map { (line, n) =>
      val before = Line.freeVars(lines.take(n))
      val (trained, other) = Core.freeVars(line.expr).partition(parameters.contains)
      Layer(line, trained.filterNot(before.contains), other, line.name.flatMap(name => line.indices.indices.find(k => rowAxes.contains(name -> k))))
    }
    if parameters.isEmpty then Left("There are no parameters to train: every letter that isn't x, y or defined by a line is one")
    else
      val random = scala.util.Random(seed)
      val values = parameters.sorted.map { name =>
        def value() = random.nextDouble() - 0.5
        val shape = all(name)
        name -> (if shape.isEmpty then NDArray.scalar(value()) else NDArray(Array.fill(shape.product)(value()), shape.toArray))
      }.toMap
      val indices = used.reverse.collect { case (name, axes) if axes.nonEmpty => name -> axes.map(_._2.name).mkString }.toMap
      evaluate(Problem(data, layers, indices, asked), values, Vector.empty)
    end if
  end start

  private def evaluate(problem: Problem, parameters: Arrays, losses: Vector[Double]): Either[String, State] =
    TensorReverseDiff
      .gradientLines(problem.lines, parameters ++ problem.data.arrays, wrt = Some(parameters.keySet))
      .map(g => State(problem, parameters, g.partials, losses :+ g.value.data(0), g.values))

  /** Move every parameter a little way downhill. */
  def step(state: State, learningRate: Double): Either[String, State] =
    val moved = state.parameters.map((name, p) => name -> (p - state.gradient(name) * learningRate))
    evaluate(state.problem, moved, state.losses).flatMap { next =>
      Either.cond(next.loss.isFinite, next, s"The loss became too large at step ${next.steps}. Try a smaller learning rate, then reset.")
    }
  end step
end Training
