package mathlify.example

import mathlify.*
import mathlify.Core.{Axis, BinaryOp, UnaryOp}

/** Evaluates lines such as `C_ik = sum_j A_ij B_jk`, and explains where each element of the answer comes from. */
object IndexNotation:

  /** One line. The indices are those of the result, in the order written on the left. */
  case class Line(name: Option[String], indices: List[String], expr: Core):
    def label: String = name.getOrElse("Answer")
    def summed: List[String] =
      def go(e: Core): List[String] = e match
        case Core.SumOver(axis, body) => axis.name :: go(body)
        case Core.Unary(_, arg)       => go(arg)
        case Core.Binary(_, l, r)     => go(l) ++ go(r)
        case _                        => Nil
      go(expr).distinct
    end summed
  end Line

  case class Answer(line: Line, sizes: Map[Axis, Int], value: Tensor.Dense[Double]):
    private def at(position: List[Int]): Map[Axis, Int] = line.indices.map(Axis(_)).zip(position).toMap

    /** The elements that this element of the answer is computed from. */
    def used(position: List[Int]): Set[(String, List[Int])] = IndexNotation.used(line.expr, at(position), sizes)

    /** The calculation of this element, with every sum written out. */
    def expand(position: List[Int]): List[Piece] = IndexNotation.expand(line.expr, at(position), sizes)
  end Answer

  /** @param inputs
    *   the tensors that the lines use but don't define
    * @param asked
    *   the indices whose size isn't given by a known shape, with the size used
    */
  case class Worksheet(inputs: List[(String, Tensor.Dense[Double])], answers: List[Answer], asked: List[(String, Int)]):
    /** How a tensor is written, if that's always the same, such as "ij" for `A_ij`. */
    def indices(name: String): Option[String] =
      answers.flatMap(a => uses(a.line.expr)).collect { case (`name`, axes) if axes.nonEmpty => axes.map(_.name).mkString }.distinct match
        case List(one) => Some(one)
        case _         => None
  end Worksheet

  // ── Parsing ───────────────────────────────────────────────────────────────

  def parse(text: String): Either[String, List[Line]] =
    val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList
    val parsed = lines.zipWithIndex.map((line, n) => parseLine(line).left.map(m => if lines.size == 1 then m else s"Line ${n + 1}: $m"))
    parsed.collectFirst { case Left(m) => m }.toLeft(parsed.collect { case Right(l) => l }).flatMap {
      case Nil => Left("Write a formula, such as C_ik = sum_j A_ij B_jk")
      case all => checkNames(all).toLeft(all)
    }
  end parse

  private def parseLine(line: String): Either[String, Line] =
    def core(text: String) = AsciiMath.translate(text).flatMap(Core.elaborate(_))
    line.split("=", -1).map(_.trim).toList match
      case List(right)       => core(right).map(e => Line(None, Core.freeAxes(e).map(_.name), e))
      case List(left, right) =>
        for
          target <- core(left).left.map(m => s"Left of the =: $m")
          (name, indices) <- target match
            case Core.Var(name)           => Right(name -> Nil)
            case Core.Indexed(name, axes) => Right(name -> axes.map(_.name))
            case _                        => Left("The left of the = should be a name, such as C_ik")
          expr <- core(right)
          _ <- checkIndices(name, indices, Core.freeAxes(expr).map(_.name)).toLeft(())
        yield Line(Some(name), indices, expr)
      case _ => Left("There should be only one = on a line")
    end match
  end parseLine

  private def checkIndices(name: String, left: List[String], right: List[String]): Option[String] =
    def missing = right.find(!left.contains(_)).map(i => s"$i is only on the right. Either sum over it, or add it to the left: ${name}_${(left :+ i).mkString}")
    def extra = left.find(!right.contains(_)).map(i => s"$i is on the left, but nothing on the right has it")
    def repeated = left.diff(left.distinct).headOption.map(i => s"$i is on the left twice")
    repeated.orElse(missing).orElse(extra)
  end checkIndices

  private def checkNames(lines: List[Line]): Option[String] =
    val names = lines.map(_.name)
    lines.zipWithIndex.flatMap { (line, n) =>
      val twice = line.name.filter(name => names.take(n).contains(Some(name))).map(name => s"Line ${n + 1}: $name is already defined")
      val early = Core.freeVars(line.expr).find(v => names.drop(n).contains(Some(v))).map(v => s"Line ${n + 1}: $v is used before it is defined")
      twice.orElse(early)
    }.headOption
  end checkNames

  // ── Shapes ────────────────────────────────────────────────────────────────

  /** Each use of a variable, with its indices. */
  def uses(expr: Core): List[(String, List[Axis])] = expr match
    case Core.Lit(_)              => Nil
    case Core.Var(name)           => List(name -> Nil)
    case Core.Indexed(base, axes) => List(base -> axes)
    case Core.SumOver(_, body)    => uses(body)
    case Core.Index(_, _)         => Nil
    case Core.Unary(_, arg)       => uses(arg)
    case Core.Binary(_, l, r)     => uses(l) ++ uses(r)

  /** The shape of every variable, given that everything written with the same index has the same size.
    *
    * @param known
    *   the shapes that are fixed
    * @param size
    *   the size of an index that has nothing to do with those
    * @return
    *   the shapes, and the indices for which `size` was needed
    */
  def shapes[I](uses: List[(String, List[I])], known: Map[String, List[Int]])(name: I => String, size: String => Int): (Map[String, List[Int]], List[(String, Int)]) =
    // Either an axis of a variable, or an index that one is written with
    type Place = Either[(String, Int), I]
    val links: List[(Place, Place)] = uses.flatMap((v, indices) => indices.zipWithIndex.map((i, k) => (Left((v, k)), Right(i))))

    @annotation.tailrec
    def spread(sizes: Map[Place, Int]): Map[Place, Int] =
      val more = links.flatMap((a, b) => sizes.get(a).map(b -> _) ++ sizes.get(b).map(a -> _)).filterNot((place, _) => sizes.contains(place))
      if more.isEmpty then sizes else spread(more.toMap ++ sizes)
      end if
    end spread

    @annotation.tailrec
    def fill(sizes: Map[Place, Int], asked: List[(String, Int)]): (Map[Place, Int], List[(String, Int)]) =
      uses.flatMap(_._2).find(i => !sizes.contains(Right(i))) match
        case None    => (sizes, asked)
        case Some(i) =>
          val chosen = size(name(i))
          fill(spread(sizes.updated(Right(i), chosen)), (asked :+ (name(i) -> chosen)).distinct)
    end fill

    val fixed: Map[Place, Int] = known.flatMap((v, shape) => shape.zipWithIndex.map((n, k) => Left((v, k)) -> n))
    val (sizes, asked) = fill(spread(fixed), Nil)
    (uses.reverse.map((v, indices) => v -> indices.indices.toList.map(k => sizes(Left((v, k))))).toMap ++ known, asked)
  end shapes

  // ── Evaluating ────────────────────────────────────────────────────────────

  private val maxElements = 1000
  private val maxPositions = 100000

  /** @param fixed
    *   the tensors that already have values
    * @param make
    *   makes any other tensor that is used, from its name and shape. None if there are no others.
    */
  def evaluate(
      lines: List[Line],
      fixed: List[(String, Tensor.Dense[Double])],
      make: Option[(String, List[Int]) => Tensor.Dense[Double]] = None,
      size: String => Int = _ => 1
  ): Either[String, Worksheet] =
    val defined = lines.flatMap(_.name)
    val names = lines.flatMap(l => Core.freeVars(l.expr)).distinct.filterNot(defined.contains)
    val known = fixed.toMap
    val clash = defined.find(known.contains).map(n => s"$n already has a value, so call the answer something else")
    val unknown = if make.isDefined then None else names.find(!known.contains(_)).map(n => s"$n has no value. You can use ${known.keys.toList.sorted.mkString(" and ")}")

    // An index only means the same thing within its line
    val all = lines.zipWithIndex.flatMap { (line, n) =>
      val left = line.name.map(_ -> line.indices.map(i => (n, Axis(i))))
      uses(line.expr).map((v, axes) => v -> axes.map((n, _))) ++ left
    }
    val (inferred, asked) = shapes(all, known.view.mapValues(_.shape).toMap)(_._2.name, size)

    for
      _ <- clash.orElse(unknown).toLeft(())
      _ <- inferred.find(_._2.product > maxElements).map((n, _) => s"$n would be too big to show. Try smaller sizes").toLeft(())
      inputs = names.map(n => n -> known.getOrElse(n, make.get(n, inferred(n))))
      answers <- lines.foldLeft[Either[String, List[Answer]]](Right(Nil)) { (acc, line) =>
        for
          done <- acc
          env = (inputs ++ done.flatMap(a => a.line.name.map(_ -> a.value))).toMap
          sizes <- TensorEvaluator.extents(line.expr, env.view.mapValues(_.shape).toMap)
          _ <- Either.cond(sizes.values.map(_.toDouble).product <= maxPositions, (), "This is too much to calculate here. Try smaller sizes")
          value <- TensorEvaluator.eval(line.expr, env, order = Some(line.indices))
        yield done :+ Answer(line, sizes, value)
      }
    yield Worksheet(inputs, answers, asked)
    end for
  end evaluate

  // ── Explaining ────────────────────────────────────────────────────────────

  private def used(expr: Core, at: Map[Axis, Int], sizes: Map[Axis, Int]): Set[(String, List[Int])] = expr match
    case Core.Var(name)           => Set(name -> Nil)
    case Core.Indexed(name, axes) => Set(name -> axes.map(at))
    case Core.SumOver(axis, body) => (0 until sizes(axis)).flatMap(n => used(body, at.updated(axis, n), sizes)).toSet
    case Core.Unary(_, arg)       => used(arg, at, sizes)
    case Core.Binary(_, l, r)     => used(l, at, sizes) ++ used(r, at, sizes)
    case _                        => Set.empty

  /** Part of a written out calculation. */
  enum Piece:
    case Text(text: String)
    case Times
    case Element(name: String, position: List[Int])
    case Power(exponent: List[Piece])
  end Piece

  import Piece.*

  private val maxShown = 24 // elements in a sum that is written out in full

  private def elements(pieces: List[Piece]): Int = pieces.map {
    case Element(_, _)   => 1
    case Power(exponent) => elements(exponent)
    case _               => 0
  }.sum

  private def expand(expr: Core, at: Map[Axis, Int], sizes: Map[Axis, Int]): List[Piece] =
    // How tightly the outermost operation binds, to know where brackets are needed
    val (sum, product, power, atom) = (1, 2, 3, 4)

    def go(e: Core, at: Map[Axis, Int]): (List[Piece], Int) =
      def wrap(e: Core, atLeast: Int): List[Piece] =
        val (pieces, binds) = go(e, at)
        if binds >= atLeast then pieces else Text("(") :: pieces ::: List(Text(")"))
        end if
      end wrap

      e match
        case Core.Lit(v)              => (List(Text(show(v))), if v < 0 then sum else atom)
        case Core.Var(name)           => (List(Element(name, Nil)), atom)
        case Core.Indexed(name, axes) => (List(Element(name, axes.map(at))), atom)
        case Core.Index(name, by)     => (List(Text(s"${name}_$by")), atom)
        case Core.SumOver(axis, body) =>
          val terms = (0 until sizes(axis)).toList.map(n => go(body, at.updated(axis, n)))
          terms match
            case List(one) => one
            case _         =>
              val all = terms.map(_._1)
              val shown = if all.size > 3 && elements(all.flatten) > maxShown then all.take(2) ::: List(Text("…")) :: all.last :: Nil else all
              (shown.reduceLeft((a, b) => a ::: Text(" + ") :: b), sum)
          end match
        case Core.Unary(UnaryOp.Neg, arg)    => (Text("-") :: wrap(arg, product), sum)
        case Core.Unary(op, arg)             => (Text(s"${op.name}(") :: go(arg, at)._1 ::: List(Text(")")), atom)
        case Core.Binary(BinaryOp.Add, l, r) => (wrap(l, sum) ::: Text(" + ") :: wrap(r, sum), sum)
        case Core.Binary(BinaryOp.Sub, l, r) => (wrap(l, sum) ::: Text(" - ") :: wrap(r, product), sum)
        case Core.Binary(BinaryOp.Mul, l, r) => (wrap(l, product) ::: Times :: wrap(r, product), product)
        case Core.Binary(BinaryOp.Div, l, r) => (wrap(l, product) ::: Text(" / ") :: wrap(r, power), product)
        case Core.Binary(BinaryOp.Pow, l, r) => (wrap(l, atom) ::: List(Power(go(r, at)._1)), power)
        case Core.Binary(op, l, r)           => (Text(s"${op.toString.toLowerCase}(") :: go(l, at)._1 ::: Text(", ") :: go(r, at)._1 ::: List(Text(")")), atom)
      end match
    end go

    go(expr, at)._1
  end expand

  /** Whole numbers as they are, and others with up to three decimals. */
  def show(v: Double): String =
    if v.isWhole && v.abs < 1e9 then v.toLong.toString
    else if v.isFinite && v.abs >= 0.001 && v.abs < 1e6 then f"$v%.3f".reverse.dropWhile(_ == '0').reverse
    else if v.isFinite then f"$v%.2e"
    else v.toString
end IndexNotation
