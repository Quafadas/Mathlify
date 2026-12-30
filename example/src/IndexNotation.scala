package mathlify.example

import mathlify.*
import mathlify.Core.{Axis, BinaryOp, UnaryOp}

/** Evaluates lines such as `C_ik = sum_j A_ij B_jk`, and explains where each element of the answer comes from. */
object IndexNotation:

  extension (line: Line)
    def label: String = line.name.getOrElse("Answer")

    /** The indices that are summed over. */
    def summed: List[String] =
      def go(e: Core): List[String] = e match
        case Core.SumOver(axis, body) => axis.name :: go(body)
        case Core.Unary(_, arg)       => go(arg)
        case Core.Binary(_, l, r)     => go(l) ++ go(r)
        case _                        => Nil
      go(line.expr).distinct
    end summed
  end extension

  case class Answer(line: Line, sizes: Map[Axis, Int], value: Tensor.Dense[Double]):
    private def at(position: List[Int]): Map[Axis, Int] = line.axes.zip(position).toMap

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

  // ── Shapes ────────────────────────────────────────────────────────────────

  /** Each use of a variable, with its indices. */
  def uses(expr: Core): List[(String, List[Axis])] = expr match
    case Core.Lit(_)              => Nil
    case Core.Count(_)            => Nil
    case Core.Var(name)           => List(name -> Nil)
    case Core.Indexed(base, axes) => List(base -> axes)
    case Core.SumOver(_, body)    => uses(body)
    // Everything that t is a position in has the same size there, as if t were an index
    case Core.Lookup(base, at) =>
      val axes = at.map {
        case Core.Position.Along(axis)   => axis
        case Core.Position.From(name, _) => Axis(name, -1)
      }
      (base -> axes) :: at.collect { case Core.Position.From(name, own) => name -> own }
    case Core.Index(_, _)     => Nil
    case Core.Unary(_, arg)   => uses(arg)
    case Core.Binary(_, l, r) => uses(l) ++ uses(r)

  /** The same for several lines. An index only means the same thing within its line, so each comes with the number of the line. */
  def uses(lines: List[Line]): List[(String, List[(Int, Axis)])] = lines.zipWithIndex.flatMap { (line, n) =>
    (uses(line.expr) ++ line.name.map(_ -> line.axes)).map((name, axes) => name -> axes.map((n, _)))
  }

  /** Either an axis of a variable, or an index that one is written with. */
  private type Place[I] = Either[(String, Int), I]

  /** Whatever is known about a place also holds for the places that it is lined up with. */
  private def spread[I, V](uses: List[(String, List[I])], known: Map[Place[I], V]): Map[Place[I], V] =
    val links: List[(Place[I], Place[I])] = uses.flatMap((v, indices) => indices.zipWithIndex.map((i, k) => (Left((v, k)), Right(i))))

    @annotation.tailrec
    def go(known: Map[Place[I], V]): Map[Place[I], V] =
      val more = links.flatMap((a, b) => known.get(a).map(b -> _) ++ known.get(b).map(a -> _)).filterNot((place, _) => known.contains(place))
      if more.isEmpty then known else go(more.toMap ++ known)
      end if
    end go
    go(known)
  end spread

  /** Every axis that is lined up with one of these, including those. */
  def alignedWith(lines: List[Line], axes: Set[(String, Int)]): Set[(String, Int)] =
    spread(uses(lines), axes.map(axis => Left(axis) -> ()).toMap).keySet.collect { case Left(axis) => axis }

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
    @annotation.tailrec
    def fill(sizes: Map[Place[I], Int], asked: List[(String, Int)]): (Map[Place[I], Int], List[(String, Int)]) =
      uses.flatMap(_._2).find(i => !sizes.contains(Right(i))) match
        case None    => (sizes, asked)
        case Some(i) =>
          val chosen = size(name(i))
          fill(spread(uses, sizes.updated(Right(i), chosen)), (asked :+ (name(i) -> chosen)).distinct)
    end fill

    val fixed: Map[Place[I], Int] = known.flatMap((v, shape) => shape.zipWithIndex.map((n, k) => Left((v, k)) -> n))
    val (sizes, asked) = fill(spread(uses, fixed), Nil)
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
    val names = Line.freeVars(lines)
    val known = fixed.toMap
    val clash = defined.find(known.contains).map(n => s"$n already has a value, so call the answer something else")
    val unknown = if make.isDefined then None else names.find(!known.contains(_)).map(n => s"$n has no value. You can use ${known.keys.toList.sorted.mkString(" and ")}")

    val (inferred, asked) = shapes(uses(lines), known.view.mapValues(_.shape).toMap)(_._2.name, size)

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
        case Core.Count(axes)         => (List(Text(TensorEvaluator.count(axes, sizes).fold(_ => AsciiMathSerializer.write(e), show))), atom)
        case Core.Indexed(name, axes) => (List(Element(name, axes.map(at))), atom)
        case Core.Index(name, by)     => (List(Text(s"${name}_$by")), atom)
        case Core.Lookup(_, _)        => (List(Text(AsciiMathSerializer.write(e))), atom)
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
