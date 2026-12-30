package mathlify

import Core.*

/** An array with any number of axes. How the elements are stored is up to the implementation. */
trait Tensor[A]:
  /** The size of each axis. Empty for a scalar. */
  def shape: List[Int]

  /** The element at one position per axis, counting from 0. */
  def apply(position: IndexedSeq[Int]): A
end Tensor

object Tensor:
  /** Elements in row-major order: the last axis varies fastest. */
  case class Dense[A](shape: List[Int], values: Vector[A]) extends Tensor[A]:
    require(shape.forall(_ >= 0) && shape.product == values.size, s"Shape ${shape.mkString("×")} does not fit ${values.size} values")
    def apply(position: IndexedSeq[Int]): A = values(shape.zip(position).foldLeft(0) { case (at, (size, i)) => at * size + i })
  end Dense

  def scalar[A](value: A): Dense[A] = Dense(Nil, Vector(value))
  def vector[A](values: A*): Dense[A] = Dense(List(values.size), values.toVector)
  def matrix[A](rows: Seq[A]*): Dense[A] =
    require(rows.forall(_.size == rows.head.size), "The rows have different lengths")
    Dense(List(rows.size, rows.headOption.fold(0)(_.size)), rows.flatten.toVector)
  end matrix
end Tensor

/** Computes expressions with indices one element at a time, for elements of any type with a [[MathTrig]].
  *
  * This is the reference that faster backends are checked against, so it is written to be obviously right: it loops over the free indices to fill the result, and over the summed
  * ones for each element.
  */
object TensorEvaluator:

  private type Result[T] = Either[String, T]

  /** The result has one axis for each index that is not summed over. Division by zero is left to the element type, as in [[Core.lower]].
    *
    * @param sizes
    *   sizes of indices by name. Only needed for those that no tensor has, such as the `j` of `sum_j x_i`.
    * @param order
    *   the free indices in the order wanted for the axes of the result. By default, the order they first appear in.
    */
  def eval[A](expr: Core, env: Map[String, Tensor[A]], sizes: Map[String, Int] = Map.empty, order: Option[List[String]] = None)(using
      alg: MathTrig[A]
  ): Either[String, Tensor.Dense[A]] =
    for
      extents <- extents(expr, env.view.mapValues(_.shape).toMap, sizes)
      axes <- resultAxes(expr, order)
      shape = axes.map(extents)
      element = compile(expr, env, extents)
      values <- positions(shape).foldLeft[Result[Vector[A]]](Right(Vector.empty)) { (acc, at) =>
        for
          done <- acc
          v <- element(axes.zip(at).toMap)
        yield done :+ v
      }
    yield Tensor.Dense(shape, values)

  /** The size of every index, checked against each tensor that uses it.
    *
    * @param shapes
    *   the shape of each variable
    */
  def extents(expr: Core, shapes: Map[String, List[Int]], sizes: Map[String, Int] = Map.empty): Either[String, Map[Axis, Int]] =
    type Known = Map[Axis, (Int, String)] // the size, and what it comes from

    def merge(known: Known, axis: Axis, size: Int, from: String): Result[Known] = known.get(axis) match
      case Some((other, first)) if other != size => Left(s"Index ${axis.name} has size $other in $first but $size in $from")
      case Some(_)                               => Right(known)
      case None                                  => Right(known.updated(axis, (size, from)))

    def withGiven(known: Known, axis: Axis): Result[Known] =
      sizes.get(axis.name).fold(Right(known))(merge(known, axis, _, "the given sizes"))

    def go(e: Core, known: Known): Result[Known] = e match
      case Lit(_)              => Right(known)
      case Count(axes)         => axes.foldLeft[Result[Known]](Right(known))((acc, axis) => acc.flatMap(withGiven(_, axis)))
      case Var(name)           => shape(name, 0).map(_ => known)
      case Indexed(base, axes) => along(base, axes, known)
      case Lookup(base, at)    =>
        shape(base, at.size).flatMap { shape =>
          at.zip(shape).foldLeft[Result[Known]](Right(known)) {
            case (acc, (Position.Along(axis), size))   => acc.flatMap(merge(_, axis, size, base))
            case (acc, (Position.From(name, axes), _)) => acc.flatMap(along(name, axes, _))
          }
        }
      case SumOver(axis, body) =>
        go(body, known).flatMap(withGiven(_, axis)).flatMap(k => if k.contains(axis) then Right(k) else Left(unknownSize(axis, body)))
      case Index(base, by) => Left(s"Looking up $base by $by is only supported by Core.lower")
      case Unary(_, arg)   => go(arg, known)
      case Binary(_, l, r) => go(l, known).flatMap(go(r, _))

    def shape(name: String, count: Int): Result[List[Int]] =
      shapes.get(name).toRight(s"Unbound variable: $name").flatMap { shape =>
        if shape.size == count then Right(shape)
        else Left(s"$name has ${plural(shape.size, "axis", "axes")} but is written with ${plural(count, "index", "indices")}")
      }

    def along(name: String, axes: List[Axis], known: Known): Result[Known] =
      shape(name, axes.size).flatMap(shape => axes.zip(shape).foldLeft[Result[Known]](Right(known)) { case (acc, (axis, size)) => acc.flatMap(merge(_, axis, size, name)) })

    for
      _ <- sizes.find(_._2 < 0).map((name, size) => s"Index $name can't have size $size").toLeft(())
      known <- go(expr, Map.empty)
      all <- freeAxes(expr).foldLeft[Result[Known]](Right(known))((acc, axis) => acc.flatMap(withGiven(_, axis)))
      sized = all.map { case (axis, (size, _)) => axis -> size }
      _ <- counts(expr).foldLeft[Result[Double]](Right(0))((acc, axis) => acc.flatMap(_ => count(List(axis), sized)))
    yield sized
    end for
  end extents

  /** The value of a [[Core.Count]]. */
  private[mathlify] def count(axes: List[Axis], extents: Map[Axis, Int]): Result[Double] =
    axes.foldLeft[Result[Double]](Right(1)) { (acc, axis) =>
      acc.flatMap { product =>
        counted(axis, extents.keys).map(extents).distinct.sorted match
          case List(size) => Right(product * size)
          case Nil        => Left(nothingToCount(axis.name))
          case sizes      =>
            Left(s"count_${axis.name} could be ${sizes.mkString(" or ")}, as the index ${axis.name} has different sizes on this line. Use another letter for one of them")
      }
    }

  private[mathlify] def unknownSize(axis: Axis, body: Core): String =
    s"The size of index ${axis.name} is not known, as no tensor has it" + (if body.isInstanceOf[Lit] then s". To count, write count_${axis.name}" else "")

  /** What is wrong with a number that should be a position on axis `k` of `base`, which has this size there. */
  private[mathlify] def badPosition(value: String, from: String, base: String, k: Int, size: Int): String =
    val allowed = if size == 0 then "there is nothing to look up" else if size == 1 then "the only position is 0" else s"the positions are the whole numbers from 0 to ${size - 1}"
    s"$from contains $value, but on axis ${k + 1} of $base $allowed"
  end badPosition

  /** A number as people write it. In JS, 2.0 is already shown as 2. */
  private[mathlify] def inWords(value: Any): String = value.toString.stripSuffix(".0")

  /** The axes of the result, in the order asked for. */
  private[mathlify] def resultAxes(expr: Core, order: Option[List[String]]): Result[List[Axis]] =
    val free = freeAxes(expr)
    order match
      case None                                                   => Right(free)
      case Some(names) if names.sorted == free.map(_.name).sorted => Right(names.flatMap(name => free.find(_.name == name)))
      case Some(names)                                            =>
        Left(s"The result has the indices ${free.map(_.name).mkString("(", ", ", ")")}, so they can't be ordered as ${names.mkString("(", ", ", ")")}")
    end match
  end resultAxes

  /** Every position in a tensor of this shape, with the last axis varying fastest. */
  private[mathlify] def positions(shape: List[Int]): Iterator[List[Int]] = shape match
    case Nil          => Iterator(Nil)
    case size :: rest => Iterator.range(0, size).flatMap(i => positions(rest).map(i :: _))

  /** Computes the expression where each index in scope has the given position. */
  private def compile[A](expr: Core, env: Map[String, Tensor[A]], extents: Map[Axis, Int])(using alg: MathTrig[A]): Map[Axis, Int] => Result[A] =
    def go(e: Core): Map[Axis, Int] => Result[A] = e match
      case Lit(v) =>
        val value = Right(alg.fromDouble(v))
        _ => value
      case Count(axes) =>
        val value = count(axes, extents).map(alg.fromDouble)
        _ => value
      case Var(name) =>
        val value = Right(env(name)(Vector.empty))
        _ => value
      case Indexed(base, axes) =>
        val t = env(base)
        at => Right(t(axes.map(at).toVector))
      case Lookup(base, places) =>
        val t = env(base)
        val finders = places.zip(t.shape).zipWithIndex.map {
          case ((Position.Along(axis), _), _)         => (at: Map[Axis, Int]) => Right(at(axis))
          case ((Position.From(name, axes), size), k) =>
            // Any type of element can be compared with whole numbers, but not turned into one
            val whole = Vector.tabulate(size)(i => alg.fromDouble(i))
            (at: Map[Axis, Int]) =>
              val value = env(name)(axes.map(at).toVector)
              Some(whole.indexWhere(_ == value)).filter(_ >= 0).toRight(badPosition(inWords(value), name, base, k, size))
        }
        at => finders.foldLeft[Result[Vector[Int]]](Right(Vector.empty))((acc, find) => acc.flatMap(done => find(at).map(done :+ _))).map(t(_))
      case SumOver(axis, body) =>
        val f = go(body)
        at =>
          Iterator.range(0, extents(axis)).foldLeft[Result[A]](Right(alg.zero)) { (acc, i) =>
            for
              total <- acc
              v <- f(at.updated(axis, i))
            yield alg.plus(total, v)
          }
      case Unary(op, arg) =>
        val f = go(arg)
        at => f(at).flatMap(op.applyTo(_))
      case Binary(op, l, r) =>
        val (f, g) = (go(l), go(r))
        at =>
          for
            a <- f(at)
            b <- g(at)
            v <- op.applyTo(a, b)
          yield v
      case Index(base, by) => _ => Left(s"Looking up $base by $by is only supported by Core.lower")
    go(expr)
  end compile
end TensorEvaluator
