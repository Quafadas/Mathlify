package mathlify

import Core.*

/** Operations on whole arrays, which is all that a backend needs to evaluate and differentiate expressions with indices.
  *
  * The axes of a `T` have names, and operations on several line them up by name: the result has every axis that any of them has, in any order. So a value without some axis is
  * constant along it. Two arguments never have different sizes for the same axis, as that is checked beforehand.
  *
  * @tparam In
  *   an array as the caller has it, whose axes are known by their position
  * @tparam T
  *   an array whose axes have names. It can also stand for a value that will be computed later, such as a variable in generated code.
  */
trait TensorBackend[In, T]:
  def shape(in: In): List[Int]

  /** A new array. The elements are in row-major order: the last axis varies fastest. */
  def fromElements(shape: List[Int], values: IndexedSeq[Double]): In

  /** `in` with names for its axes. A name can appear twice, as in `X_ii`, which is the diagonal. */
  def read(in: In, axes: List[Axis]): T

  /** The opposite of `read`. `axes` are those of `a`, without repeats, in the order wanted. */
  def write(a: T, axes: List[Axis]): In

  def axes(a: T): List[Axis]

  /** A number, without any axes. */
  def literal(value: Double): T

  /** Apply a function to each element, or explain why it is not supported. `Norm` is the absolute value here, as each element is a number. */
  def unary(op: UnaryOp, a: T): Either[String, T]
  def binary(op: BinaryOp, a: T, b: T): Either[String, T]

  /** Add up along an axis that `a` has. */
  def sum(a: T, axis: Axis): T

  /** Copies of `a` along an axis that it does not have. */
  def repeat(a: T, axis: Axis, size: Int): T

  /** Rename the axes `from` to `to`. If an axis appears twice in `from`, as for `X_ii`, the result is 0 off the diagonal. `from` has every axis of `a`, and `to` has no repeats. */
  def scatter(a: T, from: List[Axis], to: List[Axis]): T

  /** For each element, `yes` where a < b and `no` elsewhere, including where either is NaN. */
  def ifLess(a: T, b: T, yes: T, no: T): T

  /** For each element, `yes` where a = b and `no` elsewhere, including where either is NaN. */
  def ifEqual(a: T, b: T, yes: T, no: T): T
end TensorBackend

object TensorBackend:
  /** Backends for other types of array bring their own. */
  given reference[A](using MathTrig[A], MathCompare[A]): ReferenceBackend[A] = ReferenceBackend[A]

  /** A computed subexpression. Its axes are the free indices of `expr`, some of which `value` may lack if it is constant along them. */
  private[mathlify] case class Node[T](expr: Core, axes: List[Axis], value: T, args: List[Node[T]])

  /** Computes an expression with whole arrays. See [[TensorEvaluator.eval]], which gives the same results, for `sizes` and `order`. */
  def eval[In, T](expr: Core, env: Map[String, In], sizes: Map[String, Int] = Map.empty, order: Option[List[String]] = None)(using
      backend: TensorBackend[In, T]
  ): Either[String, In] =
    for
      extents <- TensorEvaluator.extents(expr, env.view.mapValues(backend.shape).toMap, sizes)
      axes <- TensorEvaluator.resultAxes(expr, order)
      node <- trace(expr, env, extents)
    yield backend.write(node.value, axes)

  /** The value of every line, each of which can use the ones before it. The axes are in the order of the left side.
    *
    * @param sizes
    *   as in [[TensorEvaluator.eval]]. They apply to every line that has an index of that name.
    */
  def evalLines[In, T](lines: List[Line], env: Map[String, In], sizes: Map[String, Int] = Map.empty)(using TensorBackend[In, T]): Either[String, List[In]] =
    traceLines(lines, env, sizes).map(_.map(_.result))

  /** A computed line. */
  private[mathlify] case class Step[In, T](line: Line, extents: Map[Axis, Int], node: Node[T], result: In)

  private[mathlify] def traceLines[In, T](lines: List[Line], env: Map[String, In], sizes: Map[String, Int])(using
      backend: TensorBackend[In, T]
  ): Either[String, List[Step[In, T]]] =
    def step(line: Line, env: Map[String, In]): Either[String, Step[In, T]] =
      for
        _ <- line.name.filter(env.contains).map(name => s"$name already has a value, so call the result something else").toLeft(())
        extents <- TensorEvaluator.extents(line.expr, env.view.mapValues(backend.shape).toMap, sizes)
        node <- trace(line.expr, env, extents)
      yield Step(line, extents, node, backend.write(node.value, line.axes))

    Line.check(lines).flatMap { _ =>
      lines.zipWithIndex.foldLeft[Either[String, List[Step[In, T]]]](Right(Nil)) { case (acc, (line, n)) =>
        for
          done <- acc
          known = env ++ done.flatMap(s => s.line.name.map(_ -> s.result))
          next <- Line.within(n, lines.size)(step(line, known))
        yield done :+ next
      }
    }
  end traceLines

  /** Computes an expression, keeping the value of every part of it. */
  private[mathlify] def trace[In, T](expr: Core, env: Map[String, In], extents: Map[Axis, Int])(using backend: TensorBackend[In, T]): Either[String, Node[T]] =
    def go(e: Core): Either[String, Node[T]] = e match
      case Lit(v)               => Right(Node(e, Nil, backend.literal(v), Nil))
      case Var(name)            => Right(Node(e, Nil, backend.read(env(name), Nil), Nil))
      case Indexed(base, axes)  => Right(Node(e, axes.distinct, backend.read(env(base), axes), Nil))
      case SumOver(axis, inner) =>
        go(inner).map { body =>
          val all = if body.axes.contains(axis) then body.value else backend.repeat(body.value, axis, extents(axis))
          Node(e, body.axes.filterNot(_ == axis), backend.sum(all, axis), List(body))
        }
      case Unary(op, arg) =>
        for
          a <- go(arg)
          v <- backend.unary(op, a.value)
        yield Node(e, a.axes, v, List(a))
      case Binary(op, l, r) =>
        for
          a <- go(l)
          b <- go(r)
          v <- backend.binary(op, a.value, b.value)
        yield Node(e, (a.axes ++ b.axes).distinct, v, List(a, b))
      case Index(base, by) => Left(s"Looking up $base by $by is only supported by Core.lower")
    go(expr)
  end trace
end TensorBackend

/** The simplest possible [[TensorBackend]], for elements of any type, to check others against. Slow. */
class ReferenceBackend[A](using alg: MathTrig[A], compare: MathCompare[A]) extends TensorBackend[Tensor[A], ReferenceBackend.Named[A]]:
  import ReferenceBackend.Named

  /** Computes each element from the position on every axis. */
  private def tabulate(extents: List[(Axis, Int)])(f: Map[Axis, Int] => A): Named[A] =
    val names = extents.map(_._1)
    Named(extents, TensorEvaluator.positions(extents.map(_._2)).map(at => f(names.zip(at).toMap)).toVector)
  end tabulate

  private def union(as: Named[A]*): List[(Axis, Int)] = as.toList.flatMap(_.extents).distinct

  def shape(in: Tensor[A]): List[Int] = in.shape

  def fromElements(shape: List[Int], values: IndexedSeq[Double]): Tensor[A] = Tensor.Dense(shape, values.map(alg.fromDouble).toVector)

  def read(in: Tensor[A], axes: List[Axis]): Named[A] =
    tabulate(axes.zip(in.shape).distinct)(at => in(axes.map(at).toVector))

  def write(a: Named[A], axes: List[Axis]): Tensor[A] =
    val sizes = a.extents.toMap
    Tensor.Dense(axes.map(sizes), tabulate(axes.map(axis => axis -> sizes(axis)))(a.at).values)
  end write

  def axes(a: Named[A]): List[Axis] = a.extents.map(_._1)

  def literal(value: Double): Named[A] = Named(Nil, Vector(alg.fromDouble(value)))

  private def sequence(extents: List[(Axis, Int)], values: Vector[Either[String, A]]): Either[String, Named[A]] =
    values.collectFirst { case Left(m) => m }.toLeft(Named(extents, values.collect { case Right(v) => v }))

  def unary(op: UnaryOp, a: Named[A]): Either[String, Named[A]] = sequence(a.extents, a.values.map(op.applyTo(_)))

  def binary(op: BinaryOp, a: Named[A], b: Named[A]): Either[String, Named[A]] =
    val extents = union(a, b)
    val (names, sizes) = extents.unzip
    val positions = TensorEvaluator.positions(sizes).map(names.zip(_).toMap)
    sequence(extents, positions.map(at => op.applyTo(a.at(at), b.at(at))).toVector)
  end binary

  def sum(a: Named[A], axis: Axis): Named[A] =
    val size = a.extents.toMap.apply(axis)
    tabulate(a.extents.filterNot(_._1 == axis))(at => (0 until size).foldLeft(alg.zero)((total, i) => alg.plus(total, a.at(at.updated(axis, i)))))
  end sum

  def repeat(a: Named[A], axis: Axis, size: Int): Named[A] = tabulate(a.extents :+ (axis -> size))(a.at)

  def scatter(a: Named[A], from: List[Axis], to: List[Axis]): Named[A] =
    val sizes = a.extents.toMap
    tabulate(to.zip(from.map(sizes))) { at =>
      val positions = from.zip(to.map(at)).distinct
      if positions.size == a.extents.size then a.at(positions.toMap) else alg.zero
      end if
    }
  end scatter

  private def choose(a: Named[A], b: Named[A], yes: Named[A], no: Named[A])(test: (A, A) => Boolean): Named[A] =
    tabulate(union(a, b, yes, no))(at => if test(a.at(at), b.at(at)) then yes.at(at) else no.at(at))

  def ifLess(a: Named[A], b: Named[A], yes: Named[A], no: Named[A]): Named[A] = choose(a, b, yes, no)(compare.less)
  def ifEqual(a: Named[A], b: Named[A], yes: Named[A], no: Named[A]): Named[A] = choose(a, b, yes, no)(compare.equal)
end ReferenceBackend

object ReferenceBackend:
  /** An array with a size for each named axis, in row-major order. */
  case class Named[A](extents: List[(Axis, Int)], values: Vector[A]):
    /** The element at a position that may include axes this does not have. */
    def at(position: Map[Axis, Int]): A = values(extents.foldLeft(0) { case (offset, (axis, size)) => offset * size + position(axis) })
  end Named
end ReferenceBackend
