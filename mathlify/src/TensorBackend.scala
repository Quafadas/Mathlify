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

  /** `a * b`, except that a zero wins over an infinity or NaN. Gradients use it, as what has no effect has none, however steep the function. */
  def scale(a: T, b: T): Either[String, T] =
    val zero = literal(0)
    binary(BinaryOp.Mul, a, b).map(product => ifEqual(a, zero, zero, ifEqual(b, zero, zero, product)))
  end scale

  /** The largest element along an axis that `a` has, NaN if any of them is, or -∞ if there are none. */
  def max(a: T, axis: Axis): T

  /** `a * b` added up over `axes`, each of which `a` or `b` has, without computing every product first. This is for backends that have a matrix product.
    *
    * None if there is no better way than `binary` and `sum`. That has to be the answer if either has an infinite or NaN element, because gradients treat 0 times those specially.
    */
  def sumOfProducts(a: T, b: T, axes: List[Axis]): Option[T] = None

  /** Whether every element is known to be finite. Products of three or more factors are only computed in another order than written if so, because the order matters for infinities
    * and NaN. False is always a correct answer, and has to be the one for a value that will be computed later.
    */
  def isFinite(a: T): Boolean = false

  /** Copies of `a` along an axis that it does not have. */
  def repeat(a: T, axis: Axis, size: Int): T

  /** Rename the axes `from` to `to`. If an axis appears twice in `from`, as for `X_ii`, the result is 0 off the diagonal. `from` has every axis of `a`, and `to` has no repeats. */
  def scatter(a: T, from: List[Axis], to: List[Axis]): T

  /** `a` without `axis`, but with the axes of `at`, which has the position to take on `axis`: for `p_[i, t_i]`, a is p with the axes i and `axis`, and `at` is t with the axis i.
    *
    * If something in `at` isn't a position, the Left is only that number, in words. A value that will be computed later can't be checked.
    */
  def gather(a: T, axis: Axis, at: T): Either[String, T]

  /** The reverse of `gather`, for gradients: zeros with a new `axis` of this size, where each element of `a` is added at its position in `at`, and everything along `over` is added
    * up. `a` has every axis of `at`, and those `over` are some of them. The positions have been checked by `gather`.
    */
  def spread(a: T, axis: Axis, size: Int, at: T, over: List[Axis]): T

  /** For each element, `yes` where a < b and `no` elsewhere, including where either is NaN. */
  def ifLess(a: T, b: T, yes: T, no: T): T

  /** For each element, `yes` where a = b and `no` elsewhere, including where either is NaN. */
  def ifEqual(a: T, b: T, yes: T, no: T): T
end TensorBackend

object TensorBackend:
  /** Backends for other types of array bring their own. */
  given reference[A](using MathTrig[A], MathCompare[A]): ReferenceBackend[A] = ReferenceBackend[A]

  /** A computed subexpression. Its axes are the free indices of `expr`, some of which `value` may lack if it is constant along them. */
  private[mathlify] case class Node[T](expr: Core, axes: List[Axis], value: T, args: List[Node[T]], rule: Rule = Rule.Plain)

  /** How a node was computed from its `args`. */
  private[mathlify] enum Rule:
    /** By the outermost operation of `expr`. */
    case Plain

    /** All at once, as the product of two arguments summed over `axes`. */
    case SumOfProducts(axes: List[Axis])

    /** As the logarithm of the sum of `e^z` over `axes`, where z is the only argument. */
    case LogSumExp(axes: List[Axis])

    /** As a [[Core.Lookup]] in an array of this shape. The arguments are the arrays of positions. */
    case Lookup(shape: List[Int])
  end Rule

  /** The axes with which to read the array of a [[Core.Lookup]]. The ones to look something up on get a name that no index has. */
  private[mathlify] def axesToRead(at: List[Position]): List[Axis] = at.zipWithIndex.map {
    case (Position.Along(axis), _) => axis
    case (Position.From(_, _), k)  => Axis(k.toString, -2)
  }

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
    /** The sums that `e` starts with, given the value of what they add up. */
    def addUp(e: Core, body: Node[T]): Node[T] = e match
      case SumOver(axis, inner) if e != body.expr =>
        val arg = addUp(inner, body)
        val all = if backend.axes(arg.value).contains(axis) then arg.value else backend.repeat(arg.value, axis, extents(axis))
        Node(e, arg.axes.filterNot(_ == axis), backend.sum(all, axis), List(arg))
      case _ => body

    def logSumExp(e: Core, over: List[Axis], z: Node[T]): Either[String, Node[T]] =
      val zero = backend.literal(0)
      val all = over.filterNot(backend.axes(z.value).contains).foldLeft(z.value)((a, axis) => backend.repeat(a, axis, extents(axis)))
      val largest = over.foldLeft(all)(backend.max)
      for
        // Infinities can't be taken out of the sum, and don't need to be
        difference <- backend.binary(BinaryOp.Sub, largest, largest)
        out = backend.ifEqual(difference, zero, largest, zero)
        smaller <- backend.binary(BinaryOp.Sub, all, out)
        exp <- backend.unary(UnaryOp.Exp, smaller)
        log <- backend.unary(UnaryOp.Log, over.foldLeft(exp)(backend.sum))
        value <- backend.binary(BinaryOp.Add, out, log)
      yield Node(e, z.axes.filterNot(over.contains), value, List(z), Rule.LogSumExp(over))
      end for
    end logSumExp

    /** The product of two nodes, summed over some axes. */
    def multiply(over: List[Axis], a: Node[T], b: Node[T]): Either[String, Node[T]] =
      val body = Binary(BinaryOp.Mul, a.expr, b.expr)
      val e = over.foldRight[Core](body)(SumOver(_, _))
      val present = backend.axes(a.value) ++ backend.axes(b.value)
      val axes = (a.axes ++ b.axes).distinct
      Option.when(over.nonEmpty && over.forall(present.contains))(over).flatMap(backend.sumOfProducts(a.value, b.value, _)) match
        case Some(v) => Right(Node(e, axes.filterNot(over.contains), v, List(a, b), Rule.SumOfProducts(over)))
        case None    => backend.binary(BinaryOp.Mul, a.value, b.value).map(v => addUp(e, Node(body, axes, v, List(a, b))))
      end match
    end multiply

    /** In the order that takes the least work. */
    def sumOfProducts(e: Core): Either[String, Node[T]] =
      val (written, exprs) = ProductOrder.written(e)
      def compute(order: ProductOrder, factors: Vector[Node[T]]): Either[String, Node[T]] = order match
        case ProductOrder.Factor(n)               => Right(factors(n))
        case ProductOrder.Pair(over, left, right) =>
          for
            a <- compute(left, factors)
            b <- compute(right, factors)
            node <- multiply(over, a, b)
          yield node
      for
        factors <- exprs.foldLeft[Either[String, Vector[Node[T]]]](Right(Vector.empty))((acc, factor) => acc.flatMap(done => go(factor).map(done :+ _)))
        cheaper = ProductOrder.cheaper(written, factors.map(_.axes.toSet), extents).filter(_ => factors.forall(f => backend.isFinite(f.value)))
        reordered <- cheaper.fold(Right(None))(compute(_, factors).map(Some(_)))
        // Something in between can be out of range in one order but not in the other
        node <- reordered.filter(n => backend.isFinite(n.value)).fold(compute(written, factors))(Right(_))
      yield node
      end for
    end sumOfProducts

    def go(e: Core): Either[String, Node[T]] = e match
      case Lit(v)              => Right(Node(e, Nil, backend.literal(v), Nil))
      case Count(axes)         => TensorEvaluator.count(axes, extents).map(n => Node(e, Nil, backend.literal(n), Nil))
      case Var(name)           => Right(Node(e, Nil, backend.read(env(name), Nil), Nil))
      case Indexed(base, axes) => Right(Node(e, axes.distinct, backend.read(env(base), axes), Nil))
      case Lookup(base, at)    =>
        val shape = backend.shape(env(base))
        val axes = axesToRead(at)
        val positions = at.collect {
          case Position.From(name, Nil)  => Node(Var(name), Nil, backend.read(env(name), Nil), Nil)
          case Position.From(name, axes) => Node(Indexed(name, axes), axes.distinct, backend.read(env(name), axes), Nil)
        }
        val places = at.zip(axes).zipWithIndex.collect { case ((Position.From(name, _), axis), k) => (name, axis, k) }
        places
          .zip(positions)
          .foldLeft[Either[String, T]](Right(backend.read(env(base), axes))) { case (acc, ((name, axis, k), by)) =>
            acc.flatMap(a => backend.gather(a, axis, by.value).left.map(TensorEvaluator.badPosition(_, name, base, k, shape(k))))
          }
          .map(Node(e, freeAxes(e), _, positions, Rule.Lookup(shape)))
      case SumOver(_, _) =>
        ProductOrder.sums(e) match
          case (_, Binary(BinaryOp.Mul, _, _)) => sumOfProducts(e)
          case (_, body)                       => go(body).map(addUp(e, _))
      case Softmax.LogSumExp(over, z) => go(z).flatMap(logSumExp(e, over, _))
      case Unary(op, arg)             =>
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
    go(Softmax.rewrite(expr))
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

  def max(a: Named[A], axis: Axis): Named[A] =
    val size = a.extents.toMap.apply(axis)
    tabulate(a.extents.filterNot(_._1 == axis)) { at =>
      (0 until size).map(i => a.at(at.updated(axis, i))).foldLeft(alg.fromDouble(Double.NegativeInfinity))((m, v) => if compare.less(m, v) || !compare.equal(v, v) then v else m)
    }
  end max

  def repeat(a: Named[A], axis: Axis, size: Int): Named[A] = tabulate(a.extents :+ (axis -> size))(a.at)

  def scatter(a: Named[A], from: List[Axis], to: List[Axis]): Named[A] =
    val sizes = a.extents.toMap
    tabulate(to.zip(from.map(sizes))) { at =>
      val positions = from.zip(to.map(at)).distinct
      if positions.size == a.extents.size then a.at(positions.toMap) else alg.zero
      end if
    }
  end scatter

  def gather(a: Named[A], axis: Axis, at: Named[A]): Either[String, Named[A]] =
    val size = a.extents.toMap.apply(axis)
    val found = at.copy(values = at.values.map(position(_, size)))
    at.values.find(position(_, size) < 0).map(TensorEvaluator.inWords).toLeft {
      tabulate((a.extents.filterNot(_._1 == axis) ++ at.extents).distinct)(place => a.at(place.updated(axis, found.at(place))))
    }
  end gather

  def spread(a: Named[A], axis: Axis, size: Int, at: Named[A], over: List[Axis]): Named[A] =
    val (summed, kept) = a.extents.partition((other, _) => over.contains(other))
    val found = at.copy(values = at.values.map(position(_, size)))
    tabulate(kept :+ (axis -> size)) { place =>
      TensorEvaluator.positions(summed.map(_._2)).map(place ++ summed.map(_._1).zip(_)).filter(found.at(_) == place(axis)).map(a.at).foldLeft(alg.zero)(alg.plus)
    }
  end spread

  /** The whole number that `value` is equal to, or -1 if it isn't a position on an axis of this size. */
  private def position(value: A, size: Int): Int = (0 until size).indexWhere(i => compare.equal(alg.fromDouble(i), value))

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
