package mathlify

import Core.*
import vecxt.all.*

/** Evaluates and differentiates expressions with indices on vecxt's `NDArray`.
  *
  * {{{
  * import mathlify.VecxtBackend.given
  *
  * TensorReverseDiff.gradient(expr, Map("A" -> a, "x" -> x, "y" -> y))
  * }}}
  *
  * Written to be simple rather than as fast as possible: arrays are expanded to the same shape before they are combined. Only sums of products, such as `sum_j A_ij B_jk`, are
  * treated specially, because computing every product first would need far more memory than the result.
  */
object VecxtBackend extends TensorBackend[NDArray[Double], VecxtBackend.Named]:

  /** An array with a name for each axis, all different. */
  case class Named(axes: List[Axis], array: NDArray[Double])

  given backend: TensorBackend[NDArray[Double], Named] = this

  def shape(in: NDArray[Double]): List[Int] = in.shape.toList

  def fromElements(shape: List[Int], values: IndexedSeq[Double]): NDArray[Double] =
    val rowMajor = Tensor.Dense(shape, values.toVector)
    stored(shape, positions(shape).map(at => rowMajor(at.toVector)).toArray)
  end fromElements

  def read(in: NDArray[Double], axes: List[Axis]): Named =
    val names = axes.distinct
    if names.size == axes.size then Named(axes, in)
    else
      // A step along the diagonal is a step along each of the axes
      def total(name: Axis, steps: Array[Int]) = axes.zip(steps).collect { case (`name`, step) => step }.sum
      val shape = names.map(name => in.shape(axes.indexOf(name)))
      // vecxt has no views without elements
      val diagonal = if shape.contains(0) then stored(shape, Array.empty) else NDArray(in.data, shape.toArray, names.map(total(_, in.strides)).toArray, in.offset)
      Named(names, diagonal)
    end if
  end read

  /** Every position in an array of this shape, in the order in which vecxt stores them: the first axis varies fastest. */
  private def positions(shape: List[Int]): Iterator[List[Int]] = TensorEvaluator.positions(shape.reverse).map(_.reverse)

  /** An array of elements that are already in the order in which vecxt stores them. */
  private def stored(shape: List[Int], elements: Array[Double]): NDArray[Double] =
    if shape.isEmpty then NDArray.scalar(elements(0)) else NDArray(elements, shape.toArray)

  def write(a: Named, axes: List[Axis]): NDArray[Double] =
    val arranged = arrange(a, axes, Map.empty)
    stored(arranged.shape.toList, arranged.toArray) // a copy, so that changing the result in place can't change an input
  end write

  def axes(a: Named): List[Axis] = a.axes

  def literal(value: Double): Named = Named(Nil, NDArray.scalar(value))

  // ── Combining arrays ──────────────────────────────────────────────────────

  /** `a` with exactly these axes, in this order. Any that it lacks are added with their size from `extents`, repeating it. */
  private def arrange(a: Named, axes: List[Axis], extents: Map[Axis, Int]): NDArray[Double] =
    val present = axes.filter(a.axes.contains)
    val reordered = if present == a.axes then a.array else a.array.transpose(present.map(a.axes.indexOf(_)).toArray)
    val expanded = axes.zipWithIndex.foldLeft(reordered) { case (array, (axis, k)) => if a.axes.contains(axis) then array else array.unsqueeze(k) }
    val sizes = a.axes.zip(a.array.shape).toMap
    expanded.broadcastTo(axes.map(axis => sizes.getOrElse(axis, extents(axis))).toArray)
  end arrange

  /** Give all of these the same axes. */
  private def align(as: Named*): (List[Axis], Seq[NDArray[Double]]) =
    val extents = as.flatMap(a => a.axes.zip(a.array.shape)).toMap
    val axes = as.toList.flatMap(_.axes).distinct
    (axes, as.map(arrange(_, axes, extents)))
  end align

  def unary(op: UnaryOp, a: Named): Either[String, Named] =
    val result = op match
      case UnaryOp.Neg                => Right(a.array.neg)
      case UnaryOp.Exp                => Right(a.array.exp)
      case UnaryOp.Log                => Right(a.array.log)
      case UnaryOp.Sqrt               => Right(a.array.sqrt)
      case UnaryOp.Tanh               => Right(a.array.tanh)
      case UnaryOp.Abs | UnaryOp.Norm => Right(a.array.abs)
      case _                          => elementwise(a.array.shape, a.array.toArray.map(op.applyTo(_))) // vecxt doesn't have these
    result.map(Named(a.axes, _))
  end unary

  def binary(op: BinaryOp, a: Named, b: Named): Either[String, Named] = (op, number(a), number(b)) match
    // vecxt can combine an array with a number without expanding the number to an array first
    case (BinaryOp.Add, _, Some(n)) => Right(Named(a.axes, a.array + n))
    case (BinaryOp.Sub, _, Some(n)) => Right(Named(a.axes, a.array - n))
    case (BinaryOp.Mul, _, Some(n)) => Right(Named(a.axes, a.array * n))
    case (BinaryOp.Div, _, Some(n)) => Right(Named(a.axes, a.array / n))
    // Much faster than vecxt's general power. Gradients use them too, as the slope of a^2 is 2 a^1
    case (BinaryOp.Pow, _, Some(0)) => Right(Named(a.axes, stored(a.array.shape.toList, Array.fill(a.array.shape.product)(1.0)))) // also for NaN
    case (BinaryOp.Pow, _, Some(1)) => Right(a)
    case (BinaryOp.Pow, _, Some(2)) => Right(Named(a.axes, a.array * a.array))
    case (BinaryOp.Pow, _, Some(3)) => Right(Named(a.axes, a.array * a.array * a.array))
    case (BinaryOp.Pow, _, Some(n)) => Right(Named(a.axes, stored(a.array.shape.toList, a.array.toArray ** n)))
    case (BinaryOp.Add, Some(n), _) => Right(Named(b.axes, b.array + n))
    case (BinaryOp.Sub, Some(n), _) => Right(Named(b.axes, n - b.array))
    case (BinaryOp.Mul, Some(n), _) => Right(Named(b.axes, b.array * n))
    case (BinaryOp.Div, Some(n), _) => Right(Named(b.axes, n / b.array))
    case _                          =>
      val (axes, arrays) = align(a, b)
      val (l, r) = (arrays(0), arrays(1))
      val result = op match
        case BinaryOp.Add => Right(l + r)
        case BinaryOp.Sub => Right(l - r)
        case BinaryOp.Mul => Right(l * r)
        case BinaryOp.Div => Right(l / r)
        case _            => elementwise(l.shape, l.toArray.zip(r.toArray).map(op.applyTo(_, _)))
      result.map(Named(axes, _))
  end binary

  /** The value of `a` if it has no axes. */
  private def number(a: Named): Option[Double] = Option.when(a.axes.isEmpty)(a.array.data(a.array.offset))

  override def scale(a: Named, b: Named): Either[String, Named] =
    val (axes, arrays) = align(a, b)
    val (l, r) = (arrays(0).toArray, arrays(1).toArray)
    val product = l * r
    product.`zeroWhere!`(l, 0, ComparisonOp.EQ)
    product.`zeroWhere!`(r, 0, ComparisonOp.EQ)
    Right(Named(axes, stored(arrays(0).shape.toList, product)))
  end scale

  private def elementwise(shape: Array[Int], values: Array[Either[String, Double]]): Either[String, NDArray[Double]] =
    values.collectFirst { case Left(m) => m }.toLeft(stored(shape.toList, values.collect { case Right(v) => v }))

  def sum(a: Named, axis: Axis): Named = sumAll(a, List(axis))

  private def sumAll(a: Named, axes: List[Axis]): Named =
    if a.axes.nonEmpty && a.axes.forall(axes.contains) then literal(a.array.sum)
    else axes.foldLeft(a)((a, axis) => Named(a.axes.filterNot(_ == axis), a.array.sum(a.axes.indexOf(axis))))

  def max(a: Named, axis: Axis): Named = Named(a.axes.filterNot(_ == axis), a.array.max(a.axes.indexOf(axis)))

  /** As a product of two matrices: the rows of the first are everything that only `a` has, and the columns of the second everything that only `b` has. */
  override def sumOfProducts(a: Named, b: Named, axes: List[Axis]): Option[Named] =
    val (inner, along) = a.axes.filter(b.axes.contains).partition(axes.contains)
    // With an axis that both have and that stays, it isn't one matrix product but many
    if along.nonEmpty then None
    else
      val (l, r) = (sumAll(a, axes.filterNot(b.axes.contains)), sumAll(b, axes.filterNot(a.axes.contains)))
      def sizes(of: Named, axes: List[Axis]) = axes.map(axis => of.array.shape(of.axes.indexOf(axis)))
      val (rows, columns) = (l.axes.filterNot(inner.contains), r.axes.filterNot(inner.contains))
      val shape = sizes(l, rows) ++ sizes(r, columns)
      Option.when(isFinite(l.array) && isFinite(r.array)) {
        val product =
          if shape.contains(0) || sizes(l, inner).contains(0) then new Array[Double](shape.product)
          else (matrix(l, rows, inner) @@ matrix(r, inner, columns)).data
        Named(rows ++ columns, stored(shape, product))
      }
    end if
  end sumOfProducts

  override def isFinite(a: Named): Boolean = isFinite(a.array)

  /** An infinite or NaN element makes the sum infinite or NaN. So can large finite ones, but then the only cost is a slower calculation. */
  private def isFinite(a: NDArray[Double]): Boolean =
    val total = a.sum
    total - total == 0 // the difference is NaN for an infinity
  end isFinite

  /** `a` as a matrix whose rows are every position along `rows`, and likewise for `columns`. Its elements are only copied if they are not already in order. */
  private def matrix(a: Named, rows: List[Axis], columns: List[Axis]): NDArray[Double] =
    val arranged = arrange(a, rows ++ columns, Map.empty)
    if rows.size == 1 && columns.size == 1 then arranged
    else
      val shape = Array(arranged.shape.take(rows.size).product, arranged.shape.drop(rows.size).product)
      NDArray(if arranged.isColMajor then arranged.data else arranged.toArray, shape)
    end if
  end matrix

  def repeat(a: Named, axis: Axis, size: Int): Named =
    val axes = a.axes :+ axis
    Named(axes, arrange(a, axes, Map(axis -> size)))
  end repeat

  def scatter(a: Named, from: List[Axis], to: List[Axis]): Named =
    val renamed = Named(a.axes.map(axis => to(from.indexOf(axis))), a.array)
    if renamed.axes.size == to.size then renamed
    else
      val shape = from.map(axis => a.array.shape(a.axes.indexOf(axis)))
      val elements = positions(shape).map { at =>
        val position = from.zip(at).distinct.toMap
        val onDiagonal = from.zip(at).forall((axis, i) => position(axis) == i)
        if onDiagonal then a.array.data(a.array.offset + a.axes.zip(a.array.strides).map((axis, step) => position(axis) * step).sum) else 0.0
        end if
      }
      Named(to, stored(shape, elements.toArray))
    end if
  end scatter

  def gather(a: Named, axis: Axis, at: Named): Either[String, Named] =
    val size = a.array.shape(a.axes.indexOf(axis))
    at.array.toArray.find(v => !(v >= 0 && v < size && v == v.toInt)).map(TensorEvaluator.inWords).toLeft {
      val rest = a.axes.filterNot(_ == axis)
      val axes = rest ++ at.axes.filterNot(rest.contains)
      val sizes = (at.axes.zip(at.array.shape) ++ a.axes.zip(a.array.shape)).toMap
      val shape = axes.map(sizes)
      val elements = new Array[Double](shape.product)
      val (from, by, step) = (a.array.data, at.array.data, steps(a)(axis))
      var next = 0
      walk(shape.toArray, axes.map(steps(a)).toArray, axes.map(steps(at)).toArray, a.array.offset, at.array.offset) { (i, j) =>
        elements(next) = from(i + by(j).toInt * step)
        next += 1
      }
      Named(axes, stored(shape, elements))
    }
  end gather

  def spread(a: Named, axis: Axis, size: Int, at: Named, over: List[Axis]): Named =
    val sizes = a.axes.zip(a.array.shape).toMap
    val kept = a.axes.filterNot(over.contains)
    val shape = kept.map(sizes) :+ size
    val elements = new Array[Double](shape.product)
    // Where to add an element: how far a step along each axis goes in the result
    val strides = shape.scanLeft(1)(_ * _)
    val target = kept.zip(strides).toMap.withDefaultValue(0)
    val step = strides(kept.size)
    val from = a.array.toArray // in the order of the walk
    val by = at.array.data
    var next = 0
    walk(a.array.shape, a.axes.map(target).toArray, a.axes.map(steps(at)).toArray, 0, at.array.offset) { (i, j) =>
      elements(i + by(j).toInt * step) += from(next)
      next += 1
    }
    Named(kept :+ axis, stored(shape, elements))
  end spread

  /** How far a step along an axis goes in the data of `a`, which is constant along any that it doesn't have. */
  private def steps(a: Named): Map[Axis, Int] = a.axes.zip(a.array.strides).toMap.withDefaultValue(0)

  /** Visit every position of an array of this shape, with the first axis varying fastest, giving where that is in two others that are lined up with it. */
  private inline def walk(shape: Array[Int], stepsA: Array[Int], stepsB: Array[Int], startA: Int, startB: Int)(inline visit: (Int, Int) => Unit): Unit =
    val at = new Array[Int](shape.length)
    var (a, b, left) = (startA, startB, shape.product)
    while left > 0 do
      visit(a, b)
      left -= 1
      var (k, carry) = (0, true)
      while carry && k < shape.length do
        at(k) += 1
        a += stepsA(k)
        b += stepsB(k)
        carry = at(k) == shape(k)
        if carry then
          a -= shape(k) * stepsA(k)
          b -= shape(k) * stepsB(k)
          at(k) = 0
          k += 1
        end if
      end while
    end while
  end walk

  def ifLess(a: Named, b: Named, yes: Named, no: Named): Named = choose(a, b, yes, no)(_ < _)
  def ifEqual(a: Named, b: Named, yes: Named, no: Named): Named = choose(a, b, yes, no)(_ =:= _)

  private def choose(a: Named, b: Named, yes: Named, no: Named)(test: (NDArray[Double], NDArray[Double]) => NDArray[Boolean]): Named =
    val (axes, arrays) = align(a, b, yes, no)
    Named(axes, where(test(arrays(0), arrays(1)), arrays(2), arrays(3)))
  end choose
end VecxtBackend
