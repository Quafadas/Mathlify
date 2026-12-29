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
      Named(names, copy(in, shape, names.map(total(_, in.strides))))
    end if
  end read

  /** The elements at these steps from the first one, without any overlap with `in`. */
  private def copy(in: NDArray[Double], shape: List[Int], strides: List[Int]): NDArray[Double] =
    val (sizes, steps, data) = (shape.toArray, strides.toArray, in.data)
    val elements = new Array[Double](sizes.product)

    // Fills everything along the axes up to this one, and returns the position after that
    def fill(axis: Int, from: Int, to: Int): Int =
      if axis < 0 then
        elements(to) = data(from)
        to + 1
      else
        val (size, step) = (sizes(axis), steps(axis))
        var next = to
        var i = 0
        if axis == 0 then
          while i < size do
            elements(next) = data(from + i * step)
            next += 1
            i += 1
          end while
        else
          while i < size do
            next = fill(axis - 1, from + i * step, next)
            i += 1
          end while
        end if
        next
      end if
    end fill
    if elements.nonEmpty then fill(sizes.length - 1, in.offset, 0)
    end if
    stored(shape, elements)
  end copy

  /** Every position in an array of this shape, in the order in which vecxt stores them: the first axis varies fastest. */
  private def positions(shape: List[Int]): Iterator[List[Int]] = TensorEvaluator.positions(shape.reverse).map(_.reverse)

  /** An array of elements that are already in the order in which vecxt stores them. */
  private def stored(shape: List[Int], elements: Array[Double]): NDArray[Double] =
    if shape.isEmpty then NDArray.scalar(elements(0)) else NDArray(elements, shape.toArray)

  def write(a: Named, axes: List[Axis]): NDArray[Double] =
    val arranged = arrange(a, axes, Map.empty)
    copy(arranged, arranged.shape.toList, arranged.strides.toList) // so that changing the result in place can't change an input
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

  def binary(op: BinaryOp, a: Named, b: Named): Either[String, Named] =
    val (axes, arrays) = align(a, b)
    val (l, r) = (arrays(0), arrays(1))
    val result = op match
      case BinaryOp.Add => Right(l + r)
      case BinaryOp.Sub => Right(l - r)
      case BinaryOp.Mul => Right(l * r)
      case BinaryOp.Div => Right(l / r)
      case BinaryOp.Pow => Right(power(l, r))
      case _            => elementwise(l.shape, l.toArray.zip(r.toArray).map(op.applyTo(_, _)))
    result.map(Named(axes, _))
  end binary

  private def power(a: NDArray[Double], b: NDArray[Double]): NDArray[Double] =
    val (bases, exponents) = (a.toArray, b.toArray)
    val elements = new Array[Double](bases.length)
    var k = 0
    while k < elements.length do
      elements(k) = math.pow(bases(k), exponents(k))
      k += 1
    end while
    stored(a.shape.toList, elements)
  end power

  /** The same as by default, but in one pass. */
  override def scale(a: Named, b: Named): Either[String, Named] =
    val (axes, arrays) = align(a, b)
    val (l, r) = (arrays(0).toArray, arrays(1).toArray)
    val elements = new Array[Double](l.length)
    var k = 0
    while k < l.length do
      if l(k) != 0 && r(k) != 0 then elements(k) = l(k) * r(k)
      end if
      k += 1
    end while
    Right(Named(axes, stored(arrays(0).shape.toList, elements)))
  end scale

  private def elementwise(shape: Array[Int], values: Array[Either[String, Double]]): Either[String, NDArray[Double]] =
    values.collectFirst { case Left(m) => m }.toLeft(stored(shape.toList, values.collect { case Right(v) => v }))

  def sum(a: Named, axis: Axis): Named = Named(a.axes.filterNot(_ == axis), a.array.sum(a.axes.indexOf(axis)))

  def max(a: Named, axis: Axis): Named =
    val size = a.array.shape(a.axes.indexOf(axis))
    val rest = a.axes.filterNot(_ == axis)
    val elements = arrange(a, axis :: rest, Map.empty).toArray
    val shape = rest.map(other => a.array.shape(a.axes.indexOf(other)))
    val largest = Array.fill(shape.product)(Double.NegativeInfinity)
    for k <- largest.indices; i <- 0 until size do if elements(k * size + i) > largest(k) then largest(k) = elements(k * size + i)
    end for
    Named(rest, stored(shape, largest))
  end max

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
      val (left, right) = (arrange(l, rows ++ inner, Map.empty).toArray, arrange(r, inner ++ columns, Map.empty).toArray)
      Option.when(isFinite(left) && isFinite(right)) {
        val elements = matrixProduct(left, right, sizes(l, rows).product, sizes(l, inner).product, sizes(r, columns).product)
        Named(rows ++ columns, stored(shape, elements))
      }
    end if
  end sumOfProducts

  private def isFinite(elements: Array[Double]): Boolean =
    var k = 0
    while k < elements.length && elements(k) - elements(k) == 0 do k += 1 // the difference is NaN for an infinity
    end while
    k == elements.length
  end isFinite

  private def sumAll(a: Named, axes: List[Axis]): Named = axes.foldLeft(a)(sum)

  /** All three matrices are stored a column at a time. */
  private def matrixProduct(a: Array[Double], b: Array[Double], rows: Int, inner: Int, columns: Int): Array[Double] =
    if rows == 0 || inner == 0 || columns == 0 then new Array[Double](rows * columns)
    else quietly(NDArray(a, Array(rows, inner)) @@ NDArray(b, Array(inner, columns))).data

  /** In JavaScript, vecxt prints a warning that it is slow for every matrix product, which would be thousands of lines while training. */
  private def quietly[A](calculation: => A): A = Console.withOut(java.io.OutputStream.nullOutputStream())(calculation)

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

  def ifLess(a: Named, b: Named, yes: Named, no: Named): Named = choose(a, b, yes, no)(_ < _)
  def ifEqual(a: Named, b: Named, yes: Named, no: Named): Named = choose(a, b, yes, no)(_ =:= _)

  private def choose(a: Named, b: Named, yes: Named, no: Named)(test: (NDArray[Double], NDArray[Double]) => NDArray[Boolean]): Named =
    val (axes, arrays) = align(a, b, yes, no)
    Named(axes, where(test(arrays(0), arrays(1)), arrays(2), arrays(3)))
  end choose
end VecxtBackend
