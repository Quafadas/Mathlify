package mathlify

import Core.*
import TensorBackend.{Node, Rule}
import scala.util.boundary
import scala.util.boundary.break

/** Reverse-mode automatic differentiation of expressions with indices, on any [[TensorBackend]].
  *
  * Going back from the result, each part of the expression gets an adjoint: the derivative of the result by each of its elements. Two rules are specific to indices:
  *
  *   - a sum passes its adjoint on unchanged to everything it adds up. That needs no work if the index is used, as a value without an axis is constant along it
  *   - something without some axis was used once for each position on that axis, so its adjoint is summed over it
  *
  * The slopes, including those at kinks and poles, are the same as in [[ReverseDiff]].
  */
object TensorReverseDiff:

  /** @param partials
    *   for each variable, the derivatives by its elements, with the same shape as the variable
    */
  case class Gradient[In](value: In, partials: Map[String, In])

  /** The value and gradient of an expression whose result is a number, such as `sum_i (y_i - sum_j A_ij x_j)^2`.
    *
    * @param sizes
    *   as in [[TensorEvaluator.eval]]
    * @param wrt
    *   the variables to differentiate by. By default, all of them. Nothing is computed for parts of the expression that use none of these.
    */
  def gradient[In, T](expr: Core, env: Map[String, In], sizes: Map[String, Int] = Map.empty, wrt: Option[Set[String]] = None)(using
      backend: TensorBackend[In, T]
  ): Either[String, Gradient[In]] =
    gradientLines(List(Line(expr)), env, sizes, wrt).map(g => Gradient(g.value, g.partials))

  /** @param values
    *   the value of every line
    * @param partials
    *   the derivatives of the last line, as in [[Gradient]]
    */
  case class LinesGradient[In](values: List[In], partials: Map[String, In]):
    def value: In = values.last
  end LinesGradient

  /** The same for a calculation in several steps, the last of which gives a number. Each line is computed and differentiated once, however often it is used.
    *
    * @param wrt
    *   the variables to differentiate by, which can't be names that the lines define. By default, all of them.
    */
  def gradientLines[In, T](lines: List[Line], env: Map[String, In], sizes: Map[String, Int] = Map.empty, wrt: Option[Set[String]] = None)(using
      backend: TensorBackend[In, T]
  ): Either[String, LinesGradient[In]] =
    val used = Line.freeVars(lines)
    // Moving a position a little has no meaning, so by default there is no gradient by one
    val positions = lines.flatMap(line => Core.positions(line.expr)).toSet
    val variables = wrt.fold(used.filterNot(positions))(names => used.filter(names))
    for
      _ <- Line.check(lines)
      _ <- wrt.flatMap(_.find(!used.contains(_))).map(name => s"$name is not in the expression").toLeft(())
      _ <- Line.within(lines.size - 1, lines.size)(checkScalar(lines.last))
      steps <- TensorBackend.traceLines(lines, env, sizes)
      adjoints <- backwardLines(steps, variables.toSet)
    yield
      val partials = variables.map { name =>
        val shape = backend.shape(env(name))
        val axes = positional(shape.size)
        val adjoint = adjoints.getOrElse(name, axes.zip(shape).foldLeft(backend.literal(0)) { case (zero, (axis, size)) => backend.repeat(zero, axis, size) })
        name -> backend.write(adjoint, axes)
      }
      LinesGradient(steps.map(_.result), partials.toMap)
    end for
  end gradientLines

  private def checkScalar(line: Line): Either[String, Unit] = freeAxes(line.expr) match
    case Nil  => Right(())
    case axes => Left(s"Only a number can be differentiated, but the result has the indices ${axes.map(_.name).mkString("(", ", ", ")")}. Sum over them first")

  /** The adjoint of each variable that the last line depends on, with `positional` axes. */
  private def backwardLines[In, T](steps: List[TensorBackend.Step[In, T]], variables: Set[String])(using backend: TensorBackend[In, T]): Either[String, Map[String, T]] =
    // Everything that varies: the variables, and the lines that depend on them
    val varying = steps.foldLeft(variables)((names, step) => if freeVars(step.line.expr).exists(names) then names ++ step.line.name else names)
    val last = steps.size - 1
    steps.zipWithIndex.foldRight[Either[String, Map[String, T]]](Right(Map.empty)) { case ((step, n), acc) =>
      acc.flatMap { adjoints =>
        val adjoint =
          if n == last then Some(backend.literal(1))
          else step.line.name.flatMap(adjoints.get).map(backend.scatter(_, positional(step.line.axes.size), step.line.axes))
        adjoint.fold(Right(adjoints)) { a =>
          Line.within(n, steps.size)(backward(step.node, a, varying, step.extents)).flatMap { more =>
            more.foldLeft[Either[String, Map[String, T]]](Right(adjoints)) { case (all, (name, b)) =>
              all.flatMap(m => m.get(name).fold(Right(b))(a => backend.binary(BinaryOp.Add, a, b)).map(m.updated(name, _)))
            }
          }
        }
      }
    }
  end backwardLines

  /** Names for the axes of a variable itself, as each use of it can have different indices. */
  private def positional(rank: Int): List[Axis] = List.tabulate(rank)(k => Axis(k.toString, -1))

  /** The adjoint of each variable that `root` depends on, with `positional` axes, given that of `root`. */
  private def backward[In, T](root: Node[T], start: T, variables: Set[String], extents: Map[Axis, Int])(using backend: TensorBackend[In, T]): Either[String, Map[String, T]] =
    boundary:
      def get[X](result: Either[String, X]): X = result.fold(m => break(Left(m)), identity)
      def num(v: Double): T = backend.literal(v)
      def fn(op: UnaryOp, a: T): T = get(backend.unary(op, a))
      def neg(a: T): T = fn(UnaryOp.Neg, a)
      extension (a: T)
        def +(b: T): T = get(backend.binary(BinaryOp.Add, a, b))
        def -(b: T): T = get(backend.binary(BinaryOp.Sub, a, b))
        def *(b: T): T = get(backend.binary(BinaryOp.Mul, a, b))
        def /(b: T): T = get(backend.binary(BinaryOp.Div, a, b))
      end extension
      val (zero, half, one, two) = (num(0), num(0.5), num(1), num(2))

      def scale(adjoint: T, slope: T): T = get(backend.scale(adjoint, slope))

      def slope(op: UnaryOp, a: T, value: T): T = op match
        case UnaryOp.Neg => num(-1)
        case UnaryOp.Sin => fn(UnaryOp.Cos, a)
        case UnaryOp.Cos => neg(fn(UnaryOp.Sin, a))
        case UnaryOp.Tan =>
          val c = fn(UnaryOp.Cos, a)
          one / (c * c)
        case UnaryOp.Exp                                 => value
        case UnaryOp.Log                                 => one / a
        case UnaryOp.Sqrt                                => one / (two * value)
        case UnaryOp.Sinh                                => fn(UnaryOp.Cosh, a)
        case UnaryOp.Cosh                                => fn(UnaryOp.Sinh, a)
        case UnaryOp.Tanh                                => one - value * value
        case UnaryOp.Arcsin                              => one / fn(UnaryOp.Sqrt, one - a * a)
        case UnaryOp.Arccos                              => num(-1) / fn(UnaryOp.Sqrt, one - a * a)
        case UnaryOp.Arctan                              => one / (one + a * a)
        case UnaryOp.Abs | UnaryOp.Norm                  => fn(UnaryOp.Sign, a) // 0 at 0, where |a| has a kink
        case UnaryOp.Floor | UnaryOp.Ceil | UnaryOp.Sign => break(Left(StepFunction.noGradient(op.name)))
        case UnaryOp.Gamma                               => break(Left("The gradient of Gamma and factorials is not supported for tensors yet"))

      def left(op: BinaryOp, adjoint: T, a: T, b: T): T = op match
        case BinaryOp.Add | BinaryOp.Sub | BinaryOp.Mod => adjoint
        case BinaryOp.Mul                               => scale(adjoint, b) // but see `across`
        case BinaryOp.Div                               => backend.ifEqual(adjoint, zero, zero, adjoint / b)
        case BinaryOp.Pow                               => scale(adjoint, backend.ifEqual(b, zero, zero, b * get(backend.binary(BinaryOp.Pow, a, b - one))))
        case BinaryOp.Min                               => scale(adjoint, isLess(a, b))
        case BinaryOp.Max                               => scale(adjoint, isLess(b, a))

      def right(op: BinaryOp, adjoint: T, a: T, b: T, value: T): T = op match
        case BinaryOp.Add => adjoint
        case BinaryOp.Sub => neg(adjoint)
        case BinaryOp.Mul => scale(adjoint, a)
        // In this order, because b * b can be out of range when the result is not
        case BinaryOp.Div => scale(backend.ifEqual(adjoint, zero, zero, adjoint / b), neg(value))
        case BinaryOp.Pow =>
          val slope = value * fn(UnaryOp.Log, a)
          scale(adjoint, backend.ifEqual(a, zero, backend.ifLess(b, zero, slope, zero), slope))
        case BinaryOp.Min => scale(adjoint, isLess(b, a))
        case BinaryOp.Max => scale(adjoint, isLess(a, b))
        case BinaryOp.Mod => scale(adjoint, neg(fn(UnaryOp.Floor, (a - value) / b + half))) // the quotient is whole, apart from rounding errors

      /** 1 if a < b, 0 if a > b, a half if they are equal and otherwise NaN. */
      def isLess(a: T, b: T): T =
        backend.ifEqual(a, b, half, backend.ifLess(a, b, one, backend.ifLess(b, a, zero, num(Double.NaN))))

      /** Sum an adjoint with the axes `from` over those that the operand doesn't have. */
      def reduce(adjoint: T, from: List[Axis], operand: Node[T]): T =
        from.filterNot(operand.axes.contains).foldLeft(adjoint) { (a, axis) =>
          if backend.axes(a).contains(axis) then backend.sum(a, axis)
          else if extents(axis) == 0 then zero
          else a * num(extents(axis))
        }

      /** The adjoint of one side of a product, given that of the product and the value of the other side. */
      def across(adjoint: T, other: T, from: List[Axis], operand: Node[T]): T =
        val dropped = from.filterNot(operand.axes.contains)
        val (present, absent) = dropped.partition(axis => backend.axes(adjoint).contains(axis) || backend.axes(other).contains(axis))
        Option.when(present.nonEmpty)(present).flatMap(backend.sumOfProducts(adjoint, other, _)) match
          case Some(total) => reduce(total, absent, operand)
          case None        => reduce(scale(adjoint, other), from, operand)
        end match
      end across

      var adjoints = Map.empty[String, T]
      def contribute(name: String, adjoint: T): Unit =
        adjoints = adjoints.updatedWith(name)(before => Some(before.fold(adjoint)(_ + adjoint)))

      def depends(node: Node[T]): Boolean = freeVars(node.expr).exists(variables)

      def go(node: Node[T], adjoint: T): Unit = if depends(node) then
        def product(from: List[Axis], a: Node[T], b: Node[T]): Unit =
          if depends(a) then go(a, across(adjoint, b.value, from, a))
          end if
          if depends(b) then go(b, across(adjoint, a.value, from, b))
          end if
        end product

        /** Adds each part of the adjoint to the element that was looked up, which can be the same one several times. */
        def lookup(shape: List[Int], positions: List[Node[T]]): Unit = node.expr match
          case Core.Lookup(base, at) =>
            at.collectFirst { case Core.Position.From(name, _) if variables(name) => name }.foreach { name =>
              break(Left(s"$name gives positions in $base, so there is no gradient by it or by anything it is computed from"))
            }
            val read = TensorBackend.axesToRead(at)
            val looked = at.zip(read).zip(shape).collect { case ((Core.Position.From(_, _), axis), size) => (axis, size) }.zip(positions)
            // The axes before each step of the lookup
            val before = looked.scanLeft(read.distinct) { case (axes, ((axis, _), by)) => (axes.filterNot(_ == axis) ++ by.axes).distinct }
            val full = node.axes.filterNot(backend.axes(adjoint).contains).foldLeft(adjoint)((a, axis) => backend.repeat(a, axis, extents(axis)))
            val spread = looked.zip(before).foldRight(full) { case ((((axis, size), by), had), a) => backend.spread(a, axis, size, by.value, by.axes.filterNot(had.contains)) }
            contribute(base, backend.scatter(spread, read, positional(read.size)))
          case _ => ()

        def plain(): Unit = (node.expr, node.args) match
          case (Var(name), _)           => contribute(name, adjoint)
          case (Indexed(base, axes), _) =>
            val full = node.axes.filterNot(backend.axes(adjoint).contains).foldLeft(adjoint)((a, axis) => backend.repeat(a, axis, extents(axis)))
            contribute(base, backend.scatter(full, axes, positional(axes.size)))
          case (SumOver(axis, _), List(body))           => go(body, reduce(adjoint, List(axis), body))
          case (Unary(op, _), List(a))                  => go(a, scale(adjoint, slope(op, a.value, node.value)))
          case (Binary(BinaryOp.Mul, _, _), List(a, b)) => product(node.axes, a, b)
          case (Binary(op, _, _), List(a, b))           =>
            if depends(a) then go(a, reduce(left(op, adjoint, a.value, b.value), node.axes, a))
            end if
            if depends(b) then go(b, reduce(right(op, adjoint, a.value, b.value, node.value), node.axes, b))
            end if
          case _ => ()

        (node.rule, node.args) match
          case (Rule.SumOfProducts(over), List(a, b)) => product(node.axes ++ over, a, b)
          case (Rule.Lookup(shape), positions)        => lookup(shape, positions)
          case (Rule.LogSumExp(over), List(z))        =>
            // The slope is the softmax. Nothing is added to the sum where z is -∞
            val softmax = backend.ifEqual(z.value, num(Double.NegativeInfinity), zero, fn(UnaryOp.Exp, z.value - node.value))
            go(z, reduce(scale(adjoint, softmax), node.axes ++ over, z))
          case _ => plain()
        end match

      go(root, start)
      Right(adjoints)
  end backward
end TensorReverseDiff
