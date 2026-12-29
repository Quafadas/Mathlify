package mathlify

import MathExpr.*

/** The computational subset of [[MathExpr]]: what an expression means, with nothing about how it is displayed.
  *
  * `MathExpr` mixes arithmetic with presentation (`Color`, `Style`, `ExprSeq`...), so every consumer has to interpret or reject the display nodes. `Core` does that once, in
  * [[Core.elaborate]], leaving backends a handful of cases.
  *
  * Literals stay `Double` and are lifted by the target algebra in [[Core.lower]], so one `Core` can be lowered to any `A` with no conversion pass.
  */
enum Core:
  case Lit(value: Double)
  case Var(name: String)

  /** `slope_sex`: look up `base` at the position(s) given by the variable `by`. Numeric subscripts such as `x_1` are plain variables named `x_1`. */
  case Index(base: String, by: String)
  case Unary(op: Core.UnaryOp, arg: Core)
  case Binary(op: Core.BinaryOp, lhs: Core, rhs: Core)
end Core

/** Looks up the elements of `from` at the positions given by `by`. Only needed to lower [[Core.Index]]. */
trait MathIndex[A]:
  def index(from: A, by: A): Either[String, A]
end MathIndex

object MathIndex:
  /** Default for types with no notion of indexing, such as `Double`. */
  given unsupported[A]: MathIndex[A] with
    def index(from: A, by: A): Either[String, A] = Left("Indexing by a variable is not supported for this type")
  end unsupported
end MathIndex

object Core:
  enum UnaryOp:
    case Neg, Sin, Cos, Tan, Exp, Log, Sqrt

    /** These need a [[MathPiecewise]] to lower. `Norm` is separate from `Abs` because they differ for vectors and tensors. */
    case Abs, Norm, Floor, Ceil
  end UnaryOp

  enum BinaryOp:
    case Add, Sub, Mul, Div, Pow
  end BinaryOp

  import BinaryOp.{Add as AddOp, Div as DivOp, Mul as MulOp, Pow as PowOp, Sub as SubOp}
  import UnaryOp.{Neg as NegOp, Sqrt as SqrtOp}

  private type Result[T] = Either[String, T]

  private val functions: Map[String, UnaryOp] = Map(
    "sin" -> UnaryOp.Sin,
    "cos" -> UnaryOp.Cos,
    "tan" -> UnaryOp.Tan,
    "exp" -> UnaryOp.Exp,
    "log" -> UnaryOp.Log,
    "sqrt" -> UnaryOp.Sqrt,
    "abs" -> UnaryOp.Abs,
    "norm" -> UnaryOp.Norm,
    "floor" -> UnaryOp.Floor,
    "ceil" -> UnaryOp.Ceil
  )

  private val constants: Map[String, Double] = Map(
    "pi" -> math.Pi,
    "π" -> math.Pi,
    "e" -> math.E,
    "inf" -> Double.PositiveInfinity,
    "∞" -> Double.PositiveInfinity
  )

  // Delimiters that only group. Others are a function, such as |x|, or have no meaning here.
  private val grouping: Set[(String, String)] = Set(("(", ")"), ("[", "]"), ("{", "}"), ("", ""))

  // ── Analysis ──────────────────────────────────────────────────────────────

  /** Free variables, in order of first appearance. */
  def freeVars(expr: Core): List[String] =
    def go(e: Core): List[String] = e match
      case Lit(_)          => Nil
      case Var(name)       => List(name)
      case Index(base, by) => List(base, by)
      case Unary(_, arg)   => go(arg)
      case Binary(_, l, r) => go(l) ++ go(r)
    go(expr).distinct
  end freeVars

  // ── Elaboration ───────────────────────────────────────────────────────────

  /** Reduce a parsed expression to its computational meaning, or explain why it has none. Accepts the output of both `MathParser` and `AsciiMath`. */
  def elaborate(expr: MathExpr[Double]): Either[String, Core] = expr match
    case Number(v)      => Right(Lit(v))
    case Constant(name) => constants.get(name).map(Lit(_)).toRight(s"Unknown constant: $name")
    case Symbol("")     => Left("Empty expression")
    case Symbol(name)   => Right(constants.get(name).fold(Var(name))(Lit(_)))
    case Operator("∞")  => Right(Lit(Double.PositiveInfinity))

    case Add(l, r)          => binary(AddOp, l, r)
    case Sub(l, r)          => binary(SubOp, l, r)
    case Mul(l, r)          => binary(MulOp, l, r)
    case Div(l, r)          => binary(DivOp, l, r)
    case Fraction(n, d)     => binary(DivOp, n, d)
    case Pow(b, e)          => binary(PowOp, b, e)
    case Superscript(b, e)  => binary(PowOp, b, e)
    case Neg(e)             => elaborate(e).map(Unary(NegOp, _))
    case Root(None, rad)    => elaborate(rad).map(Unary(SqrtOp, _))
    case Root(Some(d), rad) =>
      for
        r <- elaborate(rad)
        n <- elaborate(d)
      yield Binary(PowOp, r, Binary(DivOp, Lit(1.0), n))

    case FunctionCall(name, List(arg)) => call(name, arg)
    case FunctionCall(name, args)      => Left(s"Function $name takes 1 argument, got ${args.size}")

    case Subscript(base, sub)   => subscript(base, sub)
    case SubSup(base, sub, sup) =>
      for
        b <- subscript(base, sub)
        e <- elaborate(sup)
      yield Binary(PowOp, b, e)

    case ExprSeq(items)               => elaborateSeq(items)
    case Group(e)                     => elaborate(e)
    case BracketGroup(open, close, e) =>
      if grouping((open, close)) then elaborate(e)
      else delimiterFunction(open, close).toRight(s"Unsupported brackets: $open $close").flatMap(call(_, e))
    case Style(_, e) => elaborate(e)
    case Color(_, e) => elaborate(e)

    case Operator(s) => Left(s"Unexpected operator: $s")
    case other       => Left(s"${other.getClass.getSimpleName} has no computational meaning here")

  private def binary(op: BinaryOp, l: MathExpr[Double], r: MathExpr[Double]): Result[Core] =
    for
      a <- elaborate(l)
      b <- elaborate(r)
    yield Binary(op, a, b)

  private def call(name: String, arg: MathExpr[Double]): Result[Core] =
    for
      op <- functions.get(name).toRight(s"Unknown function: $name")
      a <- elaborate(arg)
    yield Unary(op, a)

  private def subscript(base: MathExpr[Double], sub: MathExpr[Double]): Result[Core] = (base, sub) match
    case (Symbol(b), Number(n)) if n.isWhole => Right(Var(s"${b}_${n.toLong}"))
    case (Symbol(b), Symbol(s))              => Right(Index(b, s))
    case _                                   => Left("Only a variable can be subscripted, and only by a whole number or another variable")

  // ── Infix sequences ───────────────────────────────────────────────────────
  // AsciiMath leaves `a + b c` as a flat ExprSeq, so precedence is resolved here.

  private type Items = List[MathExpr[Double]]

  private def isTimes(op: String): Boolean = op == "⋅" || op == "×" || op == "*"

  private def elaborateSeq(items: Items): Result[Core] =
    sumOf(items).flatMap {
      case (e, Nil)              => Right(e)
      case (_, Operator(s) :: _) => Left(s"Unexpected operator: $s")
      case (_, rest)             => Left(s"Unexpected trailing elements: ${rest.size}")
    }

  private def sumOf(items: Items): Result[(Core, Items)] =
    def loop(acc: Core, rest: Items): Result[(Core, Items)] = rest match
      case Operator("+") :: tail => productOf(tail).flatMap((r, more) => loop(Binary(AddOp, acc, r), more))
      case Operator("-") :: tail => productOf(tail).flatMap((r, more) => loop(Binary(SubOp, acc, r), more))
      case _                     => Right((acc, rest))
    productOf(items).flatMap(loop(_, _))
  end sumOf

  private def productOf(items: Items): Result[(Core, Items)] =
    def loop(acc: Core, rest: Items): Result[(Core, Items)] = rest match
      case Operator(s) :: tail if isTimes(s)     => primary(tail).flatMap((r, more) => loop(Binary(MulOp, acc, r), more))
      case Operator("/") :: tail                 => primary(tail).flatMap((r, more) => loop(Binary(DivOp, acc, r), more))
      case Operator(s) :: _ if !startsOperand(s) => Right((acc, rest))
      case Nil                                   => Right((acc, rest))
      case _                                     => primary(rest).flatMap((r, more) => loop(Binary(MulOp, acc, r), more))
    primary(items).flatMap(loop(_, _))
  end productOf

  // AsciiMath emits some operands as operators, e.g. `2 sin(x)`.
  private def startsOperand(op: String): Boolean = functions.contains(op) || constants.contains(op)

  private def primary(items: Items): Result[(Core, Items)] = items match
    case Nil                                                                         => Left("Unexpected end of expression")
    case Operator("-") :: rest                                                       => primary(rest).map((e, more) => (Unary(NegOp, e), more))
    case Operator(f) :: BracketGroup("(", ")", arg) :: rest if functions.contains(f) => call(f, arg).map((_, rest))
    case Symbol(f) :: BracketGroup("(", ")", arg) :: rest if !constants.contains(f)  => call(f, arg).map((_, rest))
    case head :: rest                                                                => elaborate(head).map((_, rest))

  // ── Lowering ──────────────────────────────────────────────────────────────

  /** Interpret `expr` in any algebra: numbers, dual numbers, tensors, or a code generator.
    *
    * Division by zero is left to the algebra, unlike [[Evaluator.eval]], because comparing with zero is not meaningful for tensors or generated code.
    */
  def lower[A](expr: Core, env: Map[String, A])(using alg: MathTrig[A], idx: MathIndex[A]): Either[String, A] =
    def lookup(name: String): Result[A] = env.get(name).toRight(s"Unbound variable: $name")

    def go(e: Core): Result[A] = e match
      case Lit(v)          => Right(alg.fromDouble(v))
      case Var(name)       => lookup(name)
      case Index(base, by) =>
        for
          from <- lookup(base)
          at <- lookup(by)
          a <- idx.index(from, at)
        yield a
      case Unary(op, arg) =>
        go(arg).flatMap { a =>
          op match
            case UnaryOp.Neg   => Right(alg.negate(a))
            case UnaryOp.Sin   => Right(alg.sin(a))
            case UnaryOp.Cos   => Right(alg.cos(a))
            case UnaryOp.Tan   => Right(alg.tan(a))
            case UnaryOp.Exp   => Right(alg.exp(a))
            case UnaryOp.Log   => Right(alg.log(a))
            case UnaryOp.Sqrt  => Right(alg.sqrt(a))
            case UnaryOp.Abs   => MathPiecewise.applyNamed("abs", a)
            case UnaryOp.Norm  => MathPiecewise.applyNamed("norm", a)
            case UnaryOp.Floor => MathPiecewise.applyNamed("floor", a)
            case UnaryOp.Ceil  => MathPiecewise.applyNamed("ceil", a)
        }
      case Binary(op, l, r) =>
        for
          a <- go(l)
          b <- go(r)
        yield op match
          case AddOp => alg.plus(a, b)
          case SubOp => alg.minus(a, b)
          case MulOp => alg.times(a, b)
          case DivOp => alg.div(a, b)
          case PowOp => alg.pow(a, b)

    go(expr)
  end lower
end Core
