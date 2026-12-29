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
  /** The functions of one argument. This is the only list of them: `Evaluator` and the AD modules use it too, so a new function needs one entry here and a derivative in
    * `ReverseDiff`.
    */
  enum UnaryOp(val name: String):
    case Neg extends UnaryOp("neg")
    case Sin extends UnaryOp("sin")
    case Cos extends UnaryOp("cos")
    case Tan extends UnaryOp("tan")
    case Exp extends UnaryOp("exp")
    case Log extends UnaryOp("log")
    case Sqrt extends UnaryOp("sqrt")
    case Sinh extends UnaryOp("sinh")
    case Cosh extends UnaryOp("cosh")
    case Tanh extends UnaryOp("tanh")

    // These need a MathInverseTrig
    case Arcsin extends UnaryOp("arcsin")
    case Arccos extends UnaryOp("arccos")
    case Arctan extends UnaryOp("arctan")

    // These need a MathPiecewise. Norm is separate from Abs because they differ for vectors and tensors.
    case Abs extends UnaryOp("abs")
    case Norm extends UnaryOp("norm")
    case Floor extends UnaryOp("floor")
    case Ceil extends UnaryOp("ceil")
    case Sign extends UnaryOp("sgn")

    case Gamma extends UnaryOp("Gamma") // needs a MathGamma

    /** Compute this function in any algebra, or explain why the algebra can't. */
    def applyTo[A](a: A)(using alg: MathTrig[A]): Either[String, A] =
      def unsupported = Left(s"$name is not supported for this type")
      def piecewise(f: MathPiecewise[A] => A): Either[String, A] = alg match
        case p: MathPiecewise[A] => Right(f(p))
        case _                   => unsupported
      def inverse(f: MathInverseTrig[A] => A): Either[String, A] = alg match
        case i: MathInverseTrig[A] => Right(f(i))
        case _                     => unsupported
      this match
        case Neg    => Right(alg.negate(a))
        case Sin    => Right(alg.sin(a))
        case Cos    => Right(alg.cos(a))
        case Tan    => Right(alg.tan(a))
        case Exp    => Right(alg.exp(a))
        case Log    => Right(alg.log(a))
        case Sqrt   => Right(alg.sqrt(a))
        case Sinh   => Right(alg.sinh(a))
        case Cosh   => Right(alg.cosh(a))
        case Tanh   => Right(alg.tanh(a))
        case Arcsin => inverse(_.asin(a))
        case Arccos => inverse(_.acos(a))
        case Arctan => inverse(_.atan(a))
        case Abs    => piecewise(_.abs(a))
        case Norm   => piecewise(_.norm(a))
        case Floor  => piecewise(_.floor(a))
        case Ceil   => piecewise(_.ceil(a))
        case Sign   => piecewise(_.sign(a))
        case Gamma  =>
          alg match
            case g: MathGamma[A] => Right(g.gamma(a))
            case _               => unsupported
      end match
    end applyTo
  end UnaryOp

  object UnaryOp:
    /** Functions by the names used to call them. Negation is written as an operator, so it isn't one. `log` is the natural logarithm. */
    val functions: Map[String, UnaryOp] =
      values.filterNot(_ == Neg).map(op => op.name -> op).toMap ++ Map("ln" -> Log, "asin" -> Arcsin, "acos" -> Arccos, "atan" -> Arctan, "Γ" -> Gamma)

    /** Functions computed as one over another, e.g. `sec` as 1/cos. */
    val reciprocals: Map[String, String] =
      Map("sec" -> "cos", "csc" -> "sin", "cot" -> "tan", "sech" -> "cosh", "csch" -> "sinh", "coth" -> "tanh")

    def isFunction(name: String): Boolean = functions.contains(name) || reciprocals.contains(name)
  end UnaryOp

  /** Matches a known function applied to a bracketed argument at the start of a sequence, e.g. `sin (x) ...` or `log_2 (x) ...`, giving the call and the rest. */
  private[mathlify] object AppliedFunction:
    def unapply[A](items: List[MathExpr[A]]): Option[(MathExpr[A], List[MathExpr[A]])] = items match
      case head :: BracketGroup("(", ")", arg) :: rest => apply(head, arg).map((_, rest))
      case _                                           => None

    private def apply[A](function: MathExpr[A], arg: MathExpr[A]): Option[MathExpr[A]] = function match
      case Operator(f) if UnaryOp.isFunction(f) => Some(FunctionCall(f, List(arg)))
      case Symbol(f) if UnaryOp.isFunction(f)   => Some(FunctionCall(f, List(arg)))
      case Subscript(Operator("log"), base)     => Some(Div(FunctionCall("log", List(arg)), FunctionCall("log", List(base))))
      case Operator(f)                          => namedBinary(f, arg)
      case Symbol(f)                            => namedBinary(f, arg)
      case _                                    => None

    // `x mod (y + 1)` is not a call
    private def namedBinary[A](name: String, arg: MathExpr[A]): Option[MathExpr[A]] =
      val args = AsciiMath.splitRowByCols(arg)
      Option.when(BinaryOp.functions.contains(name) && (name != "mod" || args.size > 1))(FunctionCall(name, args))
    end namedBinary
  end AppliedFunction

  enum BinaryOp:
    case Add, Sub, Mul, Div, Pow
    case Min, Max, Mod // these need a MathPiecewise

    /** Compute this operation in any algebra, or explain why the algebra can't. */
    def applyTo[A](a: A, b: A)(using alg: MathTrig[A]): Either[String, A] =
      def piecewise(f: MathPiecewise[A] => A): Either[String, A] = alg match
        case p: MathPiecewise[A] => Right(f(p))
        case _                   => Left(s"${toString.toLowerCase} is not supported for this type")
      this match
        case Add => Right(alg.plus(a, b))
        case Sub => Right(alg.minus(a, b))
        case Mul => Right(alg.times(a, b))
        case Div => Right(alg.div(a, b))
        case Pow => Right(alg.pow(a, b))
        case Min => piecewise(_.min(a, b))
        case Max => piecewise(_.max(a, b))
        case Mod => piecewise(_.mod(a, b))
      end match
    end applyTo
  end BinaryOp

  object BinaryOp:
    /** Operations called by name, as in `min(x, y)`. `mod` can also be written between its arguments. */
    val functions: Map[String, BinaryOp] = Map("min" -> Min, "max" -> Max, "mod" -> Mod)
  end BinaryOp

  /** Matches a call to `min`, `max` or `mod`, giving its two arguments. `min(a, b, c)` is `min(min(a, b), c)`. */
  private[mathlify] object BinaryCall:
    def unapply[A](expr: MathExpr[A]): Option[(BinaryOp, MathExpr[A], MathExpr[A])] = expr match
      case FunctionCall(name, List(l, r))                              => BinaryOp.functions.get(name).map((_, l, r))
      case FunctionCall(name @ ("min" | "max"), args) if args.size > 2 => Some((BinaryOp.functions(name), FunctionCall(name, args.init), args.last))
      case _                                                           => None
  end BinaryCall

  /** Matches `n!`, which both parsers write as a sequence of the operand and the operator. It is computed as `Gamma(n + 1)`. */
  private[mathlify] object Factorial:
    def unapply[A](expr: MathExpr[A]): Option[MathExpr[A]] = expr match
      case ExprSeq(List(arg, Operator("!"))) => Some(arg)
      case _                                 => None
  end Factorial

  /** Why a call that is neither a known function of one argument nor a [[BinaryCall]] is wrong. */
  private[mathlify] def badCall(name: String, argCount: Int): String =
    if name == "mod" then s"Function mod takes 2 arguments, got $argCount"
    else if BinaryOp.functions.contains(name) then s"Function $name takes at least 2 arguments, got $argCount"
    else if UnaryOp.isFunction(name) then s"Function $name takes 1 argument, got $argCount"
    else s"Unsupported function: $name"

  import BinaryOp.{Add as AddOp, Div as DivOp, Mul as MulOp, Pow as PowOp, Sub as SubOp}
  import UnaryOp.{Neg as NegOp, Sqrt as SqrtOp}

  private type Result[T] = Either[String, T]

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
    case BinaryCall(op, l, r)          => binary(op, l, r)
    case FunctionCall(name, args)      => Left(badCall(name, args.size))

    case Subscript(base, sub)   => subscript(base, sub)
    case SubSup(base, sub, sup) =>
      for
        b <- subscript(base, sub)
        e <- elaborate(sup)
      yield Binary(PowOp, b, e)

    case Factorial(arg)               => elaborate(arg).map(a => Unary(UnaryOp.Gamma, Binary(AddOp, a, Lit(1.0))))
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
    UnaryOp.reciprocals.get(name) match
      case Some(other) => call(other, arg).map(Binary(DivOp, Lit(1.0), _))
      case None        =>
        for
          op <- UnaryOp.functions.get(name).toRight(badCall(name, 1))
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
      case AppliedFunction(e, tail)              => elaborate(e).flatMap(r => loop(Binary(MulOp, acc, r), tail))
      case Operator("mod") :: tail               => primary(tail).flatMap((r, more) => loop(Binary(BinaryOp.Mod, acc, r), more))
      case Operator(s) :: _ if !startsOperand(s) => Right((acc, rest))
      case Nil                                   => Right((acc, rest))
      case _                                     => primary(rest).flatMap((r, more) => loop(Binary(MulOp, acc, r), more))
    primary(items).flatMap(loop(_, _))
  end productOf

  // AsciiMath emits some operands as operators, e.g. `2 sin(x)`.
  private def startsOperand(op: String): Boolean = UnaryOp.isFunction(op) || constants.contains(op)

  private def primary(items: Items): Result[(Core, Items)] = items match
    case Nil                                                                        => Left("Unexpected end of expression")
    case Operator("-") :: rest                                                      => primary(rest).map((e, more) => (Unary(NegOp, e), more))
    case AppliedFunction(e, rest)                                                   => elaborate(e).map((_, rest))
    case Symbol(f) :: BracketGroup("(", ")", arg) :: rest if !constants.contains(f) => call(f, arg).map((_, rest))
    case head :: rest                                                               => elaborate(head).map((_, rest))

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
        go(arg).flatMap(op.applyTo(_))
      case Binary(op, l, r) =>
        for
          a <- go(l)
          b <- go(r)
          v <- op.applyTo(a, b)
        yield v

    go(expr)
  end lower
end Core
