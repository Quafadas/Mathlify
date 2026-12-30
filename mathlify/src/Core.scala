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

  /** One element of a tensor, such as `X_ij`. Numeric subscripts such as `x_1` are plain variables named `x_1`. */
  case Indexed(base: String, axes: List[Core.Axis])

  /** An element of a tensor whose position comes from other tensors on at least one axis, such as `p_[i, t_i]`: from row i, the element at position `t_i`. Positions count from 0.
    */
  case Lookup(base: String, at: List[Core.Position])

  /** `sum_i body`. Only a written sum adds anything up: a repeated index alone does not. */
  case SumOver(axis: Core.Axis, body: Core)

  /** How many positions an index has, or several together: `count_n` is the N of a mean, and `count_ij` the number of pairs. An axis with binder 0 stands for whatever is called
    * that in the same expression. See [[Core.counted]].
    */
  case Count(axes: List[Core.Axis])

  /** `slope_sex` where `sex` is declared to be data: look up `base` at the position(s) given by the variable `by`. */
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
  /** An index such as the `i` of `x_i`. The name is for people: two indices are the same only if the binder is too.
    *
    * @param binder
    *   0 for a free index, or the number of the sum that binds it, counting from 1 in the order they are written. So both sums in `sum_i x_i * sum_i y_i` have their own `i`.
    */
  case class Axis(name: String, binder: Int = 0)

  /** Where on one axis of a tensor to look. */
  enum Position:
    /** At the index itself, as for the i of `p_[i, t_i]`. */
    case Along(axis: Axis)

    /** At the number in an element of another tensor, as for its `t_i`. */
    case From(name: String, axes: List[Axis])
  end Position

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
      case head :: BracketGroup("(", ")", arg) :: rest                     => apply(head, arg).map((_, rest))
      case head :: Superscript(BracketGroup("(", ")", arg), power) :: rest => apply(head, arg).map(call => (Superscript(call, power), rest))
      case _                                                               => None

    /** Whether this can be applied, to one argument or two. */
    def isFunction(function: MathExpr[Double]): Boolean =
      val x: MathExpr[Double] = Symbol("x")
      apply(function, x).orElse(apply(function, ExprSeq(List(x, Operator(","), x)))).isDefined
    end isFunction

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

  /** Free variables, including tensors, in order of first appearance. */
  def freeVars(expr: Core): List[String] =
    def go(e: Core): List[String] = e match
      case Lit(_)           => Nil
      case Count(_)         => Nil
      case Var(name)        => List(name)
      case Indexed(base, _) => List(base)
      case SumOver(_, body) => go(body)
      case Index(base, by)  => List(base, by)
      case Lookup(base, at) => base :: at.collect { case Position.From(name, _) => name }
      case Unary(_, arg)    => go(arg)
      case Binary(_, l, r)  => go(l) ++ go(r)
    go(expr).distinct
  end freeVars

  /** The axes that `axis` of a [[Core.Count]] stands for, out of those that have a size. If it isn't one of them itself, as in `(sum_n x_n) / count_n`, they are those with its
    * name.
    */
  private[mathlify] def counted(axis: Axis, sized: Iterable[Axis]): List[Axis] =
    val named = sized.filter(other => other.name == axis.name && other.binder >= 0).toList.distinct
    if named.contains(axis) then List(axis) else named
    end if
  end counted

  /** Every index that `expr` counts. */
  def counts(expr: Core): List[Axis] =
    def go(e: Core): List[Axis] = e match
      case Count(axes)      => axes
      case SumOver(_, body) => go(body)
      case Unary(_, arg)    => go(arg)
      case Binary(_, l, r)  => go(l) ++ go(r)
      case _                => Nil
    go(expr).distinct
  end counts

  private[mathlify] def nothingToCount(name: String): String = s"There is nothing for count_$name to count, as nothing else on the line has the index $name"

  /** The tensors that `expr` takes positions from, such as the t of `p_[i, t_i]`. */
  def positions(expr: Core): List[String] =
    def go(e: Core): List[String] = e match
      case Lookup(_, at)    => at.collect { case Position.From(name, _) => name }
      case SumOver(_, body) => go(body)
      case Unary(_, arg)    => go(arg)
      case Binary(_, l, r)  => go(l) ++ go(r)
      case _                => Nil
    go(expr).distinct
  end positions

  /** The indices that are not summed over, in order of first appearance. They are the axes of the result, so an expression without any is a scalar. */
  def freeAxes(expr: Core): List[Axis] =
    def go(e: Core): List[Axis] = e match
      case Lit(_) | Var(_) | Index(_, _) | Count(_) => Nil
      case Indexed(_, axes)                         => axes
      case Lookup(_, at)                            =>
        at.flatMap {
          case Position.Along(axis)   => List(axis)
          case Position.From(_, axes) => axes
        }
      case SumOver(axis, body) => go(body).filterNot(_ == axis)
      case Unary(_, arg)       => go(arg)
      case Binary(_, l, r)     => go(l) ++ go(r)
    go(expr).distinct
  end freeAxes

  // ── Elaboration ───────────────────────────────────────────────────────────

  /** Names that are data, so that `slope_sex` is a lookup if it contains `sex`. */
  private case class Data(names: Set[String])

  /** Reduce a parsed expression to its computational meaning, or explain why it has none. Accepts the output of both `MathParser` and `AsciiMath`, but only `AsciiMath` has sums.
    */
  def elaborate(expr: MathExpr[Double]): Either[String, Core] = elaborate(expr, Set.empty)

  /** @param data
    *   the variables that hold positions. A subscript with one of these names is a lookup, and any other is an index: `slope_sex` is `slope` at the positions in `sex`.
    */
  def elaborate(expr: MathExpr[Double], data: Set[String]): Either[String, Core] =
    elab(expr)(using Data(data)).flatMap(bindAxes)

  private def elab(expr: MathExpr[Double])(using Data): Result[Core] = expr match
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
    case Neg(e)             => elab(e).map(Unary(NegOp, _))
    case Root(None, rad)    => elab(rad).map(Unary(SqrtOp, _))
    case Root(Some(d), rad) =>
      for
        r <- elab(rad)
        n <- elab(d)
      yield Binary(PowOp, r, Binary(DivOp, Lit(1.0), n))

    case FunctionCall(name, List(arg)) => call(name, arg)
    case BinaryCall(op, l, r)          => binary(op, l, r)
    case FunctionCall(name, args)      => Left(badCall(name, args.size))

    case Subscript(base, sub)    => subscript(base, sub)
    case Under(Operator("∑"), _) => Left("There is nothing after the sum. Put brackets around the sum and what it adds up")
    case SubSup(base, sub, sup)  =>
      for
        b <- subscript(base, sub)
        e <- elab(sup)
      yield Binary(PowOp, b, e)

    case Factorial(arg)               => elab(arg).map(a => Unary(UnaryOp.Gamma, Binary(AddOp, a, Lit(1.0))))
    case ExprSeq(items)               => elaborateSeq(items)
    case Group(e)                     => elab(e)
    case BracketGroup(open, close, e) =>
      if grouping((open, close)) then elab(e)
      else delimiterFunction(open, close).toRight(s"Unsupported brackets: $open $close").flatMap(call(_, e))
    case Style(_, e) => elab(e)
    case Color(_, e) => elab(e)

    case Operator(s) => Left(s"Unexpected operator: $s")
    case other       => Left(s"${other.getClass.getSimpleName} has no computational meaning here")

  private def binary(op: BinaryOp, l: MathExpr[Double], r: MathExpr[Double])(using Data): Result[Core] =
    for
      a <- elab(l)
      b <- elab(r)
    yield Binary(op, a, b)

  private def call(name: String, arg: MathExpr[Double])(using Data): Result[Core] =
    UnaryOp.reciprocals.get(name) match
      case Some(other) => call(other, arg).map(Binary(DivOp, Lit(1.0), _))
      case None        =>
        for
          op <- UnaryOp.functions.get(name).toRight(badCall(name, 1))
          a <- elab(arg)
        yield Unary(op, a)

  private def subscript(base: MathExpr[Double], sub: MathExpr[Double])(using data: Data): Result[Core] = (base, sub) match
    case (Style(_, b), _)       => subscript(b, sub)
    case (Color(_, b), _)       => subscript(b, sub)
    case (Constant(b), _)       => subscript(Symbol(b), sub) // MathParser's e
    case (Operator("∑"), _)     => Left("A sum has no limits here, as in sum_i x_i. It runs over the whole of the index")
    case (Operator("count"), _) =>
      axisNames(sub).toRight("Only indices can be counted, as in count_i or count_ij").flatMap { names =>
        names.diff(names.distinct).headOption.map(i => s"$i is there twice in count_${names.mkString}").toLeft(Count(names.map(Axis(_))))
      }
    case (Symbol("sum"), _)                        => Left("Sums can only be written in AsciiMath")
    case (Symbol(b), Number(n)) if n.isWhole       => Right(Var(s"${b}_${n.toLong}"))
    case (Symbol(b), TextNode(t)) if data.names(t) => Right(Index(b, t))
    case (Symbol(b), TextNode(t))                  => Right(Var(s"${b}_$t"))
    case (Symbol(b), Symbol(s)) if data.names(s)   => Right(Index(b, s))
    case (Symbol(b), _)                            =>
      axisNames(sub) match
        case Some(names) =>
          if data.names(names.mkString) then Right(Index(b, names.mkString))
          else
            names.find(data.names) match
              case Some(name) => Left(s"$name is data, and a lookup can't be combined with other subscripts")
              case None       => Right(Indexed(b, names.map(Axis(_))))
        case None => positionsIn(sub).map(Lookup(b, _))
    case _ => Left(badSubscript)

  private val badSubscript = "Only a variable can be subscripted, and only by a whole number, by indices, or by positions from another variable, as in p_[i, t_i]"

  /** The parts of `i, t_i`, at least one of which has a subscript itself. */
  private def positionsIn(sub: MathExpr[Double])(using data: Data): Result[List[Position]] = sub match
    case ExprSeq(items) =>
      items.filterNot(_ == Operator(",")).foldLeft[Result[List[Position]]](Right(Nil))((acc, e) => acc.flatMap(done => positionsIn(e).map(done ++ _)))
    case Group(e)            => positionsIn(e)
    case Subscript(by, axes) =>
      subscript(by, axes).flatMap {
        case Indexed(name, axes) => Right(List(Position.From(name, axes)))
        case Var(name)           => Right(List(Position.From(name, Nil)))
        case _                   => Left("A position can't be looked up itself. Give it a name on a line of its own first")
      }
    case _ => axisNames(sub).map(_.map(name => Position.Along(Axis(name)))).toRight(badSubscript)

  /** The names in `ij`, `(i j)` or `(i, j)`, or None if there is anything else there. */
  private def axisNames(sub: MathExpr[Double]): Option[List[String]] = sub match
    case Symbol(s) if s.nonEmpty && s.forall(_.isLetter) => Some(AsciiMath.indexNames(s)) // MathParser reads `ij` as one name
    case Constant(s)                                     => Some(AsciiMath.indexNames(s))
    case Operator(s) if s.length == 1 && s.head.isLetter => Some(List(s)) // Greek capitals
    case Group(e)                                        => axisNames(e)
    case Mul(l, r)                                       => axisNames(l).zip(axisNames(r)).map(_ ++ _) // MathParser's `(i j)`
    case ExprSeq(items)                                  =>
      items.filterNot(_ == Operator(",")).foldLeft(Option(List.empty[String]))((acc, e) => acc.zip(axisNames(e)).map(_ ++ _)).filter(_.nonEmpty)
    case _ => None

  /** Give each sum its own axis, and reject indices that are used inconsistently. */
  private def bindAxes(expr: Core): Result[Core] =
    var sums = 0
    def go(e: Core, scope: Map[String, Axis]): Result[Core] = e match
      case Indexed(base, axes) => Right(Indexed(base, axes.map(a => scope.getOrElse(a.name, a))))
      case Lookup(base, at)    =>
        def bound(axis: Axis) = scope.getOrElse(axis.name, axis)
        Right(
          Lookup(
            base,
            at.map {
              case Position.Along(axis)      => Position.Along(bound(axis))
              case Position.From(name, axes) => Position.From(name, axes.map(bound))
            }
          )
        )
      case Count(axes)                  => Right(Count(axes.map(a => scope.getOrElse(a.name, a))))
      case SumOver(Axis(name, _), body) =>
        if scope.contains(name) then Left(s"$name is already being summed over")
        else
          sums += 1
          val axis = Axis(name, sums)
          go(body, scope.updated(name, axis)).map(SumOver(axis, _))
      case Unary(op, arg)   => go(arg, scope).map(Unary(op, _))
      case Binary(op, l, r) =>
        for
          a <- go(l, scope)
          b <- go(r, scope)
        yield Binary(op, a, b)
      case Lit(_) | Var(_) | Index(_, _) => Right(e)

    def nodes(e: Core): List[Core] = e :: (e match
      case SumOver(_, body) => nodes(body)
      case Unary(_, arg)    => nodes(arg)
      case Binary(_, l, r)  => nodes(l) ++ nodes(r)
      case _                => Nil)

    go(expr, Map.empty).flatMap { bound =>
      val all = nodes(bound)
      val free = freeAxes(bound).map(_.name)
      val summed = all.collect { case SumOver(axis, _) => axis.name }
      val scalars = all.collect { case Var(name) => name }
      val uses = all.collect {
        case Indexed(base, axes) => List(base -> axes.size)
        case Lookup(base, at)    => (base -> at.size) :: at.collect { case Position.From(name, axes) => name -> axes.size }
      }
      val ranks = (scalars.map(_ -> 0) ++ uses.flatten).distinct
      val bothWays = free.find(summed.contains).map(i => s"$i is summed over, but also used outside that sum. Use another letter for one of them")
      val asNumber = scalars.find((free ++ summed).contains).map { i =>
        val hint = all.collectFirst(Function.unlift(sumOverSeveral(_, free ++ summed).filter(_.contains(i))))
        s"$i is an index here, so it can't also be a variable" + hint.fold("")(names =>
          s". To sum over ${names.init.mkString(", ")} and ${names.last}, write sum_(${names.mkString})"
        )
      }
      val rank = ranks.groupMap(_._1)(_._2).toList.sortBy(_._1).collectFirst { case (name, a :: b :: _) =>
        s"$name has ${plural(a, "index", "indices")} in one place and ${plural(b, "index", "indices")} in another"
      }
      bothWays.orElse(asNumber).orElse(rank).toLeft(bound)
    }
  end bindAxes

  /** The indices that were probably meant by `sum_ij x_ij`, which is read as `sum_i (j x_ij)`: that of the sum, and the letters that its body starts with. */
  private def sumOverSeveral(e: Core, indices: List[String]): Option[List[String]] =
    def factors(e: Core): List[Core] = e match
      case Binary(MulOp, l, r) => factors(l) :+ r
      case Binary(DivOp, l, _) => factors(l)
      case _                   => List(e)
    e match
      case SumOver(axis, body) =>
        val names = axis.name :: factors(body).map { case Var(name) if name.length == 1 && indices.contains(name) => name; case _ => "" }.takeWhile(_.nonEmpty)
        Option.when(names.size > 1 && names.distinct == names)(names)
      case _ => None
    end match
  end sumOverSeveral

  private[mathlify] def plural(n: Int, one: String, many: String): String = s"$n ${if n == 1 then one else many}"

  // ── Infix sequences ───────────────────────────────────────────────────────
  // AsciiMath leaves `a + b c` as a flat ExprSeq, so precedence is resolved here.

  private type Items = List[MathExpr[Double]]

  private def isTimes(op: String): Boolean = op == "⋅" || op == "×" || op == "*"

  private def elaborateSeq(items: Items)(using Data): Result[Core] =
    // Square brackets only group things, so `p[i, t_i]` is p times something
    val withoutUnderscore = items.zip(items.drop(1)).collectFirst { case (Symbol(name), BracketGroup("[", "]", ExprSeq(inside))) if inside.contains(Operator(",")) => name }
    withoutUnderscore.map(name => s"To look up elements of $name, put an underscore before the bracket: ${name}_[...]").toLeft(()).flatMap(_ => sumOf(items)).flatMap {
      case (e, Nil)              => Right(e)
      case (_, Operator(s) :: _) => Left(s"Unexpected operator: $s")
      case (_, rest)             => Left(s"Unexpected trailing elements: ${rest.size}")
    }
  end elaborateSeq

  private def sumOf(items: Items)(using Data): Result[(Core, Items)] =
    def loop(acc: Core, rest: Items): Result[(Core, Items)] = rest match
      case Operator("+") :: tail => productOf(tail).flatMap((r, more) => loop(Binary(AddOp, acc, r), more))
      case Operator("-") :: tail => productOf(tail).flatMap((r, more) => loop(Binary(SubOp, acc, r), more))
      case _                     => Right((acc, rest))
    productOf(items).flatMap(loop(_, _))
  end sumOf

  private def productOf(items: Items)(using Data): Result[(Core, Items)] =
    def loop(acc: Core, rest: Items): Result[(Core, Items)] = rest match
      case Operator(s) :: tail if isTimes(s)     => primary(tail).flatMap((r, more) => loop(Binary(MulOp, acc, r), more))
      case Operator("/") :: tail                 => primary(tail).flatMap((r, more) => loop(Binary(DivOp, acc, r), more))
      case AppliedFunction(e, tail)              => elab(e).flatMap(r => loop(Binary(MulOp, acc, r), tail))
      case Operator("mod") :: tail               => primary(tail).flatMap((r, more) => loop(Binary(BinaryOp.Mod, acc, r), more))
      case Operator(s) :: _ if !startsOperand(s) => Right((acc, rest))
      case Nil                                   => Right((acc, rest))
      case _                                     => primary(rest).flatMap((r, more) => loop(Binary(MulOp, acc, r), more))
    primary(items).flatMap(loop(_, _))
  end productOf

  // AsciiMath emits some operands as operators, e.g. `2 sin(x)`.
  private def startsOperand(op: String): Boolean = UnaryOp.isFunction(op) || constants.contains(op)

  private def primary(items: Items)(using Data): Result[(Core, Items)] = items match
    case Nil => Left("Unexpected end of expression")
    // The sum covers the product that follows it, up to the next + or -
    case Under(Operator("∑"), over) :: rest if rest.nonEmpty =>
      for
        names <- axisNames(over).toRight("A sum has the indices it runs over below it, as in sum_i x_i")
        (body, more) <- productOf(rest)
      yield (names.foldRight(body)((name, e) => SumOver(Axis(name), e)), more)
    case Operator("-") :: rest                                                      => primary(rest).map((e, more) => (Unary(NegOp, e), more))
    case AppliedFunction(e, rest)                                                   => elab(e).map((_, rest))
    case Symbol(f) :: BracketGroup("(", ")", arg) :: rest if !constants.contains(f) => call(f, arg).map((_, rest))
    case head :: rest                                                               => elab(head).map((_, rest))

  // ── Lowering ──────────────────────────────────────────────────────────────

  /** Interpret `expr` in any algebra: numbers, dual numbers, tensors, or a code generator.
    *
    * Every variable is one value of type `A`, so expressions with indices need [[TensorEvaluator]] instead.
    *
    * Division by zero is left to the algebra, unlike [[Evaluator.eval]], because comparing with zero is not meaningful for tensors or generated code.
    */
  def lower[A](expr: Core, env: Map[String, A])(using alg: MathTrig[A], idx: MathIndex[A]): Either[String, A] =
    def lookup(name: String): Result[A] = env.get(name).toRight(s"Unbound variable: $name")

    def go(e: Core): Result[A] = e match
      case Lit(v)           => Right(alg.fromDouble(v))
      case Var(name)        => lookup(name)
      case Count(_)         => Left("Counting needs TensorEvaluator")
      case Indexed(base, _) => Left(s"$base has indices, which need TensorEvaluator")
      case Lookup(base, _)  => Left(s"$base has indices, which need TensorEvaluator")
      case SumOver(axis, _) => Left(s"The sum over ${axis.name} needs TensorEvaluator")
      case Index(base, by)  =>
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
