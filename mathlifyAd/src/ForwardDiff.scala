package mathlify

import MathExpr.*
import Core.AppliedFunction
import spire.math.Jet
import spire.math.JetDim
import spire.implicits.given
import scala.util.boundary
import scala.util.boundary.{break, Label}

/** Forward-mode automatic differentiation using Spire's `Jet[Double]`.
  *
  * Uses `JetDim(n)` where `n` is the number of free variables, assigning one infinitesimal dimension per variable. All partial derivatives are computed simultaneously in a single
  * evaluator pass — the i-th component of the result's infinitesimal array holds ∂f/∂xᵢ.
  */
object ForwardDiff:

  /** Result of computing all partial derivatives in a single pass. */
  case class DiffResult(value: Double, partials: Map[String, Double])

  /** Create a MathTrig[Jet[Double]] for a specific number of infinitesimal dimensions. */
  private[mathlify] def makeMathTrig(n: Int): MathPiecewise[Jet[Double]] & MathInverseTrig[Jet[Double]] & MathGamma[Jet[Double]] =
    given JetDim = JetDim(n)
    new MathPiecewise[Jet[Double]] with MathInverseTrig[Jet[Double]] with MathGamma[Jet[Double]]:
      val zero: Jet[Double] = Jet.zero[Double]
      val one: Jet[Double] = Jet.one[Double]
      def fromLong(l: Long): Jet[Double] = Jet(l.toDouble)
      def fromDouble(d: Double): Jet[Double] = Jet(d)

      def plus(a: Jet[Double], b: Jet[Double]): Jet[Double] = a + b
      def minus(a: Jet[Double], b: Jet[Double]): Jet[Double] = a - b
      def times(a: Jet[Double], b: Jet[Double]): Jet[Double] = a * b
      def negate(a: Jet[Double]): Jet[Double] = -a
      // Spire computes the value as a * (1 / b), which rounds twice: 49 / 49 is 0.9999999999999999. The partials are Spire's.
      def div(a: Jet[Double], b: Jet[Double]): Jet[Double] = Jet(a.real / b.real, (a / b).infinitesimal)
      override def isZero(a: Jet[Double]): Boolean = a.real == 0.0

      /** `slope * d`, except that a zero wins over an infinity or NaN: what does not vary has no effect, however steep the function. */
      private def scale(slope: Double, d: Double): Double = if slope == 0.0 || d == 0.0 then 0.0 else slope * d

      /** A function of `a` as computed by Spire, with the zeros of `scale`. */
      private def unary(a: Jet[Double], result: Jet[Double]): Jet[Double] =
        Jet(result.real, a.infinitesimal.zip(result.infinitesimal).map((d, r) => if d == 0.0 then 0.0 else r))

      def pow(a: Jet[Double], b: Jet[Double]): Jet[Double] =
        val isConstantExponent = b.infinitesimal.forall(_ == 0.0)
        val result =
          if a.real > 0.0 then a.pow(b)
          else if isConstantExponent && b.real.isValidInt && (b.real > 0.0 || (b.real < 0.0 && a.real != 0.0)) then a.pow(b.real.toInt)
          else
            // Spire's pow takes log(a), so here it gives NaN for everything, or throws. Only the slope in the exponent is undefined.
            val v = scala.math.pow(a.real, b.real)
            val baseSlope = if b.real == 0.0 then 0.0 else b.real * scala.math.pow(a.real, b.real - 1.0)
            val exponentSlope = if a.real == 0.0 && b.real >= 0.0 then 0.0 else v * scala.math.log(a.real)
            Jet(v, a.infinitesimal.zip(b.infinitesimal).map((da, db) => scale(baseSlope, da) + scale(exponentSlope, db)))
        // The value as computed without derivatives, and 0 for variables in neither a nor b
        val partials = Array.tabulate(n)(k => if a.infinitesimal(k) == 0.0 && b.infinitesimal(k) == 0.0 then 0.0 else result.infinitesimal(k))
        Jet(scala.math.pow(a.real, b.real), partials)
      end pow

      def sin(a: Jet[Double]): Jet[Double] = unary(a, spire.math.sin(a))
      def cos(a: Jet[Double]): Jet[Double] = unary(a, spire.math.cos(a))
      def tan(a: Jet[Double]): Jet[Double] = unary(a, spire.math.tan(a))
      def exp(a: Jet[Double]): Jet[Double] = unary(a, spire.math.exp(a))
      def log(a: Jet[Double]): Jet[Double] = unary(a, spire.math.log(a))
      def sqrt(a: Jet[Double]): Jet[Double] = unary(a, spire.math.sqrt(a))

      /** The chain rule: a function with the given value and slope at `a.real`. */
      private def chain(a: Jet[Double], value: Double, slope: Double): Jet[Double] =
        Jet(value, a.infinitesimal.map(scale(slope, _)))

      override def sinh(a: Jet[Double]): Jet[Double] = unary(a, a.sinh)
      override def cosh(a: Jet[Double]): Jet[Double] = unary(a, a.cosh)
      override def tanh(a: Jet[Double]): Jet[Double] = unary(a, a.tanh)
      def asin(a: Jet[Double]): Jet[Double] = unary(a, a.asin)
      def acos(a: Jet[Double]): Jet[Double] = unary(a, a.acos)
      def atan(a: Jet[Double]): Jet[Double] = unary(a, a.atan)
      def gamma(a: Jet[Double]): Jet[Double] =
        val v = SpecialFunctions.gamma(a.real)
        chain(a, v, v * SpecialFunctions.digamma(a.real))
      end gamma

      // At 0, where |a| has a kink, this uses the subgradient 0, where Spire uses 1
      def abs(a: Jet[Double]): Jet[Double] = if a.real == 0.0 then Jet(0.0) else a.abs

      // Spire has no min or max for Jet. The slope of the selected argument. Where they are equal, the average, which is consistent with a slope of 0 for |a| at 0
      private def select(a: Jet[Double], b: Jet[Double], first: Boolean): Jet[Double] =
        if a.real.isNaN || b.real.isNaN then Jet(Double.NaN, a.infinitesimal.map(_ => Double.NaN))
        else if a.real == b.real then (a + b) / 2.0
        else if first then a
        else b
      def min(a: Jet[Double], b: Jet[Double]): Jet[Double] = select(a, b, a.real < b.real)
      def max(a: Jet[Double], b: Jet[Double]): Jet[Double] = select(a, b, a.real > b.real)

      // a mod b = a - q * b, where q = floor(a/b) is constant between jumps. Not Spire's %, whose partials are wrong: it also takes the floor of the partials of a/b.
      override def mod(a: Jet[Double], b: Jet[Double]): Jet[Double] =
        val v = summon[MathPiecewise[Double]].mod(a.real, b.real)
        val quotient = scala.math.rint((a.real - v) / b.real)
        Jet(v, (a - b * quotient).infinitesimal)
      end mod

      // Never reached: liftToJet replaces or rejects these.
      def floor(a: Jet[Double]): Jet[Double] = throw UnsupportedOperationException("floor has no useful gradient")
      def ceil(a: Jet[Double]): Jet[Double] = throw UnsupportedOperationException("ceil has no useful gradient")
      def sign(a: Jet[Double]): Jet[Double] = throw UnsupportedOperationException("sgn has no useful gradient")
    end new
  end makeMathTrig

  given MathShow[Jet[Double]] with
    def show(a: Jet[Double]): String =
      def fmtD(d: Double) = if d % 1 == 0 && !d.isInfinite then d.toLong.toString else d.toString
      val vs = fmtD(a.real)
      if a.infinitesimal.length == 1 then s"($vs, ${fmtD(a.infinitesimal(0))})"
      else
        val ds = a.infinitesimal.map(fmtD).mkString("[", ", ", "]")
        s"($vs, $ds)"
      end if
    end show
  end given

  /** Compute the value and ALL partial derivatives in a single evaluator pass.
    *
    * Uses `JetDim(n)` where `n = env.size`, assigning one infinitesimal dimension per variable (sorted alphabetically). The result contains the function value and a map from each
    * variable name to its partial derivative.
    */
  def gradient(
      expr: MathExpr[Double],
      env: Map[String, Double]
  ): Either[String, DiffResult] =
    val prepared = Evaluator.foldConstants(Evaluator.substituteConstantsPublic(expr))
    val varNames = env.keys.toSeq.sorted
    val n = varNames.size
    if n == 0 then
      Evaluator.eval(prepared) match
        case Numeric(v)   => Right(DiffResult(v, Map.empty))
        case EvalError(m) => Left(m)
        case _            => Left("Expression could not be fully evaluated")
    else
      boundary:
        given alg: MathTrig[Jet[Double]] = makeMathTrig(n)
        val lifted = liftToJet(prepared, n)
        val jetEnv: Map[String, Jet[Double]] = varNames.zipWithIndex.map { case (name, idx) =>
          name -> Jet(env(name), Array.tabulate(n)(i => if i == idx then 1.0 else 0.0))
        }.toMap
        Evaluator.eval[Jet[Double]](lifted, jetEnv) match
          case Numeric(j) =>
            val partials = varNames.zipWithIndex.map { case (name, idx) =>
              name -> j.infinitesimal(idx)
            }.toMap
            Right(DiffResult(j.real, partials))
          case EvalError(msg) => Left(msg)
          case _              => Left("Expression could not be fully evaluated")
        end match
    end if
  end gradient

  /** Compute the value and partial derivative w.r.t. one variable (convenience wrapper around `gradient`). */
  def differentiate(
      expr: MathExpr[Double],
      env: Map[String, Double],
      withRespectTo: String
  ): Either[String, (Double, Double)] =
    gradient(expr, env).map(dr => (dr.value, dr.partials.getOrElse(withRespectTo, 0.0)))

  /** Lift a `MathExpr[Double]` to `MathExpr[Jet[Double]]` with the given number of infinitesimal dimensions. Exits with an error at anything that has no gradient. */
  private def liftToJet(expr: MathExpr[Double], dim: Int)(using Label[Either[String, DiffResult]]): MathExpr[Jet[Double]] = expr match
    case StepFunction(name, arg) =>
      StepFunction.constant(name, arg) match
        case Right(v)     => Number(Jet(v, Array.fill(dim)(0.0)))
        case Left(reason) => break(Left(reason))
    case Number(v)             => Number(Jet(v, Array.fill(dim)(0.0)))
    case Symbol(n)             => Symbol(n)
    case Constant(n)           => Constant(n)
    case Add(l, r)             => Add(liftToJet(l, dim), liftToJet(r, dim))
    case Sub(l, r)             => Sub(liftToJet(l, dim), liftToJet(r, dim))
    case Mul(l, r)             => Mul(liftToJet(l, dim), liftToJet(r, dim))
    case Div(l, r)             => Div(liftToJet(l, dim), liftToJet(r, dim))
    case Pow(b, e)             => Pow(liftToJet(b, dim), liftToJet(e, dim))
    case Neg(e)                => Neg(liftToJet(e, dim))
    case FunctionCall(n, args) => FunctionCall(n, args.map(liftToJet(_, dim)))
    case Fraction(n, d)        => Fraction(liftToJet(n, dim), liftToJet(d, dim))
    case Root(deg, rad)        => Root(deg.map(liftToJet(_, dim)), liftToJet(rad, dim))
    case Group(e)              => Group(liftToJet(e, dim))
    case ExprSeq(es)           =>
      def liftSeq(items: List[MathExpr[Double]]): List[MathExpr[Jet[Double]]] = items match
        case AppliedFunction(call, rest) => liftToJet(call, dim) :: liftSeq(rest)
        case item :: rest                => liftToJet(item, dim) :: liftSeq(rest)
        case Nil                         => Nil
      ExprSeq(liftSeq(es))
    case BracketGroup(o, c, e)          => BracketGroup(o, c, liftToJet(e, dim))
    case Superscript(b, s)              => Superscript(liftToJet(b, dim), liftToJet(s, dim))
    case Subscript(b, s)                => Subscript(liftToJet(b, dim), liftToJet(s, dim))
    case Operator(s)                    => Operator(s)
    case TextNode(c)                    => TextNode(c)
    case SubSup(b, sub, sup)            => SubSup(liftToJet(b, dim), liftToJet(sub, dim), liftToJet(sup, dim))
    case Over(b, t)                     => Over(liftToJet(b, dim), liftToJet(t, dim))
    case Under(b, bot)                  => Under(liftToJet(b, dim), liftToJet(bot, dim))
    case Style(v, c)                    => Style(v, liftToJet(c, dim))
    case Enclose(n, c)                  => Enclose(n, liftToJet(c, dim))
    case Color(col, c)                  => Color(col, liftToJet(c, dim))
    case Sum(idx, lo, hi, body)         => Sum(liftToJet(idx, dim), liftToJet(lo, dim), liftToJet(hi, dim), liftToJet(body, dim))
    case Integral(v, lo, hi, body)      => Integral(liftToJet(v, dim), liftToJet(lo, dim), liftToJet(hi, dim), liftToJet(body, dim))
    case MathVector(elems)              => MathVector(elems.map(liftToJet(_, dim)))
    case Matrix(elems, r, c, rs, cs, o) => Matrix(elems.map(liftToJet(_, dim)), r, c, rs, cs, o)
end ForwardDiff
