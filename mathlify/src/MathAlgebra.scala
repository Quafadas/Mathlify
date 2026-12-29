package mathlify

// ── Type class hierarchy ─────────────────────────────────────────────────────

/** Minimum algebra: addition, subtraction, multiplication, negation, and lifting literals. */
trait MathRing[A]:
  def zero: A
  def one: A
  def fromLong(n: Long): A
  def fromDouble(d: Double): A
  def plus(a: A, b: A): A
  def minus(a: A, b: A): A
  def times(a: A, b: A): A
  def negate(a: A): A
end MathRing

/** Adds division. Not valid for all types (e.g. non-square matrices). */
trait MathField[A] extends MathRing[A]:
  def div(a: A, b: A): A

  /** True if dividing by `a` is an error. Override it if `a` can be zero without being equal to `zero`, as for a dual number. */
  def isZero(a: A): Boolean = a == zero
end MathField

/** Adds real-valued power. */
trait MathPow[A] extends MathField[A]:
  def pow(a: A, b: A): A
end MathPow

/** Full transcendental / trigonometric algebra. */
trait MathTrig[A] extends MathPow[A]:
  def sin(a: A): A
  def cos(a: A): A
  def tan(a: A): A
  def exp(a: A): A
  def log(a: A): A
  def sqrt(a: A): A

  // Defined from exp, so that existing instances keep working. Override them where the type has something faster or more accurate.
  def sinh(a: A): A = div(minus(exp(a), exp(negate(a))), fromDouble(2))
  def cosh(a: A): A = div(plus(exp(a), exp(negate(a))), fromDouble(2))
  // 1 - 2/(e^2a + 1), which does not overflow for large a
  def tanh(a: A): A = minus(one, div(fromDouble(2), plus(exp(times(fromDouble(2), a)), one)))
end MathTrig

/** Adds the inverse trigonometric functions. Optional, like [[MathPiecewise]]. */
trait MathInverseTrig[A] extends MathTrig[A]:
  def asin(a: A): A
  def acos(a: A): A
  def atan(a: A): A
end MathInverseTrig

/** Adds the gamma function, which also gives factorials: n! = Γ(n + 1). Optional, like [[MathPiecewise]]. */
trait MathGamma[A] extends MathTrig[A]:
  def gamma(a: A): A
end MathGamma

/** Adds absolute value, norm, floor, ceiling, sign, min, max and mod.
  *
  * Optional: with a plain [[MathTrig]], expressions using these operations are reported as unsupported.
  */
trait MathPiecewise[A] extends MathTrig[A]:
  def abs(a: A): A
  def floor(a: A): A
  def ceil(a: A): A

  /** -1, 0 or 1. */
  def sign(a: A): A
  def min(a: A, b: A): A
  def max(a: A, b: A): A

  /** The remainder of floored division, which takes the sign of `b`: -1 mod 3 is 2. */
  def mod(a: A, b: A): A = minus(a, times(b, floor(div(a, b))))

  /** For a scalar this is the absolute value. Override it for vectors and tensors. */
  def norm(a: A): A = abs(a)
end MathPiecewise

object MathTrig:
  given MathPiecewise[Double] with MathInverseTrig[Double] with MathGamma[Double] with
    val zero = 0.0
    val one = 1.0
    def fromLong(n: Long) = n.toDouble
    def fromDouble(d: Double) = d
    def plus(a: Double, b: Double) = a + b
    def minus(a: Double, b: Double) = a - b
    def times(a: Double, b: Double) = a * b
    def negate(a: Double) = -a
    def div(a: Double, b: Double) = a / b
    def pow(a: Double, b: Double) = scala.math.pow(a, b)
    def sin(a: Double) = scala.math.sin(a)
    def cos(a: Double) = scala.math.cos(a)
    def tan(a: Double) = scala.math.tan(a)
    def exp(a: Double) = scala.math.exp(a)
    def log(a: Double) = scala.math.log(a)
    def sqrt(a: Double) = scala.math.sqrt(a)
    def abs(a: Double) = scala.math.abs(a)
    def floor(a: Double) = scala.math.floor(a)
    def ceil(a: Double) = scala.math.ceil(a)
    def sign(a: Double) = scala.math.signum(a)
    def min(a: Double, b: Double) = scala.math.min(a, b)
    def max(a: Double, b: Double) = scala.math.max(a, b)
    override def mod(a: Double, b: Double) =
      val r = a % b // exact, but takes the sign of a
      if r != 0 && (r < 0) != (b < 0) then r + b else r
      end if
    end mod
    def gamma(a: Double) = SpecialFunctions.gamma(a)
    def asin(a: Double) = scala.math.asin(a)
    def acos(a: Double) = scala.math.acos(a)
    def atan(a: Double) = scala.math.atan(a)
    override def sinh(a: Double) = scala.math.sinh(a)
    override def cosh(a: Double) = scala.math.cosh(a)
    override def tanh(a: Double) = scala.math.tanh(a)
  end given
end MathTrig

/** Comparisons for numbers. Both are false if either argument is NaN, unlike with `Ordering`. */
trait MathCompare[A]:
  def less(a: A, b: A): Boolean
  def equal(a: A, b: A): Boolean
end MathCompare

object MathCompare:
  given MathCompare[Double] with
    def less(a: Double, b: Double): Boolean = a < b
    def equal(a: Double, b: Double): Boolean = a == b
  end given
end MathCompare

/** Converts a value of type A to a display string. */
trait MathShow[-A]:
  def show(a: A): String
end MathShow

object MathShow:
  /** Default `Double` display: whole numbers rendered without a decimal point (e.g. `3` instead of `3.0`) for cleaner mathematical output.
    */
  given MathShow[Double] with
    def show(a: Double): String =
      if a % 1 == 0 && !a.isInfinite then a.toLong.toString else a.toString
  end given
end MathShow
