package mathlify

/** Functions that `scala.math` lacks. */
private[mathlify] object SpecialFunctions:

  private val lanczos = Array(0.99999999999980993, 676.5203681218851, -1259.1392167224028, 771.32342877765313, -176.61502916214059, 12.507343278686905, -0.13857109526572012,
    9.9843695780195716e-6, 1.5056327351493116e-7)

  /** The gamma function, where Γ(n + 1) = n!. Exact for whole numbers as far as a Double allows, and otherwise accurate to about 13 digits. NaN at its poles, 0 and the negative
    * whole numbers.
    */
  def gamma(x: Double): Double =
    if x.isWhole && x <= 0 then Double.NaN
    else if x.isWhole && x <= 171 then (2 until x.toInt).foldLeft(1.0)(_ * _)
    else if x < 0.5 then math.Pi / (math.sin(math.Pi * (x - 2 * math.floor(x / 2))) * gamma(1 - x)) // reflection
    else if x > 172 then x * Double.PositiveInfinity // too large for a Double, and keeps NaN out of this branch
    else // Lanczos approximation, with g = 7
      val z = x - 1
      val t = z + 7.5
      val series = lanczos.zipWithIndex.map((c, i) => if i == 0 then c else c / (z + i)).sum
      val halfPower = math.pow(t, (z + 0.5) / 2) // the full power can overflow when the result does not
      math.sqrt(2 * math.Pi) * halfPower * math.exp(-t) * halfPower * series

  /** The digamma function, ψ(x) = Γ'(x)/Γ(x). */
  def digamma(x: Double): Double =
    if x <= 0 then if x.isWhole then Double.NaN else digamma(1 - x) - math.Pi / math.tan(math.Pi * (x - math.floor(x)))
    else
      // ψ(x) = ψ(x + 1) - 1/x, until x is large enough for the asymptotic series
      var shifted = x
      var result = 0.0
      while shifted < 10 do
        result -= 1 / shifted
        shifted += 1
      end while
      val f = 1 / (shifted * shifted)
      result + math.log(shifted) - 0.5 / shifted - f * (1.0 / 12 - f * (1.0 / 120 - f * (1.0 / 252 - f * (1.0 / 240 - f / 132))))
end SpecialFunctions
