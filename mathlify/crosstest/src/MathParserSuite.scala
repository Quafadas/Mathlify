package mathlify

import munit.FunSuite
import MathExpr.*

class MathParserSuite extends FunSuite:

  private val x = Symbol("x")
  private val y = Symbol("y")
  private def n(d: Double) = Number(d)

  private def evalAt3(input: String): Either[String, EvalResult[Double]] =
    MathParser.parse(input).map(Evaluator.eval(_, Map("x" -> 3.0, "y" -> 2.0)))

  // ── unary minus vs power ─────────────────────────────────────────────────────

  test("power binds tighter than unary minus") {
    assertEquals(MathParser.parse("-x^2"), Right(Neg(Pow(x, n(2)))))
    assertEquals(evalAt3("-x^2"), Right(Numeric(-9.0)))
  }

  test("brackets still allow a negative base") {
    assertEquals(MathParser.parse("(-x)^2"), Right(Pow(Group(Neg(x)), n(2))))
    assertEquals(evalAt3("(-x)^2"), Right(Numeric(9.0)))
  }

  test("gaussian exponent has the right sign") {
    assertEquals(evalAt3("-x^2/2"), Right(Numeric(-4.5)))
  }

  test("double negation of a power") {
    assertEquals(MathParser.parse("--x^2"), Right(Neg(Neg(Pow(x, n(2))))))
  }

  test("unary minus after a binary operator") {
    assertEquals(MathParser.parse("y*-x^2"), Right(Mul(y, Neg(Pow(x, n(2))))))
    assertEquals(MathParser.parse("y - -x^2"), Right(Sub(y, Neg(Pow(x, n(2))))))
  }

  test("agrees with AsciiMath on the sign of -x^2") {
    val ascii = AsciiMath.translate("-x^2").map(Evaluator.eval(_, Map("x" -> 3.0)))
    assertEquals(evalAt3("-x^2"), ascii)
  }

  // ── exponents ────────────────────────────────────────────────────────────────

  test("negative exponent") {
    assertEquals(MathParser.parse("x^-1"), Right(Pow(x, Neg(n(1)))))
  }

  test("power is right-associative") {
    assertEquals(MathParser.parse("2^3^2"), Right(Pow(n(2), Pow(n(3), n(2)))))
    assertEquals(evalAt3("2^3^2"), Right(Numeric(512.0)))
  }

  test("subscript binds tighter than power") {
    assertEquals(MathParser.parse("x_1^2"), Right(Pow(Subscript(x, n(1)), n(2))))
  }

  test("exponent does not swallow implicit multiplication") {
    assertEquals(MathParser.parse("x^2y"), Right(Mul(Pow(x, n(2)), y)))
  }

end MathParserSuite
