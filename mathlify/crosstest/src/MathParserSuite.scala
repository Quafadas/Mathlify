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

  // ── abs, norm, floor and ceil ────────────────────────────────────────────────

  private def abs(e: MathExpr[Double]) = BracketGroup("∣", "∣", e)

  test("abs, norm, floor and ceil give the same AST as AsciiMath") {
    List("|x|", "abs(x)", "norm(x)", "floor(x)", "ceil(x)").foreach { s =>
      assert(MathParser.parse(s).isRight, s)
      assertEquals(MathParser.parse(s), AsciiMath.translate(s), s)
    }
  }

  test("bars nest where an operand is expected") {
    assertEquals(MathParser.parse("||x| - 1|"), Right(abs(Sub(abs(x), n(1)))))
    assertEquals(MathParser.parse("|x + |y||"), Right(abs(Add(x, abs(y)))))
  }

  test("bars after an operand close, or multiply if none are open") {
    assertEquals(MathParser.parse("2|x|"), Right(Mul(n(2), abs(x))))
    assertEquals(MathParser.parse("|x||y|"), Right(Mul(abs(x), abs(y))))
    assertEquals(MathParser.parse("|x| y |x|"), Right(Mul(Mul(abs(x), y), abs(x))))
    assertEquals(MathParser.parse("|x|-1"), Right(Sub(abs(x), n(1))))
    assertEquals(MathParser.parse("|2(y|x|)|"), Right(abs(Mul(n(2), Group(Mul(y, abs(x)))))))
  }

  test("bars with powers and negation") {
    assertEquals(MathParser.parse("-|x|^2"), Right(Neg(Pow(abs(x), n(2)))))
    assertEquals(MathParser.parse("x^|y|"), Right(Pow(x, abs(y))))
    assertEquals(MathParser.parse("|-x|"), Right(abs(Neg(x))))
  }

  test("unbalanced or empty bars are errors") {
    List("|x", "x|", "||", "|x|y|").foreach(s => assert(MathParser.parse(s).isLeft, s))
  }

  test("abs etc. are still ordinary names without a single argument") {
    assertEquals(MathParser.parse("floor"), Right(Symbol("floor")))
    assertEquals(MathParser.parse("abs(x, y)"), Right(FunctionCall("abs", List(x, y))))
  }

  // ── numbers ──────────────────────────────────────────────────────────────────

  test("scientific notation") {
    List("1e3" -> 1000.0, "1E3" -> 1000.0, "2.5e-3" -> 0.0025, "1e+2" -> 100.0).foreach { (s, v) =>
      assertEquals(MathParser.parse(s), Right(n(v)), s)
    }
    assertEquals(MathParser.parse("1e3*x"), Right(Mul(n(1000), x)))
  }

  test("a number next to the constant e is still a product") {
    assertEquals(MathParser.parse("2e"), Right(Mul(n(2), Constant("e"))))
    assertEquals(MathParser.parse("2e - 3"), Right(Sub(Mul(n(2), Constant("e")), n(3))))
    assertEquals(MathParser.parse("2exp(x)"), Right(Mul(n(2), FunctionCall("exp", List(x)))))
  }

end MathParserSuite
