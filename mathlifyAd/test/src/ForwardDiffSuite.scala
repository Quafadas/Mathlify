package mathlify

import munit.FunSuite
import MathExpr.*
import ForwardDiff.*

class ForwardDiffSuite extends FunSuite:

  // ── Helpers ───────────────────────────────────────────────────────────────

  private def assertDiff(
      result: Either[String, (Double, Double)],
      expectedVal: Double,
      expectedDeriv: Double,
      tol: Double = 1e-9
  ): Unit =
    result match
      case Right((v, d)) =>
        assertEqualsDouble(v, expectedVal, tol, s"value mismatch")
        assertEqualsDouble(d, expectedDeriv, tol, s"deriv mismatch")
      case Left(err) => fail(s"differentiate failed: $err")

  private def assertGrad(
      result: Either[String, DiffResult],
      expectedVal: Double,
      expectedPartials: Map[String, Double],
      tol: Double = 1e-9
  ): Unit =
    result match
      case Right(dr) =>
        assertEqualsDouble(dr.value, expectedVal, tol, "value mismatch")
        expectedPartials.foreach { case (name, expected) =>
          dr.partials.get(name) match
            case Some(actual) => assertEqualsDouble(actual, expected, tol, s"∂f/∂$name mismatch")
            case None         => fail(s"missing partial for $name")
        }
      case Left(err) => fail(s"gradient failed: $err")

  private def diffExpr(ascii: String, env: Map[String, Double], wrt: String): Either[String, (Double, Double)] =
    AsciiMath.translate(ascii) match
      case Right(expr) => differentiate(expr, env, wrt)
      case Left(err)   => fail(s"parse error: $err")

  private def gradExpr(ascii: String, env: Map[String, Double]): Either[String, DiffResult] =
    AsciiMath.translate(ascii) match
      case Right(expr) => gradient(expr, env)
      case Left(err)   => fail(s"parse error: $err")

  // ── 1. Basic polynomial derivatives ───────────────────────────────────────

  test("d/dx(x^2) at x=3 gives value=9, deriv=6") {
    assertDiff(diffExpr("x^2", Map("x" -> 3.0), "x"), 9.0, 6.0)
  }

  test("d/dx(x^2) at x=0 gives value=0, deriv=0") {
    assertDiff(diffExpr("x^2", Map("x" -> 0.0), "x"), 0.0, 0.0)
  }

  test("d/dx(x^3) at x=2 gives value=8, deriv=12") {
    assertDiff(diffExpr("x^3", Map("x" -> 2.0), "x"), 8.0, 12.0)
  }

  test("d/dx(3x + 5) at x=1 gives value=8, deriv=3") {
    assertDiff(diffExpr("3x + 5", Map("x" -> 1.0), "x"), 8.0, 3.0)
  }

  // ── 2. Transcendental functions ───────────────────────────────────────────

  test("d/dx(e^x) at x=0 gives value=1, deriv=1") {
    assertDiff(diffExpr("e^x", Map("x" -> 0.0), "x"), 1.0, 1.0)
  }

  test("d/dx(e^x) at x=1 gives value=e, deriv=e") {
    assertDiff(diffExpr("e^x", Map("x" -> 1.0), "x"), math.E, math.E)
  }

  test("d/dx(sin(x)) at x=0 gives value=0, deriv=1") {
    assertDiff(diffExpr("sin(x)", Map("x" -> 0.0), "x"), 0.0, 1.0)
  }

  test("d/dx(cos(x)) at x=0 gives value=1, deriv=0") {
    assertDiff(diffExpr("cos(x)", Map("x" -> 0.0), "x"), 1.0, 0.0)
  }

  test("d/dx(log(x)) at x=1 gives value=0, deriv=1") {
    assertDiff(diffExpr("log(x)", Map("x" -> 1.0), "x"), 0.0, 1.0)
  }

  test("d/dx(sqrt(x)) at x=4 gives value=2, deriv=0.25") {
    assertDiff(diffExpr("sqrt(x)", Map("x" -> 4.0), "x"), 2.0, 0.25)
  }

  // ── 3. Chain rule compositions ────────────────────────────────────────────

  test("d/dx(e^(x^2)) at x=1 gives value=e, deriv=2e") {
    assertDiff(diffExpr("e^(x^2)", Map("x" -> 1.0), "x"), math.E, 2.0 * math.E)
  }

  test("d/dx(sin(x^2)) at x=0 gives value=0, deriv=0") {
    assertDiff(diffExpr("sin(x^2)", Map("x" -> 0.0), "x"), 0.0, 0.0)
  }

  test("d/dx(sqrt(x^2 + 1)) at x=0 gives value=1, deriv=0") {
    assertDiff(diffExpr("sqrt(x^2 + 1)", Map("x" -> 0.0), "x"), 1.0, 0.0)
  }

  // ── 4. Partial derivatives (single-variable API) ─────────────────────────

  test("d/dx(x^2 * y + y^3) at x=2,y=3 gives value=39, deriv=12") {
    assertDiff(diffExpr("x^2 * y + y^3", Map("x" -> 2.0, "y" -> 3.0), "x"), 39.0, 12.0)
  }

  test("d/dy(x^2 * y + y^3) at x=2,y=3 gives value=39, deriv=31") {
    assertDiff(diffExpr("x^2 * y + y^3", Map("x" -> 2.0, "y" -> 3.0), "y"), 39.0, 31.0)
  }

  test("d/dx(x * y) at x=3,y=4 gives value=12, deriv=4") {
    assertDiff(diffExpr("x * y", Map("x" -> 3.0, "y" -> 4.0), "x"), 12.0, 4.0)
  }

  test("d/dy(x * y) at x=3,y=4 gives value=12, deriv=3") {
    assertDiff(diffExpr("x * y", Map("x" -> 3.0, "y" -> 4.0), "y"), 12.0, 3.0)
  }

  // ── 5. Division / quotient rule ──────────────────────────────────────────

  test("d/dx(x / y) at x=4,y=2 gives value=2, deriv=0.5") {
    assertDiff(diffExpr("x / y", Map("x" -> 4.0, "y" -> 2.0), "x"), 2.0, 0.5)
  }

  test("d/dy(x / y) at x=4,y=2 gives value=2, deriv=-1") {
    assertDiff(diffExpr("x / y", Map("x" -> 4.0, "y" -> 2.0), "y"), 2.0, -1.0)
  }

  // ── 6. Constants have zero derivative ─────────────────────────────────────

  test("d/dx(5) at x=1 gives value=5, deriv=0") {
    assertDiff(diffExpr("5", Map("x" -> 1.0), "x"), 5.0, 0.0)
  }

  test("d/dx(pi) at x=1 gives value=pi, deriv=0") {
    assertDiff(diffExpr("pi", Map("x" -> 1.0), "x"), math.Pi, 0.0)
  }

  // ── 7. Gradient: all partial derivatives in one pass ─────────────────────

  test("gradient of x^2 * y + y^3 at (2,3) gives all partials") {
    assertGrad(
      gradExpr("x^2 * y + y^3", Map("x" -> 2.0, "y" -> 3.0)),
      39.0,
      Map("x" -> 12.0, "y" -> 31.0)
    )
  }

  test("gradient of x * y at (3,4) gives all partials") {
    assertGrad(
      gradExpr("x * y", Map("x" -> 3.0, "y" -> 4.0)),
      12.0,
      Map("x" -> 4.0, "y" -> 3.0)
    )
  }

  test("gradient of x / y at (4,2) gives all partials") {
    assertGrad(
      gradExpr("x / y", Map("x" -> 4.0, "y" -> 2.0)),
      2.0,
      Map("x" -> 0.5, "y" -> -1.0)
    )
  }

  test("gradient of sin(x) * cos(y) at (0, 0) gives all partials") {
    assertGrad(
      gradExpr("sin(x) * cos(y)", Map("x" -> 0.0, "y" -> 0.0)),
      0.0,
      Map("x" -> 1.0, "y" -> 0.0)
    )
  }

  test("gradient of constant expression gives empty partials") {
    assertGrad(
      gradExpr("5", Map.empty),
      5.0,
      Map.empty
    )
  }

  // ── abs, norm, floor and ceil ──────────────────────────────────────────────

  test("forward: |x| has slope sign(x), and 0 at the kink") {
    List(3.0 -> 1.0, -3.0 -> -1.0, 0.0 -> 0.0).foreach { (x, slope) =>
      List("|x|", "abs(x)", "norm(x)").foreach(s => assertGrad(gradExpr(s, Map("x" -> x)), x.abs, Map("x" -> slope)))
    }
  }

  test("forward: chain rule through |x|") {
    // f = |x^2 - y| * y at x=1, y=3: value 6, ∂f/∂x = -2x*y = -6, ∂f/∂y = y + |x^2 - y| = 5
    assertGrad(gradExpr("|x^2 - y| * y", Map("x" -> 1.0, "y" -> 3.0)), 6.0, Map("x" -> -6.0, "y" -> 5.0))
  }

  test("forward: floor and ceil of a variable are errors that say why") {
    List("floor(x)" -> "floor", "x + ceil(2x)" -> "ceil", "floor(x^2)" -> "floor").foreach { (s, name) =>
      assertEquals(gradExpr(s, Map("x" -> 0.0)).left.map(_.takeWhile(_ != ':')), Left(s"$name has no useful gradient"), s)
    }
    val call = MathExpr.FunctionCall("floor", List(MathExpr.Symbol("x")))
    assert(ForwardDiff.gradient(call, Map("x" -> 1.5)).isLeft)
  }

  test("forward: floor and ceil of a constant are constants") {
    assertGrad(gradExpr("floor(2.7) * x + ceil(pi)", Map("x" -> 5.0)), 14.0, Map("x" -> 2.0))
  }

  test("forward: gradients of the new unary functions") {
    // compared with a central difference
    val x = 0.6
    val h = 1e-6
    List(
      "sinh(x)",
      "cosh(x)",
      "tanh(x)",
      "arcsin(x)",
      "arccos(x)",
      "arctan(x)",
      "ln(x)",
      "log_2(x)",
      "sec(x)",
      "csc(x)",
      "cot(x)",
      "sech(x)",
      "csch(x)",
      "coth(x)",
      "2 tanh(x^2)"
    )
      .foreach { s =>
        def f(at: Double) = AsciiMath.translate(s).map(Evaluator.eval(_, Map("x" -> at))) match
          case Right(Numeric(v)) => v
          case other             => fail(s"$s: $other")
        gradExpr(s, Map("x" -> x)) match
          case Right(r) =>
            assertEqualsDouble(r.value, f(x), 1e-12, s)
            assertEqualsDouble(r.partials("x"), (f(x + h) - f(x - h)) / (2 * h), 1e-7, s)
          case Left(m) => fail(s"$s: $m")
        end match
      }
  }

  test("forward: sgn of a variable is an error, sgn of a constant is not") {
    assert(gradExpr("sgn(x)", Map("x" -> 1.0)).left.exists(_.startsWith("sgn has no useful gradient")))
    assertGrad(gradExpr("sgn(-2) * x", Map("x" -> 5.0)), -5.0, Map("x" -> -1.0))
  }

  test("forward: min, max and mod") {
    val env = Map("x" -> 7.5, "y" -> 2.0)
    assertGrad(gradExpr("min(x,y)", env), 2.0, Map("x" -> 0.0, "y" -> 1.0))
    assertGrad(gradExpr("max(x^2,y,3)", env), 56.25, Map("x" -> 15.0, "y" -> 0.0))
    assertGrad(gradExpr("max(x,y)", Map("x" -> 2.0, "y" -> 2.0)), 2.0, Map("x" -> 0.5, "y" -> 0.5))
    assertGrad(gradExpr("max(x,-x)", Map("x" -> 0.0)), 0.0, Map("x" -> 0.0)) // as for |x|
    assertGrad(gradExpr("x mod y", env), 1.5, Map("x" -> 1.0, "y" -> -3.0))
    assertGrad(gradExpr("-x mod y", env), 0.5, Map("x" -> -1.0, "y" -> 4.0))
    assertEquals(gradExpr("x mod 0", env).left.toOption, Some("Division by zero"))
  }

  test("forward: factorial and gamma") {
    val euler = 0.5772156649015329
    assertGrad(gradExpr("n!", Map("n" -> 0.0)), 1.0, Map("n" -> -euler))
    assertGrad(gradExpr("n!", Map("n" -> 3.0)), 6.0, Map("n" -> 6 * (1 + 0.5 + 1.0 / 3 - euler)))
    assertGrad(gradExpr("x 3!", Map("x" -> 2.0)), 12.0, Map("x" -> 6.0))
    assertGrad(gradExpr("Gamma(x^2)", Map("x" -> 1.0)), 1.0, Map("x" -> -2 * euler))
  }

  // ── bugs found by AdPropertySuite ─────────────────────────────────────────

  test("forward: division by zero is an error, whether or not the divisor is constant") {
    val env = Map("x" -> 0.0, "y" -> 2.0)
    List("y/x", "y/0", "y mod x", "1/(x y)", "csc(x)", "root(x)(y)").foreach { s =>
      assertEquals(gradExpr(s, env).left.toOption, Some("Division by zero"), s)
    }
  }

  test("forward: a power of zero or of a negative number") {
    // only the slope in the exponent is undefined for a negative base
    gradExpr("x^y + z", Map("x" -> -2.0, "y" -> 2.0, "z" -> 1.0)) match
      case Right(r) =>
        assertEquals((r.value, r.partials("x"), r.partials("z")), (5.0, -4.0, 1.0))
        assert(r.partials("y").isNaN)
      case Left(m) => fail(m)
    end match
    assertGrad(gradExpr("x^y", Map("x" -> 0.0, "y" -> 2.0)), 0.0, Map("x" -> 0.0, "y" -> 0.0))
    assertGrad(gradExpr("x^0", Map("x" -> 0.0)), 1.0, Map("x" -> 0.0))
  }

  test("forward: an infinite slope does not affect other variables") {
    assertGrad(gradExpr("sqrt(x) + 3y", Map("x" -> 0.0, "y" -> 1.0)), 3.0, Map("x" -> Double.PositiveInfinity, "y" -> 3.0))
  }

  test("forward: min and max of NaN are NaN") {
    gradExpr("max(sqrt(x), y)", Map("x" -> -1.0, "y" -> 1.0)) match
      case Right(r) => assert(r.value.isNaN && r.partials("y").isNaN)
      case Left(m)  => fail(m)
  }

  test("forward: dividing by a huge number") {
    assertGrad(gradExpr("ln(sech(x))", Map("x" -> 500.0)), math.log(2) - 500, Map("x" -> -1.0))
  }

  test("forward: signs in a sequence of constants") {
    assertGrad(gradExpr("-(2) + 3 + x", Map("x" -> 1.0)), 2.0, Map("x" -> 1.0))
    assertGrad(gradExpr("x - -3", Map("x" -> 1.0)), 4.0, Map("x" -> 1.0))
    assertGrad(gradExpr("-7 mod 3 + x", Map("x" -> 1.0)), 3.0, Map("x" -> 1.0))
    assertGrad(gradExpr("2 * -3 + 4 + x", Map("x" -> 1.0)), -1.0, Map("x" -> 1.0))
  }

end ForwardDiffSuite
