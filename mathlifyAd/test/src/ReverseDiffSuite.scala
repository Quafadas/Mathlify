package mathlify

import munit.FunSuite
import MathExpr.*
import ReverseDiff.*

class ReverseDiffSuite extends FunSuite:

  // ── Helpers ───────────────────────────────────────────────────────────────

  private def assertGrad(
      result: Either[String, ForwardDiff.DiffResult],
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
      case Left(err) => fail(s"reverse gradient failed: $err")

  private def gradExpr(ascii: String, env: Map[String, Double]): Either[String, ForwardDiff.DiffResult] =
    AsciiMath.translate(ascii) match
      case Right(expr) => ReverseDiff.gradient(expr, env)
      case Left(err)   => fail(s"parse error: $err")

  private def reverseExpr(ascii: String, env: Map[String, Double]): Either[String, ReverseResult] =
    AsciiMath.translate(ascii) match
      case Right(expr) => ReverseDiff.reverseGradient(expr, env)
      case Left(err)   => fail(s"parse error: $err")

  // ── 1. Basic polynomial derivatives ───────────────────────────────────────

  test("reverse: d/dx(x^2) at x=3 gives value=9, partials x=6") {
    assertGrad(gradExpr("x^2", Map("x" -> 3.0)), 9.0, Map("x" -> 6.0))
  }

  test("reverse: d/dx(x^2) at x=0 gives value=0, partials x=0") {
    assertGrad(gradExpr("x^2", Map("x" -> 0.0)), 0.0, Map("x" -> 0.0))
  }

  test("reverse: d/dx(x^3) at x=2 gives value=8, partials x=12") {
    assertGrad(gradExpr("x^3", Map("x" -> 2.0)), 8.0, Map("x" -> 12.0))
  }

  test("reverse: 3x + 5 at x=1 gives value=8, partials x=3") {
    assertGrad(gradExpr("3x + 5", Map("x" -> 1.0)), 8.0, Map("x" -> 3.0))
  }

  // ── 2. Transcendental functions ───────────────────────────────────────────

  test("reverse: e^x at x=0 gives value=1, partials x=1") {
    assertGrad(gradExpr("e^x", Map("x" -> 0.0)), 1.0, Map("x" -> 1.0))
  }

  test("reverse: e^x at x=1 gives value=e, partials x=e") {
    assertGrad(gradExpr("e^x", Map("x" -> 1.0)), math.E, Map("x" -> math.E))
  }

  test("reverse: sin(x) at x=0 gives value=0, partials x=1") {
    assertGrad(gradExpr("sin(x)", Map("x" -> 0.0)), 0.0, Map("x" -> 1.0))
  }

  test("reverse: cos(x) at x=0 gives value=1, partials x=0") {
    assertGrad(gradExpr("cos(x)", Map("x" -> 0.0)), 1.0, Map("x" -> 0.0))
  }

  test("reverse: log(x) at x=1 gives value=0, partials x=1") {
    assertGrad(gradExpr("log(x)", Map("x" -> 1.0)), 0.0, Map("x" -> 1.0))
  }

  test("reverse: sqrt(x) at x=4 gives value=2, partials x=0.25") {
    assertGrad(gradExpr("sqrt(x)", Map("x" -> 4.0)), 2.0, Map("x" -> 0.25))
  }

  // ── 3. Chain rule compositions ────────────────────────────────────────────

  test("reverse: e^(x^2) at x=1 gives value=e, partials x=2e") {
    assertGrad(gradExpr("e^(x^2)", Map("x" -> 1.0)), math.E, Map("x" -> 2.0 * math.E))
  }

  test("reverse: sin(x^2) at x=0 gives value=0, partials x=0") {
    assertGrad(gradExpr("sin(x^2)", Map("x" -> 0.0)), 0.0, Map("x" -> 0.0))
  }

  test("reverse: sqrt(x^2 + 1) at x=0 gives value=1, partials x=0") {
    assertGrad(gradExpr("sqrt(x^2 + 1)", Map("x" -> 0.0)), 1.0, Map("x" -> 0.0))
  }

  // ── 4. Multivariable gradients ────────────────────────────────────────────

  test("reverse: x^2 * y + y^3 at (2,3) gives all partials") {
    assertGrad(
      gradExpr("x^2 * y + y^3", Map("x" -> 2.0, "y" -> 3.0)),
      39.0,
      Map("x" -> 12.0, "y" -> 31.0)
    )
  }

  test("reverse: x * y at (3,4) gives all partials") {
    assertGrad(
      gradExpr("x * y", Map("x" -> 3.0, "y" -> 4.0)),
      12.0,
      Map("x" -> 4.0, "y" -> 3.0)
    )
  }

  test("reverse: x / y at (4,2) gives all partials") {
    assertGrad(
      gradExpr("x / y", Map("x" -> 4.0, "y" -> 2.0)),
      2.0,
      Map("x" -> 0.5, "y" -> -1.0)
    )
  }

  test("reverse: sin(x) * cos(y) at (0, 0) gives all partials") {
    assertGrad(
      gradExpr("sin(x) * cos(y)", Map("x" -> 0.0, "y" -> 0.0)),
      0.0,
      Map("x" -> 1.0, "y" -> 0.0)
    )
  }

  // ── 5. Constants ──────────────────────────────────────────────────────────

  test("reverse: constant 5 gives empty partials") {
    assertGrad(gradExpr("5", Map.empty), 5.0, Map.empty)
  }

  test("reverse: pi at x=1 gives value=pi, no partials for unreferenced variable") {
    assertGrad(gradExpr("pi", Map("x" -> 1.0)), math.Pi, Map.empty)
  }

  // ── 6. Tape structure ─────────────────────────────────────────────────────

  test("tape for x * y has exactly 3 nodes") {
    val result = reverseExpr("x * y", Map("x" -> 3.0, "y" -> 4.0))
    assert(result.isRight, s"Expected Right, got $result")
    val rr = result.toOption.get
    assertEquals(rr.tape.length, 3)
    // Node 0: x (Var), Node 1: y (Var), Node 2: Mul
    assert(rr.tape(0).op.isInstanceOf[Op.Var], "Node 0 should be Var")
    assert(rr.tape(1).op.isInstanceOf[Op.Var], "Node 1 should be Var")
    assertEquals(rr.tape(2).op, Op.MulOp)
  }

  test("backSteps for x * y produces 2 steps") {
    val result = reverseExpr("x * y", Map("x" -> 3.0, "y" -> 4.0))
    val rr = result.toOption.get
    assertEquals(rr.backSteps.length, 2)
  }

  // ── 7. Agreement with forward mode ────────────────────────────────────────

  test("reverse mode agrees with forward mode on x^2 * sin(y) + exp(x)") {
    val env = Map("x" -> 1.5, "y" -> 0.7)
    val ascii = "x^2 * sin(y) + e^x"
    val parsed = AsciiMath.translate(ascii).toOption.get

    val fwd = ForwardDiff.gradient(parsed, env).toOption.get
    val rev = ReverseDiff.gradient(parsed, env).toOption.get

    assertEqualsDouble(rev.value, fwd.value, 1e-9, "values disagree")
    for (name, fwdDeriv) <- fwd.partials do assertEqualsDouble(rev.partials(name), fwdDeriv, 1e-9, s"∂f/∂$name disagrees")
    end for
  }

  // ── abs, norm, floor and ceil ──────────────────────────────────────────────

  test("reverse: |x| has slope sign(x), and 0 at the kink") {
    List(3.0 -> 1.0, -3.0 -> -1.0, 0.0 -> 0.0).foreach { (x, slope) =>
      List("|x|", "abs(x)", "norm(x)").foreach(s => assertGrad(gradExpr(s, Map("x" -> x)), x.abs, Map("x" -> slope)))
    }
  }

  test("reverse: chain rule through |x|") {
    // f = |x^2 - y| * y at x=1, y=3: value 6, ∂f/∂x = -2x*y = -6, ∂f/∂y = y + |x^2 - y| = 5
    assertGrad(gradExpr("|x^2 - y| * y", Map("x" -> 1.0, "y" -> 3.0)), 6.0, Map("x" -> -6.0, "y" -> 5.0))
  }

  test("reverse: floor and ceil of a variable are errors that say why") {
    List("floor(x)" -> "floor", "x + ceil(2x)" -> "ceil", "floor(x^2)" -> "floor").foreach { (s, name) =>
      assertEquals(gradExpr(s, Map("x" -> 0.0)).left.map(_.takeWhile(_ != ':')), Left(s"$name has no useful gradient"), s)
    }
    val call = MathExpr.FunctionCall("floor", List(MathExpr.Symbol("x")))
    assert(ReverseDiff.gradient(call, Map("x" -> 1.5)).isLeft)
  }

  test("reverse: floor and ceil of a constant are constants") {
    assertGrad(gradExpr("floor(2.7) * x + ceil(pi)", Map("x" -> 5.0)), 14.0, Map("x" -> 2.0))
  }

  // ── every function in the table ───────────────────────────────────────────

  test("reverse agrees with forward for every function") {
    Core.UnaryOp.functions.keys.foreach { name =>
      val call = MathExpr.FunctionCall(name, List(MathExpr.Symbol("x")))
      val env = Map("x" -> 0.7)
      (ReverseDiff.gradient(call, env), ForwardDiff.gradient(call, env)) match
        case (Right(r), Right(f)) =>
          assertEqualsDouble(r.value, f.value, 1e-12, name)
          assertEqualsDouble(r.partials("x"), f.partials("x"), 1e-12, name)
        case (r, f) => assertEquals(r, f, name)
      end match
    }
  }

  test("reverse: an unknown function is an error, not NaN") {
    val call = MathExpr.FunctionCall("foo", List(MathExpr.Symbol("x")))
    assertEquals(ReverseDiff.gradient(call, Map("x" -> 1.0)), Left("Unsupported function: foo"))
  }

  test("floor in an unparsed sequence is still rejected by both modes") {
    val seq = MathExpr.ExprSeq(List(MathExpr.Symbol("floor"), MathExpr.BracketGroup("(", ")", MathExpr.Symbol("x"))))
    assert(ReverseDiff.gradient(seq, Map("x" -> 1.5)).isLeft)
    assert(ForwardDiff.gradient(seq, Map("x" -> 1.5)).isLeft)
  }

  // ── nth roots ─────────────────────────────────────────────────────────────

  test("reverse: cube root of x at 8") {
    assertGrad(gradExpr("root(3)(x)", Map("x" -> 8.0)), 2.0, Map("x" -> 1.0 / 12.0))
  }

  test("reverse: variable degree root, x^(1/n) at x=8, n=3") {
    // ∂/∂x = x^(1/n - 1)/n, ∂/∂n = -x^(1/n) ln(x)/n²
    assertGrad(gradExpr("root(n)(x)", Map("x" -> 8.0, "n" -> 3.0)), 2.0, Map("x" -> 1.0 / 12.0, "n" -> -2.0 * math.log(8.0) / 9.0))
  }

  test("reverse: gradients of the new unary functions") {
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

  test("reverse: sgn of a variable is an error, sgn of a constant is not") {
    assert(gradExpr("sgn(x)", Map("x" -> 1.0)).left.exists(_.startsWith("sgn has no useful gradient")))
    assertGrad(gradExpr("sgn(-2) * x", Map("x" -> 5.0)), -5.0, Map("x" -> -1.0))
  }

  test("reverse: min, max and mod") {
    val env = Map("x" -> 7.5, "y" -> 2.0)
    assertGrad(gradExpr("min(x,y)", env), 2.0, Map("x" -> 0.0, "y" -> 1.0))
    assertGrad(gradExpr("max(x^2,y,3)", env), 56.25, Map("x" -> 15.0, "y" -> 0.0))
    assertGrad(gradExpr("max(x,y)", Map("x" -> 2.0, "y" -> 2.0)), 2.0, Map("x" -> 0.5, "y" -> 0.5))
    assertGrad(gradExpr("max(x,-x)", Map("x" -> 0.0)), 0.0, Map("x" -> 0.0)) // as for |x|
    assertGrad(gradExpr("x mod y", env), 1.5, Map("x" -> 1.0, "y" -> -3.0))
    assertGrad(gradExpr("-x mod y", env), 0.5, Map("x" -> -1.0, "y" -> 4.0))
    assertEquals(gradExpr("x mod 0", env).left.toOption, Some("Division by zero"))
  }

  test("reverse: factorial and gamma") {
    val euler = 0.5772156649015329
    assertGrad(gradExpr("n!", Map("n" -> 0.0)), 1.0, Map("n" -> -euler))
    assertGrad(gradExpr("n!", Map("n" -> 3.0)), 6.0, Map("n" -> 6 * (1 + 0.5 + 1.0 / 3 - euler)))
    assertGrad(gradExpr("x 3!", Map("x" -> 2.0)), 12.0, Map("x" -> 6.0))
    assertGrad(gradExpr("Gamma(x^2)", Map("x" -> 1.0)), 1.0, Map("x" -> -2 * euler))
  }

  // ── bugs found by AdPropertySuite ─────────────────────────────────────────

  test("reverse: division by zero is an error, whether or not the divisor is constant") {
    val env = Map("x" -> 0.0, "y" -> 2.0)
    List("y/x", "y/0", "y mod x", "1/(x y)", "csc(x)", "root(x)(y)").foreach { s =>
      assertEquals(gradExpr(s, env).left.toOption, Some("Division by zero"), s)
    }
  }

  test("reverse: a power of zero or of a negative number") {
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

  test("reverse: an infinite slope does not affect other variables") {
    assertGrad(gradExpr("sqrt(x) + 3y", Map("x" -> 0.0, "y" -> 1.0)), 3.0, Map("x" -> Double.PositiveInfinity, "y" -> 3.0))
  }

  test("reverse: min and max of NaN are NaN") {
    gradExpr("max(sqrt(x), y)", Map("x" -> -1.0, "y" -> 1.0)) match
      case Right(r) => assert(r.value.isNaN && r.partials("y").isNaN)
      case Left(m)  => fail(m)
  }

  test("reverse: dividing by a huge number") {
    assertGrad(gradExpr("ln(sech(x))", Map("x" -> 500.0)), math.log(2) - 500, Map("x" -> -1.0))
  }

  test("reverse: signs in a sequence of constants") {
    assertGrad(gradExpr("-(2) + 3 + x", Map("x" -> 1.0)), 2.0, Map("x" -> 1.0))
    assertGrad(gradExpr("x - -3", Map("x" -> 1.0)), 4.0, Map("x" -> 1.0))
    assertGrad(gradExpr("-7 mod 3 + x", Map("x" -> 1.0)), 3.0, Map("x" -> 1.0))
    assertGrad(gradExpr("2 * -3 + 4 + x", Map("x" -> 1.0)), -1.0, Map("x" -> 1.0))
  }

end ReverseDiffSuite
