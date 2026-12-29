package mathlify

import munit.FunSuite

class EvaluatorSuite extends FunSuite:

  private def eval(input: String): Either[String, EvalResult[Double]] =
    AsciiMath.translate(input).map(Evaluator.eval(_, Map("x" -> -3.5)))

  test("abs, norm, floor and ceil") {
    List("|x|" -> 3.5, "abs(x)" -> 3.5, "abs x" -> 3.5, "norm(x)" -> 3.5, "floor(x)" -> -4.0, "ceil(x)" -> -3.0, "|-3|" -> 3.0).foreach { (s, expected) =>
      assertEquals(eval(s), Right(Numeric(expected)), s)
    }
  }

  test("abs, floor and ceil inside larger expressions") {
    List("1 + |x|" -> 4.5, "2|x|" -> 7.0, "-|x|" -> -3.5, "|x|^2" -> 12.25, "|x|/2" -> 1.75, "|x||x|" -> 12.25, "|x + 1|" -> 2.5, "floor(x/2) + ceil(x)" -> -5.0)
      .foreach { (s, expected) =>
        assertEquals(eval(s), Right(Numeric(expected)), s)
      }
  }

  test("they can also be evaluated as function calls") {
    val call = MathExpr.FunctionCall("floor", List(MathExpr.Symbol("x")))
    assertEquals(Evaluator.eval(call, Map("x" -> -3.5)), Numeric(-4.0))
  }

  test("mismatched delimiters are an error") {
    val expr = MathExpr.BracketGroup("⌊", "⌉", MathExpr.Symbol("x"))
    assertEquals(Evaluator.eval(expr, Map("x" -> -3.5)), EvalError("Unsupported brackets: ⌊ ⌉"))
  }

  test("|x| of a matrix is an error, not an elementwise abs") {
    assert(eval("|((1,2),(3,4))|").exists(_.isInstanceOf[EvalError]))
  }

  test("plain brackets still group") {
    List("(x)", "[x]", "{x}", "{:x:}", "(x").foreach { s =>
      assertEquals(eval(s), Right(Numeric(-3.5)))
    }
  }

  test("asin, acos and atan are functions, not a times sin, cos and tan") {
    List("asin(x)", "acos(x)", "atan(x)", "asinh(x)", "acosh(x)", "atanh(x)").foreach { s =>
      val name = s.takeWhile(_ != '(')
      AsciiMath.translate(s) match
        case Right(MathExpr.ExprSeq(MathExpr.Operator(op) :: _ :: Nil)) => assertEquals(op, s"arc${name.drop(1)}")
        case other                                                      => fail(s"$s: $other")
      end match
    }
    assertEquals(AsciiMath.translate("a tan(x)").map(Evaluator.freeVars(_)), Right(Set("a", "x")))
  }

  test("constant folding agrees with evaluation for every function") {
    Core.UnaryOp.functions.foreach { (name, op) =>
      val call = MathExpr.FunctionCall(name, List(MathExpr.Number(0.7)))
      assertEquals(Evaluator.foldConstants(call), op.applyTo(0.7).fold(fail(_), MathExpr.Number(_)), name)
    }
  }

  test("unary functions, in both parsers") {
    val x = 0.6
    List[(String, Double)](
      "ln(x)" -> math.log(x),
      "log(x)" -> math.log(x),
      "log_2(x)" -> math.log(x) / math.log(2),
      "sinh(x)" -> math.sinh(x),
      "cosh(x)" -> math.cosh(x),
      "tanh(x)" -> math.tanh(x),
      "arcsin(x)" -> math.asin(x),
      "acos(x)" -> math.acos(x),
      "atan(x)" -> math.atan(x),
      "sec(x)" -> 1 / math.cos(x),
      "csc(x)" -> 1 / math.sin(x),
      "cot(x)" -> 1 / math.tan(x),
      "sech(x)" -> 1 / math.cosh(x),
      "csch(x)" -> 1 / math.sinh(x),
      "coth(x)" -> 1 / math.tanh(x),
      "sgn(-x)" -> -1.0,
      "2 ln(x)" -> 2 * math.log(x),
      "x sin(x) cos(x)" -> x * math.sin(x) * math.cos(x),
      "3 log_2(x) - 1" -> (3 * math.log(x) / math.log(2) - 1)
    ).foreach { (s, expected) =>
      List(AsciiMath.translate(s), MathParser.parse(s)).foreach { parsed =>
        parsed.map(Evaluator.eval(_, Map("x" -> x))) match
          case Right(Numeric(v)) => assertEqualsDouble(v, expected, 1e-12, s)
          case other             => fail(s"$s: $other")
      }
    }
  }

  test("a pole is an error") {
    assertEquals(AsciiMath.translate("csc(0)").map(Evaluator.eval(_)), Right(EvalError("Division by zero")))
  }

  test("log_2 without an argument is still a variable in MathParser") {
    assertEquals(MathParser.parse("log_2").map(Evaluator.freeVars(_)), Right(Set("log_2")))
  }

  test("min, max and mod, in both parsers") {
    val env = Map("x" -> 7.5, "y" -> -2.0, "z" -> 3.0)
    List[(String, Double)](
      "min(x,y)" -> -2,
      "max(x,y)" -> 7.5,
      "min(x,y,z)" -> -2,
      "max(y,z,x+1)" -> 8.5,
      "max(min(x,z),y)" -> 3,
      "2 min(x,z)" -> 6,
      "mod(x,z)" -> 1.5,
      "x mod z" -> 1.5,
      "y mod z" -> 1,
      "x mod y" -> -0.5,
      "x mod -2" -> -0.5,
      "6 mod z" -> 0,
      "2x mod z" -> 0,
      "1 + x mod z" -> 2.5,
      "x mod (z + 1)" -> 3.5,
      "x mod z * 2" -> 3,
      "2 mod(x,z)" -> 3
    ).foreach { (s, expected) =>
      List(AsciiMath.translate(s), MathParser.parse(s)).foreach { parsed =>
        parsed.map(Evaluator.eval(_, env)) match
          case Right(Numeric(v)) => assertEqualsDouble(v, expected, 1e-12, s)
          case other             => fail(s"$s: $other")
        end match
        assertEquals(parsed.map(Evaluator.freeVars(_)).map(_ -- env.keySet), Right(Set.empty[String]), s)
      }
    }
  }

  test("min, max and mod errors") {
    List(
      "min(x)" -> "Function min takes at least 2 arguments, got 1",
      "mod(x,2,3)" -> "Function mod takes 2 arguments, got 3",
      "x mod 0" -> "Division by zero"
    ).foreach { (s, message) =>
      List(AsciiMath.translate(s), MathParser.parse(s)).foreach { parsed =>
        assertEquals(parsed.map(Evaluator.eval(_, Map("x" -> 1.0))), Right(EvalError(message)), s)
      }
    }
  }

  test("a name that starts with mod is still a variable") {
    assertEquals(MathParser.parse("2 model").map(Evaluator.freeVars(_)), Right(Set("model")))
  }

  test("factorials, in both parsers") {
    val env = Map("n" -> 5.0, "k" -> 2.0, "x_1" -> 3.0)
    List[(String, Double)](
      "n!" -> 120,
      "0!" -> 1,
      "2n!" -> 240,
      "-n!" -> -120,
      "(n+1)!" -> 720,
      "n!/2" -> 60,
      "1/k!" -> 0.5,
      "n!/(k!(n-k)!)" -> 10,
      "x_1! + 1" -> 7,
      "0.5!" -> math.sqrt(math.Pi) / 2,
      "Gamma(n)" -> 24
    ).foreach { (s, expected) =>
      List(AsciiMath.translate(s), MathParser.parse(s)).foreach { parsed =>
        parsed.map(Evaluator.eval(_, env)) match
          case Right(Numeric(v)) => assertEqualsDouble(v, expected, 1e-12 * expected.abs, s)
          case other             => fail(s"$s: $other")
        end match
        assertEquals(parsed.map(Evaluator.freeVars(_)).map(_ -- env.keySet), Right(Set.empty[String]), s)
      }
    }
  }

  test("a double factorial is an error, not a repeated factorial") {
    assert(MathParser.parse("n!!").isLeft)
    AsciiMath.translate("n!!").map(Evaluator.eval(_, Map("n" -> 3.0))) match
      case Right(_: EvalError) =>
      case other               => fail(s"$other")
    end match
  }

  test("!= is not a factorial") {
    assertEquals(AsciiMath.translate("n != 2"), Right(MathExpr.ExprSeq[Double](List(MathExpr.Symbol("n"), MathExpr.Operator("≠"), MathExpr.Number(2.0)))))
  }

  test("a fraction of factorials displays as one") {
    import MathExpr.*
    def factorial(e: MathExpr[Double]) = ExprSeq(List(e, Operator("!")))
    assertEquals(AsciiMath.translate("n!/k!"), Right(Fraction[Double](factorial(Symbol("n")), factorial(Symbol("k")))))
  }

  test("gamma and digamma") {
    import SpecialFunctions.*
    // reference values from Python's math.gamma and from known closed forms
    List(
      0.1 -> 9.513507698668732,
      0.5 -> 1.7724538509055159,
      1.5 -> 0.886226925452758,
      4.3 -> 8.855343360454034,
      33.7 -> 3.032162654739872e+36,
      150.5 -> 4.661072627097377e+261,
      170.9 -> 4.341324334535225e+306,
      -0.5 -> -3.544907701811032,
      -3.7 -> 0.25164399590242265,
      -10.2 -> -9.184935416782052e-07
    ).foreach((x, v) => assertEqualsDouble(gamma(x) / v, 1, 1e-12, s"gamma($x)"))
    assertEquals(gamma(171), (2 to 170).foldLeft(1.0)(_ * _))
    assertEquals(gamma(200.5), Double.PositiveInfinity)
    assert(gamma(0).isNaN && gamma(-3).isNaN && gamma(Double.NaN).isNaN)
    assertEqualsDouble(digamma(1), -0.5772156649015329, 1e-13)
    assertEqualsDouble(digamma(0.5), -1.9635100260214235, 1e-13)
    assertEqualsDouble(digamma(-0.5), 0.03648997397857652, 1e-13)
    assertEqualsDouble(digamma(100), 4.600161852738087, 1e-13)
  }

  test("consecutive signs, and signs before mod") {
    // constant folding used to drop or misplace these
    List("x - -3" -> 4.0, "x + -3" -> -2.0, "x - -x" -> 2.0, "-(2) + 3" -> 1.0, "-7 mod 3" -> 2.0, "2 * -3 + 4" -> -2.0, "2 - 3 - -4 - x" -> 2.0).foreach { (s, expected) =>
      List(AsciiMath.translate(s), MathParser.parse(s)).foreach { parsed =>
        assertEquals(parsed.map(Evaluator.eval(_, Map("x" -> 1.0))), Right(Numeric(expected)), s)
      }
    }
  }

end EvaluatorSuite
