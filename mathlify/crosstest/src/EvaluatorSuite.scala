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

end EvaluatorSuite
