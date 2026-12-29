package mathlify

import munit.FunSuite

class EvaluatorSuite extends FunSuite:

  private def eval(input: String): Either[String, EvalResult[Double]] =
    AsciiMath.translate(input).map(Evaluator.eval(_, Map("x" -> -3.5)))

  test("abs, norm, floor and ceil are errors, not silently ignored") {
    List("|x|", "abs(x)", "norm(x)", "floor(x)", "ceil(x)", "1 + |x|", "|-3|").foreach { s =>
      eval(s) match
        case Right(EvalError(m)) => assert(m.startsWith("Unsupported brackets"), s"$s: $m")
        case other               => fail(s"$s: expected an error, got $other")
    }
  }

  test("plain brackets still group") {
    List("(x)", "[x]", "{x}", "{:x:}", "(x").foreach { s =>
      assertEquals(eval(s), Right(Numeric(-3.5)))
    }
  }

end EvaluatorSuite
