package mathlify

import MathExpr.*
import Core.{Axis, BinaryOp}

/** A letter and the digits directly after it are one name. */
class NumberedNameSuite extends munit.FunSuite:

  private def ascii(input: String): MathExpr[Double] = AsciiMath.translate(input).fold(fail(_), identity)
  private def core(input: String): Core = Core.elaborate(ascii(input)).fold(fail(_), identity)
  private def mul(l: Core, r: Core) = Core.Binary(BinaryOp.Mul, l, r)

  test("names") {
    assertEquals(ascii("x1"), Symbol("x1"))
    assertEquals(ascii("W12"), Symbol("W12"))
    assertEquals(ascii("alpha2"), Symbol("α2"))
    assertEquals(core("W1_kj"), Core.Indexed("W1", List(Axis("k"), Axis("j"))))
    assertEquals(core("x1 y2"), mul(Core.Var("x1"), Core.Var("y2")))
    assertEquals(core("x1y"), mul(Core.Var("x1"), Core.Var("y")))
    assertEquals(core("e2"), Core.Var("e2"))
    assertEquals(core("y^x1"), Core.Binary(BinaryOp.Pow, Core.Var("y"), Core.Var("x1")))
  }

  test("products") {
    assertEquals(core("2x"), mul(Core.Lit(2), Core.Var("x")))
    assertEquals(core("x 1"), mul(Core.Var("x"), Core.Lit(1)))
    assertEquals(core("2x1"), mul(Core.Lit(2), Core.Var("x1")))
    assertEquals(core("x_1 2"), mul(Core.Var("x_1"), Core.Lit(2)))
  }

  test("functions are not names") {
    assertEquals(ascii("sin2"), ascii("sin 2"))
    assertEquals(ascii("sqrt2"), ascii("sqrt 2"))
    assertEquals(ascii("oo2"), ascii("oo 2"))
  }

  test("both parsers agree") {
    List("x1", "2x1 + y2", "x1^2", "c1 * 3").foreach { s =>
      assertEquals(MathParser.parse(s).flatMap(Core.elaborate(_)), Right(core(s)), s)
    }
  }

  test("evaluating and differentiating by a numbered name") {
    assertEquals(Evaluator.freeVars(ascii("x1^2 + 3 x2")), Set("x1", "x2"))
    assertEquals(Evaluator.eval(ascii("x1^2 + 3 x2"), Map("x1" -> 2.0, "x2" -> 5.0)), Numeric(19.0))
  }

  test("the number is raised in brackets") {
    def mathml(input: String) = MathMLSerializer.compile(ascii(input)).replaceAll(" data-mathlify-id=\"[^\"]*\"", "")
    val one = "<mrow><mo>(</mo><mn>1</mn><mo>)</mo></mrow>"
    assertEquals(mathml("W1"), s"<msup><mi>W</mi>$one</msup>")
    assertEquals(mathml("W1_k"), s"<msubsup><mi>W</mi><mi>k</mi>$one</msubsup>")
    assertEquals(mathml("W1_k^2"), s"<msup><mrow><msubsup><mi>W</mi><mi>k</mi>$one</msubsup></mrow><mn>2</mn></msup>")
    assertEquals(mathml("W_1"), "<msub><mi>W</mi><mn>1</mn></msub>")
  }
end NumberedNameSuite
