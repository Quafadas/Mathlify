package mathlify

import munit.FunSuite
import MathExpr.*

/** `X_ij` has two indices, where standard AsciiMath reads `X_i` times `j`. */
class AsciiMathSubscriptSuite extends FunSuite:

  private def ascii(s: String): MathExpr[Double] = AsciiMath.translate(s).fold(fail(_), identity)
  private def sym(s: String): MathExpr[Double] = Symbol(s)
  private def seq(names: String*): MathExpr[Double] = ExprSeq(names.map(sym).toList)

  private def check(input: String, expected: MathExpr[Double])(using munit.Location): Unit = assertEquals(ascii(input), expected, input)

  test("all the letters after _ are subscripts, with or without brackets") {
    val expected = Subscript(sym("X"), seq("i", "j"))
    List("X_ij", "X_(ij)", "X_(i j)", "X_{ij}").foreach(check(_, expected))
    check("X_ijk", Subscript(sym("X"), seq("i", "j", "k")))
    check("X_i", Subscript(sym("X"), sym("i")))
  }

  test("anything but a letter ends the subscript") {
    check("X_ij^2", SubSup(sym("X"), seq("i", "j"), Number(2.0)))
    check("X^2_ij", SubSup(sym("X"), seq("i", "j"), Number(2.0)))
    check("x_i y_i", ExprSeq(List(Subscript(sym("x"), sym("i")), Subscript(sym("y"), sym("i")))))
    check("X_ij+b_i", ExprSeq(List(Subscript(sym("X"), seq("i", "j")), Operator("+"), Subscript(sym("b"), sym("i")))))
    check("X_ij/2", Fraction(Subscript(sym("X"), seq("i", "j")), Number(2.0)))
    check("(X_ij)", BracketGroup("(", ")", Subscript(sym("X"), seq("i", "j"))))
  }

  test("numbers are unchanged") {
    check("x_2y", ExprSeq(List(Subscript(sym("x"), Number(2.0)), sym("y"))))
    check("x_12", Subscript(sym("x"), Number(12.0)))
  }

  test("letters that spell a symbol are still letters") {
    check("X_in", Subscript(sym("X"), seq("i", "n")))
    check("X_(in)", Subscript(sym("X"), seq("i", "n")))
    check("X_ne", Subscript(sym("X"), seq("n", "e")))
  }

  test("Greek names and infinity are one subscript") {
    check("X_mu", Subscript(sym("X"), sym("μ")))
    check("g_munu", Subscript(ascii("g"), seq("μ", "ν")))
    check("X_ialpha", Subscript(sym("X"), seq("i", "α")))
    check("X_(m u)", Subscript(sym("X"), seq("m", "u")))
    check("x_oo", Subscript(sym("x"), Operator("∞")))
  }

  test("words can be written as text") {
    check("x_text(max)", Subscript(sym("x"), TextNode("max")))
    check("x_bb(y)", Subscript(sym("x"), Style("bold", sym("y"))))
  }

  test("brackets around more than letters are read as usual") {
    check("x_(i+1)", Subscript(sym("x"), ExprSeq(List(sym("i"), Operator("+"), Number(1.0)))))
    check("x_(i in A)", Subscript(sym("x"), ExprSeq(List(sym("i"), Operator("∈"), sym("A")))))
  }

  test("other things with indices") {
    check("Gamma_ij", Subscript(Operator("Γ"), seq("i", "j")))
    check("(A B)_ij", Subscript(BracketGroup("(", ")", seq("A", "B")), seq("i", "j")))
    check("bb(X)_ij", Subscript(Style("bold", sym("X")), seq("i", "j")))
  }

  test("operators keep the standard reading, and so does ^") {
    check("log_bx", ExprSeq(List(Subscript(Operator("log"), sym("b")), sym("x"))))
    check("lim_xy", ExprSeq(List(Under(Operator("lim"), sym("x")), sym("y"))))
    check("sum_ix_i", ExprSeq(List(Under(Operator("∑"), sym("i")), Subscript(sym("x"), sym("i")))))
    check("e^xy", ExprSeq(List(Superscript(sym("e"), sym("x")), sym("y"))))
  }

  test("the letters in brackets below a sum are indices too") {
    check("sum_(in) x", ExprSeq(List(Under(Operator("∑"), seq("i", "n")), sym("x"))))
  }

  test("Evaluator does not multiply by the subscripts") {
    val env = Map("X" -> 2.0, "i" -> 3.0, "j" -> 5.0)
    Evaluator.eval(ascii("X_ij"), env) match
      case EvalError(_) => ()
      case other        => fail(s"expected an error, got $other")
    end match
  }
end AsciiMathSubscriptSuite
