package mathlify

import munit.FunSuite
import MathExpr.*

/** Input that can't be understood is an error, rather than being left out or filled in. */
class AsciiMathErrorSuite extends FunSuite:

  private def check(input: String, message: String)(using munit.Location): Unit = assertEquals(AsciiMath.translate(input), Left(message), input)

  test("nothing is left out") {
    check("a) + b", "Unexpected ) at \") + b\"")
    check("x^2^3", "Unexpected ^ at \"^3\". Use brackets for a power of a power, as in x^(y^z)")
    check("(x^2^3) + 1", "Unexpected ^ at \"^3) + 1\". Use brackets for a power of a power, as in x^(y^z)")
    check("x_1_2", "Unexpected _ at \"_2\". Write several subscripts together, as in x_ij")
    check("/ 2", "Unexpected / at \"/ 2\"")
    check("(/ 2)", "Unexpected / at \"/ 2)\"")
  }

  test("brackets have to be closed") {
    check("2 (a + b", "There is no closing bracket for \"(a + b\"")
    check("sin(x", "There is no closing bracket for \"(x\"")
    check("[(a, b)", "There is no closing bracket for \"[(a, b)\"")
    check("text(hello", "There is no closing bracket for \"text(hello\"")
  }

  test("nothing is filled in") {
    check("x^", "There is nothing after ^")
    check("x_", "There is nothing after _")
    check("(x^)", "There is nothing after ^")
    check("x_1^", "There is nothing after ^")
    check("a/", "There is nothing after /")
    check("(a/) + 1", "There is nothing after /")
    check("sqrt", "sqrt needs something after it")
    check("(sqrt)", "sqrt needs something after it")
    check("frac(a)", "frac needs two arguments, as in frac(a)(b)")
    check("text hello", "text needs brackets around its text, as in text(words)")
  }

  test("numbers that could be part of a name or multiply it") {
    check("x1.5", "x1.5 is not a name. To multiply, write x * 1.5")
    check("2 alpha10.25", "α10.25 is not a name. To multiply, write α * 10.25")
    check("x_i2", "An index can't contain a number, as in i2. To multiply, put a space before the number")
    check("W1_ij2 + 1", "An index can't contain a number, as in ij2. To multiply, put a space before the number")
  }

  test("what is allowed") {
    List("", "()", "[0, 1)", "{(a),(b):}", "P(A | B)", "|x|", "|x", "a |b| c", "x = ", "+", "x!", "f", "dx", "x^(2^3)", "( a )").foreach { s =>
      assert(AsciiMath.translate(s).isRight, s"$s: ${AsciiMath.translate(s)}")
    }
  }

  test("a superscript can have a subscript if the base has one") {
    def x(i: String): MathExpr[Double] = Symbol(i)
    def ascii(s: String) = AsciiMath.translate(s)
    assertEquals(ascii("x_i^y_i"), Right(SubSup(x("x"), x("i"), Subscript(x("y"), x("i")))))
    assertEquals(ascii("x_i^y_i"), ascii("x_i^(y_i)"))
    assertEquals(ascii("x_i^y_jk + 1"), ascii("x_i^(y_jk) + 1"))
    // otherwise it belongs to the base, as in standard AsciiMath
    assertEquals(ascii("x^y_i"), Right(SubSup(x("x"), x("i"), x("y"))))
  }
end AsciiMathErrorSuite
