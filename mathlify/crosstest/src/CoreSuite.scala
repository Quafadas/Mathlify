package mathlify

import munit.FunSuite
import Core.*
import Core.BinaryOp.*

class CoreSuite extends FunSuite:

  private def parsed(input: String): Either[String, Core] = MathParser.parse(input).flatMap(elaborate)
  private def ascii(input: String): Either[String, Core] = AsciiMath.translate(input).flatMap(elaborate)

  private def assertClose(actual: Either[String, Double], expected: Double): Unit = actual match
    case Right(v) => assertEqualsDouble(v, expected, 1e-12)
    case Left(m)  => fail(m)

  private val x = Var("x")
  private val y = Var("y")

  // ── elaboration ──────────────────────────────────────────────────────────────

  test("arithmetic") {
    assertEquals(parsed("x + 2*y"), Right(Binary(Add, x, Binary(Mul, Lit(2), y))))
  }

  test("both parsers elaborate to the same Core") {
    List(
      "-x^2",
      "x + 2 y",
      "2 sin(x) - y",
      "sqrt(x)",
      "x_1 * y",
      "2 (x + y)",
      "exp(-x)",
      "pi x",
      "2|x| - y",
      "|x||y|",
      "|x|^2",
      "norm(x + y)/2",
      "sec(x)",
      "ln(x) tanh(y)",
      "log_2(x) + 1",
      "2 log_3(x + y)",
      "sgn(x)",
      "min(x, y)",
      "2 max(x, y, 3) + 1",
      "2 + x mod y",
      "x mod (y + 1)",
      "2 mod(x, y)",
      "floor(x) ceil(y)"
    ).foreach { s =>
      assert(parsed(s).isRight, s"$s: ${parsed(s)}")
      assertEquals(ascii(s), parsed(s))
    }
  }

  test("grouping, colour and style disappear") {
    assertEquals(parsed("((x))"), Right(x))
    assertEquals(elaborate(MathExpr.Color("red", MathExpr.Style("bold", MathExpr.Symbol("x")))), Right(x))
  }

  test("numeric subscript is a variable, symbolic subscript is an index") {
    assertEquals(parsed("x_1"), Right(Var("x_1")))
    assertEquals(parsed("slope_sex * h"), Right(Binary(Mul, Index("slope", "sex"), Var("h"))))
  }

  test("AsciiMath subscript with a power") {
    assertEquals(ascii("x_1^2"), Right(Binary(Pow, Var("x_1"), Lit(2))))
  }

  test("nth root becomes a power") {
    assertEquals(ascii("root(3)(x)"), Right(Binary(Pow, x, Binary(Div, Lit(1), Lit(3)))))
  }

  test("expressions without a computational meaning are rejected") {
    List("x = y", "x +", "", "sum_(i=1)^n i", "((1,2),(3,4))").foreach { s =>
      assert(ascii(s).isLeft, s"$s: ${ascii(s)}")
    }
    List("int_0^1 x", "sum_{i=1}^n i", "f(x)", "sin(x, y)", "abs(x, y)").foreach { s =>
      assert(parsed(s).isLeft, s"$s: ${parsed(s)}")
    }
  }

  test("abs, norm, floor and ceil") {
    List("|x|" -> UnaryOp.Abs, "abs(x)" -> UnaryOp.Abs, "norm(x)" -> UnaryOp.Norm, "floor(x)" -> UnaryOp.Floor, "ceil(x)" -> UnaryOp.Ceil).foreach { (s, op) =>
      assertEquals(parsed(s), Right(Unary(op, x)), s)
      assertEquals(ascii(s), Right(Unary(op, x)), s)
    }
  }

  test("reciprocal functions and other bases reduce to existing operations") {
    assertEquals(parsed("sec(x)"), Right(Binary(Div, Lit(1), Unary(UnaryOp.Cos, x))))
    assertEquals(parsed("log_2(x)"), Right(Binary(Div, Unary(UnaryOp.Log, x), Unary(UnaryOp.Log, Lit(2)))))
    assertEquals(parsed("ln(x)"), parsed("log(x)"))
    assertEquals(parsed("asin(x)"), parsed("arcsin(x)"))
  }

  test("sinh, cosh and tanh have defaults, but inverse trig needs MathInverseTrig") {
    import CoreSuite.{Vec, given}
    val env = Map("x" -> Vec(0.5, -2, 800))
    val expected = List(math.tanh(0.5), math.tanh(-2), 1.0)
    parsed("tanh(x)").flatMap(lower(_, env)) match
      case Right(Vec(vs*)) => vs.zip(expected).foreach((v, e) => assertEqualsDouble(v, e, 1e-12))
      case Left(m)         => fail(m)
    end match
    assertClose(parsed("sinh(x)").flatMap(lower(_, Map("x" -> Vec(0.5)))).map(_.values.head), math.sinh(0.5))
    assertClose(parsed("cosh(x)").flatMap(lower(_, Map("x" -> Vec(0.5)))).map(_.values.head), math.cosh(0.5))
    assertEquals(parsed("arctan(x)").flatMap(lower(_, env)), Left("arctan is not supported for this type"))
  }

  test("a factorial is a gamma function, and needs MathGamma") {
    import CoreSuite.{Vec, given}
    assertEquals(parsed("x!"), Right(Unary(UnaryOp.Gamma, Binary(Add, x, Lit(1)))))
    assertClose(parsed("5!/(2!(5-2)!)").flatMap(lower(_, Map.empty[String, Double])), 10)
    assertEquals(parsed("x!").flatMap(lower(_, Map("x" -> Vec(1)))), Left("Gamma is not supported for this type"))
  }

  test("mismatched delimiters are rejected") {
    assertEquals(elaborate(MathExpr.BracketGroup("⌊", "⌉", MathExpr.Symbol("x"))), Left("Unsupported brackets: ⌊ ⌉"))
  }

  // ── analysis ─────────────────────────────────────────────────────────────────

  test("free variables are in order of appearance") {
    assertEquals(parsed("slope_sex * h + a - h + pi").map(freeVars), Right(List("slope", "sex", "h", "a")))
  }

  // ── lowering ─────────────────────────────────────────────────────────────────

  private val normalLogDensity = "-((y - m)/s)^2/2 - log(s) - log(2*pi)/2"

  test("lower to Double") {
    val expected = -0.5 * 0.36 - math.log(5) - 0.5 * math.log(2 * math.Pi)
    val env = Map("y" -> 163.0, "m" -> 160.0, "s" -> 5.0)
    assertClose(parsed(normalLogDensity).flatMap(lower(_, env)), expected)
  }

  test("every function lowers to its own operation") {
    val expected = Map[String, Double => Double]("sin" -> math.sin, "cos" -> math.cos, "tan" -> math.tan, "exp" -> math.exp, "log" -> math.log, "sqrt" -> math.sqrt)
    expected.foreach((name, f) => assertClose(parsed(s"$name(x)").flatMap(lower(_, Map("x" -> 0.7))), f(0.7)))
  }

  test("abs, norm, floor and ceil lower to Double") {
    List("|x|" -> 1.5, "norm(x)" -> 1.5, "floor(x)" -> -2.0, "ceil(x)" -> -1.0).foreach { (s, expected) =>
      assertClose(parsed(s).flatMap(lower(_, Map("x" -> -1.5))), expected)
    }
  }

  test("abs and norm differ for vectors") {
    import CoreSuite.{Vec, given}
    val env = Map("x" -> Vec(3, -4))
    assertEquals(parsed("|x|").flatMap(lower(_, env)), Right(Vec(3, 4)))
    assertEquals(parsed("norm(x)").flatMap(lower(_, env)), Right(Vec(5)))
  }

  test("an algebra without MathPiecewise reports them as unsupported") {
    import CoreSuite.{Code, given}
    val env = Map("x" -> Code("x"))
    assertEquals(parsed("|x|").flatMap(lower(_, env)), Left("abs is not supported for this type"))
    assertEquals(Evaluator.eval(MathExpr.BracketGroup("⌊", "⌋", MathExpr.Symbol("x")), env), EvalError("floor is not supported for this type"))
  }

  test("unbound variables and indexing a Double are errors") {
    assertEquals(lower(x, Map.empty[String, Double]), Left("Unbound variable: x"))
    assert(lower(Index("a", "b"), Map("a" -> 1.0, "b" -> 0.0)).isLeft)
  }

  test("lower to vectors, with an index lookup") {
    import CoreSuite.{Vec, given}
    val env = Map("slope" -> Vec(0.5, 0.25), "sex" -> Vec(1, 0, 1), "h" -> Vec(160, 150, 100))
    assertEquals(parsed("slope_sex * h + 1").flatMap(lower(_, env)), Right(Vec(41, 76, 26)))
  }

  test("lower to generated code") {
    import CoreSuite.{Code, given}
    val env = Map("x" -> Code("x"), "y" -> Code("y"))
    assertEquals(parsed("-x^2 / y").flatMap(lower(_, env)).map(_.text), Right("div(neg(pow(x, 2)), y)"))
  }

end CoreSuite

object CoreSuite:

  /** Shared plumbing: an algebra defined by how it lifts, maps and combines. */
  abstract class SimpleAlgebra[A] extends MathTrig[A]:
    def un(name: String, f: Double => Double)(a: A): A
    def bin(name: String, f: (Double, Double) => Double)(a: A, b: A): A
    lazy val zero: A = fromDouble(0)
    lazy val one: A = fromDouble(1)
    def fromLong(n: Long): A = fromDouble(n.toDouble)
    def plus(a: A, b: A): A = bin("add", _ + _)(a, b)
    def minus(a: A, b: A): A = bin("sub", _ - _)(a, b)
    def times(a: A, b: A): A = bin("mul", _ * _)(a, b)
    def div(a: A, b: A): A = bin("div", _ / _)(a, b)
    def pow(a: A, b: A): A = bin("pow", math.pow)(a, b)
    def negate(a: A): A = un("neg", -_)(a)
    def sin(a: A): A = un("sin", math.sin)(a)
    def cos(a: A): A = un("cos", math.cos)(a)
    def tan(a: A): A = un("tan", math.tan)(a)
    def exp(a: A): A = un("exp", math.exp)(a)
    def log(a: A): A = un("log", math.log)(a)
    def sqrt(a: A): A = un("sqrt", math.sqrt)(a)
  end SimpleAlgebra

  /** A vector whose length-1 values broadcast. */
  case class Vec(values: Double*)

  given MathTrig[Vec] = new SimpleAlgebra[Vec] with MathPiecewise[Vec]:
    def abs(a: Vec): Vec = un("abs", math.abs)(a)
    def floor(a: Vec): Vec = un("floor", math.floor)(a)
    def ceil(a: Vec): Vec = un("ceil", math.ceil)(a)
    def sign(a: Vec): Vec = un("sgn", math.signum)(a)
    def min(a: Vec, b: Vec): Vec = bin("min", math.min)(a, b)
    def max(a: Vec, b: Vec): Vec = bin("max", math.max)(a, b)
    override def norm(a: Vec): Vec = Vec(math.sqrt(a.values.map(v => v * v).sum))
    def fromDouble(d: Double): Vec = Vec(d)
    def un(name: String, f: Double => Double)(a: Vec): Vec = Vec(a.values.map(f)*)
    def bin(name: String, f: (Double, Double) => Double)(a: Vec, b: Vec): Vec =
      if a.values.size == 1 then Vec(b.values.map(f(a.values.head, _))*)
      else if b.values.size == 1 then Vec(a.values.map(f(_, b.values.head))*)
      else Vec(a.values.zip(b.values).map(f(_, _))*)

  given MathIndex[Vec]:
    def index(from: Vec, by: Vec): Either[String, Vec] = Right(Vec(by.values.map(i => from.values(i.toInt))*))
  end given

  case class Code(text: String)

  given MathTrig[Code] = new SimpleAlgebra[Code]:
    def fromDouble(d: Double): Code = Code(summon[MathShow[Double]].show(d))
    def un(name: String, f: Double => Double)(a: Code): Code = Code(s"$name(${a.text})")
    def bin(name: String, f: (Double, Double) => Double)(a: Code, b: Code): Code = Code(s"$name(${a.text}, ${b.text})")
end CoreSuite
