package mathlify

import munit.FunSuite
import Core.*
import Core.BinaryOp.*

class CoreSuite extends FunSuite:

  private def parsed(input: String): Either[String, Core] = MathParser.parse(input).flatMap(elaborate)
  private def ascii(input: String): Either[String, Core] = AsciiMath.translate(input).flatMap(elaborate)
  private def withSex(input: String): Either[String, Core] = MathParser.parse(input).flatMap(elaborate(_, Set("sex")))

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

  test("numbers and text in a subscript are part of the name") {
    assertEquals(parsed("x_1"), Right(Var("x_1")))
    assertEquals(ascii("x_text(max)"), Right(Var("x_max")))
  }

  test("a subscript is a lookup only if it is declared to be data") {
    val lookup = Right(Binary(Mul, Index("slope", "sex"), Var("h")))
    assertEquals(withSex("slope_sex * h"), lookup)
    assertEquals(AsciiMath.translate("m_text(sex)").flatMap(elaborate(_, Set("sex"))), Right(Index("m", "sex")))
    assertEquals(AsciiMath.translate("m_sex").flatMap(elaborate(_, Set("sex"))), Right(Index("m", "sex")))
    assertEquals(ascii("m_s"), Right(Indexed("m", List(Axis("s")))))
    assertEquals(AsciiMath.translate("m_ij").flatMap(elaborate(_, Set("i"))), Left("i is data, and a lookup can't be combined with other subscripts"))
  }

  // ── indices and sums ─────────────────────────────────────────────────────────

  private def at(base: String, axes: Axis*): Core = Indexed(base, axes.toList)
  private val (i, j) = (Axis("i"), Axis("j"))

  test("subscripts are indices, in both parsers") {
    List("X_ij", "X_(ij)", "X_(i j)").foreach { s =>
      assertEquals(ascii(s), Right(at("X", i, j)), s)
      assertEquals(parsed(s), Right(at("X", i, j)), s)
    }
    assertEquals(ascii("X_(i,j)"), Right(at("X", i, j)))
    assertEquals(ascii("X_mu"), Right(at("X", Axis("μ"))))
    assertEquals(parsed("X_mu"), ascii("X_mu"))
    assertEquals(ascii("e_i"), Right(at("e", i)))
    assertEquals(parsed("e_i"), ascii("e_i"))
    assertEquals(ascii("bb(X)_ij^2"), Right(Binary(Pow, at("X", i, j), Lit(2))))
  }

  test("a sum covers the product after it, up to the next + or -") {
    val i1 = Axis("i", 1)
    val sum = SumOver(i1, Binary(Mul, at("x", i1), at("y", i1)))
    assertEquals(ascii("sum_i x_i y_i"), Right(sum))
    assertEquals(ascii("sum_i x_i y_i + b"), Right(Binary(Add, sum, Var("b"))))
    assertEquals(ascii("2 sum_i x_i y_i"), Right(Binary(Mul, Lit(2), sum)))
    assertEquals(ascii("-sum_i x_i y_i"), Right(Unary(UnaryOp.Neg, sum)))
    assertEquals(ascii("b - sum_i x_i y_i"), Right(Binary(Sub, Var("b"), sum)))
    assertEquals(ascii("sum_i (x_i + b)"), Right(SumOver(i1, Binary(Add, at("x", i1), Var("b")))))
  }

  test("each sum has its own index") {
    val (i1, i2) = (Axis("i", 1), Axis("i", 2))
    assertEquals(ascii("(sum_i x_i) (sum_i y_i)"), Right(Binary(Mul, SumOver(i1, at("x", i1)), SumOver(i2, at("y", i2)))))
    val (a, b) = (Axis("i", 1), Axis("n", 2))
    val double = Right(SumOver(a, SumOver(b, at("X", a, b))))
    List("sum_(in) X_in", "sum_i sum_n X_in", "sum_(i,n) X_in").foreach(s => assertEquals(ascii(s), double, s))
  }

  test("free indices are in order of appearance") {
    def free(s: String) = ascii(s).map(freeAxes(_).map(_.name))
    assertEquals(free("sum_j A_ij x_j"), Right(List("i")))
    assertEquals(free("A_ij x_j"), Right(List("i", "j")))
    assertEquals(free("x_j A_ij"), Right(List("j", "i")))
    assertEquals(free("sum_i x_i^2"), Right(Nil))
    assertEquals(ascii("sum_j A_ij x_j + b").map(freeVars), Right(List("A", "x", "b")))
  }

  test("indices that are used inconsistently are rejected") {
    List(
      "sum_i x_i + y_i" -> "i is summed over, but also used outside that sum. Use another letter for one of them",
      "sum_i sum_i x_i" -> "i is already being summed over",
      "sum_(ii) X_ii" -> "i is already being summed over",
      "X_ij + X_i" -> "X has 2 indices in one place and 1 index in another",
      "X + X_i" -> "X has 0 indices in one place and 1 index in another",
      "sum_i i x_i" -> "i is an index here, so it can't also be a variable",
      "sum_ij x_ij" -> "j is an index here, so it can't also be a variable. To sum over i and j, write sum_(ij)",
      "sum_ij x_ij / 2 + b" -> "j is an index here, so it can't also be a variable. To sum over i and j, write sum_(ij)",
      "sum_ijk x_ijk" -> "j is an index here, so it can't also be a variable. To sum over i, j and k, write sum_(ijk)",
      "j sum_i x_ij" -> "j is an index here, so it can't also be a variable",
      "x_(i+1)" -> "Only a variable can be subscripted, and only by a whole number, by indices, or by positions from another variable, as in p_[i, t_i]"
    ).foreach((s, message) => assertEquals(ascii(s), Left(message), s))
  }

  test("a subscript with a subscript is a lookup") {
    val i = Axis("i")
    val row = Lookup("p", List(Position.Along(i), Position.From("t", List(i))))
    List("p_[i, t_i]", "p_(i, t_i)", "p_(i t_i)", "p_{i, t_i}").foreach(s => assertEquals(ascii(s), Right(row), s))
    assertEquals(ascii("p_[i, t_i]^2"), Right(Binary(BinaryOp.Pow, row, Lit(2))))
    assertEquals(ascii("C_[x_(i j), k]").map(Core.freeAxes(_).map(_.name)), Right(List("i", "j", "k")))
    assertEquals(ascii("C_[x_1, k]"), Right(Lookup("C", List(Position.From("x_1", Nil), Position.Along(Axis("k"))))))
    assertEquals(ascii("p_[i]"), ascii("p_i"))
    assertEquals(ascii("sum_i p_[i, t_i]").map(Core.freeAxes), Right(Nil))
    assertEquals(ascii("p_[i, t_i] + t_i").map(e => (Core.freeVars(e), Core.positions(e))), Right((List("p", "t"), List("t"))))
  }

  test("counting") {
    val (n, m) = (Axis("n"), Axis("m"))
    assertEquals(ascii("count_n"), Right(Count(List(n))))
    List("count_nm", "count_(nm)", "count_(n m)", "count_(n, m)").foreach(s => assertEquals(ascii(s), Right(Count(List(n, m))), s))
    assertEquals(ascii("count_n^2"), Right(Binary(BinaryOp.Pow, Count(List(n)), Lit(2))))
    assertEquals(ascii("2^count_n"), Right(Binary(BinaryOp.Pow, Lit(2), Count(List(n)))))
    assertEquals(ascii("x_n / count_n").map(e => (Core.freeAxes(e), Core.freeVars(e))), Right((List(n), List("x"))))
    assertEquals(ascii("sum_n x_n / count_n").map(Core.counts), Right(List(Axis("n", 1))))
    assertEquals(ascii("(sum_n x_n) / count_n").map(Core.counts), Right(List(n)))
    // Still the variables c, o, u, n and t
    assertEquals(ascii("count").map(Core.freeVars), Right(List("c", "o", "u", "n", "t")))
    assertEquals(ascii("count(x_i)"), Left("To count, write only the index, below the word: count_i, or count_ij for all pairs"))
    assertEquals(ascii("count_1"), Left("Only indices can be counted, as in count_i or count_ij"))
    assertEquals(ascii("count_nn"), Left("n is there twice in count_nn"))
  }

  test("a function next to a / or with a power") {
    List(
      "log(x)/2" -> "(log(x))/2",
      "log (x) / 2" -> "(log(x))/2",
      "2 log(x) / 3" -> "2 * ((log(x))/3)",
      "1/log(x)" -> "1/(log(x))",
      "log(x)/log(y) + 1" -> "(log(x))/(log(y)) + 1",
      "log_2(x)/3" -> "(log_2(x))/3",
      "max(x, y)/min(x, y)" -> "(max(x, y))/(min(x, y))",
      "mod(x, y)/2" -> "(mod(x, y))/2",
      "log(x)^2" -> "(log(x))^2",
      "log(x)^2/3" -> "((log(x))^2)/3",
      "1/log(x)^2" -> "1/((log(x))^2)",
      "x/y(z)" -> "(x/y) * z",
      "sum_i log (s_i + 1e-8) / count_i" -> "sum_i ((log(s_i + 0.00000001))/count_i)"
    ).foreach { (written, meant) =>
      assert(ascii(written).isRight, s"$written: ${ascii(written)}")
      assertEquals(ascii(written), ascii(meant), written)
    }
    // mod between two values is not a call
    assertEquals(ascii("x mod (y)/2"), Right(Binary(BinaryOp.Mod, Var("x"), Binary(BinaryOp.Div, Var("y"), Lit(2)))))
  }

  test("numbers with an exponent") {
    List("1e-8" -> 1e-8, "2.5e-3" -> 2.5e-3, "1e3" -> 1e3, "1E+2" -> 1e2).foreach((s, v) => assertEquals(ascii(s), Right(Lit(v)), s))
    assertEquals(ascii("x + 1e-8"), Right(Binary(BinaryOp.Add, Var("x"), Lit(1e-8))))
    // e is still a number elsewhere
    assertEquals(ascii("2e^x"), Right(Binary(BinaryOp.Mul, Lit(2), Binary(BinaryOp.Pow, Lit(math.E), Var("x")))))
    assertEquals(ascii("2e"), Right(Binary(BinaryOp.Mul, Lit(2), Lit(math.E))))
    assertEquals(ascii("1 e - 8"), Right(Binary(BinaryOp.Sub, Binary(BinaryOp.Mul, Lit(1), Lit(math.E)), Lit(8))))
    assertEquals(ascii("2e3_i").map(Core.freeVars), Right(List("e3")))
  }

  test("lookups that can't be understood") {
    List(
      "p[i, t_i]" -> "To look up elements of p, put an underscore before the bracket: p_[...]",
      "2 p[i, t_i]" -> "To look up elements of p, put an underscore before the bracket: p_[...]",
      "p_[i, t_[x_i]]" -> "A position can't be looked up itself. Give it a name on a line of its own first",
      "p_[i, t_i] + p_i" -> "p has 2 indices in one place and 1 index in another",
      "p_[i, t_i] + t" -> "t has 0 indices in one place and 1 index in another",
      "p_[i, t_i + 1]" -> "Only a variable can be subscripted, and only by a whole number, by indices, or by positions from another variable, as in p_[i, t_i]"
    ).foreach((s, message) => assertEquals(ascii(s), Left(message), s))
    // Square brackets still group things
    assertEquals(ascii("a[b + c]"), ascii("a * (b + c)"))
  }

  test("sums that can't be understood are rejected") {
    List("sum_i", "1/sum_i x_i", "sum_(i=1)^3 x_i", "sum_(i=1) x_i", "sum x_i").foreach(s => assert(ascii(s).isLeft, s"$s: ${ascii(s)}"))
    assertEquals(parsed("sum_i x_i"), Left("Sums can only be written in AsciiMath"))
  }

  test("lower explains that it doesn't do indices") {
    assertEquals(ascii("x_i").flatMap(lower(_, Map("x" -> 1.0))), Left("x has indices, which need TensorEvaluator"))
    assertEquals(ascii("sum_i x_i").flatMap(lower(_, Map("x" -> 1.0))), Left("The sum over i needs TensorEvaluator"))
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
    assertEquals(withSex("slope_sex * h + a - h + pi").map(freeVars), Right(List("slope", "sex", "h", "a")))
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
    assertEquals(withSex("slope_sex * h + 1").flatMap(lower(_, env)), Right(Vec(41, 76, 26)))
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
