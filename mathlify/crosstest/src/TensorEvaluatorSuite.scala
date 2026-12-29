package mathlify

import munit.FunSuite

class TensorEvaluatorSuite extends FunSuite:

  private val x = Tensor.vector(1.0, 2.0, 3.0)
  private val y = Tensor.vector(10.0, 20.0)
  private val a = Tensor.matrix(Seq(1.0, 2.0, 3.0), Seq(4.0, 5.0, 6.0))
  private val b = Tensor.matrix(Seq(1.0, 0.0), Seq(2.0, 1.0), Seq(0.0, 3.0))
  private val s = Tensor.matrix(Seq(1.0, 2.0), Seq(3.0, 4.0))
  private val env = Map[String, Tensor[Double]]("x" -> x, "y" -> y, "A" -> a, "B" -> b, "S" -> s, "k" -> Tensor.scalar(2.0), "z" -> Tensor.vector[Double]())

  private def eval(input: String, sizes: Map[String, Int] = Map.empty, order: Option[List[String]] = None): Either[String, Tensor.Dense[Double]] =
    AsciiMath.translate(input).flatMap(Core.elaborate).flatMap(TensorEvaluator.eval(_, env, sizes, order))

  private def check(input: String, expected: Tensor.Dense[Double])(using munit.Location): Unit = assertEquals(eval(input), Right(expected), input)

  test("scalars") {
    check("k^2 + 1", Tensor.scalar(5.0))
  }

  test("access") {
    check("x_i", x)
    check("A_ij", a)
    check("S_ii", Tensor.vector(1.0, 4.0))
  }

  test("elementwise operations") {
    check("x_i + x_i", Tensor.vector(2.0, 4.0, 6.0))
    check("k x_i^2 - 1", Tensor.vector(1.0, 7.0, 17.0))
    check("S_ij S_ij", Tensor.matrix(Seq(1.0, 4.0), Seq(9.0, 16.0)))
    check("S_ij - S_ji", Tensor.matrix(Seq(0.0, -1.0), Seq(1.0, 0.0)))
  }

  test("sums") {
    check("sum_i x_i", Tensor.scalar(6.0))
    check("sum_i x_i^2", Tensor.scalar(14.0))
    check("sum_i x_i x_i", Tensor.scalar(14.0))
    check("(sum_i x_i) (sum_i y_i)", Tensor.scalar(180.0)) // two different i, of sizes 3 and 2
    check("sum_i S_ii", Tensor.scalar(5.0))
    check("sum_(ij) A_ij", Tensor.scalar(21.0))
    check("sum_i z_i", Tensor.scalar(0.0))
  }

  test("a repeated index is not summed unless a sum is written") {
    check("A_ij x_j", Tensor.matrix(Seq(1.0, 4.0, 9.0), Seq(4.0, 10.0, 18.0)))
    check("sum_j A_ij x_j", Tensor.vector(14.0, 32.0))
    check("sum_i A_ij x_j", Tensor.vector(5.0, 14.0, 27.0))
    check("sum_j A_ij", Tensor.vector(6.0, 15.0))
  }

  test("matrix products") {
    check("sum_j A_ij x_j + y_i", Tensor.vector(24.0, 52.0))
    check("sum_j A_ij B_jk", Tensor.matrix(Seq(5.0, 11.0), Seq(14.0, 23.0)))
    check("sum_i (sum_j A_ij x_j - y_i)^2", Tensor.scalar(16.0 + 144.0))
  }

  test("axes line up by name, never by size") {
    check("A_ij + y_i", Tensor.matrix(Seq(11.0, 12.0, 13.0), Seq(24.0, 25.0, 26.0)))
    check("x_i y_j", Tensor.matrix(Seq(10.0, 20.0), Seq(20.0, 40.0), Seq(30.0, 60.0)))
    assertEquals(TensorEvaluator.eval(Core.Binary(Core.BinaryOp.Add, at("p"), at("q")), Map("p" -> x, "q" -> Tensor.vector(1.0))), Left("Index i has size 3 in p but 1 in q"))
  }

  private def at(name: String): Core = Core.Indexed(name, List(Core.Axis("i")))

  test("the order of the axes can be chosen") {
    val transposed = Tensor.matrix(Seq(1.0, 4.0), Seq(2.0, 5.0), Seq(3.0, 6.0))
    assertEquals(eval("A_ij", order = Some(List("j", "i"))), Right(transposed))
    assertEquals(eval("A_ij", order = Some(List("i"))), Left("The result has the indices (i, j), so they can't be ordered as (i)"))
  }

  test("mismatched sizes") {
    assertEquals(eval("sum_i A_ij x_i"), Left("Index i has size 2 in A but 3 in x"))
    assertEquals(eval("A_ii"), Left("Index i has size 2 in A but 3 in A"))
    assertEquals(eval("x_i", sizes = Map("i" -> 4)), Left("Index i has size 3 in x but 4 in the given sizes"))
  }

  test("an index that no tensor has needs a size") {
    assertEquals(eval("sum_(ij) x_i^2"), Left("The size of index j is not known, as no tensor has it"))
    assertEquals(eval("sum_(ij) x_i^2", sizes = Map("j" -> 4)), Right(Tensor.scalar(56.0)))
  }

  test("wrong number of indices, and unbound variables") {
    assertEquals(eval("A_i"), Left("A has 2 axes but is written with 1 index"))
    assertEquals(eval("x"), Left("x has 1 axis but is written with 0 indices"))
    assertEquals(eval("w_i"), Left("Unbound variable: w"))
  }

  test("agrees with lower where there are no indices") {
    val formula = "-((v - m)/s)^2/2 - log(s) + max(v, m) mod 7"
    val values = Map("v" -> 163.0, "m" -> 160.0, "s" -> 5.0)
    val core = AsciiMath.translate(formula).flatMap(Core.elaborate)
    assert(core.isRight)
    assertEquals(core.flatMap(TensorEvaluator.eval(_, values.map((k, v) => k -> Tensor.scalar(v)))).map(_.values.head), core.flatMap(Core.lower(_, values)))
  }

  test("elements can be of any type") {
    import CoreSuite.{Code, given}
    val codes = Map[String, Tensor[Code]]("A" -> Tensor.matrix(Seq(Code("a"), Code("b"))), "x" -> Tensor.vector(Code("p"), Code("q")))
    val result = AsciiMath.translate("sum_j A_ij x_j").flatMap(Core.elaborate).flatMap(TensorEvaluator.eval(_, codes))
    assertEquals(result.map(_.values.map(_.text)), Right(Vector("add(add(0, mul(a, p)), mul(b, q))")))
  }
end TensorEvaluatorSuite
