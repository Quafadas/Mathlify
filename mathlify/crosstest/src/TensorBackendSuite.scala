package mathlify

import munit.FunSuite
import Core.Axis

class TensorBackendSuite extends FunSuite:

  private val env = Map[String, Tensor[Double]](
    "x" -> Tensor.vector(1.0, 2.0, 3.0),
    "y" -> Tensor.vector(10.0, 20.0),
    "A" -> Tensor.matrix(Seq(1.0, 2.0, 3.0), Seq(4.0, 5.0, 6.0)),
    "S" -> Tensor.matrix(Seq(1.0, 2.0), Seq(3.0, 4.0)),
    "k" -> Tensor.scalar(2.0),
    "z" -> Tensor.vector[Double]()
  )

  test("whole arrays give the same results as one element at a time") {
    List(
      "k^2 + 1",
      "x_i",
      "S_ii",
      "S_ij - S_ji",
      "k x_i^2 - 1",
      "sum_i S_ii",
      "(sum_i x_i) (sum_i y_i)",
      "A_ij x_j",
      "sum_i (sum_j A_ij x_j - y_i)^2",
      "x_i y_j",
      "sum_i z_i",
      "sum_i k",
      "sum_i z_i^k",
      "sum_l x_i",
      "max(A_ij, x_j mod k)",
      "w_i",
      "A_i",
      "A_ii"
    ).foreach { s =>
      val core = AsciiMath.translate(s).flatMap(Core.elaborate)
      assert(core.isRight, s"$s: $core")
      val sizes = Map("l" -> 4) ++ Option.when(s == "sum_i k")("i" -> 3)
      assertEquals(core.flatMap(TensorBackend.eval(_, env, sizes)), core.flatMap(TensorEvaluator.eval(_, env, sizes)), s)
    }
  }

  test("the order of the axes can be chosen") {
    val core = AsciiMath.translate("A_ij").flatMap(Core.elaborate)
    val transposed = Tensor.matrix(Seq(1.0, 4.0), Seq(2.0, 5.0), Seq(3.0, 6.0))
    assertEquals(core.flatMap(TensorBackend.eval(_, env, order = Some(List("j", "i")))), Right(transposed))
  }

  private val backend = summon[ReferenceBackend[Double]]
  private val (i, p, q) = (Axis("i"), Axis("p"), Axis("q"))

  test("scatter is the opposite of reading a diagonal") {
    val v = backend.read(Tensor.vector(1.0, 2.0), List(i))
    assertEquals(backend.write(backend.scatter(v, List(i, i), List(p, q)), List(p, q)), Tensor.matrix(Seq(1.0, 0.0), Seq(0.0, 2.0)))
  }

  test("comparisons with NaN are false") {
    val v = backend.read(Tensor.vector(1.0, 2.0, 3.0, Double.NaN), List(i))
    def pick(
        f: (ReferenceBackend.Named[Double], ReferenceBackend.Named[Double], ReferenceBackend.Named[Double], ReferenceBackend.Named[Double]) => ReferenceBackend.Named[Double]
    ) =
      f(v, backend.literal(2), backend.literal(1), backend.literal(0)).values
    assertEquals(pick(backend.ifLess), Vector(1.0, 0.0, 0.0, 0.0))
    assertEquals(pick(backend.ifEqual), Vector(0.0, 1.0, 0.0, 0.0))
  }
end TensorBackendSuite
