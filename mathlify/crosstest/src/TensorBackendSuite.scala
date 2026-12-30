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
      "sum_j A_ij x_j",
      "sum_(ij) A_ij y_i x_j",
      "log(sum_i exp(z_i))",
      "log(sum_i e^k + sum_j x_j)",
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

  test("softmax does not go out of range") {
    val large: Map[String, Tensor[Double]] =
      Map("z" -> Tensor.vector(1000.0, 1001.0), "s" -> Tensor.vector(1.0, 2.0, 3.0), "Z" -> Tensor.matrix(Seq(-1000.0, -1001.0), Seq(0.0, 800.0)))
    def values(input: String) = AsciiMath.translate(input).flatMap(Core.elaborate).flatMap(TensorBackend.eval(_, large)).fold(fail(_), identity) match
      case Tensor.Dense(_, values) => values.toList
      case other                   => fail(other.toString)
    def check(input: String)(expected: Double*)(using munit.Location) =
      val actual = values(input)
      assertEquals(actual.size, expected.size, input)
      actual.zip(expected).foreach((a, e) => assertEqualsDouble(a, e, 1e-9, input))
    end check
    val log = math.log(1 + math.E)
    check("log(sum_k e^(s_k))")(math.log(math.exp(1) + math.exp(2) + math.exp(3)))
    check("log(sum_k e^(z_k))")(1000 + log)
    check("log(sum_k exp(z_k))")(1000 + log)
    check("e^(z_c) / (sum_k e^(z_k))")(math.exp(-log), math.exp(1 - log))
    check("log(e^(z_c) / (sum_k e^(z_k)))")(-log, 1 - log)
    check("log(sum_c e^(Z_ic))")(-1001 + log, 800)
    check("log(sum_(ic) e^(Z_ic))")(800)
    check("log(e^(Z_ic) / (sum_k e^(Z_ik)))")(1 - log, -log, -800, 0)
    // infinities are left alone
    val inf: Map[String, Tensor[Double]] =
      Map("z" -> Tensor.vector(Double.NegativeInfinity, 0.0), "u" -> Tensor.vector(Double.NegativeInfinity), "v" -> Tensor.vector(Double.PositiveInfinity, 0.0))
    def number(input: String) = AsciiMath.translate(input).flatMap(Core.elaborate).flatMap(TensorBackend.eval(_, inf)).map(_(Vector.empty))
    assertEquals(number("log(sum_k e^(z_k))"), Right(0.0))
    assertEquals(number("log(sum_k e^(u_k))"), Right(Double.NegativeInfinity))
    assertEquals(number("log(sum_k e^(v_k))"), Right(Double.PositiveInfinity))
  }

  test("lookups") {
    def core(text: String) = AsciiMath.translate(text).flatMap(Core.elaborate).fold(fail(_), identity)
    val places = env ++ Map[String, Tensor[Double]]("t" -> Tensor.vector(2.0, 0.0), "n" -> Tensor.vector(1.0, 1.0, 0.0), "s_1" -> Tensor.scalar(1.0))
    def check(text: String, expected: Tensor.Dense[Double]) =
      assertEquals(TensorEvaluator.eval(core(text), places), Right(expected), text)
      assertEquals(TensorBackend.eval(core(text), places), Right(expected), text)
    end check
    check("A_[i, t_i]", Tensor.vector(3.0, 4.0))
    check("A_[i, t_j]", Tensor.matrix(Seq(3.0, 1.0), Seq(6.0, 4.0)))
    check("A_[n_k, j]", Tensor.matrix(Seq(4.0, 5.0, 6.0), Seq(4.0, 5.0, 6.0), Seq(1.0, 2.0, 3.0)))
    check("S_[n_j, n_j]", Tensor.vector(4.0, 4.0, 1.0))
    check("A_[s_1, j]", Tensor.vector(4.0, 5.0, 6.0))
    check("sum_i A_[i, t_i]", Tensor.scalar(7.0))
    check("z_(z_i)", Tensor.vector[Double]())
  }

  test("counting") {
    def both(text: String, sizes: Map[String, Int] = Map.empty) =
      val core = AsciiMath.translate(text).flatMap(Core.elaborate).fold(fail(_), identity)
      val result = TensorEvaluator.eval(core, env, sizes)
      assertEquals(TensorBackend.eval(core, env, sizes), result, text)
      result
    end both
    assertEquals(both("(sum_i A_ij) / count_i"), Right(Tensor.vector(2.5, 3.5, 4.5)))
    assertEquals(both("sum_i A_ij / count_i"), Right(Tensor.vector(2.5, 3.5, 4.5)))
    assertEquals(both("(sum_(ij) A_ij) / count_ij"), Right(Tensor.scalar(3.5)))
    assertEquals(both("A_ij - (sum_m A_mj) / count_m"), Right(Tensor.matrix(Seq(-1.5, -1.5, -1.5), Seq(1.5, 1.5, 1.5))))
    assertEquals(both("x_i count_i"), Right(Tensor.vector(3.0, 6.0, 9.0)))
    // Each inside its own sum, so there is no doubt
    assertEquals(both("(sum_n x_n / count_n) + (sum_n y_n / count_n)"), Right(Tensor.scalar(17.0)))
    assertEquals(both("count_n", Map("n" -> 4)), Right(Tensor.scalar(4.0)))
    assertEquals(both("count_n"), Left("There is nothing for count_n to count, as nothing else on the line has the index n"))
    assertEquals(
      both("(sum_n x_n) (sum_n y_n) / count_n"),
      Left("count_n could be 2 or 3, as the index n has different sizes on this line. Use another letter for one of them")
    )
    assertEquals(both("(sum_n x_n) / (sum_n 1)"), Left("The size of index n is not known, as no tensor has it. To count, write count_n"))
  }

  test("a lookup outside of the tensor") {
    def message(text: String, more: (String, Tensor[Double])) =
      val core = AsciiMath.translate(text).flatMap(Core.elaborate).fold(fail(_), identity)
      val result = TensorEvaluator.eval(core, env + more)
      assertEquals(TensorBackend.eval(core, env + more), result)
      result.left.getOrElse(fail(s"$text should be an error"))
    end message
    assertEquals(message("A_[i, t_i]", "t" -> Tensor.vector(0.0, 3.0)), "t contains 3, but on axis 2 of A the positions are the whole numbers from 0 to 2")
    assertEquals(message("A_[i, t_i]", "t" -> Tensor.vector(0.5, 1.0)), "t contains 0.5, but on axis 2 of A the positions are the whole numbers from 0 to 2")
    assertEquals(message("z_(t_i)", "t" -> Tensor.vector(0.0)), "t contains 0, but on axis 1 of z there is nothing to look up")
    assertEquals(message("A_[i, t_i]", "t" -> Tensor.vector(0.0, 0.0, 0.0)), "Index i has size 2 in A but 3 in t")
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
