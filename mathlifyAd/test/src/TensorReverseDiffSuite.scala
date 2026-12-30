package mathlify

import munit.ScalaCheckSuite
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed
import spire.math.{Jet, JetDim}
import spire.implicits.given
import Core.*
import TensorReverseDiff.Gradient

class TensorReverseDiffSuite extends ScalaCheckSuite:

  // Fixed, so that a failure in CI can be reproduced
  override def scalaCheckInitialSeed: String = Seed(20260102L).toBase64
  override def scalaCheckTestParameters = super.scalaCheckTestParameters.withMinSuccessfulTests(5000).withMaxDiscardRatio(20)

  private type Env = Map[String, Tensor[Double]]

  private val x = Tensor.vector(1.0, -2.0, 0.5)
  private val y = Tensor.vector(3.0, 1.0)
  private val a = Tensor.matrix(Seq(1.0, 2.0, 3.0), Seq(4.0, 5.0, 6.0))
  private val s = Tensor.matrix(Seq(1.0, 2.0), Seq(3.0, 4.0))
  private val env: Env = Map("x" -> x, "y" -> y, "A" -> a, "S" -> s, "k" -> Tensor.scalar(2.0))

  private def core(input: String): Core = AsciiMath.translate(input).flatMap(Core.elaborate).fold(fail(_), identity)

  private def reverse(input: String, env: Env = env, sizes: Map[String, Int] = Map.empty, wrt: Option[Set[String]] = None): Either[String, Gradient[Tensor[Double]]] =
    TensorReverseDiff.gradient(core(input), env, sizes, wrt)

  /** The reference: one element at a time with Spire's dual numbers, which have a derivative for every element of every variable. */
  private def spire(expr: Core, env: Env, sizes: Map[String, Int]): Either[String, Gradient[Tensor[Double]]] =
    val names = freeVars(expr).filterNot(positions(expr).contains)
    val counts = names.map(env(_).shape.product)
    val starts = names.zip(counts.scanLeft(0)(_ + _)).toMap
    val n = counts.sum.max(1) // Spire needs a dimension even if there are no variables
    given JetDim = JetDim(n)
    given MathTrig[Jet[Double]] = ForwardDiff.makeMathTrig(n)
    val duals: Map[String, Tensor[Jet[Double]]] = names.map { name =>
      val t = env(name)
      name -> Tensor.Dense(t.shape, values(t).zipWithIndex.map((v, k) => Jet(v, starts(name) + k)))
    }.toMap
    val places = positions(expr).map(name => name -> Tensor.Dense(env(name).shape, values(env(name)).map(Jet(_))))
    TensorEvaluator.eval(expr, duals ++ places, sizes).map { result =>
      val jet = result.values.head
      Gradient(
        Tensor.scalar(jet.real),
        names.map(name => name -> Tensor.Dense(env(name).shape, jet.infinitesimal.toVector.slice(starts(name), starts(name) + env(name).shape.product))).toMap
      )
    }
  end spire

  private def values(t: Tensor[Double]): Vector[Double] = TensorEvaluator.positions(t.shape).map(at => t(at.toVector)).toVector

  private def check(input: String, sizes: Map[String, Int] = Map.empty)(expected: (String, Tensor[Double])*)(using munit.Location): Unit =
    val result = reverse(input, sizes = sizes).fold(m => fail(s"$input: $m"), identity)
    expected.foreach { (name, e) =>
      val actual = result.partials(name)
      assertEquals(actual.shape, e.shape, s"$input by $name")
      values(actual).zip(values(e)).foreach((p, q) => assertEqualsDouble(p, q, 1e-12, s"$input by $name"))
    }
  end check

  test("sums of functions of the elements") {
    check("sum_i x_i")("x" -> Tensor.vector(1.0, 1.0, 1.0))
    check("sum_i x_i^2")("x" -> Tensor.vector(2.0, -4.0, 1.0))
    check("sum_i sin(x_i)")("x" -> Tensor.vector(math.cos(1), math.cos(2), math.cos(0.5)))
    check("sum_(ij) A_ij^2")("A" -> Tensor.matrix(Seq(2.0, 4.0, 6.0), Seq(8.0, 10.0, 12.0)))
  }

  test("an index that the variable doesn't have multiplies by its size") {
    check("sum_(ij) x_i^2", Map("j" -> 4))("x" -> Tensor.vector(8.0, -16.0, 4.0))
    check("sum_i (x_i + k)")("k" -> Tensor.scalar(3.0))
    check("sum_i k", Map("i" -> 5))("k" -> Tensor.scalar(5.0))
    check("sum_i k", Map("i" -> 0))("k" -> Tensor.scalar(0.0))
  }

  test("least squares") {
    // the residuals are -4.5 and -4
    check("sum_i (sum_j A_ij x_j - y_i)^2")(
      "x" -> Tensor.vector(-41.0, -58.0, -75.0),
      "A" -> Tensor.matrix(Seq(-9.0, 18.0, -4.5), Seq(-8.0, 16.0, -4.0)),
      "y" -> Tensor.vector(9.0, 8.0)
    )
  }

  test("each use of a variable can have its own indices") {
    check("sum_i S_ii")("S" -> Tensor.matrix(Seq(1.0, 0.0), Seq(0.0, 1.0)))
    check("sum_(ij) S_ij S_ji")("S" -> Tensor.matrix(Seq(2.0, 6.0), Seq(4.0, 8.0)))
    check("sum_i S_ii y_i + sum_(ij) S_ij")("S" -> Tensor.matrix(Seq(4.0, 1.0), Seq(1.0, 2.0)))
    check("(sum_i x_i) (sum_i y_i)")("x" -> Tensor.vector(4.0, 4.0, 4.0), "y" -> Tensor.vector(-0.5, -0.5))
  }

  test("special points") {
    val zeros: Env = Map("x" -> Tensor.vector(0.0, 4.0), "y" -> Tensor.vector(0.0, 1.0))
    def partial(input: String, name: String) = reverse(input, zeros).map(g => values(g.partials(name)))
    assertEquals(partial("sum_i |x_i|", "x"), Right(Vector(0.0, 1.0)))
    assertEquals(partial("sum_i max(x_i, y_i)", "x"), Right(Vector(0.5, 1.0)))
    assertEquals(partial("sum_i x_i^2", "x"), Right(Vector(0.0, 8.0)))
    assertEquals(partial("sum_i x_i^(y_i)", "x"), Right(Vector(0.0, 1.0)))
    // an infinite slope in one element, that the result does not depend on
    assertEquals(partial("sum_i y_i sqrt(x_i)", "x"), Right(Vector(0.0, 0.25)))
  }

  test("the gradient of cross-entropy is the prediction minus the answer") {
    val z = Tensor.vector(1000.0, 1001.0, -1000.0)
    val y = Tensor.vector(1.0, 0.0, 0.0)
    val share = math.E / (1 + math.E)
    List("log(sum_k e^(z_k)) - sum_c y_c z_c", "-sum_c y_c log(e^(z_c) / (sum_k e^(z_k)))").foreach { loss =>
      val g = reverse(loss, Map("z" -> z, "y" -> y), wrt = Some(Set("z"))).fold(fail(_), identity)
      assertEqualsDouble(g.value(Vector.empty), math.log(1 + math.E), 1e-9, loss)
      values(g.partials("z")).zip(List(-share, share, 0.0)).foreach((a, e) => assertEqualsDouble(a, e, 1e-9, loss))
    }
    // something that is ruled out has no effect
    assertEquals(reverse("log(sum_i e^(y_i))", Map("y" -> Tensor.vector(Double.NegativeInfinity, 2.0))).map(g => values(g.partials("y"))), Right(Vector(0.0, 1.0)))
  }

  test("differentiating by some of the variables") {
    assertEquals(reverse("sum_i x_i^2 + k", wrt = Some(Set("x"))).map(_.partials.keySet), Right(Set("x")))
    // a step function is no problem in what is not differentiated
    assertEquals(reverse("sum_i floor(x_i) k", wrt = Some(Set("k"))).map(_.partials("k")), Right(Tensor.scalar(-1.0)))
    assertEquals(reverse("k^2", wrt = Some(Set("x"))), Left("x is not in the expression"))
  }

  test("what can't be differentiated") {
    assertEquals(reverse("x_i^2"), Left("Only a number can be differentiated, but the result has the indices (i). Sum over them first"))
    assertEquals(reverse("sum_i floor(x_i)"), Left("floor has no useful gradient: it is 0 between integers and undefined at them"))
    assertEquals(reverse("k!"), Left("The gradient of Gamma and factorials is not supported for tensors yet"))
    assertEquals(reverse("sum_i A_ij x_i"), Left("Only a number can be differentiated, but the result has the indices (j). Sum over them first"))
    assertEquals(reverse("sum_(ij) A_ij x_i"), Left("Index i has size 2 in A but 3 in x"))
  }

  // ── Lookups ───────────────────────────────────────────────────────────────

  private val looking = env ++ Map[String, Tensor[Double]]("t" -> Tensor.vector(2.0, 0.0), "n" -> Tensor.vector(1.0, 1.0, 1.0, 0.0))

  test("the gradient of a lookup goes to the elements that were looked up") {
    val g = reverse("sum_i A_[i, t_i]", looking).fold(fail(_), identity)
    assertEquals(g.partials, Map[String, Tensor[Double]]("A" -> Tensor.matrix(Seq(0.0, 0.0, 1.0), Seq(1.0, 0.0, 0.0))))
  }

  test("an element that is looked up several times gets the sum") {
    val g = reverse("sum_i y_(n_i)", looking).fold(fail(_), identity)
    assertEquals(g.partials("y"), Tensor.vector(1.0, 3.0))
    val rows = reverse("sum_(ij) j_(1) A_[n_i, j]", looking + ("j_1" -> Tensor.scalar(2.0)), wrt = Some(Set("A"))).fold(fail(_), identity)
    assertEquals(rows.partials("A"), Tensor.matrix(Seq(2.0, 2.0, 2.0), Seq(6.0, 6.0, 6.0)))
  }

  test("counting has no gradient, but scales others") {
    assertEquals(reverse("(sum_i x_i) / count_i").map(_.partials), Right(Map[String, Tensor[Double]]("x" -> Tensor.vector(1.0 / 3, 1.0 / 3, 1.0 / 3))))
    check("sum_i x_i^2 count_i")("x" -> Tensor.vector(values(env("x")).map(6 * _)*))
    val variance = "sum_i (x_i - (sum_m x_m) / count_m)^2 / count_i"
    val mean = values(env("x")).sum / 3
    check(variance)("x" -> Tensor.vector(values(env("x")).map(v => 2 * (v - mean) / 3)*))
  }

  test("there is no gradient by positions") {
    assertEquals(
      reverse("sum_i A_[i, t_i]", looking, wrt = Some(Set("t"))),
      Left("t gives positions in A, so there is no gradient by it or by anything it is computed from")
    )
    val shifted = lines("s_i = 2 - t_i\nsum_i A_[i, s_i]")
    assertEquals(
      TensorReverseDiff.gradientLines(shifted, looking, wrt = Some(Set("t"))).map(_.partials),
      Left("Line 2: s gives positions in A, so there is no gradient by it or by anything it is computed from")
    )
    assertEquals(
      TensorReverseDiff.gradientLines(shifted, looking, wrt = Some(Set("A"))).map(_.partials("A")),
      Right(Tensor.matrix(Seq(1.0, 0.0, 0.0), Seq(0.0, 0.0, 1.0)))
    )
  }

  // ── Random expressions ────────────────────────────────────────────────────

  property("the gradient is that of Spire") {
    forAll(RandomTensorExpr.scalar, RandomTensorExpr.env) { (expr: Core, env: Env) =>
      RandomTensorExpr.isRegular(expr, env) ==> {
        (TensorReverseDiff.gradient(expr, env, RandomTensorExpr.sizes), spire(expr, env, RandomTensorExpr.sizes)) match
          case (Right(r), Right(f)) =>
            def flat(g: Gradient[Tensor[Double]]) = (g.value +: freeVars(expr).filterNot(positions(expr).contains).map(g.partials)).flatMap(values)
            val (actual, expected) = (flat(r), flat(f))
            val tolerance = 1e-8 * (1 + expected.map(_.abs).foldLeft(0.0)(_ max _))
            (actual.size == expected.size && actual.zip(expected).forall((p, q) => (p - q).abs <= tolerance)) :| s"reverse $actual, Spire $expected"
          case (r, f) => falsified :| s"reverse $r, Spire $f"
      }
    }
  }

  // ── Several lines ─────────────────────────────────────────────────────────

  private def lines(text: String): List[Line] = Line.parse(text).fold(fail(_), identity)

  test("lines give the same gradient as one expression") {
    val inOne = reverse("sum_i (sum_j A_ij tanh(x_j) - y_i)^2").fold(fail(_), identity)
    val inThree = TensorReverseDiff.gradientLines(lines("h_j = tanh(x_j)\np_i = sum_m A_im h_m\nL = sum_i (p_i - y_i)^2"), env).fold(fail(_), identity)
    assertEquals(inThree.value, inOne.value)
    assertEquals(inThree.partials, inOne.partials)
    assertEquals(inThree.values.map(_.shape), List(List(3), List(2), Nil))
  }

  test("a line that is used twice, or transposed") {
    def partials(text: String) = TensorReverseDiff.gradientLines(lines(text), env).map(_.partials)
    assertEquals(partials("h_i = x_i^2\ns = sum_i h_i + sum_i h_i^2"), reverse("sum_i x_i^2 + sum_i (x_i^2)^2").map(_.partials))
    assertEquals(partials("T_ji = 3 A_ij\nsum_(ij) T_ij A_ji"), reverse("sum_(ij) 3 A_ij A_ij").map(_.partials))
  }

  test("a line that the last one does not depend on") {
    val g = TensorReverseDiff.gradientLines(lines("h_i = floor(x_i)\nk^2"), env).fold(fail(_), identity)
    assertEquals(g.partials, Map[String, Tensor[Double]]("x" -> Tensor.vector(0.0, 0.0, 0.0), "k" -> Tensor.scalar(4.0)))
  }

  test("mistakes in lines") {
    def error(text: String, wrt: Option[Set[String]] = None) = TensorReverseDiff.gradientLines(lines(text), env, wrt = wrt).left.getOrElse(fail(s"$text should be an error"))
    assertEquals(error("h_i = floor(x_i)\nsum_i h_i"), "Line 1: " + StepFunction.noGradient("floor"))
    assertEquals(error("h_i = 2 x_i\nh_i"), "Line 2: Only a number can be differentiated, but the result has the indices (i). Sum over them first")
    assertEquals(error("h_i = 2 x_i\nsum_i h_i", Some(Set("h"))), "h is not in the expression")
  }

  property("naming parts of a random expression does not change its gradient") {
    val split = RandomTensorExpr.scalar.flatMap(expr => RandomTensorExpr.lines(expr).map(expr -> _))
    forAll(split, RandomTensorExpr.env) { case ((expr, lines), env) =>
      (lines.size > 1 && RandomTensorExpr.isRegular(expr, env)) ==> {
        val sizes = RandomTensorExpr.sizes
        val used = freeVars(expr).toSet -- positions(expr)
        (TensorReverseDiff.gradientLines(lines, env, sizes), TensorReverseDiff.gradient(expr, env, sizes)) match
          case (Right(a), Right(e)) =>
            def flat(value: Tensor[Double], partials: Map[String, Tensor[Double]]) = values(value) ++ used.toVector.sorted.flatMap(name => values(partials(name)))
            val (actual, expected) = (flat(a.value, a.partials), flat(e.value, e.partials))
            val tolerance = 1e-8 * (1 + expected.map(_.abs).max)
            actual.zip(expected).forall((p, q) => (p - q).abs <= tolerance) :| s"$lines gives $actual, not $expected"
          case (a, e) => falsified :| s"$lines gives $a, not $e"
        end match
      }
    }
  }
end TensorReverseDiffSuite
