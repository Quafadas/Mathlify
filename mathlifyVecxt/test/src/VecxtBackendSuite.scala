package mathlify

import munit.ScalaCheckSuite
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed
import vecxt.all.*
import VecxtBackend.given

/** Checks vecxt against [[ReferenceBackend]], which is itself checked against Spire. */
class VecxtBackendSuite extends ScalaCheckSuite:

  // Fixed, so that a failure in CI can be reproduced
  override def scalaCheckInitialSeed: String = Seed(20260103L).toBase64
  override def scalaCheckTestParameters = super.scalaCheckTestParameters.withMinSuccessfulTests(2000).withMaxDiscardRatio(20)

  private type Env = Map[String, Tensor[Double]]

  /** The same elements, in vecxt's order. */
  private def toNDArray(t: Tensor[Double]): NDArray[Double] =
    val elements = TensorEvaluator.positions(t.shape.reverse).map(at => t(at.reverse.toVector)).toArray
    if t.shape.isEmpty then NDArray.scalar(elements(0)) else NDArray(elements, t.shape.toArray)
    end if
  end toNDArray

  private def fromNDArray(a: NDArray[Double]): Tensor.Dense[Double] =
    val shape = a.shape.toList
    Tensor.Dense(shape, TensorEvaluator.positions(shape).map(at => a.data(a.offset + at.zip(a.strides).map(_ * _).sum)).toVector)
  end fromNDArray

  private def core(input: String): Core = AsciiMath.translate(input).flatMap(Core.elaborate).fold(fail(_), identity)

  private val env: Env = Map(
    "x" -> Tensor.vector(1.0, 2.0, 3.0),
    "y" -> Tensor.vector(10.0, 20.0),
    "A" -> Tensor.matrix(Seq(1.0, 2.0, 3.0), Seq(4.0, 5.0, 6.0)),
    "S" -> Tensor.matrix(Seq(1.0, 2.0), Seq(3.0, 4.0)),
    "k" -> Tensor.scalar(2.0)
  )

  private def close(a: Double, b: Double, tolerance: Double) = a == b || (a.isNaN && b.isNaN) || (a - b).abs <= tolerance

  private def close(a: Tensor.Dense[Double], b: Tensor.Dense[Double], tolerance: Double): Boolean =
    a.shape == b.shape && a.values.zip(b.values).forall(close(_, _, tolerance))

  test("arrays from elements in row-major order") {
    env.values.foreach { t =>
      val elements = TensorEvaluator.positions(t.shape).map(at => t(at.toVector)).toVector
      assertEquals(fromNDArray(VecxtBackend.fromElements(t.shape, elements)), Tensor.Dense(t.shape, elements))
    }
  }

  test("values") {
    List(
      "k^2 + 1",
      "x_i",
      "S_ii",
      "S_ij - S_ji",
      "k x_i^2 - 1",
      "A_ij x_j",
      "sum_i (sum_j A_ij x_j - y_i)^2",
      "sum_j A_ij S_ki",
      "x_i y_j",
      "sum_l x_i",
      "max(A_ij, x_j mod k)",
      "floor(x_i/k) + x_i!",
      "A_i",
      "sum_i A_ij x_i"
    ).foreach { s =>
      val sizes = Map("l" -> 4)
      val expected = TensorBackend.eval(core(s), env, sizes)
      val actual = TensorBackend.eval(core(s), env.view.mapValues(toNDArray).toMap, sizes).map(fromNDArray)
      (actual, expected) match
        case (Right(a), Right(e: Tensor.Dense[Double])) => assert(close(a, e, 1e-9), s"$s: $a, expected $e")
        case (a, e)                                     => assertEquals(a, e.map(_ => fail(s"$s: $a")), s)
      end match
    }
  }

  test("sums of products are matrix products, unless an element is infinite") {
    val (i, j, k) = (Core.Axis("i"), Core.Axis("j"), Core.Axis("k"))
    val a = VecxtBackend.read(toNDArray(env("A")), List(i, j))
    val x = VecxtBackend.read(toNDArray(env("x")), List(j))
    def product(b: VecxtBackend.Named, axes: Core.Axis*) =
      VecxtBackend.sumOfProducts(a, b, axes.toList).map(c => fromNDArray(VecxtBackend.write(c, List(i, j, k).filter(c.axes.contains))))
    assertEquals(product(x, j), Some(Tensor.vector(14.0, 32.0)))
    assertEquals(product(x, i, j), Some(Tensor.scalar(46.0)))
    assertEquals(product(VecxtBackend.read(toNDArray(env("A")), List(k, j)), j), Some(Tensor.matrix(Seq(14.0, 32.0), Seq(32.0, 77.0))))
    assertEquals(product(x, i), None) // j stays, so this is not one matrix product
    assertEquals(product(VecxtBackend.read(NDArray(Array(1.0, Double.PositiveInfinity, 0.0), Array(3)), List(j)), j), None)
  }

  test("zero wins over infinity in gradients") {
    val (i, j) = (Core.Axis("i"), Core.Axis("j"))
    val a = Tensor.vector(0.0, 2.0, Double.PositiveInfinity, Double.NaN)
    val b = Tensor.vector(Double.PositiveInfinity, Double.NaN, 0.0, -3.0)
    val reference = summon[ReferenceBackend[Double]]
    def result(bAxis: Core.Axis, out: Core.Axis*) =
      val axes = out.toList
      val expected = reference.scale(reference.read(a, List(i)), reference.read(b, List(bAxis))).map(reference.write(_, axes))
      val actual = VecxtBackend.scale(VecxtBackend.read(toNDArray(a), List(i)), VecxtBackend.read(toNDArray(b), List(bAxis))).map(c => fromNDArray(VecxtBackend.write(c, axes)))
      (actual, expected) match
        case (Right(x), Right(y: Tensor.Dense[Double])) => assert(close(x, y, 0), s"$x, $y")
        case other                                      => fail(other.toString)
      end match
    end result
    result(i, i)
    result(j, i, j)
    result(j, j, i)
  }

  test("copying any view") {
    val t = Tensor.Dense(List(2, 3, 4), Vector.tabulate(24)(_.toDouble))
    val axes = List("i", "j", "k").map(Core.Axis(_))
    axes.permutations.foreach { order =>
      val written = VecxtBackend.write(VecxtBackend.read(toNDArray(t), axes), order)
      val expected = summon[ReferenceBackend[Double]].write(summon[ReferenceBackend[Double]].read(t, axes), order)
      assertEquals(fromNDArray(written): Tensor[Double], expected)
    }
    val square = toNDArray(Tensor.Dense[Double](List(0, 0), Vector.empty))
    assertEquals(TensorBackend.eval(core("X_ii"), Map("X" -> square)).map(fromNDArray(_).shape), Right(List(0)))
    val empty = Tensor.Dense[Double](List(2, 0), Vector.empty)
    assertEquals(fromNDArray(VecxtBackend.write(VecxtBackend.read(toNDArray(empty), axes.take(2)), axes.take(2).reverse)).shape, List(0, 2))
  }

  test("the result does not share its elements with an input") {
    val x = NDArray(Array(1.0, 2.0), Array(2))
    val result = TensorBackend.eval(core("x_i"), Map("x" -> x)).fold(fail(_), identity)
    result += 1.0
    assertEquals(x.toArray.toList, List(1.0, 2.0))
  }

  test("inputs can be views of other arrays") {
    val a = toNDArray(env("A"))
    val transposed = TensorBackend.eval(core("A_ij + 0"), Map("A" -> a.T)).map(fromNDArray)
    assertEquals(transposed, Right(Tensor.matrix(Seq(1.0, 4.0), Seq(2.0, 5.0), Seq(3.0, 6.0))))
    val row = TensorBackend.eval(core("sum_(ij) A_ij"), Map("A" -> a.slice(0, 1, 2))).map(fromNDArray)
    assertEquals(row, Right(Tensor.scalar(15.0)))
  }

  property("random gradients are those of the reference") {
    forAll(RandomTensorExpr.scalar, RandomTensorExpr.env) { (expr: Core, env: Env) =>
      RandomTensorExpr.isRegular(expr, env) ==> {
        val sizes = RandomTensorExpr.sizes
        (TensorReverseDiff.gradient(expr, env.view.mapValues(toNDArray).toMap, sizes), TensorReverseDiff.gradient(expr, env, sizes)) match
          case (Right(v), Right(r)) =>
            def flat(value: Tensor[Double], partials: Map[String, Tensor[Double]]) =
              (value :: Core.freeVars(expr).map(partials)).map { case d: Tensor.Dense[Double] => d; case t => fail(s"unexpected $t") }
            val actual = flat(fromNDArray(v.value), v.partials.view.mapValues(fromNDArray).toMap)
            val expected = flat(r.value, r.partials)
            val tolerance = 1e-8 * (1 + expected.flatMap(_.values).map(_.abs).max)
            actual.zip(expected).forall((a, e) => close(a, e, tolerance)) :| s"vecxt $actual, reference $expected"
          case (v, r) => falsified :| s"vecxt $v, reference $r"
        end match
      }
    }
  }

  test("a small neural network learns exclusive or") {
    // two inputs, a hidden layer of four units, and one output
    val loss = core("sum_i (sum_k v_k tanh(sum_j W_kj x_ij + b_k) + c - y_i)^2")
    val x = toNDArray(Tensor.matrix(Seq(0.0, 0.0), Seq(0.0, 1.0), Seq(1.0, 0.0), Seq(1.0, 1.0)))
    val y = NDArray(Array(0.0, 1.0, 1.0, 0.0), Array(4))
    val random = scala.util.Random(1)
    def weights(shape: Int*) = NDArray(Array.fill(shape.product)(random.nextDouble() - 0.5), shape.toArray)
    val start = Map("W" -> weights(4, 2), "b" -> weights(4), "v" -> weights(4), "c" -> NDArray.scalar(0.0))

    def step(parameters: Map[String, NDArray[Double]]): (Double, Map[String, NDArray[Double]]) =
      val g = TensorReverseDiff.gradient(loss, parameters ++ Map("x" -> x, "y" -> y), wrt = Some(parameters.keySet)).fold(fail(_), identity)
      (g.value.data(0), parameters.map((name, p) => name -> (p - g.partials(name) * 0.05)))
    end step

    val began = System.currentTimeMillis()
    val losses = Iterator.unfold(start)(p => Some(step(p))).take(2000).toVector
    println(s"exclusive or: loss ${losses.head} to ${losses.last}, ${(System.currentTimeMillis() - began) / 1000.0} ms a step")
    assert(losses.head > 0.5, losses.head)
    assert(losses.last < 1e-3, losses.last)
  }
end VecxtBackendSuite
