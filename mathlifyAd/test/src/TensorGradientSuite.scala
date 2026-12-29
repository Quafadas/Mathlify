package mathlify

import munit.FunSuite
import spire.math.{Jet, JetDim}
import spire.implicits.given

/** [[TensorEvaluator]] on Spire's dual numbers gives gradients of expressions with indices. They are the reference for differentiating tensors. */
class TensorGradientSuite extends FunSuite:

  private val x = Vector(1.0, -2.0, 0.5)
  private val y = Vector(3.0, 1.0)
  private val a = Vector(1.0, 2.0, 3.0, 4.0, 5.0, 6.0) // 2×3

  /** The derivatives of a scalar expression by each element of `wrt`. */
  private def gradient(input: String, wrt: String, sizes: Map[String, Int] = Map.empty): Vector[Double] =
    val env = Map("x" -> (List(3), x), "y" -> (List(2), y), "A" -> (List(2, 3), a))
    val n = env(wrt)._2.size
    given JetDim = JetDim(n)
    given MathTrig[Jet[Double]] = ForwardDiff.makeMathTrig(n)
    val duals: Map[String, Tensor[Jet[Double]]] = env.map { case (name, (shape, values)) =>
      name -> Tensor.Dense(shape, values.zipWithIndex.map((v, k) => if name == wrt then Jet(v, k) else Jet(v)))
    }
    AsciiMath.translate(input).flatMap(Core.elaborate).flatMap(TensorEvaluator.eval(_, duals, sizes)) match
      case Right(Tensor.Dense(Nil, Vector(result))) => result.infinitesimal.toVector
      case other                                    => fail(s"$input: expected a scalar, got $other")
    end match
  end gradient

  private def check(actual: Vector[Double], expected: Vector[Double])(using munit.Location): Unit =
    assertEquals(actual.size, expected.size)
    actual.zip(expected).foreach((v, e) => assertEqualsDouble(v, e, 1e-12))
  end check

  test("sums of functions of the elements") {
    check(gradient("sum_i x_i", "x"), Vector(1, 1, 1))
    check(gradient("sum_i x_i^2", "x"), x.map(2 * _))
    check(gradient("sum_i sin(x_i)", "x"), x.map(math.cos))
    check(gradient("sum_(ij) A_ij^2", "A"), a.map(2 * _))
  }

  test("summing over an index the variable doesn't have multiplies by its size") {
    check(gradient("sum_(ij) x_i^2", "x", Map("j" -> 4)), x.map(8 * _))
  }

  test("least squares") {
    val loss = "sum_i (sum_j A_ij x_j - y_i)^2"
    val residuals = a.grouped(3).toVector.zip(y).map((row, target) => row.zip(x).map(_ * _).sum - target)
    check(gradient(loss, "x"), Vector.tabulate(3)(j => 2 * residuals.zipWithIndex.map((r, i) => r * a(3 * i + j)).sum))
    check(gradient(loss, "A"), residuals.flatMap(r => x.map(2 * r * _)))
    check(gradient(loss, "y"), residuals.map(-2 * _))
  }
end TensorGradientSuite
