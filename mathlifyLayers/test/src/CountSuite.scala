package mathlify

import Ranked.{mat, num, vec}
import scala.compiletime.testing.typeCheckErrors

/** Layers that divide by how many there are. */
class CountSuite extends munit.FunSuite:

  private val x = mat(Seq(1.0, 2.0), Seq(3.0, 4.0), Seq(5.0, 9.0))
  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)

  test("the mean of every column, of every row and of everything") {
    assertEquals(right(layer("m_f = (sum_n x_nf) / count_n", input = "x")(x)(EmptyTuple)), vec(3.0, 5.0))
    assertEquals(right(layer("m_n = (sum_f x_nf) / count_f", input = "x")(x)(EmptyTuple)), vec(1.5, 3.5, 7.0))
    assertEquals(right(layer("m = (sum_(nf) x_nf) / count_nf", input = "x")(x)(EmptyTuple)), num(4.0))
  }

  test("a loss that knows how many samples there are") {
    val softmax = layer("p_ij = e^(z_ij) / (sum_k e^(z_ik))", input = "z")
    val loss = layer("L = -(sum_i log(p_[i, t_i])) / count_i", input = "p")
    val given_n = layer("L = -(sum_i log(p_[i, t_i])) / n", input = "p")
    val scores = layer("z_ik = sum_j x_ij W_jk", input = "x")
    val (net, params, t) = (scores >> softmax, (W = mat(Seq(1.0, 0.5), Seq(-1.0, 0.2))), Positions(0, 1, 1))
    val counted = right(net.gradient(loss)(x, params, (t = t)))
    val passed = right(net.gradient(given_n)(x, params, (t = t, n = num(3.0))))
    assertEquals(counted.loss, passed.loss)
    assertEquals(counted.partials, passed.partials)
  }

  test("everything that a count can stand for has the same size") {
    val typed: Layer[(x: 1), (s: 0), Tuple1[(y: 1)], EmptyTuple] = layer("s = (sum_n x_n) (sum_n y_n) / count_n", input = "x")
    assertEquals(right(typed(vec(1.0, 2.0))((y = vec(3.0, 5.0)))), num(12.0))
    assertEquals(typed(vec(1.0, 2.0))((y = vec(3.0))), Left("Layer 1: y has 1 number, but the input has 2 numbers"))
    assertEquals(right(typed.random(vec(1.0, 2.0))(EmptyTuple)).y.value.shape, List(2))
  }

  test("the compiler finds counts of nothing") {
    assert(typeCheckErrors("layer(\"N = count_n\\ns = N sum_i x_i\", input = \"x\")").exists(_.message.contains("There is nothing for count_n to count")))
    assert(typeCheckErrors("layer(\"m = (sum_n x_n) / count_m\", input = \"x\")").exists(_.message.contains("There is nothing for count_m to count")))
    assert(typeCheckErrors("layer(\"m = (sum_n x_n) / (sum_n 1)\", input = \"x\")").exists(_.message.contains("To count, write count_n")))
  }

  test("a loss without brackets around the sum, and with a small number") {
    val s = vec(0.5, 0.0, 1.0)
    val loss = layer("l = sum_i log (s_i + 1e-8) / count_i", "s")
    val expected = List(0.5, 0.0, 1.0).map(p => math.log(p + 1e-8)).sum / 3
    right(loss(s)(EmptyTuple)).value match
      case Tensor.Dense(Nil, Vector(l)) => assertEqualsDouble(l, expected, 1e-12)
      case other                        => fail(other.toString)
    end match
  }

  test("counts in a chain and its diagram") {
    val mean = layer("m_f = (sum_n x_nf) / count_n", input = "x")
    val total = layer("m = (sum_f x_f) / count_f", input = "x")
    assertEquals(right((mean >> total)(x)(EmptyTuple)), num(4.0))
    assert((mean >> total).mermaid.contains("m_f = (sum_n x_nf)/count_n"), (mean >> total).mermaid)
  }
end CountSuite
