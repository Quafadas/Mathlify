package mathlify

import Ranked.{mat, num, vec}
import scala.compiletime.testing.typeCheckErrors

/** Layers that look elements up by their position, such as embeddings. */
class LookupSuite extends munit.FunSuite:

  private val embed = layer("e_ij = C_[x_i, j]", input = "x")
  private val softmax = layer("p_ij = e^(z_ij) / (sum_k e^(z_ik))", input = "z")
  private val logits = layer("z_ik = sum_j e_ij W_jk", input = "e")
  private val select = layer("s_i = p_[i, t_i]", input = "p")
  private val loss = layer("L = -(sum_i log(p_[i, t_i])) / n", input = "p")

  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)
  private def elements[N](t: Ranked[Tensor[Double], N]): List[Double] = t.asInstanceOf[Tensor[Double]] match
    case Tensor.Dense(_, values) => values.toList
    case other                   => fail(other.toString)

  test("the probability of the right class for each sample") {
    val z = mat(Seq(1.0, 2.0, 3.0), Seq(1000.0, 1001.0, 1002.0))
    val selected = right((softmax >> select)(z)((t = Positions(2, 0))))
    elements(selected).zip(List(0.6652409557748218, 0.09003057317038046)).foreach((a, b) => assertEqualsDouble(a, b, 1e-12))
  }

  test("a lookup is the same as a product with 0s and 1s, and so is its gradient") {
    val oneHot = layer("e_ij = sum_c x_ic C_cj", input = "x")
    val hotLoss = layer("L = -(sum_(ij) y_ij log(p_ij)) / n", input = "p")
    val c = mat(Seq(0.1, -0.2), Seq(0.3, 0.4), Seq(-0.5, 0.6))
    val w = mat(Seq(1.0, 0.5, -1.0), Seq(0.2, -0.3, 0.7))
    val byPosition = right((embed >> logits >> softmax).gradient(loss)(Positions(2, 0, 2, 1), ((C = c), (W = w)), (t = Positions(1, 1, 0, 2), n = num(4.0))))
    val x = mat(Seq(0.0, 0.0, 1.0), Seq(1.0, 0.0, 0.0), Seq(0.0, 0.0, 1.0), Seq(0.0, 1.0, 0.0))
    val y = mat(Seq(0.0, 1.0, 0.0), Seq(0.0, 1.0, 0.0), Seq(1.0, 0.0, 0.0), Seq(0.0, 0.0, 1.0))
    val byProduct = right((oneHot >> logits >> softmax).gradient(hotLoss)(x, ((C = c), (W = w)), (y = y, n = num(4.0))))
    val (a, b) = (byPosition.partials, byProduct.partials)
    (elements(byPosition.loss) ++ elements(a(0).C) ++ elements(a(1).W)).zip(elements(byProduct.loss) ++ elements(b(0).C) ++ elements(b(1).W)).foreach { (p, q) =>
      assertEqualsDouble(p, q, 1e-12)
    }
  }

  test("an embedding asks how many things there are, by the name of the positions") {
    val typed: Layer[(x: Positions[1]), (e: 2), Tuple1[(C: 2)], Tuple1[(x: Int, j: Int)]] = embed
    val params = right(typed.random(Positions(2, 0))((x = 27, j = 10)))
    assertEquals(params.C.value.shape, List(27, 10))
    assertEquals(right(embed(Positions(2, 26))(params)).value.shape, List(2, 10))
    assertEquals(embed(Positions(27))(params), Left("x contains 27, but on axis 1 of C the positions are the whole numbers from 0 to 26"))
  }

  test("everything that is looked up by the same positions has the same size there") {
    val both = layer("e_ij = C_[x_i, j]\nh_i = b_(x_i) + sum_j e_ij", input = "x")
    val typed: Layer[(x: Positions[1]), (h: 1), Tuple1[(C: 2, b: 1)], Tuple1[(x: Int, j: Int)]] = both
    assertEquals(right(typed.random(Positions(0))((x = 5, j = 2))).b.value.shape, List(5))
    assertEquals(both(Positions(0))((C = mat(Seq(1.0)), b = vec(1.0, 2.0))), Left("Layer 1: b has 2 numbers, but C has 1 row"))
  }

  test("training an embedding") {
    val net = embed >> logits >> softmax
    val (x, t, n) = (Positions(0, 1, 2, 1), Positions(1, 2, 0, 2), num(4.0))
    var params = right(net.random(x)((x = 3, j = 4), (k = 3)))
    val losses = List.fill(200) {
      val g = right(net.gradient(loss)(x, params, (t = t, n = n)))
      params = right(g.descend(params, 1.0))
      elements(g.loss).head
    }
    assert(losses.head > 0.8, losses.head)
    assert(losses.last < 0.05, losses.last)
  }

  test("the compiler doesn't let positions be trained or random") {
    val marked: Layer[(p: 2), (s: 1), Tuple1[(t: Positions[1])], EmptyTuple] = select
    val sum = layer("L = sum_i s_i", input = "s")
    val net = softmax >> marked
    val p = mat(Seq(1.0, 2.0))
    assertEquals(right(net(p)((t = Positions(1)))).value.shape, List(1))
    assert(typeCheckErrors("net.gradient(sum)(p, (t = Positions(1)), EmptyTuple)").exists(_.message.contains("those can't be trained or random")))
    assert(typeCheckErrors("net.random(p)(EmptyTuple)").exists(_.message.contains("those can't be trained or random")))
    // With other layers around it
    assert(typeCheckErrors("(embed >> logits >> net).random(Positions(0))((x = 2, j = 2), (k = 2))").exists(_.message.contains("those can't be trained or random")))
  }

  test("a function for any network finds out when it runs") {
    def slopes[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 1], P, S])(in: Ranked[Tensor[Double], Layer.Rank[I]], params: Layer.Params[Tensor[Double], P]) =
      net.gradient(layer("L = sum_i s_i", input = "s"))(in, params, EmptyTuple).map(_.loss)
    val p = mat(Seq(1.0, 2.0))
    val message = "Layer 1: t holds positions, which can't be trained or random. Make it an input, or look it up in the loss"
    assertEquals(slopes(select)(p, (t = Positions(1))), Left(message))
    assertEquals(slopes(layer("s_i = p_[i, t_i]", inputs = ("p", "t")))((p, Positions(1)), EmptyTuple), Right(num(2.0)))
  }

  test("positions computed from a parameter have no gradient") {
    val computed = layer("t_i = x_i + b\ns_i = c_(t_i)", input = "x")
    val sum = layer("L = sum_i s_i", input = "s")
    val params = (b = num(1.0), c = vec(1.0, 2.0, 3.0))
    assertEquals(right(computed(vec(0.0, 1.0))(params)), vec(2.0, 3.0))
    val result = computed.gradient(sum)(vec(0.0, 1.0), params, EmptyTuple).map(_.loss)
    assert(result.left.exists(_.contains("so there is no gradient by it or by anything it is computed from")), result.toString)
  }

  test("the example in docs/integration_design.md") {
    val net = embed >> logits >> softmax
    val letters = Positions(2, 0, 1)
    val params = net.random(letters)((x = 27, j = 10), (k = 27))
    val step = params.flatMap(net.gradient(loss)(letters, _, (t = Positions(0, 1, 2), n = num(3.0))))
    assertEqualsDouble(elements(right(step).loss).head, math.log(27), 0.5)
  }

  test("positions have to be whole numbers, in what is given") {
    val p = mat(Seq(1.0, 2.0))
    val params = (C = mat(Seq(1.0), Seq(2.0)))
    assertEquals(right(select(p)((t = Positions(Array(1))))), vec(2.0))
    assert(typeCheckErrors("select(p)((t = vec(1.0)))").exists(_.message.contains("Required: mathlify.Positions[(1 : Int)]")))
    assert(typeCheckErrors("embed(vec(1.0))(params)").nonEmpty)
    assert(typeCheckErrors("embed(Positions(0.5))(params)").nonEmpty)
    // The number of indices is checked too
    assert(typeCheckErrors("embed(Positions(Seq(0, 1)))(params)").nonEmpty)
    assertEquals(right(embed(Positions(1))(params)), mat(Seq(2.0)))
  }

  test("what a layer calculates can't be used as positions") {
    val square = layer("y_i = x_i^2", input = "x")
    assert(typeCheckErrors("square >> embed").exists(_.message.contains("only one of them has Positions")))
    assert(typeCheckErrors("square &&& embed").exists(_.message.contains("only one of them looks something up with it")))
    assert(typeCheckErrors("(square *** softmax).pick[(1, 0)] >> layer(\"s_i = p_[i, t_i]\", inputs = (\"p\", \"t\"))").nonEmpty)
  }

  test("positions go through layers that don't change them") {
    val pick = layer("s_i = p_[i, t_i]", inputs = ("p", "t"))
    val net = (softmax *** Layer.id[(t: Positions[1])]) >> pick
    val (z, t) = (mat(Seq(1.0, 2.0, 3.0), Seq(1.0, 2.0, 3.0)), Positions(2, 0))
    val expected = right((softmax >> select)(z)((t = t)))
    assertEquals(right(net((z, t))(EmptyTuple)), expected)
    assertEquals(right(net((z = z, t = t))(EmptyTuple)), expected)
    // As an output, they are still whole numbers
    val kept: Positions[1] = right((softmax *** Layer.id[(t: Positions[1])])((z, t))(EmptyTuple)).t
    assertEquals(kept, t)
    val sum = layer("L = sum_i p_[i, t_i]", inputs = ("p", "t"))
    val g = right((logits *** Layer.id[(t: Positions[1])]).gradient(sum)((z, t), (W = mat(Seq(1.0, 0.0, 0.0), Seq(0.0, 1.0, 0.0), Seq(0.0, 0.0, 1.0))), EmptyTuple))
    val same: Positions[1] = g.output.t
    assertEquals(same, t)
    assertEquals(g.loss, num(4.0))
  }

  test("positions with no index, two indices and three") {
    val row = layer("y_j = C_[n_1, j]", input = "n_1")
    val context = layer("e_ijk = C_[x_(i j), k]", input = "x")
    val deep = layer("e_ijm = b_(x_(i j m))", input = "x")
    val params = (C = mat(Seq(1.0), Seq(2.0), Seq(3.0)))
    assertEquals(right(row(Positions.one(2))(params)), vec(3.0))
    assertEquals(elements(right(context(Positions(Seq(0, 1), Seq(2, 2)))(params))), List(1.0, 2.0, 3.0, 3.0))
    assertEquals(elements(right(deep(Positions.shaped[3](1, 2, 2)(Vector(0, 1, 2, 0)))((b = vec(5.0, 6.0, 7.0))))), List(5.0, 6.0, 7.0, 5.0))
  }

  test("a formula can also calculate with positions") {
    val weighted = layer("s_i = t_i p_[i, t_i]", input = "p")
    assertEquals(right(weighted(mat(Seq(1.0, 2.0, 3.0)))((t = Positions(2)))), vec(6.0))
  }

  test("trace shows positions as an array") {
    val traced = right(select.trace(mat(Seq(1.0, 2.0)))((t = Positions(1))))
    assertEquals(traced.head.params, List("t" -> Tensor.vector(1.0)))
  }

  test("diagrams") {
    val text = (embed >> logits).mermaid
    assert(text.contains("e_ij = C_[x_i, j]"), text)
    assert((embed >> logits).mermaidMaths.contains("C_{x_{i}, j}"), (embed >> logits).mermaidMaths)
  }
end LookupSuite
