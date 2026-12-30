package mathlify

import Ranked.{mat, num, vec}
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed
import scala.compiletime.testing.typeCheckErrors

/** Layers that are used several times, and wires without a layer. */
class WiringSuite extends ScalaCheckSuite:

  override def scalaCheckInitialSeed: String = Seed(20260104L).toBase64

  private type Vec = Ranked[Tensor[Double], 1]
  private type Params = (W: Ranked[Tensor[Double], 2], b: Vec)

  private val dense = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
  private val cell = layer("n_k = tanh(sum_j W_kj h_j + sum_i U_ki x_i)", inputs = ("h", "x"))
  private val add = layer("z_i = a_i + b_i", inputs = ("a", "b"))
  private val difference = layer("z_i = a_i - 2 b_i", inputs = ("a", "b"))
  private val loss = layer("L = sum_i (p_i - 1)^2", input = "p")

  private val size = Gen.choose(1, 4)
  private def numbers(n: Int): Gen[List[Double]] = Gen.listOfN(n, Gen.choose(-2.0, 2.0))
  private def vector(n: Int): Gen[Vec] = numbers(n).map(vec(_*))
  private def matrix(rows: Int, columns: Int) = Gen.listOfN(rows, numbers(columns)).map(rows => mat(rows*))
  private def params(in: Int, out: Int): Gen[Params] = Gen.zip(matrix(out, in), vector(out)).map((w, b) => (W = w, b = b))

  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)

  private def elements(t: Tensor[Double]): List[Double] = t match
    case Tensor.Dense(_, values) => values.toList
    case other                   => fail(other.toString)

  private def assertSum(total: Tensor[Double], parts: Tensor[Double]*)(using munit.Location): Unit =
    parts.foreach(part => assertEquals(part.shape, total.shape))
    elements(total).zip(parts.map(elements).transpose.map(_.sum)).foreach((x, y) => assertEqualsDouble(x, y, 1e-9 * (1 + x.abs)))
  end assertSum

  /** Two inputs of one size, and parameters of a square layer. */
  private val square: Gen[(Vec, Vec, Params, Params)] = size.flatMap(n => Gen.zip(vector(n), vector(n), params(n, n), params(n, n)))

  // ── id ────────────────────────────────────────────────────────────────────

  property("id is the identity of >>, without adding a line") {
    forAll(square) { case (x, _, p, _) =>
      val (before, after) = (Layer.id[(x: 1)] >> dense, dense >> Layer.id[(h: 1)])
      assertEquals(before.lines, dense.lines)
      assertEquals(after.lines, dense.lines)
      assertEquals(before(x)(p), dense(x)(p))
      assertEquals(after(x)(p), dense(x)(p))
      val slopes = dense.gradient(loss)(x, p, EmptyTuple).map(_.partials)
      assertEquals(before.gradient(loss)(x, p, EmptyTuple).map(_.partials), slopes)
      assertEquals(after.gradient(loss)(x, p, EmptyTuple).map(_.partials), slopes)
    }
  }

  test("id gives all of its inputs") {
    val (a, b) = right(Layer.id[(x: 1, y: 0)]((x = vec(1.0, 2.0), y = num(3.0)))(EmptyTuple))
    assertEquals((a, b), (vec(1.0, 2.0), num(3.0)))
    assertEquals(right(Layer.id[(x: 1)](vec(1.0, 2.0))(EmptyTuple)), vec(1.0, 2.0))
  }

  property("(f *** id) >> (id *** g) is f *** g") {
    forAll(square) { case (x, y, p, q) =>
      val steps = (dense *** Layer.id[(x: 1)]) >> (Layer.id[(h: 1)] *** dense)
      assertEquals(right(steps((x, y))((p, q))).toTuple, right((dense *** dense)((x, y))((p, q))).toTuple)
    }
  }

  test("a skip connection from id") {
    val net = (dense &&& Layer.id[(x: 1)]) >> add
    val p = (W = mat(Seq(0.0, 0.0), Seq(0.0, 0.0)), b = vec(0.0, 0.0))
    assertEquals(right(net(vec(1.0, 2.0))(p)), vec(1.0, 2.0))
    val slopes = right(net.gradient(loss)(vec(1.0, 2.0), p, EmptyTuple))
    assertEquals(slopes.loss, num(1.0))
    assertEquals(slopes.partials.b, vec(0.0, 2.0))
  }

  // ── pick ──────────────────────────────────────────────────────────────────

  property("pick chooses, swaps and copies outputs") {
    forAll(square) { case (x, y, p, q) =>
      val both = dense *** dense
      val (a, b) = (right(dense(x)(p)), right(dense(y)(q)))
      assertEquals(right(both.pick[(1, 0)]((x, y))((p, q))).toTuple, (b, a))
      assertEquals(right(both.pick[(0, 0)]((x, y))((p, q))).toTuple, (a, a))
      assertEquals(right(both.pick[1]((x, y))((p, q))), b)
      assertEquals(right(both.pick[(1, 0)].pick[(1, 0)]((x, y))((p, q))).toTuple, (a, b))
      assertEquals((both.pick[(1, 0)] >> difference)((x, y))((p, q)), difference((b, a))(EmptyTuple))
    }
  }

  test("pick has the names and numbers of indices of what it chooses") {
    val net = Layer.id[(a: 1, b: 2, c: 0)].pick[(2, 0)]
    val typed: Layer[(a: 1, b: 2, c: 0), (c: 0, a: 1), EmptyTuple, EmptyTuple] = net
    val out = right(typed((a = vec(1.0), b = mat(Seq(2.0)), c = num(3.0)))(EmptyTuple))
    assertEquals(out.c, num(3.0))
    assertEquals(out.a, vec(1.0))
  }

  test("there has to be an output at the position") {
    assert(typeCheckErrors("dense.pick[1]").exists(_.message.contains("There is no output at one of these positions")))
    assert(typeCheckErrors("(dense *** dense).pick[(0, 2)]").exists(_.message.contains("There is no output at one of these positions")))
    assert(typeCheckErrors("dense.pick[-1]").nonEmpty)
  }

  property("a gradient where the last layer isn't used for the loss") {
    forAll(square) { case (x, y, p, q) =>
      val total = loss *** dense
      val expected = right(dense.gradient(loss)(x, p, EmptyTuple))
      val net = (dense *** dense) >> total.pick[0]
      val g = right(net.gradient(Layer.id[(L: 0)])((x, y), (p, q, q), EmptyTuple))
      assertEquals(g.loss, expected.loss)
      assertEquals(g.partials(0), expected.partials)
      assert(elements(g.partials(1).W.value).forall(_ == 0))
      assert(elements(g.partials(2).W.value).forall(_ == 0))
    }
  }

  // ── shared ────────────────────────────────────────────────────────────────

  property("shared is the same as equal parameters in each place, and its gradient is the sum of theirs") {
    forAll(square) { case (x, y, p, _) =>
      val tied = dense.shared(d => (d *** d) >> difference)
      val _: Layer[?, (z: 1), Tuple1[(W: 2, b: 1)], Tuple1[(k: Int)]] = tied
      val apart = (dense *** dense) >> difference
      assertEquals(tied((x, y))(p), apart((x, y))((p, p)))
      val d = right(tied.gradient(loss)((x, y), p, EmptyTuple))
      val (d1, d2) = right(apart.gradient(loss)((x, y), (p, p), EmptyTuple)).partials
      assertSum(d.partials.W.value, d1.W.value, d2.W.value)
      assertSum(d.partials.b.value, d1.b.value, d2.b.value)
    }
  }

  property("using a shared layer once is the layer itself") {
    forAll(square) { case (x, _, p, q) =>
      assertEquals(dense.shared(identity).lines, dense.lines)
      assertEquals(dense.shared(identity)(x)(p), dense(x)(p))
      val net = dense >> dense
      assertEquals(net.shared(identity).lines, net.lines)
      assertEquals(net.shared(identity)(x)((p, q)), net(x)((p, q)))
    }
  }

  property("a shared layer next to others, whose parameters come after it") {
    forAll(square) { case (x, _, p, q) =>
      val tied = dense.shared(d => d >> dense >> d)
      val apart = dense >> dense >> dense
      assertEquals(tied(x)((p, q)), apart(x)((p, q, p)))
      val d = right(tied.gradient(loss)(x, (p, q), EmptyTuple)).partials
      val a = right(apart.gradient(loss)(x, (p, q, p), EmptyTuple)).partials
      assertSum(d(0).W.value, a(0).W.value, a(2).W.value)
      assertSum(d(1).W.value, a(1).W.value)
      // The other one can come first
      assertEquals(dense.shared(d => dense >> d)(x)((p, q)), (dense >> dense)(x)((q, p)))
    }
  }

  property("shared layers in shared layers, and of several layers") {
    forAll(square) { case (x, _, p, q) =>
      val nested = dense.shared(d => dense.shared(e => d >> e >> d >> e))
      val pair = (dense >> dense).shared(d => d >> d)
      val apart = dense >> dense >> dense >> dense
      val expected = apart(x)((p, q, p, q))
      // The inner function's layer belongs to the network that the outer one makes, so it comes second
      assertEquals(nested(x)((p, q)), expected)
      assertEquals(pair(x)((p, q)), expected)
      val d = right(nested.gradient(loss)(x, (p, q), EmptyTuple)).partials
      val a = right(apart.gradient(loss)(x, (p, q, p, q), EmptyTuple)).partials
      assertSum(d(0).W.value, a(0).W.value, a(2).W.value)
      assertSum(d(1).b.value, a(1).b.value, a(3).b.value)
    }
  }

  test("a step of gradient descent moves shared parameters once") {
    val twice = dense.shared(d => d >> d)
    val p = (W = mat(Seq(0.5)), b = vec(0.1))
    val g = right(twice.gradient(loss)(vec(1.0), p, EmptyTuple))
    val moved = right(g.descend(p, 0.1))
    assertEqualsDouble(elements(moved.b.value).head, 0.1 - 0.1 * elements(g.partials.b.value).head, 1e-12)
    assert(elements(right(twice.gradient(loss)(vec(1.0), moved, EmptyTuple)).loss.value).head < elements(g.loss.value).head)
  }

  test("random gives shared layers one set of parameters, and checks every place") {
    val twice = dense.shared(d => d >> d)
    val p = right(twice.random(vec(1.0, 2.0, 3.0))((k = 3)))
    assertEquals((p.W.value.shape, p.b.value.shape), (List(3, 3), List(3)))
    assert(twice(vec(1.0, 2.0, 3.0))(p).isRight)
    assertEquals(twice.random(vec(1.0, 2.0, 3.0))((k = 2)).left.map(_.takeWhile(_ != ':')), Left("Layer 2"))
  }

  test("a shared layer has to be used, and can't be kept") {
    intercept[IllegalArgumentException](dense.shared(_ => dense))
    var kept: Option[Layer[(x: 1), (h: 1), EmptyTuple, EmptyTuple]] = None
    dense.shared { d => kept = Some(d); d }
    assertEquals(kept.get(vec(1.0))(EmptyTuple), Left("A shared layer can only be used inside the function given to `shared`"))
    assert(kept.get.random(vec(1.0))(EmptyTuple).isLeft)
    assert(kept.get.trace(vec(1.0))(EmptyTuple).isLeft)
  }

  // ── loop and stack ────────────────────────────────────────────────────────

  property("loop repeats a layer with the same parameters") {
    forAll(square) { case (x, _, p, _) =>
      assertEquals(dense.loop(1).lines, dense.lines)
      assertEquals(dense.loop(3)(x)(p), (dense >> dense >> dense)(x)((p, p, p)))
      assertEquals(dense.loop(2).loop(2).lines, dense.loop(4).lines)
      assertEquals(dense.loop(3).lines, dense.shared(d => d >> d >> d).lines)
      val d = right(dense.loop(2).gradient(loss)(x, p, EmptyTuple)).partials
      val (d1, d2) = right((dense >> dense).gradient(loss)(x, (p, p), EmptyTuple)).partials
      assertSum(d.W.value, d1.W.value, d2.W.value)
    }
  }

  property("stack repeats a layer with its own parameters each time") {
    forAll(square) { case (x, _, p, q) =>
      val net: Layer[(x: 1), (h: 1), ((W: 2, b: 1), (W: 2, b: 1), (W: 2, b: 1)), ((k: Int), (k: Int), (k: Int))] = dense.stack[3]
      val apart = dense >> dense >> dense
      assertEquals(net.lines, apart.lines)
      assertEquals(net(x)((p, q, p)), apart(x)((p, q, p)))
      assertEquals(net.gradient(loss)(x, (p, q, p), EmptyTuple).map(_.partials), apart.gradient(loss)(x, (p, q, p), EmptyTuple).map(_.partials))
      assertEquals(dense.stack[1](x)(p), dense(x)(p))
    }
  }

  test("only a layer whose output fits its input can be repeated") {
    assert(typeCheckErrors("loss.loop(2)").exists(_.message.contains("don't fit together")))
    assert(typeCheckErrors("loss.stack[2]").exists(_.message.contains("don't fit together")))
    intercept[IllegalArgumentException](dense.loop(0))
  }

  property("a recurrent network over three inputs") {
    val recurrent = Gen.zip(size, size).flatMap((n, m) => Gen.zip(vector(n), vector(m), vector(m), vector(m), matrix(n, n), matrix(n, m)))
    forAll(recurrent) { case (h, x1, x2, x3, w, u) =>
      val p = (W = w, U = u)
      val x = Layer.id[(x: 1)]
      val rnn = cell.shared(c => (((c *** x) >> c) *** x) >> c)
      def step(h: Vec, x: Vec) = right(cell((h, x))(p))
      assertEquals(right(rnn((h, x1, x2, x3))(p)), step(step(step(h, x1), x2), x3))
    }
  }

  test("the recurrent network in docs/integration_design.md") {
    val cell = layer("n_ik = tanh(sum_j h_ij W_jk + sum_j x_ij U_jk)", inputs = ("h", "x"))
    val rnn = cell.shared(c => (c *** Layer.id[(x: 2)]) >> c)
    val h0 = mat(Seq(0.0, 0.0))
    val (x1, x2) = (mat(Seq(1.0)), mat(Seq(2.0)))
    val weights = (W = mat(Seq(0.1, 0.2), Seq(0.3, 0.4)), U = mat(Seq(0.5, 0.6)))
    val state = rnn((h0, x1, x2))(weights)
    assertEquals(state, cell((h0, x1))(weights).flatMap(h => cell((h, x2))(weights)))
  }

  // ── trace ─────────────────────────────────────────────────────────────────

  property("trace gives the output of every layer") {
    forAll(square) { case (x, _, p, q) =>
      val squares = layer("s_k = sum_j W_kj x_j\nh_k = s_k * s_k + b_k", input = "x")
      val List(first, second, third) = right((dense >> squares >> dense).trace(x)((p, q, p))): @unchecked
      val a = right(dense(x)(p))
      val b = right(squares(a)(q))
      assertEquals(first.output, a.value)
      assertEquals(second.output, b.value)
      assertEquals(third.output, right(dense(b)(p)).value)
      assertEquals(second.lines.map(_._1.name), List(Some("s"), Some("h")))
      assertEquals(second.params, List("W" -> q.W.value, "b" -> q.b.value))
      assertEquals(List(first, second, third).map(_.number), List(1, 2, 3))
    }
  }

  test("trace of shared layers, of none, and of sizes that don't fit") {
    val p = (W = mat(Seq(1.0)), b = vec(0.5))
    val traced = right(dense.loop(2).trace(vec(1.0))(p))
    assertEquals(traced.map(_.params.toMap.apply("b")), List(vec(0.5).value, vec(0.5).value))
    assertEquals(Layer.id[(x: 1)].trace(vec(1.0))(EmptyTuple), Right(Nil))
    assertEquals(dense.trace(vec(1.0, 2.0))(p), dense(vec(1.0, 2.0))(p).map(_ => Nil))
  }

  // ── Diagrams ──────────────────────────────────────────────────────────────

  test("a diagram says which layers share parameters") {
    val text = dense.shared(d => (d *** d) >> add).mermaid
    assert(text.contains("<b>Layer 1</b><br/>"), text)
    assert(text.contains("<b>Layer 2</b> (parameters of layer 1)<br/>"), text)
    assert(text.contains("<b>Layer 3</b><br/>"), text)
  }

  test("a diagram of wires") {
    assertEquals(
      Layer.id[(x: 1, y: 1)].mermaid,
      """flowchart TD
        |  input1(["x"])
        |  input2(["y"])
        |  classDef output stroke-width:4px
        |  class input1,input2 output""".stripMargin
    )
    val skip = (dense &&& Layer.id[(x: 1)]).mermaid
    assert(skip.contains("class layer1,input1 output"), skip)
  }
end WiringSuite
