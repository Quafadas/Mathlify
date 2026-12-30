package mathlify

import Ranked.{mat, num, vec}
import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed

/** What has to be true of `>>` and `&&&` for any layers, sizes and numbers. */
class LayerLawsSuite extends ScalaCheckSuite:

  override def scalaCheckInitialSeed: String = Seed(20260103L).toBase64

  private type Dense = Layer[(x: 1), (h: 1), Tuple1[(W: 2, b: 1)], Tuple1[(k: Int)]]
  private type Three = Layer[(x: 1), (h: 1), ((W: 2, b: 1), (W: 2, b: 1), (W: 2, b: 1)), ((k: Int), (k: Int), (k: Int))]
  private type Vec = Ranked[Tensor[Double], 1]
  private type Params = (W: Ranked[Tensor[Double], 2], b: Vec)

  private val same = layer("y_i = x_i", input = "x")
  private val add = layer("z_i = a_i + b_i", inputs = ("a", "b"))
  private val loss = layer("L = sum_i (p_i - 1)^2", input = "p")

  private val dense: Gen[Dense] = Gen.oneOf[Dense](
    layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x"),
    layer("h_k = max(sum_j W_kj x_j + b_k, 0)", input = "x"),
    layer("h_k = sum_j W_kj x_j - b_k", input = "x"),
    layer("s_k = sum_j W_kj x_j\nh_k = s_k * s_k + b_k", input = "x")
  )

  private val size = Gen.choose(1, 4)
  private def numbers(n: Int): Gen[List[Double]] = Gen.listOfN(n, Gen.choose(-2.0, 2.0))
  private def vector(n: Int): Gen[Vec] = numbers(n).map(vec(_*))
  private def params(in: Int, out: Int): Gen[Params] =
    for
      w <- Gen.listOfN(out, numbers(in))
      b <- vector(out)
    yield (W = mat(w*), b = b)

  /** Layers from size a to b to c to d. */
  private case class Chain(f: Dense, g: Dense, h: Dense, x: Vec, p: Params, q: Params, r: Params)
  private val chain: Gen[Chain] =
    for
      (f, g, h) <- Gen.zip(dense, dense, dense)
      (a, b, c, d) <- Gen.zip(size, size, size, size)
      x <- vector(a)
      (p, q, r) <- Gen.zip(params(a, b), params(b, c), params(c, d))
    yield Chain(f, g, h, x, p, q, r)

  /** The same, but the sizes of neighbours are usually different. */
  private val anySizes: Gen[Chain] =
    for
      fits <- chain
      (p, q, r) <- Gen.zip(anyParams, anyParams, anyParams)
    yield fits.copy(p = p, q = q, r = r)
  private def anyParams: Gen[Params] = Gen.zip(size, size).flatMap(params(_, _))

  /** Layers that all take the same input, from size a to b. */
  private val fan: Gen[Chain] =
    for
      (f, g, h) <- Gen.zip(dense, dense, dense)
      (a, b) <- Gen.zip(size, size)
      x <- vector(a)
      (p, q, r) <- Gen.zip(params(a, b), params(a, b), params(a, b))
    yield Chain(f, g, h, x, p, q, r)

  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)

  private def elements(t: Tensor[Double]): List[Double] = t match
    case Tensor.Dense(_, values) => values.toList
    case other                   => fail(other.toString)

  private def assertClose(a: Tensor[Double], b: Tensor[Double])(using munit.Location): Unit =
    assertEquals(a.shape, b.shape)
    elements(a).zip(elements(b)).foreach((x, y) => assertEqualsDouble(x, y, 1e-9 * (1 + x.abs)))
  end assertClose

  // ── >> ────────────────────────────────────────────────────────────────────

  property(">> is associative, and so are its types, gradients and messages") {
    forAll(Gen.oneOf(chain, anySizes)) { case Chain(f, g, h, x, p, q, r) =>
      val left: Three = (f >> g) >> h
      val right: Three = f >> (g >> h)
      assertEquals(left.lines, right.lines)
      assertEquals(left(x)((p, q, r)), right(x)((p, q, r)))
      val (d1, d2) = (left.gradient(loss)(x, (p, q, r), EmptyTuple), right.gradient(loss)(x, (p, q, r), EmptyTuple))
      assertEquals(d1.map(_.partials), d2.map(_.partials))
    }
  }

  property("a layer that changes nothing is the identity of >>") {
    forAll(chain) { case Chain(f, _, _, x, p, _, _) =>
      val expected = right(f(x)(p))
      assertEquals(right((same >> f)(x)(p)), expected)
      assertEquals(right((f >> same)(x)(p)), expected)
      val slopes = right(f.gradient(loss)(x, p, EmptyTuple)).partials
      assertEquals(right((same >> f).gradient(loss)(x, p, EmptyTuple)).partials, slopes)
      assertEquals(right((f >> same).gradient(loss)(x, p, EmptyTuple)).partials, slopes)
    }
  }

  property(">> is one layer after the other") {
    forAll(chain) { case Chain(f, g, _, x, p, q, _) =>
      assertEquals(right((f >> g)(x)((p, q))), right(g(right(f(x)(p)))(q)))
    }
  }

  // ── &&& ───────────────────────────────────────────────────────────────────

  property("&&& gives what each layer makes of the input") {
    forAll(fan) { case Chain(f, g, _, x, p, q, _) =>
      val (a, b) = right((f &&& g)(x)((p, q)))
      assertEquals((a, b), (right(f(x)(p)), right(g(x)(q))))
    }
  }

  property("&&& is associative") {
    forAll(Gen.oneOf(fan, anySizes)) { case Chain(f, g, h, x, p, q, r) =>
      val (left, right) = ((f &&& g) &&& h, f &&& (g &&& h))
      assertEquals(left.lines, right.lines)
      assertEquals(left(x)((p, q, r)).map(_.toTuple), right(x)((p, q, r)).map(_.toTuple))
    }
  }

  property("a layer before &&& is the same as one with equal parameters in each branch, whose gradients add up") {
    forAll(chain, dense) { case (Chain(f, g, _, x, p, q, _), h) =>
      val shared = (f >> (g &&& h)) >> add
      val apart = ((f >> g) &&& (f >> h)) >> add
      assertEquals(right(shared(x)((p, q, q))), right(apart(x)((p, q, p, q))))
      val (d, _, _) = right(shared.gradient(loss)(x, (p, q, q), EmptyTuple)).partials
      val (d1, _, d2, _) = right(apart.gradient(loss)(x, (p, q, p, q), EmptyTuple)).partials
      val sum = layer("s_ij = a_ij + b_ij", inputs = ("a", "b"))
      assertClose(d.W.value, right(sum((a = d1.W, b = d2.W))(EmptyTuple)).value)
      assertClose(d.b.value, right(add((a = d1.b, b = d2.b))(EmptyTuple)).value)
    }
  }

  // ── *** ───────────────────────────────────────────────────────────────────

  property("*** gives what each layer makes of its own input") {
    forAll(anySizes) { case Chain(f, g, _, _, p, q, _) =>
      forAll(vector(p.W.value.shape(1)), vector(q.W.value.shape(1))) { (x, y) =>
        val (a, b) = right((f *** g)((x, y))((p, q)))
        assertEquals((a, b), (right(f(x)(p)), right(g(y)(q))))
      }
    }
  }

  property("*** is associative") {
    forAll(anySizes) { case Chain(f, g, h, x, p, q, r) =>
      val (left, right) = ((f *** g) *** h, f *** (g *** h))
      assertEquals(left.lines, right.lines)
      assertEquals(left((x, x, x))((p, q, r)).map(_.toTuple), right((x, x, x))((p, q, r)).map(_.toTuple))
    }
  }

  property("chaining side by side is the same as putting chains side by side") {
    forAll(chain, chain) { case (Chain(f, g, _, x, p, q, _), Chain(f2, g2, _, x2, p2, q2, _)) =>
      val (a, b) = right(((f *** f2) >> (g *** g2))((x, x2))((p, p2, q, q2)))
      val (c, d) = right(((f >> g) *** (f2 >> g2))((x, x2))((p, q, p2, q2)))
      assertEquals((a, b), (c, d))
    }
  }

  property("&&& is *** after a layer that copies its input") {
    forAll(fan) { case Chain(f, g, _, x, p, q, _) =>
      val (a, b) = right(((same &&& same) >> (f *** g))(x)((p, q)))
      val (c, d) = right((f &&& g)(x)((p, q)))
      assertEquals((a, b), (c, d))
    }
  }

  property("a skip connection is the same as adding x in the formula") {
    val written = layer("h_k = x_k + tanh(sum_j W_kj x_j + b_k)", input = "x")
    val inner = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
    val residual = (same &&& inner) >> add
    forAll(size.flatMap(n => Gen.zip(vector(n), params(n, n), params(n, n)))) { (x, p, q) =>
      assertEquals(right((residual >> residual)(x)((p, q))), right((written >> written)(x)((p, q))))
      val (a1, a2) = right((residual >> residual).gradient(loss)(x, (p, q), EmptyTuple)).partials
      val (b1, b2) = right((written >> written).gradient(loss)(x, (p, q), EmptyTuple)).partials
      List(a1.W -> b1.W, a2.W -> b2.W).foreach((a, b) => assertClose(a.value, b.value))
      List(a1.b -> b1.b, a2.b -> b2.b).foreach((a, b) => assertClose(a.value, b.value))
    }
  }

  // ── Examples ──────────────────────────────────────────────────────────────

  private val mean = layer("m = sum_i w_i x_i", input = "x")
  private val scaled = layer("s_k = c v_k", input = "v")

  test("the outputs have names and types") {
    val both = mean &&& scaled
    val typed: Layer[(x: 1), (m: 0, s: 1), ((w: 1), (c: 0)), EmptyTuple] = both
    val out = right(typed(vec(1.0, 2.0))(((w = vec(3.0, 4.0)), (c = num(10.0)))))
    val m: Ranked[Tensor[Double], 0] = out.m
    assertEquals((m, out.s), (num(11.0), vec(10.0, 20.0)))
    assertEquals(both.lines, right(Line.parse("m1 = sum_i w1_i x_i\ns2_k = c2 x_k")))
  }

  test("random parameters fit every branch") {
    val dense = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
    val net = dense >> (dense &&& dense) >> add
    val params = right(net.random(vec(1.0, 2.0))((k = 3), (k = 4), (k = 4)))
    assertEquals((params(0).W.value.shape, params(1).W.value.shape, params(2).W.value.shape), (List(3, 2), List(4, 3), List(4, 3)))
    assertEquals(right(net(vec(1.0, 2.0))(params)).value.shape, List(4))
    val uneven = right((dense &&& dense).random(vec(1.0, 2.0))((k = 3), (k = 4)))
    assertEquals(((dense &&& dense) >> add)(vec(1.0, 2.0))(uneven), Left("Layer 3: layer 2 makes 4 numbers, but layer 1 makes 3 numbers"))
  }

  test("several inputs for both layers") {
    val product = layer("c = sum_i a_i b_i", inputs = ("a", "b"))
    val net = product &&& add
    val in = (a = vec(1.0, 2.0), b = vec(3.0, 4.0))
    val (c, z) = right(net(in)(EmptyTuple))
    assertEquals((c, z), (num(11.0), vec(4.0, 6.0)))
    assertEquals(net((a = vec(1.0), b = vec(3.0, 4.0)))(EmptyTuple).left.map(_.linesIterator.size), Left(2))
  }

  test("a loss of two outputs") {
    val net = mean &&& scaled
    val joint = layer("L = (p - y)^2 + sum_i q_i", inputs = ("p", "q"))
    val g = right(net.gradient(joint)(vec(1.0, 2.0), ((w = vec(3.0, 4.0)), (c = num(10.0))), (y = num(10.0))))
    assertEquals(g.loss, num(31.0))
    assertEquals(g.output.s, vec(10.0, 20.0))
    assertEquals((g.partials(0).w, g.partials(1).c), (vec(2.0, 4.0), num(3.0)))
  }

  test("*** has the inputs of both layers") {
    val both = mean *** scaled
    val typed: Layer[(x: 1, v: 1), (m: 0, s: 1), ((w: 1), (c: 0)), EmptyTuple] = both
    val params = ((w = vec(3.0, 4.0)), (c = num(10.0)))
    val out = right(typed((x = vec(1.0, 2.0), v = vec(1.0)))(params))
    assertEquals((out.m, out.s), (num(11.0), vec(10.0)))
    val (m, _) = right(typed((vec(1.0, 2.0), vec(1.0)))(params))
    assertEquals(m, num(11.0))
    assertEquals(both.lines, right(Line.parse("m1 = sum_i w1_i x_i\ns2_k = c2 v_k")))
    assert(compileErrors("typed((v = vec(1.0), x = vec(1.0)))(params)").contains("Found"))
    assert(compileErrors("typed((vec(1.0), num(1.0)))(params)").contains("Found"))
    assert(compileErrors("typed(vec(1.0))(params)").contains("Found"))
  }

  test("inputs with the same name") {
    val dense = layer("h_k = sum_j W_kj x_j", input = "x")
    val net = dense *** dense >> add // without brackets
    val (x, y) = (vec(1.0, 2.0), vec(1.0, 2.0, 3.0))
    val params = right(net.random((x, y))((k = 4), (k = 4)))
    assertEquals((params(0).W.value.shape, params(1).W.value.shape), (List(4, 2), List(4, 3)))
    assertEquals(right(net((x, y))(params)).value.shape, List(4))
    assertEquals(net((y, y))(params), Left("Layer 1: W has 2 columns, but input 1 has 3 numbers"))
    assertEquals(
      net.lines.take(2),
      right(Line.parse("h1_k = sum_j W1_kj a_j\nh2_k = sum_j W2_kj b_j")).zip(List("a" -> "x_1", "b" -> "x_2")).map { case (line, (from, to)) =>
        line.copy(expr = renamed(line.expr, from, to))
      }
    )
    val g = right(net.gradient(loss)((x, y), params, EmptyTuple))
    assertEquals(g.partials(1).W.value.shape, List(4, 3))
  }

  private def renamed(e: Core, from: String, to: String): Core = e match
    case Core.Indexed(`from`, axes) => Core.Indexed(to, axes)
    case Core.SumOver(axis, body)   => Core.SumOver(axis, renamed(body, from, to))
    case Core.Binary(op, l, r)      => Core.Binary(op, renamed(l, from, to), renamed(r, from, to))
    case _                          => e

  test("branches that don't fit don't compile") {
    val rows = layer("r_i = sum_j X_ij", input = "X")
    val inputs = compileErrors("mean &&& rows")
    assert(inputs.contains("These layers can't have the same input"), inputs)
    assert(compileErrors("(mean &&& scaled) >> add").contains("don't fit together"))
    assert(compileErrors("(scaled &&& scaled) >> mean").contains("don't fit together"))
    assertEquals(compileErrors("(scaled &&& scaled) >> add"), "")
    // This means scaled &&& (scaled >> add)
    val brackets = compileErrors("scaled &&& scaled >> add")
    assert(brackets.contains("put brackets around the &&& before it: (f &&& g) >> h"), brackets)
  }
end LayerLawsSuite
