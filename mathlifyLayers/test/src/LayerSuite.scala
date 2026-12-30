package mathlify

import Ranked.{mat, num, vec}
import vecxt.all.NDArray

class LayerSuite extends munit.FunSuite:

  private val dense = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
  private val output = layer("p = sum_k v_k x_k + c", input = "x")
  private val squared = layer("L = (p - y)^2", input = "p")
  private val net = dense >> dense >> output

  private val x = vec(1.0, 2.0)
  private val first = (W = mat(Seq(1.0, -1.0), Seq(0.5, 0.5), Seq(0.0, 1.0)), b = vec(0.0, 0.0, 0.2)) // 2 to 3
  private val second = (W = mat(Seq(1.0, 1.0, 1.0), Seq(0.5, 0.0, 0.5)), b = vec(0.0, 0.1)) // 3 to 2
  private val third = (v = vec(1.0, 2.0), c = num(0.5))

  private val written = Line
    .parse("""h1_k = tanh(sum_j W1_kj x_j + b1_k)
             |h2_k = tanh(sum_j W2_kj h1_j + b2_k)
             |p3 = sum_k v3_k h2_k + c3""".stripMargin)
    .fold(fail(_), identity)

  private val env: Map[String, Tensor[Double]] = Map(
    "x" -> x.value,
    "W1" -> first.W.value,
    "b1" -> first.b.value,
    "W2" -> second.W.value,
    "b2" -> second.b.value,
    "v3" -> third.v.value,
    "c3" -> third.c.value
  )

  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)

  private def number(t: Ranked[Tensor[Double], 0]): Double = t.value(Vector.empty)

  test("chained layers are the same as numbered lines") {
    assertEquals(net.lines, written)
    val p: Ranked[Tensor[Double], 0] = right(net(x)((first, second, third)))
    assertEquals(p.value, right(TensorBackend.evalLines(written, env)).last)
  }

  test("one layer takes its parameters without another tuple") {
    val h: Ranked[Tensor[Double], 1] = right(dense(x)(first))
    assertEquals(h.value.shape, List(3))
    assertEquals(dense.lines, right(Line.parse("h_k = tanh(sum_j W_kj x_j + b_k)")))
  }

  test("a layer without parameters or free sizes takes no tuple") {
    val linear = layer("h_k = sum_j W_kj x_j", input = "x")
    val relu = layer("a_k = max(x_k, 0)", input = "x")
    val total = layer("s = sum_k x_k", input = "x")
    val net = linear >> relu >> linear >> total
    val w = (W = mat(Seq(1.0, -1.0), Seq(1.0, 1.0)))
    assertEquals(number(right(net(x)((w, w)))), 0.0) // (-1, 3), then (0, 3), then (-3, 3), whose sum is 0
    assertEquals(number(right(total(x)(EmptyTuple))), 3.0)
    val params = right(net.random(x)((k = 5), (k = 4)))
    assertEquals((params(0).W.value.shape, params(1).W.value.shape), (List(5, 2), List(4, 5)))
  }

  test("a layer with several lines") {
    val block = layer(
      """h_k = tanh(sum_j W_kj x_j)
         y_i = x_i + sum_k V_ik h_k""",
      input = "x"
    )
    val params = right((block >> block).random(x)((k = 3), (k = 4)))
    assertEquals((params(0).W.value.shape, params(0).V.value.shape), (List(3, 2), List(2, 3)))
    assertEquals((params(1).W.value.shape, params(1).V.value.shape), (List(4, 2), List(2, 4)))
    assertEquals(right((block >> block)(x)(params)).value.shape, List(2))
  }

  test("names with a number don't clash with the numbers of layers") {
    val a = layer("y_k = x2_k + sum_j x_j", input = "x2") // the parameters are x
    val b = layer("y1_k = x_k + sum_j x1_j + sum_m y_m", input = "x") // and x1 and y
    val net = a >> b >> b
    assertEquals(net.lines.flatMap(_.name).distinct.size, 3)
    assertEquals(Line.freeVars(net.lines).size, 6)
    val q = (x = vec(10.0))
    val p = (x1 = vec(100.0), y = vec(1000.0))
    assertEquals(right(net(vec(1.0))((q, p, p))).value, Tensor.vector(2211.0): Tensor[Double])
  }

  test("an output without a name") {
    val product = layer("sum_j A_ij * B_jk", "A")
    val typed: Layer[(A: 2), (out: 2), Tuple1[(B: 2)], Tuple1[(k: Int)]] = product
    val (a, b) = (mat(Seq(1.0, 2.0), Seq(3.0, 4.0)), mat(Seq(5.0, 6.0, 7.0), Seq(8.0, 9.0, 10.0)))
    assertEquals(right(typed(a)((B = b))).value, mat(Seq(21.0, 24.0, 27.0), Seq(47.0, 54.0, 61.0)).value)
    assertEquals((product >> product).lines.flatMap(_.name), List("out1", "out2"))
    // In the order in which the formula mentions the indices
    assertEquals(right(layer("sum_j B_jk * A_ij", "A")(a)((B = b))).value.shape, List(3, 2))
  }

  test("several inputs") {
    val product = layer("C_ik = sum_j A_ij * B_jk", inputs = ("A", "B"))
    val typed: Layer[(A: 2, B: 2), (C: 2), EmptyTuple, EmptyTuple] = product
    val (a, b) = (mat(Seq(1.0, 2.0), Seq(3.0, 4.0)), mat(Seq(5.0), Seq(6.0)))
    val c: Ranked[Tensor[Double], 2] = right(typed((A = a, B = b))(EmptyTuple))
    assertEquals(c.value, mat(Seq(17.0), Seq(39.0)).value)
    assertEquals(product((A = a, B = mat(Seq(5.0, 6.0))))(EmptyTuple), Left("Layer 1: B has 1 row, but A has 2 columns"))
    assert(compileErrors("product((A = a))(EmptyTuple)").contains("Found"))
    assert(compileErrors("product((B = b, A = a))(EmptyTuple)").contains("Found"))
    assert(compileErrors("product((A = a, B = vec(1.0)))(EmptyTuple)").contains("Found"))
  }

  test("several inputs can be stored, and made by a function") {
    type Inputs = Ranked[Tensor[Double], (a: 1, b: 1)]
    val add = layer("z_i = a_i + b_i + c_i", inputs = ("a", "b"))
    val total = layer("L = sum_i z_i", input = "z")
    val in: Inputs = (a = vec(1.0), b = vec(2.0))
    val c = (c = vec(3.0))
    assertEquals(right(add(in)(c)), vec(6.0))
    assertEquals(List(in).map(add(_)(c)), List(Right(vec(6.0))))
    assertEquals(right(add.random(in)(EmptyTuple)).c.value.shape, List(1))
    assertEquals(right(add.gradient(total)(in, c, EmptyTuple)).partials.c, vec(1.0))
    def call[I, O, P <: Tuple, S <: Tuple](net: Layer[I, O, P, S], params: Layer.Params[Tensor[Double], P])(make: () => Ranked[Tensor[Double], Layer.Rank[I]]) =
      net(make())(params)
    assertEquals(right(call(add, c)(() => (a = vec(1.0), b = vec(2.0)))), vec(6.0))
    assert(compileErrors("in.value").nonEmpty)
  }

  test("several inputs at the start of a chain, with parameters") {
    val joined = layer("h_k = tanh(sum_j W_kj x1_j + sum_m V_km y_m)", inputs = ("y", "x1"))
    val net = joined >> output
    val in = (y = vec(1.0, 2.0, 3.0), x1 = vec(0.5, -0.5))
    val params = right(net.random(in)((k = 4)))
    assertEquals((params(0).W.value.shape, params(0).V.value.shape, params(1).v.value.shape), (List(4, 2), List(4, 3), List(4)))
    val g = right(net.gradient(squared)(in, params, (y = num(1.0))))
    assertEquals(g.output.value, right(net(in)(params)).value)
    val lines = net.lines ++ right(Line.parse("L = (z - y)^2")).map(l => Line(l.name, Nil, renamed(l.expr, "z" -> net.lines.last.name.get, "y" -> "target")))
    val env = Map("y" -> in.y.value, "x1_0" -> in.x1.value, "W1" -> params(0).W.value, "V1" -> params(0).V.value, "v2" -> params(1).v.value, "c2" -> params(1).c.value)
    val expected = right(TensorReverseDiff.gradientLines(lines, env + ("target" -> Tensor.scalar(1.0))))
    assertEquals(g.loss.value, expected.value)
    assertEquals(g.partials(0).W.value, expected.partials("W1"))
    assertEquals(g.partials(1).v.value, expected.partials("v2"))
    val error = compileErrors("output >> joined")
    assert(error.contains("put brackets around the &&& before it: (f &&& g) >> h"), error)
  }

  test("the names of what goes in and out are in the type") {
    val typed: Layer[(x: 1), (p: 0), ((W: 2, b: 1), (W: 2, b: 1), (v: 1, c: 0)), ((k: Int), (k: Int))] = net
    def matrixMaker[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 1], P, S]) = net.lines.size
    assertEquals(matrixMaker(dense), 1)
    assert(compileErrors("matrixMaker(typed)").contains("Found"))
  }

  // ── Sizes ─────────────────────────────────────────────────────────────────

  test("sizes that don't fit are reported before anything is computed") {
    assertEquals(net(x)((first, first, third)), Left("Layer 2: W has 2 columns, but layer 1 makes 3 numbers\nLayer 3: v has 2 numbers, but layer 2 makes 3 numbers"))
    assertEquals(dense(vec(1.0))(first), Left("Layer 1: W has 2 columns, but the input has 1 number"))
    val shortB = (W = first.W, b = vec(1.0))
    assertEquals(dense(x)(shortB), Left("Layer 1: b has 1 number, but W has 3 rows"))
  }

  test("a size in doubt is not compared with later ones") {
    val shortB = (W = first.W, b = vec(1.0))
    assertEquals(net(x)((shortB, second, third)), Left("Layer 1: b has 1 number, but W has 3 rows"))
  }

  test("the data of the loss is checked too") {
    val loss = layer("L = sum_k (x_k - y_k)^2", input = "x")
    assertEquals(dense.gradient(loss)(x, first, (y = vec(1.0))), Left("Loss: y has 1 number, but layer 1 makes 3 numbers"))
  }

  test("random parameters fit together") {
    val params = right(net.random(x)((k = 3), (k = 4)))
    val (p1, p2, p3) = params
    assertEquals((p1.W.value.shape, p1.b.value.shape), (List(3, 2), List(3)))
    assertEquals((p2.W.value.shape, p2.b.value.shape), (List(4, 3), List(4)))
    assertEquals((p3.v.value.shape, p3.c.value.shape), (List(4), Nil))
    assert(net(x)(params).isRight)
    assertEquals(right(net.random(x)((k = 3), (k = 4))), params)
    assertNotEquals(right(net.random(x, seed = 2)((k = 3), (k = 4))), params)
    assertEquals(net.random(x)((k = 0), (k = -1)), Left("Layer 1: k should be at least 1, not 0\nLayer 2: k should be at least 1, not -1"))
  }

  test("an input that contradicts itself") {
    val trace = layer("t = sum_i x_ii w_i", input = "x")
    val message = Left("Layer 1: the input has 2 columns, but the input has 1 row")
    assertEquals(trace.random(mat(Seq(1.0, 2.0)))(EmptyTuple), message)
    assertEquals(trace(mat(Seq(1.0, 2.0)))((w = vec(1.0))), message)
    val outer = layer("X_ij = x_i a_j", input = "x")
    val chained = Left("Layer 2: layer 1 makes 3 columns, but layer 1 makes 2 rows")
    assertEquals((outer >> trace).random(x)((j = 3)), chained)
    assertEquals((outer >> trace)(x)(((a = vec(1.0, 1.0, 1.0)), (w = vec(1.0, 1.0)))), chained)
  }

  test("arrays from elsewhere") {
    val t: Tensor[Double] = Tensor.vector(1.0, 2.0)
    assertEquals(Ranked[1](t).map(_.value), Right(t))
    assertEquals(Ranked[2](t).map(_.value), Left("Expected 2 axes, but the array has 1"))
  }

  // ── Gradients ─────────────────────────────────────────────────────────────

  test("the gradient is arranged like the parameters") {
    val g = right(net.gradient(squared)(x, (first, second, third), (y = num(1.0))))
    val expected =
      right(TensorReverseDiff.gradientLines(written ++ right(Line.parse("L = (z - y)^2")).map(l => Line(l.name, Nil, rename(l.expr))), env + ("y" -> Tensor.scalar(1.0))))
    assertEquals(g.loss.value, expected.value)
    assertEquals(g.output.value, right(net(x)((first, second, third))).value)
    val (d1, d2, d3) = g.partials
    val partials = Map("W1" -> d1.W.value, "b1" -> d1.b.value, "W2" -> d2.W.value, "b2" -> d2.b.value, "v3" -> d3.v.value, "c3" -> d3.c.value)
    assertEquals(partials, expected.partials -- List("x", "y"))
  }

  private def rename(e: Core): Core = renamed(e, "z" -> "p3")

  private def renamed(e: Core, names: (String, String)*): Core = e match
    case Core.Var(name)        => Core.Var(names.toMap.getOrElse(name, name))
    case Core.Unary(op, a)     => Core.Unary(op, renamed(a, names*))
    case Core.Binary(op, l, r) => Core.Binary(op, renamed(l, names*), renamed(r, names*))
    case other                 => other

  test("training on many rows, on either backend") {
    import VecxtBackend.given
    val hidden = layer("h_ik = tanh(sum_j W_kj x_ij + b_k)", input = "x")
    val out = layer("p_i = sum_k v_k h_ik + c", input = "h")
    val loss = layer("L = sum_i (p_i - y_i)^2", input = "p")
    val xor = hidden >> out

    def train[In, T](x: In, y: In)(read: In => Double)(using TensorBackend[In, T]): (Double, Double) =
      val (rows, answers) = (right(Ranked[2](x)), (y = right(Ranked[1](y))))
      val start = right(xor.random(rows, seed = 3)((k = 4)))
      val end = (1 to 1000).foldLeft(start) { (p, _) =>
        val g = right(xor.gradient(loss)(rows, p, answers))
        right(g.descend(p, 0.05))
      }
      val losses = List(start, end).map(p => read(right(xor.gradient(loss)(rows, p, answers)).loss.value))
      (losses(0), losses(1))
    end train

    val (before, after) = train[Tensor[Double], ReferenceBackend.Named[Double]](
      Tensor.matrix(Seq(0.0, 0.0), Seq(0.0, 1.0), Seq(1.0, 0.0), Seq(1.0, 1.0)),
      Tensor.vector(0.0, 1.0, 1.0, 0.0)
    )(_(Vector.empty))
    val (before2, after2) = train[NDArray[Double], VecxtBackend.Named](
      VecxtBackend.fromElements(List(4, 2), Vector(0, 0, 0, 1, 1, 0, 1, 1)),
      VecxtBackend.fromElements(List(4), Vector(0, 1, 1, 0))
    )(_.data(0))
    assertEqualsDouble(before, before2, 1e-12)
    assert(before > 0.5, before)
    assert(after < 0.01, after)
    assert(after2 < 0.01, after2)
  }

  test("the example in integration_design.md") {
    val hidden = layer("h_ik = tanh(sum_j W_kj x_ij + b_k)", input = "x")
    val output = layer("p_i = sum_k v_k x_ik + c", input = "x")
    val loss = layer("L = sum_i (p_i - y_i)^2", input = "p")
    val net = hidden >> hidden >> output

    val x = mat(Seq(0.0, 0.0), Seq(0.0, 1.0), Seq(1.0, 0.0), Seq(1.0, 1.0))
    val y = vec(0.0, 1.0, 1.0, 0.0)

    val trained = (1 to 1000).foldLeft(net.random(x)((k = 4), (k = 3))) { (params, _) =>
      for
        p <- params
        g <- net.gradient(loss)(x, p, (y = y))
        next <- g.descend(p, 0.05)
      yield next
    }
    val answers = trained.flatMap(net(x)(_))
    right(answers).value match
      case Tensor.Dense(List(4), values) => values.zip(List(0.0, 1.0, 1.0, 0.0)).foreach((p, y) => assertEqualsDouble(p, y, 0.05))
      case other                         => fail(other.toString)
    end match
  }

  test("the examples of &&& and *** in integration_design.md") {
    val hidden = layer("h_ik = tanh(sum_j W_kj x_ij + b_k)", input = "x")
    val output = layer("p_i = sum_k v_k x_ik + c", input = "x")
    val same = layer("y_ik = x_ik", input = "x")
    val add = layer("z_ik = a_ik + b_ik", inputs = ("a", "b"))
    val residual = (hidden &&& same) >> add
    val deeper = hidden >> residual >> output

    val x = mat(Seq(0.0, 0.0), Seq(0.0, 1.0), Seq(1.0, 0.0), Seq(1.0, 1.0))
    val params = right(deeper.random(x)((k = 4), (k = 4)))
    val (first, second, last) = params
    val h = right(hidden(x)(first))
    val z = right(add((a = right(hidden(h)(second)), b = h))(EmptyTuple))
    assertEquals(right(deeper(x)(params)), right(output(z)(last)))

    val both = right((hidden &&& same)(x)(first))
    assertEquals((both.h, both.y), (h, x))
    assert(deeper.random(x)((k = 4), (k = 3)).isLeft)

    val x2 = mat(Seq(1.0), Seq(2.0), Seq(3.0), Seq(4.0))
    val joined = (hidden *** hidden) >> add
    val sum = joined.random((x, x2))((k = 4), (k = 4)).flatMap(joined((x, x2))(_))
    assertEquals(right(sum).value.shape, List(4, 4))
  }

  // ── The compiler ──────────────────────────────────────────────────────────

  test("mistakes in the formula don't compile") {
    assert(compileErrors("""layer("h_k = tanh(W_kj x_j)", input = "x")""").contains("j is only on the right. Either sum over it, or add it to the left: h_kj"))
    assert(compileErrors("""layer("h_k = tanh(x_k", input = "x")""").contains("There is no closing bracket"))
    assert(compileErrors("""layer("h_k = tanh(x_k)", input = "y")""").contains("The input y is not used in the formula"))
    assert(compileErrors("""layer("h = tanh(x)\ntanh(h)", input = "x")""").contains("The last of several lines needs a name for the output"))
    assert(compileErrors("""layer("x_k y_k", inputs = ("x", "z"))""").contains("The input z is not used in the formula"))
    assert(compileErrors("""layer("x_k y_k", inputs = ("x", "x"))""").contains("The input x is there twice"))
    assert(compileErrors("""layer("x_k y_k", inputs = EmptyTuple)""").contains("The names of the inputs have to be written out here"))
    assert(compileErrors("""val y = "a" * 2; layer("x_k y_k", inputs = ("x", y))""").contains("The name of an input has to be written out here"))
    assert(compileErrors("""layer("h_k = x_k + b_k\ng = sum_k h_k b", input = "x")""").contains("b has 1 index in one line and 0 indices in another"))
    assert(compileErrors("""layer("s_i = sum_j x_i", input = "x")""").contains("The size of index j is not known"))
    assert(compileErrors("""layer("h_k = sum_i W_ki x_i\ng_k = sum_j V_kj h_j", input = "x")""").contains("Index k is used for two sizes"))
    assert(compileErrors("""val text = "a" * 2; layer(text, input = "x")""").contains("The formula has to be written out here"))
  }

  test("layers and parameters that don't match don't compile") {
    val order = compileErrors("output >> dense")
    assert(order.contains("The first one makes (p : (0 : Int)), and the next one takes (x : (1 : Int))"), order)
    assert(compileErrors("dense(x)((W = first.W))").contains("Found"))
    assert(compileErrors("dense(x)((W = x, b = x))").contains("Found"))
    assert(compileErrors("dense(num(1.0))(first)").contains("Found"))
    assert(compileErrors("net(x)((first, third, second))").contains("Found"))
    assert(compileErrors("net.random(x)((k = 3))").contains("Found"))
    assert(compileErrors("dense.gradient(dense)(x, first, first)").contains("Found"))
    assertEquals(compileErrors("net(x)((first, second, third))"), "")
  }
end LayerSuite
