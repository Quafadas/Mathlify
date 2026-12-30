package mathlify

import Ranked.{mat, num, vec}

/** Layers with names, instead of "layer 2". */
class NamedSuite extends munit.FunSuite:

  private val scores = layer("l_k = sum_i d_i w_ik", "d")
  private val softmax = layer("p_i = e^(z_i) / (sum_k e^(z_k))", "z")
  private val dense = layer("h_k = tanh(sum_j W_kj x_j)", "x")
  private val namedScores = layer("l_k = sum_i d_i w_ik", "d", name = "scores")
  private val namedSoftmax = layer("p_i = e^(z_i) / (sum_k e^(z_k))", input = "z", name = "softmax")
  private val namedDense = layer("h_k = tanh(sum_j W_kj x_j)", "x", "dense")
  private val d = vec(1.0, 2.0)

  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)

  /** The titles of the boxes. */
  private def titles(net: Layer[?, ?, ?, ?]): List[String] = "<b>.*?<br/>".r.findAllIn(net.mermaid).map(_.stripSuffix("<br/>")).toList

  test("a diagram has the names, and numbers for the others") {
    val net = scores >> namedSoftmax
    assertEquals(titles(net), List("<b>Layer 1</b>", "<b>softmax</b>"))
    // Only the title is different
    assertEquals(net.mermaid.replace("<b>softmax</b>", "<b>Layer 2</b>"), (scores >> softmax).mermaid)
    assert(net.mermaidMaths.contains("<b>softmax</b><br/>$$"), net.mermaidMaths)
  }

  test("a name changes no result, line or type") {
    val named: Layer[(d: 1), (l: 1), Tuple1[(w: 2)], Tuple1[(k: Int)]] = namedScores
    val w = (w = mat(Seq(1.0, 0.0), Seq(0.5, 2.0)))
    assertEquals(named(d)(w), scores(d)(w))
    assertEquals((named >> softmax).lines, (scores >> softmax).lines)
    assertEquals(right(named.random(d)((k = 3))).w, right(scores.random(d)((k = 3))).w)
  }

  test("messages about sizes") {
    val net = namedScores >> layer("h_k = tanh(sum_j W_kj x_j)", "x", name = "Hidden layer")
    val w = (w = mat(Seq(1.0, 0.0), Seq(0.5, 2.0)))
    assertEquals(net(d)((w, (W = mat(Seq(1.0, 2.0, 3.0))))), Left("Hidden layer: W has 3 columns, but scores makes 2 numbers"))
    assertEquals(net.random(d)((k = 1), (k = 0)).left.map(_.toString), Left("Hidden layer: k should be at least 1, not 0"))
  }

  test("a loss with a name, and without") {
    val loss = layer("L = sum_i (p_i - y_i)^2", "p")
    val squares = layer("L = sum_i (p_i - y_i)^2", "p", name = "squares")
    val w = (w = mat(Seq(1.0, 0.0), Seq(0.5, 2.0)))
    def message(result: Either[String, Any]) = result.left.map(_.takeWhile(_ != ':'))
    assertEquals(message(scores.gradient(loss)(d, w, (y = vec(1.0)))), Left("Loss"))
    assertEquals(message(scores.gradient(squares)(d, w, (y = vec(1.0)))), Left("squares"))
  }

  test("the same name several times") {
    assertEquals(titles(namedDense.stack[2] >> namedSoftmax), List("<b>dense 1</b>", "<b>dense 2</b>", "<b>softmax</b>"))
    assertEquals(titles(namedDense.loop(2)), List("<b>dense 1</b>", "<b>dense 2</b> (parameters of dense 1)"))
  }

  test("trace") {
    val traced = right((scores >> namedSoftmax).trace(d)((w = mat(Seq(1.0, 0.0), Seq(0.5, 2.0)))))
    assertEquals(traced.map(t => (t.number, t.name)), List((1, "layer 1"), (2, "softmax")))
  }

  test("several inputs, and names that are only known when the program runs") {
    val blocks = List(1, 2).map(n => layer("z_i = a_i + b_i", inputs = ("a", "b"), name = s"block $n"))
    assertEquals(blocks.flatMap(titles), List("<b>block 1</b>", "<b>block 2</b>"))
    assertEquals(titles(layer("y_i = x_i", "x", name = "a < \"b\"")), List("<b>a #lt; #quot;b#quot;</b>"))
    intercept[IllegalArgumentException](layer("y_i = x_i", "x", name = " "))
  }
end NamedSuite
