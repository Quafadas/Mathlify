package mathlify

class MermaidSuite extends munit.FunSuite:

  private val dense = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
  private val same = layer("y_i = x_i", input = "x")
  private val add = layer("z_i = a_i + b_i", inputs = ("a", "b"))

  test("one layer") {
    assertEquals(
      dense.mermaid,
      """flowchart TD
        |  input1(["x_j"])
        |  layer1["<b>Layer 1</b><br/>h_k = tanh(sum_j W_kj x_j + b_k)"]
        |  input1 --> layer1
        |  classDef output stroke-width:4px
        |  class layer1 output""".stripMargin
    )
  }

  test("branches that are joined") {
    val sumMatrix = layer("s = sum_(ij) x_ij", "x")
    val sumDim = layer("s_j = sum_i x_ij", "x")
    val sumVector = layer("s = sum_j x_j", "x")
    val difference = layer("d = a - b", ("a", "b"))
    assertEquals(
      ((sumMatrix &&& (sumDim >> sumVector)) >> difference).mermaid,
      """flowchart TD
        |  input1(["x_ij"])
        |  layer1["<b>Layer 1</b><br/>s = sum_(ij) x_ij"]
        |  layer2["<b>Layer 2</b><br/>s_j = sum_i x_ij"]
        |  layer3["<b>Layer 3</b><br/>s = sum_j x_j"]
        |  layer4["<b>Layer 4</b><br/>d = a - b"]
        |  input1 --> layer1
        |  input1 --> layer2
        |  layer2 -->|"x"| layer3
        |  layer1 -->|"a"| layer4
        |  layer3 -->|"b"| layer4
        |  classDef output stroke-width:4px
        |  class layer4 output""".stripMargin
    )
  }

  test("the arrows show which branch is which") {
    val swapped = layer("z_i = a_i - b_i", inputs = ("b", "a"))
    val text = ((dense &&& same) >> swapped).mermaid
    assert(text.contains("""layer1 -->|"b"| layer3"""), text)
    assert(text.contains("""layer2 -->|"a"| layer3"""), text)
  }

  test("an arrow has no name if the layer calls its only input what it is already called") {
    val next = layer("g_k = h_k^2", input = "h")
    assert((dense >> next).mermaid.contains("  layer1 --> layer2"))
    assert((dense >> dense).mermaid.contains("""  layer1 -->|"x"| layer2"""))
    // The names of the whole network's inputs are those of its first layer
    val other = layer("g_i = 2 v_i", input = "v")
    assert((same &&& other).mermaid.contains("""  input1 -->|"v"| layer2"""))
  }

  test("several inputs, outputs and lines") {
    val block = layer("h_k = a_k * b_k\ng_k = h_k + c", inputs = ("a", "b"))
    val text = (block &&& add).mermaid
    assert(text.contains("""input1(["a_k"])"""), text)
    assert(text.contains("""input2(["b_k"])"""), text)
    assert(text.contains("""layer1["<b>Layer 1</b><br/>h_k = a_k b_k<br/>g_k = h_k + c"]"""), text)
    assert(text.contains("""input2 -->|"b"| layer2"""), text)
    assert(text.contains("class layer1,layer2 output"), text)
  }

  test("side by side") {
    val other = layer("g_i = 2 v_i", input = "v")
    val text = ((dense *** other) >> add).mermaid
    assert(text.contains("""  input1(["x_j"])"""), text)
    assert(text.contains("""  input2(["v_i"])"""), text)
    assert(text.contains("  input1 --> layer1\n  input2 --> layer2\n"), text)
  }

  test("a layer after a branch point is drawn once") {
    val text = (dense >> (dense &&& same) >> add).mermaid
    assertEquals(text.linesIterator.count(_.startsWith("  layer1 -->")), 2)
    assertEquals(text.linesIterator.count(_.contains("[\"")), 5)
  }

  test("formulas as maths") {
    val block = layer("h_k = tanh(sum_j W_kj x_j)\ng_k = h_k/2", input = "x")
    val box = """$$h_{k} = \tanh\left(\sum_{j} W_{k j} x_{j}\right)$$<br/>$$g_{k} = \frac{h_{k}}{2}$$"""
    assertEquals(
      ((block &&& block) >> add).mermaidMaths.linesIterator.slice(1, 9).toList,
      List(
        """  input1(["$$x_{j}$$"])""",
        s"""  layer1["<b>Layer 1</b><br/>$box"]""",
        s"""  layer2["<b>Layer 2</b><br/>$box"]""",
        """  layer3["<b>Layer 3</b><br/>$$z_{i} = a_{i} + b_{i}$$"]""",
        "  input1 --> layer1",
        "  input1 --> layer2",
        """  layer1 -->|"$$a$$"| layer3""",
        """  layer2 -->|"$$b$$"| layer3"""
      )
    )
  }
end MermaidSuite
