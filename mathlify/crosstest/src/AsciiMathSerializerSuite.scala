package mathlify

class AsciiMathSerializerSuite extends munit.FunSuite:

  private def parse(text: String): Line = Line.parse(text).fold(m => fail(s"$text: $m"), _.head)

  /** Lines that are written exactly as they were read. */
  private val unchanged = List(
    "h_k = tanh(sum_j W_kj x_j + b_k)",
    "C_ik = sum_j A_ij B_jk",
    "s = sum_(ij) x_ij",
    "L = sum_i (p_i - y_i)^2",
    "a_k = max(x_k, 0)",
    "p_ic = e^(z_ic)/(sum_d e^(z_id))",
    "L = sum_i (log(sum_c e^(z_ic)) - sum_c y_ic z_ic)/n",
    "h1_k = tanh(sum_j W1_kj x_j + b1_k)",
    "z = a - (b - c) - (-d)",
    "z = -x^2 + 2 y",
    "z = a * (b + c) * 2",
    "z = (a + b) c",
    "z = a b/c",
    "z = (a b)/c",
    "z = (log(x))/n",
    "z = x_1 y",
    "z = x_text(max) + 0.00001",
    "z = pi r^2",
    "z_pj = x_pj",
    "z_(p, i) = x_(p, i)",
    "s = sum_(p, i) x_(p, i)",
    "z_α = β2 x_α",
    "s = sum_(α) x_α"
  )

  test("lines that need no changes") {
    unchanged.foreach(text => assertEquals(AsciiMathSerializer.write(parse(text)), text))
  }

  test("other ways to write the same") {
    List(
      "z = ((a)) ((b + c))" -> "z = a * (b + c)",
      "s = sum_i sum_j x_ij" -> "s = sum_(ij) x_ij",
      "z = alpha x" -> "z = α x",
      "z = min(a, b, c)" -> "z = min(min(a, b), c)",
      "z = root(3)(x)" -> "z = x^(1/3)",
      "s = (sum_i x_i) y" -> "s = (sum_i x_i) y"
    ).foreach { (text, expected) =>
      assertEquals(AsciiMathSerializer.write(parse(text)), expected)
      assertEquals(parse(expected), parse(text))
    }
  }

  test("a line without a name") {
    assertEquals(AsciiMathSerializer.write(parse("sum_j A_ij B_jk")), "sum_j A_ij B_jk")
  }
end AsciiMathSerializerSuite
