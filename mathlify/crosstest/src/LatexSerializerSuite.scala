package mathlify

class LatexSerializerSuite extends munit.FunSuite:

  private def check(formulas: (String, String)*): Unit = formulas.foreach { (text, latex) =>
    assertEquals(LatexSerializer.write(Line.parse(text).fold(m => fail(s"$text: $m"), _.head)), latex, text)
  }

  test("names, indices and numbers") {
    check(
      "x_ij" -> "x_{i j}",
      "W1_kj" -> "W_{k j}^{(1)}",
      "W12" -> "W^{(12)}",
      "x_1" -> "x_{1}",
      "x_i / count_ij" -> "\\frac{x_{i}}{\\operatorname{count}_{i j}}",
      "s_i = p_[i, t_i]" -> "s_{i} = p_{i, t_{i}}",
      "C1_[x_ij, k]" -> "C_{x_{i j}, k}^{(1)}",
      "x_text(max)" -> "x_{\\text{max}}",
      "beta_alpha" -> "β_{α}",
      "2 pi r + 0.5" -> "2 π r + 0.5".replace("π", "\\pi")
    )
  }

  test("names that a chain has numbered") {
    assertEquals(LatexSerializer.indexed("s1_2", List("j")), "s_{1, j}^{(2)}")
    assertEquals(LatexSerializer.indexed("x_1_2", Nil), "x_{1}^{(2)}")
    assertEquals(LatexSerializer.indexed("x_max2", Nil), "x_{\\text{max}}^{(2)}")
    assertEquals(LatexSerializer.indexed("rate", Nil), "\\mathit{rate}")
  }

  test("sums and products") {
    check(
      "C_ik = sum_j A_ij B_jk" -> "C_{i k} = \\sum_{j} A_{i j} B_{j k}",
      "sum_(ij) x_ij" -> "\\sum_{i j} x_{i j}",
      "(sum_i x_i) y" -> "\\left(\\sum_{i} x_{i}\\right) y",
      "sum_i (x_i - y_i)" -> "\\sum_{i} \\left(x_{i} - y_{i}\\right)",
      "a - (b - c)" -> "a - \\left(b - c\\right)",
      "a - (-b)" -> "a - \\left(-b\\right)",
      "a * (b + c)" -> "a \\left(b + c\\right)",
      "a * 2" -> "a \\cdot 2"
    )
  }

  test("fractions, powers and functions") {
    check(
      "(a + b)/(c d)" -> "\\frac{a + b}{c d}",
      "e^(z_c)/(sum_d e^(z_d))" -> "\\frac{e^{z_{c}}}{\\sum_{d} e^{z_{d}}}",
      "(p - y)^2" -> "\\left(p - y\\right)^{2}",
      "(a/b)^2" -> "\\left(\\frac{a}{b}\\right)^{2}",
      "x_i^2" -> "x_{i}^{2}",
      "h1_k^2" -> "\\left(h_{k}^{(1)}\\right)^{2}",
      "tanh(x)" -> "\\tanh\\left(x\\right)",
      "max(x, 0)" -> "\\max\\left(x, 0\\right)",
      "sqrt(x + 1)" -> "\\sqrt{x + 1}",
      "abs(x)" -> "\\left|x\\right|",
      "floor(x) y" -> "\\left\\lfloor x\\right\\rfloor y"
    )
  }
end LatexSerializerSuite
