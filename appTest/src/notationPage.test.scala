package mathlify

import com.microsoft.playwright.*
import com.microsoft.playwright.assertions.PlaywrightAssertions.assertThat
import com.microsoft.playwright.options.AriaRole
import scala.jdk.CollectionConverters.*

class NotationPageTest extends PlaywrightTestBase:

  private def open(card: String, heading: String): Unit =
    val response = page.navigate(baseUrl)
    assert(response.ok(), s"Expected 200, got ${response.status()}")
    button(card).click()
    page.getByRole(AriaRole.HEADING, new Page.GetByRoleOptions().setName(heading).setExact(true)).waitFor()
  end open

  private def openNotationPage(): Unit = open("Explore Notation", "Explore index notation")
  private def openMatrixPage(): Unit = open("Try It", "The same thing in index notation")

  private def button(name: String) = page.getByRole(AriaRole.BUTTON, new Page.GetByRoleOptions().setName(name).setExact(true))
  private def field(name: String) = page.getByLabel(name, new Page.GetByLabelOptions().setExact(true))
  private def error = page.locator(".index-error")
  private def tensor(name: String) = page.locator(s"[data-tensor='$name']")

  /** The numbers in a tensor, one list for each row. */
  private def values(name: String): List[List[Double]] =
    tensor(name).locator("tbody tr").all().asScala.toList.map(_.locator("td").allTextContents().asScala.toList.map(_.toDouble))
  private def choose(name: String, cell: Int): Unit = tensor(name).locator("button").nth(cell).click()
  private def numbers = page.locator(".index-numbers")
  private def letters = page.locator(".index-letters")

  // ── Matrix page ───────────────────────────────────────────────────────────

  test("the matrix product is explained with the matrices of the page") {
    openMatrixPage()
    assertEquals(values("C"), List(List(58.0, 64.0), List(139.0, 154.0)))
    assertThat(letters).hasText("C11 = A11 B11 + A12 B21 + A13 B31")
    assertThat(numbers).hasText("C11 = 1 × 7 + 2 × 9 + 3 × 11 = 58")
    choose("C", 3)
    assertThat(numbers).hasText("C22 = 4 × 8 + 5 × 10 + 6 × 12 = 154")
    assertThat(tensor("A").locator(".index-used")).hasText(Array("4", "5", "6"))
    assertThat(tensor("B").locator(".index-used")).hasText(Array("8", "10", "12"))
    page.locator(".editable-cell").first().fill("2")
    assertThat(numbers).hasText("C11 = 2 × 7 + 2 × 9 + 3 × 11 = 65")
  }

  test("other formulas can be tried on the matrix page") {
    openMatrixPage()
    button("Transpose").click()
    assertEquals(values("C"), List(List(1.0, 4.0), List(2.0, 5.0), List(3.0, 6.0)))
    button("Row totals").click()
    assertEquals(values("r"), List(List(6.0), List(15.0)))
    button("Other letters").click()
    assertEquals(values("C"), List(List(58.0, 64.0), List(139.0, 154.0)))
    field("Formula").fill("C_ik = sum_j A_ij X_jk")
    assertThat(error).hasText("X has no value. You can use A and B")
    field("Formula").fill("C_ij = A_ij B_ij")
    assertThat(error).containsText("has size 2 in A but 3 in B")
  }

  test("the matrix page links to the notation page") {
    openMatrixPage()
    page.locator(".notation-section a").click()
    assertThat(page.getByRole(AriaRole.HEADING, new Page.GetByRoleOptions().setName("Explore index notation"))).isVisible()
  }

  // ── Notation page ─────────────────────────────────────────────────────────

  test("random tensors are multiplied") {
    openNotationPage()
    val (a, b) = (values("A"), values("B"))
    assertEquals((a.size, a.head.size, b.size, b.head.size), (3, 4, 4, 2))
    assertEquals(values("C"), a.map(row => b.transpose.map(column => row.zip(column).map(_ * _).sum)))
    button("New random numbers").click()
    assertThat(numbers).isVisible()
    assertNotEquals(values("A"), a)
  }

  test("sizes can be changed, and tensors keep their numbers when the formula changes") {
    openNotationPage()
    field("Size of j").fill("2")
    assertThat(tensor("B").locator("tbody tr")).hasCount(2)
    val a = values("A")
    assertEquals(a.head.size, 2)
    field("Formula").fill("r_i = sum_j A_ij")
    assertThat(tensor("r")).isVisible()
    assertEquals(values("A"), a)
    assertEquals(values("r"), a.map(row => List(row.sum)))
    assertThat(field("Size of k")).hasCount(0)
  }

  test("every example works") {
    openNotationPage()
    val examples = page.locator(".index-example")
    assert(examples.count() >= 11)
    examples.all().asScala.foreach { example =>
      example.click()
      assertThat(example).hasAttribute("aria-pressed", "true")
      assertThat(error).hasCount(0)
      assertThat(numbers).isVisible()
      assertThat(page.locator(".index-note")).not().isEmpty()
      assert(page.locator(".index-used").count() > 0, example.textContent())
    }
  }

  test("a line can use the answers above it") {
    openNotationPage()
    button("Neural network").click()
    assertThat(letters).hasText("p = v1 h1 + v2 h2 + c")
    assertThat(tensor("h").locator(".index-used")).hasCount(2)
    choose("h", 1)
    assertThat(letters).hasText("h2 = tanh(W21 x1 + W22 x2 + W23 x3 + W24 x4 + b2)")
    assertThat(tensor("W").locator(".index-used")).hasCount(4)
  }

  test("a number after a letter is part of the name") {
    openNotationPage()
    button("Numbered names").click()
    assertThat(letters).hasText("h(2)1 = W(2)11 h(1)1 + W(2)12 h(1)2")
    assertThat(page.locator(".index-math msubsup")).hasCount(5)
    assertThat(tensor("W2").locator(".index-used")).hasCount(2)
    assertThat(tensor("h1").locator(".index-used")).hasCount(2)
  }

  test("tensors with three axes are shown as several tables") {
    openNotationPage()
    button("Many matrices at once").click()
    assertThat(tensor("A").locator("caption")).hasText(Array("n = 1", "n = 2"))
    choose("C", 6)
    assertThat(page.locator(".index-reading")).containsText("n = 2 and i = 1 and k = 1")
  }

  test("mistakes are explained") {
    openNotationPage()
    def check(formula: String, message: String): Unit =
      field("Formula").fill(formula)
      assertThat(error).containsText(message)
    end check
    check("C_ik = A_ij B_jk", "j is only on the right. Either sum over it, or add it to the left: C_ikj")
    check("C_ij = x_i", "j is on the left, but nothing on the right has it")
    check("C_ii = x_i", "i is on the left twice")
    check("2 x = y", "The left of the = should be a name")
    check("a = b = c", "only one =")
    check("p = h_1\nh_i = x_i + g_j", "Line 2: j is only on the right")
    check("p = sum_i h_i\nh_i = x_i", "Line 1: h is used before it is defined")
    check("h_i = x_i\nh_i = y_i", "Line 2: h is already defined")
    check("", "There is no formula")
    check("C_ik = sum_j A_ij B_jk + (", "")
    field("Formula").fill("sum_i x_i^2")
    assertThat(error).hasCount(0)
    assertThat(letters).hasText("Answer = x12 + x22 + x32")
  }
end NotationPageTest
