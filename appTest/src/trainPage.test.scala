package mathlify

import com.microsoft.playwright.*
import com.microsoft.playwright.assertions.PlaywrightAssertions.assertThat
import com.microsoft.playwright.options.AriaRole
import scala.jdk.CollectionConverters.*

class TrainPageTest extends PlaywrightTestBase:

  private def openTrainPage(): Unit =
    val response = page.navigate(baseUrl)
    assert(response.ok(), s"Expected 200, got ${response.status()}")
    button("Start Training").click()
    page.getByRole(AriaRole.HEADING, new Page.GetByRoleOptions().setName("Train a neural network").setExact(true)).waitFor()
  end openTrainPage

  private def button(name: String) = page.getByRole(AriaRole.BUTTON, new Page.GetByRoleOptions().setName(name).setExact(true))
  private def field(name: String) = page.getByLabel(name, new Page.GetByLabelOptions().setExact(true))
  private def error = page.locator(".train-error")
  private def loss: Double = page.locator(".train-loss-value").textContent().toDouble
  private def predictions: List[Double] = page.locator(".train-predicted").allTextContents().asScala.toList.map(_.toDouble)
  private def shape(parameter: String): (Int, Int) =
    val t = page.locator(s"[data-parameter='$parameter'] table")
    (t.locator("tr").count(), t.locator("tr").first().locator("td").count())
  end shape

  test("a step reduces the loss, and reset goes back") {
    openTrainPage()
    assertThat(page.locator(".index-math math")).hasCount(3)
    assertEquals(shape("W"), (4, 2))
    assertEquals(shape("b"), (4, 1))
    assertEquals(shape("c"), (1, 1))
    val before = loss
    button("Step").click()
    assertThat(page.locator(".train-steps")).hasText("1")
    assert(loss < before, s"$loss should be less than $before")
    button("Reset").click()
    assertThat(page.locator(".train-steps")).hasText("0")
    assertEquals(loss, before)
    button("New random start").click()
    assertThat(page.locator(".train-loss-value")).not().hasText(before.toString)
  }

  test("a run learns exclusive or") {
    openTrainPage()
    button("Run 2000 steps").click()
    assertThat(button("Pause")).isVisible()
    assertThat(page.locator(".train-steps")).hasText("2000", new com.microsoft.playwright.assertions.LocatorAssertions.HasTextOptions().setTimeout(30000))
    assertThat(button("Run 2000 steps")).isVisible()
    assert(loss < 0.01, loss)
    predictions.zip(List(0.0, 1.0, 1.0, 0.0)).foreach((p, y) => assertEqualsDouble(p, y, 0.1))
  }

  test("a run can be paused") {
    openTrainPage()
    button("Run 2000 steps").click()
    button("Pause").click()
    assertThat(button("Run 2000 steps")).isVisible()
    val steps = page.locator(".train-steps").textContent()
    page.waitForTimeout(200)
    assertEquals(page.locator(".train-steps").textContent(), steps)
  }

  test("parameters take their sizes from the data and the size of k") {
    openTrainPage()
    field("Rows").fill("a\tb\tc\ty\n1\t2\t3\t4\n5\t6\t7\t8")
    assertThat(page.locator(".train-predictions tbody tr")).hasCount(2)
    assertEquals(shape("W"), (4, 3))
    field("Size of k").fill("2")
    assertThat(page.locator("[data-parameter='W'] tr")).hasCount(2)
    assertEquals(shape("W"), (2, 3))
  }

  test("a different formula can be trained") {
    openTrainPage()
    field("Rows").fill("1, 3\n2, 5\n3, 7") // y = 2x + 1
    field("Lines").fill("p_i = sum_j w_j x_ij + c\nL = sum_i (p_i - y_i)^2")
    assertThat(error).hasCount(0)
    assertThat(field("Size of k")).hasCount(0)
    field("Learning rate").fill("0.02")
    button("Run 2000 steps").click()
    assertThat(page.locator(".train-steps")).hasText("2000", new com.microsoft.playwright.assertions.LocatorAssertions.HasTextOptions().setTimeout(30000))
    assertThat(page.locator("[data-parameter='w'] td")).hasText("2.000")
    assertThat(page.locator("[data-parameter='c'] td")).hasText("1.000")
  }

  test("problems are explained") {
    openTrainPage()
    field("Rows").fill("1, 2, 3\n4, five, 6")
    assertThat(error).hasText("Data: Line 2: 'five' is not a number")
    assertThat(page.locator(".train-results")).hasCount(0)
    field("Rows").fill("1, 2, 3\n4, 5")
    assertThat(error).hasText("Data: Line 2 has 2 numbers, but the first row has 3")
    field("Rows").fill("1, 2, 3\n4, 5, 6")
    assertThat(error).hasCount(0)
    field("Lines").fill("sum_(ij) (x_ij - y_i)^2")
    assertThat(error).containsText("no parameters")
    field("Lines").fill("(sum_i v x_ij")
    assertThat(error).containsText("Network: ")
    field("Lines").fill("p_i = sum_j w_j x_ij\nL = p_i - y_i")
    assertThat(error).containsText("Line 2: i is only on the right")
    field("Lines").fill("p_i = sum_j w_j x_ij\nL_i = p_i - y_i")
    assertThat(error).containsText("Sum over them first")
  }

  test("training stops if the learning rate is too large") {
    openTrainPage()
    field("Lines").fill("p_i = sum_j w_j x_ij + c\nL = sum_i (p_i - y_i)^2")
    field("Learning rate").fill("10")
    button("Run 2000 steps").click()
    assertThat(error).containsText("Try a smaller learning rate")
    button("Reset").click()
    assertThat(error).hasCount(0)
    field("Learning rate").fill("fast")
    button("Step").click()
    assertThat(error).containsText("learning rate should be a number")
  }

  test("hovering over the chart shows the loss at that step") {
    openTrainPage()
    (1 to 10).foreach(_ => button("Step").click())
    page.locator(".loss-chart svg").hover()
    assertThat(page.locator(".loss-tooltip")).containsText("at step 5")
  }

  // ── What the explanation says ─────────────────────────────────────────────

  private def run(): Unit =
    val steps = page.locator(".train-steps").textContent().toInt + 2000
    button("Run 2000 steps").click()
    assertThat(page.locator(".train-steps")).hasText(steps.toString, new com.microsoft.playwright.assertions.LocatorAssertions.HasTextOptions().setTimeout(30000))
  end run

  test("the explanation is right that there are 17 parameters") {
    openTrainPage()
    assertThat(page.locator(".train-explanation")).containsText("17 parameters")
    assertThat(page.locator(".train-explanation math").first()).isVisible()
    assertThat(page.locator(".train-parameter td")).hasCount(17)
    field("Size of k").fill("2")
    assertThat(page.locator(".train-parameter td")).hasCount(9)
  }

  test("the explanation is right that two units learn exclusive or, but not from the first random start") {
    openTrainPage()
    field("Size of k").fill("2")
    run()
    assertEqualsDouble(loss, 0.5, 0.05)
    button("New random start").click()
    assertThat(page.locator(".train-steps")).hasText("0")
    run()
    assert(loss < 0.01, loss)
  }

  test("the explanation is right that one unit can't learn exclusive or") {
    openTrainPage()
    field("Size of k").fill("1")
    run()
    assert(loss > 0.6, loss)
  }

  test("the explanation is right that without a hidden layer the loss settles at 1") {
    openTrainPage()
    field("Lines").fill(page.locator(".train-explanation pre").first().textContent())
    run()
    assertEqualsDouble(loss, 1.0, 0.001)
    predictions.foreach(assertEqualsDouble(_, 0.5, 0.001))
  }

  test("another layer can be added, as the explanation says") {
    openTrainPage()
    field("Lines").fill(page.locator(".train-explanation pre").last().textContent())
    assertThat(field("Size of m")).isVisible()
    assertThat(page.locator(".train-layer")).hasCount(4)
    field("Size of m").fill("3")
    assertThat(page.locator("[data-parameter='W2'] tr")).hasCount(3)
    assertEquals(shape("W2"), (3, 4))
    assertThat(page.locator("[data-layer='Layer 2'] .train-parameter-name").first()).hasText("W(2)mk")
    run()
    assert(loss < 0.01, loss)
  }

  // ── Layers ────────────────────────────────────────────────────────────────

  test("each layer shows what it makes, and its parameters") {
    openTrainPage()
    def layer(name: String) = page.locator(s"[data-layer='$name']")
    assertThat(layer("Layer 1")).containsText("4 numbers for each row, made from x, using 12 parameters.")
    assertThat(layer("Layer 1").locator("[data-parameter]")).hasCount(2)
    assertThat(layer("Layer 2")).containsText("One number for each row, made from h, using 5 parameters.")
    assertThat(layer("Loss")).containsText("One number, made from p and y.")
    assertThat(layer("Loss").locator("[data-parameter]")).hasCount(0)
  }

  test("the hidden numbers of each row lead to its prediction") {
    openTrainPage()
    button("Step").click()
    assertThat(page.locator(".train-steps")).hasText("1")
    def numbers(selector: String) = page.locator(selector).allTextContents().asScala.toList.map(_.toDouble)
    assertEquals(page.locator(".train-predictions th").allTextContents().asScala.toList, List("x1", "x2", "h1", "h2", "h3", "h4", "p", "y"))
    val (v, c) = (numbers("[data-parameter='v'] td"), numbers("[data-parameter='c'] td").head)
    val hidden = numbers(".train-hidden").grouped(4).toList
    assertEquals(hidden.size, 4)
    hidden.zip(predictions).foreach((h, p) => assertEqualsDouble(h.zip(v).map(_ * _).sum + c, p, 0.005))
  }

  test("a loss in one line still works, without predictions") {
    openTrainPage()
    field("Lines").fill("sum_i (sum_k v_k tanh(sum_j W_kj x_ij + b_k) + c - y_i)^2")
    assertThat(page.locator(".train-layer")).hasCount(1)
    assertThat(page.locator(".train-predicted")).hasCount(0)
    assertThat(page.locator(".train-results")).containsText("give them a line of their own")
    run()
    assert(loss < 0.01, loss)
  }
end TrainPageTest
