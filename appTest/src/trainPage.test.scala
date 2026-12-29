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
    assertThat(page.locator(".train-loss math")).isVisible()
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
    field("Loss").fill("sum_i (sum_j w_j x_ij + c - y_i)^2")
    assertThat(error).containsText("Prediction")
    field("Prediction for row i").fill("sum_j w_j x_ij + c")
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
    field("Loss").fill("sum_i (x_ij - y_i)^2")
    assertThat(error).containsText("no parameters")
    field("Loss").fill("(sum_i v x_ij")
    assertThat(error).containsText("Loss: ")
    field("Loss").fill("v x_ij")
    assertThat(error).containsText("Sum over them first")
  }

  test("training stops if the learning rate is too large") {
    openTrainPage()
    field("Loss").fill("sum_i (sum_j w_j x_ij + c - y_i)^2")
    field("Prediction for row i").fill("sum_j w_j x_ij + c")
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
    val formulas = page.locator(".train-explanation code").allTextContents().asScala
    field("Loss").fill(formulas(0))
    field("Prediction for row i").fill(formulas(1))
    run()
    assertEqualsDouble(loss, 1.0, 0.001)
    predictions.foreach(assertEqualsDouble(_, 0.5, 0.001))
  }
end TrainPageTest
