package mathlify

import com.microsoft.playwright.*
import com.microsoft.playwright.assertions.PlaywrightAssertions.assertThat
import com.microsoft.playwright.options.AriaRole

class LibraryPageTest extends PlaywrightTestBase:

  private def button(name: String) = page.getByRole(AriaRole.BUTTON, new Page.GetByRoleOptions().setName(name).setExact(true))

  private def openLibraryPage(): Unit =
    val response = page.navigate(baseUrl)
    assert(response.ok(), s"Expected 200, got ${response.status()}")
    button("Open the Cookbook").click()
    page.getByRole(AriaRole.HEADING, new Page.GetByRoleOptions().setName("Use it as a library").setExact(true)).waitFor()
  end openLibraryPage

  test("the recipes are those of the cookbook, without markers or margins") {
    openLibraryPage()
    assertThat(page.locator("[data-recipe='setup'] pre")).containsText("//> using dep io.github.quafadas::mathlify-layers::")
    val evaluate = page.locator("[data-recipe='evaluate'] pre").textContent()
    assert(evaluate.startsWith("val formula = ok(AsciiMath.translate(\"(x^2 + 1) / 2\"))\n"), evaluate)
    assert(!page.locator(".library-page").textContent().contains("// ["))
  }

  test("the contents lead to a section") {
    openLibraryPage()
    button("Part 5: a WaveNet").click()
    assertThat(page.getByRole(AriaRole.HEADING, new Page.GetByRoleOptions().setName("Part 5: a WaveNet"))).isInViewport()
  }

  test("the whole script can be opened") {
    openLibraryPage()
    val script = page.locator("details pre")
    assertThat(script).isHidden()
    page.getByText("Show makemore.scala").click()
    assertThat(script).containsText("@main def run(file: String, steps: Int)")
  }

  test("a narrow screen scrolls the code and not the page") {
    page.setViewportSize(390, 800)
    openLibraryPage()
    val overflow = page.evaluate("document.documentElement.scrollWidth - document.documentElement.clientWidth").toString.toInt
    assertEquals(overflow, 0)
  }
end LibraryPageTest
