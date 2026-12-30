package mathlify.example

import com.raquo.laminar.api.L.*
import io.github.nguyenyou.webawesome.laminar.*
import org.scalajs.dom

/** How to use Mathlify in another project. The code is in `mathlifyLayers/cookbook`, where it is tested. */
object LibraryPage:

  private val publish = "PUBLISH_VERSION=0.1.0-SNAPSHOT ./mill __.publishLocal"

  private val mill = """import mill.*, scalalib.*

object names extends ScalaModule:
  def scalaVersion = "3.9.0"
  def mvnDeps = Seq(
    mvn"io.github.quafadas::mathlify-layers::0.1.0-SNAPSHOT",
    mvn"io.github.quafadas::mathlify-vecxt::0.1.0-SNAPSHOT"
  )
  def forkArgs = Seq("--add-modules", "jdk.incubator.vector")
end names"""

  private val names = "curl -O https://raw.githubusercontent.com/karpathy/makemore/master/names.txt"

  private val laminar = """// io.github.quafadas::mathlify-laminar, for Scala.js
val formula = Var("x^2 / 2")

div(
  child <-- formula.signal.map(AsciiMath.translate).map {
    case Right(expr)   => LaminarRenderer.render(expr)
    case Left(message) => p(message)
  }
)"""

  private case class Section(title: String, content: List[Modifier[HtmlElement]])
  private def section(title: String)(content: Modifier[HtmlElement]*) = Section(title, content.toList)

  private def code(text: String): HtmlElement = div(
    cls := "library-code",
    pre(com.raquo.laminar.api.L.code(text)),
    button(
      typ := "button",
      "Copy",
      inContext { thisNode =>
        onClick --> { _ =>
          dom.window.navigator.clipboard.writeText(text)
          thisNode.ref.textContent = "Copied"
        }
      }
    )
  )

  private def recipe(name: String): HtmlElement = code(Cookbook.recipes(name)).amend(dataAttr("recipe") := name)
  private def name(text: String): HtmlElement = com.raquo.laminar.api.L.code(text)

  private def grid(head: List[String], rows: (String, Modifier[HtmlElement])*): HtmlElement = div(
    cls := "train-scroll",
    table(cls := "train-purposes", thead(tr(head.map(th(_)))), tbody(rows.map((left, right) => tr(td(name(left)), td(right)))))
  )

  private val basics = List(
    section("Set up")(
      p("Mathlify is not on Maven Central yet. Publish it on your own computer first, from a clone of the repository:"),
      code(publish),
      p("Then, for a script to run with ", name("scala-cli"), ", start the file with:"),
      recipe("setup"),
      p("or for a project with Mill:"),
      code(mill),
      p("Take the parts that you need:"),
      grid(
        List("Artifact", "What is in it"),
        "mathlify" -> "Formulas: parsing, evaluating, and MathML. For the JVM, JavaScript and Native.",
        "mathlify-laminar" -> "Shows formulas in a web page with Laminar. For JavaScript.",
        "mathlify-ad" -> "Gradients. For the JVM and JavaScript, as are the next two.",
        "mathlify-vecxt" -> "Calculates with vecxt's arrays, which is much faster. On the JVM, they need the option --add-modules jdk.incubator.vector.",
        "mathlify-layers" -> "Layers of a neural network, checked by the compiler. Includes mathlify-ad."
      )
    ),
    section("Evaluate a formula")(
      p("Every example here uses this helper:"),
      recipe("ok"),
      p("Formulas are written in AsciiMath, as on the other pages."),
      recipe("evaluate")
    ),
    section("Show a formula in a web page")(code(laminar)),
    section("Calculate with vectors and matrices")(
      p(
        "The number of letters after a name says what it is: ",
        name("x_i"),
        " is a vector, and ",
        name("A_ij"),
        " a matrix. The ",
        a(router.navigateTo(Page.Notation), "index notation page"),
        " lets you try it out."
      ),
      recipe("indices")
    ),
    section("Fit a formula to data")(
      p("Any formula that ends in a number has a gradient. Each line can use the ones before it."),
      recipe("gradient")
    ),
    section("Train a small network")(
      p(
        "With ",
        name("layer"),
        ", the compiler checks the formula. Every name that isn't the input or defined by a line is a parameter, and ",
        name(">>"),
        " makes the output of one layer the input of the next."
      ),
      recipe("layers")
    ),
    section("Look inside a network")(
      p("The parameters are named tuples, one for each layer that has any. Sizes that don't fit are reported before anything is calculated."),
      recipe("inspect")
    )
  )

  private val makemore = List(
    section("Letters and contexts")(
      p(
        "This follows the lectures of Andrej Karpathy's ",
        a(href := "https://github.com/karpathy/makemore", "makemore"),
        ": a model reads 32,000 names, one letter at a time, and learns to make up new ones. Get the names with:"
      ),
      code(names),
      recipe("data"),
      p(
        "Mathlify can't look up rows by number, as ",
        name("C[X]"),
        " does in PyTorch. Multiplying by a vector with a single 1 gives the same row, so that is what the letters become:"
      ),
      recipe("onehot")
    ),
    section("The loss")(
      p(
        "This is ",
        name("F.cross_entropy"),
        ". Keep the logarithm and the sum of powers together on one line, as they are then calculated in a way that can't overflow."
      ),
      recipe("loss")
    ),
    section("Train and evaluate any network")(
      p("Start with random batches. The type parameters mean that these work for every network below."),
      recipe("training"),
      recipe("evaluating")
    ),
    section("Make up names")(recipe("sampling")),
    section("Part 1: bigrams")(
      p("The next letter depends only on the last one. Use a context of 1. The learning rate can be large, such as 10 or more."),
      recipe("bigram")
    ),
    section("Part 2: a multilayer perceptron")(
      p("Three letters of context, each turned into a few numbers that the network learns. There is nothing to reshape: the sum runs over the position and the dimension."),
      recipe("mlp")
    ),
    section("Part 3: a better start, and batch normalisation")(
      p("If the first loss is far above 3.3, the network starts out confident and wrong. Smaller numbers fix that:"),
      recipe("scaling"),
      p("Batch normalisation is a layer like any other:"),
      recipe("batchnorm"),
      p("The parameters it learns are arranged in the same order as the formula mentions them, which matters if you make the tuple yourself."),
      recipe("fixednorm")
    ),
    section("Part 4: backpropagation by hand")(
      p(
        "To check your own derivatives, compare them with ",
        name("g.partials"),
        " from ",
        name("net.gradient"),
        ". To get the derivative by something in the middle, start the network there: make that value the input of a formula, and give it to ",
        name("TensorReverseDiff.gradientLines"),
        " as a variable."
      )
    ),
    section("Part 5: a WaveNet")(
      p("Eight letters, combined two at a time. Where PyTorch flattens pairs, here each level of pairs has its own index, and each layer sums over the last one."),
      recipe("wavenet")
    ),
    section("From PyTorch to Mathlify")(
      grid(
        List("PyTorch", "Mathlify"),
        "C[X]" -> List[Modifier[HtmlElement]](name("sum_c x_itc C_cd"), ", with 0s and 1s for x"),
        "emb.view(-1, 30) @ W + b" -> name("sum_(td) W_ktd E_itd + b_k"),
        "x.mean(0, keepdim=True)" -> name("(sum_i x_ik) / n"),
        "F.cross_entropy(z, y)" -> name("sum_i (log(sum_c e^(z_ic)) - sum_c y_ic z_ic) / n"),
        "loss.backward()" -> name("val g = ok(net.gradient(loss)(x, params, data))"),
        "p.data += -lr * p.grad" -> name("ok(g.descend(params, lr))"),
        "with torch.no_grad()" -> List[Modifier[HtmlElement]](name("net(x)(params)"), ", which never calculates a gradient")
      )
    ),
    section("The whole script")(
      p("Save this as makemore.scala, next to names.txt. The number is how many steps to train for."),
      code("scala-cli run makemore.scala -- names.txt 20000"),
      htmlTag("details")(
        summaryTag("Show makemore.scala"),
        code(Cookbook.makemore)
      )
    )
  )

  def render(): HtmlElement =
    val parts = List("Recipes" -> basics, "Cookbook: a model that makes up names" -> makemore).map((title, sections) =>
      (title, sections.map(s => (s.title, articleTag(h3(s.title), s.content))))
    )
    div(
      cls := "library-page",
      h2("Use it as a library"),
      p("Everything on this website can be used in your own Scala 3 project. All the Scala below is run by the tests, except for the two examples of a build and a web page."),
      parts.map { (title, sections) =>
        div(
          h2(title),
          navTag(
            cls := "index-examples",
            aria.label := title,
            sections.map((name, target) => button(typ := "button", cls := "index-example", name, onClick --> (_ => target.ref.scrollIntoView())))
          ),
          sections.map(_._2)
        )
      }
    )
  end render
end LibraryPage
