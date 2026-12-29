package mathlify.example

import com.raquo.laminar.api.L.*
import io.github.nguyenyou.webawesome.laminar.*
import mathlify.Tensor

/** Try out formulas with indices on random numbers. */
object NotationPage:

  private case class Example(name: String, formula: String, note: String, whole: Boolean = true)

  private val examples = List(
    Example("Matrix product", "C_ik = sum_j A_ij B_jk", "j is summed over, so it isn't on the left. i and k are, so there is a cell for each pair of them."),
    Example("Add up a list", "s = sum_i x_i", "Nothing is left once i is summed over, so the answer is one number."),
    Example("Dot product", "s = sum_i x_i y_i", "x and y share the letter i, so they are lined up: first with first, second with second."),
    Example("Element by element", "z_i = x_i y_i", "The dot product without the sum. A repeated letter lines things up, but only a written sum adds them."),
    Example("Every pair", "C_ij = x_i y_j", "Different letters move separately, so every x meets every y."),
    Example("Transpose", "C_ij = A_ji", "The order on the left decides the rows and columns of the answer, so this turns A on its side."),
    Example("Row totals", "r_i = sum_j A_ij", "Sum over the index that you want to disappear. Try sum_i for the column totals, with r_j on the left."),
    Example("Matrix times vector", "b_i = sum_j A_ij x_j", "Row i of A, lined up with x and added up."),
    Example("Diagonal", "d_i = A_ii", "The same letter twice: only the cells where the row and column are equal."),
    Example("Many matrices at once", "C_nik = sum_j A_nij B_njk", "n is along for the ride: a separate matrix product for each n."),
    Example(
      "Numbered names",
      "h1_k = sum_j W1_kj x_j\nh2_m = sum_k W2_mk h1_k",
      "A number straight after a letter is part of the name, so W1 and W2 are two different matrices."
    ),
    Example(
      "Neural network",
      "h_k = tanh(sum_j W_kj x_j + b_k)\np = sum_k v_k h_k + c",
      "Each line can use the answers above it. Click a cell of h to see the first layer, or p for the second.",
      whole = false
    )
  )

  private case class Inputs(formula: String, sizes: Map[String, Int], whole: Boolean, seed: Int)

  private val maxSize = 6

  /** Different by default, so that rows and columns can be told apart. */
  private def defaultSize(index: String): Int = index match
    case "j" => 4
    case "k" => 2
    case "n" => 2
    case _   => 3

  /** The numbers depend on the name, so that changing the formula keeps the ones it still uses. */
  private def random(in: Inputs)(name: String, shape: List[Int]): Tensor.Dense[Double] =
    val generator = scala.util.Random(in.seed * 1000003L + name.hashCode)
    def next() = if in.whole then (generator.nextInt(9) + 1).toDouble else generator.between(-100, 101) / 100.0
    Tensor.Dense(shape, Vector.fill(shape.product)(next()))
  end random

  private def evaluate(in: Inputs) =
    mathlify.Line.parse(in.formula).flatMap(IndexNotation.evaluate(_, Nil, Some(random(in)), i => in.sizes.getOrElse(i, defaultSize(i))))

  def render(): HtmlElement =
    val inputs = Var(Inputs(examples.head.formula, Map.empty, whole = true, seed = 1))
    val formula = inputs.signal.map(_.formula).distinct
    val sheet = inputs.signal.distinct.map(evaluate)

    // Keep the controls while a formula is half typed
    val asked = sheet.changes.collect { case Right(s) => s.asked.map(_._1) }.startWith(evaluate(inputs.now()).fold(_ => Nil, _.asked.map(_._1))).distinct

    div(
      cls := "notation-page",
      h2("Explore index notation"),
      p(
        "A letter below a name picks out one element: ",
        typeset("A_ij"),
        " is row i, column j of A. ",
        typeset("sum_j"),
        " adds up over every j. Everything else follows from those two rules. Pick an example, or write your own: any name you use is filled with random numbers."
      ),
      div(
        cls := "index-examples",
        examples.map(e =>
          button(
            typ := "button",
            cls := "index-example",
            aria.pressed <-- formula.map(f => (f == e.formula).toString),
            e.name,
            onClick --> (_ => inputs.update(_.copy(formula = e.formula, whole = e.whole)))
          )
        )
      ),
      Card()(
        Textarea(_.label := "Formula", _.rows := 2)(
          value <-- formula,
          onInput.mapToValue --> (v => inputs.update(_.copy(formula = v)))
        ),
        IndexView.typeset(formula),
        p(cls := "index-note", child.maybe <-- formula.map(f => examples.find(_.formula == f).map(e => span(e.note)))),
        div(
          cls := "variable-inputs index-controls",
          children <-- asked.map(_.map(sizeInput(_, inputs))),
          Button()("New random numbers", onClick --> (_ => inputs.update(in => in.copy(seed = in.seed + 1)))),
          Button()(
            child.text <-- inputs.signal.map(in => if in.whole then "Use decimals" else "Use whole numbers"),
            onClick --> (_ => inputs.update(in => in.copy(whole = !in.whole)))
          )
        )
      ),
      IndexView.render(sheet)
    )
  end render

  private def typeset(ascii: String): HtmlElement =
    mathlify.AsciiMath.translate(ascii).fold(_ => span(ascii), mathlify.LaminarRenderer.renderInline)

  private def sizeInput(index: String, inputs: Var[Inputs]): HtmlElement =
    Input(_.label := s"Size of $index", _.tpe := "number", _.min := "1", _.max := maxSize.toString)(
      value := inputs.now().sizes.getOrElse(index, defaultSize(index)).toString,
      onInput.mapToValue.map(_.toIntOption).collect { case Some(n) if n >= 1 && n <= maxSize => n } --> (n => inputs.update(in => in.copy(sizes = in.sizes.updated(index, n))))
    )
end NotationPage
