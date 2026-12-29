package mathlify.example

import com.raquo.laminar.api.L.*
import io.github.nguyenyou.webawesome.laminar.*
import org.scalajs.dom
import Training.State
import vecxt.all.toArray

/** Train a small neural network, written as a formula, on pasted data. */
object TrainPage:

  private case class Inputs(data: String, network: String, sizes: Map[String, Int], seed: Int)

  private val defaults = Inputs(
    data = "0, 0, 0\n0, 1, 1\n1, 0, 1\n1, 1, 0",
    network = """h_ik = tanh(sum_j W_kj x_ij + b_k)
                |p_i = sum_k v_k h_ik + c
                |L = sum_i (p_i - y_i)^2""".stripMargin,
    sizes = Map.empty,
    seed = 1
  )

  private val stepsPerRun = 2000
  private val maxRowsShown = 50
  private val maxColumnsShown = 12

  private def start(in: Inputs): Either[String, State] =
    for
      data <- Training.parseData(in.data).left.map(m => s"Data: $m")
      lines <- mathlify.Line.parse(in.network).left.map(m => s"Network: $m")
      state <- Training.start(data, lines, in.sizes, in.seed).left.map(m => s"Network: $m")
    yield state

  private def fmt(v: Double): String =
    if v == 0 then "0"
    else if v.abs < 0.001 || v.abs >= 1e6 then f"$v%.2e"
    else f"$v%.3f"

  def render(): HtmlElement =
    val inputs = Var(defaults)
    val state = Var(start(defaults))
    val learningRate = Var("0.05")
    val problem = Var(Option.empty[String]) // why training stopped
    val stopAt = Var(Option.empty[Int]) // set while running
    val running = stopAt.signal.map(_.isDefined).distinct
    val canTrain = state.signal.map(_.isRight).distinct

    def reset(): Unit =
      stopAt.set(None)
      problem.set(None)
      state.set(start(inputs.now()))
    end reset

    /** Take steps for as long as `more` allows, and then show the result. */
    def train(more: State => Boolean): Unit =
      @annotation.tailrec
      def go(current: State, rate: Double): (State, Option[String]) = Training.step(current, rate) match
        case Left(message) => (current, Some(message))
        case Right(next)   => if more(next) then go(next, rate) else (next, None)

      val rate = learningRate.now().toDoubleOption.filter(r => r > 0 && r.isFinite).toRight("The learning rate should be a number above 0")
      val (after, stopped) = (state.now(), rate) match
        case (Right(current), Right(r)) =>
          go(current, r) match
            case (s, message) => (Right(s), message)
        case (current, r) => (current, r.left.toOption)
      state.set(after)
      problem.set(stopped)
      if stopped.isDefined || after.forall(s => stopAt.now().exists(s.steps >= _)) then stopAt.set(None)
      end if
    end train

    /** Take steps for part of a frame, leaving time to draw. */
    def runFrame(): Unit =
      val began = dom.window.performance.now()
      stopAt.now().foreach(end => train(s => s.steps < end && dom.window.performance.now() - began < 12))
    end runFrame

    div(
      cls := "train-page",
      inputs.signal.changes --> (_ => reset()),
      running.flatMapSwitch(if _ then EventStream.periodic(16) else EventStream.empty) --> (_ => runFrame()),
      h2("Train a neural network"),
      p(
        "Paste some data, write a network one layer at a time, and train it. Each line gives a name to its result, which the lines below can use. ",
        "The last line is the loss: a number that says how wrong the network is."
      ),
      div(
        cls := "cards-grid",
        Card(_.withHeader := true)(
          div(slot := "header", span("Data")),
          p("One row per line. The last column is y and the others are x."),
          Textarea(_.label := "Rows", _.rows := 7)(
            cls := "train-data",
            value <-- inputs.signal.map(_.data).distinct,
            onInput.mapToValue --> (v => inputs.update(_.copy(data = v)))
          )
        ),
        Card(_.withHeader := true)(
          div(slot := "header", span("Training")),
          p("Each step moves every parameter against its gradient, times the learning rate."),
          div(
            cls := "variable-inputs",
            Input(_.label := "Learning rate")(
              cls := "train-rate",
              value <-- learningRate.signal,
              onInput.mapToValue --> learningRate.writer
            ),
            children <-- state.signal.map(_.fold(_ => inputs.now().sizes.keys.toList.sorted, _.problem.asked.map(_._1))).distinct.map(_.map(sizeInput(_, inputs)))
          ),
          div(
            cls := "train-buttons",
            Button()("Step", disabled <-- canTrain.combineWithFn(running)((can, on) => !can || on), onClick --> (_ => train(_ => false))),
            Button(_.variant := "brand")(
              cls := "train-run",
              child.text <-- running.map(if _ then "Pause" else s"Run $stepsPerRun steps"),
              disabled <-- canTrain.map(!_),
              onClick --> { _ =>
                if stopAt.now().isDefined then stopAt.set(None) else stopAt.set(state.now().toOption.map(_.steps + stepsPerRun))
              }
            ),
            Button()("Reset", onClick --> (_ => reset())),
            Button()("New random start", onClick --> (_ => inputs.update(in => in.copy(seed = in.seed + 1))))
          )
        ),
        Card(_.withHeader := true)(
          cls := "expression-card",
          div(slot := "header", span("Network")),
          p("x_ij is input j of row i, and y_i is the answer for row i. Any other name that no line defines is a parameter, which starts out random."),
          Textarea(_.label := "Lines", _.rows := 4)(
            cls := "train-network",
            value <-- inputs.signal.map(_.network).distinct,
            onInput.mapToValue --> (v => inputs.update(_.copy(network = v)))
          ),
          IndexView.typeset(inputs.signal.map(_.network).distinct)
        )
      ),
      child.maybe <-- state.signal
        .combineWithFn(problem.signal)((s, stopped) => s.left.toOption.orElse(stopped))
        .distinct
        .map(_.map(message => Callout(_.variant := "danger")(cls := "train-error", message))),
      child.maybe <-- canTrain.map(Option.when(_)(results(state.signal.changes.collect { case Right(s) => s }.startWith(state.now().toOption.get)))),
      explanation()
    )
  end render

  private def sizeInput(index: String, inputs: Var[Inputs]): HtmlElement =
    Input(_.label := s"Size of $index", _.tpe := "number", _.min := "1", _.max := "50")(
      cls := s"train-size-$index",
      value := inputs.now().sizes.getOrElse(index, Training.defaultSize).toString,
      onInput.mapToValue.map(_.toIntOption).collect { case Some(n) if n >= 1 && n <= 50 => n } --> (n => inputs.update(in => in.copy(sizes = in.sizes.updated(index, n))))
    )

  // ── Explanation ───────────────────────────────────────────────────────────

  private def maths(ascii: String): HtmlElement =
    mathlify.AsciiMath.translate(ascii).fold(_ => span(ascii), mathlify.LaminarRenderer.renderInline)

  private def explanation(): HtmlElement =
    def row(name: String, count: String, purpose: String) = tr(td(maths(name)), td(count), td(purpose))

    div(
      cls := "train-explanation",
      h2("What is the network doing?"),
      p("This is about the network and data that the page starts with. It has two layers: four hidden units, and then one output. For a single row, without the i, they are:"),
      div(cls := "rendered-math", maths("h_k = tanh(sum_j W_kj x_j + b_k)"), maths("p = sum_k v_k h_k + c")),
      h3("What each parameter is for"),
      div(
        cls := "train-scroll",
        table(
          cls := "train-purposes",
          thead(tr(th("Parameter"), th("Numbers"), th("Purpose"))),
          tbody(
            row("W_kj", "4 × 2 = 8", "What each unit looks for. Row k says how strongly unit k responds to each input."),
            row(
              "b_k",
              "4",
              "Where each unit switches over. It shifts the point where tanh goes from -1 to 1. Without it, every unit would output 0 when both inputs are 0."
            ),
            row("v_k", "4", "How much each unit counts towards the answer, and in which direction."),
            row("c", "1", "The baseline: the prediction if every unit outputs 0.")
          )
        )
      ),
      p(
        "Picture each unit drawing a soft line across the square of possible inputs. W sets its angle and how sharp it is, and b its position. Then v and c combine the four lines into an answer."
      ),
      h3("Why there is a hidden layer"),
      p(
        "The data is \"exclusive or\": the answer is 1 if exactly one input is 1. No single straight line separates the ones from the zeros. ",
        "Without the hidden layer, the best that the formula can do is to predict 0.5 for every row, which gives a loss of 4 × 0.5² = 1. ",
        "The loss often pauses near 1 for that reason, before the units find something better."
      ),
      h3("Is it overfitting?"),
      p(
        "There are 17 parameters and only 4 rows, so the network can simply memorise the answers, and it does: the loss goes to practically 0. ",
        "But overfitting means doing well on the training data and badly on new data. These four rows are every possible input to exclusive or, and they have no noise, so there is no new data to get wrong."
      ),
      p(
        "Between the rows it is a different story. Nothing in the data says what the answer should be when both inputs are 0.5, so what the network predicts there depends on the random start."
      ),
      p(
        "This page can't show real overfitting, because it only makes predictions for the rows that it was trained on. To see it, you would hold back some rows and compare the loss on those."
      ),
      h3("Things to try"),
      ul(
        li(strong("Set the size of k to 1."), " It can't solve the problem, because one unit draws only one line."),
        li(
          strong("Set the size of k to 2."),
          " Two lines are enough, but the first random start gets stuck at a loss of about 0.5. Choose a new random start and run it again, and it learns. In 1,000 random starts, about 1 in 20 got stuck with two units, and none with four. That is what the spare units are for."
        ),
        li(strong("Remove the hidden layer."), " The loss settles at 1.", pre(withoutHidden)),
        li(
          strong("Add another layer."),
          " Number the names to tell the layers apart: h1, W1 and b1 belong to the first layer, and h2, W2 and b2 to the second.",
          pre(withTwoHidden)
        )
      )
    )
  end explanation

  private val withoutHidden =
    """p_i = sum_j w_j x_ij + c
      |L = sum_i (p_i - y_i)^2""".stripMargin

  private val withTwoHidden =
    """h1_ik = tanh(sum_j W1_kj x_ij + b1_k)
      |h2_im = tanh(sum_k W2_mk h1_ik + b2_m)
      |p_i = sum_m v_m h2_im + c
      |L = sum_i (p_i - y_i)^2""".stripMargin

  // ── Results ───────────────────────────────────────────────────────────────

  private def results(state: Signal[State]): HtmlElement =
    div(
      cls := "cards-grid train-results",
      Card(_.withHeader := true)(
        cls := "expression-card",
        div(slot := "header", span("Loss")),
        p(
          "After ",
          strong(cls := "train-steps", child.text <-- state.map(_.steps.toString)),
          " steps, the loss is ",
          strong(cls := "train-loss-value", child.text <-- state.map(s => fmt(s.loss)))
        ),
        LossChart.render(state.map(_.losses), fmt)
      ),
      Card(_.withHeader := true)(
        cls := "expression-card",
        div(slot := "header", span("Layers")),
        // Only the numbers change while training
        children <-- state.map(_.problem).distinct.map(problem => problem.layers.indices.toList.map(layer(problem, _, state)))
      ),
      Card(_.withHeader := true)(
        cls := "expression-card",
        div(slot := "header", span("What happens to each row")),
        child <-- state.map(rowTable)
      )
    )

  private def layer(problem: Training.Problem, n: Int, state: Signal[State]): HtmlElement =
    val layer = problem.layers(n)
    val isLoss = n == problem.layers.size - 1
    val kind =
      if isLoss then "Loss"
      else if layer.trains.isEmpty then "Step"
      else s"Layer ${problem.layers.take(n + 1).count(_.trains.nonEmpty)}"
    val written = layer.line.name.map(name => name + (if layer.line.indices.isEmpty then "" else layer.line.indices.mkString("_", "", "")))

    def describe(s: State): String =
      val shape = s.values.lift(n).fold(List.empty[Int])(_.shape.toList)
      val each = shape.zipWithIndex.collect { case (size, k) if !layer.rowAxis.contains(k) => size }
      val numbers = if each.product == 1 then "One number" else s"${each.mkString(" × ")} numbers"
      val count = layer.trains.flatMap(s.parameters.get).map(_.numel).sum
      List(
        Some(numbers + (if layer.rowAxis.isDefined then " for each row" else "")),
        Option.when(layer.uses.nonEmpty)(s"made from ${layer.uses.mkString(" and ")}"),
        Option.when(count > 0)(s"using $count ${if count == 1 then "parameter" else "parameters"}")
      ).flatten.mkString(", ") + "."
    end describe

    div(
      cls := "train-layer",
      dataAttr("layer") := kind,
      h3(kind, written.map(w => span(cls := "train-layer-name", maths(w)))),
      p(cls := "train-note", child.text <-- state.map(describe)),
      div(
        cls := "train-parameters",
        children <-- state.map(s => layer.trains.flatMap(name => s.parameters.get(name).map(a => parameter(name, problem.indices.get(name), a.shape.toList, a.toArray))))
      )
    )
  end layer

  /** Each row on its way through the network. The last result with one number for each row is the prediction. */
  private def rowTable(state: State): HtmlElement =
    val data = state.problem.data
    val results = state.perRow
    val prediction = results.lastOption.collect { case List(one) => one }
    val hidden = (if prediction.isDefined then results.init else results).flatten
    val shown = hidden.take(maxColumnsShown)
    def number(v: Double) = if v.abs < 0.001 then "0.000" else fmt(v)
    div(
      div(
        cls := "train-scroll",
        table(
          cls := "train-table train-predictions",
          thead(
            tr(
              (1 to data.inputs).map(j => th(label(Training.Label("x", Some(j))))),
              shown.map((name, _) => th(label(name))),
              prediction.map((name, _) => th(label(name))),
              th("y")
            )
          ),
          tbody(data.rows.zipWithIndex.take(maxRowsShown).map { (row, i) =>
            tr(
              row.init.map(v => td(plain(v))),
              shown.map((_, values) => td(cls := "train-hidden", number(values(i)))),
              prediction.map((_, values) => td(cls := "train-predicted", number(values(i)))),
              td(plain(row.last))
            )
          })
        )
      ),
      Option.when(prediction.isEmpty)(p(cls := "train-note", "To see predictions here, give them a line of their own above the loss, such as p_i = …")),
      Option.when(hidden.size > shown.size)(p(cls := "train-note", s"The first ${shown.size} of ${hidden.size} hidden numbers.")),
      Option.when(data.rows.size > maxRowsShown)(p(cls := "train-note", s"The first $maxRowsShown of ${data.rows.size} rows."))
    )
  end rowTable

  private def label(l: Training.Label): HtmlElement = span(IndexView.nameOf(l.name), l.position.map(k => sub(k.toString)))

  /** A number as it was pasted, such as 1 rather than 1.0. */
  private def plain(v: Double): String = if v.isWhole && v.abs < 1e9 then v.toLong.toString else v.toString

  /** The first index goes down the table, and the second goes across. */
  private def parameter(name: String, indices: Option[String], shape: List[Int], values: Array[Double]): HtmlElement =
    val rows = shape.headOption.getOrElse(1)
    div(
      cls := "train-parameter",
      dataAttr("parameter") := name,
      span(cls := "train-parameter-name", IndexView.nameOf(name), indices.map(sub(_))),
      if shape.size <= 2 then table(cls := "train-table", tbody((0 until rows).map(r => tr((r until values.length by rows).map(at => td(fmt(values(at))))))))
      else span(s"${shape.mkString(" × ")} numbers")
    )
  end parameter
end TrainPage
