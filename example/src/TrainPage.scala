package mathlify.example

import com.raquo.laminar.api.L.*
import io.github.nguyenyou.webawesome.laminar.*
import org.scalajs.dom
import Training.State
import vecxt.all.toArray

/** Train a small neural network, written as a formula, on pasted data. */
object TrainPage:

  private case class Inputs(data: String, loss: String, prediction: String, sizes: Map[String, Int], seed: Int)

  private val defaults = Inputs(
    data = "0, 0, 0\n0, 1, 1\n1, 0, 1\n1, 1, 0",
    loss = "sum_i (sum_k v_k tanh(sum_j W_kj x_ij + b_k) + c - y_i)^2",
    prediction = "sum_k v_k tanh(sum_j W_kj x_ij + b_k) + c",
    sizes = Map.empty,
    seed = 1
  )

  private val stepsPerRun = 2000
  private val maxRowsShown = 50

  private def start(in: Inputs): Either[String, State] =
    for
      data <- Training.parseData(in.data).left.map(m => s"Data: $m")
      loss <- Training.parseFormula(in.loss).left.map(m => s"Loss: $m")
      prediction <- Training.parseFormula(in.prediction).left.map(m => s"Prediction: $m")
      state <- Training.start(data, loss, prediction, in.sizes, in.seed)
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
        "Paste some data, write a loss as a formula, and use its gradient to train the parameters. ",
        "In the formula, x_ij is input j of row i and y_i is the answer for row i. Every other letter is a parameter, which starts out random."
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
          div(slot := "header", span("Formulas")),
          formula("Loss", "train-loss", inputs.signal.map(_.loss).distinct, v => inputs.update(_.copy(loss = v))),
          formula("Prediction for row i", "train-prediction", inputs.signal.map(_.prediction).distinct, v => inputs.update(_.copy(prediction = v))),
          p(cls := "train-note", "Training only uses the loss. The prediction is for the table below, so if you change one, change the other to match.")
        )
      ),
      child.maybe <-- state.signal
        .combineWithFn(problem.signal)((s, stopped) => s.left.toOption.orElse(stopped))
        .distinct
        .map(_.map(message => Callout(_.variant := "danger")(cls := "train-error", message))),
      child.maybe <-- canTrain.map(Option.when(_)(results(state.signal.changes.collect { case Right(s) => s }.startWith(state.now().toOption.get))))
    )
  end render

  private def sizeInput(index: String, inputs: Var[Inputs]): HtmlElement =
    Input(_.label := s"Size of $index", _.tpe := "number", _.min := "1", _.max := "50")(
      cls := s"train-size-$index",
      value := inputs.now().sizes.getOrElse(index, Training.defaultSize).toString,
      onInput.mapToValue.map(_.toIntOption).collect { case Some(n) if n >= 1 && n <= 50 => n } --> (n => inputs.update(in => in.copy(sizes = in.sizes.updated(index, n))))
    )

  private def formula(name: String, className: String, text: Signal[String], update: String => Unit): HtmlElement =
    div(
      cls := className,
      Textarea(_.label := name, _.rows := 2)(value <-- text, onInput.mapToValue --> update),
      div(cls := "rendered-math", child <-- text.map(mathlify.AsciiMath.translate(_).fold(_ => span("…"): HtmlElement, mathlify.LaminarRenderer.render)))
    )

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
        div(slot := "header", span("Predictions")),
        child <-- state.map(predictionTable)
      ),
      Card(_.withHeader := true)(
        div(slot := "header", span("Parameters")),
        children <-- state.map(s => s.parameters.toList.sortBy(_._1).map((name, a) => parameter(name, s.problem.indices.get(name), a.shape.toList, a.toArray)))
      )
    )

  private def predictionTable(state: State): HtmlElement =
    val data = state.problem.data
    div(
      cls := "train-scroll",
      table(
        cls := "train-table train-predictions",
        thead(tr((1 to data.inputs).map(j => th(if data.inputs == 1 then "x" else s"x$j")), th("y"), th("prediction"))),
        tbody(
          data.rows
            .zip(state.predictions)
            .take(maxRowsShown)
            .map((row, p) => tr(row.map(v => td(plain(v))), td(cls := "train-predicted", if p.abs < 0.001 then "0.000" else fmt(p))))
        )
      ),
      Option.when(data.rows.size > maxRowsShown)(p(cls := "train-note", s"The first $maxRowsShown of ${data.rows.size} rows."))
    )
  end predictionTable

  /** A number as it was pasted, such as 1 rather than 1.0. */
  private def plain(v: Double): String = if v.isWhole && v.abs < 1e9 then v.toLong.toString else v.toString

  /** The first index goes down the table, and the second goes across. */
  private def parameter(name: String, indices: Option[String], shape: List[Int], values: Array[Double]): HtmlElement =
    val rows = shape.headOption.getOrElse(1)
    div(
      cls := "train-parameter",
      dataAttr("parameter") := name,
      span(cls := "train-parameter-name", name, indices.map(sub(_))),
      if shape.size <= 2 then table(cls := "train-table", tbody((0 until rows).map(r => tr((r until values.length by rows).map(at => td(fmt(values(at))))))))
      else span(s"${shape.mkString(" × ")} numbers")
    )
  end parameter
end TrainPage
