package mathlify.example

import com.raquo.laminar.api.L.*

/** A line chart of the loss at each step. */
object LossChart:
  private val (width, height) = (640.0, 240.0)
  private val (left, right, top, bottom) = (56.0, 16.0, 12.0, 36.0)
  private val maxPoints = 300

  /** Round numbers from 0 to at least `max`. */
  private def ticks(max: Double, whole: Boolean): List[Double] =
    val rough = (if max > 0 then max else 1.0) / 4
    val magnitude = math.pow(10, math.floor(math.log10(rough)))
    val nice = List(1.0, 2.0, 5.0, 10.0).map(_ * magnitude).find(_ >= rough * 0.999).getOrElse(rough)
    val step = if whole then math.max(1.0, nice) else nice
    (0 to math.ceil(max / step - 1e-9).toInt.max(1)).toList.map(_ * step)
  end ticks

  private def label(v: Double): String =
    if v == 0 then "0"
    else if v.abs >= 1e6 || v.abs < 1e-3 then f"$v%.0e"
    else BigDecimal(v).round(java.math.MathContext(3)).bigDecimal.stripTrailingZeros.toPlainString

  def render(losses: Signal[Vector[Double]], fmt: Double => String): HtmlElement =
    val hovered = Var(Option.empty[Double]) // how far across the plot the pointer is, from 0 to 1

    def drawing(values: Vector[Double]) =
      val last = values.size - 1
      val xTicks = ticks(last.toDouble, whole = true)
      val yTicks = ticks(values.max, whole = false)
      val xMax = math.max(last, 1).toDouble
      def x(step: Double) = left + step / xMax * (width - left - right)
      def y(loss: Double) = height - bottom - loss.max(0) / yTicks.last * (height - top - bottom)
      val every = math.max(1, last / maxPoints)
      val shown = ((0 to last by every).toList :+ last).distinct
      val points = shown.map(i => f"${x(i)}%.1f,${y(values(i))}%.1f").mkString(" ")

      List(
        svg.g(
          yTicks.map(t =>
            svg.g(
              svg.line(svg.cls := "loss-grid", svg.x1 := left.toString, svg.x2 := (width - right).toString, svg.y1 := y(t).toString, svg.y2 := y(t).toString),
              svg.text(svg.cls := "loss-tick", svg.x := (left - 8).toString, svg.y := (y(t) + 4).toString, svg.textAnchor := "end", label(t))
            )
          ),
          xTicks
            .filter(_ <= xMax)
            .map(t => svg.text(svg.cls := "loss-tick", svg.x := x(t).toString, svg.y := (height - bottom + 16).toString, svg.textAnchor := "middle", label(t))),
          svg.text(svg.cls := "loss-tick", svg.x := ((left + width - right) / 2).toString, svg.y := (height - 4).toString, svg.textAnchor := "middle", "step")
        ),
        svg.polyline(svg.cls := "loss-line", svg.points := points),
        svg.circle(svg.cls := "loss-dot", svg.cx := x(last).toString, svg.cy := y(values.last).toString, svg.r := "4"),
        svg.g(child.maybe <-- hovered.signal.map(_.map { at =>
          val i = math.round(at * xMax).toInt.max(0).min(last)
          svg.g(
            svg.line(svg.cls := "loss-crosshair", svg.x1 := x(i).toString, svg.x2 := x(i).toString, svg.y1 := top.toString, svg.y2 := (height - bottom).toString),
            svg.circle(svg.cls := "loss-dot", svg.cx := x(i).toString, svg.cy := y(values(i)).toString, svg.r := "4"),
            svg.text(
              svg.cls := "loss-tooltip",
              svg.x := (x(i) + (if at > 0.7 then -8 else 8)).toString,
              svg.y := (top + 12).toString,
              svg.textAnchor := (if at > 0.7 then "end" else "start"),
              svg.tspan(svg.cls := "loss-tooltip-value", fmt(values(i))),
              s" at step $i"
            )
          )
        }))
      )
    end drawing

    div(
      cls := "loss-chart",
      svg.svg(
        svg.viewBox := s"0 0 ${width.toInt} ${height.toInt}",
        svg.role := "img",
        aria.label := "The loss at each step. The same numbers are in the table below.",
        onPointerMove --> { e =>
          val box = e.currentTarget.asInstanceOf[org.scalajs.dom.Element].getBoundingClientRect()
          hovered.set(Some((((e.clientX - box.left) / box.width * width - left) / (width - left - right)).max(0).min(1)))
        },
        onPointerLeave --> (_ => hovered.set(None)),
        children <-- losses.map(drawing)
      ),
      detailsTag(
        summaryTag("Show as a table"),
        table(
          cls := "train-table",
          thead(tr(th("step"), th("loss"))),
          tbody(children <-- losses.map { values =>
            val last = values.size - 1
            (0 to 10).map(_ * last / 10).distinct.map(i => tr(td(i.toString), td(fmt(values(i)))))
          })
        )
      )
    )
  end render
end LossChart
