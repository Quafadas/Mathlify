package mathlify.example

import com.raquo.laminar.api.L.*
import mathlify.Tensor
import IndexNotation.*

/** Shows the tensors of a [[Worksheet]] as tables. Choosing an element of an answer shows how it is calculated. */
object IndexView:

  /** An element of one of the answers. */
  private case class Chosen(line: Int, position: List[Int])

  def render(sheet: Signal[Either[String, Worksheet]]): HtmlElement =
    div(
      cls := "index-view",
      child <-- sheet.map(_.fold(message => div(cls := "index-error", role := "alert", message), worksheet))
    )

  /** A name such as `W1` with its number raised, as in the typeset formula. */
  def nameOf(name: String): HtmlElement =
    val letters = name.takeWhile(_.isLetter)
    val number = name.drop(letters.length)
    if letters.nonEmpty && number.nonEmpty && number.forall(_.isDigit) then span(letters, sup(s"($number)")) else span(name)
    end if
  end nameOf

  /** The formula as typeset maths, one line at a time. */
  def typeset(text: Signal[String]): HtmlElement =
    div(
      cls := "rendered-math index-math",
      children <-- text.map(_.linesIterator.filter(_.trim.nonEmpty).toList.map(line => mathlify.AsciiMath.translate(line).fold(_ => span("…"), mathlify.LaminarRenderer.render)))
    )

  private def worksheet(sheet: Worksheet): HtmlElement =
    val last = sheet.answers.last
    val chosen = Var(Chosen(sheet.answers.size - 1, last.value.shape.map(_ => 0)))
    val used = chosen.signal.map(c => sheet.answers(c.line).used(c.position))

    def input(name: String, value: Tensor.Dense[Double]) =
      tensor(name, sheet.indices(name), value) { (at, text) =>
        td(cls := "index-cell", cls("index-used") <-- used.map(_.contains(name -> at)), text)
      }

    def answer(a: Answer, line: Int) =
      tensor(a.line.label, Option.when(a.line.indices.nonEmpty)(a.line.indices.mkString), a.value) { (at, text) =>
        td(
          cls := "index-cell index-answer",
          cls("index-used") <-- used.map(u => a.line.name.exists(name => u.contains(name -> at))),
          cls("index-chosen") <-- chosen.signal.map(_ == Chosen(line, at)),
          button(
            typ := "button",
            aria.pressed <-- chosen.signal.map(c => (c == Chosen(line, at)).toString),
            text,
            onClick --> (_ => chosen.set(Chosen(line, at)))
          )
        )
      }

    div(
      div(
        cls := "index-tensors",
        sheet.inputs.map(input),
        sheet.answers.zipWithIndex.map((a, line) => div(cls := "index-step", span(cls := "index-arrow", if a.line.name.isDefined then "→" else "="), answer(a, line)))
      ),
      div(cls := "index-explanation", aria.live := "polite", children <-- chosen.signal.map(c => explain(sheet, sheet.answers(c.line), c.position)))
    )
  end worksheet

  /** Anything beyond two axes is shown as several tables. */
  private def tensor(name: String, indices: Option[String], value: Tensor.Dense[Double])(cell: (List[Int], String) => HtmlElement): HtmlElement =
    val outer = value.shape.dropRight(2)
    val (rows, columns) = value.shape.takeRight(2) match
      case List(r, c) => (Some(r), Some(c))
      case List(r)    => (Some(r), None)
      case _          => (None, None)

    def captionOf(before: List[Int]): String =
      before.zipWithIndex.map((n, k) => s"${indices.fold(s"index ${k + 1}")(letters => letters.charAt(k).toString)} = ${n + 1}").mkString(", ")

    def slice(before: List[Int]) =
      table(
        cls := "index-table",
        Option.when(outer.nonEmpty)(
          caption(captionOf(before))
        ),
        columns.map(n => thead(tr(th(), (1 to n).map(c => th(c.toString))))),
        tbody((0 until rows.getOrElse(1)).map { r =>
          tr(
            rows.map(_ => th((r + 1).toString)),
            (0 until columns.getOrElse(1)).map { c =>
              val at = before ++ rows.map(_ => r) ++ columns.map(_ => c)
              cell(at, show(value(at.toVector)))
            }
          )
        })
      )

    div(
      cls := "index-tensor",
      dataAttr("tensor") := name,
      div(cls := "index-name", nameOf(name), indices.map(sub(_))),
      div(cls := "index-shape", if value.shape.isEmpty then "a number" else value.shape.mkString(" × ")),
      positions(outer).map(slice)
    )
  end tensor

  private def positions(shape: List[Int]): List[List[Int]] = shape match
    case Nil          => List(Nil)
    case size :: rest => (0 until size).toList.flatMap(i => positions(rest).map(i :: _))

  private def explain(sheet: Worksheet, answer: Answer, position: List[Int]): List[HtmlElement] =
    val line = answer.line
    val values = (sheet.inputs ++ sheet.answers.flatMap(a => a.line.name.map(_ -> a.value))).toMap
    val pieces = answer.expand(position)
    val result = answer.value(position.toVector)
    def value(e: Piece.Element) = values(e.name)(e.position.toVector)

    def exact(pieces: List[Piece]): Boolean = pieces.forall {
      case e: Piece.Element    => value(e).isWhole
      case Piece.Power(inside) => exact(inside)
      case _                   => true
    }
    val equals = if exact(pieces) && result.isWhole then " = " else " ≈ "

    val letters = pieces.map(write(_, " ")(e => span(nameOf(e.name), subscript(e.position))))
    val numbers = pieces.map(write(_, " × ")(e => span(cls := "index-number", if value(e) < 0 then s"(${show(value(e))})" else show(value(e)))))
    val summed = line.summed.map(name => name -> answer.sizes.collect { case (axis, n) if axis.name == name && axis.binder > 0 => n }.max)

    List(
      p(
        cls := "index-reading",
        if line.indices.isEmpty then "The answer is one number."
        else s"This is the cell where ${line.indices.zip(position).map((i, n) => s"$i = ${n + 1}").mkString(" and ")}.",
        summed.map((i, n) => s" The sum adds up one term for each $i from 1 to $n.")
      ),
      div(cls := "index-letters", nameOf(line.label), subscript(position), " = ", letters),
      div(cls := "index-numbers", nameOf(line.label), subscript(position), equals, numbers, equals, strong(cls := "index-result", show(result)))
    )
  end explain

  private def subscript(position: List[Int]): Option[HtmlElement] =
    Option.when(position.nonEmpty)(sub(position.map(_ + 1).mkString(if position.exists(_ >= 9) then "," else "")))

  private def write(piece: Piece, times: String)(element: Piece.Element => HtmlElement): HtmlElement = piece match
    case Piece.Text(text)      => span(text)
    case Piece.Times           => span(times)
    case e: Piece.Element      => element(e)
    case Piece.Power(exponent) => sup(exponent.map(write(_, times)(element)))
end IndexView
