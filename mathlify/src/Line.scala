package mathlify

import Core.*

/** One step of a calculation, such as `h_k = tanh(sum_j W_kj x_j)`. Later lines can use its name.
  *
  * @param indices
  *   the indices of the result, in the order written on the left. They only have a meaning within the line: another can use the same tensor as `h_m`.
  */
case class Line(name: Option[String], indices: List[String], expr: Core):
  /** The axes of the result. */
  def axes: List[Axis] = indices.map(Axis(_))
end Line

object Line:

  /** An expression without a name. */
  def apply(expr: Core): Line = Line(None, freeAxes(expr).map(_.name), expr)

  /** One calculation per line of text. The left side can be left out where the name isn't needed. Errors say which line they are about if there are several. */
  def parse(text: String): Either[String, List[Line]] =
    val lines = text.linesIterator.map(_.trim).filter(_.nonEmpty).toList
    lines.zipWithIndex
      .foldLeft[Either[String, List[Line]]](Right(Nil)) { case (acc, (line, n)) => acc.flatMap(done => within(n, lines.size)(parseLine(line)).map(done :+ _)) }
      .flatMap(all => check(all).map(_ => all))
  end parse

  /** The variables that the lines use but don't define, in order of first appearance. */
  def freeVars(lines: List[Line]): List[String] = lines.flatMap(line => Core.freeVars(line.expr)).distinct.filterNot(lines.flatMap(_.name).contains)

  /** Say which line an error is about. */
  private[mathlify] def within[A](n: Int, count: Int)(result: Either[String, A]): Either[String, A] =
    if count == 1 then result else result.left.map(m => s"Line ${n + 1}: $m")

  /** Check that there are lines, and that each name is defined once and before it is used. */
  private[mathlify] def check(lines: List[Line]): Either[String, Unit] =
    val names = lines.map(_.name)
    val problems = lines.zipWithIndex.map { (line, n) =>
      val twice = line.name.filter(name => names.take(n).contains(Some(name))).map(name => s"$name is already defined")
      val early = Core.freeVars(line.expr).find(v => names.drop(n).contains(Some(v))).map(v => s"$v is used before it is defined")
      within(n, lines.size)(twice.orElse(early).toLeft(()))
    }
    if lines.isEmpty then Left("There is no formula") else problems.find(_.isLeft).getOrElse(Right(()))
    end if
  end check

  private def parseLine(text: String): Either[String, Line] =
    def core(text: String) = AsciiMath.translate(text).flatMap(Core.elaborate(_))
    text.split("=", -1).map(_.trim).toList match
      case List(right)       => core(right).map(Line(_))
      case List(left, right) =>
        for
          target <- core(left).left.map(m => s"Left of the =: $m")
          (name, indices) <- target match
            case Var(name)           => Right(name -> Nil)
            case Indexed(name, axes) => Right(name -> axes.map(_.name))
            case _                   => Left("The left of the = should be a name, such as C_ik")
          expr <- core(right)
          _ <- checkIndices(name, indices, freeAxes(expr).map(_.name)).toLeft(())
        yield Line(Some(name), indices, expr)
      case _ => Left("There should be only one = on a line")
    end match
  end parseLine

  private def checkIndices(name: String, left: List[String], right: List[String]): Option[String] =
    def missing = right.find(!left.contains(_)).map(i => s"$i is only on the right. Either sum over it, or add it to the left: ${name}_${(left :+ i).mkString}")
    def extra = left.find(!right.contains(_)).map(i => s"$i is on the left, but nothing on the right has it")
    def repeated = left.diff(left.distinct).headOption.map(i => s"$i is on the left twice")
    repeated.orElse(missing).orElse(extra)
  end checkIndices
end Line
