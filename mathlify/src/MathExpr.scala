package mathlify

sealed trait MathExpr[+A]

object MathExpr:
  /** Matches a numbered name, such as `W1`, giving its letters and its number. It is written with the number raised, in brackets. */
  private[mathlify] object Numbered:
    def unapply(e: MathExpr[Any]): Option[(String, String)] = e match
      case Symbol(name) =>
        val letters = name.takeWhile(_.isLetter)
        val number = name.substring(letters.length)
        Option.when(letters.nonEmpty && number.nonEmpty && number.forall(c => c >= '0' && c <= '9'))((letters, number))
      case _ => None
  end Numbered

  // Atoms
  case class Number[A](value: A) extends MathExpr[A]
  case class Symbol(name: String) extends MathExpr[Nothing]
  case class Constant(name: String) extends MathExpr[Nothing]

  // Operators
  case class Add[A](lhs: MathExpr[A], rhs: MathExpr[A]) extends MathExpr[A]
  case class Sub[A](lhs: MathExpr[A], rhs: MathExpr[A]) extends MathExpr[A]
  case class Mul[A](lhs: MathExpr[A], rhs: MathExpr[A]) extends MathExpr[A]
  case class Div[A](lhs: MathExpr[A], rhs: MathExpr[A]) extends MathExpr[A]
  case class Pow[A](base: MathExpr[A], exponent: MathExpr[A]) extends MathExpr[A]
  case class Neg[A](expr: MathExpr[A]) extends MathExpr[A]

  // Structures
  case class FunctionCall[A](name: String, args: List[MathExpr[A]]) extends MathExpr[A]
  case class Fraction[A](numerator: MathExpr[A], denominator: MathExpr[A]) extends MathExpr[A]
  case class Root[A](degree: Option[MathExpr[A]], radicand: MathExpr[A]) extends MathExpr[A]
  case class Sum[A](index: MathExpr[A], lower: MathExpr[A], upper: MathExpr[A], body: MathExpr[A]) extends MathExpr[A]
  case class Integral[A](variable: MathExpr[A], lower: MathExpr[A], upper: MathExpr[A], body: MathExpr[A]) extends MathExpr[A]
  case class Group[A](expr: MathExpr[A]) extends MathExpr[A]

  // Collections
  case class MathVector[A](elements: List[MathExpr[A]]) extends MathExpr[A]
  case class Matrix[A](
      elements: List[MathExpr[A]],
      rows: Int,
      cols: Int,
      rowStride: Int,
      colStride: Int,
      offset: Int
  ) extends MathExpr[A]

  // Annotations
  case class Subscript[A](base: MathExpr[A], sub: MathExpr[A]) extends MathExpr[A]
  case class Superscript[A](base: MathExpr[A], sup: MathExpr[A]) extends MathExpr[A]

  // AsciiMath-specific nodes
  case class Operator(symbol: String) extends MathExpr[Nothing]
  case class ExprSeq[A](exprs: List[MathExpr[A]]) extends MathExpr[A]
  case class Over[A](base: MathExpr[A], top: MathExpr[A]) extends MathExpr[A]
  case class Under[A](base: MathExpr[A], bottom: MathExpr[A]) extends MathExpr[A]
  case class SubSup[A](base: MathExpr[A], sub: MathExpr[A], sup: MathExpr[A]) extends MathExpr[A]
  case class Style[A](variant: String, content: MathExpr[A]) extends MathExpr[A]
  case class TextNode(content: String) extends MathExpr[Nothing]
  case class BracketGroup[A](open: String, close: String, content: MathExpr[A]) extends MathExpr[A]
  case class Enclose[A](notation: String, content: MathExpr[A]) extends MathExpr[A]
  case class Color[A](color: String, content: MathExpr[A]) extends MathExpr[A]

  // Absolute value, norm, floor and ceiling: these change the value, unlike ( ), [ ] and { }.
  private val meaningfulDelimiters = Set("|", "∣", "∥", "⌊", "⌋", "⌈", "⌉")

  /** True if the delimiters denote an operation, such as `|x|`, rather than plain grouping. */
  private[mathlify] def isMeaningfulBracket(open: String, close: String): Boolean =
    meaningfulDelimiters(open) || meaningfulDelimiters(close)

  /** Functions written with delimiters. Both parsers represent `abs(x)` as `BracketGroup("|", "|", x)`, and so on. */
  private[mathlify] val delimitedFunctions: Map[String, (String, String)] =
    Map("abs" -> ("|", "|"), "norm" -> ("∥", "∥"), "floor" -> ("⌊", "⌋"), "ceil" -> ("⌈", "⌉"))

  private val functionOfDelimiters: Map[(String, String), String] =
    delimitedFunctions.map(_.swap) + (("∣", "∣") -> "abs") // `|x|` uses a different bar from `abs(x)`

  /** The function that a matching pair of delimiters denotes, e.g. `floor` for ⌊ ⌋. */
  private[mathlify] def delimiterFunction(open: String, close: String): Option[String] =
    functionOfDelimiters.get((open, close))
end MathExpr

/** Convenience alias for the common Double-specialised AST. */
type MathExprD = MathExpr[Double]
