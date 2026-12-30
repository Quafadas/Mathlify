package mathlify

import Core.*

/** Writes a formula as LaTeX, for tools that can't show MathML. As in the MathML, the number of a name is raised in brackets: `W1_kj` is a W with the indices k and j, of layer 1.
  *
  * Greek letters are written as they are, which MathJax and KaTeX can read.
  */
object LatexSerializer:

  def write(expr: Core): String = sum(expr)

  /** `C_{i k} = \sum_{j} A_{i j} B_{j k}`, or only the right side if the line has no name. */
  def write(line: Line): String = line.name.fold("")(name => s"${indexed(name, line.indices)} = ") + write(line.expr)

  /** A name with its indices. */
  def indexed(name: String, indices: List[String]): String =
    val Name(base, number, sub) = Name.of(name)
    val below = sub.toList ++ Option.when(indices.nonEmpty)(indices.mkString(" "))
    val letters = if base.length > 1 then s"\\mathit{$base}" else base
    letters + (if below.isEmpty then "" else below.mkString("_{", ", ", "}")) + number.fold("")(n => s"^{($n)}")
  end indexed

  /** @param number
    *   that of a layer, usually
    * @param sub
    *   a number or word below the name, as LaTeX
    */
  private case class Name(base: String, number: Option[String], sub: Option[String])
  private object Name:
    private val Numbered = """([^\d_]+)(\d+)""".r
    // Layer 2 calls its x1 x1_2, its x_1 x_1_2, and its x_max x_max2
    private val NumberedTwice = """([^\d_]+)_?(\d+)_(\d+)""".r
    private val Digits = """([^\d_]+)_(\d+)""".r
    private val Word = """([^\d_]+)_([^\d_]+)(\d*)""".r

    def of(name: String): Name = name match
      case Numbered(base, number)           => Name(base, Some(number), None)
      case NumberedTwice(base, sub, number) => Name(base, Some(number), Some(sub))
      case Digits(base, sub)                => Name(base, None, Some(sub))
      case Word(base, word, number)         => Name(base, Some(number).filter(_.nonEmpty), Some(s"\\text{$word}"))
      case _                                => Name(name.replace("_", "\\_"), None, None)
  end Name

  // ── Precedence ────────────────────────────────────────────────────────────
  // As in AsciiMathSerializer, except that fractions, roots and powers need fewer brackets

  private def around(open: String, e: Core, close: String): String = s"\\left$open${sum(e)}\\right$close"
  private def brackets(e: Core): String = around("(", e, ")")

  private def sum(e: Core): String = e match
    case Binary(BinaryOp.Add, l, r) => s"${sum(l)} + ${term(r)}"
    case Binary(BinaryOp.Sub, l, r) => s"${sum(l)} - ${term(r)}"
    case _                          => product(e)

  /** What is added or subtracted. */
  private def term(e: Core): String =
    val text = product(e)
    if text.startsWith("-") then s"\\left($text\\right)" else text
    end if
  end term

  /** What a sum adds up, which ends at the next + or -. */
  private def product(e: Core): String = e match
    case SumOver(_, _) =>
      val (axes, body) = nestedSums(e)
      s"\\sum_{${axes.map(_.name).mkString(" ")}} ${product(body)}"
    case Binary(BinaryOp.Mul, l, r) =>
      val left = l match
        case SumOver(_, _) => brackets(l)
        case _             => product(l)
      val right = factor(r)
      if right.head.isDigit then s"$left \\cdot $right" else s"$left $right"
      end if
    case Unary(UnaryOp.Neg, arg) => s"-${factor(arg)}"
    case _                       => factor(e)

  private def nestedSums(e: Core): (List[Axis], Core) = e match
    case SumOver(axis, body) =>
      val (axes, inner) = nestedSums(body)
      (axis :: axes, inner)
    case _ => (Nil, e)

  private def factor(e: Core): String = e match
    case Unary(op, arg) if op != UnaryOp.Neg  => function(op, arg)
    case Binary(BinaryOp.Min, l, r)           => s"\\min\\left(${sum(l)}, ${sum(r)}\\right)"
    case Binary(BinaryOp.Max, l, r)           => s"\\max\\left(${sum(l)}, ${sum(r)}\\right)"
    case Binary(BinaryOp.Mod, l, r)           => s"\\operatorname{mod}\\left(${sum(l)}, ${sum(r)}\\right)"
    case Binary(BinaryOp.Div, l, r)           => s"\\frac{${sum(l)}}{${sum(r)}}"
    case Binary(BinaryOp.Pow, base, exponent) => s"${powerBase(base)}^{${sum(exponent)}}"
    case _                                    => atom(e)

  private def function(op: UnaryOp, arg: Core): String = op match
    case UnaryOp.Sqrt  => s"\\sqrt{${sum(arg)}}"
    case UnaryOp.Abs   => around("|", arg, "|")
    case UnaryOp.Norm  => around("\\|", arg, "\\|")
    case UnaryOp.Floor => around("\\lfloor ", arg, "\\rfloor ").trim
    case UnaryOp.Ceil  => around("\\lceil ", arg, "\\rceil ").trim
    case UnaryOp.Sign  => s"\\operatorname{sgn}${brackets(arg)}"
    case _             => s"\\${op.name}${brackets(arg)}"

  /** The number of a layer is raised too, so it needs brackets to keep it apart from a power. */
  private def powerBase(e: Core): String =
    val text = atom(e)
    if text.contains("^") && !text.startsWith("\\left") then s"\\left($text\\right)" else text
    end if
  end powerBase

  private def atom(e: Core): String = e match
    case Lit(v) if v == math.E       => "e"
    case Lit(v) if v == math.Pi      => "\\pi"
    case Lit(v) if v.isPosInfinity   => "\\infty"
    case Lit(v) if v >= 0 || v.isNaN => AsciiMathSerializer.write(e)
    case Lit(v)                      => s"\\left(-${atom(Lit(-v))}\\right)"
    case Var(name)                   => indexed(name, Nil)
    case Indexed(name, axes)         => indexed(name, axes.map(_.name))
    case Count(axes)                 => s"\\operatorname{count}_{${axes.map(_.name).mkString(" ")}}"
    case Lookup(name, at)            =>
      val places = at.map {
        case Position.Along(axis)    => axis.name
        case Position.From(by, axes) => indexed(by, axes.map(_.name))
      }
      indexed(name, List(places.mkString(", ")))
    case Index(base, by) if by.length == 1 => indexed(base, List(by))
    case Index(base, by)                   => indexed(base, List(s"\\text{$by}"))
    case _                                 => brackets(e)
end LatexSerializer
