package mathlify

import Core.*

/** Writes a formula as AsciiMath, with only the brackets that it needs. Reading the result with [[AsciiMath.translate]] and [[Core.elaborate]] gives the same formula again.
  *
  * What the reader has already simplified stays that way: a cube root is written as a power, and `n!` as `Gamma(n + 1)`. A name that AsciiMath can't express, such as `rate`, is
  * written as it is.
  */
object AsciiMathSerializer:

  def write(expr: Core): String = sum(expr)

  /** `C_ik = sum_j A_ij B_jk`, or only the right side if the line has no name. */
  def write(line: Line): String = line.name.fold("")(name => s"${indexed(name, line.indices)} = ") + write(line.expr)

  /** A name with its indices, such as `C_ik`. */
  def indexed(name: String, indices: List[String]): String =
    if indices.isEmpty then variable(name) else s"${variable(name)}_${together(indices).getOrElse(indices.mkString("(", ", ", ")"))}"

  // `text` marks a subscript that is a word and not several indices
  private def variable(name: String): String = name.split("_", 2).toList match
    case List(base, sub) if sub.nonEmpty && sub.forall(_.isLetter) => s"${base}_text($sub)"
    case _                                                         => name

  /** `ij`, unless the letters would be read as something else, such as p and i as π. */
  private def together(indices: List[String]): Option[String] = Some(indices.mkString).filter(AsciiMath.indexNames(_) == indices)

  // ── Precedence ────────────────────────────────────────────────────────────
  // Each of these writes what the grammar allows in one position, and puts anything else in brackets.

  private def brackets(e: Core): String = s"(${sum(e)})"

  private def sum(e: Core): String = e match
    case Binary(BinaryOp.Add, l, r) => s"${sum(l)} + ${term(r)}"
    case Binary(BinaryOp.Sub, l, r) => s"${sum(l)} - ${term(r)}"
    case _                          => product(e)

  /** What is added or subtracted. */
  private def term(e: Core): String =
    val text = product(e)
    if text.startsWith("-") then s"($text)" else text
    end if
  end term

  /** What a sum adds up, which ends at the next + or -. */
  private def product(e: Core): String = e match
    case SumOver(_, _) =>
      val (axes, body) = nestedSums(e)
      val names = axes.map(_.name)
      val over = names match
        case List(name) if name.length == 1 && name.head < 128 => name
        case _                                                 => together(names).fold(names.mkString("(", ", ", ")"))(all => s"($all)")
      s"sum_$over ${product(body)}"
    case Binary(BinaryOp.Mul, l, r) =>
      val left = l match
        case SumOver(_, _) => brackets(l)
        case _             => product(l)
      val right = factor(r)
      // `f (x)` is a call, and `x 2` is hard to read
      if right.head.isLetter then s"$left $right" else s"$left * $right"
      end if
    case Unary(UnaryOp.Neg, arg) => s"-${factor(arg)}"
    case _                       => factor(e)

  private def nestedSums(e: Core): (List[Axis], Core) = e match
    case SumOver(axis, body) =>
      val (axes, inner) = nestedSums(body)
      (axis :: axes, inner)
    case _ => (Nil, e)

  private def factor(e: Core): String = e match
    case Unary(op, arg) if op != UnaryOp.Neg                             => s"${op.name}(${sum(arg)})"
    case Binary(op @ (BinaryOp.Min | BinaryOp.Max | BinaryOp.Mod), l, r) => s"${op.toString.toLowerCase}(${sum(l)}, ${sum(r)})"
    case Binary(BinaryOp.Div, l, r)                                      => s"${operand(l)}/${operand(r)}"
    case _                                                               => operand(e)

  /** What can be next to a / without brackets, which binds more tightly than a product: `a b/c` is a times b/c. */
  private def operand(e: Core): String = e match
    case Binary(BinaryOp.Pow, base, exponent) =>
      val power = exponent match
        case Lit(v) if v >= 0 && v.isWhole && !v.isInfinite => number(v)
        case Var(name) if !name.contains("_")               => name
        case _                                              => brackets(exponent)
      s"${atom(base)}^$power"
    case _ => atom(e)

  private def atom(e: Core): String = e match
    case Lit(v) if v >= 0 || v.isNaN => number(v)
    case Lit(v)                      => s"(-${number(-v)})"
    case Var(name)                   => variable(name)
    case Indexed(name, axes)         => indexed(name, axes.map(_.name))
    case Count(axes)                 => indexed("count", axes.map(_.name))
    case Index(base, by)             => s"${base}_$by"
    case Lookup(name, at)            =>
      val places = at.map {
        case Position.Along(axis)    => axis.name
        case Position.From(by, axes) => indexed(by, axes.map(_.name))
      }
      s"${variable(name)}_${places.mkString("[", ", ", "]")}"
    case _ => brackets(e)

  private def number(v: Double): String =
    if v == math.E then "e"
    else if v == math.Pi then "pi"
    else if v.isInfinite then "oo"
    else if v.isWhole && v < 1e15 then v.toLong.toString
    else if v.isNaN then "NaN"
    else BigDecimal(v).bigDecimal.stripTrailingZeros.toPlainString
    end if
  end number
end AsciiMathSerializer
