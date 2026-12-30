package mathlify

import MathExpr.*
import scala.util.boundary
import scala.util.boundary.{break, Label}

object AsciiMath:

  // Sorted longest-first for greedy matching
  val symbolMap: Map[String, AMSym] =
    rawSymbols.map(s => s.input -> s).toMap
  private val sortedNames: Array[String] =
    rawSymbols.map(_.input).toArray.sortBy(-_.length)

  // ── Lexer helpers ─────────────────────────────────────────────────────────

  private def getSymbol(str: String): Option[AMSym] =
    sortedNames.find(str.startsWith).flatMap(symbolMap.get)

  private def skipWS(str: String): String =
    str.dropWhile(_ <= ' ')

  // ── Public entry point ───────────────────────────────────────────────────

  /** Parse all of the input, or explain which part can't be understood. */
  def translate(input: String): Either[String, MathExpr[Double]] =
    boundary:
      val (exprs, rest) = parseExpr(input.trim, rightbracket = false, depth = 0)
      if skipWS(rest).nonEmpty then unexpected(rest)
      end if
      Right(exprs match
        case Nil     => Symbol("")
        case List(e) => e
        case es      => ExprSeq(es))
  end translate

  // ── Errors ───────────────────────────────────────────────────────────────

  /** Where to go with an error. */
  private type Failure = Label[Either[String, MathExpr[Double]]]

  private def fail(message: String)(using Failure): Nothing = break(Left(message))

  /** `rest` starts with something that can't be there. */
  private def unexpected(rest: String)(using Failure): Nothing =
    val s = skipWS(rest)
    val symbol = getSymbol(s).fold(s.take(1))(_.input)
    val hint = symbol match
      case "^" => ". Use brackets for a power of a power, as in x^(y^z)"
      case "_" => ". Write several subscripts together, as in x_ij"
      case _   => ""
    fail(s"Unexpected $symbol at \"$s\"$hint")
  end unexpected

  // ── Grammar: E -> (I (/I)?)*  ─────────────────────────────────────────────

  private def parseExpr(
      str: String,
      rightbracket: Boolean,
      depth: Int
  )(using Failure): (List[MathExpr[Double]], String) =
    var current = str
    var result = List.empty[MathExpr[Double]]
    var continue = true
    while continue do
      current = skipWS(current)
      val sym = getSymbol(current)
      if current.isEmpty
        || sym.exists(s => s.ttype == RIGHTBRACKET && depth > 0)
        || sym.exists(s => s.ttype == LEFTRIGHT && rightbracket)
      then continue = false
      else
        val (nodeOpt, rest0) = parseIexpr(current, depth)
        nodeOpt match
          case None =>
            continue = false
          case Some(node) =>
            val s1 = skipWS(rest0)
            val fracSym = getSymbol(s1)
            if fracSym.exists(s => s.ttype == INFIX && s.input == "/") then
              val rest1 = skipWS(s1.substring(1))
              val (arg2Opt, afterArg2) = parseIexpr(rest1, depth)
              val arg2 = arg2Opt.getOrElse(fail("There is nothing after /"))
              // In log(x)/log(y), the functions are part of the fraction, and not only their arguments
              val (before, top) = result.lastOption.flatMap(applied(_, node)).fold((result, node))((result.init, _))
              val next = if skipWS(afterArg2).startsWith("(") && Core.AppliedFunction.isFunction(arg2) then parseIexpr(afterArg2, depth) else (None, afterArg2)
              val (bottom, rest2) = next._1.flatMap(applied(arg2, _)).fold((arg2, afterArg2))((_, next._2))
              result = before :+ Fraction(stripBrackets(top), stripBrackets(bottom))
              current = rest2
            else
              result = result :+ node
              current = rest0
            end if
        end match
      end if
    end while
    (result, current)
  end parseExpr

  /** `f(x)` or `f(x)^2` as one expression, if f is a known function and the argument is in brackets. */
  private def applied(f: MathExpr[Double], arg: MathExpr[Double]): Option[MathExpr[Double]] =
    val both = List(f, arg)
    Option.when(Core.AppliedFunction.unapply(both).isDefined)(ExprSeq(both))
  end applied

  // ── Grammar: I -> S (_ S (^ S)? | ^ S (_ S)?)?  ─────────────────────────

  /** An I expression, with a factorial sign if one follows. */
  private def parseIexpr(str: String, depth: Int)(using Failure): (Option[MathExpr[Double]], String) =
    val (nodeOpt, rest) = parseScripted(str, depth)
    val s = skipWS(rest)
    nodeOpt match
      case Some(node) if !node.isInstanceOf[Operator] && isFactorialSign(s) => (Some(ExprSeq(List(node, Operator("!")))), s.substring(1))
      case _                                                                => (nodeOpt, rest)
    end match
  end parseIexpr

  /** Not `!=`, `!in` and so on, nor the double factorial `!!`, which is a different function. */
  private def isFactorialSign(s: String): Boolean =
    s.startsWith("!") && !s.startsWith("!!") && getSymbol(s).isEmpty

  private def parseScripted(str: String, depth: Int)(using Failure): (Option[MathExpr[Double]], String) =
    val sym1Opt = getSymbol(skipWS(str))
    val (nodeOpt, rest0) = parseSexpr(str, depth)
    nodeOpt match
      case None       => (None, rest0)
      case Some(node) =>
        val s1 = skipWS(rest0)
        val sym = getSymbol(s1)
        sym match
          case Some(infix) if infix.ttype == INFIX && infix.input != "/" =>
            val rest1 = skipWS(s1.substring(infix.input.length))
            val (arg, rest2) = if infix.input == "_" then parseSubscript(node, rest1, depth) else parseScript("^", rest1, depth)
            val isUO = sym1Opt.exists(s => s.ttype == UNDEROVER || s.ttype == UNARYUNDEROVER)
            if infix.input == "_" then
              // look ahead for optional ^
              val s2 = skipWS(rest2)
              getSymbol(s2) match
                case Some(sup) if sup.input == "^" =>
                  val rest3 = skipWS(s2.substring(1))
                  val (sup0, rest4) = parseScript("^", rest3, depth)
                  // x_i^y_i: the base already has its subscript, so this one is y's
                  val s3 = skipWS(rest4)
                  val (arg2, rest5) =
                    if getSymbol(s3).exists(_.input == "_") then
                      val (sub, rest) = parseSubscript(sup0, skipWS(s3.substring(1)), depth)
                      (Subscript(sup0, sub), rest)
                    else (sup0, rest4)
                  val combined =
                    if isUO then SubSup(node, arg, arg2)
                    else SubSup(node, arg, arg2)
                  (Some(combined), rest5)
                case _ =>
                  val combined =
                    if isUO then Under(node, arg)
                    else Subscript(node, arg)
                  (Some(combined), rest2)
              end match
            else // "^"
              // look ahead for optional _
              val s2 = skipWS(rest2)
              getSymbol(s2) match
                case Some(sub) if sub.input == "_" =>
                  val rest3 = skipWS(s2.substring(1))
                  val (arg2, rest4) = parseSubscript(node, rest3, depth)
                  val combined =
                    if isUO then SubSup(node, arg2, arg)
                    else SubSup(node, arg2, arg)
                  (Some(combined), rest4)
                case _ =>
                  val combined =
                    if isUO then Over(node, arg)
                    else Superscript(node, arg)
                  (Some(combined), rest2)
              end match
            end if
          case _ =>
            (Some(node), rest0)
        end match
    end match
  end parseScripted

  /** What follows `^` or `_`, here called `sign`. */
  private def parseScript(sign: String, str: String, depth: Int)(using Failure): (MathExpr[Double], String) =
    parseSexpr(str, depth) match
      // Its index belongs to it, while that of `x^y_i` belongs to x
      case (Some(count @ Operator("count")), rest) =>
        val (indices, after) = parseSubscript(count, skipWS(rest.substring(1)), depth)
        (Subscript(count, indices), after)
      case (argOpt, rest) => (stripBrackets(argOpt.getOrElse(fail(s"There is nothing after $sign"))), rest)
  end parseScript

  // ── Runs of letters as subscripts ─────────────────────────────────────────

  /** What follows `_`. Unlike standard AsciiMath, which takes only the first letter, all of the letters in `X_ij` are subscripts: it means the same as `X_(i j)`.
    *
    * Operators such as `log_b x`, `lim_x y` and `sum_i x_i` keep the standard reading, except that `sum_(in)` is over i and n.
    */
  private def parseSubscript(base: MathExpr[Double], str: String, depth: Int)(using Failure): (MathExpr[Double], String) =
    val letters = str.takeWhile(_.isLetter)
    val rest = str.substring(letters.length)
    val inBrackets = bracketedLetters(str)
    if !takesIndices(base) && !(base == Operator("∑") && inBrackets.nonEmpty) then parseScript("_", str, depth)
    else if inBrackets.nonEmpty then (indices(inBrackets), str.substring(inBrackets.length + 2))
    else if letters.isEmpty || isCommand(letters, rest) then parseScript("_", str, depth)
    else if rest.headOption.exists(isDigit) then fail(s"An index can't contain a number, as in $letters${rest.takeWhile(isDigit)}. To multiply, put a space before the number")
    else (indices(letters), rest)
    end if
  end parseSubscript

  private val greek: Map[String, MathExpr[Double]] =
    rawSymbols.collect {
      case s if s.ttype == CONST && s.output.length == 1 && isGreek(s.output.head) =>
        s.input -> (if s.tag == "mi" then Symbol(s.output) else Operator(s.output))
    }.toMap
  private val greekNames: List[String] = greek.keys.toList.sortBy(-_.length)

  // ɛ is what `varepsilon` gives
  private def isGreek(c: Char): Boolean = (c >= 'Α' && c <= 'ϵ') || c == 'ɛ'

  /** Anything but an operator, except that Greek capitals such as Γ are operators in the symbol table. */
  private def takesIndices(base: MathExpr[Double]): Boolean = base match
    case Operator(s) => s == "count" || (s.length == 1 && isGreek(s.head))
    case _           => true

  /** The letters in `(ij)` or `{ij}`, or nothing if there is anything else between the brackets. */
  private def bracketedLetters(str: String): String =
    val close = if str.startsWith("(") then ")" else if str.startsWith("{") then "}" else ""
    val letters = str.drop(1).takeWhile(_.isLetter)
    if close.nonEmpty && str.startsWith(close, letters.length + 1) then letters else ""
    end if
  end bracketedLetters

  /** Whether this is a command and its argument, as in `x_text(max)` or `x_bb(y)`. */
  private def isCommand(letters: String, rest: String): Boolean =
    rest.headOption.exists("({[".contains(_)) && symbolMap.get(letters).exists(s => !s.func && Set[TType](UNARY, BINARY, TEXTTYPE)(s.ttype))

  /** The names in a run of letters, such as i and j in `ij`. */
  private[mathlify] def indexNames(letters: String): List[String] =
    def name(e: MathExpr[Double]): List[String] = e match
      case Symbol(s)   => List(s)
      case Operator(s) => List(s)
      case ExprSeq(es) => es.flatMap(name)
      case _           => Nil
    name(indices(letters))
  end indexNames

  /** Single letters, apart from Greek names and infinity. Other symbols are not recognised, so that `X_in` has the indices i and n instead of ∈. */
  private def indices(letters: String): MathExpr[Double] =
    def go(s: String): List[MathExpr[Double]] =
      if s.isEmpty then Nil
      else
        greekNames.find(s.startsWith) match
          case Some(name) => greek(name) :: go(s.substring(name.length))
          case None       => Symbol(s.take(1)) :: go(s.substring(1))
    if letters == "oo" || letters == "infty" then Operator("∞")
    else
      go(letters) match
        case List(e) => e
        case es      => ExprSeq(es)
    end if
  end indices

  // ── Grammar: S -> atom | unary(S) | binary(S)(S) | (E) | text  ──────────

  private def parseSexpr(str: String, depth: Int)(using Failure): (Option[MathExpr[Double]], String) =
    val s = skipWS(str)
    if s.isEmpty then return (None, s)
    end if

    // Only with an index below it, as it is not a word of standard AsciiMath
    if s.startsWith("count_") then return (Some(Operator("count")), s.substring(5))
    end if
    if s.startsWith("count(") then fail("To count, write only the index, below the word: count_i, or count_ij for all pairs")
    end if

    getSymbol(s) match

      case Some(sym) if sym.ttype == RIGHTBRACKET =>
        (None, s)

      case Some(sym) if sym.ttype == INFIX =>
        (None, s)

      case Some(sym) if sym.ttype == DEFINITION =>
        parseSexpr(sym.output + s.substring(sym.input.length), depth)

      case Some(sym) =>
        val rest0 = s.substring(sym.input.length)
        sym.ttype match

          case CONST if sym.tag == "mi" && greek.contains(sym.input) => numbered(sym.output, rest0).fold(m => fail(m), (name, rest) => (Some(name), rest))

          case CONST =>
            val node = if sym.tag == "mi" then Symbol(sym.output) else Operator(sym.output)
            (Some(node), rest0)

          case UNDEROVER =>
            (Some(Operator(sym.output)), rest0)

          case SPACE =>
            val node = if sym.tag == "mtext" then TextNode(sym.output) else Operator(sym.output)
            (Some(node), rest0)

          case LEFTBRACKET =>
            val (innerExprs, rest1) = parseExpr(rest0, rightbracket = false, depth = depth + 1)
            val inner = innerExprs match
              case Nil     => Symbol("")
              case List(e) => e
              case es      => ExprSeq(es)
            val restAfterRB = skipWS(rest1)
            val (rb, rest2) = getSymbol(restAfterRB) match
              case Some(rb) if rb.ttype == RIGHTBRACKET =>
                (rb, restAfterRB.substring(rb.input.length))
              case _ =>
                if restAfterRB.isEmpty then fail(s"There is no closing bracket for \"$s\"") else unexpected(restAfterRB)
            val openStr = if sym.invisible then "" else sym.output
            val closeStr = if rb.invisible then "" else rb.output
            val finalNode =
              if openStr.isEmpty && closeStr.isEmpty then inner
              else
                tryBuildMatrix(inner) match
                  case Some(matrix) => BracketGroup(openStr, closeStr, matrix)
                  case None         => BracketGroup(openStr, closeStr, inner)
                end match
            (Some(finalNode), rest2)

          case TEXTTYPE =>
            val c0 = rest0.headOption.getOrElse('\u0000')
            val (closeChar, startIdx) =
              if c0 == '{' then ('}', 1)
              else if c0 == '(' then (')', 1)
              else if c0 == '[' then (']', 1)
              else ('\u0000', 0)
            if closeChar != '\u0000' then
              val endIdx = rest0.indexOf(closeChar, startIdx)
              if endIdx >= startIdx then (Some(TextNode(rest0.substring(startIdx, endIdx))), rest0.substring(endIdx + 1))
              else fail(s"There is no closing bracket for \"$s\"")
              end if
            else fail(s"${sym.input} needs brackets around its text, as in ${sym.input}(words)")
            end if

          case UNARY | UNARYUNDEROVER if sym.func =>
            val node = if sym.tag == "mi" then Symbol(sym.output) else Operator(sym.output)
            (Some(node), rest0)

          case UNARY | UNARYUNDEROVER =>
            val (argOpt, rest1) = parseSexpr(rest0, depth)
            argOpt match
              case None      => fail(s"${sym.input} needs something after it")
              case Some(arg) =>
                (Some(buildUnary(sym, arg)), rest1)
            end match

          case BINARY =>
            val (arg1Opt, rest1) = parseSexpr(rest0, depth)
            val arg1 = stripBrackets(arg1Opt.getOrElse(fail(s"${sym.input} needs two arguments, as in ${sym.input}(a)(b)")))
            val (arg2Opt, rest2) = parseSexpr(rest1, depth)
            val arg2 = stripBrackets(arg2Opt.getOrElse(fail(s"${sym.input} needs two arguments, as in ${sym.input}(a)(b)")))
            (Some(buildBinary(sym, arg1, arg2)), rest2)

          case LEFTRIGHT =>
            val (innerExprs, rest1) = parseExpr(rest0, rightbracket = true, depth = depth + 1)
            val inner = innerExprs match
              case Nil     => Symbol("")
              case List(e) => e
              case es      => ExprSeq(es)
            val restAfterInner = skipWS(rest1)
            if getSymbol(restAfterInner).exists(_.ttype == LEFTRIGHT) then
              val rb = getSymbol(restAfterInner).get
              val rest2 = restAfterInner.substring(rb.input.length)
              (Some(BracketGroup("∣", "∣", inner)), rest2)
            else (Some(Operator("∣")), rest0)
            end if

          case _ =>
            val node = if sym.tag == "mi" then Symbol(sym.output) else Operator(sym.output)
            (Some(node), rest0)
        end match

      case None =>
        getNumberOrChar(s) match
          case Some((Symbol(letter), rest)) => numbered(letter, rest).fold(m => fail(m), (name, rest) => (Some(name), rest))
          case Some((expr, rest))           => (Some(expr), rest)
          case None                         => (None, s)
    end match
  end parseSexpr

  // ── Numbered names ────────────────────────────────────────────────────────

  private def isDigit(c: Char): Boolean = c >= '0' && c <= '9'

  /** A letter and any digits that directly follow it are one name, such as `W1`. Unlike standard AsciiMath, where that is W times 1. */
  private def numbered(letter: String, rest: String): Either[String, (MathExpr[Double], String)] =
    val digits = rest.takeWhile(isDigit)
    val after = rest.substring(digits.length)
    if digits.nonEmpty && after.startsWith(".") && after.drop(1).headOption.exists(isDigit) then
      val number = digits + "." + after.drop(1).takeWhile(isDigit)
      Left(s"$letter$number is not a name. To multiply, write $letter * $number")
    else Right((Symbol(letter + digits), after))
    end if
  end numbered

  // ── Matrix detection helpers ─────────────────────────────────────────────

  /** Split at the top-level commas. */
  private[mathlify] def splitRowByCols[A](row: MathExpr[A]): List[MathExpr[A]] =
    row match
      case ExprSeq(elems) =>
        val (cols, last) = elems.foldLeft((List.empty[MathExpr[A]], List.empty[MathExpr[A]])) {
          case ((cols, current), Operator(",")) =>
            val cell = current match
              case List(single) => single
              case Nil          => Symbol("")
              case _            => ExprSeq(current)
            (cols :+ cell, Nil)
          case ((cols, current), e) =>
            (cols, current :+ e)
        }
        val lastCell = last match
          case List(single) => single
          case Nil          => Symbol("")
          case _            => ExprSeq(last)
        cols :+ lastCell
      case other => List(other)

  private def tryBuildMatrix(inner: MathExpr[Double]): Option[Matrix[Double]] =
    inner match
      case ExprSeq(elems) =>
        @annotation.tailrec
        def extractRows(
            open: String,
            close: String,
            remaining: List[MathExpr[Double]],
            acc: List[MathExpr[Double]]
        ): Option[List[MathExpr[Double]]] =
          remaining match
            case Nil                                              => Some(acc)
            case BracketGroup(`open`, `close`, rowContent) :: Nil =>
              Some(acc :+ rowContent)
            case BracketGroup(`open`, `close`, rowContent) :: Operator(",") :: rest =>
              extractRows(open, close, rest, acc :+ rowContent)
            case _ => None
        val rowsOpt =
          extractRows("(", ")", elems, Nil)
            .orElse(extractRows("[", "]", elems, Nil))
        rowsOpt.flatMap { rows =>
          val rowCells = rows.map(splitRowByCols)
          val numCols = rowCells.head.length
          // Matrix(elements, rows, cols, rowStride, colStride, offset)
          if rowCells.forall(_.length == numCols) then Some(Matrix(rowCells.flatten, rows.length, numCols, numCols, 1, 0))
          else None
          end if
        }
      case _ => None

  // ── Unary builder ────────────────────────────────────────────────────────

  private def buildUnary(sym: AMSym, rawArg: MathExpr[Double]): MathExpr[Double] =
    val arg = stripBrackets(rawArg)
    sym.rewriteleftright match
      case Some((l, r)) => BracketGroup(l, r, arg)
      case None         =>
        if sym.input == "sqrt" then Root(None, arg)
        else if sym.input == "cancel" then Enclose("updiagonalstrike", arg)
        else if sym.acc then
          val accent = Operator(sym.output)
          if sym.tag == "mover" then Over(arg, accent) else Under(arg, accent)
          end if
        else if sym.tag == "mstyle" then Style(sym.output, arg)
        else Operator(sym.output)
    end match
  end buildUnary

  // ── Binary builder ───────────────────────────────────────────────────────

  private def buildBinary(sym: AMSym, arg1: MathExpr[Double], arg2: MathExpr[Double]): MathExpr[Double] =
    sym.input match
      case "root"                 => Root(Some(arg1), arg2)
      case "frac"                 => Fraction(arg1, arg2)
      case "stackrel" | "overset" => Over(arg2, arg1)
      case "underset"             => Under(arg2, arg1)
      case "color"                => Color(extractText(arg1), arg2)
      case _                      => ExprSeq(List(arg1, arg2))

  // ── Helpers ──────────────────────────────────────────────────────────────

  private def stripBrackets(expr: MathExpr[Double]): MathExpr[Double] = expr match
    case BracketGroup("(", ")", inner) => inner
    case BracketGroup("[", "]", inner) => inner
    case BracketGroup("{", "}", inner) => inner
    case other                         => other

  private def extractText(expr: MathExpr[Double]): String = expr match
    case Symbol(n)   => n
    case Operator(s) => s
    case Number(v)   => if v % 1 == 0 then v.toLong.toString else v.toString
    case ExprSeq(es) => es.map(extractText).mkString
    case _           => ""

  private val Decimal = """[0-9]+(\.[0-9]+)?""".r

  /** `1e-8`, without spaces. Standard AsciiMath reads that as 1 times e minus 8, which nobody means. */
  private val Scientific = """[0-9]+(\.[0-9]+)?[eE][+-]?[0-9]+""".r

  private def getNumberOrChar(str: String): Option[(MathExpr[Double], String)] =
    if str.isEmpty then None
    else
      val c = str.head
      if c.isDigit then
        // 2e3_i is 2 times the tensor e3, and 2e^x has no digits after the e
        val text = Scientific.findPrefixOf(str).filterNot(n => str.startsWith("_", n.length)).orElse(Decimal.findPrefixOf(str)).getOrElse(c.toString)
        Some((Number(text.toDouble), str.substring(text.length)))
      else if c.isLetter then Some((Symbol(c.toString), str.substring(1)))
      else Some((Operator(c.toString), str.substring(1)))
      end if
end AsciiMath
