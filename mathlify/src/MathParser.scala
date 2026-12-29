package mathlify

import fastparse.*
import fastparse.SingleLineWhitespace.*
import MathExpr.*

object MathParser:

  private val knownConstants = Set("pi", "e", "inf")

  def number(using P[Any]): P[MathExpr[Double]] =
    import fastparse.NoWhitespace.*
    def exponent = P(CharIn("eE") ~ CharIn("+\\-").? ~ CharsWhileIn("0-9"))
    P((CharsWhileIn("0-9") ~ ("." ~ CharsWhileIn("0-9")).? ~ exponent.?).!).map { s =>
      Number(s.toDouble)
    }
  end number

  def identifier(using P[Any]): P[String] =
    import fastparse.NoWhitespace.*
    P((CharIn("a-zA-Z") ~ CharsWhileIn("a-zA-Z0-9", 0)).!)
  end identifier

  def braceContent(using P[Any]): P[MathExpr[Double]] = P("{" ~ expr ~ "}")

  def simpleAtom(using P[Any]): P[MathExpr[Double]] =
    P(number | identifier.map { name =>
      if knownConstants.contains(name) then Constant(name) else Symbol(name)
    })

  def braceOrAtom(using P[Any]): P[MathExpr[Double]] = P(braceContent | simpleAtom)

  def sumIndexBound(using P[Any]): P[(MathExpr[Double], MathExpr[Double])] =
    P("{" ~ expr ~ "=" ~ expr ~ "}")

  def args(using P[Any]): P[List[MathExpr[Double]]] =
    P(expr ~ ("," ~ expr).rep).map { case (h, t) => h :: t.toList }

  def sqrtExpr(using P[Any]): P[MathExpr[Double]] =
    P("sqrt" ~ "(" ~ expr ~ ")").map(arg => Root(None, arg))

  /** `log_2(x)`. Without the brackets, `log_2` is a variable. */
  def logBaseExpr(using P[Any]): P[MathExpr[Double]] =
    P("log_" ~ braceOrAtom ~ "(" ~ expr ~ ")").map { case (base, arg) =>
      ExprSeq(List(Subscript(Operator("log"), base), BracketGroup("(", ")", arg)))
    }

  // `|` both opens and closes an absolute value. Where an operand is expected it always opens, so `||x| - 1|` nests.
  // After an operand it closes the enclosing bars if there are any (`inBars`), and otherwise starts an implicit
  // multiplication, as in `2|x|`. Hence `|x| y |z|` is `|x| * y * |z|`, as in AsciiMath.

  def absExpr(using P[Any]): P[MathExpr[Double]] =
    P("|" ~ exprIn(inBars = true) ~ "|").map(BracketGroup("∣", "∣", _))

  def sumExpr(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P("sum_" ~ sumIndexBound ~ "^" ~ braceOrAtom ~ exprIn(inBars)).map { case (idx, lo, hi, body) =>
      Sum(idx, lo, hi, body)
    }

  def integralExpr(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P("int_" ~ braceOrAtom ~ "^" ~ braceOrAtom ~ exprIn(inBars)).map { case (lo, hi, body) =>
      Integral(Symbol("x"), lo, hi, body)
    }

  def parenExpr(using P[Any]): P[MathExpr[Double]] =
    P("(" ~ expr ~ ")").map(Group(_))

  def funcCallOrSymbol(using P[Any]): P[MathExpr[Double]] =
    P(identifier ~ ("(" ~ args ~ ")").?).map {
      case (name, Some(List(arg))) if delimitedFunctions.contains(name) =>
        val (open, close) = delimitedFunctions(name)
        BracketGroup(open, close, arg)
      case (name, Some(argList)) => FunctionCall(name, argList)
      case (name, None)          =>
        if knownConstants.contains(name) then Constant(name)
        else Symbol(name)
    }

  def atom(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P(number | sqrtExpr | logBaseExpr | sumExpr(inBars) | integralExpr(inBars) | parenExpr | absExpr | funcCallOrSymbol)

  def postfix(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P(atom(inBars) ~ ("_" ~ atom(inBars)).? ~ factorialSign.!.?).map { case (atom, sub, factorial) =>
      val base = sub.fold(atom)(Subscript(atom, _))
      if factorial.isDefined then ExprSeq(List(base, Operator("!"))) else base
      end if
    }

  // `n!!` is the double factorial, a different function
  private def factorialSign(using P[Any]): P[Unit] = P("!" ~~ !CharIn("!="))

  /** Exponentiation binds tighter than unary minus, so `-x^2` is `-(x^2)`. The exponent is itself a `negExpr`, which allows `x^-1` and makes `^` right-associative: `2^3^2` is
    * `2^(3^2)`.
    */
  def powExpr(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P(postfix(inBars) ~ ("^" ~ negExpr(inBars)).?).map {
      case (base, Some(exp)) => Pow(base, exp)
      case (base, None)      => base
    }

  def negExpr(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P(("-" ~/ negExpr(inBars)).map(Neg(_)) | powExpr(inBars))

  private def implicitOperandStart(inBars: Boolean)(using P[Any]): P[Unit] =
    if inBars then P(CharIn("a-zA-Z(")) else P(CharIn("a-zA-Z(|"))

  def mulOp(inBars: Boolean)(using P[Any]): P[(String, MathExpr[Double])] =
    P(
      ("*" | "/").! ~ negExpr(inBars) |
        ("mod".! ~~ !CharIn("a-zA-Z0-9_")) ~ negExpr(inBars) |
        (&(implicitOperandStart(inBars)) ~ powExpr(inBars)).map("*" -> _)
    )

  def mulExpr(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P(negExpr(inBars) ~ mulOp(inBars).rep).map { case (head, ops) =>
      ops.foldLeft(head) {
        case (acc, ("*", rhs))   => Mul(acc, rhs)
        case (acc, ("/", rhs))   => Div(acc, rhs)
        case (acc, ("mod", rhs)) => FunctionCall("mod", List(acc, rhs))
        case (acc, _)            => acc
      }
    }

  def addExpr(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] =
    P(mulExpr(inBars) ~ (("+" | "-").! ~ mulExpr(inBars)).rep).map { case (head, ops) =>
      ops.foldLeft(head) {
        case (acc, ("+", rhs)) => Add(acc, rhs)
        case (acc, ("-", rhs)) => Sub(acc, rhs)
        case (acc, _)          => acc
      }
    }

  private def exprIn(inBars: Boolean)(using P[Any]): P[MathExpr[Double]] = P(addExpr(inBars))

  def expr(using P[Any]): P[MathExpr[Double]] = P(exprIn(inBars = false))

  def parse(input: String): Either[String, MathExpr[Double]] =
    fastparse.parse(input.trim, { implicit p: P[Any] => expr ~ End }) match
      case Parsed.Success(value, _) => Right(value)
      case f: Parsed.Failure        => Left(f.msg)
end MathParser
