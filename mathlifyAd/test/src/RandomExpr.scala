package mathlify

import MathExpr.*
import org.scalacheck.{Gen, Shrink}

/** Random expressions in x, y and z, using everything that both AD modes support. */
object RandomExpr:

  type Expr = MathExpr[Double]
  type Env = Map[String, Double]

  private val variables = List("x", "y", "z")
  private val steps = Set("floor", "ceil", "sgn")
  private val functions = (Core.UnaryOp.functions.keySet ++ Core.UnaryOp.reciprocals.keySet -- steps).toList.sorted

  private val number: Gen[Expr] =
    Gen.oneOf(Gen.choose(-3, 3).map(_.toDouble), Gen.choose(-300, 300).map(_ / 100.0)).map(Number(_))
  private val leaf: Gen[Expr] =
    Gen.frequency(6 -> Gen.oneOf(variables).map(Symbol(_)), 2 -> number, 1 -> Gen.oneOf("pi", "e").map(Constant(_)))

  private def bracketed(e: Expr): Expr = BracketGroup("(", ")", e)

  /** An expression with at most `depth` nested operations. */
  def expr(depth: Int): Gen[Expr] =
    if depth == 0 then leaf
    else
      val sub = Gen.choose(0, depth - 1).flatMap(expr)
      val two = Gen.zip(sub, sub)
      Gen.frequency(
        1 -> leaf,
        3 -> two.flatMap((a, b) => Gen.oneOf(Add(a, b), Sub(a, b))),
        3 -> two.map(Mul(_, _)),
        2 -> two.flatMap((a, b) => Gen.oneOf(Div(a, b), Fraction(a, b))),
        2 -> two.flatMap((a, b) => Gen.oneOf(Pow(a, b), Superscript(a, b))),
        1 -> Gen.zip(sub, Gen.choose(-3, 4)).map((a, n) => Pow(a, Number(n.toDouble))),
        1 -> sub.flatMap(a => Gen.oneOf(Neg(a), Group(a), bracketed(a))),
        1 -> sub.map(Root(None, _)),
        1 -> two.flatMap((d, a) => Gen.oneOf(Root(Some(Number(3.0)), a), Root(Some(d), a))),
        1 -> Gen.zip(Gen.oneOf(delimitedFunctions.view.filterKeys(!steps(_)).values.toList), sub).map { case ((open, close), a) => BracketGroup(open, close, a) },
        1 -> sub.map(a => ExprSeq(List(bracketed(a), Operator("!")))),
        6 -> Gen.zip(Gen.oneOf(functions), sub).map((f, a) => FunctionCall(f, List(a))),
        2 -> Gen.zip(Gen.oneOf("min", "max"), Gen.choose(2, 3).flatMap(Gen.listOfN(_, sub))).map(FunctionCall(_, _)),
        1 -> two.map((a, b) => FunctionCall("mod", List(a, b))),
        // steps are only differentiable if constant
        1 -> Gen.zip(Gen.oneOf(steps.toList.sorted), number).map((f, a) => FunctionCall(f, List(a))),
        4 -> sequence(sub)
      )

  /** A flat sequence with infix operators, as the AsciiMath parser leaves it, e.g. `a + -b c/sin(d)`. */
  private def sequence(sub: Gen[Expr]): Gen[Expr] =
    val operand: Gen[List[Expr]] = Gen.frequency(
      3 -> leaf.map(List(_)),
      2 -> sub.map(a => List(bracketed(a))),
      2 -> Gen.zip(Gen.oneOf(functions), sub).map((f, a) => List(Operator(f), bracketed(a))),
      1 -> Gen.zip(Gen.oneOf("min", "max"), sub, sub).map((f, a, b) => List(Operator(f), bracketed(ExprSeq(List(a, Operator(","), b))))),
      1 -> sub.map(a => List(Operator("-"), bracketed(a)))
    )
    val operator = Gen.oneOf("+", "-", "⋅", "/", "mod").map(o => List(Operator(o)))
    // no operator between operands means multiplication
    val next = Gen.zip(Gen.frequency(5 -> operator, 1 -> Gen.const(Nil)), operand).map(_ ++ _)
    for
      first <- operand
      count <- Gen.choose(1, 3)
      rest <- Gen.listOfN(count, next)
    yield ExprSeq(first ++ rest.flatten)
    end for
  end sequence

  private def envOf(value: Gen[Double]): Gen[Env] = Gen.listOfN(variables.size, value).map(variables.zip(_).toMap)

  /** Values away from anything special. */
  val typicalEnv: Gen[Env] = envOf(Gen.choose(-3.0, 3.0))

  /** Values at which functions tend to have poles, kinks and jumps. */
  val specialEnv: Gen[Env] = envOf(Gen.oneOf(0.0, 1.0, -1.0, 2.0, -2.0, 0.5, 1000.0, -1000.0))

  private def subexpressions(e: Expr): List[Expr] = e match
    case Add(a, b)             => List(a, b)
    case Sub(a, b)             => List(a, b)
    case Mul(a, b)             => List(a, b)
    case Div(a, b)             => List(a, b)
    case Fraction(a, b)        => List(a, b)
    case Pow(a, b)             => List(a, b)
    case Superscript(a, b)     => List(a, b)
    case Neg(a)                => List(a)
    case Group(a)              => List(a)
    case BracketGroup(_, _, a) => List(a)
    case Root(d, a)            => a :: d.toList
    case FunctionCall(_, args) => args
    case ExprSeq(items)        => items.filterNot(_.isInstanceOf[Operator])
    case _                     => Nil

  /** The same node with other subexpressions, in the order given by `subexpressions`. */
  private def rebuild(e: Expr, subs: List[Expr]): Expr = (e, subs) match
    case (_: Add[?], List(a, b))          => Add(a, b)
    case (_: Sub[?], List(a, b))          => Sub(a, b)
    case (_: Mul[?], List(a, b))          => Mul(a, b)
    case (_: Div[?], List(a, b))          => Div(a, b)
    case (_: Fraction[?], List(a, b))     => Fraction(a, b)
    case (_: Pow[?], List(a, b))          => Pow(a, b)
    case (_: Superscript[?], List(a, b))  => Superscript(a, b)
    case (_: Neg[?], List(a))             => Neg(a)
    case (_: Group[?], List(a))           => Group(a)
    case (BracketGroup(o, c, _), List(a)) => BracketGroup(o, c, a)
    case (_: Root[?], a :: d)             => Root(d.headOption, a)
    case (FunctionCall(f, _), args)       => FunctionCall(f, args)
    case (ExprSeq(items), _)              =>
      val replacements = subs.iterator
      ExprSeq(items.map { case o: Operator => o; case _ => replacements.next() })
    case _ => e

  /** Reduces a failing expression to one of its parts, or simplifies one of its parts. */
  given Shrink[Expr] = Shrink.withLazyList { e =>
    def simpler(e: Expr): LazyList[Expr] =
      val subs = subexpressions(e)
      val inside = LazyList.from(subs.indices).flatMap(i => simpler(subs(i)).map(s => rebuild(e, subs.updated(i, s))))
      val leaves = if subs.isEmpty then LazyList.empty else LazyList(Symbol("x"), Symbol("y"))
      // a part of a sequence can be a comma list, which means nothing by itself
      LazyList.from(subs).filterNot { case ExprSeq(items) => items.contains(Operator(",")); case _ => false } ++ leaves ++ inside
    end simpler
    simpler(e)
  }
  given Shrink[Env] = Shrink.shrinkAny
end RandomExpr
