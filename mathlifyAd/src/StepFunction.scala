package mathlify

import MathExpr.*

/** `floor`, `ceil` and `sgn`, in any of the forms the AST allows.
  *
  * They cannot usefully be differentiated: they are constant except where they jump. Both AD modes therefore reject them, unless the argument is a constant, in which case there is
  * nothing to differentiate.
  */
private[mathlify] object StepFunction:

  def unapply(expr: MathExpr[Double]): Option[(String, MathExpr[Double])] = expr match
    case FunctionCall(name @ ("floor" | "ceil" | "sgn"), List(arg)) => Some((name, arg))
    case BracketGroup(open, close, arg)                             => delimiterFunction(open, close).filter(Set("floor", "ceil")).map((_, arg))
    case _                                                          => None

  /** The value of `name(arg)` if `arg` is a constant, otherwise why it has no gradient. */
  def constant(name: String, arg: MathExpr[Double]): Either[String, Double] =
    if Evaluator.isClosed(arg) then
      Evaluator.eval(FunctionCall(name, List(arg))) match
        case Numeric(v)   => Right(v)
        case EvalError(m) => Left(m)
        case _            => Left(s"Could not evaluate $name")
    else Left(noGradient(name))

  def noGradient(name: String): String =
    if name == "sgn" then "sgn has no useful gradient: it is 0 everywhere except at 0, where it is undefined"
    else s"$name has no useful gradient: it is 0 between integers and undefined at them"
end StepFunction
