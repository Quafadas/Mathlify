package mathlify

import Core.*

/** Recognises `log(sum_k e^(z_k))` and softmax, `e^(z_c) / sum_k e^(z_k)`.
  *
  * Computed as they are written, `e^z` is out of range for a z of 710, although the result is not. So [[TensorBackend.trace]] takes the largest z out of the sum first.
  */
private[mathlify] object Softmax:

  /** Write every softmax as `e^(z_c - log(sum_k e^(z_k)))`, and its logarithm as the difference in there. */
  def rewrite(expr: Core): Core = expr match
    case SumOver(axis, body) => SumOver(axis, rewrite(body))
    case Unary(op, arg)      =>
      (op, rewrite(arg)) match
        case (UnaryOp.Log, Unary(UnaryOp.Exp, z @ Binary(BinaryOp.Sub, _, LogSumExp(_, _)))) => z
        case (_, a)                                                                          => Unary(op, a)
    case Binary(op, l, r) =>
      (op, rewrite(l), rewrite(r)) match
        case (BinaryOp.Div, Exp(z), total @ SumExp(_, _)) => Unary(UnaryOp.Exp, Binary(BinaryOp.Sub, z, Unary(UnaryOp.Log, total)))
        case (_, a, b)                                    => Binary(op, a, b)
    case _ => expr

  /** `log(sum_k e^z)`, giving the axes of the sums and z. */
  object LogSumExp:
    def unapply(expr: Core): Option[(List[Axis], Core)] = expr match
      case Unary(UnaryOp.Log, SumExp(axes, z)) => Some((axes, z))
      case _                                   => None
  end LogSumExp

  private object SumExp:
    def unapply(expr: Core): Option[(List[Axis], Core)] = expr match
      case SumOver(axis, Exp(z))          => Some((List(axis), z))
      case SumOver(axis, SumExp(axes, z)) => Some((axis :: axes, z))
      case _                              => None
  end SumExp

  /** Either way to write it: `exp(z)` or `e^z`. */
  private object Exp:
    def unapply(expr: Core): Option[Core] = expr match
      case Unary(UnaryOp.Exp, z)                => Some(z)
      case Binary(BinaryOp.Pow, Lit(math.E), z) => Some(z)
      case _                                    => None
  end Exp
end Softmax
