package mathlify

import munit.ScalaCheckSuite
import org.scalacheck.{Gen, Prop}
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed
import ReverseDiff.{Op, TapeNode}
import RandomExpr.*
import RandomExpr.given

/** Checks forward and reverse mode on random expressions: against each other, and against `Core`.
  *
  * Forward mode uses Spire's dual numbers and `Evaluator`, while reverse mode has its own evaluator and derivatives, so their mistakes are mostly independent. But they share
  * constant folding, as does `Evaluator.eval`. `Core` shares none of that: it resolves operator precedence and computes values itself.
  */
class AdPropertySuite extends ScalaCheckSuite:

  private val samples = 5000

  // Fixed, so that a failure in CI can be reproduced. Change it, or raise `samples`, to explore further.
  override def scalaCheckInitialSeed: String = Seed(20260101L).toBase64

  override def scalaCheckTestParameters =
    super.scalaCheckTestParameters.withMinSuccessfulTests(samples).withMaxDiscardRatio(10)

  private val expression: Gen[Expr] = Gen.choose(1, 4).flatMap(expr)
  private val anyEnv: Gen[Env] = Gen.oneOf(typicalEnv, specialEnv)

  // ── Which points can be compared ──────────────────────────────────────────

  /** Every value finite and of moderate size, and no operation at or very near a point where it has no derivative. */
  private def isRegular(tape: Vector[TapeNode]): Boolean =
    tape.forall { node =>
      val args = node.parents.map(tape(_).value)
      val away = 1e-3
      node.value.abs <= 1e4 && (node.op match
        case Op.DivOp            => args(1).abs > away
        case Op.PowOp            => args(0) > away || (tape(node.parents(1)).op == Op.Const && args(1).isWhole && (args(1) >= 0 || args(0).abs > away))
        case Op.MinOp | Op.MaxOp => (args(0) - args(1)).abs > away
        case Op.ModOp            =>
          val turns = args(0) / args(1)
          args(1).abs > away && (turns - turns.round).abs > away * (1 + turns.abs) / args(1).abs.min(1) // further from a jump where jumps are close together
        case Op.Fn(fn) =>
          import Core.UnaryOp.*
          fn match
            case Abs | Norm | Log | Sqrt => args(0).abs > away
            case Arcsin | Arccos         => args(0).abs < 1 - away
            case Tan                     => math.cos(args(0)).abs > away
            case Gamma                   => args(0) > away || (args(0) - args(0).round).abs > away
            case _                       => true
          end match
        case _ => true)
    }

  private def close(a: Double, b: Double, tolerance: Double): Boolean =
    a == b || (a.isNaN && b.isNaN) || (a - b).abs <= tolerance

  /** A variable that the expression does not use is missing from the result of reverse mode. */
  private def partial(result: ForwardDiff.DiffResult, name: String): Double = result.partials.getOrElse(name, 0.0)

  private def coreValue(e: Expr, env: Env): Either[String, Double] =
    Core.elaborate(e).flatMap(Core.lower(_, env))

  /** Two known differences: `Core` rejects `x (y)`, which could be a call to a function x, where `Evaluator` multiplies. And constant folding makes `0 * a` 0 even if `a` is
    * undefined.
    */
  private def isComparable(core: Either[String, Double]): Boolean = core match
    case Right(v) => !v.isNaN
    case Left(m)  => !m.startsWith("Unsupported function")

  // ── Properties ────────────────────────────────────────────────────────────

  property("forward and reverse mode give the same gradient") {
    forAll(expression, anyEnv) { (e: Expr, env: Env) =>
      (ForwardDiff.gradient(e, env), ReverseDiff.reverseGradient(e, env)) match
        case (Right(f), Right(r)) =>
          isRegular(r.tape) ==> {
            val scale = 1 + r.backSteps.map(_.adjointIncrement.abs).foldLeft(0.0)(_ max _)
            all(env.keys.toList.map { name =>
              val (fp, rp) = (partial(f, name), r.partials.getOrElse(name, 0.0))
              close(fp, rp, 1e-9 * scale) :| s"∂/∂$name: forward $fp, reverse $rp"
            }*)
          }
        case _ => undecided // compared by the next property
    }
  }

  property("forward and reverse mode give the same value or both fail, even at special points") {
    forAll(expression, anyEnv) { (e: Expr, env: Env) =>
      (ForwardDiff.gradient(e, env), ReverseDiff.gradient(e, env)) match
        case (Right(f), Right(r)) => close(f.value, r.value, 1e-9 * (1 + f.value.abs)) :| s"forward ${f.value}, reverse ${r.value}"
        case (f, r)               => (f.isLeft && r.isLeft) :| s"forward $f, reverse $r"
    }
  }

  property("the value is that of Core") {
    forAll(expression, typicalEnv) { (e: Expr, env: Env) =>
      ReverseDiff.reverseGradient(e, env) match
        case Right(r) =>
          val core = coreValue(e, env)
          (isRegular(r.tape) && isComparable(core)) ==>
            (core.exists(v => close(r.value, v, 1e-6 * (1 + v.abs))) :| s"reverse ${r.value}, Core $core")
        case Left(m) => (m == "Division by zero") :| s"unexpected error: $m"
    }
  }

  property("reverse mode for tensors gives the same gradient on numbers") {
    forAll(expression, anyEnv) { (e: Expr, env: Env) =>
      val tensors = env.view.mapValues(v => Tensor.scalar(v): Tensor[Double]).toMap
      (ReverseDiff.reverseGradient(e, env), Core.elaborate(e).flatMap(TensorReverseDiff.gradient(_, tensors))) match
        case (Right(r), Right(t)) =>
          (isRegular(r.tape) && isComparable(coreValue(e, env))) ==> {
            val scale = 1 + r.backSteps.map(_.adjointIncrement.abs).foldLeft(0.0)(_ max _)
            all(env.keys.toList.map { name =>
              val (p, q) = (r.partials.getOrElse(name, 0.0), t.partials.get(name).fold(0.0)(_(Vector.empty)))
              close(p, q, 1e-9 * scale) :| s"∂/∂$name: ReverseDiff $p, TensorReverseDiff $q"
            }*)
          }
        case _ => undecided // Gamma is not supported for tensors, and dividing by zero is not an error
      end match
    }
  }

  property("the gradient is close to a numerical derivative") {
    forAll(expression, typicalEnv) { (e: Expr, env: Env) =>
      ReverseDiff.reverseGradient(e, env) match
        case Right(r) =>
          // Two step sizes that disagree mean that the numerical derivative is no use here
          def slope(name: String, h: Double): Double =
            def at(x: Double) = coreValue(e, env.updated(name, x)).getOrElse(Double.NaN)
            (at(env(name) + h) - at(env(name) - h)) / (2 * h)
          end slope
          val slopes = env.keys.toList.map(name => (name, slope(name, 1e-5), slope(name, 2e-5)))
          val usable = slopes.forall((_, a, b) => (a - b).abs <= 1e-5 * (1 + a.abs))
          (isRegular(r.tape) && usable) ==> all(slopes.map { (name, numerical, _) =>
            val exact = r.partials.getOrElse(name, 0.0)
            close(exact, numerical, 1e-3 * (1 + numerical.abs)) :| s"∂/∂$name: reverse $exact, numerical $numerical"
          }*)
        case Left(_) => undecided
    }
  }
end AdPropertySuite
