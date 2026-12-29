package mathlify

import MathExpr.*
import Core.{AppliedFunction, BinaryCall, BinaryOp, Factorial, UnaryOp}

/** Reverse-mode (backpropagation) automatic differentiation.
  *
  * Builds a computation graph ("tape") during a forward pass, then propagates adjoints backward from the output to compute all partial derivatives in a single reverse sweep.
  *
  * Each node in the tape records:
  *   - the operation performed
  *   - the forward-pass value
  *   - its parent indices
  *   - a human-readable label
  *
  * After the reverse pass every input node holds its adjoint ∂output/∂input.
  */
object ReverseDiff:

  // ── Tape representation ──────────────────────────────────────────────────

  /** The kind of operation that produced a tape node. */
  enum Op:
    case Const // literal constant
    case Var(name: String) // input variable
    case AddOp, SubOp, MulOp, DivOp, PowOp, MinOp, MaxOp, ModOp
    case Fn(function: UnaryOp) // negation, sin, log...
  end Op

  /** A single node in the computation tape. */
  case class TapeNode(
      op: Op,
      value: Double,
      parents: List[Int], // indices of parent nodes
      label: String // human-readable label for display
  )

  /** One step in the reverse (adjoint) propagation — records which node received what adjoint increment. */
  case class BackStep(
      nodeIndex: Int,
      adjointBefore: Double,
      adjointIncrement: Double,
      fromNode: Int, // which output node pushed this adjoint
      rule: String // human-readable description of the rule applied
  )

  /** Complete result of reverse-mode AD. */
  case class ReverseResult(
      tape: Vector[TapeNode],
      adjoints: Array[Double],
      backSteps: List[BackStep],
      value: Double,
      partials: Map[String, Double]
  )

  // ── Forward pass: build tape ──────────────────────────────────────────────

  private class TapeBuilder:
    private val nodes = scala.collection.mutable.ArrayBuffer.empty[TapeNode]

    def add(op: Op, value: Double, parents: List[Int], label: String): Int =
      val idx = nodes.length
      nodes += TapeNode(op, value, parents, label)
      idx
    end add

    def result: Vector[TapeNode] = nodes.toVector
  end TapeBuilder

  /** Build the tape by evaluating `expr` under `env`. Returns the tape and the index of the output node. */
  private def buildTape(
      expr: MathExpr[Double],
      env: Map[String, Double]
  ): Either[String, (Vector[TapeNode], Int)] =
    val builder = new TapeBuilder

    def go(e: MathExpr[Double]): Either[String, Int] = e match
      case Number(v)      => Right(builder.add(Op.Const, v, Nil, v.toFmtString))
      case Constant(name) =>
        val v = name match
          case "pi" | "π" => math.Pi
          case "e"        => math.E
          case other      => return Left(s"Unknown constant: $other")
        Right(builder.add(Op.Const, v, Nil, name))
      case Symbol(name) =>
        env.get(name) match
          case Some(v) => Right(builder.add(Op.Var(name), v, Nil, name))
          case None    => Left(s"Unbound variable: $name")
      case Add(l, r)   => binOp(l, r, Op.AddOp, _ + _, "+")
      case Sub(l, r)   => binOp(l, r, Op.SubOp, _ - _, "−")
      case Mul(l, r)   => binOp(l, r, Op.MulOp, _ * _, "×")
      case Div(l, r)   => binOp(l, r, Op.DivOp, _ / _, "÷")
      case Pow(b, exp) =>
        for
          bi <- go(b)
          ei <- go(exp)
        yield
          val bv = builder.result(bi).value
          val ev = builder.result(ei).value
          builder.add(Op.PowOp, math.pow(bv, ev), List(bi, ei), "pow")
      case Neg(inner) =>
        go(inner).flatMap(addFn(UnaryOp.Neg, _))
      case StepFunction(name, arg) => StepFunction.constant(name, arg).map(v => builder.add(Op.Const, v, Nil, v.toFmtString))
      case BinaryCall(op, l, r)    =>
        for
          li <- go(l)
          ri <- go(r)
          idx <- addBinaryCall(op, li, ri)
        yield idx
      case FunctionCall(name, List(arg)) =>
        UnaryOp.reciprocals.get(name) match
          case Some(other) => binOp(Number(1.0), FunctionCall(other, List(arg)), Op.DivOp, _ / _, "÷")
          case None        => unaryFn(arg, name)
      case FunctionCall(name, args) => Left(Core.badCall(name, args.size))
      case Fraction(n, d)           => binOp(n, d, Op.DivOp, _ / _, "÷")
      case Root(None, rad)          => unaryFn(rad, "sqrt")
      // nth root = rad ^ (1/deg). The tape must hold the exponent actually used, 1/deg, because the reverse pass reads it from there.
      case Root(Some(Number(d)), rad) if d != 0 =>
        go(rad).map { ri =>
          val inv = builder.add(Op.Const, 1.0 / d, Nil, (1.0 / d).toFmtString)
          builder.add(Op.PowOp, math.pow(builder.result(ri).value, 1.0 / d), List(ri, inv), "root")
        }
      case Root(Some(deg), rad) =>
        for
          ri <- go(rad)
          inv <- binOp(Number(1.0), deg, Op.DivOp, _ / _, "÷")
        yield builder.add(Op.PowOp, math.pow(builder.result(ri).value, builder.result(inv).value), List(ri, inv), "root")
      case Group(inner)                                           => go(inner)
      case BracketGroup(o, c, inner) if isMeaningfulBracket(o, c) =>
        delimiterFunction(o, c).toRight(s"Unsupported brackets: $o $c").flatMap(unaryFn(inner, _))
      case BracketGroup(_, _, inner) => go(inner)
      case Superscript(b, exp)       =>
        for
          bi <- go(b)
          ei <- go(exp)
        yield
          val bv = builder.result(bi).value
          val ev = builder.result(ei).value
          builder.add(Op.PowOp, math.pow(bv, ev), List(bi, ei), "pow")
      case Subscript(Symbol(base), Number(n)) =>
        val key = s"${base}_${n.round.toInt}"
        env.get(key) match
          case Some(v) => Right(builder.add(Op.Var(key), v, Nil, key))
          case None    => Left(s"Unbound variable: $key")
        end match
      case Factorial(arg) => unaryFn(Add(arg, Number(1.0)), "Gamma")
      case ExprSeq(exprs) => goExprSeq(exprs)
      case other          => Left(s"Unsupported node: ${other.getClass.getSimpleName}")

    def binOp(
        l: MathExpr[Double],
        r: MathExpr[Double],
        op: Op,
        f: (Double, Double) => Double,
        label: String
    ): Either[String, Int] =
      for
        li <- go(l)
        ri <- go(r)
        lv = builder.result(li).value
        rv = builder.result(ri).value
        _ <- Either.cond(op != Op.DivOp || rv != 0, (), "Division by zero")
      yield builder.add(op, f(lv, rv), List(li, ri), label)

    def unaryFn(arg: MathExpr[Double], name: String): Either[String, Int] =
      for
        fn <- UnaryOp.functions.get(name).toRight(Core.badCall(name, 1))
        i <- go(arg)
        idx <- addFn(fn, i)
      yield idx

    def addFn(fn: UnaryOp, arg: Int): Either[String, Int] =
      fn.applyTo(builder.result(arg).value).map(v => builder.add(Op.Fn(fn), v, List(arg), fn.name))

    def addBinaryCall(op: BinaryOp, l: Int, r: Int): Either[String, Int] =
      val (a, b) = (builder.result(l).value, builder.result(r).value)
      val tapeOp = op match
        case BinaryOp.Min => Right(Op.MinOp)
        case BinaryOp.Max => Right(Op.MaxOp)
        case BinaryOp.Mod => if b == 0 then Left("Division by zero") else Right(Op.ModOp)
        case other        => Left(s"Unsupported function: $other")
      for
        o <- tapeOp
        v <- op.applyTo(a, b)
      yield builder.add(o, v, List(l, r), op.toString.toLowerCase)
      end for
    end addBinaryCall

    // ── ExprSeq handling (infix parsing with operator precedence) ─────────

    def goExprSeq(exprs: List[MathExpr[Double]]): Either[String, Int] =
      parseAddExpr(exprs).flatMap { case (idx, rest) =>
        if rest.nonEmpty then Left(s"Unexpected trailing elements in expression")
        else Right(idx)
      }

    def parseAddExpr(items: List[MathExpr[Double]]): Either[String, (Int, List[MathExpr[Double]])] =
      parseMulExpr(items).flatMap { case (li, rest) =>
        parseAddRest(li, rest)
      }

    def parseAddRest(left: Int, items: List[MathExpr[Double]]): Either[String, (Int, List[MathExpr[Double]])] =
      items match
        case Operator("+") :: rest =>
          parseMulExpr(rest).flatMap { case (ri, remaining) =>
            val lv = builder.result(left).value
            val rv = builder.result(ri).value
            val idx = builder.add(Op.AddOp, lv + rv, List(left, ri), "+")
            parseAddRest(idx, remaining)
          }
        case Operator("-") :: rest =>
          parseMulExpr(rest).flatMap { case (ri, remaining) =>
            val lv = builder.result(left).value
            val rv = builder.result(ri).value
            val idx = builder.add(Op.SubOp, lv - rv, List(left, ri), "−")
            parseAddRest(idx, remaining)
          }
        case Operator("=") :: rest =>
          parseAddExpr(rest)
        case _ => Right((left, items))

    def parseMulExpr(items: List[MathExpr[Double]]): Either[String, (Int, List[MathExpr[Double]])] =
      parsePrimaryExpr(items).flatMap { case (li, rest) =>
        parseMulRest(li, rest)
      }

    def parseMulRest(left: Int, items: List[MathExpr[Double]]): Either[String, (Int, List[MathExpr[Double]])] =
      items match
        case Operator(op) :: rest if op == "⋅" || op == "×" || op == "*" =>
          parsePrimaryExpr(rest).flatMap { case (ri, remaining) =>
            val lv = builder.result(left).value
            val rv = builder.result(ri).value
            val idx = builder.add(Op.MulOp, lv * rv, List(left, ri), "×")
            parseMulRest(idx, remaining)
          }
        case Operator("/") :: rest =>
          parsePrimaryExpr(rest).flatMap { case (ri, remaining) =>
            val lv = builder.result(left).value
            val rv = builder.result(ri).value
            if rv == 0 then Left("Division by zero")
            else parseMulRest(builder.add(Op.DivOp, lv / rv, List(left, ri), "÷"), remaining)
            end if
          }
        case Operator("mod") :: rest if AppliedFunction.unapply(items).isEmpty =>
          for
            (ri, remaining) <- parsePrimaryExpr(rest)
            idx <- addBinaryCall(BinaryOp.Mod, left, ri)
            result <- parseMulRest(idx, remaining)
          yield result
        // Implicit multiplication: non-operator followed by parseable primary
        case (head :: _) if !head.isInstanceOf[Operator] || AppliedFunction.unapply(items).isDefined =>
          parsePrimaryExpr(items).flatMap { case (ri, remaining) =>
            val lv = builder.result(left).value
            val rv = builder.result(ri).value
            val idx = builder.add(Op.MulOp, lv * rv, List(left, ri), "×")
            parseMulRest(idx, remaining)
          }
        case _ => Right((left, items))

    def parsePrimaryExpr(items: List[MathExpr[Double]]): Either[String, (Int, List[MathExpr[Double]])] =
      items match
        case Nil                   => Left("Unexpected end of expression")
        case Operator("-") :: rest =>
          for
            (i, remaining) <- parsePrimaryExpr(rest)
            idx <- addFn(UnaryOp.Neg, i)
          yield (idx, remaining)
        case AppliedFunction(call, rest) =>
          go(call).map((_, rest))
        case expr :: rest =>
          go(expr).map(idx => (idx, rest))

    val prepared = Evaluator.foldConstants(Evaluator.substituteConstantsPublic(expr))
    val result = go(prepared).map(outputIdx => (builder.result, outputIdx))
    result
  end buildTape

  // ── Reverse pass: propagate adjoints ──────────────────────────────────────

  /** Propagate adjoints from output to inputs, recording each step. */
  private def reversePass(tape: Vector[TapeNode], outputIdx: Int): (Array[Double], List[BackStep]) =
    val adjoints = Array.fill(tape.length)(0.0)
    // ∂f/∂f = 1: the output's adjoint is 1 because the derivative of the output with respect to itself is 1
    adjoints(outputIdx) = 1.0

    val steps = scala.collection.mutable.ListBuffer.empty[BackStep]

    // Walk backwards from the output node
    for i <- outputIdx to 0 by -1 do
      val node = tape(i)
      val adj = adjoints(i)
      if adj != 0.0 then
        node.op match
          case Op.Const | _: Op.Var => // leaf nodes — no parents to propagate to

          case Op.AddOp =>
            // d(a+b)/da = 1, d(a+b)/db = 1
            val List(li, ri) = node.parents: @unchecked
            pushAdj(steps, adjoints, li, adj, i, "∂(a+b)/∂a = 1")
            pushAdj(steps, adjoints, ri, adj, i, "∂(a+b)/∂b = 1")

          case Op.SubOp =>
            // d(a-b)/da = 1, d(a-b)/db = -1
            val List(li, ri) = node.parents: @unchecked
            pushAdj(steps, adjoints, li, adj, i, "∂(a−b)/∂a = 1")
            pushAdj(steps, adjoints, ri, -adj, i, "∂(a−b)/∂b = −1")

          case Op.MulOp =>
            // d(a*b)/da = b, d(a*b)/db = a
            val List(li, ri) = node.parents: @unchecked
            val lv = tape(li).value
            val rv = tape(ri).value
            pushAdj(steps, adjoints, li, scale(adj, rv), i, s"∂(a×b)/∂a = b = ${rv.toFmtString}")
            pushAdj(steps, adjoints, ri, scale(adj, lv), i, s"∂(a×b)/∂b = a = ${lv.toFmtString}")

          case Op.DivOp =>
            // d(a/b)/da = 1/b, d(a/b)/db = -a/b²
            val List(li, ri) = node.parents: @unchecked
            val lv = tape(li).value
            val rv = tape(ri).value
            pushAdj(steps, adjoints, li, adj / rv, i, s"∂(a÷b)/∂a = 1/b = ${(1.0 / rv).toFmtString}")
            // In this order, because b * b and 1 / (b * b) can be out of range when the result is not
            pushAdj(steps, adjoints, ri, scale(adj / rv, -node.value), i, s"∂(a÷b)/∂b = −a/b² = ${(-node.value / rv).toFmtString}")

          case Op.PowOp =>
            // d(a^b)/da = b*a^(b-1), d(a^b)/db = a^b * ln(a)
            val List(bi, ei) = node.parents: @unchecked
            val bv = tape(bi).value
            val ev = tape(ei).value
            val powResult = node.value
            pushAdj(steps, adjoints, bi, scale(adj, if ev == 0 then 0.0 else ev * math.pow(bv, ev - 1)), i, s"∂(aᵇ)/∂a = b·a^(b−1)")
            if tape(ei).op != Op.Const then // Constant exponents have no gradient — they are not variables being differentiated
              val slope = if bv == 0 && ev >= 0 then 0.0 else powResult * math.log(bv)
              pushAdj(steps, adjoints, ei, scale(adj, slope), i, s"∂(aᵇ)/∂b = aᵇ·ln(a)")
            end if

          case Op.MinOp | Op.MaxOp =>
            // Passes the adjoint to the selected argument. Where they are equal, half to each, which is consistent with a slope of 0 for |a| at 0
            val List(li, ri) = node.parents: @unchecked
            val (lv, rv) = (tape(li).value, tape(ri).value)
            val name = if node.op == Op.MinOp then "min" else "max"
            val left = if node.value.isNaN then Double.NaN else if lv == rv then 0.5 else if lv == node.value then 1.0 else 0.0
            pushAdj(steps, adjoints, li, scale(adj, left), i, s"∂$name(a,b)/∂a = ${left.toFmtString}")
            pushAdj(steps, adjoints, ri, scale(adj, 1.0 - left), i, s"∂$name(a,b)/∂b = ${(1.0 - left).toFmtString}")

          case Op.ModOp =>
            // a mod b = a - b * floor(a/b), where floor(a/b) is constant between jumps
            val List(li, ri) = node.parents: @unchecked
            val quotient = math.rint((tape(li).value - node.value) / tape(ri).value)
            pushAdj(steps, adjoints, li, adj, i, "∂(a mod b)/∂a = 1")
            pushAdj(steps, adjoints, ri, scale(adj, -quotient), i, s"∂(a mod b)/∂b = −⌊a/b⌋ = ${(-quotient).toFmtString}")

          case Op.Fn(fn) =>
            val List(pi) = node.parents: @unchecked
            val (slope, rule) = derivative(fn, tape(pi).value, node.value)
            pushAdj(steps, adjoints, pi, scale(adj, slope), i, rule)
      end if
    end for
    (adjoints, steps.toList)
  end reversePass

  /** `adj * slope`, except that a slope of 0 wins over an infinite or NaN adjoint, as an adjoint of 0 does over the slope: `reversePass` skips those nodes. */
  private def scale(adj: Double, slope: Double): Double = if slope == 0 then 0.0 else adj * slope

  /** The slope of `fn` at `a`, where its value is `value`, and the rule to display. */
  private def derivative(fn: UnaryOp, a: Double, value: Double): (Double, String) = fn match
    case UnaryOp.Neg => (-1.0, "∂(−a)/∂a = −1")
    case UnaryOp.Sin => (math.cos(a), s"∂sin(a)/∂a = cos(a) = ${math.cos(a).toFmtString}")
    case UnaryOp.Cos => (-math.sin(a), s"∂cos(a)/∂a = −sin(a) = ${(-math.sin(a)).toFmtString}")
    case UnaryOp.Tan =>
      val c = math.cos(a)
      (1.0 / (c * c), "∂tan(a)/∂a = 1/cos²(a)")
    case UnaryOp.Exp    => (value, s"∂exp(a)/∂a = exp(a) = ${value.toFmtString}")
    case UnaryOp.Log    => (1.0 / a, s"∂log(a)/∂a = 1/a = ${(1.0 / a).toFmtString}")
    case UnaryOp.Sqrt   => (1.0 / (2.0 * value), s"∂√a/∂a = 1/(2√a) = ${(1.0 / (2.0 * value)).toFmtString}")
    case UnaryOp.Sinh   => (math.cosh(a), s"∂sinh(a)/∂a = cosh(a) = ${math.cosh(a).toFmtString}")
    case UnaryOp.Cosh   => (math.sinh(a), s"∂cosh(a)/∂a = sinh(a) = ${math.sinh(a).toFmtString}")
    case UnaryOp.Tanh   => (1.0 - value * value, s"∂tanh(a)/∂a = 1−tanh²(a) = ${(1.0 - value * value).toFmtString}")
    case UnaryOp.Arcsin =>
      val slope = 1.0 / math.sqrt(1.0 - a * a)
      (slope, s"∂arcsin(a)/∂a = 1/√(1−a²) = ${slope.toFmtString}")
    case UnaryOp.Arccos =>
      val slope = -1.0 / math.sqrt(1.0 - a * a)
      (slope, s"∂arccos(a)/∂a = −1/√(1−a²) = ${slope.toFmtString}")
    case UnaryOp.Arctan =>
      val slope = 1.0 / (1.0 + a * a)
      (slope, s"∂arctan(a)/∂a = 1/(1+a²) = ${slope.toFmtString}")
    case UnaryOp.Gamma =>
      val slope = value * SpecialFunctions.digamma(a)
      (slope, s"∂Γ(a)/∂a = Γ(a)·ψ(a) = ${slope.toFmtString}")
    case UnaryOp.Abs | UnaryOp.Norm => // the same for scalars. At 0, where |a| has a kink, this uses the subgradient 0
      (math.signum(a), s"∂|a|/∂a = sign(a) = ${math.signum(a).toFmtString}")
    // Never reached: StepFunction replaces or rejects these while the tape is built
    case UnaryOp.Floor | UnaryOp.Ceil | UnaryOp.Sign => throw IllegalStateException(s"${fn.name} has no useful gradient")

  private def pushAdj(
      steps: scala.collection.mutable.ListBuffer[BackStep],
      adjoints: Array[Double],
      targetIdx: Int,
      increment: Double,
      fromIdx: Int,
      rule: String
  ): Unit =
    val before = adjoints(targetIdx)
    adjoints(targetIdx) += increment
    steps += BackStep(targetIdx, before, increment, fromIdx, rule)
  end pushAdj

  // ── Public API ────────────────────────────────────────────────────────────

  /** Compute value and all partial derivatives using reverse-mode AD.
    *
    * Returns the full computation tape, adjoints, backward steps for visualization, the function value and a map of partial derivatives.
    */
  def reverseGradient(
      expr: MathExpr[Double],
      env: Map[String, Double]
  ): Either[String, ReverseResult] =
    buildTape(expr, env).map { case (tape, outputIdx) =>
      val (adjoints, backSteps) = reversePass(tape, outputIdx)
      val partials = tape.zipWithIndex
        .collect { case (TapeNode(Op.Var(name), _, _, _), idx) =>
          name -> adjoints(idx)
        }
        .groupMap(_._1)(_._2)
        .map { case (name, adjs) => name -> adjs.sum }
      ReverseResult(tape, adjoints, backSteps, tape(outputIdx).value, partials)
    }

  /** Convenience: compute just the value and partials (like ForwardDiff.gradient). */
  def gradient(
      expr: MathExpr[Double],
      env: Map[String, Double]
  ): Either[String, ForwardDiff.DiffResult] =
    reverseGradient(expr, env).map(r => ForwardDiff.DiffResult(r.value, r.partials))

  /** Format helper for doubles. */
  extension (d: Double)
    private def toFmtString: String =
      if d == d.toLong.toDouble && !d.isInfinite then d.toLong.toString
      else f"$d%.6g"
  end extension

end ReverseDiff
