package mathlify

import org.scalacheck.Gen
import Core.*

/** Random expressions with indices, whose result is a number. */
object RandomTensorExpr:

  type Env = Map[String, Tensor[Double]]

  /** Indices are called i if they have size 2 and j if they have size 3. */
  val sizes: Map[String, Int] = Map("i" -> 2, "j" -> 3)

  /** The variables, with the names of their axes. */
  val variables: Map[String, List[String]] =
    Map("k" -> Nil, "x" -> List("i"), "y" -> List("j"), "A" -> List("i", "j"), "S" -> List("i", "i"))

  private val number: Gen[Core] = Gen.choose(-30, 30).map(v => Lit(v / 10.0))

  /** A variable, whose indices can be any in scope of the right size, including the same one twice. */
  private def variable(scope: List[Axis]): Gen[Core] =
    val possible = variables.toList.sortBy(_._1).filter(_._2.forall(name => scope.exists(_.name == name)))
    Gen.oneOf(possible).flatMap { (name, axes) =>
      axes.foldLeft(Gen.const(List.empty[Axis]))((chosen, axis) => Gen.zip(chosen, Gen.oneOf(scope.filter(_.name == axis))).map(_ :+ _)).map {
        case Nil     => Var(name)
        case indices => Indexed(name, indices)
      }
    }
  end variable

  /** Tensors of positions, with their indices and the index that they are positions of. */
  private val positions: List[(String, List[String], String)] = List(("s", List("i"), "j"), ("t", List("j"), "i"), ("u", List("i", "j"), "i"), ("n_1", Nil, "j"))

  /** An element of A or S that is looked up on one axis or both. The same index can be used in several places. */
  private def lookup(scope: List[Axis]): Gen[Core] =
    def oneOf(name: String) = Gen.oneOf(scope.filter(_.name == name))
    def place(name: String): Gen[Position] =
      val from = positions.filter((_, own, of) => of == name && own.forall(o => scope.exists(_.name == o)))
      val along = Option.when(scope.exists(_.name == name))(oneOf(name).map(Position.Along(_)))
      val looked = from.map((by, own, _) => own.foldLeft(Gen.const(List.empty[Axis]))((done, o) => Gen.zip(done, oneOf(o)).map(_ :+ _)).map(Position.From(by, _)))
      Gen.oneOf(looked ++ along).flatMap(identity)
    end place
    val possible = List("A", "S").filter(_ => scope.exists(_.name == "i") && scope.exists(_.name == "j"))
    if possible.isEmpty then variable(scope)
    else
      Gen
        .oneOf(possible)
        .flatMap(base => variables(base).foldLeft(Gen.const(List.empty[Position]))((done, axis) => Gen.zip(done, place(axis)).map(_ :+ _)).map(at => base -> at))
        .map { (base, at) =>
          val along = at.collect { case Position.Along(axis) => axis }
          if along.size == at.size then Indexed(base, along) else Lookup(base, at)
          end if
        }
    end if
  end lookup

  // Without a gradient, or, for Gamma, not supported yet
  private val functions = UnaryOp.values.toList.filterNot(Set(UnaryOp.Floor, UnaryOp.Ceil, UnaryOp.Sign, UnaryOp.Gamma))

  /** @param scope
    *   the sums around this expression
    */
  private def expr(depth: Int, scope: List[Axis]): Gen[Core] =
    if depth == 0 then Gen.frequency(5 -> variable(scope), 2 -> lookup(scope), 1 -> number)
    else
      val sub = Gen.lzy(Gen.choose(0, depth - 1).flatMap(expr(_, scope)))
      Gen.frequency(
        1 -> variable(scope),
        6 -> sum(depth, scope),
        6 -> Gen.zip(Gen.oneOf(BinaryOp.Add, BinaryOp.Sub, BinaryOp.Mul), sub, sub).map(Binary(_, _, _)),
        3 -> Gen.zip(Gen.oneOf(BinaryOp.values.toList), sub, sub).map(Binary(_, _, _)),
        1 -> Gen.zip(sub, Gen.choose(-2, 3)).map((a, n) => Binary(BinaryOp.Pow, a, Lit(n.toDouble))),
        4 -> Gen.zip(Gen.oneOf(functions), sub).map(Unary(_, _)),
        3 -> sumOfProducts(scope),
        2 -> softmax(depth, scope)
      )

  /** These are computed all at once, so they should come up often, with every combination of axes. */
  private def sumOfProducts(scope: List[Axis]): Gen[Core] =
    for
      names <- Gen.oneOf(List("i"), List("j"), List("i", "j"), List("i", "i"))
      over = names.zipWithIndex.map((name, k) => Axis(name, scope.size + 1 + k))
      l <- Gen.oneOf(variable(over ::: scope), lookup(over ::: scope))
      r <- variable(over ::: scope)
    yield over.foldRight(Binary(BinaryOp.Mul, l, r): Core)(SumOver(_, _))

  /** `log(sum_i e^z)`, `e^y / sum_i e^z` or the logarithm of that. */
  private def softmax(depth: Int, scope: List[Axis]): Gen[Core] =
    def exp(z: Core): Gen[Core] = Gen.oneOf(Unary(UnaryOp.Exp, z), Binary(BinaryOp.Pow, Lit(math.E), z))
    for
      name <- Gen.oneOf("i", "j")
      axis = Axis(name, scope.size + 1)
      z <- expr(depth - 1, axis :: scope).flatMap(exp)
      y <- expr(depth - 1, scope).flatMap(exp)
      total = SumOver(axis, z)
      share = Binary(BinaryOp.Div, y, total)
      e <- Gen.oneOf(Unary(UnaryOp.Log, total), share, Unary(UnaryOp.Log, share))
    yield e
    end for
  end softmax

  private def sum(depth: Int, scope: List[Axis]): Gen[Core] =
    for
      name <- Gen.oneOf("i", "j")
      axis = Axis(name, scope.size + 1)
      body <- expr(depth - 1, axis :: scope)
    yield SumOver(axis, body)

  val scalar: Gen[Core] = Gen.choose(2, 5).flatMap(sum(_, Nil))

  private val places: Gen[Env] = positions.foldLeft(Gen.const(Map.empty: Env)) { case (rest, (name, own, of)) =>
    val shape = own.map(sizes)
    Gen.zip(rest, Gen.listOfN(shape.product, Gen.choose(0, sizes(of) - 1))).map((env, values) => env.updated(name, Tensor.Dense(shape, values.map(_.toDouble).toVector)))
  }

  val env: Gen[Env] =
    variables.toList.sortBy(_._1).foldLeft(places) { case (rest, (name, axes)) =>
      val shape = axes.map(sizes)
      Gen.zip(rest, Gen.listOfN(shape.product, Gen.choose(-2.0, 2.0))).map((env, values) => env.updated(name, Tensor.Dense(shape, values.toVector)))
    }

  /** The same calculation in several lines, by giving names to random parts of the expression. The indices of a part can be in any order. */
  def lines(expr: Core): Gen[List[Line]] =
    def parts(e: Core): List[Core] = e match
      case SumOver(_, body) => e :: parts(body)
      case Unary(_, arg)    => e :: parts(arg)
      case Binary(_, l, r)  => e :: parts(l) ::: parts(r)
      case _                => Nil
    def replace(e: Core, part: Core, by: Core): Core =
      if e == part then by
      else
        e match
          case SumOver(axis, body) => SumOver(axis, replace(body, part, by))
          case Unary(op, arg)      => Unary(op, replace(arg, part, by))
          case Binary(op, l, r)    => Binary(op, replace(l, part, by), replace(r, part, by))
          case _                   => e
    def free(e: Core, axes: Set[Axis]): Core = e match
      case Indexed(base, own) => Indexed(base, own.map(a => if axes.contains(a) then Axis(a.name) else a))
      case Lookup(base, at)   =>
        def freed(a: Axis) = if axes.contains(a) then Axis(a.name) else a
        Lookup(
          base,
          at.map {
            case Position.Along(a)       => Position.Along(freed(a))
            case Position.From(by, axes) => Position.From(by, axes.map(freed))
          }
        )
      case SumOver(axis, body) => SumOver(axis, free(body, axes))
      case Unary(op, arg)      => Unary(op, free(arg, axes))
      case Binary(op, l, r)    => Binary(op, free(l, axes), free(r, axes))
      case _                   => e

    def go(lines: List[Line], count: Int): Gen[List[Line]] =
      // Indices are told apart by number here, but by name on the left of a line
      val possible = parts(lines.last.expr).filter(part => part != lines.last.expr && freeAxes(part).map(_.name).distinct.size == freeAxes(part).size)
      if count == 0 || possible.isEmpty then Gen.const(lines)
      else
        for
          part <- Gen.oneOf(possible)
          axes <- Gen.oneOf(freeAxes(part).permutations.toList)
          name = s"part$count"
          use = if axes.isEmpty then Var(name) else Indexed(name, axes)
          line = Line(Some(name), axes.map(_.name), free(part, axes.toSet))
          all <- go(lines.init ::: List(line, Line(replace(lines.last.expr, part, use))), count - 1)
        yield all
      end if
    end go
    Gen.choose(1, 3).flatMap(go(List(Line(expr)), _))
  end lines

  /** Every value of moderate size, and no operation at or very near a point where it has no derivative. */
  def isRegular(expr: Core, env: Env): Boolean =
    val away = 1e-2
    def ok(node: TensorBackend.Node[ReferenceBackend.Named[Double]]): Boolean =
      def arg(k: Int): Vector[Double] = node.args(k).value.values
      def pairs(f: (Double, Double) => Boolean): Boolean =
        val (l, r) = (node.args(0).value, node.args(1).value)
        val extents = (l.extents ++ r.extents).distinct
        TensorEvaluator.positions(extents.map(_._2)).map(extents.map(_._1).zip(_).toMap).forall(at => f(l.at(at), r.at(at)))
      end pairs
      node.value.values.forall(_.abs <= 1e3) && node.args.forall(ok) && (node.expr match
        case Unary(op, _) =>
          import UnaryOp.*
          op match
            case Log if node.rule != TensorBackend.Rule.Plain => true
            case Abs | Norm | Log | Sqrt                      => arg(0).forall(_.abs > away)
            case Arcsin | Arccos                              => arg(0).forall(_.abs < 1 - away)
            case Tan                                          => arg(0).forall(v => math.cos(v).abs > away)
            case _                                            => true
          end match
        case Binary(op, _, exponent) =>
          import BinaryOp.*
          op match
            case Div       => arg(1).forall(_.abs > away)
            case Pow       => pairs((b, e) => b > away || (exponent.isInstanceOf[Lit] && e.isWhole && b.abs > away))
            case Min | Max => pairs((a, b) => (a - b).abs > away)
            case Mod       => pairs((a, b) => b.abs > away && (a / b - (a / b).round).abs > away)
            case _         => true
          end match
        case _ => true)
    end ok
    TensorEvaluator
      .extents(expr, env.view.mapValues(_.shape).toMap, sizes)
      .flatMap(TensorBackend.trace[Tensor[Double], ReferenceBackend.Named[Double]](expr, env, _))
      .exists(ok)
  end isRegular
end RandomTensorExpr
