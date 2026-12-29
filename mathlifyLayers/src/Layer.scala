package mathlify

import scala.NamedTuple.NamedTuple
import scala.annotation.implicitNotFound

/** Part of a network, or all of it: a function of one input and of the parameters. Make one with [[layer]], and chain them with `>>`.
  *
  * {{{
  * val dense = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
  * val output = layer("p = sum_k v_k x_k + c", input = "x")
  * val net = dense >> dense >> output
  * }}}
  *
  * The types only hold names and numbers of indices, so a layer works with the arrays of any [[TensorBackend]].
  *
  * @tparam I
  *   the number of indices of the input
  * @tparam O
  *   the number of indices of the output
  * @tparam P
  *   a [[Layer.Fields]] for each layer that has parameters
  * @tparam S
  *   the names of the free sizes of each layer that has any
  */
final class Layer[I, O, P <: Tuple, S <: Tuple] private (private val formulas: List[Formula]):
  import Layer.*

  /** Use the output of this as the input of `next`. Each layer has its own parameters, even if their names are the same. */
  def >>[I2, O2, P2 <: Tuple, S2 <: Tuple](next: Layer[I2, O2, P2, S2])(using Fits[O, I2]): Layer[I, O2, Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    Layer(formulas ++ next.formulas)

  /** The whole calculation, with the names of each layer numbered: `h1_k = tanh(sum_j W1_kj x_j + b1_k)` and so on. */
  def lines: List[Line] = numbered.flatMap(_.lines)

  /** The output, or everything that is wrong with the sizes of the arrays. */
  def apply[In, T](in: Ranked[In, I])(params: Params[In, P])(using backend: TensorBackend[In, T]): Either[String, Ranked[In, O]] =
    for
      env <- environment(in.value, arrays(params, formulas), formulas.size)
      values <- TensorBackend.evalLines(lines, env)
    yield Ranked.unchecked(values.last)

  /** The gradient of a loss by every parameter.
    *
    * @param loss
    *   a layer that turns the output into a number, such as `layer("L = (p - y)^2", input = "p")`
    * @param data
    *   what the loss needs besides the output, such as `(y = ...)`. There is no gradient by these.
    */
  def gradient[In, T, Q <: Tuple, R <: Tuple](
      loss: Layer[O, 0, Q, R]
  )(in: Ranked[In, I], params: Params[In, P], data: Params[In, Q])(using backend: TensorBackend[In, T]): Either[String, Gradient[In, O, P]] =
    val all = Layer[I, 0, Tuple, Tuple](formulas ++ loss.formulas)
    val trained = all.numbered.take(formulas.size)
    for
      env <- all.environment(in.value, arrays(params, formulas) ++ arrays(data, loss.formulas), formulas.size)
      g <- TensorReverseDiff.gradientLines(all.lines, env, wrt = Some(trained.flatMap(_.params).toSet))
    yield new Gradient(
      Ranked.unchecked(g.value),
      Ranked.unchecked(g.values(trained.map(_.lines.size).sum - 1)),
      group(trained.map(_.params.map(g.partials))),
      formulas.map(_.params.size)
    )
    end for
  end gradient

  /** Random parameters between -0.5 and 0.5, whose shapes fit together. The same seed gives the same numbers.
    *
    * @param in
    *   an example of the input
    * @param sizes
    *   the sizes that nothing else decides, for each layer that has any: `((k = 3), (k = 4))`, or just `(k = 3)` if only one does
    */
  def random[In, T](in: Ranked[In, I], seed: Int = 1)(sizes: Sizes[S])(using backend: TensorBackend[In, T]): Either[String, Params[In, P]] =
    val random = scala.util.Random(seed)
    val asked = groups[Int](sizes, formulas.map(_.free.size))
    val start = (List.empty[String], List.empty[List[List[Int]]], backend.shape(in.value))
    val (problems, shapes, _) = formulas.zip(asked).zipWithIndex.foldLeft(start) { case ((problems, shapes, in), ((formula, sizes), n)) =>
      val (params, out) = formula.shapes(in, sizes)
      val tooSmall = formula.free.zip(sizes).collect { case ((name, _), size) if size < 1 => s"$name should be at least 1, not $size" }
      // The input can contradict itself, as x_ii has to be square
      val (mismatches, _) = formula.check(in.map(Some(_)), source(n), formula.params.map(_._1).zip(params).toMap)
      (problems ++ (tooSmall ++ mismatches).map(m => s"Layer ${n + 1}: $m"), shapes :+ params, out)
    }
    def array(shape: List[Int]): In = backend.fromElements(shape, Vector.fill(shape.product)(random.nextDouble() - 0.5))
    if problems.isEmpty then Right(group(shapes.map(_.map(array)))) else Left(problems.mkString("\n"))
    end if
  end random

  /** The lines and parameters of each layer, with names that no other layer has. */
  private lazy val numbered: List[Numbered] =
    val single = formulas.size == 1
    formulas.zipWithIndex
      .scanLeft(Numbered(Nil, Nil, inputName)) { case (before, (formula, n)) =>
        def name(own: String) = if own == formula.input then before.output else if single then own else number(own, n + 1)
        Numbered(formula.rename(name), formula.params.map((own, _) => name(own)), name(formula.output))
      }
      .tail
  end numbered

  private def inputName: String =
    val name = formulas.head.input
    if formulas.size > 1 && name.last.isDigit then number(name, 0) else name
    end if
  end inputName

  /** Where the input of a layer comes from. */
  private def source(n: Int): String = if n == 0 then "the input has" else s"layer $n makes"

  /** Every array by its numbered name, once all sizes are known to fit.
    *
    * @param layers
    *   how many of the formulas are layers. The rest are the loss.
    */
  private def environment[In, T](in: In, params: List[List[In]], layers: Int)(using backend: TensorBackend[In, T]): Either[String, Map[String, In]] =
    val start = (List.empty[String], backend.shape(in).map(Option(_)))
    val (problems, _) = formulas.zip(params).zipWithIndex.foldLeft(start) { case ((problems, shape), ((formula, arrays), n)) =>
      val (more, out) = formula.check(shape, source(n), formula.params.map(_._1).zip(arrays.map(backend.shape)).toMap)
      (problems ++ more.map(m => (if n < layers then s"Layer ${n + 1}: " else "Loss: ") + m), out)
    }
    Either.cond(problems.isEmpty, numbered.zip(params).flatMap((layer, arrays) => layer.params.zip(arrays)).toMap.updated(inputName, in), problems.mkString("\n"))
  end environment
end Layer

object Layer:
  /** Evidence that the output of one layer can be the input of the next. */
  @implicitNotFound("These layers don't fit together. Number of indices that the first one makes: ${Out}. Number that the next one takes: ${In}")
  sealed trait Fits[Out, In]
  object Fits:
    given same: [N] => Fits[N, N] = new Fits[N, N] {}
  end Fits

  /** The names of a layer's parameters, and how many indices each has. */
  final class Fields[Names <: Tuple, Ranks <: Tuple] private ()

  /** The parameters of a layer, by name. */
  type Group[In, L] = L match
    case Fields[names, ranks] => NamedTuple[names, Tuple.Map[ranks, [N] =>> Ranked[In, N]]]

  /** A group for each layer that has parameters, or just the group if only one does. */
  type Params[In, P <: Tuple] = P match
    case l *: EmptyTuple => Group[In, l]
    case _               => Tuple.Map[P, [L] =>> Group[In, L]]

  type SizeGroup[Names] = Names match
    case n *: ns => NamedTuple[n *: ns, Tuple.Map[n *: ns, [_] =>> Int]]

  /** The free sizes of each layer that has any, or just those of the layer if only one does. */
  type Sizes[S <: Tuple] = S match
    case n *: EmptyTuple => SizeGroup[n]
    case _               => Tuple.Map[S, SizeGroup]

  /** @param partials
    *   the derivatives by each parameter, arranged like the parameters
    */
  final class Gradient[In, O, P <: Tuple] private[Layer] (val loss: Ranked[In, 0], val output: Ranked[In, O], val partials: Params[In, P], counts: List[Int]):

    /** One step of gradient descent: every parameter minus `rate` times its derivative. */
    def descend[T](params: Params[In, P], rate: Double)(using backend: TensorBackend[In, T]): Either[String, Params[In, P]] =
      def move(p: In, slope: In): Either[String, In] =
        val axes = backend.shape(p).indices.toList.map(k => Core.Axis(k.toString))
        for
          change <- backend.binary(Core.BinaryOp.Mul, backend.read(slope, axes), backend.literal(rate))
          moved <- backend.binary(Core.BinaryOp.Sub, backend.read(p, axes), change)
        yield backend.write(moved, axes)
        end for
      end move
      val moved = groups[In](params, counts).zip(groups[In](partials, counts)).map((ps, slopes) => all(ps.zip(slopes).map(move(_, _))))
      all(moved).map(group(_))
    end descend
  end Gradient

  private case class Numbered(lines: List[Line], params: List[String], output: String)

  /** Called by the code that [[layer]] generates, which has checked the formula and worked out the types. */
  def fromFormula[I, O, P <: Tuple, S <: Tuple](text: String, input: String): Layer[I, O, P, S] =
    Layer(List(Formula.parse(text, input).fold(m => throw IllegalArgumentException(m), identity)))

  /** `W1` for the W of layer 1. A name that ends in a digit is kept apart from its number, as `x1` in layer 2 is not `x` in layer 12. */
  private def number(name: String, n: Int): String = if name.last.isDigit then s"${name}_$n" else s"$name$n"

  /** The values in nested tuples, with an empty list for each layer that has none. */
  private def groups[A](tuples: Any, counts: List[Int]): List[List[A]] =
    def values(tuple: Any): List[Any] = tuple.asInstanceOf[Product].productIterator.toList
    val present = if counts.count(_ > 0) == 1 then List(tuples) else values(tuples)
    counts
      .foldLeft((List.empty[List[A]], present)) { case ((done, rest), n) => if n == 0 then (done :+ Nil, rest) else (done :+ values(rest.head).asInstanceOf[List[A]], rest.tail) }
      ._1
  end groups

  private def arrays[In](params: Any, formulas: List[Formula]): List[List[In]] = groups(params, formulas.map(_.params.size))

  /** The opposite of `arrays`. */
  private def group[In, P <: Tuple](arrays: List[List[In]]): Params[In, P] =
    def tuple(values: List[Any]): Tuple = Tuple.fromArray(values.toArray[Any])
    (arrays.filter(_.nonEmpty).map(tuple) match
      case List(one) => one
      case several   => tuple(several)
    ).asInstanceOf[Params[In, P]]
  end group

  private def all[A](results: List[Either[String, A]]): Either[String, List[A]] =
    results.collectFirst { case Left(m) => m }.toLeft(results.collect { case Right(a) => a })
end Layer

/** A layer with this formula, which can have several lines. The last one is the output, and every name that isn't defined or the input is a parameter.
  *
  * Mistakes in the formula are compile errors, so it has to be written out in the code. Use [[Line.parse]] for one that is only known when the program runs.
  */
transparent inline def layer(inline text: String, inline input: String): Any = ${ LayerMacro.impl('text, 'input) }
