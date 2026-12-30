package mathlify

import scala.NamedTuple.NamedTuple
import scala.annotation.implicitNotFound

/** Part of a network, or all of it: a function of its inputs and of the parameters. Make one with [[layer]], chain them with `>>`, give two the same input with `&&&`, and put two
  * side by side with `***`.
  *
  * {{{
  * val dense = layer("h_k = tanh(sum_j W_kj x_j + b_k)", input = "x")
  * val output = layer("p = sum_k v_k x_k + c", input = "x")
  * val net = dense >> dense >> output
  * }}}
  *
  * The type says what goes in and out: `Layer[(x : 1), (h : 1), ...]` takes a vector called x and makes a vector called h. The names are only for people, as any two layers fit
  * together if the numbers of indices do. The types only hold names and numbers of indices, so a layer works with the arrays of any [[TensorBackend]].
  *
  * @tparam I
  *   the name of every input, and how many indices it has: `(x : 1)`
  * @tparam O
  *   the same for the output, or for each of them after `&&&`. See [[Layer.Output]] to accept any name
  * @tparam P
  *   the parameters of each layer that has any, and how many indices each has: `(W : 2, b : 1)`
  * @tparam S
  *   the free sizes of each layer that has any: `(k : Int)`
  */
final class Layer[I, O, P <: Tuple, S <: Tuple] private (private val takes: List[String], private val steps: List[Layer.Step], private val outputs: List[Int]):
  import Layer.*

  private def formulas: List[Formula] = steps.map(_.formula)

  /** Use the output of this as the input of `next`. Each layer has its own parameters, even if their names are the same. If this has several outputs, `next` takes as many inputs,
    * in the same order.
    */
  def >>[I2, O2, P2 <: Tuple, S2 <: Tuple](next: Layer[I2, O2, P2, S2])(using Fits[O, I2]): Layer[I, O2, Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    Layer(takes, steps ++ next.after(steps.size, k => Source.Made(outputs(k))), next.outputs.map(_ + steps.size))

  /** Give the same input to this and to `other`, and keep the outputs of both. A layer with several inputs can then join them:
    *
    * {{{
    * val same = layer("y_i = x_i", input = "x")
    * val add = layer("z_i = a_i + b_i", inputs = ("a", "b"))
    * val residual = (net &&& same) >> add
    * }}}
    *
    * The brackets are needed, as `>>` comes before `&&&`. The inputs are called what they are in this layer.
    */
  def &&&[I2, O2, P2 <: Tuple, S2 <: Tuple](other: Layer[I2, O2, P2, S2])(using SameInput[I, I2]): Layer[I, Both[O, O2], Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    Layer(takes, steps ++ other.after(steps.size, Source.Input(_)), outputs ++ other.outputs.map(_ + steps.size))

  /** Put this and `other` side by side, each with its own input and output. The inputs are those of this and then those of `other`, by name or in order:
    *
    * {{{
    * val both = encoder *** decoder
    * both((x = a, y = b))(params)
    * both((a, b))(params) // the only way if two inputs have the same name
    * }}}
    *
    * This comes before `>>`, so `f *** g >> h` is `(f *** g) >> h`.
    */
  def ***[I2, O2, P2 <: Tuple, S2 <: Tuple](other: Layer[I2, O2, P2, S2]): Layer[Both[I, I2], Both[O, O2], Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    Layer(takes ++ other.takes, steps ++ other.after(steps.size, k => Source.Input(k + takes.size)), outputs ++ other.outputs.map(_ + steps.size))

  /** The steps of this, when there are `n` others before them. */
  private def after(n: Int, input: Int => Source): List[Step] = steps.map(step =>
    step.copy(from = step.from.map {
      case Source.Input(k) => input(k)
      case Source.Made(m)  => Source.Made(m + n)
    })
  )

  /** The whole calculation, with the names of each layer numbered: `h1_k = tanh(sum_j W1_kj x_j + b1_k)` and so on. */
  def lines: List[Line] = numbered.flatMap(_.lines)

  /** The network as a [[https://mermaid.js.org Mermaid]] flowchart, to see how the layers are connected. GitHub draws it in a code block marked `mermaid`.
    *
    * Every layer is a box with its number, as in messages about sizes, and its formula as it was written. An arrow says what the next layer calls its input, unless that is clear
    * from the name of what it gets. The outputs have a thick border. To see the loss too, use `(net >> loss).mermaid`.
    */
  def mermaid: String = flowchart(AsciiMathSerializer.write(_), AsciiMathSerializer.indexed)

  /** The same, with the formulas as LaTeX between `$$`, which Mermaid shows as maths. Since version 13, it needs `@mermaid-js/plugin-math` for that. */
  def mermaidMaths: String =
    flowchart(line => s"$$$$${LatexSerializer.write(line)}$$$$", (name, indices) => s"$$$$${LatexSerializer.indexed(name, indices)}$$$$")

  private def flowchart(formula: Line => String, variable: (String, List[String]) => String): String =
    def escaped(text: String) = text.replace("&", "#amp;").replace("\"", "#quot;").replace("<", "#lt;").replace(">", "#gt;")
    val inputBoxes = takes.zipWithIndex.map { (name, k) =>
      // With the indices of the first layer that uses it
      val indices = steps.flatMap(step => step.formula.inputs.zip(step.from).collectFirst { case ((own, _), Source.Input(`k`)) => step.formula.indicesOf(own) }).head
      s"input${k + 1}([\"${escaped(variable(name, indices))}\"])"
    }
    val layerBoxes = formulas.zipWithIndex.map { (f, n) =>
      s"layer${n + 1}[\"${(s"<b>Layer ${n + 1}</b>" :: f.lines.map(line => escaped(formula(line)))).mkString("<br/>")}\"]"
    }
    val arrows = steps.zipWithIndex.flatMap { (step, n) =>
      step.formula.inputs.zip(step.from).map { case ((name, _), source) =>
        val (from, made) = source match
          case Source.Input(k) => (s"input${k + 1}", takes(k))
          case Source.Made(m)  => (s"layer${m + 1}", formulas(m).output)
        val label = if step.from.size > 1 || name != made then s"|\"${escaped(variable(name, Nil))}\"|" else ""
        s"$from -->$label layer${n + 1}"
      }
    }
    val style = List("classDef output stroke-width:4px", s"class ${outputs.map(n => s"layer${n + 1}").mkString(",")} output")
    ("flowchart TD" :: (inputBoxes ++ layerBoxes ++ arrows ++ style).map("  " + _)).mkString("\n")
  end flowchart

  /** The output, or everything that is wrong with the sizes of the arrays. Several inputs are a named tuple: `net((x = a, y = b))(params)`. So are several outputs. */
  def apply[In, T](in: Ranked[In, Rank[I]])(params: Params[In, P])(using backend: TensorBackend[In, T]): Either[String, Arrays[In, O]] =
    for
      env <- environment(inputs(in), arrays(params, formulas), formulas.size)
      values <- TensorBackend.evalLines(lines, env)
    yield result(values)

  /** The gradient of a loss by every parameter.
    *
    * @param loss
    *   a layer that turns the output into a number, such as `layer("L = (p - y)^2", input = "p")`. It takes as many inputs as there are outputs.
    * @param data
    *   what the loss needs besides the output, such as `(y = ...)`. There is no gradient by these, or by the inputs.
    */
  def gradient[In, T, X, L, Q <: Tuple, R <: Tuple](
      loss: Layer[X, Output[L, 0], Q, R]
  )(in: Ranked[In, Rank[I]], params: Params[In, P], data: Params[In, Q])(using backend: TensorBackend[In, T], fits: Fits[O, X]): Either[String, Gradient[In, O, P]] =
    val all = this >> loss
    val trained = all.numbered.take(formulas.size)
    for
      env <- all.environment(inputs(in), arrays(params, formulas) ++ arrays(data, loss.formulas), formulas.size)
      g <- TensorReverseDiff.gradientLines(all.lines, env, wrt = Some(trained.flatMap(_.params).toSet))
    yield new Gradient(
      Ranked.unchecked(g.value),
      result(g.values),
      group(trained.map(_.params.map(g.partials))),
      formulas.map(_.params.size)
    )
    end for
  end gradient

  /** Random parameters between -0.5 and 0.5, whose shapes fit together. The same seed gives the same numbers.
    *
    * @param in
    *   an example of the input, or of all of them
    * @param sizes
    *   the sizes that nothing else decides, for each layer that has any: `((k = 3), (k = 4))`, or just `(k = 3)` if only one does
    */
  def random[In, T](in: Ranked[In, Rank[I]], seed: Int = 1)(sizes: Sizes[S])(using backend: TensorBackend[In, T]): Either[String, Params[In, P]] =
    val random = scala.util.Random(seed)
    val asked = groups[Int](sizes, formulas.map(_.free.size))
    val inputShapes = inputs(in).map(backend.shape)
    val start = (List.empty[String], List.empty[List[List[Int]]], Vector.empty[List[Int]])
    val (problems, shapes, _) = steps.zip(asked).zipWithIndex.foldLeft(start) { case ((problems, shapes, made), ((step, sizes), n)) =>
      val formula = step.formula
      val in = step.from.map(_.pick(inputShapes, made))
      val (params, out) = formula.shapes(in, sizes)
      val tooSmall = formula.free.zip(sizes).collect { case ((name, _), size) if size < 1 => s"$name should be at least 1, not $size" }
      // The input can contradict itself, as x_ii has to be square
      val (mismatches, _) = formula.check(in.map(_.map(Some(_))), sources(step), formula.params.map(_._1).zip(params).toMap)
      (problems ++ (tooSmall ++ mismatches).map(m => s"Layer ${n + 1}: $m"), shapes :+ params, made :+ out)
    }
    def array(shape: List[Int]): In = backend.fromElements(shape, Vector.fill(shape.product)(random.nextDouble() - 0.5))
    if problems.isEmpty then Right(group(shapes.map(_.map(array)))) else Left(problems.mkString("\n"))
    end if
  end random

  /** The lines and parameters of each layer, with names that no other layer has. */
  private lazy val numbered: List[Numbered] =
    val single = formulas.size == 1
    steps.zipWithIndex
      .foldLeft(Vector.empty[Numbered]) { case (before, (Step(formula, from), n)) =>
        val fromBefore = formula.inputs.map(_._1).zip(from.map(_.pick(inputNames, before.map(_.made)))).toMap
        def name(own: String) = fromBefore.getOrElse(own, if single then own else number(own, n + 1))
        before :+ Numbered(formula.rename(name), formula.params.map((own, _) => name(own)), name(formula.output))
      }
      .toList
  end numbered

  /** What [[apply]] gives, from the value of every line. */
  private def result[In](values: List[In]): Arrays[In, O] =
    val last = formulas.map(_.lines.size).scanLeft(-1)(_ + _).tail
    (outputs.map(n => values(last(n))) match
      case List(one) => one
      case several   => Tuple.fromArray(several.toArray[Any])
    ).asInstanceOf[Arrays[In, O]]
  end result

  /** The names of the inputs in [[lines]], where they have to differ from each other and from the numbered names of the layers. */
  private def inputNames: List[String] =
    val names = takes.map(name => if formulas.size > 1 && name.last.isDigit then number(name, 0) else name)
    names.zipWithIndex.map((name, k) => if names.count(_ == name) > 1 then s"${name}_${k + 1}" else name)
  end inputNames

  /** The arrays in what [[apply]] is given. */
  private def inputs[In](in: Ranked[In, Rank[I]]): List[In] =
    if takes.size == 1 then List(in.asInstanceOf[In]) else in.asInstanceOf[Product].productIterator.toList.asInstanceOf[List[In]]

  /** Where the inputs of a step come from, in words. */
  private def sources(step: Step): List[String] =
    val names = takes.zipWithIndex.map { (name, k) =>
      if takes.size == 1 then "the input has" else if takes.count(_ == name) > 1 then s"input ${k + 1} has" else s"$name has"
    }
    step.from.map(_.pick(names, steps.indices.map(n => s"layer ${n + 1} makes")))
  end sources

  /** Every array by its numbered name, once all sizes are known to fit.
    *
    * @param layers
    *   how many of the formulas are layers. The rest are the loss.
    */
  private def environment[In, T](in: List[In], params: List[List[In]], layers: Int)(using backend: TensorBackend[In, T]): Either[String, Map[String, In]] =
    val inputShapes = in.map(backend.shape(_).map(Option(_)))
    val start = (List.empty[String], Vector.empty[List[Option[Int]]])
    val (problems, _) = steps.zip(params).zipWithIndex.foldLeft(start) { case ((problems, made), ((step, arrays), n)) =>
      val formula = step.formula
      val (more, out) = formula.check(step.from.map(_.pick(inputShapes, made)), sources(step), formula.params.map(_._1).zip(arrays.map(backend.shape)).toMap)
      (problems ++ more.map(m => (if n < layers then s"Layer ${n + 1}: " else "Loss: ") + m), made :+ out)
    }
    Either.cond(problems.isEmpty, numbered.zip(params).flatMap((layer, arrays) => layer.params.zip(arrays)).toMap ++ inputNames.zip(in), problems.mkString("\n"))
  end environment
end Layer

object Layer:
  /** Evidence that the output of one layer can be the input of the next. */
  @implicitNotFound(
    "These layers don't fit together, as the numbers of indices are different. The first one makes ${Out}, and the next one takes ${In}. To give a layer several inputs, put brackets around the &&& before it: (f &&& g) >> h"
  )
  sealed trait Fits[Out, In]
  object Fits:
    given same: [Out, In] => (Ranks[Out] =:= Ranks[In]) => Fits[Out, In] = new Fits {}
  end Fits

  /** Evidence that two layers can have the same input. */
  @implicitNotFound("These layers can't have the same input, as the numbers of indices are different. The first one takes ${A}, and the other one takes ${B}")
  sealed trait SameInput[A, B]
  object SameInput:
    given same: [A, B] => (Ranks[A] =:= Ranks[B]) => SameInput[A, B] = new SameInput {}
  end SameInput

  /** The numbers of indices without the names, which don't have to be the same for layers to fit. */
  type Ranks[F] = F match
    case NamedTuple[names, ranks] => ranks

  /** What a layer makes: an array, or a named tuple of them if it has several outputs. */
  type Arrays[In, F] = F match
    case NamedTuple[names, ranks] => ArraysOf[In, names, ranks]

  type ArraysOf[In, Names <: Tuple, Ranks <: Tuple] = Ranks match
    case r *: EmptyTuple => Ranked[In, r]
    case _               => NamedTuple[Names, Tuple.Map[Ranks, [N] =>> Ranked[In, N]]]

  /** The outputs of two layers, or their inputs. If they have the same name, it is there twice, and the arrays can be told apart by their order. */
  type Both[A, B] = (A, B) match
    case (NamedTuple[names, ranks], NamedTuple[names2, ranks2]) => NamedTuple[Tuple.Concat[names, names2], Tuple.Concat[ranks, ranks2]]

  /** How many indices the output of a layer has, or its input. If it has several inputs, that is a number for each: `(x : 1, y : 2)`. */
  type Rank[F] = F match
    case NamedTuple[names, ranks] => Only[F, ranks]

  type Only[F, Ranks] = Ranks match
    case r *: EmptyTuple => r
    case _               => F

  /** The output of a layer, to accept any that makes a matrix, whatever its name: `def f[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 2], P, S])`. */
  type Output[Name, R] = NamedTuple[Tuple1[Name], Tuple1[R]]

  /** The parameters of a layer, by name. */
  type Group[In, L] = L match
    case NamedTuple[names, ranks] => NamedTuple[names, Tuple.Map[ranks, [N] =>> Ranked[In, N]]]

  /** A group for each layer that has parameters, or just the group if only one does. */
  type Params[In, P <: Tuple] = P match
    case l *: EmptyTuple => Group[In, l]
    case _               => Tuple.Map[P, [L] =>> Group[In, L]]

  /** The free sizes of each layer that has any, or just those of the layer if only one does. */
  type Sizes[S <: Tuple] = S match
    case n *: EmptyTuple => n
    case _               => S

  /** @param partials
    *   the derivatives by each parameter, arranged like the parameters
    */
  final class Gradient[In, O, P <: Tuple] private[Layer] (val loss: Ranked[In, 0], val output: Arrays[In, O], val partials: Params[In, P], counts: List[Int]):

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

  /** Where an input of a step comes from: the inputs of the whole layer, or the output of an earlier step. Both count from 0. */
  private enum Source:
    case Input(k: Int)
    case Made(n: Int)

    def pick[A](inputs: Seq[A], made: Seq[A]): A = this match
      case Input(k) => inputs(k)
      case Made(n)  => made(n)
  end Source

  /** @param from
    *   where each input of the formula comes from
    */
  private case class Step(formula: Formula, from: List[Source])

  /** @param made
    *   the name of the output
    */
  private case class Numbered(lines: List[Line], params: List[String], made: String)

  /** Called by the code that [[layer]] generates, which has checked the formula and worked out the types. */
  def fromFormula[I, O, P <: Tuple, S <: Tuple](text: String, inputs: List[String]): Layer[I, O, P, S] =
    val formula = Formula.parse(text, inputs).fold(m => throw IllegalArgumentException(m), identity)
    Layer(inputs, List(Step(formula, inputs.indices.toList.map(Source.Input(_)))), List(0))
  end fromFormula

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
  * The output can go without a name if there is only one line: `layer("sum_j A_ij B_jk", input = "A")`. It is then called `out`, and its indices are in the order in which the
  * formula first mentions them, here i and k.
  *
  * Mistakes in the formula are compile errors, so it has to be written out in the code. Use [[Line.parse]] for one that is only known when the program runs.
  */
transparent inline def layer(inline text: String, inline input: String): Any = ${ LayerMacro.one('text, 'input) }

/** A layer with several inputs: `layer("C_ik = sum_j A_ij B_jk", inputs = ("A", "B"))`. */
transparent inline def layer(inline text: String, inline inputs: Tuple): Any = ${ LayerMacro.several('text, 'inputs) }
