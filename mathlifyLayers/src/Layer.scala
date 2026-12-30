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
final class Layer[I, O, P <: Tuple, S <: Tuple] private (
    private val takes: List[String],
    private val slots: List[Formula],
    private val steps: List[Layer.Step],
    private val outputs: List[Layer.Source]
):
  import Layer.*

  private def formulas: List[Formula] = steps.map(_.formula)

  /** Use the output of this as the input of `next`. Each layer has its own parameters, even if their names are the same. If this has several outputs, `next` takes as many inputs,
    * in the same order.
    */
  def >>[I2, O2, P2 <: Tuple, S2 <: Tuple](next: Layer[I2, O2, P2, S2])(using Fits[O, I2]): Layer[I, O2, Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    Layer(takes, slots ++ next.slots, steps ++ next.stepsAfter(this, outputs(_)), next.outputs.map(_.after(steps.size, outputs(_))))

  /** Give the same input to this and to `other`, and keep the outputs of both. A layer with several inputs can then join them:
    *
    * {{{
    * val add = layer("z_i = a_i + b_i", inputs = ("a", "b"))
    * val residual = (net &&& Layer.id[(x : 1)]) >> add
    * }}}
    *
    * The brackets are needed, as `>>` comes before `&&&`. The inputs are called what they are in this layer.
    */
  def &&&[I2, O2, P2 <: Tuple, S2 <: Tuple](other: Layer[I2, O2, P2, S2])(using SameInput[I, I2]): Layer[I, Both[O, O2], Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    Layer(takes, slots ++ other.slots, steps ++ other.stepsAfter(this, Source.Input(_)), outputs ++ other.outputs.map(_.after(steps.size, Source.Input(_))))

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
    def input(k: Int) = Source.Input(k + takes.size)
    Layer(takes ++ other.takes, slots ++ other.slots, steps ++ other.stepsAfter(this, input), outputs ++ other.outputs.map(_.after(steps.size, input)))
  end ***

  /** Use this layer in several places with the same parameters. They are only given once, and the gradient is that of all the places together.
    *
    * {{{
    * dense.shared(d => (d *** d) >> distance)                    // compare two inputs
    * cell.shared(c => (c *** Layer.id[(x : 1)]) >> c)            // two steps of a recurrent network
    * }}}
    *
    * Its parameters come before those of the other layers.
    *
    * @param network
    *   given this layer without its parameters. It has to use it, and must not keep it for later.
    */
  def shared[I2, O2, P2 <: Tuple, S2 <: Tuple](
      network: Layer[I, O, EmptyTuple, EmptyTuple] => Layer[I2, O2, P2, S2]
  ): Layer[I2, O2, Tuple.Concat[P, P2], Tuple.Concat[S, S2]] =
    val key = new Object
    val inside = network(Layer(takes, Nil, steps.map(_.mapSlot { case Slot.Own(k) => Slot.Shared(key, k); case other => other }), outputs))
    require(
      slots.isEmpty || inside.steps.exists(_.slot match
        case Slot.Shared(`key`, _) => true;
        case _                     => false),
      "The network doesn't use the shared layer"
    )
    val bound = inside.steps.map(_.mapSlot {
      case Slot.Shared(`key`, k) => Slot.Own(k)
      case Slot.Own(k)           => Slot.Own(k + slots.size)
      case other                 => other
    })
    Layer(inside.takes, slots ++ inside.slots, bound, inside.outputs)
  end shared

  /** What each step is called in the middle of a sentence: its name, or `layer 2`. Those with the same name are numbered. */
  private lazy val labels: List[String] =
    val names = steps.map(_.name)
    names.zipWithIndex.map {
      case (Some(name), n) if names.count(_.contains(name)) > 1 => s"$name ${names.take(n + 1).count(_.contains(name))}"
      case (Some(name), _)                                      => name
      case (None, n)                                            => s"layer ${n + 1}"
    }
  end labels

  /** The same, at the start of a line. A given name stays as it was written. */
  private def title(n: Int): String = if steps(n).name.isEmpty then labels(n).capitalize else labels(n)

  /** This layer `n` times in a row, with the same parameters each time. */
  def loop(n: Int)(using Fits[O, I]): Layer[I, O, P, S] =
    require(n >= 1, s"A layer can't be repeated $n times")
    (1 until n).foldLeft(this) { (done, _) =>
      Layer(takes, slots, done.steps ++ after(done.steps.size, 0, done.outputs(_)), outputs.map(_.after(done.steps.size, done.outputs(_))))
    }
  end loop

  /** This layer N times in a row, with different parameters each time: `dense.stack[3]` is `dense >> dense >> dense`. */
  def stack[N <: Int](using n: ValueOf[N], fits: Fits[O, I]): Layer[I, O, Repeat[P, N], Repeat[S, N]] =
    require(n.value >= 1, s"A layer can't be repeated ${n.value} times")
    val all = (1 until n.value).foldLeft[Layer[I, O, ?, ?]](this)((done, _) => done >> this)
    Layer(all.takes, all.slots, all.steps, all.outputs)
  end stack

  /** Choose, reorder or copy outputs by their positions, counting from 0: `pick[(1, 0)]` swaps two, `pick[(0, 0)]` makes two of the first, and `pick[1]` keeps only the second. */
  inline def pick[K]: Layer[I, Picked[O, Picks[K]], P, S] =
    checkPositions[Picks[K], Names[O]]
    picked(compiletime.constValueTuple[Picks[K]].toList.asInstanceOf[List[Int]])
  end pick

  /** Called by the code of [[pick]]. */
  def picked[O2](positions: List[Int]): Layer[I, O2, P, S] = Layer(takes, slots, steps, positions.map(outputs))

  /** The steps of this, when there are others before them. */
  private def after(stepsBefore: Int, slotsBefore: Int, input: Int => Source): List[Step] =
    steps.map(step =>
      step
        .copy(from = step.from.map(_.after(stepsBefore, input)))
        .mapSlot { case Slot.Own(k) => Slot.Own(k + slotsBefore); case other => other }
    )

  private def stepsAfter(before: Layer[?, ?, ?, ?], input: Int => Source): List[Step] = after(before.steps.size, before.slots.size, input)

  /** The whole calculation, with the names of each layer numbered: `h1_k = tanh(sum_j W1_kj x_j + b1_k)` and so on. */
  def lines: List[Line] = numbered.flatMap(_.lines)

  /** The network as a [[https://mermaid.js.org Mermaid]] flowchart, to see how the layers are connected. GitHub draws it in a code block marked `mermaid`.
    *
    * Every layer is a box with its number, or its name if it has one, as in messages about sizes, and its formula as it was written. An arrow says what the next layer calls its
    * input, unless that is clear from the name of what it gets. The outputs have a thick border. To see the loss too, use `(net >> loss).mermaid`.
    */
  def mermaid: String = flowchart(AsciiMathSerializer.write(_), AsciiMathSerializer.indexed)

  /** The same, with the formulas as LaTeX between `$$`, which Mermaid shows as maths. Since version 13, it needs `@mermaid-js/plugin-math` for that. */
  def mermaidMaths: String =
    flowchart(line => s"$$$$${LatexSerializer.write(line)}$$$$", (name, indices) => s"$$$$${LatexSerializer.indexed(name, indices)}$$$$")

  private def flowchart(formula: Line => String, variable: (String, List[String]) => String): String =
    def escaped(text: String) = text.replace("&", "#amp;").replace("\"", "#quot;").replace("<", "#lt;").replace(">", "#gt;")
    val inputBoxes = takes.zipWithIndex.map { (name, k) =>
      // With the indices of the first layer that uses it
      val indices =
        steps.flatMap(step => step.formula.inputs.zip(step.from).collectFirst { case ((own, _), Source.Input(`k`)) => step.formula.indicesOf(own) }).headOption.getOrElse(Nil)
      s"input${k + 1}([\"${escaped(variable(name, indices))}\"])"
    }
    val layerBoxes = steps.zipWithIndex.map { (step, n) =>
      val first = firstUse(step.slot)
      val heading = s"<b>${escaped(title(n))}</b>" + (if first < n && step.formula.params.nonEmpty then s" (parameters of ${escaped(labels(first))})" else "")
      s"layer${n + 1}[\"${(heading :: step.formula.lines.map(line => escaped(formula(line)))).mkString("<br/>")}\"]"
    }
    def box(source: Source) = source match
      case Source.Input(k) => s"input${k + 1}"
      case Source.Made(n)  => s"layer${n + 1}"
    val arrows = steps.zipWithIndex.flatMap { (step, n) =>
      step.formula.inputs.zip(step.from).map { case ((name, _), source) =>
        val made = source.pick(takes, formulas.map(_.output))
        val label = if step.from.size > 1 || name != made then s"|\"${escaped(variable(name, Nil))}\"|" else ""
        s"${box(source)} -->$label layer${n + 1}"
      }
    }
    val style = List("classDef output stroke-width:4px", s"class ${outputs.map(box).distinct.mkString(",")} output")
    ("flowchart TD" :: (inputBoxes ++ layerBoxes ++ arrows ++ style).map("  " + _)).mkString("\n")
  end flowchart

  /** The output, or everything that is wrong with the sizes of the arrays. Several inputs are a named tuple: `net((x = a, y = b))(params)`. So are several outputs. */
  def apply[In, T](in: Ranked[In, Rank[I]])(params: Params[In, P])(using backend: TensorBackend[In, T]): Either[String, Arrays[In, O]] =
    values(in, params).map(result(supplied(in), _))

  /** Like [[apply]], but with everything on the way to the output, layer by layer. */
  def trace[In, T](in: Ranked[In, Rank[I]])(params: Params[In, P])(using backend: TensorBackend[In, T]): Either[String, List[Traced[In]]] =
    values(in, params).map { all =>
      val known = arrays(params, slots)
      steps.zip(lastLines).zipWithIndex.map { case ((step, last), n) =>
        val lines = step.formula.lines
        val own = step.slot match
          case Slot.Own(k) => known(k)
          case _           => Nil // `values` has checked that there are none of these
        Traced(n + 1, labels(n), lines.zip(all.slice(last + 1 - lines.size, last + 1)), step.formula.params.map(_._1).zip(own))
      }
    }

  /** The value of every line. */
  private def values[In, T](in: Ranked[In, Rank[I]], params: Params[In, P])(using backend: TensorBackend[In, T]): Either[String, List[In]] =
    for
      env <- environment(inputs(in), arrays(params, slots), steps.size)
      values <- if steps.isEmpty then Right(Nil) else TensorBackend.evalLines(lines, env)
    yield values

  /** The gradient of a loss by every parameter.
    *
    * @param loss
    *   a layer that turns the output into a number, such as `layer("L = (p - y)^2", input = "p")`. It takes as many inputs as there are outputs.
    * @param data
    *   what the loss needs besides the output, such as `(y = ...)`. There is no gradient by these, or by the inputs.
    */
  def gradient[In, T, X, L, Q <: Tuple, R <: Tuple](
      loss: Layer[X, Output[L, 0], Q, R]
  )(in: Ranked[In, Rank[I]], params: Params[In, P], data: Params[In, Q])(using
      backend: TensorBackend[In, T],
      fits: Fits[O, X],
      trainable: Trainable[P]
  ): Either[String, Gradient[In, O, P]] =
    val all = this >> loss
    val trained = slots.indices.toList.map(all.slotNames)
    // The last line has to be the loss, and it usually is
    val lines = if all.outputs == List(Source.Made(all.steps.size - 1)) then all.lines else all.lines :+ Line(Some("the loss"), Nil, Core.Var(all.nameOf(all.outputs.head)))
    for
      _ <- positionsAsParams.toLeft(())
      env <- all.environment(inputs(in), arrays(params, slots) ++ arrays(data, loss.slots), steps.size)
      g <- TensorReverseDiff.gradientLines(lines, env, wrt = Some(trained.flatten.toSet))
    yield new Gradient(
      Ranked.unchecked(g.value),
      result(supplied(in), g.values),
      group(trained.map(_.map(g.partials))),
      slots.map(_.params.size)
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
  def random[In, T](in: Ranked[In, Rank[I]], seed: Int = 1)(sizes: Sizes[S])(using backend: TensorBackend[In, T], trainable: Trainable[P]): Either[String, Params[In, P]] =
    val random = scala.util.Random(seed)
    val asked = groups[Int](sizes, slots.map(_.free.size))
    val inputShapes = inputs(in).map(backend.shape)
    val start = (List.empty[String], Map.empty[Slot, List[List[Int]]], Vector.empty[List[Int]])
    val (mistakes, shapes, _) = steps.zipWithIndex.foldLeft(start) { case ((problems, shapes, made), (step, n)) =>
      val formula = step.formula
      val in = step.from.map(_.pick(inputShapes, made))
      // A layer that was used before already has its parameters, and so its sizes
      val before = shapes.get(step.slot)
      val sizes = (before, step.slot) match
        case (Some(params), _)   => formula.freeSizes(params)
        case (None, Slot.Own(k)) => asked(k)
        case (None, _)           => formula.free.map(_ => 1)
      val (fitting, out) = formula.shapes(in, sizes)
      val params = before.getOrElse(fitting)
      val tooSmall = if before.nonEmpty then Nil else formula.free.zip(sizes).collect { case ((name, _), size) if size < 1 => s"$name should be at least 1, not $size" }
      // The input can contradict itself, as x_ii has to be square
      val (mismatches, _) = formula.check(in.map(_.map(Some(_))), sources(step), formula.params.map(_._1).zip(params).toMap)
      (problems ++ escaped(step).toList ++ (tooSmall ++ mismatches).map(m => s"${title(n)}: $m"), shapes.updated(step.slot, params), made :+ out)
    }
    val problems = positionsAsParams.toList ++ mistakes
    def array(shape: List[Int]): In = backend.fromElements(shape, Vector.fill(shape.product)(random.nextDouble() - 0.5))
    if problems.isEmpty then Right(group(slots.indices.toList.map(k => shapes(Slot.Own(k)).map(array)))) else Left(problems.mkString("\n"))
    end if
  end random

  /** The lines and parameters of each layer, with names that no other layer has. */
  private lazy val numbered: List[Numbered] =
    val single = formulas.size == 1
    steps.zipWithIndex
      .foldLeft(Vector.empty[Numbered]) { case (before, (Step(formula, from, slot, _), n)) =>
        val fromBefore = formula.inputs.map(_._1).zip(from.map(_.pick(inputNames, before.map(_.made)))).toMap
        val params = formula.params.map(_._1)
        // Shared parameters have the number of the first layer that uses them
        def name(own: String) = fromBefore.getOrElse(own, if single then own else number(own, (if params.contains(own) then firstUse(slot) else n) + 1))
        before :+ Numbered(formula.rename(name), params.map(name), name(formula.output))
      }
      .toList
  end numbered

  private def firstUse(slot: Slot): Int = steps.indexWhere(_.slot == slot)

  /** The numbered names of the parameters in a slot. */
  private def slotNames(k: Int): List[String] = numbered(firstUse(Slot.Own(k))).params

  private def nameOf(source: Source): String = source.pick(inputNames, numbered.map(_.made))

  /** The position of the last line of each step. */
  private def lastLines: List[Int] = formulas.map(_.lines.size).scanLeft(-1)(_ + _).tail

  /** What [[apply]] gives, from the value of every line. */
  private def result[In](in: List[Any], values: List[In]): Arrays[In, O] =
    (outputs.map(_.pick(in, lastLines.map(values))) match
      case List(one) => one
      case several   => Tuple.fromArray(several.toArray[Any])
    ).asInstanceOf[Arrays[In, O]]
  end result

  /** The names of the inputs in [[lines]], where they have to differ from each other and from the numbered names of the layers. */
  private def inputNames: List[String] =
    val names = takes.map(name => if formulas.size > 1 && name.last.isDigit then number(name, 0) else name)
    names.zipWithIndex.map((name, k) => if names.count(_ == name) > 1 then s"${name}_${k + 1}" else name)
  end inputNames

  /** The arrays in what [[apply]] is given, and the [[Positions]]. */
  private def supplied[In](in: Ranked[In, Rank[I]]): List[Any] =
    if takes.size == 1 then List(in) else in.asInstanceOf[Product].productIterator.toList

  /** The same, but all of them as arrays. */
  private def inputs[In, T](in: Ranked[In, Rank[I]])(using TensorBackend[In, T]): List[In] = supplied(in).map(asArray)

  /** Where the inputs of a step come from, in words. */
  private def sources(step: Step): List[String] =
    val names = takes.zipWithIndex.map { (name, k) =>
      if takes.size == 1 then "the input has" else if takes.count(_ == name) > 1 then s"input ${k + 1} has" else s"$name has"
    }
    step.from.map(_.pick(names, labels.map(label => s"$label makes")))
  end sources

  /** The problem if a parameter holds positions, for networks whose type doesn't say so. */
  private def positionsAsParams: Option[String] = steps.zipWithIndex.collectFirst(Function.unlift { (step, n) =>
    step.formula.params
      .collectFirst { case (name, _) if step.formula.positions(name) => name }
      .map(name => s"${title(n)}: $name holds positions, which can't be trained or random. Make it an input, or look it up in the loss")
  })

  /** The problem if a layer given to the function of [[shared]] is used outside it. */
  private def escaped(step: Step): Option[String] = step.slot match
    case Slot.Shared(_, _) => Some("A shared layer can only be used inside the function given to `shared`")
    case Slot.Own(_)       => None

  /** Every array by its numbered name, once all sizes are known to fit.
    *
    * @param params
    *   those of each slot
    * @param layers
    *   how many of the steps are layers. The rest are the loss.
    */
  private def environment[In, T](in: List[In], params: List[List[In]], layers: Int)(using backend: TensorBackend[In, T]): Either[String, Map[String, In]] =
    val inputShapes = in.map(backend.shape(_).map(Option(_)))
    def check: (List[String], Vector[List[Option[Int]]]) =
      steps.zipWithIndex.foldLeft((List.empty[String], Vector.empty[List[Option[Int]]])) { case ((problems, made), (step, n)) =>
        val formula = step.formula
        val arrays = step.slot match
          case Slot.Own(k) => params(k)
          case _           => Nil
        val (more, out) = formula.check(step.from.map(_.pick(inputShapes, made)), sources(step), formula.params.map(_._1).zip(arrays.map(backend.shape)).toMap)
        (problems ++ more.map(m => (if n < layers || step.name.nonEmpty then s"${title(n)}: " else "Loss: ") + m), made :+ out)
      }
    val problems = steps.flatMap(escaped).distinct match
      case Nil  => check._1
      case some => some
    Either.cond(problems.isEmpty, slots.indices.flatMap(k => slotNames(k).zip(params(k))).toMap ++ inputNames.zip(in), problems.mkString("\n"))
  end environment
end Layer

object Layer:
  /** A layer that gives its input, or inputs, as they are: `Layer.id[(x : 2)]` for a matrix. It has no formula, so it isn't in [[Layer.lines]] or a box in the diagram. */
  inline def id[F]: Layer[F, F, EmptyTuple, EmptyTuple] = wires(compiletime.constValueTuple[Names[F]].toList.asInstanceOf[List[String]])

  /** Called by the code of [[id]]. */
  def wires[F](names: List[String]): Layer[F, F, EmptyTuple, EmptyTuple] = Layer(names, Nil, Nil, names.indices.toList.map(Source.Input(_)))

  /** Evidence that the output of one layer can be the input of the next. */
  @implicitNotFound(
    "These layers don't fit together, as the numbers of indices are different, or only one of them has Positions, which are whole numbers. The first one makes ${Out}, and the next one takes ${In}. To give a layer several inputs, put brackets around the &&& before it: (f &&& g) >> h"
  )
  sealed trait Fits[Out, In]
  object Fits:
    given same: [Out, In] => (Ranks[Out] =:= Ranks[In]) => Fits[Out, In] = new Fits {}
  end Fits

  /** Evidence that two layers can have the same input. */
  @implicitNotFound(
    "These layers can't have the same input, as the numbers of indices are different, or only one of them looks something up with it. The first one takes ${A}, and the other one takes ${B}"
  )
  sealed trait SameInput[A, B]
  object SameInput:
    given same: [A, B] => (Ranks[A] =:= Ranks[B]) => SameInput[A, B] = new SameInput {}
  end SameInput

  /** The numbers of indices without the names, which don't have to be the same for layers to fit. */
  type Ranks[F] = F match
    case NamedTuple[names, ranks] => ranks

  type Names[F] <: Tuple = F match
    case NamedTuple[names, ranks] => names

  /** The positions given to [[Layer.pick]], which can be one or a tuple. */
  type Picks[K] <: Tuple = K match
    case Int    => K *: EmptyTuple
    case h *: t => h *: t

  type Picked[F, Ks <: Tuple] = F match
    case NamedTuple[names, ranks] => NamedTuple[At[names, Ks], At[ranks, Ks]]

  type At[T <: Tuple, Ks <: Tuple] <: Tuple = Ks match
    case EmptyTuple => EmptyTuple
    case k *: ks    => Nth[T, k] *: At[T, ks]

  type Nth[T <: Tuple, K] = T match
    case h *: t =>
      K match
        case 0                        => h
        case compiletime.ops.int.S[k] => Nth[t, k]

  /** T, N times in a row. */
  type Repeat[T <: Tuple, N <: Int] <: Tuple = N match
    case 0                        => EmptyTuple
    case compiletime.ops.int.S[n] => Tuple.Concat[T, Repeat[T, n]]

  /** Whether T has an element at position K. */
  type Has[T <: Tuple, K] <: Boolean = T match
    case EmptyTuple => false
    case h *: t     =>
      K match
        case 0                        => true
        case compiletime.ops.int.S[k] => Has[t, k]
        case _                        => false

  /** A compile error unless `Outputs` has something at all these positions. */
  inline def checkPositions[Ks <: Tuple, Outputs <: Tuple]: Unit = inline compiletime.erasedValue[Ks] match
    case _: EmptyTuple => ()
    case _: (k *: ks)  =>
      inline if compiletime.constValue[Has[Outputs, k]] then checkPositions[ks, Outputs]
      else compiletime.error("There is no output at one of these positions. They count from 0")

  /** What a layer makes: an array, or a named tuple of them if it has several outputs. */
  type Arrays[In, F] = F match
    case NamedTuple[names, ranks] => ArraysOf[In, names, ranks]

  type ArraysOf[In, Names <: Tuple, Ranks <: Tuple] = Ranks match
    case r *: EmptyTuple => ArrayOf[In, r]
    case _               => NamedTuple[Names, Tuple.Map[Ranks, [N] =>> ArrayOf[In, N]]]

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

  /** What is given for N: an array with that many indices, or whole numbers if N is `Positions[...]`. */
  type ArrayOf[In, N] = N match
    case Positions[n] => Positions[n]
    case _            => Ranked[In, N]

  /** The parameters of a layer, by name. */
  type Group[In, L] = L match
    case NamedTuple[names, ranks] => NamedTuple[names, Tuple.Map[ranks, [N] =>> ArrayOf[In, N]]]

  /** Whether any parameter holds positions. */
  type HasPositions[P <: Tuple] <: Boolean = P match
    case EmptyTuple                       => false
    case NamedTuple[names, ranks] *: rest =>
      AnyPositions[ranks] match
        case true  => true
        case false => HasPositions[rest]

  type AnyPositions[Ranks <: Tuple] <: Boolean = Ranks match
    case EmptyTuple        => false
    case Positions[n] *: _ => true
    case _ *: rest         => AnyPositions[rest]

  /** Evidence that no parameter is known to hold positions. For a network of any type, [[Layer.gradient]] and [[Layer.random]] check it when the program runs. */
  @implicitNotFound(
    "A parameter of this network holds positions, such as the t of p_[i, t_i], and those can't be trained or random. Make it an input, or look it up in the loss. The parameters are ${P}"
  )
  sealed trait Trainable[P <: Tuple]
  object Trainable:
    given trainable: [P <: Tuple] => scala.util.NotGiven[HasPositions[P] =:= true] => Trainable[P] = new Trainable {}
  end Trainable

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

    /** The same with `n` other steps before, which provide the inputs. */
    def after(n: Int, input: Int => Source): Source = this match
      case Input(k) => input(k)
      case Made(m)  => Made(m + n)
  end Source

  /** Which parameters a step uses: some of the network's own, counting from 0, or those of a layer that is being shared. */
  private enum Slot:
    case Own(k: Int)
    case Shared(key: AnyRef, k: Int)
  end Slot

  /** @param from
    *   where each input of the formula comes from
    * @param name
    *   the one given to [[layer]], if any
    */
  private case class Step(formula: Formula, from: List[Source], slot: Slot, name: Option[String]):
    def mapSlot(f: Slot => Slot): Step = copy(slot = f(slot))
  end Step

  /** One layer of a calculation, as given by [[Layer.trace]].
    *
    * @param number
    *   counting from 1
    * @param name
    *   as in messages and diagrams: the one given to [[layer]], or `layer 2`
    * @param lines
    *   each line of its formula, as it was written, and its value. The last one is the output.
    * @param params
    *   by name
    */
  case class Traced[In](number: Int, name: String, lines: List[(Line, In)], params: List[(String, In)]):
    def output: In = lines.last._2
  end Traced

  /** @param made
    *   the name of the output
    */
  private case class Numbered(lines: List[Line], params: List[String], made: String)

  /** Called by the code that [[layer]] generates, which has checked the formula and worked out the types. */
  def fromFormula[I, O, P <: Tuple, S <: Tuple](text: String, inputs: List[String], name: Option[String]): Layer[I, O, P, S] =
    require(!name.exists(_.isBlank), "The name of a layer can't be empty")
    val formula = Formula.parse(text, inputs).fold(m => throw IllegalArgumentException(m), identity)
    Layer(inputs, List(formula), List(Step(formula, inputs.indices.toList.map(Source.Input(_)), Slot.Own(0), name)), List(Source.Made(0)))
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

  private def arrays[In, T](params: Any, formulas: List[Formula])(using TensorBackend[In, T]): List[List[In]] =
    groups[Any](params, formulas.map(_.params.size)).map(_.map(asArray))

  /** Formulas are calculated with one type of array, so positions become one here. */
  private def asArray[In, T](value: Any)(using backend: TensorBackend[In, T]): In = value match
    case Positions(shape, values) => backend.fromElements(shape, values.map(_.toDouble))
    case array                    => array.asInstanceOf[In]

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
  * With `name = "softmax"`, it is called that in diagrams, in messages and by [[Layer.trace]], instead of "layer 2". The name can be any string, and not only one written out here.
  *
  * Mistakes in the formula are compile errors, so it has to be written out in the code. Use [[Line.parse]] for one that is only known when the program runs.
  */
transparent inline def layer(inline text: String, inline input: String): Any = ${ LayerMacro.one('text, 'input, 'None) }

/** The same, with a name. */
transparent inline def layer(inline text: String, inline input: String, name: String): Any = ${ LayerMacro.one('text, 'input, '{ Some(name) }) }

/** A layer with several inputs: `layer("C_ik = sum_j A_ij B_jk", inputs = ("A", "B"))`. */
transparent inline def layer(inline text: String, inline inputs: Tuple): Any = ${ LayerMacro.several('text, 'inputs, 'None) }

/** The same, with a name. */
transparent inline def layer(inline text: String, inline inputs: Tuple, name: String): Any = ${ LayerMacro.several('text, 'inputs, '{ Some(name) }) }
