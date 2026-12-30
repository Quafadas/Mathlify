package cookbook

import mathlify.*
import mathlify.VecxtBackend.given
import vecxt.all.*

/** The short recipes of the website's library page, which shows everything between [name] and [end]. `CookbookSuite` runs them. */
object Basics:

  // [ok]
  /** Results are an Either, with a message if something is wrong. In a script, just stop there. */
  def ok[A](result: Either[String, A]): A = result.fold(message => sys.error(message), identity)
  // [end]

  def evaluate() =
    // [evaluate]
    val formula = ok(AsciiMath.translate("(x^2 + 1) / 2"))

    val value = Evaluator.eval(formula, Map("x" -> 3.0)) // Numeric(5.0)
    val html = MathMLSerializer.compile(formula) // <mrow>...</mrow>, for a <math> element
    // [end]
    (value, html)
  end evaluate

  def indices() =
    // [indices]
    // vecxt stores the first index fastest, so these are the columns (1, 4), (2, 5) and (3, 6)
    val A = NDArray(Array(1.0, 4.0, 2.0, 5.0, 3.0, 6.0), Array(2, 3))
    val x = NDArray(Array(1.0, 0.0, -1.0), Array(3))

    val lines = ok(Line.parse("y_i = sum_j A_ij x_j"))
    val y = ok(TensorBackend.evalLines(lines, Map("A" -> A, "x" -> x))).last // -2, -2
    // [end]
    y
  end indices

  def gradient() =
    // [gradient]
    // Fit y = a x + c to three points
    val loss = ok(Line.parse("""
      p_i = a x_i + c
      L = sum_i (p_i - y_i)^2
    """))
    val data = Map("x" -> NDArray(Array(0.0, 1.0, 2.0), Array(3)), "y" -> NDArray(Array(1.0, 3.0, 5.0), Array(3)))

    val start = Map("a" -> NDArray.scalar(0.0), "c" -> NDArray.scalar(0.0))
    val fitted = (1 to 500).foldLeft(start) { (parameters, _) =>
      val g = ok(TensorReverseDiff.gradientLines(loss, parameters ++ data, wrt = Some(parameters.keySet)))
      parameters.map((name, p) => name -> (p - g.partials(name) * 0.05))
    }
    // a is 2 and c is 1
    // [end]
    fitted
  end gradient

  def layers() =
    // [layers]
    val hidden = layer("h_ik = tanh(sum_j W_kj x_ij + b_k)", input = "x")
    val output = layer("p_i = sum_k v_k x_ik + c", input = "x")
    val loss = layer("L = sum_i (p_i - y_i)^2", input = "p")
    val net = hidden >> output

    // Exclusive or: four rows of two inputs, a column at a time
    val x = ok(Ranked[2](NDArray(Array(0.0, 0.0, 1.0, 1.0, 0.0, 1.0, 0.0, 1.0), Array(4, 2))))
    val y = ok(Ranked[1](NDArray(Array(0.0, 1.0, 1.0, 0.0), Array(4))))

    val start = ok(net.random(x)((k = 4))) // only k has to be chosen: the data decides the rest
    val trained = (1 to 2000).foldLeft(start) { (params, _) =>
      val g = ok(net.gradient(loss)(x, params, (y = y)))
      ok(g.descend(params, 0.05))
    }
    val answers = ok(net(x)(trained)) // close to 0, 1, 1, 0
    // [end]
    answers.value
  end layers

  def inspect() =
    // [inspect]
    val dense = layer("h_ik = tanh(sum_j W_kj x_ij + b_k)", input = "x")
    val net = dense >> dense
    val x = ok(Ranked[2](NDArray(Array(1.0, 2.0, 3.0, 4.0, 5.0, 6.0), Array(3, 2))))

    val (first, second) = ok(net.random(x, seed = 42)((k = 5), (k = 4)))
    val shape = first.W.value.shape.toList // 5, 2
    val names = net.lines.flatMap(_.name) // h1, h2
    val wrong = net(x)((first, first)) // Left(Layer 2: W has 2 columns, but layer 1 makes 5 columns)
    // [end]
    (shape, names, wrong.left.toOption, second.b.value.shape.toList)
  end inspect
end Basics
