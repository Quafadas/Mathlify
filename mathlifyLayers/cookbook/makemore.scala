// [setup]
//> using scala 3.9.0
//> using jvm 25
//> using dep io.github.quafadas::mathlify-layers::0.1.0-SNAPSHOT
//> using dep io.github.quafadas::mathlify-vecxt::0.1.0-SNAPSHOT
//> using javaOpt --add-modules=jdk.incubator.vector
// [end]

package makemore

import mathlify.*
import mathlify.VecxtBackend.given
import vecxt.all.*
import scala.util.Random

def ok[A](result: Either[String, A]): A = result.fold(message => sys.error(message), identity)

// ── Data ────────────────────────────────────────────────────────────────────

// [data]
type NDArrayOf[N] = Ranked[NDArray[Double], N]

/** Letters that come after a context, such as 'm' after "..e". A '.' is the start or end of a name. */
case class Example(context: String, next: Char)

def examples(names: Seq[String], context: Int): Vector[Example] =
  names.toVector.flatMap { name =>
    val padded = "." * context + name + "."
    (context until padded.length).map(k => Example(padded.substring(k - context, k), padded(k)))
  }

val letters = '.' +: ('a' to 'z').mkString
// [end]

// [onehot]
/** 1 for the letter that is there, and 0 for the others. The indices are the example, the position in the context, and the letter.
  *
  * @param positions
  *   (3) for a context of three letters, or (2, 2, 2) to arrange eight letters as pairs of pairs of pairs
  */
def oneHot(texts: Seq[String], positions: Int*): NDArray[Double] =
  val shape = texts.size +: positions :+ letters.length
  val strides = shape.scanLeft(1)(_ * _) // vecxt stores the first index fastest
  val elements = new Array[Double](shape.product)
  for (text, i) <- texts.zipWithIndex; (letter, at) <- text.zipWithIndex do
    // The last position varies fastest in the text
    val (offset, _) = positions.indices.foldRight((i, at)) { case (p, (offset, rest)) => (offset + strides(p + 1) * (rest % positions(p)), rest / positions(p)) }
    elements(offset + strides(positions.size + 1) * letters.indexOf(letter)) = 1
  end for
  NDArray(elements, shape.toArray)
end oneHot

def inputs(batch: Seq[Example]): NDArrayOf[3] = ok(Ranked[3](oneHot(batch.map(_.context), batch.head.context.length)))
def targets(batch: Seq[Example]): NDArrayOf[2] = ok(Ranked[2](oneHot(batch.map(_.next.toString))))
def count(batch: Seq[Example]): NDArrayOf[0] = ok(Ranked[0](NDArray.scalar(batch.size.toDouble)))
// [end]

// ── Networks ────────────────────────────────────────────────────────────────

// [loss]
// i is the example and c the letter. z are the logits
val crossEntropy = layer("L = sum_i (log(sum_c e^(z_ic)) - sum_c y_ic z_ic) / n", input = "z")
// [end]

// [bigram]
// One row of W for each letter: how likely every other letter is to follow it. t is the position, of which there is only one
val bigram = layer("z_ic = sum_(td) W_ctd x_itd", input = "x")
// [end]

// [mlp]
val embedding = layer("E_itd = sum_c x_itc C_cd", input = "x") // C[X] in PyTorch
val hidden = layer("a_ik = sum_(td) W_ktd E_itd + b_k", input = "E")
val tanh = layer("h_ik = tanh(a_ik)", input = "a")
val logits = layer("z_ic = sum_k U_ck h_ik + b_c", input = "h")

val mlp = embedding >> hidden >> tanh >> logits
// [end]

// [training]
/** `batch` picks the examples of a step, and `rate` its learning rate. */
def train[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 2], P, S], start: Layer.Params[NDArray[Double], P], steps: Int)(
    arrange: Seq[Example] => NDArrayOf[Layer.Rank[I]]
)(batch: Int => Seq[Example], rate: Int => Double): Layer.Params[NDArray[Double], P] =
  (0 until steps).foldLeft(start) { (params, step) =>
    val examples = batch(step)
    val g = ok(net.gradient(crossEntropy)(arrange(examples), params, (y = targets(examples), n = count(examples))))
    if step % 1000 == 0 then println(f"$step%7d  loss ${g.loss.value.data(0)}%.4f")
    end if
    ok(g.descend(params, rate(step)))
  }

def randomBatch(from: Vector[Example], size: Int, seed: Int = 1): Int => Seq[Example] =
  val random = Random(seed)
  _ => Vector.fill(size)(from(random.nextInt(from.size)))
end randomBatch
// [end]

// [evaluating]
/** The average loss, a thousand examples at a time. */
def loss[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 2], P, S], params: Layer.Params[NDArray[Double], P], on: Seq[Example])(
    arrange: Seq[Example] => NDArrayOf[Layer.Rank[I]]
): Double =
  val totals = on.grouped(1000).map { batch =>
    val z = ok(net(arrange(batch))(params))
    ok(crossEntropy(z)((y = targets(batch), n = count(batch)))).value.data(0) * batch.size
  }
  totals.sum / on.size
end loss
// [end]

// [sampling]
val softmax = layer("p_ic = e^(z_ic) / (sum_d e^(z_id))", input = "z")

def sample[I, Z, P <: Tuple, S <: Tuple](net: Layer[I, Layer.Output[Z, 2], P, S], params: Layer.Params[NDArray[Double], P], context: Int, random: Random)(
    arrange: Seq[Example] => NDArrayOf[Layer.Rank[I]]
): String =
  def next(before: String): Char =
    val z = ok(net(arrange(Seq(Example(before, '.'))))(params))
    val p = ok(softmax(z)(EmptyTuple)).value.toArray
    val at = random.nextDouble()
    letters(p.scanLeft(0.0)(_ + _).tail.indexWhere(_ > at).max(0))
  end next
  Iterator
    .unfold("." * context) { before =>
      val letter = next(before)
      Option.when(letter != '.')((letter, before.drop(1) + letter))
    }
    .take(30)
    .mkString
end sample
// [end]

// [scaling]
/** `random` gives numbers from -0.5 to 0.5. Multiply them for a better start. */
def scaled[N <: Int: ValueOf](a: NDArrayOf[N], by: Double): NDArrayOf[N] = ok(Ranked[N](a.value * by))

def startOfMlp(x: NDArrayOf[3], dimensions: Int, units: Int) =
  val (first, second, last) = ok(mlp.random(x)((d = dimensions), (k = units), (c = letters.length)))
  // Small logits, so that every letter starts out equally likely. The loss starts at log(27) = 3.3
  (first, (W = scaled(second.W, 0.6), b = scaled(second.b, 0.02)), (U = scaled(last.U, 0.02), b = scaled(last.b, 0)))
end startOfMlp
// [end]

// [batchnorm]
// sum_i a_ik^0 counts the examples. g is the gain, and r the shift
val batchNorm = layer(
  """n_k = sum_i a_ik^0
     m_k = (sum_i a_ik) / n_k
     s_k = (sum_i (a_ik - m_k)^2) / (n_k - 1)
     o_ik = g_k (a_ik - m_k) / sqrt(s_k + 0.00001) + r_k""",
  input = "a"
)
val project = layer("a_ik = sum_(td) W_ktd E_itd", input = "E") // without b, as batchNorm would cancel it out

val normalised = embedding >> project >> batchNorm >> tanh >> logits
// [end]

// [fixednorm]
// To sample, there is no batch to normalise by. Use the mean and variance of the training examples
val mean = layer("m_k = (sum_i a_ik) / n", input = "a")
val variance = layer("s_k = (sum_i (a_ik - m_k)^2) / (n - 1)", input = "a")
val fixedNorm = layer("o_ik = g_k (a_ik - m_k) / sqrt(s_k + 0.00001) + r_k", input = "a")

val inference = embedding >> project >> fixedNorm >> tanh >> logits

def forInference(params: Layer.Params[NDArray[Double], ParamsOf[normalised.type]], from: Seq[Example]) =
  val (c, w, norm, u) = params
  val a = ok((embedding >> project)(inputs(from))((c, w)))
  val m = ok(mean(a)((n = count(from))))
  val s = ok(variance(a)((m = m, n = count(from))))
  (c, w, (g = norm.g, m = m, s = s, r = norm.r), u)
end forInference

type ParamsOf[L] <: Tuple = L match
  case Layer[?, ?, p, ?] => p
// [end]

// [wavenet]
// Eight letters as pairs (v) of pairs (t) of pairs (s), combined two at a time
val embedding8 = layer("E_istvd = sum_c x_istvc C_cd", input = "x")
val pairs = layer("h_istk = tanh(sum_(vd) W_kvd x_istvd + b_k)", input = "x")
val fours = layer("h_isk = tanh(sum_(td) W_ktd x_istd + b_k)", input = "x")
val eights = layer("h_ik = tanh(sum_(sd) W_ksd x_isd + b_k)", input = "x")

val wavenet = embedding8 >> pairs >> fours >> eights >> logits

def inputs8(batch: Seq[Example]): NDArrayOf[5] = ok(Ranked[5](oneHot(batch.map(_.context), 2, 2, 2)))
// [end]

// ── Putting it together ─────────────────────────────────────────────────────

// [main]
/** `scala-cli run makemore.scala -- names.txt 20000` */
@main def run(file: String, steps: Int): Unit =
  val names = Random(42).shuffle(scala.io.Source.fromFile(file).getLines().map(_.trim).filter(_.nonEmpty).toVector)
  val (training, rest) = names.splitAt(names.size * 8 / 10)
  val (dev, test) = rest.splitAt(rest.size / 2) // keep test for the very end

  val context = 3
  val data = examples(training, context)
  println(s"${names.size} names, ${data.size} training examples")

  val start = startOfMlp(inputs(data.take(1)), dimensions = 10, units = 200)
  val params = train(mlp, start, steps)(inputs)(randomBatch(data, 32), rate = step => if step < steps / 2 then 0.1 else 0.01)

  println(f"training loss ${loss(mlp, params, data)(inputs)}%.4f")
  println(f"dev loss      ${loss(mlp, params, examples(dev, context))(inputs)}%.4f")
  val random = Random(1)
  for _ <- 1 to 10 do println(sample(mlp, params, context, random)(inputs))
  end for
end run
// [end]
