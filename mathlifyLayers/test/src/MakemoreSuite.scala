package mathlify

import VecxtBackend.given
import vecxt.all.*

/** The network of Andrej Karpathy's makemore lectures, which learns to continue names one letter at a time. */
class MakemoreSuite extends munit.FunSuite:

  private val names = List("emma", "olivia", "ava", "isabella", "sophia", "mia", "amelia", "ella")
  private val letters = '.' +: names.mkString.distinct.sorted

  /** Every letter, or the end of the name, with this many letters before it. */
  private def examples(context: Int): List[(String, Char)] =
    names.flatMap(name => (name + ".").zipWithIndex.map((next, k) => ("." * context + name).slice(k, k + context) -> next))
  private val n = examples(0).size

  /** 1 for the letter that is there, and 0 for the others. */
  private def oneHot(shape: List[Int], text: String): NDArray[Double] =
    VecxtBackend.fromElements(shape, text.flatMap(c => letters.map(l => if l == c then 1.0 else 0.0)))

  private def right[A](result: Either[String, A])(using munit.Location): A = result.fold(fail(_), identity)

  private val x = right(Ranked[3](oneHot(List(n, 3, letters.size), examples(3).map(_._1).mkString)))
  private val y = right(Ranked[2](oneHot(List(n, letters.size), examples(0).map(_._2).mkString)))
  private val count = right(Ranked[0](NDArray.scalar(n.toDouble)))

  // Example i, position t in the context, letter c, dimension d of the embedding
  private val embedding = layer("E_itd = sum_c x_itc C_cd", input = "x")
  private val hidden = layer("a_ik = sum_(td) W_ktd E_itd", input = "E")
  private val tanh = layer("h_ik = tanh(a_ik)", input = "a")
  private val logits = layer("z_ic = sum_k U_ck h_ik + b_c", input = "h")
  private val crossEntropy = layer("L = sum_i (log(sum_c e^(z_ic)) - sum_c y_ic z_ic) / n", input = "z")

  // sum_i a_ik^0 counts the examples
  private val batchNorm = layer(
    """n_k = sum_i a_ik^0
       m_k = (sum_i a_ik) / n_k
       s_k = (sum_i (a_ik - m_k)^2) / (n_k - 1)
       o_ik = g_k (a_ik - m_k) / sqrt(s_k + 0.00001) + r_k""",
    input = "a"
  )

  private def number(a: Ranked[NDArray[Double], 0]): Double = a.value.data(0)

  private val data = (y = y, n = count)

  test("looking letters up by position is the same as multiplying by 0s and 1s") {
    val lookUp = layer("E_itd = C_[x_(i t), d]", input = "x")
    val byPosition = layer("L = sum_i (log(sum_c e^(z_ic)) - z_[i, y_i]) / n", input = "z")
    val places = Positions(examples(3).map(_._1.map(letters.indexOf(_)))*)
    val targets = Positions(examples(0).map(e => letters.indexOf(e._2))*)
    val net = lookUp >> hidden >> tanh >> logits
    val params = right(net.random(places)((x = letters.size, d = 4), (k = 10), (c = letters.size)))
    val g = right(net.gradient(byPosition)(places, params, (y = targets, n = count)))
    val expected = right((embedding >> hidden >> tanh >> logits).gradient(crossEntropy)(x, params, data))
    assertEqualsDouble(number(g.loss), number(expected.loss), 1e-12)
    g.partials(0).C.value.toArray.zip(expected.partials(0).C.value.toArray).foreach((a, b) => assertEqualsDouble(a, b, 1e-12))
    g.partials(1).W.value.toArray.zip(expected.partials(1).W.value.toArray).foreach((a, b) => assertEqualsDouble(a, b, 1e-12))
  }

  test("a hidden layer") {
    val net = embedding >> hidden >> tanh >> logits
    val start = right(net.random(x)((d = 4), (k = 20), (c = letters.size)))
    val losses = Iterator
      .unfold(start) { p =>
        val g = right(net.gradient(crossEntropy)(x, p, data))
        Some((number(g.loss), right(g.descend(p, 0.5))))
      }
      .take(400)
      .toList
    assertEqualsDouble(losses.head, math.log(letters.size), 0.2) // every letter is about as likely
    assert(losses.last < 0.9, losses.last)
  }

  test("a hidden layer with batch normalisation") {
    val net = embedding >> hidden >> batchNorm >> tanh >> logits
    val start = right(net.random(x)((d = 4), (k = 20), (c = letters.size)))
    val losses = Iterator
      .unfold(start) { p =>
        val g = right(net.gradient(crossEntropy)(x, p, data))
        Some((number(g.loss), right(g.descend(p, 0.5))))
      }
      .take(400)
      .toList
    assert(losses.last < 0.9, losses.last)
  }

  test("letters combined in pairs, as in WaveNet") {
    // Four letters as two pairs: s is the pair, and t the position in it. So nothing has to be reshaped
    val x = right(Ranked[4](oneHot(List(n, 2, 2, letters.size), examples(4).map(_._1).mkString)))
    val embedding = layer("E_istd = sum_c x_istc C_cd", input = "x")
    val pairs = layer("h_isk = tanh(sum_(td) W_ktd E_istd + b_k)", input = "E")
    val both = layer("h_ik = tanh(sum_(sm) W_ksm x_ism + b_k)", input = "x")
    val net = embedding >> pairs >> both >> logits
    val start = right(net.random(x)((d = 4), (k = 10), (k = 20), (c = letters.size)))
    val losses = Iterator
      .unfold(start) { p =>
        val g = right(net.gradient(crossEntropy)(x, p, data))
        Some((number(g.loss), right(g.descend(p, 0.5))))
      }
      .take(400)
      .toList
    assert(losses.last < 0.9, losses.last)
  }

  test("the gradient of batch normalisation is the one derived in the lectures") {
    val (rows, columns) = (5, 3)
    val random = scala.util.Random(1)
    def matrix() = Vector.fill(rows, columns)(random.nextDouble() * 4 - 2)
    val (a, slope) = (matrix(), matrix()) // slope is that of the loss by the result
    val (gain, shift) = (Vector(0.5, 1.0, 2.0), Vector(0.0, 1.0, -1.0))
    def tensor(m: Vector[Vector[Double]]) = Tensor.Dense(List(rows, columns), m.flatten)
    val loss = right(Line.parse("""n_k = sum_i a_ik^0
                                   m_k = (sum_i a_ik) / n_k
                                   s_k = (sum_i (a_ik - m_k)^2) / (n_k - 1)
                                   o_ik = g_k (a_ik - m_k) / sqrt(s_k + 0.00001) + r_k
                                   L = sum_(ik) d_ik o_ik"""))
    val env: Map[String, Tensor[Double]] = Map("a" -> tensor(a), "d" -> tensor(slope), "g" -> Tensor.vector(gain*), "r" -> Tensor.vector(shift*))
    val actual = right(TensorReverseDiff.gradientLines(loss, env)).partials("a")
    for k <- 0 until columns do
      val column = a.map(_(k))
      val mean = column.sum / rows
      val scale = 1 / math.sqrt(column.map(v => (v - mean) * (v - mean)).sum / (rows - 1) + 1e-5)
      val raw = column.map(v => (v - mean) * scale)
      val d = slope.map(_(k))
      for i <- 0 until rows do
        // dhprebn = bngain * bnvar_inv / n * (n * dhpreact - dhpreact.sum(0) - bnraw * (dhpreact * bnraw).sum(0) * n / (n - 1))
        val expected = gain(k) * scale / rows * (rows * d(i) - d.sum - raw(i) * d.zip(raw).map(_ * _).sum * rows / (rows - 1))
        assertEqualsDouble(actual(Vector(i, k)), expected, 1e-10)
      end for
    end for
  }
end MakemoreSuite
