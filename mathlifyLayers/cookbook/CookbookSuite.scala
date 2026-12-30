package cookbook

import makemore.*
import mathlify.*
import mathlify.VecxtBackend.given
import vecxt.all.*
import scala.util.Random

/** Runs the recipes of the website's library page. */
class CookbookSuite extends munit.FunSuite:

  private def close(actual: NDArray[Double], expected: Double*)(tolerance: Double)(using munit.Location) =
    assertEquals(actual.numel, expected.size)
    actual.toArray.zip(expected).foreach((a, e) => assertEqualsDouble(a, e, tolerance))
  end close

  test("basics") {
    val (value, html) = Basics.evaluate()
    assertEquals(value.toString, "Numeric(5.0)")
    assert(html.startsWith("<"), html)
    close(Basics.indices(), -2, -2)(1e-12)
    val fitted = Basics.gradient()
    close(fitted("a"), 2)(1e-3)
    close(fitted("c"), 1)(1e-3)
    close(Basics.layers(), 0, 1, 1, 0)(0.15)
    val (shape, names, wrong, b) = Basics.inspect()
    assertEquals(shape, List(5, 2))
    assertEquals(names, List("h1", "h2"))
    assertEquals(wrong, Some("Layer 2: W has 2 columns, but layer 1 makes 5 columns"))
    assertEquals(b, List(4))
  }

  private val names = Seq("emma", "olivia", "ava", "isabella", "sophia", "mia", "amelia", "ella")
  private val three = examples(names, 3)

  test("examples") {
    assertEquals(examples(Seq("ab"), 2), Vector(Example("..", 'a'), Example(".a", 'b'), Example("ab", '.')))
    // The letter at s, t, v is number 4s + 2t + v
    val x = oneHot(Seq("abcdefgh", "ijklmnop"), 2, 2, 2)
    for i <- 0 until 2; s <- 0 until 2; t <- 0 until 2; v <- 0 until 2; c <- 0 until 27 do
      val at = List(i, s, t, v, c).zip(x.strides).map(_ * _).sum
      assertEquals(x.data(at), if c == 1 + 8 * i + 4 * s + 2 * t + v then 1.0 else 0.0)
    end for
  }

  test("bigrams learn the frequencies") {
    val data = examples(names, 1)
    val start = ok(bigram.random(inputs(data))((c = 27)))
    val trained = train(bigram, start, 1500)(inputs)(_ => data, _ => 10)
    // The best possible loss is the entropy of the letters that follow each letter
    val best = data.groupBy(_.context).values.map(follow => follow.groupBy(_.next).values.map(same => -same.size * math.log(same.size.toDouble / follow.size)).sum).sum / data.size
    assertEqualsDouble(loss(bigram, trained, data)(inputs), best, 0.02)
  }

  test("a multilayer perceptron") {
    val start = startOfMlp(inputs(three.take(1)), 4, 30)
    assertEqualsDouble(loss(mlp, start, three)(inputs), math.log(27), 0.02)
    val trained = train(mlp, start, 1500)(inputs)(randomBatch(three, 16), _ => 0.2)
    assert(loss(mlp, trained, three)(inputs) < 0.7)
    val random = Random(1)
    val samples = List.fill(20)(sample(mlp, trained, 3, random)(inputs))
    assert(samples.exists(names.contains), samples)
  }

  test("batch normalisation, and inference without a batch") {
    val start = ok(normalised.random(inputs(three))((d = 4), (k = 30), (c = 27)))
    val trained = train(normalised, start, 800)(inputs)(randomBatch(three, 16), _ => 0.2)
    val fixed = forInference(trained, three)
    // With every training example in the batch, both are the same
    assertEqualsDouble(loss(inference, fixed, three)(inputs), loss(normalised, trained, three)(inputs), 1e-9)
    assert(loss(inference, fixed, three)(inputs) < 0.8)
    assert(sample(inference, fixed, 3, Random(1))(inputs).forall(letters.contains(_)))
  }

  test("a wavenet") {
    val eight = examples(names, 8)
    val start = ok(wavenet.random(inputs8(eight.take(1)))((d = 4), (k = 12), (k = 12), (k = 12), (c = 27)))
    val trained = train(wavenet, start, 1500)(inputs8)(randomBatch(eight, 16), _ => 0.2)
    assert(loss(wavenet, trained, eight)(inputs8) < 0.6)
    assert(sample(wavenet, trained, 8, Random(1))(inputs8).forall(letters.contains(_)))
  }
end CookbookSuite
