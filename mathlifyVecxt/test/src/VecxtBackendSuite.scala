package mathlify

import munit.ScalaCheckSuite
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed
import vecxt.all.*
import VecxtBackend.given

/** Checks vecxt against [[ReferenceBackend]], which is itself checked against Spire. */
class VecxtBackendSuite extends ScalaCheckSuite:

  // Fixed, so that a failure in CI can be reproduced
  override def scalaCheckInitialSeed: String = Seed(20260103L).toBase64
  override def scalaCheckTestParameters = super.scalaCheckTestParameters.withMinSuccessfulTests(2000).withMaxDiscardRatio(20)

  private type Env = Map[String, Tensor[Double]]

  /** The same elements, in vecxt's order. */
  private def toNDArray(t: Tensor[Double]): NDArray[Double] =
    val elements = TensorEvaluator.positions(t.shape.reverse).map(at => t(at.reverse.toVector)).toArray
    if t.shape.isEmpty then NDArray.scalar(elements(0)) else NDArray(elements, t.shape.toArray)
    end if
  end toNDArray

  private def fromNDArray(a: NDArray[Double]): Tensor.Dense[Double] =
    val shape = a.shape.toList
    Tensor.Dense(shape, TensorEvaluator.positions(shape).map(at => a.data(a.offset + at.zip(a.strides).map(_ * _).sum)).toVector)
  end fromNDArray

  private def core(input: String): Core = AsciiMath.translate(input).flatMap(Core.elaborate).fold(fail(_), identity)

  private val env: Env = Map(
    "x" -> Tensor.vector(1.0, 2.0, 3.0),
    "y" -> Tensor.vector(10.0, 20.0),
    "A" -> Tensor.matrix(Seq(1.0, 2.0, 3.0), Seq(4.0, 5.0, 6.0)),
    "S" -> Tensor.matrix(Seq(1.0, 2.0), Seq(3.0, 4.0)),
    "k" -> Tensor.scalar(2.0)
  )

  private def close(a: Double, b: Double, tolerance: Double) = a == b || (a.isNaN && b.isNaN) || (a - b).abs <= tolerance

  private def close(a: Tensor.Dense[Double], b: Tensor.Dense[Double], tolerance: Double): Boolean =
    a.shape == b.shape && a.values.zip(b.values).forall(close(_, _, tolerance))

  test("arrays from elements in row-major order") {
    env.values.foreach { t =>
      val elements = TensorEvaluator.positions(t.shape).map(at => t(at.toVector)).toVector
      assertEquals(fromNDArray(VecxtBackend.fromElements(t.shape, elements)), Tensor.Dense(t.shape, elements))
    }
  }

  test("values") {
    List(
      "k^2 + 1",
      "x_i",
      "S_ii",
      "S_ij - S_ji",
      "k x_i^2 - 1",
      "A_ij x_j",
      "sum_i (sum_j A_ij x_j - y_i)^2",
      "sum_j A_ij S_ki",
      "x_i y_j",
      "sum_l x_i",
      "(sum_i A_ij) / count_ij - count_j",
      "max(A_ij, x_j mod k)",
      "floor(x_i/k) + x_i!",
      "A_i",
      "sum_i A_ij x_i"
    ).foreach { s =>
      val sizes = Map("l" -> 4)
      val expected = TensorBackend.eval(core(s), env, sizes)
      val actual = TensorBackend.eval(core(s), env.view.mapValues(toNDArray).toMap, sizes).map(fromNDArray)
      (actual, expected) match
        case (Right(a), Right(e: Tensor.Dense[Double])) => assert(close(a, e, 1e-9), s"$s: $a, expected $e")
        case (a, e)                                     => assertEquals(a, e.map(_ => fail(s"$s: $a")), s)
      end match
    }
  }

  test("sums of products are matrix products, unless an element is infinite") {
    val (i, j, k) = (Core.Axis("i"), Core.Axis("j"), Core.Axis("k"))
    val a = VecxtBackend.read(toNDArray(env("A")), List(i, j))
    val x = VecxtBackend.read(toNDArray(env("x")), List(j))
    def product(b: VecxtBackend.Named, axes: Core.Axis*) =
      VecxtBackend.sumOfProducts(a, b, axes.toList).map(c => fromNDArray(VecxtBackend.write(c, List(i, j, k).filter(c.axes.contains))))
    assertEquals(product(x, j), Some(Tensor.vector(14.0, 32.0)))
    assertEquals(product(x, i, j), Some(Tensor.scalar(46.0)))
    assertEquals(product(VecxtBackend.read(toNDArray(env("A")), List(k, j)), j), Some(Tensor.matrix(Seq(14.0, 32.0), Seq(32.0, 77.0))))
    assertEquals(product(x, i), None) // j stays, so this is not one matrix product
    assertEquals(product(VecxtBackend.read(NDArray(Array(1.0, Double.PositiveInfinity, 0.0), Array(3)), List(j)), j), None)
  }

  test("zero wins over infinity in gradients") {
    val (i, j) = (Core.Axis("i"), Core.Axis("j"))
    val a = Tensor.vector(0.0, 2.0, Double.PositiveInfinity, Double.NaN)
    val b = Tensor.vector(Double.PositiveInfinity, Double.NaN, 0.0, -3.0)
    val reference = summon[ReferenceBackend[Double]]
    def result(bAxis: Core.Axis, out: Core.Axis*) =
      val axes = out.toList
      val expected = reference.scale(reference.read(a, List(i)), reference.read(b, List(bAxis))).map(reference.write(_, axes))
      val actual = VecxtBackend.scale(VecxtBackend.read(toNDArray(a), List(i)), VecxtBackend.read(toNDArray(b), List(bAxis))).map(c => fromNDArray(VecxtBackend.write(c, axes)))
      (actual, expected) match
        case (Right(x), Right(y: Tensor.Dense[Double])) => assert(close(x, y, 0), s"$x, $y")
        case other                                      => fail(other.toString)
      end match
    end result
    result(i, i)
    result(j, i, j)
    result(j, j, i)
  }

  /** Compares a result with that of the reference, whose axes may be in a different order. */
  private def same(clue: String, actual: VecxtBackend.Named, expected: ReferenceBackend.Named[Double])(using munit.Location) =
    val axes = expected.extents.map(_._1)
    val (a, e) = (fromNDArray(VecxtBackend.write(actual, axes)), Tensor.Dense(axes.map(expected.extents.toMap), expected.values))
    assert(close(a, e, 1e-9), s"$clue: $a, expected $e")
  end same

  test("a number on either side of an operation") {
    val reference = summon[ReferenceBackend[Double]]
    val (i, j) = (Core.Axis("i"), Core.Axis("j"))
    // Infinity and 0 because of division
    for
      n <- List(2.0, 0.0, -1.5, Double.PositiveInfinity); order <- List(List(i, j), List(j, i));
      op <- List(Core.BinaryOp.Add, Core.BinaryOp.Sub, Core.BinaryOp.Mul, Core.BinaryOp.Div, Core.BinaryOp.Pow)
    do
      val (a, e) = (VecxtBackend.read(toNDArray(env("A")), order), reference.read(env("A"), order))
      def check(actual: Either[String, VecxtBackend.Named], expected: Either[String, ReferenceBackend.Named[Double]]) = (actual, expected) match
        case (Right(x), Right(y)) => same(s"$op $n", x, y)
        case (x, y)               => fail(s"$op $n: $x, expected $y")
      check(VecxtBackend.binary(op, a, VecxtBackend.literal(n)), reference.binary(op, e, reference.literal(n)))
      check(VecxtBackend.binary(op, VecxtBackend.literal(n), a), reference.binary(op, reference.literal(n), e))
      check(VecxtBackend.binary(op, VecxtBackend.literal(n), VecxtBackend.literal(3)), reference.binary(op, reference.literal(n), reference.literal(3)))
    end for
  }

  test("whole powers, and their gradients") {
    val reference = summon[ReferenceBackend[Double]]
    val (i, j, k) = (Core.Axis("i"), Core.Axis("j"), Core.Axis("k"))
    val special = Tensor.matrix(Seq(1.5, -2.0, 0.0, -0.0), Seq(Double.NaN, Double.PositiveInfinity, Double.NegativeInfinity, 1e200))
    val ordinary = Tensor.Dense(List(9, 17), Vector.tabulate(153)(n => (n * 37 % 101 - 50) / 7.0)) // enough for SIMD
    val arrays = List[Tensor[Double]](special, ordinary, Tensor.Dense[Double](List(3, 0), Vector.empty))
    for n <- List(-1.0, 0.0, -0.0, 0.5, 1.0, 2.0, 3.0, 4.0) do
      for m <- arrays do
        val (a, e) = (VecxtBackend.read(toNDArray(m), List(i, j)), reference.read(m, List(i, j)))
        // As it is, and as a view with a step of 0
        for (x, y) <- List((a, e), (VecxtBackend.repeat(a, k, 2), reference.repeat(e, k, 2))) do
          (VecxtBackend.binary(Core.BinaryOp.Pow, x, VecxtBackend.literal(n)), reference.binary(Core.BinaryOp.Pow, y, reference.literal(n))) match
            case (Right(actual), Right(expected)) =>
              val axes = y.extents.map(_._1)
              val (p, q) = (fromNDArray(VecxtBackend.write(actual, axes)), Tensor.Dense(axes.map(expected.extents.toMap), expected.values))
              // The sign of a zero shows in 1/0
              assert(p.shape == q.shape && p.values.zip(q.values).forall((u, v) => close(u, v, 1e-12 * v.abs) && (u != 0 || 1 / u == 1 / v)), s"^$n: $p, expected $q")
            case other => fail(s"^$n: $other")
        end for
      end for
      // By a, and by an exponent that is a variable
      val loss = core("sum_(ij) c_j a_ij^n")
      val positive = Tensor.Dense(List(2, 3), Vector(0.5, 1.0, 2.0, 3.0, 0.25, 1.5))
      val inputs: Env = Map("a" -> positive, "c" -> Tensor.vector(1.0, -2.0, 3.0), "n" -> Tensor.scalar(n))
      (TensorReverseDiff.gradient(loss, inputs.view.mapValues(toNDArray).toMap), TensorReverseDiff.gradient(loss, inputs)) match
        case (Right(actual), Right(expected)) =>
          for case (name, partial: Tensor.Dense[Double]) <- expected.partials do assert(close(fromNDArray(actual.partials(name)), partial, 1e-12), s"^$n by $name")
          end for
          assertEquals(actual.partials.keySet, expected.partials.keySet)
        case other => fail(s"^$n: $other")
      end match
    end for
  }

  test("sums and largest elements, also of views, NaN and nothing") {
    val reference = summon[ReferenceBackend[Double]]
    val (i, j) = (Core.Axis("i"), Core.Axis("j"))
    val matrices = List[Tensor[Double]](
      env("A"),
      Tensor.matrix(Seq(1.0, Double.NaN, -3.0), Seq(Double.NegativeInfinity, 5.0, Double.NegativeInfinity)),
      Tensor.Dense[Double](List(3, 0), Vector.empty),
      Tensor.Dense[Double](List(0, 3), Vector.empty),
      Tensor.Dense(List(9, 17), Vector.tabulate(153)(k => (k * 37 % 101 - 50).toDouble)) // enough for SIMD
    )
    for m <- matrices do
      val (a, e) = (VecxtBackend.read(toNDArray(m), List(i, j)), reference.read(m, List(i, j)))
      // As it is, and repeated along another axis, which is a view with a step of 0
      val k = Core.Axis("k")
      for (x, y) <- List((a, e), (VecxtBackend.repeat(a, k, 2), reference.repeat(e, k, 2))) do
        for axes <- y.extents.map(_._1).toSet.subsets().filter(_.nonEmpty) do
          same(s"sum $axes", axes.foldLeft(x)(VecxtBackend.sum), axes.foldLeft(y)(reference.sum))
          same(s"max $axes", axes.foldLeft(x)(VecxtBackend.max), axes.foldLeft(y)(reference.max))
      end for
    end for
  }

  test("matrix products of any layout, with several axes on a side") {
    val reference = summon[ReferenceBackend[Double]]
    val List(i, j, k, l) = List("i", "j", "k", "l").map(Core.Axis(_)): @unchecked
    val size = Map(i -> 2, j -> 3, k -> 4, l -> 1)
    def array(axes: List[Core.Axis], seed: Int) =
      val shape = axes.map(size)
      Tensor.Dense(shape, Vector.tabulate(shape.product)(n => ((n + seed) * 7 % 11 - 5).toDouble))
    end array
    for left <- List(i, j, k).permutations; right <- List(List(j, k, l), List(k, j), List(j, l), List(j), List(l)).flatMap(_.permutations) do
      val (a, b) = (array(left, 1), array(right, 2))
      val over = left.filter(right.contains)
      val actual = VecxtBackend.sumOfProducts(VecxtBackend.read(toNDArray(a), left), VecxtBackend.read(toNDArray(b), right), over).getOrElse(fail(s"$left $right"))
      val products = reference.binary(Core.BinaryOp.Mul, reference.read(a, left), reference.read(b, right)).fold(fail(_), identity)
      same(s"$left $right", actual, over.foldLeft(products)(reference.sum))
      // Repeating an array makes a view with a step of 0
      val repeated = VecxtBackend.sumOfProducts(VecxtBackend.repeat(VecxtBackend.literal(2), j, 3), VecxtBackend.read(toNDArray(a), left), List(j)).getOrElse(fail(s"$left"))
      val doubled = reference.binary(Core.BinaryOp.Mul, reference.literal(2), reference.sum(reference.read(a, left), j)).fold(fail(_), identity)
      same(s"repeated $left", repeated, doubled)
    end for
  }

  /** Arrays with small whole numbers, so that any order of adding them up gives exactly the same. */
  private def whole(sizes: Map[String, Int], arrays: (String, String)*): Env =
    arrays.zipWithIndex.map { case ((name, axes), seed) =>
      val shape = axes.toList.map(axis => sizes(axis.toString))
      name -> Tensor.Dense(shape, Vector.tabulate(shape.product)(n => ((n + seed) * 7 % 11 - 5).toDouble))
    }.toMap

  test("products of several arrays in any order, and their gradients") {
    val formulas = List(
      "sum_(jk) A_ij B_jk C_kl",
      "sum_j A_ij (sum_k B_jk C_kl)",
      "sum_k (sum_j A_ij B_jk) C_kl",
      "sum_(jkl) A_ij B_jk C_kl D_lm",
      "sum_(ijkl) x_i A_ij B_jk C_kl", // l is only in C
      "sum_(jk) A_ij B_jk C_kl x_i", // i is in two factors and stays
      "sum_(jk) 2 A_ij tanh(B_jk) C_kl",
      "sum_(ijklm) A_ij B_jk C_kl D_lm E_mi x_i A_ij", // more than the exact search takes
      "sum_(jk) A_ij B_jk" // k is only in B
    )
    for
      m <- List(1, 4); i <- List(1, 5); j <- List(2, 6); k <- List(0, 1, 7); l <- List(1, 5)
      sizes = Map("i" -> i, "j" -> j, "k" -> k, "l" -> l, "m" -> m)
      arrays = whole(sizes, "A" -> "ij", "B" -> "jk", "C" -> "kl", "D" -> "lm", "E" -> "mi", "x" -> "i")
      s <- formulas
    do
      val used = arrays.filter((name, _) => Core.freeVars(core(s)).contains(name))
      val order = Some(Core.freeAxes(core(s)).map(_.name))
      val converted = used.view.mapValues(toNDArray).toMap
      (TensorBackend.eval(core(s), converted, order = order).map(fromNDArray), TensorEvaluator.eval(core(s), used, order = order)) match
        case (Right(a), Right(e: Tensor.Dense[Double])) => assert(close(a, e, 1e-6), s"$s $sizes: $a, expected $e")
        case other                                      => fail(s"$s $sizes: $other")
      end match
      val loss = core(s"sum_(${order.get.mkString})".replace("sum_()", "") + s"($s)")
      (TensorReverseDiff.gradient(loss, converted), TensorReverseDiff.gradient(loss, used)) match
        case (Right(a), Right(e)) =>
          for (name, partial) <- e.partials do
            val expected = partial match
              case d: Tensor.Dense[Double] => d
              case other                   => fail(other.toString)
            assert(close(fromNDArray(a.partials(name)), expected, 1e-6), s"$s $sizes by $name")
          end for
        case other => fail(s"$s $sizes: $other")
      end match
    end for
  }

  test("a chain of matrices is computed with matrix products only, from the small end") {
    val sizes = Map("i" -> 20, "j" -> 20, "k" -> 20, "l" -> 1)
    val arrays = whole(sizes, "A" -> "ij", "B" -> "jk", "C" -> "kl").view.mapValues(toNDArray).toMap
    for s <- List("sum_(jk) A_ij B_jk C_kl", "sum_k (sum_j A_ij B_jk) C_kl", "sum_j A_ij (sum_k B_jk C_kl)") do
      val extents = TensorEvaluator.extents(core(s), arrays.view.mapValues(VecxtBackend.shape).toMap, Map.empty).fold(fail(_), identity)
      val node = TensorBackend.trace(core(s), arrays, extents).fold(fail(_), identity)
      def isProduct(n: TensorBackend.Node[VecxtBackend.Named]) = n.rule.isInstanceOf[TensorBackend.Rule.SumOfProducts]
      assertEquals(node.args.map(n => Core.freeVars(n.expr)), List(List("A"), List("B", "C")), s)
      assert(isProduct(node) && isProduct(node.args(1)), s)
    end for
  }

  test("infinities, NaN and results out of range are as in the order written") {
    val s = "sum_(jk) A_ij B_jk C_kl"
    val sizes = Map("i" -> 3, "j" -> 3, "k" -> 3, "l" -> 1)
    val arrays = whole(sizes, "A" -> "ij", "B" -> "jk", "C" -> "kl")
    def filled(name: String, value: Double) = arrays(name) match
      case d: Tensor.Dense[Double] => name -> d.copy(values = d.values.map(_ => value))
      case other                   => fail(other.toString)
    def first(name: String, value: Double) = arrays(name) match
      case d: Tensor.Dense[Double] => name -> d.copy(values = d.values.updated(0, value))
      case other                   => fail(other.toString)
    val cases = List(
      arrays + first("A", Double.PositiveInfinity),
      arrays + first("B", Double.NaN),
      arrays + first("C", Double.NegativeInfinity),
      // B C is out of range, but A B C is not
      Map(filled("A", 1e-200), filled("B", 1e200), filled("C", 1e200))
    )
    for env <- cases do
      (TensorBackend.eval(core(s), env.view.mapValues(toNDArray).toMap).map(fromNDArray), TensorBackend.eval(core(s), env)) match
        case (Right(a), Right(e: Tensor.Dense[Double])) =>
          assert(a.shape == e.shape && a.values.zip(e.values).forall((x, y) => close(x, y, 1e-9 * y.abs)), s"$a, expected $e")
        case other => fail(other.toString)
      end match
    end for
  }

  test("copying any view") {
    val t = Tensor.Dense(List(2, 3, 4), Vector.tabulate(24)(_.toDouble))
    val axes = List("i", "j", "k").map(Core.Axis(_))
    axes.permutations.foreach { order =>
      val written = VecxtBackend.write(VecxtBackend.read(toNDArray(t), axes), order)
      val expected = summon[ReferenceBackend[Double]].write(summon[ReferenceBackend[Double]].read(t, axes), order)
      assertEquals(fromNDArray(written): Tensor[Double], expected)
    }
    val square = toNDArray(Tensor.Dense[Double](List(0, 0), Vector.empty))
    assertEquals(TensorBackend.eval(core("X_ii"), Map("X" -> square)).map(fromNDArray(_).shape), Right(List(0)))
    val empty = Tensor.Dense[Double](List(2, 0), Vector.empty)
    assertEquals(fromNDArray(VecxtBackend.write(VecxtBackend.read(toNDArray(empty), axes.take(2)), axes.take(2).reverse)).shape, List(0, 2))
  }

  test("the result does not share its elements with an input") {
    val x = NDArray(Array(1.0, 2.0), Array(2))
    val result = TensorBackend.eval(core("x_i"), Map("x" -> x)).fold(fail(_), identity)
    result += 1.0
    val same = TensorBackend.eval(core("x_i^1"), Map("x" -> x)).fold(fail(_), identity)
    same += 1.0
    assertEquals(x.toArray.toList, List(1.0, 2.0))
  }

  test("inputs can be views of other arrays") {
    val a = toNDArray(env("A"))
    val transposed = TensorBackend.eval(core("A_ij + 0"), Map("A" -> a.T)).map(fromNDArray)
    assertEquals(transposed, Right(Tensor.matrix(Seq(1.0, 4.0), Seq(2.0, 5.0), Seq(3.0, 6.0))))
    val row = TensorBackend.eval(core("sum_(ij) A_ij"), Map("A" -> a.slice(0, 1, 2))).map(fromNDArray)
    assertEquals(row, Right(Tensor.scalar(15.0)))
  }

  property("random gradients are those of the reference") {
    forAll(RandomTensorExpr.scalar, RandomTensorExpr.env) { (expr: Core, env: Env) =>
      RandomTensorExpr.isRegular(expr, env) ==> {
        val sizes = RandomTensorExpr.sizes
        (TensorReverseDiff.gradient(expr, env.view.mapValues(toNDArray).toMap, sizes), TensorReverseDiff.gradient(expr, env, sizes)) match
          case (Right(v), Right(r)) =>
            def flat(value: Tensor[Double], partials: Map[String, Tensor[Double]]) =
              (value :: Core.freeVars(expr).filterNot(Core.positions(expr).contains).map(partials)).map { case d: Tensor.Dense[Double] => d; case t => fail(s"unexpected $t") }
            val actual = flat(fromNDArray(v.value), v.partials.view.mapValues(fromNDArray).toMap)
            val expected = flat(r.value, r.partials)
            val tolerance = 1e-8 * (1 + expected.flatMap(_.values).map(_.abs).max)
            actual.zip(expected).forall((a, e) => close(a, e, tolerance)) :| s"vecxt $actual, reference $expected"
          case (v, r) => falsified :| s"vecxt $v, reference $r"
        end match
      }
    }
  }

  test("lookups, and numbers that aren't positions") {
    val places = env ++ Map("t" -> Tensor.vector(2.0, 0.0), "s" -> Tensor.matrix(Seq(1.0, 0.0), Seq(1.0, 1.0), Seq(0.0, 0.0)), "n_1" -> Tensor.scalar(1.0))
    List("A_[i, t_i]", "A_[i, t_j]", "x_(t_i)", "A_[s_mn, j]", "A_[s_mn, t_n]", "S_[s_mn, s_mn]", "A_[n_1, j]", "A_[n_1, t_i]", "S_[s_ii, i]").foreach { s =>
      val expected = TensorBackend.eval(core(s), places)
      assertEquals(TensorBackend.eval(core(s), places.view.mapValues(toNDArray).toMap).map(fromNDArray), expected, s)
    }
    List(3.0, -1.0, 0.5, Double.NaN, Double.PositiveInfinity).foreach { bad =>
      val wrong = places.updated("t", Tensor.vector(0.0, bad))
      val message = TensorEvaluator.eval(core("A_[i, t_i]"), wrong)
      assert(message.isLeft)
      assertEquals(TensorBackend.eval(core("A_[i, t_i]"), wrong), message)
      assertEquals(TensorBackend.eval(core("A_[i, t_i]"), wrong.view.mapValues(toNDArray).toMap).map(fromNDArray), message)
    }
  }

  test("a small neural network learns exclusive or") {
    // two inputs, a hidden layer of four units, and one output
    val loss = core("sum_i (sum_k v_k tanh(sum_j W_kj x_ij + b_k) + c - y_i)^2")
    val x = toNDArray(Tensor.matrix(Seq(0.0, 0.0), Seq(0.0, 1.0), Seq(1.0, 0.0), Seq(1.0, 1.0)))
    val y = NDArray(Array(0.0, 1.0, 1.0, 0.0), Array(4))
    val random = scala.util.Random(1)
    def weights(shape: Int*) = NDArray(Array.fill(shape.product)(random.nextDouble() - 0.5), shape.toArray)
    val start = Map("W" -> weights(4, 2), "b" -> weights(4), "v" -> weights(4), "c" -> NDArray.scalar(0.0))

    def step(parameters: Map[String, NDArray[Double]]): (Double, Map[String, NDArray[Double]]) =
      val g = TensorReverseDiff.gradient(loss, parameters ++ Map("x" -> x, "y" -> y), wrt = Some(parameters.keySet)).fold(fail(_), identity)
      (g.value.data(0), parameters.map((name, p) => name -> (p - g.partials(name) * 0.05)))
    end step

    val began = System.currentTimeMillis()
    val losses = Iterator.unfold(start)(p => Some(step(p))).take(2000).toVector
    println(s"exclusive or: loss ${losses.head} to ${losses.last}, ${(System.currentTimeMillis() - began) / 1000.0} ms a step")
    assert(losses.head > 0.5, losses.head)
    assert(losses.last < 1e-3, losses.last)
  }
end VecxtBackendSuite
