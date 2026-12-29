package mathlify

class LineSuite extends munit.FunSuite:

  private def lines(text: String): List[Line] = Line.parse(text).fold(fail(_), identity)
  private val env: Map[String, Tensor[Double]] =
    Map("x" -> Tensor.vector(1.0, 2.0, 3.0), "A" -> Tensor.matrix(Seq(1.0, 2.0, 3.0), Seq(4.0, 5.0, 6.0)), "k" -> Tensor.scalar(2.0))

  test("a line has a name, indices and an expression") {
    val expr = AsciiMath.translate("sum_j A_ij x_j").flatMap(Core.elaborate(_)).fold(fail(_), identity)
    assertEquals(lines("b_i = sum_j A_ij x_j"), List(Line(Some("b"), List("i"), expr)))
    assertEquals(lines("sum_j A_ij x_j"), List(Line(None, List("i"), expr)))
    assertEquals(lines("\n s = k + 1 \n\n s^2\n").map(_.name), List(Some("s"), None))
  }

  test("variables that are not defined by a line") {
    assertEquals(Line.freeVars(lines("h_k = tanh(sum_j W_kj x_j + b_k)\np = sum_k v_k h_k + c")), List("W", "x", "b", "v", "c"))
  }

  test("a line can use the ones before it, with other indices") {
    assertEquals(
      TensorBackend.evalLines(lines("b_i = sum_j A_ij x_j\nd_j = k b_j\ns = sum_m d_m b_m"), env),
      Right(List(Tensor.vector(14.0, 32.0), Tensor.vector(28.0, 64.0), Tensor.scalar(28.0 * 14 + 64 * 32)))
    )
  }

  test("the left side gives the order of the axes") {
    assertEquals(TensorBackend.evalLines(lines("C_ij = A_ji"), env), Right(List(Tensor.matrix(Seq(1.0, 4.0), Seq(2.0, 5.0), Seq(3.0, 6.0)))))
    // and a later line uses that order
    assertEquals(
      TensorBackend.evalLines(lines("C_ij = A_ji\nr_i = sum_j C_ij"), env).map(_.last),
      Right(Tensor.vector(5.0, 7.0, 9.0))
    )
  }

  test("mistakes") {
    def error(text: String) = Line.parse(text).left.getOrElse(fail(s"$text should be an error"))
    assertEquals(error(""), "There is no formula")
    assertEquals(error("C_ik = A_ij B_jk"), "j is only on the right. Either sum over it, or add it to the left: C_ikj")
    assertEquals(error("C_ij = x_i"), "j is on the left, but nothing on the right has it")
    assertEquals(error("C_ii = x_i"), "i is on the left twice")
    assertEquals(error("a = b = c"), "There should be only one = on a line")
    assertEquals(error("2 x = y"), "The left of the = should be a name, such as C_ik")
    assertEquals(error("a = 1\nb = 2 +"), "Line 2: " + error("b = 2 +"))
    assertEquals(error("a = 1\na = 2"), "Line 2: a is already defined")
    assertEquals(error("a = b\nb = 2"), "Line 1: b is used before it is defined")
    assertEquals(error("a = a + 1"), "a is used before it is defined")
  }

  test("mistakes that need the values") {
    def error(text: String) = TensorBackend.evalLines(lines(text), env).left.getOrElse(fail(s"$text should be an error"))
    assertEquals(error("k = 3"), "k already has a value, so call the result something else")
    assertEquals(error("b_i = sum_j A_ij x_j\nc_i = b_i x_i"), "Line 2: Index i has size 2 in b but 3 in x")
  }
end LineSuite
