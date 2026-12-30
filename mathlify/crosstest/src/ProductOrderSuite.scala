package mathlify

import munit.FunSuite
import Core.*
import ProductOrder.*

class ProductOrderSuite extends FunSuite:

  private val List(i, j, k, l, m) = List("i", "j", "k", "l", "m").map(Axis(_)): @unchecked

  private def chain(over: List[Axis], n: Int): ProductOrder =
    val order = (1 until n).foldLeft[ProductOrder](Factor(0))((done, next) => Pair(Nil, done, Factor(next)))
    order match
      case Pair(_, a, b) => Pair(over, a, b)
      case factor        => factor
    end match
  end chain

  private val matrices = Vector(Set(i, j), Set(j, k), Set(k, l))

  test("a chain starts at its small end") {
    val fromRight = Pair(List(j), Factor(0), Pair(List(k), Factor(1), Factor(2)))
    val fromLeft = Pair(List(k), Pair(List(j), Factor(0), Factor(1)), Factor(2))
    def best(written: ProductOrder, i0: Int, l0: Int) = cheaper(written, matrices, Map(i -> i0, j -> 50, k -> 50, l -> l0))
    assertEquals(best(chain(List(j, k), 3), 50, 1), Some(fromRight))
    assertEquals(best(chain(List(j, k), 3), 1, 50), Some(fromLeft))
    assertEquals(best(fromLeft, 50, 1), Some(fromRight))
    assertEquals(best(fromRight, 50, 1), None)
    assertEquals(best(fromLeft, 50, 50), None) // no better, so it stays as written
  }

  test("the textbook example of a matrix chain") {
    // 10×100, 100×5, 5×50: 7500 multiplications from the left, 75000 from the right
    val sizes = Map(i -> 10, j -> 100, k -> 5, l -> 50)
    assertEquals(cheaper(chain(List(j, k), 3), matrices, sizes), Some(Pair(List(k), Pair(List(j), Factor(0), Factor(1)), Factor(2))))
  }

  test("a long chain, without trying every order") {
    val axes = (0 to 30).map(n => Axis(s"a$n")).toVector
    val factors = axes.zip(axes.tail).map((a, b) => Set(a, b))
    val sizes = axes.map(_ -> 100).toMap + (axes.last -> 1)
    val found = cheaper(chain(axes.tail.init.toList, 30), factors, sizes)
    // The vector at the end first, then always the matrix before it
    val expected = (28 to 0 by -1).foldLeft[ProductOrder](Factor(29))((done, n) => Pair(List(axes(n + 1)), Factor(n), done))
    assertEquals(found, Some(expected))
  }

  test("sums are left alone if there is nothing to choose, or an index has two meanings") {
    val sizes = Map(i -> 5, j -> 5, k -> 5, l -> 1)
    assertEquals(cheaper(chain(List(j), 2), matrices.take(2), sizes), None)
    assertEquals(cheaper(chain(Nil, 3), matrices, sizes), None)
    // m is in none of the factors: the sum only repeats them
    assertEquals(cheaper(chain(List(j, k, m), 3), matrices, sizes + (m -> 3)), None)
    // the j of the third factor is not that of the inner sum
    assertEquals(cheaper(Pair(List(k), Pair(List(j), Factor(0), Factor(1)), Factor(2)), Vector(Set(i, j), Set(j, k), Set(k, j)), sizes), None)
  }

  test("the factors of nested sums") {
    val (a, b, c) = (Indexed("A", List(i, j)), Indexed("B", List(j, k)), Indexed("C", List(k, l)))
    def times(l: Core, r: Core) = Binary(BinaryOp.Mul, l, r)
    assertEquals(written(SumOver(j, times(a, SumOver(k, times(b, c))))), (Pair(List(j), Factor(0), Pair(List(k), Factor(1), Factor(2))), Vector(a, b, c)))
    // A sum of anything else is a factor itself
    assertEquals(written(SumOver(j, times(a, SumOver(k, b)))), (Pair(List(j), Factor(0), Factor(1)), Vector(a, SumOver(k, b))))
  }
end ProductOrderSuite
