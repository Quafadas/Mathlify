import vecxt.all.*

import mathlify.*
import mathlify.VecxtBackend.given
import viz.Mermaid

def ok[A](result: Either[String, A]): A = result.fold(message => sys.error(message), identity)

@main def nn101 =
  val rnd = scala.util.Random()
  val mat1 = ok(Ranked[2](NDArray.ones[Double](Array(1, 2))))
  val mat2 = ok(Ranked[2](NDArray.fill[Double](Array(3, 1), rnd.nextDouble())))

  println(mat2.value.data.mkString(","))

  val sumVector = layer("s = sum_j x_j", "x")
  val sumMatrix = layer("s = sum_(ij) x_ij", "x")
  val sumDim = layer("s_j = sum_i x_ij", "x")
  val c = layer("C_ik = sum_j A_ij * B_jk", "A")

  val sumDimSeperate = sumDim >> sumVector
  val difference = layer("d = a - b", ("a", "b"))

  val checkedy = (sumMatrix &&& sumDimSeperate) >> difference

  val out = ok(checkedy(mat2)(EmptyTuple))

  println(out.value.data.mkString(","))

  println(checkedy.mermaid)
  Mermaid(checkedy.mermaidMaths).plot(using MathsBrowser)
end nn101
