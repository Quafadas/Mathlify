package mathlify

import scala.NamedTuple.NamedTuple

/** An array whose number of indices the compiler knows: 0 for a number, 1 for a vector and 2 for a matrix. It is the array itself when the program runs.
  *
  * The inputs of a layer that has several are a `Ranked[In, (x : 1, y : 2)]`. Write a named tuple, `(x = a, y = b)`, and the compiler makes it one. `(a, b)` works too.
  */
// Not `= In`, as several inputs are a tuple when the program runs. The JVM would try to cast that to an array wherever it is stored
into opaque type Ranked[In, N] = Any

object Ranked:
  def num[A](value: A): Ranked[Tensor[A], 0] = Tensor.scalar(value)
  def vec[A](values: A*): Ranked[Tensor[A], 1] = Tensor.vector(values*)
  def mat[A](rows: Seq[A]*): Ranked[Tensor[A], 2] = Tensor.matrix(rows*)

  /** `Ranked[2](array)` checks that the array is a matrix. It works with the arrays of any backend. */
  def apply[N <: Int]: Of[N] = Of[N]

  final class Of[N <: Int] private[Ranked]:
    def apply[In, T](array: In)(using backend: TensorBackend[In, T], rank: ValueOf[N]): Either[String, Ranked[In, N]] =
      val shape = backend.shape(array)
      Either.cond(shape.size == rank.value, array, s"Expected ${Core.plural(rank.value, "axis", "axes")}, but the array has ${shape.size}")
    end apply
  end Of

  /** Evidence that `V` is a tuple of arrays, which have the numbers of indices `R`. */
  sealed trait Together[V, In, R]
  object Together:
    given last: [In, N] => Together[Ranked[In, N] *: EmptyTuple, In, N *: EmptyTuple] = new Together {}
    given lastPositions: [In, T, N] => TensorBackend[In, T] => Together[Positions[N] *: EmptyTuple, In, Positions[N] *: EmptyTuple] = new Together {}
    given morePositions: [In, N, V <: Tuple, R <: Tuple] => Together[V, In, R] => Together[Positions[N] *: V, In, Positions[N] *: R] = new Together {}
    given more: [In, N, V <: Tuple, R <: Tuple] => Together[V, In, R] => Together[Ranked[In, N] *: V, In, N *: R] = new Together {}
  end Together

  /** The input of a layer that takes positions. They don't say what the arrays of the other layers are, so that is what the backend in scope has. */
  given positions: [In, T, N] => TensorBackend[In, T] => Conversion[Positions[N], Ranked[In, Positions[N]]] = positions => positions

  /** The inputs of a layer that has several. */
  given together: [In, Names <: Tuple, V <: Tuple, R <: Tuple] => Together[V, In, R] => Conversion[NamedTuple[Names, V], Ranked[In, NamedTuple[Names, R]]] =
    arrays => arrays

  /** The same in order, without names. */
  given inOrder: [In, Names <: Tuple, V <: Tuple, R <: Tuple] => Together[V, In, R] => Conversion[V, Ranked[In, NamedTuple[Names, R]]] =
    arrays => arrays

  private[mathlify] def unchecked[In, N](array: In): Ranked[In, N] = array

  extension [In, N <: Int](a: Ranked[In, N]) def value: In = a.asInstanceOf[In]
  end extension
end Ranked
