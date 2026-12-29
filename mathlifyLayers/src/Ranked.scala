package mathlify

/** An array whose number of indices the compiler knows: 0 for a number, 1 for a vector and 2 for a matrix. It is the array itself when the program runs. */
opaque type Ranked[In, N] = In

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

  private[mathlify] def unchecked[In, N](array: In): Ranked[In, N] = array

  extension [In, N](a: Ranked[In, N]) def value: In = a
  end extension
end Ranked
