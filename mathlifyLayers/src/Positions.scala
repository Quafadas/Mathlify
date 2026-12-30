package mathlify

import scala.annotation.targetName

/** Whole numbers that say where to look something up, such as the t of `p_[i, t_i]`, with N indices. They count from 0, and work with the arrays of any backend.
  *
  * {{{
  * val targets: Array[Int] = Array(2, 0, 1)
  * select(p)((t = Positions(targets)))
  * }}}
  *
  * @param values
  *   in row-major order: the last index varies fastest
  */
final case class Positions[N] private (shape: List[Int], values: Vector[Int])

object Positions:
  /** One for each value of an index, such as the class of each sample. */
  def apply(values: Array[Int]): Positions[1] = new Positions(List(values.length), values.toVector)
  def apply(values: Int*): Positions[1] = new Positions(List(values.size), values.toVector)

  /** With two indices, such as the letters that come before each sample. */
  @targetName("rows")
  def apply(rows: Seq[Int]*): Positions[2] =
    require(rows.forall(_.size == rows.head.size), "The rows have different lengths")
    new Positions(List(rows.size, rows.headOption.fold(0)(_.size)), rows.flatten.toVector)
  end apply

  /** A single position, without an index. */
  def one(value: Int): Positions[0] = new Positions(Nil, Vector(value))

  /** With any number of indices: `Positions.shaped[3](2, 4, 5)(values)`. */
  def shaped[N <: Int](sizes: Int*)(values: IndexedSeq[Int])(using rank: ValueOf[N]): Positions[N] =
    require(sizes.size == rank.value, s"Expected ${Core.plural(rank.value, "size", "sizes")}, but there are ${sizes.size}")
    require(sizes.forall(_ >= 0) && sizes.product == values.size, s"Shape ${sizes.mkString("×")} does not fit ${values.size} values")
    new Positions(sizes.toList, values.toVector)
  end shaped
end Positions
