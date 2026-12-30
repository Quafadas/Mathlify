package mathlify

import Core.*

/** In which order to multiply the factors of a sum of products, such as `sum_(jk) A_ij B_jk C_kl`. */
private[mathlify] enum ProductOrder:
  /** A factor, by its position in the formula. */
  case Factor(number: Int)

  /** The product of two parts, summed over the axes `over`. */
  case Pair(over: List[Axis], left: ProductOrder, right: ProductOrder)
end ProductOrder

private[mathlify] object ProductOrder:

  /** The order in which `expr` is written, and its factors. A sum inside of the product is part of it, if that adds up a product too. */
  def written(expr: Core): (ProductOrder, Vector[Core]) =
    def go(e: Core, before: Vector[Core]): (ProductOrder, Vector[Core]) = sums(e) match
      case (over, Binary(BinaryOp.Mul, l, r)) =>
        val (left, some) = go(l, before)
        val (right, all) = go(r, some)
        (Pair(over, left, right), all)
      case _ => (Factor(before.size), before :+ e)
    go(expr, Vector.empty)
  end written

  /** The axes of the sums that `expr` starts with, and what they add up. */
  def sums(expr: Core): (List[Axis], Core) = expr match
    case SumOver(axis, body) =>
      val (axes, inner) = sums(body)
      (axis :: axes, inner)
    case _ => (Nil, expr)

  /** An order that takes less work than the one that is written, if there is one.
    *
    * @param factors
    *   the axes of each factor
    */
  def cheaper(written: ProductOrder, factors: Vector[Set[Axis]], sizes: Map[Axis, Int]): Option[ProductOrder] =
    val over = summed(written)
    if factors.size < 3 || factors.size > 64 || factors.flatten.distinct.size > 64 || over.isEmpty || !over.forall(axis => factors.exists(_.contains(axis))) || !canRegroup(
        written,
        factors
      )
    then None
    else
      val search = Search(factors, over, sizes)
      val best = if factors.size <= mostForExact then search.exact else search.greedy
      Option.when(best.cost < search.costOf(written))(search.orderOf(best))
    end if
  end cheaper

  /** The exact search takes about 3 times longer for each factor. */
  private val mostForExact = 6

  /** How much longer an element takes that is stored, and then added up, than one inside of a matrix product. Roughly what vecxt needs for 200×200 matrices on the JVM. */
  private val storing = 4.0

  private def summed(order: ProductOrder): List[Axis] = order match
    case Factor(_)               => Nil
    case Pair(over, left, right) => over ++ summed(left) ++ summed(right)

  /** Whether every sum can also include the factors outside of it, because they don't use its index for something else. That is so for all formulas from [[Core.elaborate]]. */
  private def canRegroup(order: ProductOrder, factors: Vector[Set[Axis]]): Boolean =
    def inside(part: ProductOrder): Set[Axis] = part match
      case Factor(n)               => factors(n)
      case Pair(over, left, right) => inside(left) ++ inside(right) ++ over
    def go(part: ProductOrder, outside: Set[Axis]): Boolean = part match
      case Factor(_)               => true
      case Pair(over, left, right) =>
        over.distinct == over && !over.exists(outside.contains) && go(left, outside ++ over ++ inside(right)) && go(right, outside ++ over ++ inside(left))
    go(order, Set.empty)
  end canRegroup

  /** Several factors multiplied together. The search runs every time a formula is computed, so sets of factors and axes are numbers here, with a bit for each member. */
  private class Part(val factors: Long, val axes: Long, val cost: Double, val over: Long, val left: Part | Null, val right: Part | Null)

  private class Search(factors: Vector[Set[Axis]], over: List[Axis], sizes: Map[Axis, Int]):
    private val names = factors.flatten.distinct
    private val number = names.zipWithIndex.toMap
    // As a Double, because the product of all sizes can be out of range for an Int
    private val extents = names.map(sizes(_).toDouble).toArray
    private def bits(axes: Iterable[Axis]): Long = axes.foldLeft(0L)((set, axis) => set | (1L << number(axis)))

    private val axes = factors.map(bits).toArray
    private val summed = bits(over)
    private val single = Vector.tabulate(factors.size)(n => Part(1L << n, axes(n), 0, 0, null, null))

    private def elements(axes: Long): Double =
      var (rest, product) = (axes, 1.0)
      while rest != 0 do
        product *= extents(java.lang.Long.numberOfTrailingZeros(rest))
        rest &= rest - 1
      end while
      product
    end elements

    private def pair(over: Long, a: Part, b: Part): Part =
      val (all, both) = (a.axes | b.axes, a.axes & b.axes)
      val work =
        // An index that both have and that stays makes it many matrix products, which backends don't have
        if over == 0 || (both & ~over) != 0 then storing * elements(all)
        else elements(a.axes) + elements(b.axes) + elements((all & ~over) | both)
      Part(a.factors | b.factors, all & ~over, a.cost + b.cost + work, over, a, b)
    end pair

    /** Adds up every index that no other factor needs. */
    private def join(a: Part, b: Part): Part =
      var (others, n) = (0L, 0)
      while n < axes.length do
        if (((a.factors | b.factors) >> n) & 1) == 0 then others |= axes(n)
        end if
        n += 1
      end while
      pair((a.axes | b.axes) & summed & ~others, a, b)
    end join

    def costOf(order: ProductOrder): Double =
      def go(order: ProductOrder): Part = order match
        case Factor(n)               => single(n)
        case Pair(over, left, right) => pair(bits(over), go(left), go(right))
      go(order).cost
    end costOf

    def orderOf(part: Part): ProductOrder =
      val (left, right) = (part.left, part.right)
      if left == null || right == null then Factor(java.lang.Long.numberOfTrailingZeros(part.factors))
      else Pair(over.filter(axis => (part.over & (1L << number(axis))) != 0), orderOf(left), orderOf(right))
      end if
    end orderOf

    /** The best way to multiply every subset of the factors, starting with the smallest. */
    def exact: Part =
      val best = new Array[Part](1 << factors.size)
      single.zipWithIndex.foreach((part, n) => best(1 << n) = part)
      for subset <- 1 until best.length if best(subset) == null do
        val first = Integer.lowestOneBit(subset)
        var part = (subset - 1) & subset
        while part != 0 do
          if (part & first) != 0 then
            val joined = join(best(part), best(subset ^ part))
            if best(subset) == null || joined.cost < best(subset).cost then best(subset) = joined
            end if
          end if
          part = (part - 1) & subset
        end while
      end for
      best.last
    end exact

    /** Always multiplies the two parts that take the least work. */
    def greedy: Part =
      def go(parts: Vector[Part]): Part =
        if parts.size == 1 then parts.head
        else
          val pairs = for i <- parts.indices.iterator; j <- (i + 1 until parts.size).iterator yield (i, j, join(parts(i), parts(j)))
          val (i, j, joined) = pairs.minBy((i, j, joined) => joined.cost - parts(i).cost - parts(j).cost)
          go(parts.updated(i, joined).patch(j, Nil, 1))
      go(single)
    end greedy
  end Search
end ProductOrder
