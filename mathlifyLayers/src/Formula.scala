package mathlify

import Core.*

/** The formula of one layer, and how the sizes of everything in it are related. The macro checks it with [[Formula.parse]] too, so it is known to be valid when the program runs.
  *
  * @param inputs
  *   the inputs, each with its number of indices
  * @param params
  *   the parameters, each with its number of indices
  * @param groups
  *   axes that have the same size because they are written with the same index somewhere, such as the columns of W and the length of x in `W_kj x_j`
  * @param free
  *   a name for each group whose size the inputs don't give
  */
private[mathlify] case class Formula(
    lines: List[Line],
    inputs: List[(String, Int)],
    params: List[(String, Int)],
    groups: List[Set[Formula.Place]],
    free: List[(String, Set[Formula.Place])]
):
  import Formula.*

  def output: String = lines.last.name.getOrElse("")
  def outputRank: Int = lines.last.indices.size

  /** The variables that hold positions, such as the t of `p_[i, t_i]`. */
  def positions: Set[String] = lines.flatMap(line => Core.positions(line.expr)).toSet

  /** The indices of a variable where it is first used. */
  def indicesOf(name: String): List[String] = lines.flatMap(line => variables(line.expr)).collectFirst { case (`name`, axes) => axes.map(_.name) }.getOrElse(Nil)

  /** Compare the sizes of the arrays before computing anything.
    *
    * @param in
    *   the shape of each input, where known
    * @param sources
    *   where each input comes from, such as "layer 1 makes"
    * @return
    *   every mismatch, and the shape of the output, without the sizes that are in doubt
    */
  def check(in: List[List[Option[Int]]], sources: List[String], shapes: Map[String, List[Int]]): (List[String], List[Option[Int]]) =
    val sized: List[(Place, Int, String)] =
      inputs.lazyZip(in).lazyZip(sources).toList.flatMap { case ((name, _), shape, source) =>
        shape.zipWithIndex.collect { case (Some(size), k) => ((name, k), size, s"$source ${count(size, k, shape.size)}") }
      } ++
        params.flatMap((name, rank) => shapes(name).zipWithIndex.map((size, k) => ((name, k), size, s"$name has ${count(size, k, rank)}")))
    val found = groups.map { group =>
      val here = sized.filter((place, _, _) => group(place))
      val mismatches = here.drop(1).collect { case (_, size, what) if size != here.head._2 => s"$what, but ${here.head._3}" }
      (group, mismatches, here.headOption.map(_._2).filter(_ => mismatches.isEmpty))
    }
    (found.flatMap(_._2), shapeOf(output, outputRank)(place => found.find(_._1(place)).flatMap(_._3)))
  end check

  /** The shape of every parameter and of the output, given those of the inputs and the free sizes. */
  def shapes(in: List[List[Int]], sizes: List[Int]): (List[List[Int]], List[Int]) =
    val known = inputs.zip(in).flatMap { case ((name, _), shape) => shape.zipWithIndex.map((size, k) => (name, k) -> size) } ++ free.zip(sizes).map { case ((_, group), size) =>
      group.head -> size
    }
    def size(place: Place): Int = known.collectFirst { case (p, size) if groups.exists(g => g(p) && g(place)) => size }.get
    (params.map(shapeOf(_, _)(size)), shapeOf(output, outputRank)(size))
  end shapes

  /** The free sizes, given the shapes of all parameters. Every free size is that of a parameter somewhere, as only parameters can be unknown. */
  def freeSizes(params: List[List[Int]]): List[Int] =
    val known = this.params.zip(params).flatMap { case ((name, _), shape) => shape.zipWithIndex.map((size, k) => (name, k) -> size) }
    free.map((_, group) => known.collectFirst { case (place, size) if group(place) => size }.get)
  end freeSizes

  /** The same formula with other names, for joining it to the layers around it. */
  def rename(f: String => String): List[Line] =
    def go(e: Core): Core = e match
      case Var(name)           => Var(f(name))
      case Indexed(name, axes) => Indexed(f(name), axes)
      case SumOver(axis, body) => SumOver(axis, go(body))
      case Unary(op, a)        => Unary(op, go(a))
      case Binary(op, l, r)    => Binary(op, go(l), go(r))
      case Lit(_) | Count(_)   => e
      case Index(base, by)     => Index(f(base), f(by))
      case Lookup(base, at)    =>
        Lookup(
          f(base),
          at.map {
            case Position.From(name, axes) => Position.From(f(name), axes)
            case along                     => along
          }
        )
    lines.map(line => Line(line.name.map(f), line.indices, go(line.expr)))
  end rename
end Formula

private[mathlify] object Formula:
  /** An axis of a variable, counting from 0. */
  type Place = (String, Int)

  def parse(text: String, inputs: List[String]): Either[String, Formula] =
    for
      written <- Line.parse(text)
      used = Line.freeVars(written)
      _ <- Either.cond(inputs.nonEmpty, (), "A layer needs an input")
      _ <- inputs.find(!used.contains(_)).map(input => s"The input $input is not used in the formula").toLeft(())
      _ <- inputs.diff(inputs.distinct).headOption.map(input => s"The input $input is there twice").toLeft(())
      lines <- written match
        case List(Line(None, indices, expr)) => Right(List(Line(Some(unnamed), indices, expr)))
        case _                               => Either.cond(written.last.name.nonEmpty, written, "The last of several lines needs a name for the output, as in h_k = tanh(x_k)")
      uses = lines.map(line => variables(line.expr) ++ line.name.map(_ -> line.axes))
      ranks <- uses.flatten.foldLeft[Either[String, Map[String, Int]]](Right(Map.empty)) { case (acc, (name, axes)) =>
        acc.flatMap { ranks =>
          val rank = ranks.getOrElse(name, axes.size)
          val message = s"$name has ${plural(rank, "index", "indices")} in one line and ${plural(axes.size, "index", "indices")} in another"
          Either.cond(rank == axes.size, ranks.updated(name, rank), message)
        }
      }
      _ <- lines
        .zip(uses)
        .flatMap((line, vars) => summed(line.expr).filterNot((axis, _) => vars.flatMap(_._2).contains(axis)))
        .headOption
        .map(TensorEvaluator.unknownSize(_, _))
        .toLeft(())
      // Everything that count_n can stand for has to have the same size
      counting = lines.zip(uses).flatMap { (line, vars) =>
        Core.counts(line.expr).map(axis => axis.name -> Core.counted(axis, vars.flatMap(_._2)).flatMap(same => vars.flatMap(placesOf(_, _)(same))).toSet)
      }
      _ <- counting.collectFirst { case (name, places) if places.isEmpty => Core.nothingToCount(name) }.toLeft(())
      indices = uses.flatMap(vars => vars.flatMap(_._2).distinct.map(axis => axis.name -> vars.flatMap(placesOf(_, _)(axis)).toSet))
      // What a variable is a position in has the same size everywhere, which is called after the variable
      looked = lines.flatMap(line => Core.positions(line.expr)).distinct.map(name => name -> uses.flatten.flatMap(placesOf(_, _)(lookedUpBy(name))).toSet)
      groups = (indices ++ looked ++ counting).map(_._2).foldLeft(List.empty[Set[Place]]) { (groups, places) =>
        val (same, other) = groups.partition(_.exists(places))
        other :+ same.foldLeft(places)(_ ++ _)
      }
      // In the order that they are written
      ordered = indices.flatMap((_, places) => groups.find(_.exists(places))).distinct
      free <- ordered.filterNot(_.exists((name, _) => inputs.contains(name))).foldLeft[Either[String, List[(String, Set[Place])]]](Right(Nil)) { (acc, group) =>
        acc.flatMap { done =>
          val letters = indices.collect { case (letter, places) if places.exists(group) => letter }.distinct
          letters
            .find(letter => !done.exists(_._1 == letter))
            .map(letter => done :+ (letter -> group))
            .toRight(s"Index ${letters.head} is used for two sizes that have nothing to do with each other. Use another letter for one of them")
        }
      }
    yield Formula(lines, inputs.map(name => name -> ranks(name)), used.filterNot(inputs.contains).map(name => name -> ranks(name)), ordered, free)

  /** The name of an output that has none. No variable can be called that, because `out` in a formula is o times u times t. */
  private val unnamed = "out"

  private def placesOf(name: String, axes: List[Axis])(axis: Axis): List[Place] = axes.zipWithIndex.collect { case (`axis`, k) => (name, k) }

  private def shapeOf[A](name: String, rank: Int)(size: Place => A): List[A] = List.tabulate(rank)(k => size((name, k)))

  /** Stands for an index on the axes that a variable is a position on. */
  private def lookedUpBy(name: String): Axis = Axis(name, -2)

  /** Each use of a variable, with its indices. */
  def variables(expr: Core): List[(String, List[Axis])] = expr match
    case Lit(_) | Count(_)   => Nil
    case Var(name)           => List(name -> Nil)
    case Indexed(base, axes) => List(base -> axes)
    case SumOver(_, body)    => variables(body)
    case Lookup(base, at)    =>
      val axes = at.map {
        case Position.Along(axis)   => axis
        case Position.From(name, _) => lookedUpBy(name)
      }
      (base -> axes) :: at.collect { case Position.From(name, own) => name -> own }
    case Index(_, _)     => Nil // only for names declared as data, which there are none of
    case Unary(_, arg)   => variables(arg)
    case Binary(_, l, r) => variables(l) ++ variables(r)

  /** Each sum's index, and what it adds up. */
  private def summed(expr: Core): List[(Axis, Core)] = expr match
    case SumOver(axis, body) => (axis, body) :: summed(body)
    case Unary(_, arg)       => summed(arg)
    case Binary(_, l, r)     => summed(l) ++ summed(r)
    case _                   => Nil

  /** A size in words. */
  private def count(size: Int, k: Int, rank: Int): String = (rank, k) match
    case (1, _) => plural(size, "number", "numbers")
    case (2, 0) => plural(size, "row", "rows")
    case (2, _) => plural(size, "column", "columns")
    case _      => s"size $size on axis ${k + 1}"
end Formula
