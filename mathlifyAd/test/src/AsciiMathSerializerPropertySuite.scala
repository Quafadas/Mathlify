package mathlify

import munit.ScalaCheckSuite
import org.scalacheck.Gen
import org.scalacheck.Prop.*
import org.scalacheck.rng.Seed
import Core.*

/** Here rather than with the core module, because that is also tested on Native, without ScalaCheck. */
class AsciiMathSerializerPropertySuite extends ScalaCheckSuite:

  override def scalaCheckInitialSeed: String = Seed(20260104L).toBase64
  override def scalaCheckTestParameters = super.scalaCheckTestParameters.withMinSuccessfulTests(5000)

  private val number = Gen.oneOf(Gen.choose(0, 12).map(_.toDouble), Gen.oneOf(0.5, 2.25, 0.00001, math.E, math.Pi, Double.PositiveInfinity)).map(Lit(_))

  /** `scope` has the indices that can be used, and `fresh` those left for sums. p and i next to each other are easily read as π. */
  private def expr(depth: Int, scope: List[String], fresh: List[String]): Gen[Core] =
    def index = Gen.oneOf(scope).map(Axis(_))
    val leaf = Gen.oneOf(
      number,
      Gen.oneOf("a", "b1", "c_1", "d_max").map(Var(_)),
      Gen.zip(Gen.oneOf("x", "y2"), index).map((name, i) => Indexed(name, List(i))),
      Gen.zip(Gen.oneOf("A", "W1"), index, index).map((name, i, j) => Indexed(name, List(i, j))),
      Gen.zip(index, index, index).map((i, j, k) => Lookup("L", List(Position.Along(i), Position.From("t3", List(j, k)), Position.From("n_1", Nil)))),
      Gen.zip(index, index).map((i, j) => Count(List(i, j).distinct)),
      index.map(i => Lookup("M4", List(Position.From("s", List(i)))))
    )
    if depth == 0 then leaf
    else
      val sub = Gen.lzy(expr(depth - 1, scope, fresh))
      val sum = fresh match
        case name :: rest => Gen.lzy(expr(depth - 1, name :: scope, rest)).map(SumOver(Axis(name), _))
        case Nil          => leaf
      Gen.frequency(
        1 -> leaf,
        2 -> sum,
        2 -> Gen.zip(Gen.oneOf(UnaryOp.values.toList), sub).map(Unary(_, _)),
        2 -> sub.map(Unary(UnaryOp.Neg, _)),
        6 -> Gen.zip(Gen.oneOf(BinaryOp.values.toList), sub, sub).map(Binary(_, _, _))
      )
    end if
  end expr

  /** Number the sums in the order that they are written, as the parser does. */
  private def bind(expr: Core): Core =
    var sums = 0
    def go(e: Core, scope: Map[String, Axis]): Core = e match
      case Indexed(name, axes) => Indexed(name, axes.map(a => scope.getOrElse(a.name, a)))
      case Lookup(name, at)    =>
        def bound(a: Axis) = scope.getOrElse(a.name, a)
        Lookup(
          name,
          at.map {
            case Position.Along(a)       => Position.Along(bound(a))
            case Position.From(by, axes) => Position.From(by, axes.map(bound))
          }
        )
      case Count(axes)      => Count(axes.map(a => scope.getOrElse(a.name, a)))
      case SumOver(a, body) =>
        sums += 1
        val axis = Axis(a.name, sums)
        SumOver(axis, go(body, scope.updated(a.name, axis)))
      case Unary(op, a)     => Unary(op, go(a, scope))
      case Binary(op, l, r) =>
        val left = go(l, scope)
        Binary(op, left, go(r, scope))
      case _ => e
    go(expr, Map.empty)
  end bind

  /** An index can't be both summed over and free, which the generator doesn't avoid. */
  private def valid(e: Core): Boolean = freeAxes(e).forall(a => a.binder > 0 || !Set("p", "m", "o", "k").contains(a.name))

  property("reading what is written gives the same formula") {
    forAll(Gen.choose(0, 5).flatMap(expr(_, List("i", "j"), List("p", "m", "o", "k"))).map(bind)) { e =>
      valid(e) ==> {
        val text = AsciiMathSerializer.write(e)
        assertEquals(AsciiMath.translate(text).flatMap(Core.elaborate(_)), Right(e), text)
      }
    }
  }
end AsciiMathSerializerPropertySuite
