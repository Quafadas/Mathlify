package mathlify

import scala.quoted.*

/** Reads the formula given to [[layer]] when the program is compiled. */
object LayerMacro:
  def impl(text: Expr[String], input: Expr[String])(using Quotes): Expr[Any] =
    import quotes.reflect.*
    def constant(e: Expr[String], what: String) = e.value.getOrElse(report.errorAndAbort(s"The $what has to be written out here, so that the compiler can read it", e))
    val formula = Formula.parse(constant(text, "formula"), constant(input, "name of the input")).fold(report.errorAndAbort(_, text), identity)
    def tuple(types: List[TypeRepr]) = types.foldRight(TypeRepr.of[EmptyTuple])((h, t) => TypeRepr.of[*:].appliedTo(List(h, t)))
    def int(n: Int) = ConstantType(IntConstant(n))
    def names(all: List[String]) = tuple(all.map(name => ConstantType(StringConstant(name))))
    val (params, ranks) = formula.params.unzip
    val fields = Option.when(params.nonEmpty)(TypeRepr.of[Layer.Fields].appliedTo(List(names(params), tuple(ranks.map(int)))))
    val sizes = Option.when(formula.free.nonEmpty)(names(formula.free.map(_._1)))
    (int(formula.inputRank).asType, int(formula.outputRank).asType, tuple(fields.toList).asType, tuple(sizes.toList).asType).runtimeChecked match
      case ('[i], '[o], '[type p <: Tuple; p], '[type s <: Tuple; s]) => '{ Layer.fromFormula[i, o, p, s]($text, $input) }
    end match
  end impl
end LayerMacro
