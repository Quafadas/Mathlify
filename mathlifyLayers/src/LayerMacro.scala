package mathlify

import scala.quoted.*

/** Reads the formula given to [[layer]] when the program is compiled. */
object LayerMacro:
  def one(text: Expr[String], input: Expr[String], name: Expr[Option[String]])(using Quotes): Expr[Any] = impl(text, List(constant(input, "name of the input")), name)

  def several(text: Expr[String], inputs: Expr[Tuple], name: Expr[Option[String]])(using Quotes): Expr[Any] =
    import quotes.reflect.*
    def names(tree: Term): List[String] = tree match
      case Inlined(_, Nil, inner)                                       => names(inner)
      case Typed(inner, _)                                              => names(inner)
      case Apply(_, args) if args.forall(_.tpe <:< TypeRepr.of[String]) => args.map(arg => constant(arg.asExprOf[String], "name of an input"))
      case _                                                            => report.errorAndAbort("The names of the inputs have to be written out here, as in (\"x\", \"y\")", inputs)
    impl(text, names(inputs.asTerm), name)
  end several

  private def constant(e: Expr[String], what: String)(using Quotes): String =
    e.value.getOrElse(quotes.reflect.report.errorAndAbort(s"The $what has to be written out here, so that the compiler can read it", e))

  private def impl(text: Expr[String], inputs: List[String], name: Expr[Option[String]])(using Quotes): Expr[Any] =
    import quotes.reflect.*
    val formula = Formula.parse(constant(text, "formula"), inputs).fold(report.errorAndAbort(_, text), identity)
    // Editors show these types, so they are the ones that you would write: (W : 2, b : 1), and not "W" *: "b" *: EmptyTuple
    def tuple(types: List[TypeRepr]) =
      if types.isEmpty || types.size > 22 then types.foldRight(TypeRepr.of[EmptyTuple])((h, t) => TypeRepr.of[*:].appliedTo(List(h, t)))
      else Symbol.requiredClass(s"scala.Tuple${types.size}").typeRef.appliedTo(types)
    def int(n: Int) = ConstantType(IntConstant(n))
    def named(fields: List[(String, TypeRepr)]) =
      val (names, types) = fields.unzip
      TypeRepr.of[NamedTuple.NamedTuple].appliedTo(List(tuple(names.map(name => ConstantType(StringConstant(name)))), tuple(types)))
    end named
    def ranks(all: List[(String, Int)]) = named(all.map { (name, rank) =>
      (name, if formula.positions(name) then TypeRepr.of[Positions].appliedTo(int(rank)) else int(rank))
    })
    // Nothing for a layer without any
    val params = tuple(Option.when(formula.params.nonEmpty)(ranks(formula.params)).toList)
    val sizes = tuple(Option.when(formula.free.nonEmpty)(named(formula.free.map((name, _) => (name, TypeRepr.of[Int])))).toList)
    (ranks(formula.inputs).asType, named(List(formula.output -> int(formula.outputRank))).asType, params.asType, sizes.asType).runtimeChecked match
      case ('[i], '[o], '[type p <: Tuple; p], '[type s <: Tuple; s]) => '{ Layer.fromFormula[i, o, p, s]($text, ${ Expr(inputs) }, $name) }
    end match
  end impl
end LayerMacro
