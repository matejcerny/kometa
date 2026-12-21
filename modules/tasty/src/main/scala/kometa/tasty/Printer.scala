package kometa.tasty

import kometa.tasty.domain.*
import kyo.*

/** Prints definitions as declarations, with simple names, Scala's sugar, and `?` for what isn't decoded. */
object Printer:
  private val keywords = Chunk(
    Modifier.Private -> "private",
    Modifier.Protected -> "protected",
    Modifier.Override -> "override",
    Modifier.Final -> "final",
    Modifier.Sealed -> "sealed",
    Modifier.Open -> "open",
    Modifier.Implicit -> "implicit",
    Modifier.Lazy -> "lazy",
    Modifier.Transparent -> "transparent",
    Modifier.Inline -> "inline",
    Modifier.Infix -> "infix",
    Modifier.Opaque -> "opaque",
    Modifier.Case -> "case"
  )

  def member(member: Member): String =
    // The compiler marks an object holding opaque types as opaque.
    val shownModifiers = member match
      case cls: Member.Class => cls.modifiers - Modifier.Opaque
      case other             => other.modifiers
    val prefix = keywords.collect {
      case (modifier, keyword) if shownModifiers.contains(modifier) => s"$keyword "
    }.mkString
    member match
      case Member.Class(name, modifiers, typeParams, parents, _, _, _) =>
        val keyword =
          if modifiers.contains(Modifier.Trait) then "trait"
          else if modifiers.contains(Modifier.Object) then "object"
          else if modifiers.contains(Modifier.Abstract) then "abstract class"
          else "class"
        val extended = if parents.isEmpty then "" else parents.map(tpe).mkString(" extends ", ", ", "")
        s"$prefix$keyword ${simpleName(name)}${this.typeParams(typeParams)}$extended"
      case Member.TypeDef(name, _, rhs, _)              => s"${prefix}type ${name.show}${typeRhs(rhs)}"
      case Member.ValDef(name, modifiers, valueType, _) =>
        val keyword = if modifiers.contains(Modifier.Mutable) then "var" else "val"
        s"$prefix$keyword ${name.show}: ${tpe(valueType)}"
      // A constructor's type parameters are its class's.
      case Member.DefDef(name, _, clauses, _, _) if name.show == "<init>" =>
        s"${prefix}def this${clauses.collect { case terms: ParamClause.Terms => clause(terms) }.mkString}"
      case Member.DefDef(name, modifiers, clauses, result, _) =>
        val (receiver, own) =
          if modifiers.contains(Modifier.Extension) then extensionClauses(clauses) else (Chunk.empty, clauses)
        val extended = if receiver.isEmpty then "" else s"extension ${receiver.map(clause).mkString} "
        s"$extended${prefix}def ${name.show}${own.map(clause).mkString}: ${tpe(result)}"
    end match
  end member

  def tpe(tpe: Type): String = tpe match
    case Type.TypeRef(_, Name.Simple("<FromJavaObject>")) => "Object"
    // A wildcard, e.g. in a match type's pattern
    case Type.TypeRef(Type.NoPrefix, Name.Unique(Absent, "_$", _)) => "_"
    case FunctionType(params, result, arrow)                 => s"${functionParams(params)} $arrow ${this.tpe(result)}"
    case PolyFunctionType(typeParams, params, result, arrow) =>
      s"${this.typeParams(typeParams)} => ${functionParams(params)} $arrow ${this.tpe(result)}"
    case TupleType(elements)                                   => elements.map(this.tpe).mkString("(", ", ", ")")
    case Type.And(left, right)                                 => infix("&", left, right)
    case Type.Or(left, right)                                  => infix("|", left, right)
    case InfixType(operator, left, right)                      => infix(operator, left, right)
    case EtaReduced(constructor)                               => this.tpe(constructor)
    case Type.PackageRef(name)                                 => name.show
    case Type.TypeRef(_, name: Name.ObjectClass)               => s"${name.underlying.show}.type"
    case Type.TypeRef(Type.TermRef(Type.NoPrefix, term), name) => s"${term.show}.${name.show}"
    case Type.TypeRef(prefix @ (Type.Applied(_, _) | Type.Refined(_, _)), name) =>
      s"${within(prefix, Precedence.Simple)}#${name.show}"
    case Type.TypeRef(_, name)                              => name.show
    case Type.TermRef(_, name)                              => s"${name.show}.type"
    case Type.This(Type.TypeRef(_, name: Name.ObjectClass)) => s"${name.underlying.show}.type"
    case Type.This(cls)                                     => s"${this.tpe(cls)}.this.type"
    case Type.Applied(constructor, arguments)               =>
      s"${within(constructor, Precedence.Simple)}[${arguments.map(this.tpe).mkString(", ")}]"
    case Type.Bounds(low, high)            => s"?${bounds(low, high)}"
    case Type.Lambda(parameters, result)   => s"${typeParams(parameters)} =>> ${this.tpe(result)}"
    case Type.ByName(result)               => s"=> ${this.tpe(result)}"
    case Type.Repeated(element)            => s"${within(element, Precedence.Simple)}*"
    case Type.Literal(value)               => constant(value)
    case Type.Refined(parent, refinements) =>
      s"${within(parent, Precedence.Simple)} { ${refinements.map(member).mkString("; ")} }"
    case Type.RecThis                 => "this"
    case Type.Match(scrutinee, cases) =>
      val shownCases = cases.map: matchCase =>
        s"case ${within(matchCase.pattern, Precedence.Infix)} => ${this.tpe(matchCase.result)}"
      s"${within(scrutinee, Precedence.Infix)} match { ${shownCases.mkString("; ")} }"
    case Type.NoPrefix | Type.Unknown(_) => "?"

  /** How tightly a printed type binds, loosest first. */
  private enum Precedence derives CanEqual:
    case Loose, Infix, Refined, Simple

  private def precedence(tpe: Type): Precedence = tpe match
    case FunctionType(_, _, _) | PolyFunctionType(_, _, _, _)                     => Precedence.Loose
    case InfixType(_, _, _)                                                       => Precedence.Infix
    case EtaReduced(_)                                                            => Precedence.Simple
    case Type.Lambda(_, _) | Type.ByName(_) | Type.Repeated(_) | Type.Match(_, _) => Precedence.Loose
    case Type.Refined(_, _)                                                       => Precedence.Refined
    case _                                                                        => Precedence.Simple

  /** `tpe`, in parentheses when it binds looser than `loosest`. */
  private def within(tpe: Type, loosest: Precedence): String =
    if precedence(tpe).ordinal < loosest.ordinal then s"(${this.tpe(tpe)})" else this.tpe(tpe)

  private def infix(operator: String, left: Type, right: Type): String =
    s"${operand(left, operator, isLeft = true)} $operator ${operand(right, operator, isLeft = false)}"

  /** An infix type's operand; a nested infix type goes bare only to chain its operator in its direction. */
  private def operand(tpe: Type, operator: String, isLeft: Boolean): String = tpe match
    case InfixType(inner, _, _) if inner == operator && isLeft != operator.endsWith(":") => this.tpe(tpe)
    case _ => within(tpe, Precedence.Refined)

  private def functionParams(params: Chunk[Type]): String = params match
    case Chunk(single) if TupleType.unapply(single).isEmpty => within(single, Precedence.Refined)
    case _                                                  => params.map(tpe).mkString("(", ", ", ")")

  /** `scala.FunctionN` or `scala.ContextFunctionN`: its parameter types, result and arrow. Capture checking's
    * `ImpureFunctionN` is `=>` too.
    */
  private object FunctionType:
    private val arrows = Chunk(
      "Function" -> "=>",
      "ImpureFunction" -> "=>",
      "ContextFunction" -> "?=>",
      "ImpureContextFunction" -> "?=>"
    )

    def unapply(tpe: Type): Option[(Chunk[Type], Type, String)] = tpe match
      case Type.Applied(ScalaType(name), arguments) =>
        arrows.collectFirst {
          case (prefix, arrow)
              if name.startsWith(prefix) && name.drop(prefix.length).toIntOption.contains(arguments.size - 1) =>
            (arguments.dropRight(1), arguments.last, arrow)
        }
      case _ => None
  end FunctionType

  /** `PolyFunction { def apply[A](x: A): R }`, i.e. `[A] => A => R` */
  private object PolyFunctionType:
    def unapply(tpe: Type): Option[(Chunk[TypeParam], Chunk[Type], Type, String)] = tpe match
      case Type.Refined(
            ScalaType("PolyFunction"),
            Chunk(Member.DefDef(_, _, Chunk(ParamClause.Types(typeParams), ParamClause.Terms(params)), result, _))
          ) =>
        val arrow = if params.exists(_.modifiers.contains(Modifier.Given)) then "?=>" else "=>"
        Some((typeParams, params.map(_.tpe), result, arrow))
      case _ => None

  /** `scala.TupleN` with at least two elements; `Tuple1` has no sugar. */
  private object TupleType:
    def unapply(tpe: Type): Option[Chunk[Type]] = tpe match
      case Type.Applied(ScalaType(name), arguments) if arguments.size >= 2 && name == s"Tuple${arguments.size}" =>
        Some(arguments)
      case _ => None

  /** `&`, `|`, or a symbolic type applied to two arguments, e.g. `A <:< B`. */
  private object InfixType:
    def unapply(tpe: Type): Option[(String, Type, Type)] = tpe match
      case Type.And(left, right)                                                       => Some(("&", left, right))
      case Type.Or(left, right)                                                        => Some(("|", left, right))
      case Type.Applied(Type.TypeRef(_, name), Chunk(left, right)) if isSymbolic(name) => Some((name.show, left, right))
      case _                                                                           => None

  /** `[A] =>> F[A]`, as `F`; a symbolic `F` stays a lambda. */
  private object EtaReduced:
    def unapply(tpe: Type): Option[Type] = tpe match
      case Type.Lambda(params, Type.Applied(constructor @ Type.TypeRef(_, name), arguments))
          if !isSymbolic(name) && !params.exists(_.name == name) &&
            arguments == params.map(param => Type.TypeRef(Type.NoPrefix, param.name)) =>
        Some(constructor)
      case _ => None

  /** The simple name of a type in package `scala`. */
  private object ScalaType:
    def unapply(tpe: Type): Option[String] = tpe match
      case Type.TypeRef(Type.PackageRef(Name.Simple("scala")), Name.Simple(name)) => Some(name)
      case _                                                                      => None

  private def isSymbolic(name: Name): Boolean =
    val shown = name.show
    shown.nonEmpty && shown.forall(char => "!#%&*+-/:<=>?@\\^|~".contains(char))

  /** An extension method's clauses: its `extension`'s, up to the receiver, then its own. */
  private def extensionClauses(clauses: Chunk[ParamClause]): (Chunk[ParamClause], Chunk[ParamClause]) =
    val receiver = clauses.indexWhere:
      case ParamClause.Terms(params) => !params.exists(_.modifiers.contains(Modifier.Given))
      case ParamClause.Types(_)      => false
    clauses.splitAt(receiver + 1)

  private def constant(value: Constant): String = value match
    case Constant.UnitValue           => "()"
    case Constant.NullValue           => "null"
    case Constant.BooleanValue(value) => value.toString
    case Constant.ByteValue(value)    => value.toString
    case Constant.ShortValue(value)   => value.toString
    case Constant.CharValue(value)    => s"'${escaped(value.toString)}'"
    case Constant.IntValue(value)     => value.toString
    case Constant.LongValue(value)    => s"${value}L"
    case Constant.FloatValue(value)   => s"${value}f"
    case Constant.DoubleValue(value)  => value.toString
    case Constant.StringValue(value)  => s"\"${escaped(value)}\""
    case Constant.ClassValue(cls)     => s"classOf[${tpe(cls)}]"

  private def escaped(text: String): String = text.flatMap:
    case '\\'                   => "\\\\"
    case '"'                    => "\\\""
    case '\''                   => "\\'"
    case '\n'                   => "\\n"
    case '\t'                   => "\\t"
    case char if char.isControl => f"\\u${char.toInt}%04x"
    case char                   => char.toString

  private def clause(clause: ParamClause): String = clause match
    case ParamClause.Types(params) => typeParams(params)
    case ParamClause.Terms(params) =>
      val isUsing = params.exists(_.modifiers.contains(Modifier.Given))
      val keyword =
        if isUsing then "using "
        else if params.exists(_.modifiers.contains(Modifier.Implicit)) then "implicit "
        else ""
      val shown =
        if isUsing && params.forall(isAnonymous) then params.map(param => tpe(param.tpe)) else params.map(termParam)
      shown.mkString(s"($keyword", ", ", ")")

  private def termParam(param: TermParam): String =
    val default = if param.modifiers.contains(Modifier.HasDefault) then " = ..." else ""
    s"${param.name.show}: ${tpe(param.tpe)}$default"

  /** A `using` parameter the compiler named: a context bound's, or one written as a bare type. */
  private def isAnonymous(param: TermParam): Boolean =
    val compilerNamed = param.name match
      case Name.Unique(_, _, _) => true
      case Name.Simple(name)    => name.startsWith("x$") && name.drop(2).toIntOption.isDefined
      case _                    => false
    compilerNamed || param.modifiers.contains(Modifier.Synthetic)

  private def typeParams(params: Chunk[TypeParam]): String =
    if params.isEmpty then ""
    else params.map(typeParam).mkString("[", ", ", "]")

  private def typeParam(param: TypeParam): String =
    val variance =
      if param.modifiers.contains(Modifier.Covariant) then "+"
      else if param.modifiers.contains(Modifier.Contravariant) then "-"
      else ""
    val name = param.name match
      case Name.Unique(Absent, "_$", _) => "_"
      case other                        => other.show
    s"$variance$name${typeRhs(param.bounds)}"

  /** What follows a type's name, e.g. `[A] <: Seq[A]` */
  private def typeRhs(rhs: Type): String = rhs match
    case Type.Lambda(parameters, result) => s"${typeParams(parameters)}${typeRhs(result)}"
    // A higher-kinded parameter's bounds as a type, e.g. `F <: [X] =>> Any`
    case Type.Bounds(low, Type.Lambda(parameters, high)) if isNamed(low, "Nothing") =>
      s"${typeParams(parameters)}${bounds(low, high)}"
    case Type.Bounds(low, high) => bounds(low, high)
    case alias                  => s" = ${tpe(alias)}"

  /** Leaves out `>: Nothing` and `<: Any`. */
  private def bounds(low: Type, high: Type): String =
    val lower = if isNamed(low, "Nothing") then "" else s" >: ${tpe(low)}"
    val upper = if isNamed(high, "Any") then "" else s" <: ${tpe(high)}"
    s"$lower$upper"

  private def isNamed(tpe: Type, name: String): Boolean = tpe match
    case Type.TypeRef(_, typeName) => typeName.show == name
    case _                         => false

  /** `name` as declarations show it: an object's without the trailing `$`. */
  def simpleName(name: Name): String = name match
    case Name.ObjectClass(underlying) => underlying.show
    case other                        => other.show
end Printer
