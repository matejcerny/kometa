package kometa.tasty

import kometa.tasty.domain.*
import kyo.*
import tastyquery.Contexts.Context
import tastyquery.Modifiers.Visibility
import tastyquery.Symbols.{
  ClassSymbol,
  ParamSymbolsClause,
  Symbol,
  TermOrTypeSymbol,
  TermSymbol,
  TypeMemberSymbol,
  TypeParamSymbol
}
import tastyquery.{ Constants as QueryConstants, Names as QueryNames, Trees as QueryTrees, Types as QueryTypes }

/** Converts tasty-query's symbols and types to the tasty module's domain, as its reader would decode them. */
object TastyQueryAdapter:
  def member(symbol: TermOrTypeSymbol)(using Context): Member = symbol match
    case cls: ClassSymbol =>
      Member.Class(
        name(cls.name),
        modifiers(cls),
        Chunk.from(cls.typeParams).map(typeParam),
        Chunk.from(cls.parents).map(tpe),
        Chunk.from(cls.declarations).map(member),
        line = Absent
      )
    case typeMember: TypeMemberSymbol =>
      val rhs = typeMember.tree.fold(bounds(typeMember.declaredBounds))(tree => definition(tree.rhs))
      Member.TypeDef(name(typeMember.name), modifiers(typeMember), rhs, line = Absent)
    // A class parameter's alias is a method too, but its tree is a val's.
    case term: TermSymbol if term.tree.exists(_.isInstanceOf[QueryTrees.DefDef]) =>
      val methodName = name(term.name)
      val clauses = paramClauses(term.paramSymss, term.declaredType)
      val isPrimaryConstructor = term.owner match
        case cls: ClassSymbol => cls.tree.exists(_.rhs.constr.symbol == term)
        case _                => false
      val written = if isPrimaryConstructor then writtenConstructorClauses(clauses) else clauses
      Member.DefDef(methodName, modifiers(term), written, tpe(finalResult(term.declaredType)), line = Absent)
    case term: TermSymbol => Member.ValDef(name(term.name), modifiers(term), typeOf(term), line = Absent)
    // Type parameters aren't declarations.
    case typeParam: TypeParamSymbol => Member.TypeDef(name(typeParam.name), Set.empty, Type.Unknown(0), line = Absent)

  /** `fullName`'s segments, qualified as the reader decodes a package reference. */
  def packageName(fullName: QueryNames.PackageFullName): Name =
    fullName.path
      .map(segment => Name.Simple(segment.name): Name)
      .reduceLeftOption(Name.Qualified(_, _))
      .getOrElse(Name.Simple("_root_"))

  /** Parameter types come from the method's type, where a repeated parameter's `Seq[A] @Repeated` reads as `A*`. */
  private def paramClauses(clauses: List[ParamSymbolsClause], methodic: QueryTypes.TypeOrMethodic): Chunk[ParamClause] =
    (clauses, methodic) match
      case (Left(params) :: rest, method: QueryTypes.MethodType) =>
        val terms = params
          .lazyZip(method.paramTypes)
          .map: (param, paramType) =>
            TermParam(name(param.name), modifiers(param), tpe(paramType))
        ParamClause.Terms(Chunk.from(terms)) +: paramClauses(rest, method.resultType)
      case (Right(params) :: rest, poly: QueryTypes.PolyType) =>
        ParamClause.Types(Chunk.from(params).map(typeParam)) +: paramClauses(rest, poly.resultType)
      case _ => Chunk.empty

  /** Drops the `()` tasty-query adds before a primary constructor's leading `implicit` clause, or after its only
    * `using` clauses; the file has it only where it's written, and tasty-query can't tell.
    */
  private def writtenConstructorClauses(clauses: Chunk[ParamClause]): Chunk[ParamClause] =
    def isEmpty(clause: ParamClause): Boolean = clause == ParamClause.Terms(Chunk.empty)
    def startsWith(clause: ParamClause, modifier: Modifier): Boolean = clause match
      case ParamClause.Terms(params) => params.headOption.exists(_.modifiers.contains(modifier))
      case ParamClause.Types(_)      => false
    val (typeClauses, termClauses) = clauses.span(_.isInstanceOf[ParamClause.Types])
    val written = termClauses match
      case added +: rest if isEmpty(added) && rest.headOption.exists(startsWith(_, Modifier.Implicit))    => rest
      case init :+ added if isEmpty(added) && init.nonEmpty && init.forall(startsWith(_, Modifier.Given)) => init
      case _                                                                                              => termClauses
    typeClauses ++ written

  private def typeOf(term: TermSymbol): Type = term.declaredType match
    case value: QueryTypes.Type => tpe(value)
    case methodic               => tpe(finalResult(methodic))

  private def finalResult(methodic: QueryTypes.TypeOrMethodic): QueryTypes.Type = methodic match
    case method: QueryTypes.MethodType => finalResult(method.resultType)
    case poly: QueryTypes.PolyType     => finalResult(poly.resultType)
    case value: QueryTypes.Type        => value

  private def typeParam(symbol: TypeParamSymbol): TypeParam =
    val paramBounds = symbol.tree match
      case Some(tree: QueryTrees.TypeParam) => definition(tree.bounds)
      case _                                => bounds(symbol.declaredBounds)
    TypeParam(name(symbol.name), modifiers(symbol), paramBounds)

  /** A type definition's right-hand side; an opaque type's alias only when it has no bounds. */
  private def definition(tree: QueryTrees.TypeDefinitionTree): Type = tree match
    case QueryTrees.PolyTypeDefinitionTree(params, body) =>
      Type.Lambda(Chunk.from(params).map(param => typeParam(param.symbol)), definition(body))
    case QueryTrees.TypeAliasDefinitionTree(alias)                                             => tpe(alias.toType)
    case QueryTrees.OpaqueTypeAliasDefinitionTree(_: QueryTrees.InferredTypeBoundsTree, alias) => tpe(alias.toType)
    case QueryTrees.OpaqueTypeAliasDefinitionTree(explicit, _) => bounds(explicit.toTypeBounds)
    case explicit: QueryTrees.TypeBoundsTree                   => bounds(explicit.toTypeBounds)
    case QueryTrees.NamedTypeBoundsTree(_, namedBounds)        => bounds(namedBounds)

  private def bounds(typeBounds: QueryTypes.TypeBounds): Type = typeBounds match
    case QueryTypes.TypeAlias(alias)              => tpe(alias)
    case QueryTypes.AbstractTypeBounds(low, high) => Type.Bounds(tpe(low), tpe(high))

  private def scalaType(typeName: String): Type =
    Type.TypeRef(Type.PackageRef(Name.Simple("scala")), Name.Simple(typeName))

  def tpe(mappable: QueryTypes.TypeMappable): Type = mappable match
    case QueryTypes.NoPrefix                   => Type.NoPrefix
    case ref: QueryTypes.PackageRef            => Type.PackageRef(packageName(ref.symbol.fullName))
    case ref: QueryTypes.TypeRef               => Type.TypeRef(tpe(ref.prefix), name(ref.name))
    case ref: QueryTypes.TermRef               => Type.TermRef(tpe(ref.prefix), name(ref.name))
    case self: QueryTypes.ThisType             => Type.This(tpe(self.tref))
    case _: QueryTypes.NothingType             => scalaType("Nothing")
    case _: QueryTypes.AnyKindType             => scalaType("AnyKind")
    case constantType: QueryTypes.ConstantType => Type.Literal(constant(constantType.value))
    case applied: QueryTypes.AppliedType       => Type.Applied(tpe(applied.tycon), Chunk.from(applied.args).map(tpe))
    case wildcard: QueryTypes.WildcardTypeArg  => bounds(wildcard.bounds)
    case flexible: QueryTypes.FlexibleType     => tpe(flexible.nonNullableType)
    case byName: QueryTypes.ByNameType         => Type.ByName(tpe(byName.resultType))
    case repeated: QueryTypes.RepeatedType     => Type.Repeated(tpe(repeated.elemType))
    case annotated: QueryTypes.AnnotatedType   => tpe(annotated.typ)
    case lambda: QueryTypes.TypeLambda         =>
      val params = lambda.paramNames
        .lazyZip(lambda.paramTypeBounds)
        .map: (paramName, paramBounds) =>
          TypeParam(name(paramName), Set.empty, bounds(paramBounds))
      Type.Lambda(Chunk.from(params), tpe(lambda.resultType))
    case param: QueryTypes.TypeParamRef => Type.TypeRef(Type.NoPrefix, name(param.paramName))
    case param: QueryTypes.TermParamRef => Type.TermRef(Type.NoPrefix, name(param.binder.paramNames(param.paramNum)))
    case refinement: QueryTypes.TypeRefinement =>
      val refinedMember =
        Member.TypeDef(name(refinement.refinedName), Set.empty, bounds(refinement.refinedBounds), line = Absent)
      refined(tpe(refinement.parent), refinedMember)
    case refinement: QueryTypes.TermRefinement =>
      val refinedName = name(refinement.refinedName)
      val refinedMember = refinement.refinedType match
        case methodic: QueryTypes.MethodicType =>
          val (clauses, result) = methodType(methodic)
          Member.DefDef(refinedName, Set.empty, clauses, result, line = Absent)
        case value: QueryTypes.Type if refinement.isStable =>
          Member.ValDef(refinedName, Set.empty, tpe(value), line = Absent)
        case value: QueryTypes.Type => Member.DefDef(refinedName, Set.empty, Chunk.empty, tpe(value), line = Absent)
      refined(tpe(refinement.parent), refinedMember)
    case rec: QueryTypes.RecType         => tpe(rec.parent)
    case _: QueryTypes.RecThis           => Type.RecThis
    case matchType: QueryTypes.MatchType =>
      val cases = Chunk.from(matchType.cases).map(matchCase => MatchCase(tpe(matchCase.pattern), tpe(matchCase.result)))
      Type.Match(tpe(matchType.scrutinee), cases)
    case or: QueryTypes.OrType   => Type.Or(tpe(or.first), tpe(or.second))
    case and: QueryTypes.AndType => Type.And(tpe(and.first), tpe(and.second))
    case _                       => Type.Unknown(0)

  private def methodType(methodic: QueryTypes.TypeOrMethodic): (Chunk[ParamClause], Type) = methodic match
    case method: QueryTypes.MethodType =>
      val paramModifiers: Set[Modifier] = method.companion match
        case QueryTypes.ContextualMethodType => Set(Modifier.Given)
        case QueryTypes.ImplicitMethodType   => Set(Modifier.Implicit)
        case _                               => Set.empty
      val params = method.paramNames
        .lazyZip(method.paramTypes)
        .map: (paramName, paramType) =>
          TermParam(name(paramName), paramModifiers, tpe(paramType))
      val (clauses, result) = methodType(method.resultType)
      (ParamClause.Terms(Chunk.from(params)) +: clauses, result)
    case poly: QueryTypes.PolyType =>
      val params = poly.paramNames
        .lazyZip(poly.paramTypeBounds)
        .map: (paramName, paramBounds) =>
          TypeParam(name(paramName), Set.empty, bounds(paramBounds))
      val (clauses, result) = methodType(poly.resultType)
      (ParamClause.Types(Chunk.from(params)) +: clauses, result)
    case value: QueryTypes.Type => (Chunk.empty, tpe(value))

  /** Joins nested refinements into one, as the reader does. */
  private def refined(parent: Type, refinement: Member): Type = parent match
    case Type.Refined(innerParent, inner) => Type.Refined(innerParent, inner :+ refinement)
    case _                                => Type.Refined(parent, Chunk(refinement))

  private def constant(value: QueryConstants.Constant): Constant = value.tag match
    case QueryConstants.UnitTag    => Constant.UnitValue
    case QueryConstants.NullTag    => Constant.NullValue
    case QueryConstants.BooleanTag => Constant.BooleanValue(value.booleanValue)
    case QueryConstants.ByteTag    => Constant.ByteValue(value.byteValue)
    case QueryConstants.ShortTag   => Constant.ShortValue(value.shortValue)
    case QueryConstants.CharTag    => Constant.CharValue(value.charValue)
    case QueryConstants.IntTag     => Constant.IntValue(value.intValue)
    case QueryConstants.LongTag    => Constant.LongValue(value.longValue)
    case QueryConstants.FloatTag   => Constant.FloatValue(value.floatValue)
    case QueryConstants.DoubleTag  => Constant.DoubleValue(value.doubleValue)
    case QueryConstants.StringTag  => Constant.StringValue(value.stringValue)
    case _                         => Constant.ClassValue(tpe(value.typeValue))

  def name(queryName: QueryNames.Name): Name =
    import QueryNames.{ Name as _, * }
    queryName match
      case SimpleName(value)                         => Name.Simple(value)
      case SignedName(underlying, _, _)              => name(underlying)
      case ExpandedName(prefix, selector)            => Name.Expanded(name(prefix), name(selector))
      case ExpandPrefixName(prefix, selector)        => Name.ExpandPrefix(name(prefix), name(selector))
      case SuperAccessorName(underlying)             => Name.SuperAccessor(name(underlying))
      case InlineAccessorName(underlying)            => Name.InlineAccessor(name(underlying))
      case BodyRetainerName(underlying)              => Name.BodyRetainer(name(underlying))
      case ObjectClassName(underlying)               => Name.ObjectClass(name(underlying))
      case UniqueName(underlying, separator, number) =>
        val shownUnderlying = if underlying == SimpleName("") then Absent else Present(name(underlying))
        Name.Unique(shownUnderlying, separator, number)
      case DefaultGetterName(underlying, index)    => Name.DefaultGetter(name(underlying), index)
      case typeName: SimpleTypeName                => name(typeName.toTermName)
      case ObjectClassTypeName(underlying)         => Name.ObjectClass(name(underlying))
      case UniqueTypeName(base, separator, number) => name(UniqueName(base.toTermName, separator, number))
    end match
  end name

  /** tasty-query keeps flags private, and its predicates miss `override` and type lambda parameters' variance. */
  private object Flags:
    private val flagsOf = classOf[Symbol].getDeclaredMethod("flags")
    flagsOf.setAccessible(true)
    private val flagsObject = Class.forName("tastyquery.Flags$").getField("MODULE$").get(null)

    private def flag(flagName: String): Long =
      flagsObject.getClass.getMethod(flagName).invoke(flagsObject).asInstanceOf[Long]

    val module: Long = flag("Module")
    val absOverride: Long = flag("AbsOverride")

    val modifiers: Chunk[(Long, Modifier)] = Chunk(
      "Private" -> Modifier.Private,
      "Protected" -> Modifier.Protected,
      "Abstract" -> Modifier.Abstract,
      "Final" -> Modifier.Final,
      "Sealed" -> Modifier.Sealed,
      "Case" -> Modifier.Case,
      "Implicit" -> Modifier.Implicit,
      "Given" -> Modifier.Given,
      "Lazy" -> Modifier.Lazy,
      "Override" -> Modifier.Override,
      "Inline" -> Modifier.Inline,
      "Opaque" -> Modifier.Opaque,
      "Module" -> Modifier.Object,
      "Trait" -> Modifier.Trait,
      "Transparent" -> Modifier.Transparent,
      "Infix" -> Modifier.Infix,
      "Synthetic" -> Modifier.Synthetic,
      "Mutable" -> Modifier.Mutable,
      "Covariant" -> Modifier.Covariant,
      "Contravariant" -> Modifier.Contravariant,
      "HasDefault" -> Modifier.HasDefault,
      "Extension" -> Modifier.Extension,
      "Open" -> Modifier.Open
    ).map((flagName, modifier) => (flag(flagName), modifier))

    def of(symbol: Symbol): Long = flagsOf.invoke(symbol).asInstanceOf[Long]
  end Flags

  /** The modifiers the file records; tasty-query adds `lazy` and `final` to objects, and turns `abstract override` into
    * a flag of its own.
    */
  private def modifiers(symbol: Symbol): Set[Modifier] =
    val flags = Flags.of(symbol)
    val read = Flags.modifiers.collect { case (flag, modifier) if (flags & flag) != 0 => modifier }.toSet
    val qualified: Set[Modifier] = symbol match
      case member: TermOrTypeSymbol =>
        member.visibility match
          case Visibility.ScopedPrivate(_) => Set(Modifier.Private)
          case _                           => Set.empty
      case _ => Set.empty
    val abstractOverride: Set[Modifier] =
      if (flags & Flags.absOverride) != 0 then Set(Modifier.Abstract, Modifier.Override) else Set.empty
    val implied: Set[Modifier] = if (flags & Flags.module) != 0 then Set(Modifier.Lazy, Modifier.Final) else Set.empty
    read ++ qualified ++ abstractOverride -- implied
end TastyQueryAdapter
