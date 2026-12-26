package kometa.tasty

import kometa.tasty.domain.*
import kyo.*
import tastyquery.Contexts.Context
import tastyquery.Modifiers.Visibility
import tastyquery.Symbols.{
  ClassSymbol,
  PackageSymbol,
  ParamSymbolsClause,
  Symbol,
  TermOrTypeSymbol,
  TermSymbol,
  TypeMemberSymbol,
  TypeParamSymbol
}
import tastyquery.{
  ClassTypeParams,
  Constants as QueryConstants,
  Names as QueryNames,
  SourceLanguage,
  Trees as QueryTrees,
  Types as QueryTypes
}

/** Converts tasty-query's symbols and types to the tasty module's domain, as its reader would decode them. */
object TastyQueryAdapter:
  def member(symbol: TermOrTypeSymbol)(using Context): Member = member(symbol, seen = identity)

  /** `symbol` with `seen` applied to its types; a class's members are as declared. */
  private def member(symbol: TermOrTypeSymbol, seen: QueryTypes.Type => QueryTypes.Type)(using Context): Member =
    symbol match
      case cls: ClassSymbol             => classMember(cls, seen)
      case typeMember: TypeMemberSymbol =>
        val rhs = typeMember.tree.fold(bounds(typeMember.declaredBounds, seen))(tree => definition(tree.rhs, seen))
        Member.TypeDef(name(typeMember.name), modifiers(typeMember), rhs, line = Absent)
      case term: TermSymbol => termMember(term, term.declaredType)
      // Type parameters aren't declarations.
      case typeParam: TypeParamSymbol =>
        Member.TypeDef(name(typeParam.name), Set.empty, Type.Unknown(0), line = Absent)

  private def classMember(cls: ClassSymbol, seen: QueryTypes.Type => QueryTypes.Type)(using Context): Member.Class =
    Member.Class(
      name(cls.name),
      modifiers(cls),
      Chunk.from(cls.typeParams).map(typeParam(_, seen)),
      Chunk.from(parents(cls)).map(parent => tpe(seen(parent))),
      Maybe.fromOption(selfType(cls)).map(self => tpe(seen(self))),
      Chunk.from(declarations(cls)).map(member),
      line = Absent
    )

  /** `cls`'s parents; tasty-query adds `Matchable` to Scala 2's `AnyVal`. */
  private def parents(cls: ClassSymbol)(using Context): List[QueryTypes.Type] =
    if cls.sourceLanguage != SourceLanguage.Scala2 then cls.parents
    else cls.parents.filterNot(parent => tpe(parent) == scalaType("Matchable"))

  /** `cls`'s self type as `.tasty` files have it: for a Scala 2 object's class, its object's type; for another Scala 2
    * class, without the class's own type, which Scala 2 intersects it with.
    */
  private def selfType(cls: ClassSymbol)(using Context): Option[QueryTypes.Type] =
    def isOwn(part: QueryTypes.Type): Boolean = part match
      case applied: QueryTypes.AppliedType => isOwn(applied.tycon)
      case ref: QueryTypes.TypeRef         => ref.optSymbol.contains(cls)
      case _                               => false
    def parts(self: QueryTypes.Type): List[QueryTypes.Type] = self match
      case and: QueryTypes.AndType => parts(and.first) ++ parts(and.second)
      case other                   => List(other)
    val declared =
      if cls.sourceLanguage != SourceLanguage.Scala2 then cls.givenSelfType
      else cls.givenSelfType.flatMap(self => parts(self).filterNot(isOwn).reduceLeftOption(QueryTypes.AndType(_, _)))
    declared.orElse:
      val prefix: Option[QueryTypes.Prefix] = cls.owner match
        case pkg: PackageSymbol => Some(pkg.packageRef)
        case outer: ClassSymbol => Some(outer.thisType)
        case _                  => None
      for
        value <- cls.moduleValue if cls.sourceLanguage == SourceLanguage.Scala2
        prefix <- prefix
      yield QueryTypes.TermRef(prefix, value)
  end selfType

  /** A Scala 2 class's declarations as the reader decodes them: without setters, which `.tasty` files don't have, nor
    * the methods tasty-query adds, e.g. to `Predef`.
    */
  def declarations(cls: ClassSymbol)(using Context): List[TermOrTypeSymbol] =
    if cls.sourceLanguage != SourceLanguage.Scala2 then cls.declarations
    else
      cls.declarations.filter: symbol =>
        symbol.sourceLanguage == SourceLanguage.Scala2 && !(symbol.isTerm && Flags.is(symbol, Flags.accessor))

  /** `symbol` as its subclass `site` sees it, with `site`'s type arguments; a term's method type parameters or a
    * class's type parameters named like a type they bring in are renamed to the first free `<name><n>`, `n` from 1.
    */
  def seenFrom(symbol: TermOrTypeSymbol, site: ClassSymbol)(using Context): Member = symbol match
    case term: TermSymbol =>
      val seen = term.typeAsSeenFrom(site.thisType)
      val seenMember = termMember(term, seen)
      val broughtIn = prefixedNames(seenMember) -- prefixedNames(termMember(term, term.declaredType))
      if broughtIn.isEmpty then seenMember else termMember(term, uncaptured(seen, broughtIn, typeNames(seenMember)))
    case cls: ClassSymbol => seenClass(cls, site)
    case other            => member(other, _.asSeenFrom(site.thisType, other.owner))

  private def seenClass(cls: ClassSymbol, site: ClassSymbol)(using Context): Member.Class =
    def seen(tpe: QueryTypes.Type): QueryTypes.Type = tpe.asSeenFrom(site.thisType, cls.owner)
    val params = cls.typeParams
    def renamed(paramNames: List[QueryNames.TypeName], seen: QueryTypes.Type => QueryTypes.Type): Member.Class =
      val refs = paramNames.map(QueryTypes.TypeRef(cls.thisType, _))
      val renamedClass = classMember(cls, tpe => seen(ClassTypeParams.substitute(tpe, params, refs)))
      val renamedParams =
        renamedClass.typeParams.zip(paramNames).map((param, paramName) => param.copy(name = name(paramName)))
      renamedClass.copy(typeParams = renamedParams)
    // Placeholders tell its own type parameters from same-named ones `site` brings in.
    val placeholders = params.map(param => QueryNames.typeName(s"<${param.name}>"))
    val seenPlaceholders = renamed(placeholders, seen)
    val broughtIn = typeNames(seenPlaceholders) -- typeNames(renamed(placeholders, identity))
    val own = params.map(param => name(param.name))
    if !own.exists(broughtIn.contains) then classMember(cls, seen)
    else
      val (paramNames, _) = freshNames(params.map(_.name), broughtIn, used = typeNames(seenPlaceholders) ++ own)
      renamed(paramNames, seen)
  end seenClass

  /** A class parameter's alias is a method too, but its tree is a val's; Scala 2 symbols have no tree. */
  private def termMember(term: TermSymbol, methodic: QueryTypes.TypeOrMethodic)(using Context): Member =
    if term.tree.fold(term.isMethod)(_.isInstanceOf[QueryTrees.DefDef]) then
      val clauses = paramClauses(term.paramSymss, methodic)
      val isPrimaryConstructor = term.owner match
        case cls: ClassSymbol => cls.tree.exists(_.rhs.constr.symbol == term)
        case _                => false
      val written = if isPrimaryConstructor then writtenConstructorClauses(clauses) else clauses
      Member.DefDef(name(term.name), modifiers(term), written, tpe(finalResult(methodic)), line = Absent)
    else Member.ValDef(name(term.name), modifiers(term), tpe(finalResult(methodic)), line = Absent)

  /** `methodic` with its type parameters named in `broughtIn` renamed to names not in `used`. */
  private def uncaptured(methodic: QueryTypes.TypeOrMethodic, broughtIn: Set[Name], used: Set[Name])(using
      Context
  ): QueryTypes.TypeOrMethodic = methodic match
    case method: QueryTypes.MethodType =>
      method.companion(method.paramNames)(
        renamed => method.instantiateParamTypes(renamed.paramRefs),
        renamed => uncaptured(method.instantiate(renamed.paramRefs), broughtIn, used)
      )
    case poly: QueryTypes.PolyType =>
      val (paramNames, taken) = freshNames(poly.paramNames, broughtIn, used)
      QueryTypes.PolyType(paramNames)(
        renamed => poly.instantiateParamTypeBounds(renamed.paramRefs),
        renamed => uncaptured(poly.instantiate(renamed.paramRefs), broughtIn, taken)
      )
    case value: QueryTypes.Type => value

  /** `paramNames`, those in `broughtIn` renamed to the first `<name><n>` not in `used`, `n` from 1; with `used` and the
    * new names.
    */
  private def freshNames(
      paramNames: List[QueryNames.TypeName],
      broughtIn: Set[Name],
      used: Set[Name]
  ): (List[QueryNames.TypeName], Set[Name]) =
    paramNames.foldLeft((List.empty[QueryNames.TypeName], used)):
      case ((paramNames, taken), paramName) if broughtIn.contains(name(paramName)) =>
        val fresh = Iterator
          .from(1)
          .map(number => s"${name(paramName).show}$number")
          .filterNot(candidate => taken.contains(Name.Simple(candidate)))
          .next()
        (paramNames :+ QueryNames.typeName(fresh), taken + Name.Simple(fresh))
      case ((paramNames, taken), paramName) => (paramNames :+ paramName, taken)

  /** The types `member` refers to through a prefix, by name. */
  private def prefixedNames(member: Member): Set[Name] =
    memberTypes(member)
      .flatMap(parts)
      .collect:
        case Type.TypeRef(prefix, refName) if prefix != Type.NoPrefix => refName
      .toSet

  /** The names of the types and type parameters anywhere in `member`. */
  private def typeNames(member: Member): Set[Name] =
    val inner = memberTypes(member)
      .flatMap(parts)
      .flatMap:
        case Type.TypeRef(_, refName)     => Chunk(refName)
        case Type.Lambda(params, _)       => params.map(_.name)
        case Type.Refined(_, refinements) => refinements.flatMap(typeParamNames)
        case _                            => Chunk.empty
    (typeParamNames(member) ++ inner).toSet

  private def typeParamNames(member: Member): Chunk[Name] = member match
    case Member.DefDef(_, _, clauses, _, _) =>
      clauses.flatMap:
        case ParamClause.Types(params) => params.map(_.name)
        case ParamClause.Terms(_)      => Chunk.empty
    case _ => Chunk.empty

  /** The types a refinement's, a term's or a class's declaration holds. */
  private def memberTypes(member: Member): Chunk[Type] = member match
    case Member.DefDef(_, _, clauses, result, _) =>
      clauses.flatMap {
        case ParamClause.Types(params) => params.map(_.bounds)
        case ParamClause.Terms(params) => params.map(_.tpe)
      } :+ result
    case Member.ValDef(_, _, valueType, _) => Chunk(valueType)
    case Member.TypeDef(_, _, rhs, _)      => Chunk(rhs)
    case cls: Member.Class                 => cls.typeParams.map(_.bounds) ++ cls.parents

  /** `tpe` and the types in it, except in prefixes. */
  private def parts(tpe: Type): Chunk[Type] =
    val inner = tpe match
      case Type.Applied(constructor, arguments) => (constructor +: arguments).flatMap(parts)
      case Type.Bounds(low, high)               => parts(low) ++ parts(high)
      case Type.Lambda(params, result)          => params.flatMap(param => parts(param.bounds)) ++ parts(result)
      case Type.And(left, right)                => parts(left) ++ parts(right)
      case Type.Or(left, right)                 => parts(left) ++ parts(right)
      case Type.ByName(result)                  => parts(result)
      case Type.Repeated(element)               => parts(element)
      case Type.Refined(parent, refinements)    => parts(parent) ++ refinements.flatMap(memberTypes).flatMap(parts)
      case Type.Match(scrutinee, cases)         =>
        parts(scrutinee) ++ cases.flatMap(matchCase => parts(matchCase.pattern) ++ parts(matchCase.result))
      case _ => Chunk.empty
    tpe +: inner

  /** `fullName`'s segments, qualified as the reader decodes a package reference. */
  def packageName(fullName: QueryNames.PackageFullName): Name =
    fullName.path
      .map(segment => Name.Simple(segment.name): Name)
      .reduceLeftOption(Name.Qualified(_, _))
      .getOrElse(Name.Simple("_root_"))

  /** Parameter types come from the method's type, where a repeated parameter's `Seq[A] @Repeated` reads as `A*`. */
  private def paramClauses(clauses: List[ParamSymbolsClause], methodic: QueryTypes.TypeOrMethodic)(using
      Context
  ): Chunk[ParamClause] =
    (clauses, methodic) match
      case (Left(params) :: rest, method: QueryTypes.MethodType) =>
        val terms = params
          .lazyZip(method.paramTypes)
          .map: (param, paramType) =>
            TermParam(name(param.name), modifiers(param), tpe(paramType))
        ParamClause.Terms(Chunk.from(terms)) +: paramClauses(rest, method.resultType)
      // A parameter keeps its written bounds unless seen from a subclass changes them.
      case (Right(params) :: rest, poly: QueryTypes.PolyType) =>
        val typeParams = params
          .lazyZip(poly.paramNames)
          .lazyZip(poly.paramTypeBounds)
          .map: (param, paramName, paramBounds) =>
            val declared = typeParam(param)
            val seen = bounds(paramBounds)
            val kept = if seen == bounds(param.declaredBounds) then declared else declared.copy(bounds = seen)
            kept.copy(name = name(paramName))
        ParamClause.Types(Chunk.from(typeParams)) +: paramClauses(rest, poly.resultType)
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

  private def finalResult(methodic: QueryTypes.TypeOrMethodic): QueryTypes.Type = methodic match
    case method: QueryTypes.MethodType => finalResult(method.resultType)
    case poly: QueryTypes.PolyType     => finalResult(poly.resultType)
    case value: QueryTypes.Type        => value

  private def typeParam(symbol: TypeParamSymbol, seen: QueryTypes.Type => QueryTypes.Type = identity)(using
      Context
  ): TypeParam =
    val paramBounds = symbol.tree match
      case Some(tree: QueryTrees.TypeParam) => definition(tree.bounds, seen)
      case _                                => bounds(symbol.declaredBounds, seen)
    TypeParam(name(symbol.name), modifiers(symbol), paramBounds)

  /** A type definition's right-hand side; an opaque type's alias only when it has no bounds. */
  private def definition(tree: QueryTrees.TypeDefinitionTree, seen: QueryTypes.Type => QueryTypes.Type)(using
      Context
  ): Type =
    tree match
      case QueryTrees.PolyTypeDefinitionTree(params, body) =>
        Type.Lambda(Chunk.from(params).map(param => typeParam(param.symbol, seen)), definition(body, seen))
      case QueryTrees.TypeAliasDefinitionTree(alias) => tpe(seen(alias.toType))
      case QueryTrees.OpaqueTypeAliasDefinitionTree(_: QueryTrees.InferredTypeBoundsTree, alias) =>
        tpe(seen(alias.toType))
      case QueryTrees.OpaqueTypeAliasDefinitionTree(explicit, _) => bounds(explicit.toTypeBounds, seen)
      case explicit: QueryTrees.TypeBoundsTree                   => bounds(explicit.toTypeBounds, seen)
      case QueryTrees.NamedTypeBoundsTree(_, namedBounds)        => bounds(namedBounds, seen)

  private def bounds(typeBounds: QueryTypes.TypeBounds, seen: QueryTypes.Type => QueryTypes.Type = identity)(using
      Context
  ): Type =
    typeBounds match
      case QueryTypes.TypeAlias(alias)              => tpe(seen(alias))
      case QueryTypes.AbstractTypeBounds(low, high) => Type.Bounds(tpe(seen(low)), tpe(seen(high)))

  private def scalaType(typeName: String): Type =
    Type.TypeRef(Type.PackageRef(Name.Simple("scala")), Name.Simple(typeName))

  def tpe(mappable: QueryTypes.TypeMappable)(using Context): Type = mappable match
    case QueryTypes.NoPrefix                   => Type.NoPrefix
    case ref: QueryTypes.PackageRef            => Type.PackageRef(packageName(ref.symbol.fullName))
    case ref: QueryTypes.TypeRef               => Type.TypeRef(tpe(ref.prefix), name(ref.name))
    case ref: QueryTypes.TermRef               => Type.TermRef(termPrefix(ref), name(ref.name))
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

  /** tasty-query reads a pickled `this` of an external object without a prefix; the reader has its package. */
  private def termPrefix(ref: QueryTypes.TermRef)(using Context): Type = ref.prefix match
    case QueryTypes.NoPrefix =>
      ref.symbol.owner match
        case pkg: PackageSymbol => tpe(pkg.packageRef)
        case _                  => Type.NoPrefix
    case prefix => tpe(prefix)

  private def methodType(methodic: QueryTypes.TypeOrMethodic)(using Context): (Chunk[ParamClause], Type) =
    methodic match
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

  private def constant(value: QueryConstants.Constant)(using Context): Constant = value.tag match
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
      case DefaultGetterName(underlying, index) => Name.DefaultGetter(name(underlying), index)
      // Scala 2 names a wildcard's parameter, e.g. `F[_]`'s, `_$1`.
      case SimpleTypeName(s"_$$$number") if number.stripPrefix("$").toIntOption.nonEmpty =>
        Name.Unique(Absent, "_$", number.stripPrefix("$").toInt)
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

    /** A Scala 2 setter's; tasty-query clears it on getters. */
    val accessor: Long = flag("Accessor")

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
      "Open" -> Modifier.Open,
      "Artifact" -> Modifier.Artifact
    ).map((flagName, modifier) => (flag(flagName), modifier))

    def of(symbol: Symbol): Long = flagsOf.invoke(symbol).asInstanceOf[Long]

    def is(symbol: Symbol, flag: Long): Boolean = (of(symbol) & flag) != 0
  end Flags

  /** The modifiers the file records; tasty-query adds `lazy` and `final` to objects, and turns `abstract override` into
    * a flag of its own. Scala 2 flags a case companion's `apply` and `unapply` as case, which the reader drops.
    */
  private def modifiers(symbol: Symbol): Set[Modifier] =
    val flags = Flags.of(symbol)
    val read = Flags.modifiers.collect { case (flag, modifier) if (flags & flag) != 0 => modifier }.toSet
    val qualified: Set[Modifier] = symbol match
      case member: TermOrTypeSymbol =>
        member.visibility match
          case Visibility.ScopedPrivate(_) => Set(Modifier.Private, Modifier.Qualified)
          case _                           => Set.empty
      case _ => Set.empty
    val abstractOverride: Set[Modifier] =
      if (flags & Flags.absOverride) != 0 then Set(Modifier.Abstract, Modifier.Override) else Set.empty
    val implied: Set[Modifier] = if (flags & Flags.module) != 0 then Set(Modifier.Lazy, Modifier.Final) else Set.empty
    val scala2Case: Set[Modifier] = symbol match
      case term: TermSymbol if term.sourceLanguage == SourceLanguage.Scala2 && term.isMethod => Set(Modifier.Case)
      case _                                                                                 => Set.empty
    read ++ qualified ++ abstractOverride -- implied -- scala2Case
  end modifiers
end TastyQueryAdapter
