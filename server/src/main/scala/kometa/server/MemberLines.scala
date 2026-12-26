package kometa.server

import kometa.domain.{ Definition, Kind, Location, SourceLine }
import kometa.scala3.Scala213Language
import kometa.tasty.Printer
import kometa.tasty.domain.{ Member, Modifier, OwnMembers, Owner, ParamClause, TermParam }
import kyo.*

/** Lines of a Scala 2 class file's owners and their own members, which it doesn't record, from the index. */
private[server] object MemberLines:
  /** `own`, compiled from `location`, with the lines of `fullName`'s definitions there among `definitions`. */
  def fromSources(own: OwnMembers, fullName: String, location: Location, definitions: Chunk[Definition]): OwnMembers =
    val prefix = s"$fullName."
    val inFile = definitions.filter(_.location == location).distinct
    val owners =
      inFile.filter(definition => definition.name.value == fullName && Inspect.inspectedKinds.contains(definition.kind))
    val children = inFile.filter: definition =>
      val name = definition.name.value
      name.startsWith(prefix) && !name.drop(prefix.length).contains('.')
    own.copy(owners = own.owners.map: owner =>
      owners.find(sameKind(owner.definition, _)).fold(owner)(lined(owner, _, children, prefix)))

  /** `owner` with the lines of `source`, its definition, and of the `children` inside it, each named `prefix` and its
    * simple name.
    */
  private def lined(owner: Owner, source: Definition, children: Chunk[Definition], prefix: String): Owner =
    val inside = children.filter: child =>
      source.lines.first.value <= child.line.value && child.line.value <= source.lines.last.value
    val (constructors, members) = inside.partition(_.name.value == s"${prefix}this")
    val named = members.groupBy(_.name.value.drop(prefix.length))
    // The primary constructor's parameters are in the class's signature; compiled constructors are never private.
    val publicConstructors =
      (source +: constructors).filterNot(constructor => Scala213Language.isPrivateConstructor(constructor.signature))
    val constructorLines = overloadLines(owner.constructors, publicConstructors)
    // Whole-class inspect drops private members, so a public one mustn't take a private source's line.
    val memberLines = owner.members.zipWithIndex
      .groupBy((member, _) => (Printer.simpleName(member.name), member.modifiers.contains(Modifier.Private)))
      .flatMap:
        case ((name, hidden), overloads) =>
          val sources =
            named.getOrElse(name, Chunk.empty).filter(source => Scala213Language.isPrivate(source.signature) == hidden)
          overloads.map(_._2).zip(overloadLines(overloads.map(_._1), sources))
    owner.copy(
      definition = withLine(owner.definition, Present(source.line)),
      constructors = owner.constructors.zip(constructorLines).map((constructor, line) => constructor.copy(line = line)),
      members = owner.members.zipWithIndex.map((member, index) => withLine(member, memberLines(index)))
    )
  end lined

  /** The lines of `compiled`, overloads of one name, from `sources` of that name: a class or object by which it is, the
    * rest by their parameters' names, then those left in order when as many are left.
    */
  private def overloadLines(compiled: Chunk[Member], sources: Chunk[Definition]): Chunk[Maybe[SourceLine]] =
    val sourceNames = sources.map(source => Scala213Language.paramNames(source.signature))
    // A class file's class has no parameters, though its source's may.
    def matches(member: Member, source: Int): Boolean = member match
      case cls: Member.Class => sameKind(cls, sources(source))
      case _                 => sourceNames(source) == Present(paramNames(member))
    val byNames = compiled.indices.foldLeft(Map.empty[Int, Int]): (pairs, index) =>
      sources.indices
        .find(source => !pairs.valuesIterator.contains(source) && matches(compiled(index), source))
        .fold(pairs)(source => pairs + (index -> source))
    val unmatched = compiled.indices.filterNot(byNames.contains)
    val unused = sources.indices.filterNot(byNames.values.toSet.contains)
    val pairs = if unmatched.size == unused.size then byNames ++ unmatched.zip(unused) else byNames
    Chunk.from(compiled.indices).map(index => Maybe.fromOption(pairs.get(index)).map(sources(_).line))

  /** Whether `source` is an object exactly when `cls` is. */
  private def sameKind(cls: Member, source: Definition): Boolean =
    (source.kind == Kind.Object) == cls.modifiers.contains(Modifier.Object)

  /** Without context bounds' evidence parameters, which sources don't have. */
  private def paramNames(member: Member): Chunk[Chunk[String]] = member match
    case method: Member.DefDef =>
      method.paramClauses.collect:
        case ParamClause.Terms(params) if params.isEmpty || !params.forall(isEvidence) =>
          params.filterNot(isEvidence).map(_.name.show)
    case _ => Chunk.empty

  private def isEvidence(param: TermParam): Boolean = param.modifiers.contains(Modifier.Synthetic)

  private def withLine(member: Member, line: Maybe[SourceLine]): Member = member match
    case cls: Member.Class     => cls.copy(line = line)
    case alias: Member.TypeDef => alias.copy(line = line)
    case value: Member.ValDef  => value.copy(line = line)
    case method: Member.DefDef => method.copy(line = line)
end MemberLines
