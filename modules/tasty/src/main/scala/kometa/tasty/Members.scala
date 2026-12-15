package kometa.tasty

import kometa.domain.{ ModuleClasspath, ParseError }
import kometa.tasty.domain.*
import kyo.*
import scala.collection.mutable

/** The members `inspect` lists for a definition. */
object Members:
  private val constructorName = Name.Simple("<init>")
  private val packageObjectName = Name.ObjectClass(Name.Simple("package"))

  /** Ancestors whose members are left out, by full name. */
  private val filteredOwners = Set(
    "scala.Any",
    "scala.AnyRef",
    // Built into the compiler, without a .tasty file
    "scala.Matchable",
    "java.lang.Object",
    "scala.Product",
    "scala.Equals",
    "java.io.Serializable",
    // Aliases of java.io.Serializable
    "scala.Serializable",
    "scala.package.Serializable",
    // The compiler's parents for companions and case objects
    "scala.deriving.Mirror.Product",
    "scala.deriving.Mirror.Sum",
    "scala.deriving.Mirror.Singleton"
  )

  /** An artifact is compiler-generated, e.g. a super accessor. */
  private val hiddenModifiers: Set[Modifier] = Set(Modifier.Synthetic, Modifier.Artifact, Modifier.Private)

  /** A class's ancestor, as its module's classpath holds it. */
  private enum Ancestor:
    def name: String

    case Filtered(name: String)
    case NotRead(name: String)

    /** @param shown
      *   its members as [[own]] lists them
      * @param arguments
      *   its type arguments from those given to the name its subclasses use, e.g. through an alias
      */
    case Read(
        name: String,
        root: Path,
        sourcePath: Maybe[String],
        cls: Member.Class,
        shown: Chunk[Member],
        arguments: Chunk[Type] => Chunk[Type]
    )
  end Ancestor

  /** A member's name and its parameters' classes. */
  private final case class Signature(name: String, params: Chunk[Chunk[Erased]]):
    def matches(other: Signature): Boolean =
      name == other.name && params.corresponds(other.params)(_.corresponds(_)(_.matches(_)))

  /** A parameter's class; `fullName` is Absent when an alias may name it, e.g. `scala.Predef.String`. */
  private final case class Erased(name: String, fullName: Maybe[String]):
    def matches(other: Erased): Boolean =
      name == other.name && (fullName.isEmpty || other.fullName.isEmpty || fullName == other.fullName)

    def map(change: String => String): Erased = Erased(change(name), fullName.map(change))

  /** The class, trait, object or type with full name `name` in `file`, e.g. `kyo.Chunk.Indexed`, with its companion. */
  def own(file: TastyFile, name: String): Either[ParseError, OwnMembers] =
    for
      packages <- Definitions.read(file)
      sourcePath <- Definitions.sourcePath(file)
    yield OwnMembers(sourcePath, owners(packages.flatMap(named(_, name))))

  /** The classes and types in `pkg` with full name `name`, top-level ones included; for `pkg`'s name, its package
    * object.
    */
  private def named(pkg: Package, name: String): Chunk[Member] =
    if name == pkg.name then pkg.members.filter(_.name == packageObjectName)
    else
      val relative =
        if pkg.name == "<empty>" then Present(name)
        else if name.startsWith(s"${pkg.name}.") then Present(name.drop(pkg.name.length + 1))
        else Absent
      relative.fold(Chunk.empty): path =>
        val topLevel = pkg.members.flatMap:
          case holder: Member.Class if isTopLevelHolder(holder.name) => holder.members
          case _                                                     => Chunk.empty
        within(pkg.members ++ topLevel, path.split('.').toList)

  /** A source file's `$package` object, or a package object, holding its top-level definitions. */
  private def isTopLevelHolder(name: Name): Boolean = name match
    case Name.ObjectClass(Name.Simple(holder)) => holder == "package" || holder.endsWith("$package")
    case _                                     => false

  /** The classes and types in `members` named `path`'s last segment, nested in those the others name. */
  private def within(members: Chunk[Member], path: List[String]): Chunk[Member] = path match
    case Nil          => Chunk.empty
    case last :: Nil  => members.filter(isNamed(_, last))
    case next :: rest =>
      members.flatMap:
        case cls: Member.Class if isNamed(cls, next) => within(cls.members, rest)
        case _                                       => Chunk.empty

  private def isNamed(member: Member, name: String): Boolean = member match
    case _: Member.Class | _: Member.TypeDef =>
      member.name == Name.Simple(name) || member.name == Name.ObjectClass(Name.Simple(name))
    case _ => false

  private def owners(found: Chunk[Member]): Chunk[Owner] =
    val companion = found.collect { case cls: Member.Class if isObject(cls) => cls }.take(1)
    val companionMembers = companion.flatMap(_.members.filter(isShown))
    val (main, companionRest) = found
      .collectFirst:
        case cls: Member.Class if !isObject(cls) =>
          (Chunk(Owner(cls, constructors(cls), cls.members.filter(isShown))), companionMembers)
        case tpe: Member.TypeDef =>
          val (extensions, rest) = companionMembers.partition(extendsType(_, tpe.name))
          (Chunk(Owner(tpe, Chunk.empty, extensions)), rest)
      .getOrElse((Chunk.empty, companionMembers))
    main ++ companion.map(Owner(_, Chunk.empty, companionRest))

  private def isObject(cls: Member.Class): Boolean = cls.modifiers.contains(Modifier.Object)

  /** What `owner` inherits, by ancestor in Scala's linearization order, nearest first, at most `limit` members in all.
    * A member is left out when a nearer class declares one with its name and parameter classes, as `owner` sees them.
    */
  def inherited(owner: Owner, module: ModuleClasspath, limit: Int)(using
      Frame
  ): Chunk[Inherited] < (Sync & Abort[FileSystemException | ParseError]) =
    owner.definition match
      case cls: Member.Class =>
        val parents = parentNames(cls)
        ancestors(parents, module).map: read =>
          capped(linearization(parents, read), cls, seenFrom(cls.parents, read), limit)
      case _ => Chunk.empty

  /** Every ancestor of `parents`, by the name its subclasses give it. */
  private def ancestors(parents: Chunk[String], module: ModuleClasspath)(using
      Frame
  ): Map[String, Ancestor] < (Sync & Abort[FileSystemException | ParseError]) =
    Loop(parents.toList, Map.empty[String, Ancestor]): (pending, read) =>
      pending match
        case Nil                                 => Loop.done(read)
        case name :: rest if read.contains(name) => Loop.continue(rest, read)
        case name :: rest                        =>
          ancestor(name, module).map: found =>
            val parents = found match
              case Ancestor.Read(_, _, _, cls, _, _) => parentNames(cls).toList
              case _                                 => Nil
            Loop.continue(parents ++ rest, read.updated(name, found))

  /** The class `name` names, through type aliases, e.g. `scala.collection.immutable.Seq` for `scala.package.Seq`. */
  private def ancestor(name: String, module: ModuleClasspath)(using
      Frame
  ): Ancestor < (Sync & Abort[FileSystemException | ParseError]) =
    if filteredOwners.contains(name) then Ancestor.Filtered(name)
    else
      Lookup
        .parent(name, module)
        .map:
          case Absent         => Ancestor.NotRead(name)
          case Present(found) =>
            Abort
              .get(own(found.file, name))
              .map: members =>
                members.owners.headOption match
                  case Some(Owner(cls: Member.Class, _, shown)) if !isObject(cls) =>
                    Ancestor.Read(name, found.root, members.sourcePath, cls, shown, arguments = identity)
                  case Some(Owner(Member.TypeDef(_, _, rhs, _), _, _)) =>
                    aliased(rhs) match
                      case Present(target) =>
                        ancestor(target, module).map:
                          case read: Ancestor.Read =>
                            read.copy(arguments = supplied => read.arguments(aliasArguments(rhs, supplied)))
                          case other => other
                      case Absent => Ancestor.NotRead(name)
                  case _ => Ancestor.NotRead(name)

  private def aliased(rhs: Type): Maybe[String] = rhs match
    case Type.Lambda(_, result) => fullName(result)
    case alias                  => fullName(alias)

  /** The type arguments alias `rhs` gives its class for `supplied`, e.g. `Version` for `[T] =>> Ordered[T]`. */
  private def aliasArguments(rhs: Type, supplied: Chunk[Type]): Chunk[Type] = rhs match
    case Type.Lambda(params, result) =>
      typeArguments(result).map(substitute(_, params.map(_.name).zip(supplied).toMap))
    case alias => typeArguments(alias)

  private def typeArguments(tpe: Type): Chunk[Type] = tpe match
    case Type.Applied(_, arguments) => arguments
    case _                          => Chunk.empty

  private def parentNames(cls: Member.Class): Chunk[String] = cls.parents.flatMap(fullName(_).toChunk)

  /** Each read ancestor's type parameters as the class extending `parents` sees them, by the ancestor's name. */
  private def seenFrom(parents: Chunk[Type], ancestors: Map[String, Ancestor]): Map[String, Map[Name, Type]] =
    def visit(
        parents: Chunk[Type],
        outer: Map[Name, Type],
        seen: Map[String, Map[Name, Type]]
    ): Map[String, Map[Name, Type]] =
      parents.foldLeft(seen): (seen, parent) =>
        fullName(parent).toOption.flatMap(ancestors.get) match
          case Some(read: Ancestor.Read) if !seen.contains(read.name) =>
            val supplied = read.arguments(typeArguments(parent).map(substitute(_, outer)))
            val own = read.cls.typeParams.map(_.name).zip(supplied).toMap
            visit(read.cls.parents, own, seen.updated(read.name, own))
          case _ => seen
    visit(parents, Map.empty, Map.empty)

  /** `tpe` with the type parameters `arguments` names replaced. */
  private def substitute(tpe: Type, arguments: Map[Name, Type]): Type = tpe match
    case Type.TypeRef(Type.NoPrefix | Type.This(_), name) => arguments.getOrElse(name, tpe)
    case Type.Applied(constructor, applied)               =>
      Type.Applied(substitute(constructor, arguments), applied.map(substitute(_, arguments)))
    case Type.ByName(result)               => Type.ByName(substitute(result, arguments))
    case Type.Repeated(element)            => Type.Repeated(substitute(element, arguments))
    case Type.Refined(parent, refinements) => Type.Refined(substitute(parent, arguments), refinements)
    case other                             => other

  /** The full name of the class or alias `tpe` applies, e.g. `scala.package.Seq` for `Seq[A]`; Absent if local. */
  private def fullName(tpe: Type): Maybe[String] = tpe match
    case Type.Applied(constructor, _) => fullName(constructor)
    case Type.TypeRef(prefix, name)   => qualifier(prefix).map(path => (path :+ simpleName(name)).mkString("."))
    case _                            => Absent

  /** A prefix's segments, e.g. `scala.deriving.Mirror` for `Mirror.this`. */
  private def qualifier(prefix: Type): Maybe[Chunk[String]] = prefix match
    case Type.PackageRef(Name.Simple("_root_" | "<empty>")) => Present(Chunk.empty)
    case Type.PackageRef(name)                              => Present(Chunk(name.show))
    case Type.TermRef(inner, name)                          => qualifier(inner).map(_ :+ name.show)
    case Type.This(Type.TypeRef(inner, name))               => qualifier(inner).map(_ :+ simpleName(name))
    case _                                                  => Absent

  private def simpleName(name: Name): String = name match
    case Name.ObjectClass(underlying) => underlying.show
    case other                        => other.show

  /** Scala's linearization of a class extending `parents`, without the class: nearest first, each ancestor once. */
  private def linearization(parents: Chunk[String], ancestors: Map[String, Ancestor]): Chunk[Ancestor] =
    val known = mutable.Map.empty[String, Chunk[Ancestor]]
    // A later parent's ancestors come first; an ancestor of several parents takes its place in the leftmost.
    def merged(parents: Chunk[String]): Chunk[Ancestor] =
      parents
        .flatMap(name => Chunk.from(ancestors.get(name)))
        .foldLeft(Chunk.empty[Ancestor]): (earlier, parent) =>
          val placed = earlier.map(_.name).toSet
          of(parent).filterNot(ancestor => placed.contains(ancestor.name)) ++ earlier
    def of(ancestor: Ancestor): Chunk[Ancestor] = ancestor match
      case read: Ancestor.Read =>
        known.getOrElseUpdate(read.name, read +: merged(parentNames(read.cls)))
      case other => Chunk(other)
    merged(parents)

  /** `linearization`'s members, without the filtered ancestors and the overridden members, up to `limit`. */
  private def capped(
      linearization: Chunk[Ancestor],
      cls: Member.Class,
      seenFrom: Map[String, Map[Name, Type]],
      limit: Int
  ): Chunk[Inherited] =
    val start = (cls.members.map(signature(_, Map.empty)), limit, Chunk.empty[Inherited])
    val (_, _, inherited) = linearization.foldLeft(start):
      case ((declared, remaining, inherited), Ancestor.Read(name, root, sourcePath, parent, shown, _)) =>
        val arguments = seenFrom.getOrElse(name, Map.empty)
        val fresh = shown.filterNot(member => declared.exists(signature(member, arguments).matches))
        val listed = fresh.take(remaining)
        val from =
          if fresh.isEmpty then Chunk.empty
          else Chunk(Inherited.From(name, root, sourcePath, listed, hidden = fresh.size - listed.size))
        (declared ++ parent.members.map(signature(_, arguments)), remaining - listed.size, inherited ++ from)
      case ((declared, remaining, inherited), Ancestor.NotRead(name)) =>
        (declared, remaining, inherited :+ Inherited.NotRead(name))
      case (state, Ancestor.Filtered(_)) => state
    inherited
  end capped

  /** `member`'s signature with the type parameters `arguments` names replaced; an override's matches it. */
  private def signature(member: Member, arguments: Map[Name, Type]): Signature =
    val params = member match
      case Member.DefDef(_, _, clauses, _, _) =>
        clauses.collect:
          case ParamClause.Terms(params) => params.map(param => erased(substitute(param.tpe, arguments)))
      case _ => Chunk.empty
    Signature(member.name.show, params)

  /** `tpe`'s class, `?` for a type parameter: an override may rename those. */
  private def erased(tpe: Type): Erased = tpe match
    case Type.Applied(constructor, _)                                                 => erased(constructor)
    case Type.ByName(result)                                                          => erased(result).map("=> " + _)
    case Type.Repeated(element)                                                       => erased(element).map(_ + "*")
    case Type.Refined(parent, _)                                                      => erased(parent)
    case Type.TypeRef(prefix @ Type.This(Type.TypeRef(_, _: Name.ObjectClass)), name) => named(prefix, name.show)
    case Type.TypeRef(Type.NoPrefix | Type.This(_), _)                                => Erased("?", Absent)
    // Capture checking's, e.g. `ImpureFunction1`, erase to `Function1`.
    case Type.TypeRef(prefix @ Type.PackageRef(Name.Simple("scala")), Name.Simple(name)) =>
      named(prefix, name.stripPrefix("Impure"))
    case Type.TypeRef(prefix, name) => named(prefix, name.show)
    case other                      => Erased(Printer.tpe(other), Absent)

  private def named(prefix: Type, name: String): Erased =
    val path = qualifier(prefix).filter(segments => !segments.exists(isAliasHolder))
    Erased(name, path.map(segments => (segments :+ name).mkString(".")))

  /** Scala's default aliases live in `scala.Predef` and `scala.package`, top-level ones in `$package` objects. */
  private def isAliasHolder(segment: String): Boolean =
    segment == "Predef" || segment == "package" || segment.endsWith("$package")

  private def constructors(cls: Member.Class): Chunk[Member.DefDef] =
    cls.members.collect:
      case constructor @ Member.DefDef(name, modifiers, clauses, _, _)
          if name == constructorName && !modifiers.contains(Modifier.Private) &&
            (!cls.modifiers.contains(Modifier.Trait) || clauses.exists(hasTerms)) =>
        constructor

  private def hasTerms(clause: ParamClause): Boolean = clause match
    case ParamClause.Terms(params) => params.nonEmpty
    case ParamClause.Types(_)      => false

  /** An object's val is left out for its class. */
  private def isShown(member: Member): Boolean =
    val hidden = member match
      case Member.ValDef(_, modifiers, _, _)                          => modifiers.contains(Modifier.Object)
      case Member.DefDef(name, _, _, _, _) if name == constructorName => true
      case Member.DefDef(Name.DefaultGetter(_, _), _, _, _, _)        => true
      case _                                                          => false
    !hidden && member.modifiers.intersect(hiddenModifiers).isEmpty

  /** Whether `member` is an extension method on type `name`, e.g. `extension [A](self: Maybe[A])` on `Maybe`. */
  private def extendsType(member: Member, name: Name): Boolean = member match
    case Member.DefDef(_, modifiers, clauses, _, _) if modifiers.contains(Modifier.Extension) =>
      val receiver = clauses.collectFirst:
        case ParamClause.Terms(params) if !params.exists(_.modifiers.contains(Modifier.Given)) => params.headOption
      receiver.flatten.exists(param => typeName(param.tpe).contains(name))
    case _ => false

  private def typeName(tpe: Type): Maybe[Name] = tpe match
    case Type.TypeRef(_, name)        => Present(name)
    case Type.Applied(constructor, _) => typeName(constructor)
    case _                            => Absent
end Members
