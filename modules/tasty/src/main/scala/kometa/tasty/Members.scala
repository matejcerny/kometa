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
  private[tasty] val filteredOwners = Set(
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

  private val hiddenModifiers: Set[Modifier] = Set(Modifier.Private, Modifier.Synthetic)

  /** A class's ancestor, as its module's classpath holds it. */
  private enum Ancestor:
    def name: String

    case Filtered(name: String)
    case NotRead(name: String)

    /** @param arguments
      *   its type arguments from those given to the name its subclasses use, e.g. through an alias
      */
    case Read(
        name: String,
        root: Path,
        sourcePath: Maybe[String],
        cls: Member.Class,
        arguments: Chunk[Type] => Chunk[Type]
    )
  end Ancestor

  /** The class, trait, object or type with full name `name` in `file`, e.g. `kyo.Chunk.Indexed`, with its companion;
    * with private and compiler-generated members, e.g. a case class's `copy`, when `includeHidden`.
    */
  def own(file: CompiledFile, name: String, includeHidden: Boolean): Either[ParseError, OwnMembers] =
    val decoded = file match
      case CompiledFile.Tasty(tasty) =>
        Definitions.read(tasty).flatMap(packages => Definitions.sourcePath(tasty).map(packages -> _))
      case CompiledFile.Scala2(pickle, sourceFile) => PickleDefinitions.read(pickle).map(_ -> sourceFile)
    decoded.map((packages, sourcePath) =>
      OwnMembers(sourcePath, owners(packages.flatMap(named(_, name)), includeHidden))
    )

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

  private def owners(found: Chunk[Member], includeHidden: Boolean): Chunk[Owner] =
    val companion = found.collect { case cls: Member.Class if isObject(cls) => cls }.take(1)
    val companionMembers = companion.flatMap(_.members.filter(isShown(_, includeHidden)))
    val (main, companionRest) = found
      .collectFirst:
        case cls: Member.Class if !isObject(cls) =>
          (Chunk(Owner(cls, constructors(cls), cls.members.filter(isShown(_, includeHidden)))), companionMembers)
        case tpe: Member.TypeDef =>
          val (extensions, rest) = companionMembers.partition(extendsType(_, tpe.name))
          (Chunk(Owner(tpe, Chunk.empty, extensions)), rest)
      .getOrElse((Chunk.empty, companionMembers))
    main ++ companion.map(Owner(_, Chunk.empty, companionRest))

  private def isObject(cls: Member.Class): Boolean = cls.modifiers.contains(Modifier.Object)

  /** What `owner`, with full name `name`, inherits, by ancestor in Scala's linearization order, nearest first, at most
    * `limit` members in all, each as `owner` sees it, `private[x]` and compiler-generated ones when `includeHidden`. A
    * member is left out when a nearer class declares one that [[hides]] it.
    */
  def inherited(owner: Owner, name: String, module: ModuleClasspath, limit: Int, includeHidden: Boolean)(using
      Frame
  ): Chunk[Inherited] < (Sync & Abort[FileSystemException | ParseError]) =
    owner.definition match
      case cls: Member.Class =>
        val parents = parentNames(cls)
        val self = Type.This(Type.TypeRef(Type.NoPrefix, cls.name))
        // The self type's classes are read for merging only, not listed.
        ancestors(parents ++ selfParts(cls).flatMap(fullName(_).toChunk), module, Map.empty).map: read =>
          ancestors(enclosing(cls, read), module, read).map: withEnclosing =>
            // Merging tells subtypes by the classes type arguments and bounds name too.
            ancestors(referenced(name, cls, withEnclosing), module, withEnclosing).map: known =>
              val linearized = linearization(parents, known)
              capped(linearized, cls, seenFrom(Merge(name, cls, known), linearized, self), limit, includeHidden)
      case _ => Chunk.empty

  /** `known` with the classes `classes` name and their ancestors, each by the name its subclasses give it. */
  private def ancestors(classes: Chunk[String], module: ModuleClasspath, known: Map[String, Ancestor])(using
      Frame
  ): Map[String, Ancestor] < (Sync & Abort[FileSystemException | ParseError]) =
    Loop(classes.toList, known): (pending, read) =>
      pending match
        case Nil                                 => Loop.done(read)
        case name :: rest if read.contains(name) => Loop.continue(rest, read)
        case name :: rest                        =>
          ancestor(name, module).map: found =>
            val parents = found match
              case Ancestor.Read(_, _, _, cls, _) => parentNames(cls).toList
              case _                              => Nil
            Loop.continue(parents ++ rest, read.updated(name, found))

  /** The class `name` names, through type aliases, e.g. `scala.collection.immutable.Seq` for `scala.package.Seq`, and
    * through the class it's nested in, e.g. `scala.collection.MapOps.GenKeySet` for
    * `scala.collection.SortedMapOps.GenKeySet`.
    */
  private def ancestor(name: String, module: ModuleClasspath)(using
      Frame
  ): Ancestor < (Sync & Abort[FileSystemException | ParseError]) =
    declared(name, module, undeclared = inheritedNested(name, module))

  /** The class `name` names, through type aliases; `undeclared` when the file that would declare it doesn't. */
  private def declared(
      name: String,
      module: ModuleClasspath,
      undeclared: => Ancestor < (Sync & Abort[FileSystemException | ParseError])
  )(using Frame): Ancestor < (Sync & Abort[FileSystemException | ParseError]) =
    if filteredOwners.contains(name) then Ancestor.Filtered(name)
    else
      lookedUp(name, module).map:
        case Absent                    => Ancestor.NotRead(name)
        case Present((found, members)) =>
          members.owners.headOption match
            case Some(Owner(cls: Member.Class, _, _)) if !isObject(cls) =>
              Ancestor.Read(name, found.root, members.sourcePath, cls, arguments = identity)
            case Some(Owner(Member.TypeDef(_, _, rhs, _), _, _)) =>
              aliased(rhs) match
                // An alias with its target's full name, e.g. a class's for its companion's class.
                case Present(target) if target != name =>
                  ancestor(target, module).map:
                    case read: Ancestor.Read =>
                      read.copy(arguments = supplied => read.arguments(aliasArguments(rhs, supplied)))
                    case other => other
                case _ => Ancestor.NotRead(name)
            case Some(_) => Ancestor.NotRead(name)
            case None    => undeclared

  /** `name`'s members on `module`'s classpath, as `declaring` finds them. */
  private def lookedUp(name: String, module: ModuleClasspath)(using
      Frame
  ): Maybe[(FoundTasty, OwnMembers)] < (Sync & Abort[FileSystemException | ParseError]) =
    declaring(name, includeHidden = false)(Lookup.parent(name, module, _))

  /** `name`'s members from the first file `find` finds that declares it, else empty ones when no file it finds does: an
    * earlier root may hold only an enclosing package object. `find` searches the roots after the one it's given.
    */
  def declaring(name: String, includeHidden: Boolean)(
      find: Maybe[Path] => Maybe[FoundTasty] < (Sync & Abort[FileSystemException | ParseError])
  )(using Frame): Maybe[(FoundTasty, OwnMembers)] < (Sync & Abort[FileSystemException | ParseError]) =
    def after(root: Maybe[Path]): Maybe[(FoundTasty, OwnMembers)] < (Sync & Abort[FileSystemException | ParseError]) =
      find(root).map:
        case Absent         => Absent
        case Present(found) =>
          Abort
            .get(own(found.file, name, includeHidden))
            .map: members =>
              if members.owners.nonEmpty then Present((found, members))
              else after(Present(found.root)).map(_.orElse(Present((found, members))))
    after(root = Absent)

  /** Class `Outer.Inner` that object or class `Outer` inherits, the object's first: from its nearest ancestor declaring
    * `Inner`, else from a class of its self type, e.g. `self: ProcessBuilder.type =>`.
    */
  private def inheritedNested(name: String, module: ModuleClasspath)(using
      Frame
  ): Ancestor < (Sync & Abort[FileSystemException | ParseError]) =
    val dot = name.lastIndexOf('.')
    if dot < 0 then Ancestor.NotRead(name)
    else
      val outer = name.take(dot)
      val inner = name.drop(dot + 1)
      def inheritedBy(cls: Member.Class): Maybe[Ancestor] < (Sync & Abort[FileSystemException | ParseError]) =
        val parents = parentNames(cls)
        ancestors(parents, module, known = Map.empty).map: read =>
          val declaring = linearization(parents, read).collect:
            case ancestor: Ancestor.Read if ancestor.cls.members.exists(isNamed(_, inner)) => ancestor.name
          Kyo.findFirst(declaring ++ selfParts(cls).flatMap(classNames)): candidate =>
            // A self type's class isn't searched further: self types may refer to each other.
            declared(s"$candidate.$inner", module, undeclared = Ancestor.NotRead(name)).map:
              case found: Ancestor.Read => Present(found)
              case _                    => Absent
      objectNamed(outer, module).map: obj =>
        ancestor(outer, module).map: outerClass =>
          // The object first: its class may extend `Outer.Inner` itself.
          val classes = outerClass match
            case read: Ancestor.Read => obj.toChunk :+ read.cls
            case _                   => obj.toChunk
          Kyo.findFirst(classes)(inheritedBy).map(_.getOrElse(Ancestor.NotRead(name)))
    end if
  end inheritedNested

  /** The object with full name `name`. */
  private def objectNamed(name: String, module: ModuleClasspath)(using
      Frame
  ): Maybe[Member.Class] < (Sync & Abort[FileSystemException | ParseError]) =
    lookedUp(name, module).map:
      _.flatMap: (_, members) =>
        Maybe.fromOption(members.owners.collectFirst:
          case Owner(cls: Member.Class, _, _) if isObject(cls) => cls)

  /** The classes and objects `tpe` is made of, e.g. `scala.sys.process.ProcessBuilder` for `ProcessBuilder.type`. */
  private def classNames(tpe: Type): Chunk[String] = tpe match
    case Type.And(left, right) => classNames(left) ++ classNames(right)
    case Type.TermRef(_, _)    => qualifier(tpe).map(_.mkString(".")).toChunk
    case other                 => fullName(other).toChunk

  private def aliased(rhs: Type): Maybe[String] = rhs match
    case Type.Lambda(_, result) => fullName(result)
    case alias                  => fullName(alias)

  /** The type arguments alias `rhs` gives its class for `supplied`, e.g. `Version` for `[T] =>> Ordered[T]`. */
  private def aliasArguments(rhs: Type, supplied: Chunk[Type]): Chunk[Type] = rhs match
    case Type.Lambda(params, result) => typeArguments(result).map(substitute(_, parameters(params, supplied)))
    case alias                       => typeArguments(alias)

  private def typeArguments(tpe: Type): Chunk[Type] = tpe match
    case Type.Applied(_, arguments) => arguments
    case _                          => Chunk.empty

  private def parentNames(cls: Member.Class): Chunk[String] = parents(cls).flatMap(fullName(_).toChunk)

  /** `cls`'s parents, applied type lambdas reduced: `NumericRange[T]` for `([T] =>> NumericRange[T])[T]`. */
  private def parents(cls: Member.Class): Chunk[Type] = cls.parents.map(substitute(_, PartialFunction.empty))

  /** The classes whose `this` prefixes a parent of `cls` or of its read `ancestors`, e.g.
    * `scala.collection.immutable.SortedMapOps` for `SortedMapOps.this.LazyKeySortedSet`.
    */
  private def enclosing(cls: Member.Class, ancestors: Map[String, Ancestor]): Chunk[String] =
    val classes = cls +: Chunk.from(ancestors.values).collect { case read: Ancestor.Read => read.cls }
    classes.flatMap(parents(_).flatMap(prefixClass(_).toChunk)).distinct

  /** The class whose `this` prefixes the class `tpe` applies, not an object's. */
  private def prefixClass(tpe: Type): Maybe[String] = tpe match
    case Type.Applied(constructor, _)                                        => prefixClass(constructor)
    case Type.TypeRef(Type.This(outer @ Type.TypeRef(_, Name.Simple(_))), _) => fullName(outer)
    case _                                                                   => Absent

  /** The types `cls`'s self type intersects; none for an object's. */
  private def selfParts(cls: Member.Class): Chunk[Type] =
    if isObject(cls) then Chunk.empty else cls.selfType.toChunk.flatMap(intersected)

  private def intersected(tpe: Type): Chunk[Type] = tpe match
    case Type.And(left, right) => intersected(left) ++ intersected(right)
    case other                 => Chunk(other)

  /** The types that the parents' type arguments and the type parameter bounds of `cls`, named `name`, and its read
    * `ancestors` refer to, but for their type parameters.
    */
  private def referenced(name: String, cls: Member.Class, ancestors: Map[String, Ancestor]): Chunk[String] =
    val classes = Chunk.from(ancestors.values).collect { case read: Ancestor.Read => read.name -> read.cls }
      :+ (name -> cls)
    val params = classes.flatMap((owner, cls) => cls.typeParams.map(param => s"$owner.${param.name.show}")).toSet
    classes
      .flatMap((_, cls) => parents(cls).flatMap(typeArguments) ++ cls.typeParams.map(_.bounds))
      .flatMap(tpe => Chunk.from(typeRefs(tpe)).flatMap(fullName(_).toChunk))
      .filterNot(params.contains)
      .distinct

  /** How the inspected class, with `this` type `self`, sees each read ancestor's types in `linearization`, by its name.
    * A wildcard argument leaves its parameter as it is; conflicting ones leave the ancestor's types as they are.
    */
  private def seenFrom(
      merge: Merge,
      linearization: Chunk[Ancestor],
      self: Type
  ): Map[String, PartialFunction[Type, Type]] =
    linearization
      .collect:
        case read: Ancestor.Read =>
          val replace = merge
            .arguments(read)
            .fold(PartialFunction.empty[Type, Type]): arguments =>
              classParams(read, arguments).orElse:
                case Type.This(cls) if fullName(cls) == Present(read.name) => self
          read.name -> replace.orElse(merge.enclosingParams(read))
      .toMap

  /** Each ancestor's type arguments as class `cls`, named `inspected`, sees them: merged over the paths to it, by
    * parameter and its variance, with subtyping told from names only.
    */
  private final class Merge(inspected: String, cls: Member.Class, ancestors: Map[String, Ancestor]):
    private val read: Map[String, Ancestor.Read] = ancestors.values.collect { case found: Ancestor.Read =>
      found.name -> found
    }.toMap
    private val derivedCache = mutable.Map.empty[String, Set[String]]
    private val mergedCache = mutable.Map.empty[(String, String), Maybe[Chunk[Type]]]
    private val enclosingCache = mutable.Map.empty[(String, String), Maybe[Chunk[Type]]]
    private lazy val inspectedBases: Set[String] =
      parentNames(cls).toSet.flatMap(parent => derived(realName(parent))) + inspected

    /** `ancestor`'s type arguments in `cls`'s terms, its self type's view merged with its parents'; Absent when an
      * invariant one's paths disagree.
      */
    def arguments(ancestor: Ancestor.Read): Maybe[Chunk[Type]] = view(cls, ancestor)

    /** The type parameters of the class enclosing nested `ancestor`, as `cls` sees them: from the first class prefixing
      * one of its parents that derives from it, e.g. `SortedMapOps.this.K` for `MapOps.this.K`.
      */
    def enclosingParams(ancestor: Ancestor.Read): PartialFunction[Type, Type] =
      enclosingName(ancestor.name).fold(PartialFunction.empty): declaring =>
        val outer = parents(cls)
          .flatMap(prefixClass(_).toChunk)
          .map(realName)
          .find: outer =>
            outer != declaring && derived(outer).contains(declaring)
        Maybe.fromOption(outer).fold(PartialFunction.empty)(outerParams(_, declaring))

    /** `ancestor`'s type arguments in `of`'s terms: its self type's view merged with its parents'. */
    private def view(of: Member.Class, ancestor: Ancestor.Read): Maybe[Chunk[Type]] =
      (merged(ancestor, selfParts(of)), merged(ancestor, parents(of))) match
        case (Present(self), Present(parents)) => combined(ancestor.cls.typeParams, self, parents)
        case (Absent, parents)                 => parents
        case (self, _)                         => self

    /** Replaces the type parameters of class `declaring` by its type arguments as class `outer` sees them. */
    private def outerParams(outer: String, declaring: String): PartialFunction[Type, Type] =
      (read.get(outer), read.get(declaring)) match
        case (Some(outerClass), Some(declaringClass)) =>
          enclosingCache
            .getOrElseUpdate((outer, declaring), view(outerClass.cls, declaringClass))
            .fold(PartialFunction.empty)(classParams(declaringClass, _))
        case _ => PartialFunction.empty

    /** `ancestor`'s type arguments in the terms of the class extending `parents`, merged left to right. */
    private def merged(ancestor: Ancestor.Read, parents: Chunk[Type]): Maybe[Chunk[Type]] =
      if ancestor.cls.typeParams.isEmpty then Present(Chunk.empty)
      else
        parents.foldLeft(Absent: Maybe[Chunk[Type]]): (merged, parent) =>
          (merged, through(ancestor, parent)) match
            case (Present(left), Present(right)) => combined(ancestor.cls.typeParams, left, right)
            case (Absent, right)                 => right
            case (left, _)                       => left

    /** `ancestor`'s type arguments through `parent`, in its subclass's terms; Absent when it doesn't derive from it. A
      * parent nested in another class than its prefix's sees that class's type parameters from its prefix.
      */
    private def through(ancestor: Ancestor.Read, parent: Type): Maybe[Chunk[Type]] =
      fullName(parent).toOption.flatMap(ancestors.get) match
        case Some(found: Ancestor.Read) =>
          val supplied = found.arguments(typeArguments(parent))
          if found.name == ancestor.name then Present(supplied)
          else if derived(found.name).contains(ancestor.name) then
            val outer = (prefixClass(parent).map(realName), enclosingName(found.name)) match
              case (Present(outer), Present(declaring)) if outer != declaring => outerParams(outer, declaring)
              case _                                                          => PartialFunction.empty[Type, Type]
            val replace = classParams(found, supplied).orElse(outer)
            mergedCache
              .getOrElseUpdate((ancestor.name, found.name), merged(ancestor, parents(found.cls)))
              .map(_.map(substitute(_, replace)))
          else Absent
        case _ => Absent

    /** `left` and `right` merged by each of `params`' variance; Absent when an invariant one's differ. */
    private def combined(params: Chunk[TypeParam], left: Chunk[Type], right: Chunk[Type]): Maybe[Chunk[Type]] =
      val arguments = params
        .zip(left)
        .zip(right)
        .map:
          case ((param, first), second) =>
            if param.modifiers.contains(Modifier.Covariant) then Present(meet(first, second))
            else if param.modifiers.contains(Modifier.Contravariant) then Present(join(first, second))
            else Maybe.when(sameArgument(first, second))(first)
      Maybe.when(arguments.forall(_.nonEmpty))(arguments.flatMap(_.toChunk))

    /** The narrower of `first` and `second`, else both; a wildcard's bounds narrowed. */
    private def meet(first: Type, second: Type): Type = (first, second) match
      case (first: Type.Bounds, second: Type.Bounds) => narrower(first, second)
      case (wildcard: Type.Bounds, tpe)              => within(wildcard, tpe)
      case (tpe, wildcard: Type.Bounds)              => within(wildcard, tpe)
      case _                                         =>
        if conforms(first, second) then first else if conforms(second, first) then second else Type.And(first, second)

    /** The wider of `first` and `second`, else either; a wildcard's bounds widened. */
    private def join(first: Type, second: Type): Type = (first, second) match
      case (first: Type.Bounds, second: Type.Bounds) => wider(first, second)
      case (wildcard: Type.Bounds, tpe)              => wider(wildcard, Type.Bounds(tpe, tpe))
      case (tpe, wildcard: Type.Bounds)              => wider(wildcard, Type.Bounds(tpe, tpe))
      case _                                         =>
        if conforms(second, first) then first else if conforms(first, second) then second else Type.Or(first, second)

    private def within(wildcard: Type.Bounds, tpe: Type): Type =
      if contains(wildcard, Type.Bounds(tpe, tpe)) then tpe else narrower(wildcard, Type.Bounds(tpe, tpe))

    private def narrower(first: Type.Bounds, second: Type.Bounds): Type.Bounds =
      if contains(first, second) then second
      else if contains(second, first) then first
      else Type.Bounds(Type.Or(first.low, second.low), Type.And(first.high, second.high))

    private def wider(first: Type.Bounds, second: Type.Bounds): Type.Bounds =
      if contains(first, second) then first
      else if contains(second, first) then second
      else Type.Bounds(Type.And(first.low, second.low), Type.Or(first.high, second.high))

    private def contains(outer: Type.Bounds, inner: Type.Bounds): Boolean =
      conforms(outer.low, inner.low) && conforms(inner.high, outer.high)

    private def sameArgument(first: Type, second: Type): Boolean = (first, second) match
      case (first: Type.Bounds, second: Type.Bounds) => same(first.low, second.low) && same(first.high, second.high)
      case (_: Type.Bounds, _) | (_, _: Type.Bounds) => false
      case _                                         => same(first, second)

    /** Whether `sub` is a subtype of `sup`, as far as their class names tell. */
    private def conforms(sub: Type, sup: Type): Boolean = reducedConforms(etaReduced(sub), etaReduced(sup))

    private def reducedConforms(sub: Type, sup: Type): Boolean =
      def split: Boolean = sup match
        case Type.And(left, right) => conforms(sub, left) && conforms(sub, right)
        case Type.Or(left, right)  => conforms(sub, left) || conforms(sub, right)
        case _                     => false
      same(sub, sup) || fullName(sub) == Present("scala.Nothing") || fullName(sup) == Present("scala.Any") || split ||
      ((sub, sup) match
        case (Type.And(left, right), _)           => conforms(left, sup) || conforms(right, sup)
        case (Type.Or(left, right), _)            => conforms(left, sup) && conforms(right, sup)
        case (sub: Type.Lambda, sup: Type.Lambda) => aligned(sub, sup).exists(conforms(sub.result, _))
        case _                                    => upperBound(sub).exists(conforms(_, sup)) || derives(sub, sup))

    /** Whether the classes `sub` and `sup` apply are the same or the first derives from the second; the same one's type
      * arguments must conform.
      */
    private def derives(sub: Type, sup: Type): Boolean =
      val bases =
        if isInspected(sub) then inspectedBases else fullName(sub).fold(Set.empty)(name => derived(realName(name)))
      fullName(sup).exists(name => bases.contains(realName(name))) &&
      (fullName(sub).map(realName) != fullName(sup).map(realName) || argumentsConform(sub, sup))

    /** Whether the type arguments of `sub` and `sup`, applying the same class, conform by its parameters' variance; an
      * unread class's must be the same. A bare constructor, e.g. from an [[upperBound]], has none to compare.
      */
    private def argumentsConform(sub: Type, sup: Type): Boolean =
      if typeArguments(sub).isEmpty || typeArguments(sup).isEmpty then true
      else
        val params =
          if isInspected(sup) then cls.typeParams
          else fullName(sup).toOption.flatMap(name => read.get(realName(name))).fold(Chunk.empty)(_.cls.typeParams)
        val (subArguments, supArguments) = (classArguments(sub), classArguments(sup))
        if params.size != supArguments.size then subArguments.corresponds(supArguments)(sameArgument)
        else
          subArguments.size == supArguments.size &&
          params
            .zip(subArguments)
            .zip(supArguments)
            .forall:
              case ((param, subArgument), supArgument) => argumentConforms(param, subArgument, supArgument)

    /** `tpe`'s type arguments for the class it applies, through an alias. */
    private def classArguments(tpe: Type): Chunk[Type] = fullName(tpe).toOption.flatMap(ancestors.get) match
      case Some(found: Ancestor.Read) => found.arguments(typeArguments(tpe))
      case _                          => typeArguments(tpe)

    private def argumentConforms(param: TypeParam, sub: Type, sup: Type): Boolean = (sub, sup) match
      case (sub: Type.Bounds, sup: Type.Bounds) => contains(sup, sub)
      case (_, sup: Type.Bounds)                => contains(sup, Type.Bounds(sub, sub))
      case (_: Type.Bounds, _)                  => false
      case _                                    =>
        if param.modifiers.contains(Modifier.Covariant) then conforms(sub, sup)
        else if param.modifiers.contains(Modifier.Contravariant) then conforms(sup, sub)
        else same(sub, sup)

    /** A class type parameter's upper bound, e.g. `Iterable[A]` for `C <: Iterable[A]`. */
    private def upperBound(tpe: Type): Maybe[Type] = tpe match
      case Type.Applied(constructor, _)          => upperBound(constructor)
      case Type.TypeRef(Type.This(owner), param) =>
        val declaring = if isInspected(owner) then Present(cls)
        else fullName(owner).flatMap(name => Maybe.fromOption(read.get(realName(name)).map(_.cls)))
        declaring
          .flatMap(found => Maybe.fromOption(found.typeParams.find(_.name == param)))
          .map(found => high(found.bounds))
      case _ => Absent

    private def high(bounds: Type): Type = bounds match
      case Type.Bounds(_, upper)  => high(upper)
      case Type.Lambda(_, result) => high(result)
      case other                  => other

    private def same(first: Type, second: Type): Boolean = (etaReduced(first), etaReduced(second)) match
      case (Type.Applied(firstConstructor, firstArguments), Type.Applied(secondConstructor, secondArguments)) =>
        same(firstConstructor, secondConstructor) && firstArguments.corresponds(secondArguments)(same)
      case (first: Type.TypeRef, second: Type.TypeRef) =>
        first == second || fullName(first).exists(name => fullName(second).exists(realName(_) == realName(name)))
      case (first: Type.Lambda, second: Type.Lambda) => aligned(first, second).exists(same(first.result, _))
      case (first, second)                           => first == second

    /** `[A] =>> F[A]` as `F`. */
    private def etaReduced(tpe: Type): Type = tpe match
      case Type.Lambda(params, Type.Applied(constructor, arguments))
          if arguments == params.map(param => Type.TypeRef(Type.NoPrefix, param.name)) &&
            !names(constructor).exists(name => params.exists(_.name == name)) =>
        constructor
      case other => other

    /** `second`'s result with its parameters renamed to `first`'s; Absent when they're not as many. */
    private def aligned(first: Type.Lambda, second: Type.Lambda): Maybe[Type] =
      Maybe.when(first.parameters.size == second.parameters.size):
        val renamed = first.parameters.map(param => Type.TypeRef(Type.NoPrefix, param.name))
        substitute(second.result, parameters(second.parameters, renamed))

    /** Whether `tpe` applies `cls`, not its companion. */
    private def isInspected(tpe: Type): Boolean =
      fullName(tpe) == Present(inspected) && typeName(tpe) == Present(cls.name)

    /** The classes the class `name` derives from, itself included, by real name. */
    private def derived(name: String): Set[String] =
      derivedCache.getOrElseUpdate(
        name,
        read
          .get(name)
          .fold(Set(name))(found => parentNames(found.cls).toSet.flatMap(parent => derived(realName(parent))) + name)
      )

    /** The class an ancestor's name names, through aliases. */
    private def realName(name: String): String = ancestors.get(name).fold(name)(_.name)
  end Merge

  /** Replaces `ancestor`'s type parameters by `arguments`, but for wildcards. */
  private def classParams(ancestor: Ancestor.Read, arguments: Chunk[Type]): PartialFunction[Type, Type] =
    val substituted = ancestor.cls.typeParams
      .map(_.name)
      .zip(arguments)
      .filter:
        case (_, _: Type.Bounds) => false
        case _                   => true
    classParams(ancestor.name, substituted.toMap)

  /** The class or package `name` is in, e.g. `scala.collection.MapOps` for `scala.collection.MapOps.GenKeySet`. */
  private def enclosingName(name: String): Maybe[String] =
    val dot = name.lastIndexOf('.')
    Maybe.when(dot > 0)(name.take(dot))

  /** Replaces class `owner`'s type parameters by `arguments`. */
  private def classParams(owner: String, arguments: Map[Name, Type]): PartialFunction[Type, Type] =
    case Type.TypeRef(Type.This(cls), name) if arguments.contains(name) && fullName(cls) == Present(owner) =>
      arguments(name)

  /** Replaces type lambda parameters `params` by `arguments`. */
  private def parameters(params: Chunk[TypeParam], arguments: Chunk[Type]): PartialFunction[Type, Type] =
    val byName = params.map(_.name).zip(arguments).toMap
    { case Type.TypeRef(Type.NoPrefix, name) if byName.contains(name) => byName(name) }

  /** `tpe` with what `replace` replaces, applied type lambdas reduced; parameters `bound` names are kept. A type
    * lambda's parameter named like a type `replace` brings into it is renamed as [[asSeen]] renames.
    */
  private def substitute(tpe: Type, replace: PartialFunction[Type, Type], bound: Set[Name] = Set.empty): Type =
    def inner(tpe: Type): Type = substitute(tpe, replace, bound)
    tpe match
      case Type.TypeRef(Type.NoPrefix, name) if bound.contains(name) => tpe
      case _ if replace.isDefinedAt(tpe)                             => replace(tpe)
      case Type.TypeRef(prefix, name)                                => Type.TypeRef(inner(prefix), name)
      case Type.TermRef(prefix, name)                                => Type.TermRef(inner(prefix), name)
      case Type.Applied(constructor, arguments) => applied(inner(constructor), arguments.map(inner))
      case Type.Bounds(low, high)               => Type.Bounds(inner(low), inner(high))
      case lambda: Type.Lambda                  =>
        val broughtIn = mutable.Set.empty[Name]
        val recorded = recording(replace, broughtIn)
        val (binding, params) = typeParams(lambda.parameters, recorded, bound)
        val substituted = Type.Lambda(params, substitute(lambda.result, recorded, binding))
        val own = lambda.parameters.map(_.name)
        val captured = own.filter(broughtIn.contains)
        if captured.isEmpty then substituted
        else
          val renames = freshNames(captured, taken = names(substituted) ++ own ++ broughtIn)
          val rename = renaming(renames, isOwn = _ == Type.NoPrefix)
          val renamed =
            Type.Lambda(lambda.parameters.map(renamedParam(_, renames, rename)), substitute(lambda.result, rename))
          substitute(renamed, replace, bound)
      case Type.And(left, right)             => Type.And(inner(left), inner(right))
      case Type.Or(left, right)              => Type.Or(inner(left), inner(right))
      case Type.ByName(result)               => Type.ByName(inner(result))
      case Type.Repeated(element)            => Type.Repeated(inner(element))
      case Type.Refined(parent, refinements) =>
        Type.Refined(inner(parent), refinements.map(substitute(_, replace, bound)))
      case Type.Match(scrutinee, cases) =>
        Type.Match(
          inner(scrutinee),
          cases.map(matchCase => MatchCase(inner(matchCase.pattern), inner(matchCase.result)))
        )
      case Type.PackageRef(_) | Type.This(_) | Type.Literal(_) | Type.RecThis | Type.NoPrefix | Type.Unknown(_) => tpe
    end match
  end substitute

  /** `member`'s types substituted; its type parameters are bound in what follows them. */
  private def substitute(member: Member, replace: PartialFunction[Type, Type], bound: Set[Name]): Member =
    member match
      case Member.DefDef(name, modifiers, clauses, result, line) =>
        val (binding, substituted) = clauses.foldLeft((bound, Chunk.empty[ParamClause])):
          case ((bound, done), ParamClause.Types(params)) =>
            val (binding, substituted) = typeParams(params, replace, bound)
            (binding, done :+ ParamClause.Types(substituted))
          case ((bound, done), ParamClause.Terms(params)) =>
            val substituted = params.map(param => param.copy(tpe = substitute(param.tpe, replace, bound)))
            (bound, done :+ ParamClause.Terms(substituted))
        Member.DefDef(name, modifiers, substituted, substitute(result, replace, binding), line)
      case Member.ValDef(name, modifiers, tpe, line) =>
        Member.ValDef(name, modifiers, substitute(tpe, replace, bound), line)
      case Member.TypeDef(name, modifiers, rhs, line) =>
        Member.TypeDef(name, modifiers, substitute(rhs, replace, bound), line)
      case cls: Member.Class =>
        val (binding, substituted) = typeParams(cls.typeParams, replace, bound)
        cls.copy(typeParams = substituted, parents = cls.parents.map(substitute(_, replace, binding)))

  /** `member` with what `replace` replaces. A method's or class's type parameter named like a type `replace` brings
    * into it is renamed `<name><n>`, the smallest `n ≥ 1` that neither its types nor its type parameters use.
    */
  private def asSeen(member: Member, replace: PartialFunction[Type, Type]): Member =
    val broughtIn = mutable.Set.empty[Name]
    val substituted = substitute(member, recording(replace, broughtIn), bound = Set.empty)
    val own = member match
      case method: Member.DefDef =>
        method.paramClauses.flatMap:
          case ParamClause.Types(params) => params.map(_.name)
          case ParamClause.Terms(_)      => Chunk.empty
      case cls: Member.Class                   => cls.typeParams.map(_.name)
      case _: (Member.ValDef | Member.TypeDef) => Chunk.empty
    val captured = own.filter(broughtIn.contains)
    if captured.isEmpty then substituted
    else
      val renames = freshNames(captured, taken = types(substituted).flatMap(names(_)).toSet ++ own ++ broughtIn)
      substitute(renamed(member, renames), replace, bound = Set.empty)
  end asSeen

  /** `replace`, adding the names of the types its replacements refer to to `broughtIn`. */
  private def recording(
      replace: PartialFunction[Type, Type],
      broughtIn: mutable.Set[Name]
  ): PartialFunction[Type, Type] =
    replace.andThen: replacement =>
      broughtIn ++= names(replacement)
      replacement

  /** A new name for each of `captured`: `<name><n>`, the smallest `n ≥ 1` neither `taken` nor the others use. */
  private def freshNames(captured: Chunk[Name], taken: Set[Name]): Map[Name, Name] =
    val (_, renames) = captured.foldLeft((taken, Map.empty[Name, Name])):
      case ((taken, renames), name) =>
        val fresh = Iterator.from(1).map(number => Name.Simple(s"${name.show}$number")).filterNot(taken).next()
        (taken + fresh, renames.updated(name, fresh))
    renames

  /** Renames by `renames` the references to type parameters whose prefix `isOwn`. */
  private def renaming(renames: Map[Name, Name], isOwn: Type => Boolean): PartialFunction[Type, Type] =
    case Type.TypeRef(prefix, name) if renames.contains(name) && isOwn(prefix) => Type.TypeRef(prefix, renames(name))

  /** `param` renamed by `renames`, its bounds by `rename`. */
  private def renamedParam(
      param: TypeParam,
      renames: Map[Name, Name],
      rename: PartialFunction[Type, Type]
  ): TypeParam =
    param.copy(name = renames.getOrElse(param.name, param.name), bounds = substitute(param.bounds, rename))

  /** `member` with its type parameters renamed by `renames`. */
  private def renamed(member: Member, renames: Map[Name, Name]): Member =
    member match
      case method: Member.DefDef =>
        val rename = renaming(renames, isOwn = _ == Type.NoPrefix)
        val clauses = method.paramClauses.map:
          case ParamClause.Types(params) => ParamClause.Types(params.map(renamedParam(_, renames, rename)))
          case ParamClause.Terms(params) =>
            ParamClause.Terms(params.map(param => param.copy(tpe = substitute(param.tpe, rename))))
        method.copy(paramClauses = clauses, result = substitute(method.result, rename))
      case cls: Member.Class =>
        // A class refers to its type parameters through its `this`.
        val rename = renaming(
          renames,
          isOwn =
            case Type.This(owner) => typeName(owner) == Present(cls.name)
            case _                => false
        )
        cls.copy(
          typeParams = cls.typeParams.map(renamedParam(_, renames, rename)),
          parents = cls.parents.map(substitute(_, rename))
        )
      case other: (Member.ValDef | Member.TypeDef) => other
    end match
  end renamed

  /** The types in `member`'s signature: its parameters', bounds, result, alias or parents. */
  private def types(member: Member): Chunk[Type] = member match
    case Member.DefDef(_, _, clauses, result, _) =>
      clauses.flatMap {
        case ParamClause.Types(params) => params.map(_.bounds)
        case ParamClause.Terms(params) => params.map(_.tpe)
      } :+ result
    case Member.ValDef(_, _, tpe, _)  => Chunk(tpe)
    case Member.TypeDef(_, _, rhs, _) => Chunk(rhs)
    case cls: Member.Class            => cls.typeParams.map(_.bounds) ++ cls.parents

  /** The names of the types `tpe` refers to, but for its type lambdas' parameters. */
  private def names(tpe: Type): Set[Name] = typeRefs(tpe).map(_.name)

  /** The types `tpe` refers to, but for its type lambdas' parameters and those `bound` names. */
  private def typeRefs(tpe: Type, bound: Set[Name] = Set.empty): Set[Type.TypeRef] =
    def inner(tpe: Type): Set[Type.TypeRef] = typeRefs(tpe, bound)
    tpe match
      case Type.TypeRef(Type.NoPrefix, name) if bound.contains(name) => Set.empty
      case ref @ Type.TypeRef(prefix, _)                             => inner(prefix) + ref
      case Type.TermRef(prefix, _)                                   => inner(prefix)
      case Type.This(cls)                                            => inner(cls)
      case Type.Applied(constructor, arguments)                      => inner(constructor) ++ arguments.flatMap(inner)
      case Type.Bounds(low, high)                                    => inner(low) ++ inner(high)
      case Type.Lambda(params, result)                               =>
        val binding = bound ++ params.map(_.name)
        params.flatMap(param => typeRefs(param.bounds, binding)).toSet ++ typeRefs(result, binding)
      case Type.And(left, right)             => inner(left) ++ inner(right)
      case Type.Or(left, right)              => inner(left) ++ inner(right)
      case Type.ByName(result)               => inner(result)
      case Type.Repeated(element)            => inner(element)
      case Type.Refined(parent, refinements) => inner(parent) ++ refinements.flatMap(types).flatMap(inner)
      case Type.Match(scrutinee, cases)      =>
        inner(scrutinee) ++ cases.flatMap(matchCase => inner(matchCase.pattern) ++ inner(matchCase.result))
      case Type.PackageRef(_) | Type.Literal(_) | Type.RecThis | Type.NoPrefix | Type.Unknown(_) => Set.empty
    end match
  end typeRefs

  /** `params` substituted, with the names they bind, which their bounds may use, added to `bound`. */
  private def typeParams(
      params: Chunk[TypeParam],
      replace: PartialFunction[Type, Type],
      bound: Set[Name]
  ): (Set[Name], Chunk[TypeParam]) =
    val binding = bound ++ params.map(_.name)
    (binding, params.map(param => param.copy(bounds = substitute(param.bounds, replace, binding))))

  /** `constructor[arguments]`, a type lambda's parameters replaced by `arguments`. */
  private def applied(constructor: Type, arguments: Chunk[Type]): Type = constructor match
    case Type.Lambda(params, result) if params.size == arguments.size =>
      substitute(result, parameters(params, arguments))
    case _ => Type.Applied(constructor, arguments)

  /** The full name of the class or alias `tpe` applies, e.g. `scala.package.Seq` for `Seq[A]`; Absent if local. */
  private def fullName(tpe: Type): Maybe[String] = tpe match
    case Type.Applied(constructor, _) => fullName(constructor)
    case Type.TypeRef(prefix, name)   => qualifier(prefix).map(path => pure((path :+ simpleName(name)).mkString(".")))
    case _                            => Absent

  /** Capture checking's aliases in `scala` without a .tasty file, e.g. `ImpureFunction1` for `Function1`. */
  private val impure = """Impure((?:Context)?Function\d+)""".r

  /** The class `name` names when it's an [[impure]] alias, with the same type parameters; else `name`. */
  private def pure(name: String): String = name match
    case s"scala.${impure(target)}" => s"scala.$target"
    case other                      => other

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
      seenFrom: Map[String, PartialFunction[Type, Type]],
      limit: Int,
      includeHidden: Boolean
  ): Chunk[Inherited] =
    val start = (nearer(Map.empty, cls.members), limit, Chunk.empty[Inherited])
    val (_, _, inherited) = linearization.foldLeft(start):
      case ((declared, remaining, inherited), Ancestor.Read(name, root, sourcePath, parent, _)) =>
        val replace = seenFrom.getOrElse(name, PartialFunction.empty)
        def seen(member: Member): Member = asSeen(member, replace)
        val fresh = parent.members
          .filter(member => isShown(member, includeHidden) && !isClassPrivate(member))
          .map(seen)
          .filterNot(member => declared.getOrElse(member.name.show, Chunk.empty).exists(hides(_, member)))
        val listed = fresh.take(remaining)
        val from =
          if fresh.isEmpty then Chunk.empty
          else Chunk(Inherited.From(name, root, sourcePath, listed, hidden = fresh.size - listed.size))
        (nearer(declared, parent.members.map(seen)), remaining - listed.size, inherited ++ from)
      case ((declared, remaining, inherited), Ancestor.NotRead(name)) =>
        (declared, remaining, inherited :+ Inherited.NotRead(name))
      case (state, Ancestor.Filtered(_)) => state
    inherited
  end capped

  /** `index` with `members` that may hide an inherited member, by name: all but `private` and `private[this]` ones. */
  private def nearer(index: Map[String, Chunk[Member]], members: Chunk[Member]): Map[String, Chunk[Member]] =
    members
      .filterNot(isClassPrivate)
      .foldLeft(index): (index, member) =>
        index.updated(member.name.show, index.getOrElse(member.name.show, Chunk.empty) :+ member)

  /** Whether `near`, from a nearer class, hides `far`, both as the class sees them: a type hides a type with its name;
    * a term hides a term with its name whose parameters match, results aside.
    */
  private def hides(near: Member, far: Member): Boolean =
    near.name.show == far.name.show && ((near, far) match
      case (_: (Member.Class | Member.TypeDef), _: (Member.Class | Member.TypeDef))          => true
      case (_: (Member.Class | Member.TypeDef), _) | (_, _: (Member.Class | Member.TypeDef)) => false
      case _ => matching(clauses(near), clauses(far), renames = Map.empty))

  private def clauses(member: Member): List[ParamClause] = member match
    case method: Member.DefDef => method.paramClauses.toList
    case _                     => Nil

  /** Whether clauses `near` and `far` match, `far`'s type parameters renamed by `renames`: type clauses by size, term
    * clauses by their parameters' types; past one side's last clause, the other's must be `()`.
    */
  private def matching(near: List[ParamClause], far: List[ParamClause], renames: Map[Name, Name]): Boolean =
    (near, far) match
      case (Nil, Nil)                                                                           => true
      case (ParamClause.Types(nearParams) :: nearRest, ParamClause.Types(farParams) :: farRest) =>
        nearParams.size == farParams.size &&
        matching(nearRest, farRest, renames ++ farParams.map(_.name).zip(nearParams.map(_.name)))
      case (ParamClause.Types(_) :: _, _) | (_, ParamClause.Types(_) :: _)                      => false
      case (ParamClause.Terms(nearParams) :: nearRest, ParamClause.Terms(farParams) :: farRest) =>
        nearParams.corresponds(farParams)((nearParam, farParam) => same(nearParam.tpe, farParam.tpe, renames)) &&
        matching(nearRest, farRest, renames)
      case (ParamClause.Terms(nearParams) :: nearRest, Nil) => nearParams.isEmpty && matching(nearRest, far, renames)
      case (Nil, ParamClause.Terms(farParams) :: farRest)   => farParams.isEmpty && matching(near, farRest, renames)

  /** Whether `near` and `far` are the same type, `far`'s type parameters renamed by `renames`. A prefix without a
    * static path, or one that [[mayAlias]], matches any but none.
    */
  private def same(near: Type, far: Type, renames: Map[Name, Name]): Boolean =
    def inner(near: Type, far: Type): Boolean = same(near, far, renames)
    (near, far) match
      case (Type.TypeRef(Type.NoPrefix, nearName), Type.TypeRef(Type.NoPrefix, farName)) =>
        nearName == renames.getOrElse(farName, farName)
      case (Type.TypeRef(nearPrefix, nearName), Type.TypeRef(farPrefix, farName)) =>
        pure(nearName) == pure(farName) && samePrefix(nearPrefix, farPrefix)
      case (Type.TermRef(nearPrefix, nearName), Type.TermRef(farPrefix, farName)) =>
        nearName == farName && samePrefix(nearPrefix, farPrefix)
      case (Type.This(nearClass), Type.This(farClass)) =>
        typeName(nearClass).map(simpleName) == typeName(farClass).map(simpleName)
      case (Type.Applied(nearConstructor, nearArguments), Type.Applied(farConstructor, farArguments)) =>
        inner(nearConstructor, farConstructor) && nearArguments.corresponds(farArguments)(inner)
      case (Type.Bounds(nearLow, nearHigh), Type.Bounds(farLow, farHigh)) =>
        inner(nearLow, farLow) && inner(nearHigh, farHigh)
      case (Type.Lambda(nearParams, nearResult), Type.Lambda(farParams, farResult)) =>
        val binding = renames ++ farParams.map(_.name).zip(nearParams.map(_.name))
        nearParams.corresponds(farParams)((nearParam, farParam) => same(nearParam.bounds, farParam.bounds, binding)) &&
        same(nearResult, farResult, binding)
      case (Type.And(nearLeft, nearRight), Type.And(farLeft, farRight)) =>
        inner(nearLeft, farLeft) && inner(nearRight, farRight)
      case (Type.Or(nearLeft, nearRight), Type.Or(farLeft, farRight)) =>
        inner(nearLeft, farLeft) && inner(nearRight, farRight)
      case (Type.ByName(nearResult), Type.ByName(farResult))       => inner(nearResult, farResult)
      case (Type.Repeated(nearElement), Type.Repeated(farElement)) => inner(nearElement, farElement)
      case (Type.Refined(nearParent, nearRefinements), Type.Refined(farParent, farRefinements)) =>
        // Refinements match in any order: `{ type A; type B }` is `{ type B; type A }`.
        inner(nearParent, farParent) && nearRefinements.size == farRefinements.size &&
        nearRefinements.forall: nearRefinement =>
          farRefinements.exists: farRefinement =>
            nearRefinement.name == farRefinement.name && types(nearRefinement).corresponds(types(farRefinement))(inner)
      case (Type.Match(nearScrutinee, nearCases), Type.Match(farScrutinee, farCases)) =>
        inner(nearScrutinee, farScrutinee) && nearCases.corresponds(farCases): (nearCase, farCase) =>
          inner(nearCase.pattern, farCase.pattern) && inner(nearCase.result, farCase.result)
      case _ => near == far
    end match
  end same

  private def samePrefix(near: Type, far: Type): Boolean = (near, far) match
    case (Type.NoPrefix, Type.NoPrefix)          => true
    case (Type.NoPrefix, _) | (_, Type.NoPrefix) => false
    case _                                       =>
      (qualifier(near), qualifier(far)) match
        case (Present(nearPath), Present(farPath)) if !mayAlias(nearPath) && !mayAlias(farPath) =>
          nearPath.mkString(".") == farPath.mkString(".")
        case _ => true

  /** The class `name` names when it's an [[impure]] alias; else `name`. */
  private def pure(name: Name): Name = name match
    case Name.Simple(impure(target)) => Name.Simple(target)
    case other                       => other

  /** Whether a name under `path` may be an alias, e.g. `scala.IterableOnce` from `scala.package`. */
  private def mayAlias(path: Chunk[String]): Boolean =
    path.mkString(".") == "scala" || path.exists(isAliasHolder)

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

  /** `private` or `private[this]`, so not inherited. */
  private def isClassPrivate(member: Member): Boolean =
    member.modifiers.contains(Modifier.Private) && !member.modifiers.contains(Modifier.Qualified)

  /** An object's val is left out for its class, an artifact always, e.g. a super accessor; a private or synthetic
    * member unless `includeHidden`.
    */
  private[tasty] def isShown(member: Member, includeHidden: Boolean): Boolean =
    val hidden = member match
      case Member.ValDef(_, modifiers, _, _)                          => modifiers.contains(Modifier.Object)
      case Member.DefDef(name, _, _, _, _) if name == constructorName => true
      case Member.DefDef(Name.DefaultGetter(_, _), _, _, _, _)        => true
      case _                                                          => false
    !hidden && !member.modifiers.contains(Modifier.Artifact) &&
    (includeHidden || member.modifiers.intersect(hiddenModifiers).isEmpty)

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
