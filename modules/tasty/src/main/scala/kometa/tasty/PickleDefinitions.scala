package kometa.tasty

import java.lang.{ Double as JavaDouble, Float as JavaFloat }
import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import scala.util.boundary
import scala.util.boundary.break

/** Decodes a Scala 2 signature's definitions into the shapes [[Definitions]] decodes `.tasty` files to; types it
  * doesn't decode are [[Type.Unknown]].
  */
object PickleDefinitions:
  def read(file: ClassFile): Either[ParseError, Chunk[Package]] = Pickles.read(file).flatMap(read)

  def read(pickle: Pickle): Either[ParseError, Chunk[Package]] =
    boundary(Right(Decoder(pickle.entries.map(entry(pickle.entries, _))).packages()))

  /** The name of the source file `file` was compiled from, e.g. `Shapes.scala`; Scala 2 records no directory. */
  def sourcePath(file: ClassFile): Maybe[String] = file.sourceFile

  private object Tag:
    inline val TERMname = 1
    inline val TYPEname = 2
    inline val NONEsym = 3
    inline val TYPEsym = 4
    inline val ALIASsym = 5
    inline val CLASSsym = 6
    inline val MODULEsym = 7
    inline val VALsym = 8
    inline val EXTref = 9
    inline val EXTMODCLASSref = 10
    inline val NOPREFIXtpe = 12
    inline val THIStpe = 13
    inline val SINGLEtpe = 14
    inline val CONSTANTtpe = 15
    inline val TYPEREFtpe = 16
    inline val TYPEBOUNDStpe = 17
    inline val REFINEDtpe = 18
    inline val CLASSINFOtpe = 19
    inline val METHODtpe = 20
    inline val POLYtpe = 21
    inline val IMPLICITMETHODtpe = 22
    inline val LITERALunit = 24
    inline val LITERALboolean = 25
    inline val LITERALbyte = 26
    inline val LITERALshort = 27
    inline val LITERALchar = 28
    inline val LITERALint = 29
    inline val LITERALlong = 30
    inline val LITERALfloat = 31
    inline val LITERALdouble = 32
    inline val LITERALstring = 33
    inline val LITERALnull = 34
    inline val LITERALclass = 35
    inline val LITERALenum = 36
    inline val SYMANNOT = 40
    inline val ANNOTATEDtpe = 42
    inline val EXISTENTIALtpe = 48
  end Tag

  /** Types whose entries hold only references; others are [[Type.Unknown]]. */
  private val typeTags: Set[Int] = (11 to 22).toSet ++ Set(42, 46, 48)

  /** Pickled flags' bits, which differ from the compiler's own. */
  private object Flag:
    inline val METHOD = 9
    inline val MODULE = 10
    inline val PARAM = 13
    inline val STABLE = 22
    inline val ACCESSOR = 27
    inline val EXISTENTIAL = 35

  private val sharedFlags: Chunk[(Int, Modifier)] =
    import Modifier.*
    Chunk(
      0 -> Implicit,
      1 -> Final,
      2 -> Private,
      3 -> Protected,
      4 -> Sealed,
      5 -> Override,
      6 -> Case,
      7 -> Abstract,
      Flag.MODULE -> Object,
      12 -> Mutable,
      15 -> Macro,
      // `abstract override`
      18 -> Abstract,
      18 -> Override,
      19 -> Local,
      21 -> Synthetic,
      23 -> Static,
      24 -> CaseAccessor,
      31 -> Lazy
    )
  end sharedFlags

  private val typeFlags = Chunk(16 -> Modifier.Covariant, 17 -> Modifier.Contravariant, 25 -> Modifier.Trait)
  private val termFlags = Chunk(25 -> Modifier.HasDefault)

  /** A refinement's class and a sealed class's local child, which aren't declarations. */
  private val hiddenClasses = Set("<refinement>", "<local child>")

  private val unit = Type.TypeRef(Type.PackageRef(Name.Simple("scala")), Name.Simple("Unit"))

  /** How deep types, owners and signatures nest before the signature counts as cyclic. */
  private val maxDepth = 500

  /** A symbol table entry, its references unresolved. */
  private enum Entry:
    /** A name, decoded, e.g. `::` */
    case Text(name: String)

    /** A symbol this signature defines.
      *
      * @param thisType
      *   a class's self type, when it declares one
      */
    case Local(
        tag: Int,
        name: Int,
        owner: Int,
        flags: Long,
        hasPrivateWithin: Boolean,
        info: Int,
        thisType: Maybe[Int]
    )

    /** A symbol another signature defines; `isModule` for a package's or an object's class. */
    case External(isModule: Boolean, name: Int, owner: Maybe[Int])

    case Tpe(tag: Int, references: Chunk[Int])

    /** A literal's value; a class literal is [[ClassLiteral]]. */
    case Literal(value: Constant)

    /** `classOf[tpe]` */
    case ClassLiteral(tpe: Int)

    /** A Java enum's value, e.g. `TimeUnit.DAYS` */
    case EnumLiteral(symbol: Int)

    /** An annotation of `symbol` whose class is `annotationType` */
    case Annotation(symbol: Int, annotationType: Int)

    case Other(tag: Int)
  end Entry

  private def entry(entries: Chunk[PickleEntry], stored: PickleEntry)(using Malformed): Entry = stored match
    case PickleEntry.TermName(name)    => Entry.Text(Mangling.decode(name))
    case PickleEntry.TypeName(name)    => Entry.Text(Mangling.decode(name))
    case PickleEntry.Other(tag, bytes) =>
      val reader = ClassFileReader(bytes.toArrayUnsafe)
      tag match
        case _ if tag >= Tag.TYPEsym && tag <= Tag.VALsym =>
          val name = reader.nat()
          val owner = reader.nat()
          val flags = reader.longNat()
          val first = reader.nat()
          // A symbol, unlike a type, before the info is `private[x]`'s `x`.
          val hasPrivateWithin = isSymbol(entries.lift(first))
          val info = if hasPrivateWithin then reader.nat() else first
          val thisType = Maybe.when(tag == Tag.CLASSsym && !reader.atEnd)(reader.nat())
          Entry.Local(tag, name, owner, flags, hasPrivateWithin, info, thisType)
        case Tag.EXTref | Tag.EXTMODCLASSref =>
          Entry.External(tag == Tag.EXTMODCLASSref, reader.nat(), Maybe.when(!reader.atEnd)(reader.nat()))
        case _ if tag >= Tag.LITERALunit && tag <= Tag.LITERALclass => literal(entries, tag, reader)
        case Tag.LITERALenum                                        => Entry.EnumLiteral(reader.nat())
        case Tag.SYMANNOT                                           => Entry.Annotation(reader.nat(), reader.nat())
        case _ if typeTags.contains(tag)                            =>
          Entry.Tpe(tag, Chunk.from(Iterator.continually(reader).takeWhile(!_.atEnd).map(_.nat())))
        case _ => Entry.Other(tag)
      end match

  private def literal(entries: Chunk[PickleEntry], tag: Int, reader: ClassFileReader)(using Malformed): Entry =
    import Constant.*
    tag match
      case Tag.LITERALunit    => Entry.Literal(UnitValue)
      case Tag.LITERALboolean => Entry.Literal(BooleanValue(reader.signedRest() != 0))
      case Tag.LITERALbyte    => Entry.Literal(ByteValue(reader.signedRest().toByte))
      case Tag.LITERALshort   => Entry.Literal(ShortValue(reader.signedRest().toShort))
      case Tag.LITERALchar    => Entry.Literal(CharValue(reader.signedRest().toChar))
      case Tag.LITERALint     => Entry.Literal(IntValue(reader.signedRest().toInt))
      case Tag.LITERALlong    => Entry.Literal(LongValue(reader.signedRest()))
      case Tag.LITERALfloat   => Entry.Literal(FloatValue(JavaFloat.intBitsToFloat(reader.signedRest().toInt)))
      case Tag.LITERALdouble  => Entry.Literal(DoubleValue(JavaDouble.longBitsToDouble(reader.signedRest())))
      // The string as written, which names' decoding would change.
      case Tag.LITERALstring =>
        entries.lift(reader.nat()) match
          case Some(PickleEntry.TermName(text)) => Entry.Literal(StringValue(text))
          case _                                => fail("a string literal doesn't refer to a name")
      case Tag.LITERALnull => Entry.Literal(NullValue)
      case _               => Entry.ClassLiteral(reader.nat())
    end match
  end literal

  /** A default getter's name as `.tasty` files have it, e.g. `copy$default$1`'s. */
  private def methodName(name: String): Name = name match
    case s"$underlying$$default$$$number" if underlying.nonEmpty && number.toIntOption.exists(_ > 0) =>
      Name.DefaultGetter(Name.Simple(underlying), number.toInt - 1)
    case _ => Name.Simple(name)

  private def isSymbol(entry: Option[PickleEntry]): Boolean = entry match
    case Some(PickleEntry.Other(tag, _)) => tag >= Tag.NONEsym && tag <= Tag.EXTMODCLASSref
    case _                               => false

  private def has(flags: Long, bit: Int): Boolean = (flags & (1L << bit)) != 0

  private def fail(message: String)(using Malformed): Nothing = break(Left(ParseError(message)))

  final private class Decoder(entries: Chunk[Entry])(using Malformed):
    private var depth = 0

    /** Symbols by their owner's index, in table order. */
    private val children: Map[Int, Chunk[Int]] =
      Chunk
        .from(entries.indices)
        .flatMap(index => owner(index).map(index -> _).toChunk)
        .groupMap((_, owner) => owner)((index, _) => index)

    /** Symbols annotated with a class named `deprecated`, as [[Definitions]] recognizes them. */
    private val deprecated: Set[Int] =
      val types = Types(Absent)
      entries
        .collect { case Entry.Annotation(symbol, annotationType) => (symbol, types.tpe(annotationType)) }
        .collect { case (symbol, Type.TypeRef(_, name)) if name.show == "deprecated" => symbol }
        .toSet

    def packages(): Chunk[Package] =
      val owners = Chunk.from(entries.indices).flatMap(owner(_).toChunk).filter(isExternal).distinct
      owners.map(owner => Package(fullName(owner).show, members(owner)))

    private def owner(index: Int): Maybe[Int] = entries(index) match
      case symbol: Entry.Local => Present(symbol.owner)
      case _                   => Absent

    private def isExternal(index: Int): Boolean = entry(index) match
      case _: Entry.External => true
      case _                 => false

    private def members(owner: Int): Chunk[Member] =
      children.getOrElse(owner, Chunk.empty).flatMap(index => member(index, local(index)).toChunk)

    private def member(index: Int, symbol: Entry.Local): Maybe[Member] = nested:
      val name = text(symbol.name)
      def isFlagged(bit: Int): Boolean = has(symbol.flags, bit)
      symbol.tag match
        case Tag.CLASSsym if !hiddenClasses.contains(name) => Present(cls(index, symbol))
        case Tag.ALIASsym | Tag.TYPEsym if !isFlagged(Flag.PARAM) && !isFlagged(Flag.EXISTENTIAL) =>
          Present(Member.TypeDef(Name.Simple(name), modifiers(index), Types(Absent).tpe(symbol.info), Absent))
        case Tag.MODULEsym =>
          Present(Member.ValDef(Name.Simple(name), modifiers(index), Types(Absent).tpe(symbol.info), Absent))
        case Tag.VALsym if isFlagged(Flag.METHOD) =>
          val isSetter = isFlagged(Flag.ACCESSOR) && name.endsWith("_=")
          if isSetter || name.endsWith("$extension") then Absent
          else if isFlagged(Flag.ACCESSOR) then
            val mutable = if isFlagged(Flag.STABLE) then Set.empty else Set(Modifier.Mutable)
            val (_, result) = Types(Absent).signature(symbol.info)
            Present(Member.ValDef(Name.Simple(name), modifiers(index) ++ mutable, result, Absent))
          // A trait's constructor is `$init$`.
          else if name == "<init>" || name == "$init$" then Present(constructor(index, symbol))
          else
            val (clauses, result) = Types(Absent).signature(symbol.info)
            Present(Member.DefDef(methodName(name), modifiers(index), clauses, result, Absent))
        // A field ends with a space, its getter being the val.
        case Tag.VALsym if !name.endsWith(" ") =>
          Present(Member.ValDef(Name.Simple(name), modifiers(index), Types(Absent).tpe(symbol.info), Absent))
        case _ => Absent
      end match
    end member

    private def cls(index: Int, symbol: Entry.Local): Member.Class =
      val types = Types(Absent)
      val typeParams = classTypeParams(symbol).map(types.typeParam)
      val parents = entry(classInfo(symbol)) match
        case Entry.Tpe(Tag.CLASSINFOtpe, references) => references.drop(1).map(types.tpe)
        case _                                       => Chunk.empty
      val selfType =
        if has(symbol.flags, Flag.MODULE) then
          Present(Type.TermRef(thisOf(symbol.owner), Name.Simple(text(symbol.name))))
        else symbol.thisType.map(types.selfType(index, _))
      Member.Class(className(symbol), modifiers(index), typeParams, parents, selfType, members(index), Absent)

    /** A class's info: its type parameters' `POLYtpe` around its `CLASSINFOtpe`, or only the latter. */
    private def classInfo(symbol: Entry.Local): Int = entry(symbol.info) match
      case Entry.Tpe(Tag.POLYtpe, Chunk(result, _*)) => result
      case _                                         => symbol.info

    private def classTypeParams(symbol: Entry.Local): Chunk[Int] = entry(symbol.info) match
      case Entry.Tpe(Tag.POLYtpe, references) => references.drop(1)
      case _                                  => Chunk.empty

    /** A constructor as a `.tasty` file has it: with its class's type parameters, without a prefix, and `Unit`. */
    private def constructor(index: Int, symbol: Entry.Local): Member.DefDef =
      val types = Types(Present(symbol.owner))
      val typeParams = entry(symbol.owner) match
        case cls: Entry.Local => classTypeParams(cls).map(types.typeParam(_).copy(modifiers = Set.empty))
        case _                => Chunk.empty
      val (clauses, _) = types.signature(symbol.info)
      val typeClause = if typeParams.isEmpty then Chunk.empty else Chunk(ParamClause.Types(typeParams))
      Member.DefDef(Name.Simple("<init>"), modifiers(index), typeClause ++ clauses, unit, Absent)

    private def modifiers(index: Int): Set[Modifier] =
      val symbol = local(index)
      val kindFlags = if symbol.tag <= Tag.CLASSsym then typeFlags else termFlags
      val flagged = (sharedFlags ++ kindFlags).collect { case (bit, modifier) if has(symbol.flags, bit) => modifier }
      val qualified =
        if symbol.hasPrivateWithin && !flagged.contains(Modifier.Protected) then
          Set(Modifier.Private, Modifier.Qualified)
        else Set.empty
      val deprecation = if deprecated.contains(index) then Set(Modifier.Deprecated) else Set.empty
      val all = flagged.toSet ++ qualified ++ deprecation
      // Scala 2 flags a case companion's `apply` and `unapply` as case.
      val isMethod = symbol.tag == Tag.VALsym && has(symbol.flags, Flag.METHOD)
      if all.contains(Modifier.Trait) then all - Modifier.Abstract
      else if isMethod then all - Modifier.Case
      else all
    end modifiers

    private def className(symbol: Entry.Local): Name =
      val name = Name.Simple(text(symbol.name))
      if has(symbol.flags, Flag.MODULE) then Name.ObjectClass(name) else name

    /** `owner.this`: a package, or the `This` of a class or an object's class; [[Type.NoPrefix]] for a term. */
    private def thisOf(owner: Int): Type = nested:
      entry(owner) match
        case Entry.External(true, _, _)        => Type.PackageRef(fullName(owner))
        case Entry.External(false, name, from) =>
          Type.This(Type.TypeRef(from.fold(Type.NoPrefix)(thisOf), Name.Simple(text(name))))
        case symbol: Entry.Local if symbol.tag == Tag.CLASSsym && text(symbol.name) == "<refinement>" => Type.RecThis
        case symbol: Entry.Local if symbol.tag == Tag.CLASSsym                                        =>
          Type.This(Type.TypeRef(thisOf(symbol.owner), className(symbol)))
        case _ => Type.NoPrefix

    /** An external symbol's dotted name, e.g. `scala.collection`; `_root_` for the root package. */
    private def fullName(index: Int): Name = nested:
      val (name, owner) = entry(index) match
        case Entry.External(_, name, owner) => (text(name), owner)
        case symbol: Entry.Local            => (text(symbol.name), Present(symbol.owner))
        case _                              => fail(s"entry $index isn't a symbol")
      if name == "<root>" then Name.Simple("_root_")
      else
        owner
          .filter(owner => !isRoot(owner))
          .fold(Name.Simple(name)): owner =>
            Name.Qualified(fullName(owner), Name.Simple(name))

    private def isRoot(index: Int): Boolean = entry(index) match
      case Entry.External(_, name, _) => text(name) == "<root>"
      case Entry.Other(Tag.NONEsym)   => true
      case _                          => false

    /** Decodes types; in the constructor of class `constructed`, its type parameters have no prefix, as in `.tasty`
      * files.
      */
    final private class Types(constructed: Maybe[Int]):
      def tpe(index: Int): Type = nested:
        entry(index) match
          case Entry.Tpe(Tag.NOPREFIXtpe, _)                   => Type.NoPrefix
          case Entry.Tpe(Tag.THIStpe, Chunk(symbol))           => thisOf(symbol)
          case Entry.Tpe(Tag.SINGLEtpe, Chunk(prefix, symbol)) => Type.TermRef(this.prefix(prefix), name(symbol))
          case Entry.Tpe(Tag.TYPEREFtpe, Chunk(prefix, symbol, arguments*)) =>
            typeRef(prefix, symbol, Chunk.from(arguments).map(tpe))
          case Entry.Tpe(Tag.CONSTANTtpe, Chunk(constant))                => literal(constant)
          case Entry.Tpe(Tag.TYPEBOUNDStpe, Chunk(low, high))             => Type.Bounds(tpe(low), tpe(high))
          case Entry.Tpe(Tag.REFINEDtpe, Chunk(cls, parents*))            => refined(cls, Chunk.from(parents))
          case Entry.Tpe(Tag.EXISTENTIALtpe, Chunk(underlying, symbols*)) =>
            existential(underlying, Chunk.from(symbols))
          // A type lambda, e.g. a type member's `[A] =>> List[A]` or a partially applied type argument.
          case Entry.Tpe(Tag.POLYtpe, Chunk(result, params*)) =>
            if params.isEmpty then tpe(result) else Type.Lambda(Chunk.from(params).map(typeParam), tpe(result))
          case Entry.Tpe(Tag.ANNOTATEDtpe, Chunk(underlying, _*)) => tpe(underlying)
          case Entry.Tpe(tag, _)                                  => Type.Unknown(tag)
          case _                                                  => fail(s"entry $index isn't a type")

      private def typeRef(prefix: Int, symbol: Int, arguments: Chunk[Type]): Type =
        (name(symbol), arguments) match
          case (Name.Simple("<byname>"), Chunk(result))    => Type.ByName(result)
          case (Name.Simple("<repeated>"), Chunk(element)) => Type.Repeated(element)
          case (name, _)                                   =>
            val constructor = Type.TypeRef(typePrefix(prefix, symbol), name)
            if arguments.isEmpty then constructor else Type.Applied(constructor, arguments)

      private def literal(constant: Int): Type = entry(constant) match
        case Entry.Literal(value)      => Type.Literal(value)
        case Entry.ClassLiteral(cls)   => Type.Literal(Constant.ClassValue(tpe(cls)))
        case Entry.EnumLiteral(symbol) =>
          val owner = entry(symbol) match
            case Entry.External(_, _, owner) => owner
            case _                           => Absent
          Type.TermRef(owner.fold(Type.NoPrefix)(thisOf), name(symbol))
        case _ => Type.Unknown(Tag.CONSTANTtpe)

      /** A refinement class's declarations, without modifiers, on its parents' intersection. */
      private def refined(cls: Int, parents: Chunk[Int]): Type =
        val refinements = members(cls).map:
          case member: Member.Class   => member.copy(modifiers = Set.empty)
          case member: Member.TypeDef => member.copy(modifiers = Set.empty)
          case member: Member.ValDef  => member.copy(modifiers = Set.empty)
          case member: Member.DefDef  => member.copy(modifiers = Set.empty)
        parents
          .map(tpe)
          .reduceLeftOption(Type.And(_, _))
          .fold(Type.Unknown(Tag.REFINEDtpe)): parent =>
            if refinements.isEmpty then parent else Type.Refined(parent, refinements)

      /** `C[_ <: T]` as `C[? <: T]`; a bound symbol elsewhere stays a reference by name, as tasty-query reads it. */
      private def existential(underlying: Int, symbols: Chunk[Int]): Type = entry(underlying) match
        case Entry.Tpe(Tag.TYPEREFtpe, Chunk(prefix, constructor, arguments*)) =>
          val decoded = Chunk
            .from(arguments)
            .map: argument =>
              entry(argument) match
                case Entry.Tpe(Tag.TYPEREFtpe, Chunk(_, symbol)) if symbols.contains(symbol) => tpe(local(symbol).info)
                case _                                                                       => tpe(argument)
          typeRef(prefix, constructor, decoded)
        case _ => tpe(underlying)

      /** Scala 2 refers to a class's type parameters without a prefix, `.tasty` files with their class's `this`. */
      private def typePrefix(prefix: Int, symbol: Int): Type =
        (entry(prefix), entry(symbol)) match
          case (Entry.Tpe(Tag.NOPREFIXtpe, _), param: Entry.Local)
              if param.tag == Tag.TYPEsym && has(param.flags, Flag.PARAM) && isClass(param.owner) &&
                !constructed.contains(param.owner) =>
            thisOf(param.owner)
          case _ => this.prefix(prefix)

      /** A type as a prefix; Scala 2 refers to a package by its class there, or as a term from the root. */
      private def prefix(index: Int): Type = entry(index) match
        case Entry.Tpe(Tag.TYPEREFtpe, Chunk(_, symbol)) if isExternalModule(symbol) =>
          Type.PackageRef(fullName(symbol))
        case Entry.Tpe(Tag.SINGLEtpe, Chunk(prefix, symbol)) if isRootThis(prefix) => Type.PackageRef(fullName(symbol))
        case _                                                                     => tpe(index)

      private def isRootThis(index: Int): Boolean = entry(index) match
        case Entry.Tpe(Tag.THIStpe, Chunk(symbol)) => isRoot(symbol)
        case _                                     => false

      private def isExternalModule(index: Int): Boolean = entry(index) match
        case Entry.External(isModule, _, _) => isModule
        case _                              => false

      private def isClass(index: Int): Boolean = entry(index) match
        case symbol: Entry.Local => symbol.tag == Tag.CLASSsym
        case _                   => false

      /** The name a type or a term refers to `symbol` by. */
      private def name(symbol: Int): Name = entry(symbol) match
        case Entry.External(true, name, _)                   => Name.ObjectClass(Name.Simple(text(name)))
        case Entry.External(false, name, _)                  => Name.Simple(text(name))
        case local: Entry.Local if local.tag == Tag.CLASSsym => className(local)
        case local: Entry.Local if local.tag == Tag.TYPEsym  => paramName(text(local.name))
        case local: Entry.Local                              => Name.Simple(text(local.name))
        case _                                               => fail(s"entry $symbol isn't a symbol")

      /** A method's parameter clauses and result. */
      def signature(index: Int): (Chunk[ParamClause], Type) = nested:
        entry(index) match
          case Entry.Tpe(Tag.POLYtpe, Chunk(result, params*)) =>
            val (clauses, resultType) = signature(result)
            if params.isEmpty then (clauses, resultType)
            else (ParamClause.Types(Chunk.from(params).map(typeParam)) +: clauses, resultType)
          case Entry.Tpe(Tag.METHODtpe | Tag.IMPLICITMETHODtpe, Chunk(result, params*)) =>
            val (clauses, resultType) = signature(result)
            (ParamClause.Terms(Chunk.from(params).map(termParam)) +: clauses, resultType)
          case _ => (Chunk.empty, tpe(index))

      def typeParam(index: Int): TypeParam = nested:
        val symbol = local(index)
        TypeParam(paramName(text(symbol.name)), modifiers(index), tpe(symbol.info))

      private def termParam(index: Int): TermParam =
        val symbol = local(index)
        TermParam(Name.Simple(text(symbol.name)), modifiers(index), tpe(symbol.info))

      /** A class's declared self type; Scala 2 intersects it with the class's own type. */
      def selfType(cls: Int, index: Int): Type = entry(index) match
        case Entry.Tpe(Tag.REFINEDtpe, references) =>
          val declared = references
            .drop(1)
            .filter: parent =>
              entry(parent) match
                case Entry.Tpe(Tag.TYPEREFtpe, Chunk(_, symbol, _*)) => symbol != cls
                case _                                               => true
          declared.map(tpe).reduceLeftOption(Type.And(_, _)).getOrElse(tpe(index))
        case _ => tpe(index)
    end Types

    /** A wildcard's parameter, e.g. `F[_]`'s `_$1`, named as in `.tasty` files. */
    private def paramName(name: String): Name = name match
      case s"_$$$number" if number.stripPrefix("$").toIntOption.nonEmpty =>
        Name.Unique(Absent, "_$", number.stripPrefix("$").toInt)
      case _ => Name.Simple(name)

    private def entry(index: Int): Entry =
      if index < 0 || index >= entries.size then fail(s"entry $index isn't in the table") else entries(index)

    private def local(index: Int): Entry.Local = entry(index) match
      case symbol: Entry.Local => symbol
      case _                   => fail(s"entry $index isn't a symbol this signature defines")

    private def text(index: Int): String = entry(index) match
      case Entry.Text(name) => name
      case _                => fail(s"entry $index isn't a name")

    /** `body`, failing past [[maxDepth]] nested calls, as a cyclic signature would make. */
    private def nested[A](body: => A): A =
      depth += 1
      if depth > maxDepth then fail(s"types or owners nest deeper than $maxDepth")
      val result = body
      depth -= 1
      result
  end Decoder
end PickleDefinitions
