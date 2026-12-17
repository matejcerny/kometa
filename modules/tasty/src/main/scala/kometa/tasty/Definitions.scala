package kometa.tasty

import java.lang.{ Double as JavaDouble, Float as JavaFloat }
import kometa.domain.{ ParseError, SourceLine }
import kometa.tasty.domain.*
import kyo.*
import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.util.boundary

/** Decodes the definitions in a `.tasty` file's ASTs section, skipping their bodies. */
object Definitions:
  def read(file: TastyFile): Either[ParseError, Chunk[Package]] = decode(file)(_.packages())

  /** The path of the source file `file` was compiled from, as the compiler recorded it, e.g.
    * `core/src/main/scala/kometa/Search.scala`; before Scala 3.4, from its top-level classes' `@SourceFile`.
    */
  def sourcePath(file: TastyFile): Either[ParseError, Maybe[String]] =
    val attribute: Either[ParseError, Maybe[String]] = boundary(Right(sourceAttribute(file)))
    attribute.flatMap:
      case Present(path) => Right(Present(path))
      case Absent        =>
        decode(file): decoder =>
          val _ = decoder.packages()
          decoder.sourceFile

  private def decode[A](file: TastyFile)(use: Decoder => A): Either[ParseError, A] =
    file.sections.find(_.name == "ASTs") match
      case Some(section) =>
        boundary:
          val lines = file.sections.find(_.name == "Positions").fold(Map.empty[Int, SourceLine])(Positions.lines)
          Right(use(Decoder(section.bytes.toArrayUnsafe, file.names, lines)))
      case None => Left(ParseError("no ASTs section"))

  /** The Attributes section's source file; Absent before an attribute this reader can't skip. */
  private def sourceAttribute(file: TastyFile)(using Malformed): Maybe[String] =
    file.sections.find(_.name == "Attributes") match
      case Some(section) =>
        val reader = TastyReader(section.bytes.toArrayUnsafe, start = 0, end = section.bytes.size)
        def next(): Maybe[String] =
          if reader.atEnd then Absent
          else
            reader.byte() match
              case tag if booleanAttributes.contains(tag) => next()
              case tag if stringAttributes.contains(tag)  =>
                val index = reader.nat()
                if index >= file.names.size then reader.fail(s"name $index isn't in the table")
                if tag == SOURCEFILEattr then Present(file.names(index).show) else next()
              case _ => Absent
        next()
      case None => Absent

  /** Attribute tags by category: a boolean has no data, a string one name. */
  private val booleanAttributes = 1 to 32
  private val stringAttributes = 129 to 160
  private inline val SOURCEFILEattr = 129

  /** AST tags; a tag's category, its range, fixes the shape of the data after it. */
  private object Tag:
    inline val UNITconst = 2
    inline val FALSEconst = 3
    inline val TRUEconst = 4
    inline val NULLconst = 5
    inline val PRIVATE = 6
    inline val PROTECTED = 8
    inline val EMPTYCLAUSE = 45
    inline val SPLITCLAUSE = 46
    inline val COVARIANT = 28
    inline val CONTRAVARIANT = 29
    inline val STABLE = 32

    inline val firstNat = 60
    inline val SHAREDterm = 60
    inline val SHAREDtype = 61
    inline val TERMREFdirect = 62
    inline val TYPEREFdirect = 63
    inline val TERMREFpkg = 64
    inline val TYPEREFpkg = 65
    inline val RECthis = 66
    inline val BYTEconst = 67
    inline val SHORTconst = 68
    inline val CHARconst = 69
    inline val INTconst = 70
    inline val LONGconst = 71
    inline val FLOATconst = 72
    inline val DOUBLEconst = 73
    inline val STRINGconst = 74

    inline val firstTree = 90
    inline val THIS = 90
    inline val QUALTHIS = 91
    inline val CLASSconst = 92
    inline val BYNAMEtype = 93
    inline val BYNAMEtpt = 94
    inline val NEW = 95
    inline val PRIVATEqualified = 98
    inline val PROTECTEDqualified = 99
    inline val RECtype = 100
    inline val SINGLETONtpt = 101
    inline val EXPLICITtpt = 103

    inline val firstNatTree = 110
    inline val IDENT = 110
    inline val IDENTtpt = 111
    inline val SELECT = 112
    inline val SELECTtpt = 113
    inline val TERMREFsymbol = 114
    inline val TERMREF = 115
    inline val TYPEREFsymbol = 116
    inline val TYPEREF = 117
    inline val SELFDEF = 118

    inline val firstLength = 128
    inline val PACKAGE = 128
    inline val VALDEF = 129
    inline val DEFDEF = 130
    inline val TYPEDEF = 131
    inline val IMPORT = 132
    inline val TYPEPARAM = 133
    inline val PARAM = 134
    inline val APPLY = 136
    inline val TYPEAPPLY = 137
    inline val BLOCK = 140
    inline val BIND = 150
    inline val INLINED = 147
    inline val ANNOTATEDtype = 153
    inline val ANNOTATEDtpt = 154
    inline val CASEDEF = 155
    inline val TEMPLATE = 156
    inline val REFINEDtype = 159
    inline val REFINEDtpt = 160
    inline val APPLIEDtype = 161
    inline val APPLIEDtpt = 162
    inline val TYPEBOUNDS = 163
    inline val TYPEBOUNDStpt = 164
    inline val ANDtype = 165
    inline val ORtype = 167
    inline val POLYtype = 169
    inline val TYPELAMBDAtype = 170
    inline val LAMBDAtpt = 171
    inline val PARAMtype = 172
    inline val ANNOTATION = 173
    inline val TERMREFin = 174
    inline val TYPEREFin = 175
    inline val SELECTin = 176
    inline val EXPORT = 177
    inline val METHODtype = 180
    inline val MATCHtype = 190
    inline val MATCHtpt = 191
    inline val MATCHCASEtype = 192
    inline val FLEXIBLEtype = 193
  end Tag

  private val modifierTags: Map[Int, Modifier] =
    import Modifier.*
    Map(
      Tag.PRIVATE -> Private,
      Tag.PROTECTED -> Protected,
      9 -> Abstract,
      10 -> Final,
      11 -> Sealed,
      12 -> Case,
      13 -> Implicit,
      14 -> Lazy,
      15 -> Override,
      16 -> InlineProxy,
      17 -> Inline,
      18 -> Static,
      19 -> Object,
      20 -> Trait,
      21 -> Enum,
      22 -> Local,
      23 -> Synthetic,
      24 -> Artifact,
      25 -> Mutable,
      26 -> FieldAccessor,
      27 -> CaseAccessor,
      Tag.COVARIANT -> Covariant,
      Tag.CONTRAVARIANT -> Contravariant,
      31 -> HasDefault,
      Tag.STABLE -> Stable,
      33 -> Macro,
      34 -> Erased,
      35 -> Opaque,
      36 -> Extension,
      37 -> Given,
      38 -> ParamSetter,
      39 -> Exported,
      40 -> Open,
      41 -> ParamAlias,
      42 -> Transparent,
      43 -> Infix,
      44 -> Invisible,
      47 -> Tracked,
      49 -> Into
    )
  end modifierTags

  /** After a definition's type, only constants among one-byte tags start a body, so an unknown one is a modifier. */
  private def isModifier(tag: Int): Boolean =
    tag < Tag.firstNat && (tag < Tag.UNITconst || tag > Tag.NULLconst) ||
      tag == Tag.ANNOTATION || tag == Tag.PRIVATEqualified || tag == Tag.PROTECTEDqualified

  private def isDefinition(tag: Int): Boolean =
    tag == Tag.VALDEF || tag == Tag.DEFDEF || tag == Tag.TYPEDEF || tag == Tag.IMPORT || tag == Tag.EXPORT

  /** @param lines
    *   by address
    */
  final private class Decoder(bytes: Array[Byte], names: Chunk[Name], lines: Map[Int, SourceLine])(using Malformed):
    /** Types by address, for `SHAREDtype`; a type being decoded is unknown, so a cycle ends. */
    private val shared = mutable.HashMap.empty[Int, Type]

    /** The first `@SourceFile` path read. */
    var sourceFile: Maybe[String] = Absent

    def packages(): Chunk[Package] =
      val reader = TastyReader(bytes, start = 0, end = bytes.length)
      val packages = ArrayBuffer.empty[Package]
      while !reader.atEnd do if reader.peek() == Tag.PACKAGE then packages ++= packageAt(reader) else skipTree(reader)
      Chunk.from(packages)

    /** The package at `reader`, then the packages nested in it. */
    private def packageAt(reader: TastyReader): Chunk[Package] =
      reader.skipByte()
      val end = reader.lengthEnd()
      val name = tpe(reader) match
        case Type.PackageRef(name) => name.show
        case _                     => "?"
      val members = ArrayBuffer.empty[Member]
      val nested = ArrayBuffer.empty[Package]
      while reader.position < end do
        if reader.peek() == Tag.PACKAGE then nested ++= packageAt(reader) else member(reader).foreach(members += _)
      Package(name, Chunk.from(members)) +: Chunk.from(nested)

    /** The definition at `reader`; Absent for any other statement, which is skipped. */
    private def member(reader: TastyReader): Maybe[Member] =
      val line = lineAt(reader)
      reader.byte() match
        case Tag.VALDEF =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          val tpe = this.tpe(reader)
          Present(Member.ValDef(name, modifiers(reader, end), tpe, line))
        case Tag.DEFDEF =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          val clauses = paramClauses(reader)
          val result = tpe(reader)
          Present(Member.DefDef(name, modifiers(reader, end), clauses, result, line))
        case Tag.TYPEDEF =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          if reader.peek() == Tag.TEMPLATE then
            val (typeParams, parents, selfType, members) = template(reader)
            Present(Member.Class(name, modifiers(reader, end), typeParams, parents, selfType, members, line))
          else
            val rhs = tpe(reader)
            Present(Member.TypeDef(name, modifiers(reader, end), rhs, line))
        case tag =>
          skipPayload(reader, tag)
          Absent
      end match
    end member

    private def template(reader: TastyReader): (Chunk[TypeParam], Chunk[Type], Maybe[Type], Chunk[Member]) =
      reader.skipByte()
      val end = reader.lengthEnd()
      val typeParams = readWhile(reader.position < end && reader.peek() == Tag.TYPEPARAM)(typeParam(reader))
      val members = ArrayBuffer.empty[Member]
      while reader.position < end && isTermParam(reader.peek()) do
        if reader.peek() == Tag.PARAM then
          val line = lineAt(reader)
          val param = termParam(reader)
          members += Member.ValDef(param.name, param.modifiers, accessorType(param.tpe), line)
        else reader.skipByte()
      val parents = ArrayBuffer.empty[Type]
      while reader.position < end && !isDefinition(reader.peek()) && reader.peek() != Tag.SELFDEF do
        parents += parent(reader)
      val selfType =
        if reader.position < end && reader.peek() == Tag.SELFDEF then
          reader.skipByte()
          reader.skipNumber()
          Present(tpe(reader))
        else Absent
      if reader.position < end && reader.peek() == Tag.SPLITCLAUSE then reader.skipByte()
      while reader.position < end do member(reader).foreach(members += _)
      (typeParams, Chunk.from(parents), selfType, Chunk.from(members))
    end template

    /** A repeated class parameter's accessor is a `Seq`. */
    private def accessorType(paramType: Type): Type = paramType match
      case Type.Repeated(element) =>
        val immutable =
          Name.Qualified(Name.Qualified(Name.Simple("scala"), Name.Simple("collection")), Name.Simple("immutable"))
        Type.Applied(Type.TypeRef(Type.PackageRef(immutable), Name.Simple("Seq")), Chunk(element))
      case other => other

    /** The line of the tree at `reader`. */
    private def lineAt(reader: TastyReader): Maybe[SourceLine] = Maybe.fromOption(lines.get(reader.position))

    /** A parent's type, from a constructor call such as `Foo[A](x)`, or from a type tree. */
    private def parent(reader: TastyReader): Type =
      reader.peek() match
        case Tag.APPLY | Tag.BLOCK | Tag.SELECTin =>
          val tag = reader.byte()
          val end = reader.lengthEnd()
          if tag == Tag.SELECTin then reader.skipNumber()
          val parent = this.parent(reader)
          reader.skipTo(end)
          parent
        case Tag.TYPEAPPLY =>
          reader.skipByte()
          val end = reader.lengthEnd()
          val constructor = parent(reader)
          val arguments = readUntil(reader, end)(tpe(reader))
          constructor match
            case applied: Type.Applied => applied
            case _                     => Type.Applied(constructor, arguments)
        case Tag.SELECT =>
          reader.skipByte()
          reader.skipNumber()
          parent(reader)
        case Tag.NEW =>
          reader.skipByte()
          tpe(reader)
        case Tag.SHAREDterm =>
          reader.skipByte()
          parent(readerAt(reader.nat()))
        case _ => tpe(reader)

    /** Type and term parameters, split into clauses. */
    private def paramClauses(reader: TastyReader): Chunk[ParamClause] =
      val clauses = ArrayBuffer.empty[ParamClause]
      while reader.peek() == Tag.TYPEPARAM || isTermParam(reader.peek()) do
        reader.peek() match
          case Tag.TYPEPARAM =>
            clauses += ParamClause.Types(readWhile(reader.peek() == Tag.TYPEPARAM)(typeParam(reader)))
          case Tag.PARAM => clauses += ParamClause.Terms(readWhile(reader.peek() == Tag.PARAM)(termParam(reader)))
          case tag       =>
            reader.skipByte()
            if tag == Tag.EMPTYCLAUSE then clauses += ParamClause.Terms(Chunk.empty)
      Chunk.from(clauses)

    private def typeParam(reader: TastyReader): TypeParam =
      reader.skipByte()
      val end = reader.lengthEnd()
      val name = this.name(reader)
      val bounds = tpe(reader)
      TypeParam(name, modifiers(reader, end), bounds)

    private def termParam(reader: TastyReader): TermParam =
      reader.skipByte()
      val end = reader.lengthEnd()
      val name = this.name(reader)
      val tpe = this.tpe(reader)
      TermParam(name, modifiers(reader, end), tpe)

    /** Skips a definition's body, if it has one, then reads its modifiers up to `end`; of annotations, only
      * `@deprecated` and `@SourceFile` are read.
      */
    private def modifiers(reader: TastyReader, end: Int): Set[Modifier] =
      if reader.position < end && !isModifier(reader.peek()) then skipTree(reader)
      val result = Set.newBuilder[Modifier]
      while reader.position < end do
        reader.byte() match
          case Tag.PRIVATEqualified =>
            result += Modifier.Private
            result += Modifier.Qualified
            skipTree(reader)
          case Tag.PROTECTEDqualified =>
            result += Modifier.Protected
            skipTree(reader)
          case Tag.ANNOTATION =>
            val annotationEnd = reader.lengthEnd()
            tpe(reader) match
              case Type.TypeRef(_, name) if name.show == "deprecated" => result += Modifier.Deprecated
              case Type.TypeRef(Type.PackageRef(prefix), Name.Simple("SourceFile"))
                  if prefix.show == "scala.annotation.internal" && sourceFile.isEmpty =>
                sourceFile = stringArgument(reader, annotationEnd)
              case _ => ()
            reader.skipTo(annotationEnd)
          case tag =>
            modifierTags.get(tag).foreach(result += _)
            skipPayload(reader, tag)
      end while
      reader.skipTo(end)
      result.result()
    end modifiers

    /** The string argument of a constructor call up to `end`, such as `new SourceFile("Foo.scala")`. */
    private def stringArgument(reader: TastyReader, end: Int): Maybe[String] =
      if reader.position >= end || reader.peek() != Tag.APPLY then Absent
      else
        reader.skipByte()
        val applyEnd = reader.lengthEnd()
        skipTree(reader)
        if reader.position < applyEnd && reader.peek() == Tag.STRINGconst then
          reader.skipByte()
          Present(name(reader).show)
        else Absent

    /** A type, a type tree's type, or a path's type. */
    private def tpe(reader: TastyReader): Type =
      reader.byte() match
        case Tag.TERMREFpkg | Tag.TYPEREFpkg => Type.PackageRef(name(reader))
        case Tag.TERMREFdirect               => Type.TermRef(Type.NoPrefix, nameAt(reader.nat()))
        case Tag.TYPEREFdirect               => Type.TypeRef(Type.NoPrefix, nameAt(reader.nat()))
        case Tag.TERMREFsymbol               =>
          val name = nameAt(reader.nat())
          Type.TermRef(tpe(reader), name)
        case Tag.TYPEREFsymbol =>
          val name = nameAt(reader.nat())
          Type.TypeRef(tpe(reader), name)
        case Tag.TERMREF | Tag.SELECT =>
          val name = this.name(reader)
          Type.TermRef(tpe(reader), name)
        case Tag.TYPEREF | Tag.SELECTtpt =>
          val name = this.name(reader)
          Type.TypeRef(tpe(reader), name)
        case Tag.TERMREFin | Tag.SELECTin =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          val prefix = tpe(reader)
          reader.skipTo(end)
          Type.TermRef(prefix, name)
        case Tag.TYPEREFin =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          val prefix = tpe(reader)
          reader.skipTo(end)
          Type.TypeRef(prefix, name)
        case Tag.IDENT | Tag.IDENTtpt =>
          reader.skipNumber()
          tpe(reader)
        case Tag.THIS | Tag.QUALTHIS =>
          tpe(reader) match
            case Type.RecThis => Type.RecThis
            case cls          => Type.This(cls)
        case Tag.SINGLETONtpt | Tag.EXPLICITtpt | Tag.RECtype => tpe(reader)
        case Tag.BYNAMEtype | Tag.BYNAMEtpt                   => Type.ByName(tpe(reader))
        case Tag.SHAREDterm                                   => sharedAt(reader.nat())
        case Tag.SHAREDtype                                   =>
          val address = reader.nat()
          // A refinement's class is shared at its REFINEDtpt.
          if readerAt(address).peek() == Tag.REFINEDtpt then Type.RecThis else sharedAt(address)
        case Tag.RECthis =>
          reader.skipNumber()
          Type.RecThis
        case Tag.PARAMtype =>
          val end = reader.lengthEnd()
          val binder = reader.nat()
          val index = reader.nat()
          reader.skipTo(end)
          paramRef(binder, index)
        case Tag.APPLIEDtype | Tag.APPLIEDtpt =>
          val end = reader.lengthEnd()
          val constructor = tpe(reader)
          (constructor, readUntil(reader, end)(tpe(reader))) match
            case (Type.TypeRef(_, Name.Simple("<repeated>")), Chunk(element)) => Type.Repeated(element)
            case (_, arguments)                                               => Type.Applied(constructor, arguments)
        case Tag.REFINEDtype =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          val parent = tpe(reader)
          val refinement = this.refinement(reader, name)
          reader.skipTo(end)
          refined(parent, Chunk(refinement))
        case Tag.REFINEDtpt =>
          val end = reader.lengthEnd()
          val parent = tpe(reader)
          refined(parent, readUntil(reader, end)(member(reader)).flatMap(_.toChunk))
        case Tag.MATCHtype =>
          val end = reader.lengthEnd()
          skipTree(reader)
          val scrutinee = tpe(reader)
          Type.Match(scrutinee, readUntil(reader, end)(matchCase(reader)))
        case Tag.MATCHtpt =>
          val end = reader.lengthEnd()
          val first = tpe(reader)
          val scrutinee = if reader.position < end && reader.peek() != Tag.CASEDEF then tpe(reader) else first
          Type.Match(scrutinee, readUntil(reader, end)(matchCase(reader)))
        case Tag.BIND =>
          val end = reader.lengthEnd()
          val name = this.name(reader)
          reader.skipTo(end)
          Type.TypeRef(Type.NoPrefix, name)
        case Tag.ANDtype =>
          val end = reader.lengthEnd()
          val left = tpe(reader)
          val right = tpe(reader)
          reader.skipTo(end)
          Type.And(left, right)
        case Tag.ORtype =>
          val end = reader.lengthEnd()
          val left = tpe(reader)
          val right = tpe(reader)
          reader.skipTo(end)
          Type.Or(left, right)
        case Tag.ANNOTATEDtype | Tag.ANNOTATEDtpt =>
          val end = reader.lengthEnd()
          val underlying = tpe(reader)
          val annotation = parent(reader)
          reader.skipTo(end)
          (underlying, annotation) match
            case (Type.Applied(_, Chunk(element)), Type.TypeRef(Type.PackageRef(pkg), Name.Simple("Repeated")))
                if pkg.show == "scala.annotation.internal" =>
              Type.Repeated(element)
            case _ => underlying
        case Tag.INLINED | Tag.FLEXIBLEtype =>
          val end = reader.lengthEnd()
          val underlying = tpe(reader)
          reader.skipTo(end)
          underlying
        case Tag.TYPEBOUNDS =>
          val end = reader.lengthEnd()
          val low = tpe(reader)
          val bounds =
            if reader.position < end && !isVariance(reader.peek()) then Type.Bounds(low, tpe(reader)) else low
          reader.skipTo(end)
          bounds
        // An opaque type's alias, a third tree, is left out.
        case Tag.TYPEBOUNDStpt =>
          val end = reader.lengthEnd()
          val low = tpe(reader)
          val high = if reader.position < end then tpe(reader) else low
          reader.skipTo(end)
          Type.Bounds(low, high)
        case Tag.LAMBDAtpt =>
          val end = reader.lengthEnd()
          val parameters = readWhile(reader.peek() == Tag.TYPEPARAM)(typeParam(reader))
          val result = tpe(reader)
          reader.skipTo(end)
          Type.Lambda(parameters, result)
        case Tag.TYPELAMBDAtype =>
          val end = reader.lengthEnd()
          val result = tpe(reader)
          val parameters = lambdaParams(reader, end).map((name, bounds) => TypeParam(name, Set.empty, bounds))
          reader.skipTo(end)
          Type.Lambda(parameters, result)
        case tag =>
          constant(reader, tag) match
            case Present(value) => Type.Literal(value)
            case Absent         =>
              skipPayload(reader, tag)
              Type.Unknown(tag)

    /** The constant `tag` starts, its tag already read; Absent for any other tag, whose data is left unread. */
    private def constant(reader: TastyReader, tag: Int): Maybe[Constant] =
      import Constant.*
      tag match
        case Tag.UNITconst   => Present(UnitValue)
        case Tag.FALSEconst  => Present(BooleanValue(false))
        case Tag.TRUEconst   => Present(BooleanValue(true))
        case Tag.NULLconst   => Present(NullValue)
        case Tag.BYTEconst   => Present(ByteValue(reader.int().toByte))
        case Tag.SHORTconst  => Present(ShortValue(reader.int().toShort))
        case Tag.CHARconst   => Present(CharValue(reader.nat().toChar))
        case Tag.INTconst    => Present(IntValue(reader.int()))
        case Tag.LONGconst   => Present(LongValue(reader.longInt()))
        case Tag.FLOATconst  => Present(FloatValue(JavaFloat.intBitsToFloat(reader.int())))
        case Tag.DOUBLEconst => Present(DoubleValue(JavaDouble.longBitsToDouble(reader.longInt())))
        case Tag.STRINGconst => Present(StringValue(name(reader).show))
        case Tag.CLASSconst  => Present(ClassValue(tpe(reader)))
        case _               => Absent
      end match
    end constant

    /** Joins nested refinements into one. */
    private def refined(parent: Type, refinements: Chunk[Member]): Type = parent match
      case Type.Refined(innerParent, inner) => Type.Refined(innerParent, inner ++ refinements)
      case _                                => Type.Refined(parent, refinements)

    /** A refinement's declaration from its type: a type member for bounds, a method for a method type, else a val. */
    private def refinement(reader: TastyReader, name: Name): Member =
      reader.peek() match
        case Tag.SHAREDtype =>
          reader.skipByte()
          refinement(readerAt(reader.nat()), name)
        case Tag.TYPEBOUNDS                => Member.TypeDef(name, Set.empty, tpe(reader), line = Absent)
        case Tag.METHODtype | Tag.POLYtype =>
          val (clauses, result) = methodType(reader)
          Member.DefDef(name, Set.empty, clauses, result, line = Absent)
        case Tag.BYNAMEtype =>
          reader.skipByte()
          Member.DefDef(name, Set.empty, Chunk.empty, tpe(reader), line = Absent)
        case _ => Member.ValDef(name, Set.empty, tpe(reader), line = Absent)

    /** A method type's parameter clauses and its final result type. */
    private def methodType(reader: TastyReader): (Chunk[ParamClause], Type) =
      reader.peek() match
        case Tag.SHAREDtype =>
          reader.skipByte()
          val address = reader.nat()
          val tag = readerAt(address).peek()
          if tag == Tag.METHODtype || tag == Tag.POLYtype then methodType(readerAt(address))
          else (Chunk.empty, sharedAt(address))
        case Tag.METHODtype | Tag.POLYtype =>
          val tag = reader.byte()
          val end = reader.lengthEnd()
          val (clauses, result) = methodType(reader)
          val params = lambdaParams(reader, end)
          val clause =
            if tag == Tag.POLYtype then
              ParamClause.Types(params.map((name, bounds) => TypeParam(name, Set.empty, bounds)))
            else
              val modifiers = readUntil(reader, end)(reader.byte()).toSet.flatMap(modifierTags.get)
              ParamClause.Terms(params.map((name, tpe) => TermParam(name, modifiers, tpe)))
          reader.skipTo(end)
          (clause +: clauses, result)
        case _ => (Chunk.empty, tpe(reader))

    /** A lambda type's parameters, after its result: each a type, then a name, up to the modifiers. */
    private def lambdaParams(reader: TastyReader, end: Int): Chunk[(Name, Type)] =
      readWhile(reader.position < end && !isModifier(reader.peek())):
        val tpe = this.tpe(reader)
        (name(reader), tpe)

    /** Parameter `index` of the lambda type at `binder`, by its name. */
    private def paramRef(binder: Int, index: Int): Type =
      val reader = readerAt(binder)
      val tag = reader.byte()
      if tag == Tag.POLYtype || tag == Tag.TYPELAMBDAtype || tag == Tag.METHODtype then
        val end = reader.lengthEnd()
        skipTree(reader)
        for _ <- 0 until index if reader.position < end do
          skipTree(reader)
          reader.skipNumber()
        if reader.position < end && !isModifier(reader.peek()) then
          skipTree(reader)
          val name = this.name(reader)
          if tag == Tag.METHODtype then Type.TermRef(Type.NoPrefix, name) else Type.TypeRef(Type.NoPrefix, name)
        else Type.Unknown(Tag.PARAMtype)
      else Type.Unknown(Tag.PARAMtype)
    end paramRef

    /** A match type's case; one with type variables is a type lambda over the case. */
    private def matchCase(reader: TastyReader): MatchCase =
      reader.byte() match
        case Tag.MATCHCASEtype | Tag.CASEDEF =>
          val end = reader.lengthEnd()
          val pattern = tpe(reader)
          val result = tpe(reader)
          reader.skipTo(end)
          MatchCase(pattern, result)
        case Tag.TYPELAMBDAtype =>
          val end = reader.lengthEnd()
          val result = matchCase(reader)
          reader.skipTo(end)
          result
        case Tag.SHAREDtype => matchCase(readerAt(reader.nat()))
        case tag            =>
          skipPayload(reader, tag)
          MatchCase(Type.Unknown(tag), Type.Unknown(tag))

    private def isVariance(tag: Int): Boolean =
      tag == Tag.STABLE || tag == Tag.COVARIANT || tag == Tag.CONTRAVARIANT

    private def isTermParam(tag: Int): Boolean =
      tag == Tag.PARAM || tag == Tag.EMPTYCLAUSE || tag == Tag.SPLITCLAUSE

    private def sharedAt(address: Int): Type =
      shared.get(address) match
        case Some(known) => known
        case None        =>
          shared(address) = Type.Unknown(Tag.SHAREDtype)
          val decoded = tpe(readerAt(address))
          shared(address) = decoded
          decoded

    /** The name of the definition at `address`. */
    private def nameAt(address: Int): Name =
      val reader = readerAt(address)
      reader.byte() match
        case Tag.SELFDEF                                                                  => name(reader)
        case Tag.VALDEF | Tag.DEFDEF | Tag.TYPEDEF | Tag.TYPEPARAM | Tag.PARAM | Tag.BIND =>
          val _ = reader.lengthEnd()
          name(reader)
        case tag => Name.Unknown(tag)

    private def readerAt(address: Int): TastyReader = TastyReader(bytes, start = address, end = bytes.length)

    private def name(reader: TastyReader): Name =
      val index = reader.nat()
      if index >= names.size then reader.fail(s"name $index isn't in the table")
      names(index)

    private def skipTree(reader: TastyReader): Unit = skipPayload(reader, reader.byte())

    /** Skips what follows `tag`, by its category. */
    private def skipPayload(reader: TastyReader, tag: Int): Unit =
      if tag >= Tag.firstLength then reader.skipTo(reader.lengthEnd())
      else if tag >= Tag.firstNatTree then
        reader.skipNumber()
        skipTree(reader)
      else if tag >= Tag.firstTree then skipTree(reader)
      else if tag >= Tag.firstNat then reader.skipNumber()

    private def readWhile[A](condition: => Boolean)(read: => A): Chunk[A] =
      val values = ArrayBuffer.empty[A]
      while condition do values += read
      Chunk.from(values)

    private def readUntil[A](reader: TastyReader, end: Int)(read: => A): Chunk[A] =
      val values = ArrayBuffer.empty[A]
      while reader.position < end do values += read
      reader.skipTo(end)
      Chunk.from(values)
  end Decoder
end Definitions
