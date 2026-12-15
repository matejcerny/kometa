package kometa.tasty

import java.io.IOException
import java.util.zip.ZipFile
import kometa.domain.ParseError
import kometa.tasty.domain.*
import kyo.*
import scala.collection.mutable.ArrayBuffer
import scala.util.{ Using, boundary }

/** Reads `.tasty` files: the header, the name table and the section index. */
object Tasty:
  private val magic = Chunk(0x5c, 0xa1, 0xab, 0x1f)
  private val supportedMajor = 28
  private val uuidLength = 16

  /** Name table tags; any other tag reads as [[Name.Unknown]]. */
  private object NameTag:
    inline val Utf8 = 1
    inline val Qualified = 2
    inline val Expanded = 3
    inline val ExpandPrefix = 4
    inline val Unique = 10
    inline val DefaultGetter = 11
    inline val SuperAccessor = 20
    inline val InlineAccessor = 21
    inline val BodyRetainer = 22
    inline val ObjectClass = 23
    inline val TargetSigned = 62
    inline val Signed = 63

  /** The file at `entry` of `root`, a class folder or a jar, e.g. `kyo/Chunk.tasty`; Absent when there's none. */
  def read(root: Path, entry: String)(using
      Frame
  ): Maybe[TastyFile] < (Sync & Abort[FileSystemException | ParseError]) =
    for
      folder <- Path.runReadOnly(root.isDirectory)
      bytes <- if folder then fileBytes(root / entry) else jarBytes(root, entry)
      file <- parse(bytes)
    yield file

  def read(bytes: Span[Byte]): Either[ParseError, TastyFile] =
    boundary:
      val reader = TastyReader(bytes.toArrayUnsafe, start = 0, end = bytes.size)
      val header = this.header(reader)
      val names = this.names(reader)
      Right(TastyFile(header, names, sections(reader, names)))

  private def parse(bytes: Maybe[Span[Byte]])(using Frame): Maybe[TastyFile] < Abort[ParseError] =
    bytes match
      case Present(bytes) => Abort.get(read(bytes)).map(Present(_))
      case Absent         => Absent

  private def fileBytes(file: Path)(using Frame): Maybe[Span[Byte]] < (Sync & Abort[FileSystemException]) =
    Path
      .runReadOnly(file.exists)
      .map: exists =>
        if exists then Path.runReadOnly(file.readBytes).map(Present(_)) else Absent

  private def jarBytes(jar: Path, entry: String)(using Frame): Maybe[Span[Byte]] < (Sync & Abort[FileSystemException]) =
    Sync.defer:
      Abort.catching[IOException](FileIOException(jar, FileSystemOperation.Read, _)):
        Using.resource(ZipFile(jar.toString)): zip =>
          Maybe(zip.getEntry(entry)).map: found =>
            Using.resource(zip.getInputStream(found))(stream => Span.fromUnsafe(stream.readAllBytes()))

  private def header(reader: TastyReader): TastyHeader =
    if !magic.forall(_ == reader.byte()) then reader.fail("not a TASTy file")
    val major = reader.nat()
    if major != supportedMajor then reader.fail(s"TASTy $major.x isn't supported, only $supportedMajor.x")
    val minor = reader.nat()
    val experimental = reader.nat()
    val tooling = reader.utf8(reader.nat())
    reader.skipTo(reader.position + uuidLength)
    TastyHeader(major, minor, experimental, tooling)

  private def names(reader: TastyReader): Chunk[Name] =
    val end = reader.lengthEnd()
    val names = ArrayBuffer.empty[Name]
    while reader.position < end do names += name(reader, names)
    reader.skipTo(end)
    Chunk.from(names)

  /** A name whose references point to `earlier` names, as the compiler writes them. */
  private def name(reader: TastyReader, earlier: collection.Seq[Name]): Name =
    val tag = reader.byte()
    val end = reader.lengthEnd()
    def reference(): Name = resolve(reader, earlier, reader.nat())
    def parameters(): Chunk[ParamSig] =
      readUntil(reader.position >= end):
        val value = reader.int()
        if value < 0 then ParamSig.TypeParameters(-value) else ParamSig.Term(resolve(reader, earlier, value))
    val name = tag match
      case NameTag.Utf8         => Name.Simple(reader.utf8(end - reader.position))
      case NameTag.Qualified    => Name.Qualified(reference(), reference())
      case NameTag.Expanded     => Name.Expanded(reference(), reference())
      case NameTag.ExpandPrefix => Name.ExpandPrefix(reference(), reference())
      case NameTag.Unique       =>
        val separator = reference().show
        val number = reader.nat()
        val underlying = if reader.position < end then Present(reference()) else Absent
        Name.Unique(underlying, separator, number)
      case NameTag.DefaultGetter  => Name.DefaultGetter(reference(), reader.nat())
      case NameTag.SuperAccessor  => Name.SuperAccessor(reference())
      case NameTag.InlineAccessor => Name.InlineAccessor(reference())
      case NameTag.BodyRetainer   => Name.BodyRetainer(reference())
      case NameTag.ObjectClass    => Name.ObjectClass(reference())
      case NameTag.Signed         =>
        val original = reference()
        Name.Signed(original, target = original, result = reference(), parameters())
      case NameTag.TargetSigned => Name.Signed(reference(), reference(), reference(), parameters())
      case unknown              => Name.Unknown(unknown)
    reader.skipTo(end)
    name
  end name

  private def resolve(reader: TastyReader, names: collection.Seq[Name], index: Int): Name =
    if index >= names.size then reader.fail(s"name $index isn't in the table")
    names(index)

  private def sections(reader: TastyReader, names: Chunk[Name]): Chunk[Section] =
    readUntil(reader.atEnd):
      val name = resolve(reader, names, reader.nat()).show
      Section(name, reader.bytesTo(reader.lengthEnd()))

  private def readUntil[A](done: => Boolean)(read: => A): Chunk[A] =
    Chunk.from(Iterator.continually(()).takeWhile(_ => !done).map(_ => read))
end Tasty
