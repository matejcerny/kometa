package kometa.tasty

import java.io.IOException
import java.util.zip.ZipFile
import kometa.domain.{ Definition, Kind, Location, ModuleClasspath, ParseError }
import kometa.tasty.domain.{ ClassKind, CompiledFile, FoundTasty }
import kyo.*
import scala.util.Using

/** Finds definitions by name in the source index, and the `.tasty` or Scala 2.13 class files holding them. */
object Lookup:
  private val sourcesSuffix = "-sources.jar"

  /** Compiled to a file of their own, except a top-level opaque type's companion. */
  private val ownFileKinds: Set[Kind] = Set(Kind.Class, Kind.Trait, Kind.Object, Kind.Enum)

  /** The definitions with full name `name`; without any, those it ends after a dot, as `Chunk.Indexed` ends
    * `kyo.Chunk.Indexed`.
    */
  def named(definitions: Chunk[Definition], name: String): Chunk[Definition] =
    val full = definitions.filter(_.name.value == name)
    if full.nonEmpty then full else definitions.filter(_.name.value.endsWith(s".$name"))

  /** `definition`'s file as `module` compiles against it, in the roots after `after` when given: a workspace
    * definition's in `module`'s class folder and the folders on its classpath, a dependency's in the jar on its
    * classpath matching its sources jar.
    */
  def file(definition: Definition, module: ModuleClasspath, after: Maybe[Path] = Absent)(using
      Frame
  ): Maybe[FoundTasty] < (Sync & Abort[FileSystemException | ParseError]) =
    val (roots, sourceFile) = definition.location match
      case Location.Workspace(path)              => (module.classFolder +: module.classpath.filterNot(isJar), path.name)
      case Location.Dependency(jar, _, _, entry) =>
        (module.classpath.filter(isBinary(jar, _)), Present(entry.value.split('/').last))
    find(
      roots,
      after,
      entries(definition.name.value, ownFileKinds.contains(definition.kind), sourceFile.map(withoutExtension))
    )

  /** Whether `root` is sources jar `jar`'s binary: `X.jar` for `X-sources.jar`, in the same folder, as artifacts of
    * different groups may share file names. Ivy layouts keep a sources jar in `srcs/` and its binary in a sibling
    * folder; sbt 2's boot `scala-library.jar` matches by name alone.
    */
  def isBinary(jar: Path, root: Path): Boolean =
    val binary = jar.name.map(_.stripSuffix(sourcesSuffix) + ".jar")
    val inIvy = jar.parent.flatMap(_.name).contains("srcs")
    val folderLevels = if inIvy then 2 else 1
    val together = jar.parts.dropRight(folderLevels) == root.parts.dropRight(folderLevels)
    jarName(root).exists(binary.contains) && (together || jarName(root) != root.name)

  /** `root`'s file name as its sources jar names it. sbt 2 puts its boot folder's unversioned
    * `scala-3.9.0/lib/scala-library.jar` on classpaths; since Scala 3.8, the library's version is Scala's.
    */
  def jarName(root: Path): Maybe[String] =
    root.name.map: name =>
      root.parts.reverse.slice(1, 3) match
        case Seq("lib", s"scala-$version") if isJar(root) && !name.endsWith(s"-$version.jar") =>
          s"${name.stripSuffix(".jar")}-$version.jar"
        case _ => name

  /** Class `name`'s file, from the first root on `module`'s classpath holding it, after `after` when given. */
  def parent(name: String, module: ModuleClasspath, after: Maybe[Path] = Absent)(using
      Frame
  ): Maybe[FoundTasty] < (Sync & Abort[FileSystemException | ParseError]) =
    find(module.classpath, after, entries(name, ownFile = true, sourceFile = Absent))

  /** Most likely first: `name`'s own file, its source file's top-level definitions, then the files of the classes and
    * package objects it may be nested in, innermost first; `.tasty` files before class files. Scala 2 keeps an object's
    * signature in `O.class` and a nested class's in its outer class's file.
    */
  private def entries(name: String, ownFile: Boolean, sourceFile: Maybe[String]): Chunk[String] =
    val segments = Chunk.from(name.split('.')).map(Mangling.encode)
    def classFiles(count: Int): Chunk[String] =
      val path = segments.take(count).mkString("/")
      Chunk(path, s"$path/package")
    val own = if ownFile then classFiles(segments.size) else Chunk.empty
    val enclosing = Chunk.from(segments.size - 1 to 1 by -1).flatMap(classFiles)
    val topLevel =
      sourceFile.map(file => (segments.dropRight(1) :+ s"${Mangling.encode(file)}$$package").mkString("/"))
    (own ++ topLevel.toChunk ++ enclosing).map(_ + ".tasty") ++ (own ++ enclosing).map(_ + ".class")

  /** The first of `roots`, after `after` when given, holding one of `entries`, with the first it holds; roots that
    * don't exist are skipped.
    */
  private def find(roots: Chunk[Path], after: Maybe[Path], entries: Chunk[String])(using
      Frame
  ): Maybe[FoundTasty] < (Sync & Abort[FileSystemException | ParseError]) =
    // Classpaths may repeat a root; resuming after its first copy must skip the rest.
    val unique = roots.distinct
    Kyo.findFirst(after.fold(unique)(root => unique.dropWhile(_ != root).drop(1))): root =>
      Path
        .runReadOnly(root.isDirectory)
        .map: folder =>
          if folder then Kyo.findFirst(entries)(entry => inFolder(root, entry))
          else inJar(root, entries)

  private def inFolder(folder: Path, entry: String)(using
      Frame
  ): Maybe[FoundTasty] < (Sync & Abort[FileSystemException | ParseError]) =
    val file = folder / entry
    Path
      .runReadOnly(file.exists)
      .map: exists =>
        if exists then Path.runReadOnly(file.readBytes).map(bytes => Abort.get(parsed(folder, entry, bytes)))
        else Absent

  private def inJar(jar: Path, entries: Chunk[String])(using
      Frame
  ): Maybe[FoundTasty] < (Sync & Abort[FileSystemException | ParseError]) =
    Path
      .runReadOnly(jar.exists)
      .map: exists =>
        if !exists then Absent
        else
          Sync
            .defer:
              Abort.catching[IOException](FileIOException(jar, FileSystemOperation.Read, _)):
                Using.resource(ZipFile(jar.toString)): zip =>
                  val found = entries.iterator
                    .flatMap(entry => Option(zip.getEntry(entry)))
                    .map: zipEntry =>
                      val bytes = Using.resource(zip.getInputStream(zipEntry))(_.readAllBytes())
                      parsed(jar, zipEntry.getName, Span.fromUnsafe(bytes))
                    .find:
                      case Right(Absent) => false
                      case _             => true
                  found.getOrElse(Right(Absent))
            .map(Abort.get(_))

  /** The `.tasty` file at `entry`, or the class file when it holds a Scala 2.13 signature. */
  private def parsed(root: Path, entry: String, bytes: Span[Byte]): Either[ParseError, Maybe[FoundTasty]] =
    val file =
      if entry.endsWith(".tasty") then Tasty.read(bytes).map(file => Present(CompiledFile.Tasty(file)))
      else
        ClassFiles
          .read(bytes)
          .flatMap: classFile =>
            if classFile.kind != ClassKind.Scala2 then Right(Absent)
            else
              Pickles
                .read(classFile)
                .map: pickle =>
                  Maybe.when(Pickles.isSupported(pickle))(
                    CompiledFile.Scala2(pickle, PickleDefinitions.sourcePath(classFile))
                  )
    file.map(_.map(FoundTasty(root, entry, _)))
  end parsed

  private def isJar(root: Path): Boolean = root.name.exists(_.endsWith(".jar"))

  private def withoutExtension(file: String): String =
    val dot = file.lastIndexOf('.')
    if dot > 0 then file.take(dot) else file
end Lookup
