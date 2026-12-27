package kometa.server

import java.util.Locale
import kometa.domain.{
  Definition,
  DefinitionName,
  JarEntry,
  Kind,
  LineRange,
  Location,
  Signature,
  SourceLine,
  SourcesJar
}
import kometa.server.domain.OutlineVersion
import kyo.*
import kyo.Path.PathStat

/** Jars' complete indexes in a SQLite file every Kometa process shares, one per jar path and outline version. */
final class IndexStore private (client: SqlClient, outlineVersion: OutlineVersion, writing: Meter):
  import IndexStore.{ IndexedRow, Row }

  /** Whether `jar` is indexed at `stamp`, even with no definitions. */
  def has(jar: Path, stamp: PathStat)(using Frame): Boolean < (Async & Abort[SqlException]) =
    DB.run(client)(indexed(jar, stamp))

  /** `jar`'s definitions in outline order that `Search` matches on `query` and `kinds`. Absent unless `jar` is indexed
    * at `stamp`.
    */
  def matching(jar: SourcesJar, stamp: PathStat, query: String, kinds: Set[Kind])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
    val needle = query.toLowerCase(Locale.ROOT)
    filtered(
      jar,
      stamp,
      sql"""(instr(lower_simple_name, $needle) > 0 OR instr(lower_name, $needle) = 1)
            AND ${ofKinds(if kinds.isEmpty then Kind.values.toSet else kinds)}"""
    )

  /** `jar`'s definitions in outline order that are in `entries`, so no other entry's rows are read. Absent unless `jar`
    * is indexed at `stamp`.
    */
  def definitions(jar: SourcesJar, stamp: PathStat, entries: Set[JarEntry])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
    val names = Json.encode(Chunk.from(entries.map(_.value)))
    filtered(jar, stamp, sql"entry IN (SELECT value FROM json_each($names))")

  /** `jar`'s definitions in outline order that `Lookup.named` may pick for `name`, and those of `ownerKinds` it may
    * pick for `owner`. Absent unless `jar` is indexed at `stamp`.
    */
  def named(jar: SourcesJar, stamp: PathStat, name: String, owner: String, ownerKinds: Set[Kind])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
    val ofOwner = sql"(${namedLike(owner)} AND ${ofKinds(ownerKinds)})"
    filtered(jar, stamp, sql"(${namedLike(name)} OR $ofOwner)")

  /** `jar`'s definitions in outline order of `kinds` whose full name is one of `names`. Absent unless `jar` is indexed
    * at `stamp`.
    */
  def fullNamed(jar: SourcesJar, stamp: PathStat, names: Set[String], kinds: Set[Kind])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
    val encoded = Json.encode(Chunk.from(names))
    filtered(jar, stamp, sql"name IN (SELECT value FROM json_each($encoded)) AND ${ofKinds(kinds)}")

  /** Named `name`, or ending in `.name`, as `Lookup.named` matches. */
  private def namedLike(name: String): Sql.Fragment[Any] =
    val suffix = s".$name"
    sql"(name = $name OR substr(name, -length($suffix)) = $suffix)"

  private def ofKinds(kinds: Set[Kind]): Sql.Fragment[Any] =
    val names = Json.encode(Chunk.from(kinds).map(_.toString))
    sql"kind IN (SELECT value FROM json_each($names))"

  /** The `definitions` that `filter` keeps. */
  private def filtered(jar: SourcesJar, stamp: PathStat, filter: Sql.Fragment[Any])(using
      Frame
  ): Maybe[Chunk[Definition]] < (Async & Abort[SqlException]) =
    // One JSON value per jar, since the driver reads each column value slowly.
    val selected = DB.run(client):
      sql"""SELECT (
              SELECT json_group_array(json_object(
                'name', name, 'kind', kind, 'entry', entry, 'line', line, 'firstLine', first_line,
                'lastLine', last_line, 'signature', signature
              ) ORDER BY ordinal)
              FROM definition WHERE definition.jar = jar.id AND $filter
            )
            FROM jar WHERE path = ${jar.path.toString} AND outline_version = ${outlineVersion.value}
            AND size_bytes = ${stamp.sizeBytes} AND modified_ms = ${stamp.lastModifiedMs}"""
        .as[String]
        .run
    selected
      .map(_.headMaybe)
      .map:
        case Absent        => Absent
        case Present(text) =>
          Json
            .decode[Chunk[Row]](text, maxCollectionSize = Int.MaxValue)
            .foldError(
              rows => Present(rows.map(definition(jar, _))),
              error => Abort.fail(SqlDecodeJsonException(text.take(100), error.failureOrPanic))
            )
  end filtered

  /** Stores `definitions`, outlined from `jar` at `stamp`, as its complete index. Skipped when `jar` is indexed at
    * `stamp` already, or is no longer at `stamp`, so an older outline never replaces a newer one.
    */
  def publish(jar: Path, stamp: PathStat, definitions: Chunk[Definition])(using
      Frame
  ): Unit < (Async & Abort[SqlException]) =
    val rows = Json.encode(definitions.collect:
      case Definition(name, kind, Location.Dependency(_, _, _, entry), line, lines, signature) =>
        val lowerName = name.value.toLowerCase(Locale.ROOT)
        IndexedRow(
          Row(name.value, kind, entry.value, line.value, lines.first.value, lines.last.value, signature.value),
          lowerName,
          lowerName.substring(lowerName.lastIndexOf('.') + 1)
        ))
    // Serialized, so this client's writes don't hit the busy timeout.
    val written = writing.run:
      DB.run(client):
        DB.transaction:
          indexed(jar, stamp).map: found =>
            // Checked holding the write lock, so no newer outline can land before the commit.
            Abort
              .recover[FileSystemException](_ => false)(Path.runReadOnly(jar.stat).map(_ == stamp))
              .map(current => if found || !current then Kyo.unit else replace(jar, stamp, rows))
    // `writing` closes with the client.
    Abort.recover[Closed](_ => Abort.fail(SqlConnectionPoolClosedException()))(written)
  end publish

  private def indexed(jar: Path, stamp: PathStat)(using Frame): Boolean < (DB & Abort[SqlException]) =
    sql"""SELECT id FROM jar WHERE path = ${jar.toString} AND outline_version = ${outlineVersion.value}
          AND size_bytes = ${stamp.sizeBytes} AND modified_ms = ${stamp.lastModifiedMs}"""
      .as[Long]
      .run
      .map(_.nonEmpty)

  private def replace(jar: Path, stamp: PathStat, rows: String)(using Frame): Unit < (DB & Abort[SqlException]) =
    val path = jar.toString
    val version = outlineVersion.value
    for
      _ <- sql"DELETE FROM jar WHERE path = $path AND outline_version = $version".execute
      _ <- sql"""INSERT INTO jar (path, outline_version, size_bytes, modified_ms)
                 VALUES ($path, $version, ${stamp.sizeBytes}, ${stamp.lastModifiedMs})""".execute
      // One bound value per jar, since the driver binds each value slowly.
      _ <- sql"""INSERT INTO definition (jar, ordinal, name, lower_name, lower_simple_name, kind, entry, line,
                   first_line, last_line, signature)
                 SELECT jar.id, key, value ->> '$$.row.name', value ->> 'lowerName', value ->> 'lowerSimpleName',
                   value ->> '$$.row.kind', value ->> '$$.row.entry', value ->> '$$.row.line',
                   value ->> '$$.row.firstLine', value ->> '$$.row.lastLine', value ->> '$$.row.signature'
                 FROM jar, json_each($rows) WHERE jar.path = $path AND jar.outline_version = $version""".execute
    yield ()
  end replace

  private def definition(jar: SourcesJar, row: Row): Definition =
    val location = Location.Dependency(jar.path, jar.artifact, jar.version, JarEntry(row.entry))
    val lines = LineRange(SourceLine(row.firstLine), SourceLine(row.lastLine))
    Definition(DefinitionName(row.name), row.kind, location, SourceLine(row.line), lines, Signature(row.signature))
end IndexStore

object IndexStore:
  private[server] val defaultBusyTimeout: Duration = 1.minute

  /** Opens `file`, creating it and its folder if missing, for indexes at `outlineVersion`. A write waits up to
    * `busyTimeout` for another client's.
    */
  def init(file: Path, outlineVersion: OutlineVersion, busyTimeout: Duration = defaultBusyTimeout)(using
      Frame
  ): IndexStore < (Async & Scope & Abort[SqlException | FileSystemException]) =
    for
      _ <- Kyo.foreachDiscard(file.parent.toChunk)(folder => Path.run(folder.mkDir))
      // Kyo uses the pool's acquire timeout as SQLite's busy timeout.
      client <- SqlClient.init(s"sqlite://$file", SqlConfig(acquireTimeout = busyTimeout))
      _ <- DB.run(client)(Kyo.foreachDiscard(schema)(DB.executeRaw))
      writing <- Meter.initMutex
    yield IndexStore(client, outlineVersion, writing)

  private given Schema[Kind] = Schema.stringSchema.transform(Kind.valueOf)(_.toString)

  /** A definition without its jar. */
  final private case class Row(
      name: String,
      kind: Kind,
      entry: String,
      line: Int,
      firstLine: Int,
      lastLine: Int,
      signature: String
  ) derives Schema

  final private case class IndexedRow(row: Row, lowerName: String, lowerSimpleName: String)

  private val schema = Chunk(
    """CREATE TABLE IF NOT EXISTS jar (
         id INTEGER PRIMARY KEY,
         path TEXT NOT NULL,
         outline_version INTEGER NOT NULL,
         size_bytes INTEGER NOT NULL,
         modified_ms INTEGER NOT NULL,
         UNIQUE (path, outline_version)
       )""",
    """CREATE TABLE IF NOT EXISTS definition (
         jar INTEGER NOT NULL REFERENCES jar (id) ON DELETE CASCADE,
         ordinal INTEGER NOT NULL,
         name TEXT NOT NULL,
         lower_name TEXT NOT NULL,
         lower_simple_name TEXT NOT NULL,
         kind TEXT NOT NULL,
         entry TEXT NOT NULL,
         line INTEGER NOT NULL,
         first_line INTEGER NOT NULL,
         last_line INTEGER NOT NULL,
         signature TEXT NOT NULL,
         PRIMARY KEY (jar, ordinal)
       )"""
  )
end IndexStore
