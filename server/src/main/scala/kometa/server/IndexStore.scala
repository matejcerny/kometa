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
  import IndexStore.{ Found, IndexedRow, Requested, Row }

  /** Whether `jar` is indexed at `stamp`, even with no definitions. */
  def has(jar: Path, stamp: PathStat)(using Frame): Boolean < (Async & Abort[SqlException]) =
    DB.run(client)(indexed(jar, stamp))

  /** Each of `jars`' definitions in outline order that `DependencyIndex.best` keeps for `query`, `kinds` and `limit`,
    * in `jars` order. Absent for a jar unless it's indexed at its stamp.
    */
  def search(jars: Chunk[(SourcesJar, PathStat)], query: String, kinds: Set[Kind], limit: Int)(using
      Frame
  ): Chunk[Maybe[Chunk[Definition]]] < (Async & Abort[SqlException]) =
    val requested =
      Json.encode(jars.map((jar, stamp) => Requested(jar.path.toString, stamp.sizeBytes, stamp.lastModifiedMs)))
    // SQLite reads a negative limit as none.
    val nonNegativeLimit = limit.max(0)
    val matched = matches(query, kinds)
    val ranked = rank(query)
    val copies = rows(sql"(name, kind, signature) IN kept")
    // One JSON value, since the driver reads each column value slowly. `json` nests the rows instead of quoting them.
    // A jar's best rows hold its best copy keys unless they repeat one. Grouping every jar's matches is slower.
    val selected = DB.run(client):
      sql"""WITH indexed AS MATERIALIZED (
              SELECT requested.key AS position, jar.id AS id
              FROM json_each($requested) AS requested
              JOIN jar ON jar.path = requested.value ->> 'path' AND jar.outline_version = ${outlineVersion.value}
              AND jar.size_bytes = requested.value ->> 'sizeBytes'
              AND jar.modified_ms = requested.value ->> 'modifiedMs'
            ),
            best_rows AS MATERIALIZED (
              SELECT indexed.position, indexed.id AS jar, name, kind, signature, ordinal, $ranked AS rank
              FROM indexed CROSS JOIN definition ON definition.jar = indexed.id AND ordinal IN (
                SELECT ordinal FROM definition WHERE jar = indexed.id AND $matched
                ORDER BY $ranked, ordinal LIMIT $nonNegativeLimit
              )
            ),
            repeating AS (
              SELECT DISTINCT position, jar FROM best_rows GROUP BY jar, name, kind, signature HAVING count(*) > 1
            ),
            first_copies AS (
              SELECT repeating.position, repeating.jar, name, kind, signature, ordinal, $ranked AS rank
              FROM repeating CROSS JOIN definition ON definition.jar = repeating.jar AND ordinal IN (
                SELECT min(ordinal) FROM definition WHERE jar = repeating.jar AND $matched
                GROUP BY name, kind, signature ORDER BY min($ranked), min(ordinal) LIMIT $nonNegativeLimit
              )
            ),
            kept AS (
              SELECT name, kind, signature FROM (SELECT * FROM best_rows UNION ALL SELECT * FROM first_copies)
              GROUP BY name, kind, signature ORDER BY min(rank), min((position << 32) | ordinal) LIMIT $nonNegativeLimit
            )
            SELECT json_group_array(json_object('position', jar.position, 'rows', json(($copies))))
            FROM indexed AS jar"""
        .as[String]
        .run
    selected
      .map(texts => decoded[Chunk[Found]](texts.headMaybe.getOrElse("[]")))
      .map: found =>
        val byPosition = found.map(indexed => indexed.position -> indexed.rows).toMap
        jars.zipWithIndex.map:
          case ((jar, _), position) => Maybe.fromOption(byPosition.get(position)).map(_.map(definition(jar, _)))
  end search

  /** `Search`'s order of the dependency definitions that `matches` keeps for `query`, best first. */
  private def rank(query: String): Sql.Fragment[Any] =
    val needle = query.toLowerCase(Locale.ROOT)
    // Lowercasing changes the length of `İ` only.
    val simpleName =
      sql"""CASE WHEN instr(name, 'İ') = 0 THEN substr(name, length(name) - length(lower_simple_name) + 1)
            ELSE substr(name, length(rtrim(name, replace(name, '.', ''))) + 1) END"""
    val caseRank =
      sql"""CASE WHEN $simpleName = $query OR name = $query THEN 0
            WHEN instr($simpleName, $query) = 1 OR instr(name, $query) = 1 THEN 1
            WHEN instr($simpleName, $query) > 0 THEN 2 END"""
    // Matching case means the same rank as ignoring it, as in `Search`.
    sql"""CASE
            WHEN lower_simple_name = $needle OR lower_name = $needle THEN CASE $caseRank WHEN 0 THEN 0 ELSE 1 END
            WHEN instr(lower_simple_name, $needle) = 1 OR instr(lower_name, $needle) = 1 THEN
              CASE $caseRank WHEN 1 THEN 2 ELSE 3 END
            ELSE CASE $caseRank WHEN 2 THEN 4 ELSE 5 END
          END"""
  end rank

  /** Definitions that `Search` matches on `query` and `kinds`. */
  private def matches(query: String, kinds: Set[Kind]): Sql.Fragment[Any] =
    val needle = query.toLowerCase(Locale.ROOT)
    sql"""(instr(lower_simple_name, $needle) > 0 OR instr(lower_name, $needle) = 1)
          AND ${ofKinds(if kinds.isEmpty then Kind.values.toSet else kinds)}"""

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
      sql"""SELECT (${rows(filter)})
            FROM jar WHERE path = ${jar.path.toString} AND outline_version = ${outlineVersion.value}
            AND size_bytes = ${stamp.sizeBytes} AND modified_ms = ${stamp.lastModifiedMs}"""
        .as[String]
        .run
    selected
      .map(_.headMaybe)
      .map:
        case Absent        => Absent
        case Present(text) => decoded[Chunk[Row]](text).map(rows => Present(rows.map(definition(jar, _))))
  end filtered

  /** A JSON array of the `Row`s of `jar.id` that `filter` keeps, in outline order. */
  private def rows(filter: Sql.Fragment[Any]): Sql.Fragment[Any] =
    sql"""SELECT json_group_array(json_object(
            'name', name, 'kind', kind, 'entry', entry, 'line', line, 'firstLine', first_line,
            'lastLine', last_line, 'signature', signature
          ) ORDER BY ordinal)
          FROM definition WHERE definition.jar = jar.id AND $filter"""

  private def decoded[A: Schema](text: String)(using Frame): A < Abort[SqlException] =
    Json
      .decode[A](text, maxCollectionSize = Int.MaxValue)
      .foldError(
        Kyo.lift(_),
        error => Abort.fail(SqlDecodeJsonException(text.take(100), error.failureOrPanic))
      )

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
    // Inlined, since the driver copies a bound value byte by byte, and SQL text in bulk.
    val insertDefinitions =
      sql"""INSERT INTO definition (jar, ordinal, name, lower_name, lower_simple_name, kind, entry, line,
              first_line, last_line, signature)
            SELECT jar.id, key, value ->> '$$.row.name', value ->> 'lowerName', value ->> 'lowerSimpleName',
              value ->> '$$.row.kind', value ->> '$$.row.entry', value ->> '$$.row.line',
              value ->> '$$.row.firstLine', value ->> '$$.row.lastLine', value ->> '$$.row.signature'
            FROM jar, json_each(${literal(rows)})
            WHERE jar.path = $path AND jar.outline_version = $version""".execute
    for
      _ <- sql"DELETE FROM jar WHERE path = $path AND outline_version = $version".execute
      _ <- sql"""INSERT INTO jar (path, outline_version, size_bytes, modified_ms)
                 VALUES ($path, $version, ${stamp.sizeBytes}, ${stamp.lastModifiedMs})""".execute
      _ <- Abort.recover[SqlException](error => Abort.fail(withShortSql(error)))(insertDefinitions)
    yield ()
  end replace

  /** `error` with only the start of its SQL, which may inline megabytes of rows. */
  private def withShortSql(error: SqlException)(using Frame): SqlException =
    error match
      case server: SqlServerException =>
        SqlServerException(
          server.sqlState,
          server.severity,
          server.serverMessage,
          server.detail,
          server.hint,
          server.position,
          server.extra,
          server.sqlText.map(_.take(KyoException.maxMessageLength)),
          server.paramCount,
          server.connectionId
        )
      case other => other

  /** `text` as an SQL string literal. */
  private def literal(text: String): Sql.Fragment[Any] =
    Sql.Fragment.lit(s"'${text.replace("'", "''")}'")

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

  /** A jar to search at its stamp. */
  final private case class Requested(path: String, sizeBytes: Long, modifiedMs: Long) derives Schema

  /** The rows found in the requested jar at `position`, which is indexed at its stamp. */
  final private case class Found(position: Int, rows: Chunk[Row]) derives Schema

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
