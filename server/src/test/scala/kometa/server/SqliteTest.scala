package kometa.server

import kyo.*
import kyo.test.*

class SqliteTest extends Test[Any]:

  "two clients of one database file see each other's concurrent writes" in:
    for
      folder <- Path.run(Path.tempDir("kometa-sqlite"))
      // Built at run time, so the driver is found by runtime discovery.
      url = s"sqlite://${folder / "index.db"}"
      seen <- Scope.run:
        for
          first <- SqlClient.init(url)
          second <- SqlClient.init(url)
          _ <- DB.run(first)(DB.executeRaw("CREATE TABLE row (writer TEXT NOT NULL, number INTEGER NOT NULL)"))
          _ <- Async.zip(write(first, "first"), write(second, "second"))
          seenByFirst <- DB.run(first)(read)
          seenBySecond <- DB.run(second)(read)
        yield (seenByFirst, seenBySecond)
    yield
      val expected = Chunk("first", "second").flatMap(writer => Chunk.from(1L to rowsPerWriter).map((writer, _)))
      assert(seen == (expected, expected), seen.toString)

  private val rowsPerWriter = 50L

  private def write(client: SqlClient, writer: String)(using Frame): Unit < (Async & Abort[SqlException]) =
    DB.run(client):
      Kyo.foreachDiscard(Chunk.from(1L to rowsPerWriter)): number =>
        DB.transaction(sql"INSERT INTO row (writer, number) VALUES ($writer, $number)".execute).unit

  private def read(using Frame): Chunk[(String, Long)] < (DB & Async & Abort[SqlException]) =
    sql"SELECT writer, number FROM row ORDER BY writer, number".as[(String, Long)].run
end SqliteTest
