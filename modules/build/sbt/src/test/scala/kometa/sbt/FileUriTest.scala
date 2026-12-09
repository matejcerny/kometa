package kometa.sbt

import kometa.domain.FileUri
import kyo.*
import kyo.test.*

class FileUriTest extends Test[Any]:
  "fromPath percent-encodes non-ASCII as UTF-8 bytes" in
    assert(FileUri.fromPath(Path("/work/ž")) == FileUri("file:///work/%C5%BE"))

  "fromPath escapes #, %, ? and +, and keeps -._~/" in
    assert(FileUri.fromPath(Path("/work/a#b%c?d+e-f._~g")) == FileUri("file:///work/a%23b%25c%3Fd%2Be-f._~g"))

  "toPath decodes $ and \\, which are special in a regex replacement" in
    assert(FileUri.toPath(FileUri("file:///work/%24A%5CB.scala")) == Present(Path("/work/$A\\B.scala")))

  "toPath decodes a multi-byte run in either hex case" in:
    assert(FileUri.toPath(FileUri("file:///work/%C5%BE")) == Present(Path("/work/ž")))
    assert(FileUri.toPath(FileUri("file:///work/%c5%be")) == Present(Path("/work/ž")))

  "toPath gives Absent for non-file schemes" in:
    assert(FileUri.toPath(FileUri("jar:file:///work/lib.jar!/A.class")) == Absent)
    assert(FileUri.toPath(FileUri("http://example.com/work/A.scala")) == Absent)

  "toPath drops the host" in
    assert(FileUri.toPath(FileUri("file://host/work/A.scala")) == Present(Path("/work/A.scala")))

  "toPath treats file:/a and file:///a the same" in:
    assert(FileUri.toPath(FileUri("file:/work/A.scala")) == FileUri.toPath(FileUri("file:///work/A.scala")))
    assert(FileUri.toPath(FileUri("file:/work/A.scala")) == Present(Path("/work/A.scala")))

  "toPath reverses fromPath" in:
    val paths =
      Chunk(Path("/work/a b/A.scala"), Path("/work/ž/A.scala"), Path("/work/100%.scala"), Path("/work/#A.scala"))
    paths.foreach(path => assert(FileUri.toPath(FileUri.fromPath(path)) == Present(path), path.toString))

end FileUriTest
