package kometa.bsp

import kyo.*
import kyo.test.*

class FileUriTest extends Test[Any]:
  "fromPath percent-encodes non-ASCII as UTF-8 bytes" in {
    assert(FileUri.fromPath(Path("/work/ž")) == "file:///work/%C5%BE")
  }

  "fromPath escapes #, %, ? and +, and keeps -._~/" in {
    assert(FileUri.fromPath(Path("/work/a#b%c?d+e-f._~g")) == "file:///work/a%23b%25c%3Fd%2Be-f._~g")
  }

  "toPath decodes $ and \\, which are special in a regex replacement" in {
    assert(FileUri.toPath("file:///work/%24A%5CB.scala") == Present(Path("/work/$A\\B.scala")))
  }

  "toPath decodes a multi-byte run in either hex case" in {
    assert(FileUri.toPath("file:///work/%C5%BE") == Present(Path("/work/ž")))
    assert(FileUri.toPath("file:///work/%c5%be") == Present(Path("/work/ž")))
  }
end FileUriTest
