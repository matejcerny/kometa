package kometa.tasty

import kyo.*
import kyo.test.*

class ManglingTest extends Test[Any]:
  "operators and other characters that aren't Java's are encoded" in:
    val encoded = Chunk("::", "→", "unary_!", "a+=").map(Mangling.encode)
    assert(encoded == Chunk("$colon$colon", "$u2192", "unary_$bang", "a$plus$eq"), encoded.toString)

  "mangled names decode as the source writes them, other dollars stay" in:
    val decoded = Chunk("$colon$colon", "$u2192", "unary_$bang", "a$plus$eq", "x$default$1", "$init$", "$uZZZZ", "$")
      .map(Mangling.decode)
    assert(decoded == Chunk("::", "→", "unary_!", "a+=", "x$default$1", "$init$", "$uZZZZ", "$"), decoded.toString)
