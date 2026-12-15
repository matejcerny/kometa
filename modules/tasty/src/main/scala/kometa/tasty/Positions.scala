package kometa.tasty

import kometa.domain.SourceLine
import kometa.tasty.domain.Section
import scala.collection.Searching.{ Found, InsertionPoint }

/** Reads a `.tasty` file's Positions section. */
private[tasty] object Positions:
  /** Names the file of the tree recorded before it, e.g. code inlined into a body. */
  private inline val SOURCE = 4

  /** The line of each recorded tree's point, e.g. a definition's name, by the tree's address in the ASTs section. */
  def lines(section: Section)(using Malformed): Map[Int, SourceLine] =
    val reader = TastyReader(section.bytes.toArrayUnsafe, start = 0, end = section.bytes.size)
    val lineSizes = Iterator.fill(reader.nat())(reader.nat()).toArray
    val lineStarts = lineSizes.scanLeft(0)(_ + _ + 1).init
    def lineOf(offset: Int): SourceLine = lineStarts.search(offset) match
      case Found(index)          => SourceLine(index + 1)
      case InsertionPoint(index) => SourceLine(index)
    val lines = Map.newBuilder[Int, SourceLine]
    var address = 0
    var start = 0
    while !reader.atEnd do
      val header = reader.int()
      if header == SOURCE then reader.skipNumber()
      else
        address += header >> 3
        if (header & 4) != 0 then start += reader.int()
        if (header & 2) != 0 then reader.skipNumber()
        val point = if (header & 1) != 0 then start + reader.int() else start
        lines += address -> lineOf(point)
    lines.result()
  end lines
end Positions
