package kometa.sbt

object Colors:
  // sbt 1.x colors the failed task's name when its terminal supports color; Scala 3 colors messages by default.
  private val colorCode = "\u001b\\[[0-9;]*m".r

  def strip(text: String): String = colorCode.replaceAllIn(text, "")
