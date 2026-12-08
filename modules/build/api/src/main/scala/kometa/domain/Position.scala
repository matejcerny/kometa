package kometa.domain

/** Zero-based, as in BSP. */
final case class Position(line: Int, character: Int) derives CanEqual
