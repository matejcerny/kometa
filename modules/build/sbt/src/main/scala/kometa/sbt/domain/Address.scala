package kometa.sbt.domain

import java.net.URI
import kyo.*
import scala.util.Try

/** Where sbt listens, per its `serverConnectionType`. */
private[sbt] enum Address derives CanEqual:
  case Unix(socket: Path)
  case Tcp(host: String, port: Int)

private[sbt] object Address:
  /** sbt writes `local:///<escaped path>` or `tcp://<host>:<port>`. */
  def of(uri: String): Option[Address] =
    Try(URI(uri)).toOption.flatMap: parsed =>
      parsed.getScheme match
        case "local" => Option(parsed.getPath).filter(_.startsWith("/")).map(path => Unix(Path(path)))
        case "tcp"   => Option(parsed.getHost).filter(_ => parsed.getPort >= 0).map(Tcp(_, parsed.getPort))
        case _       => None
