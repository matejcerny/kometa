package kometa.server.domain

import kometa.domain.Version
import kyo.*

/** An artifact's latest versions among those published. */
private[server] enum LatestVersions derives CanEqual:
  /** `newerPreRelease` is the newest pre-release, when newer than `stable`. */
  case Stable(stable: Version, newerPreRelease: Maybe[Version])

  case PreReleasesOnly(newest: Version)

  case NoVersions

private[server] object LatestVersions:
  private val zero = BigInt(0)

  // Least mature first; development builds rank with the first group.
  private val preReleaseRanks: Map[String, Int] =
    List(
      List("dev", "nightly", "snap", "snapshot"),
      List("alpha", "pre", "preview"),
      List("beta"),
      List("m", "mf", "milestone"),
      List("cr", "rc")
    ).zipWithIndex.flatMap((names, rank) => names.map(_ -> rank)).toMap

  private val stableMaturity = (preReleaseRanks.size, zero)

  /** The latest of `versions`, in the order `cs` lists them. */
  def of(versions: Chunk[String]): LatestVersions =
    val (stable, preReleases) = versions.partition(maturity(_) == stableMaturity)
    val newestPreRelease = newest(preReleases)
    newest(stable) match
      case Present(stable) =>
        Stable(Version(stable), newestPreRelease.filter(newness.gt(_, stable)).map(Version(_)))
      case Absent => newestPreRelease.fold(NoVersions)(preRelease => PreReleasesOnly(Version(preRelease)))

  /** The newest of `versions`; of equal ones, the last. */
  private def newest(versions: Chunk[String]): Maybe[String] =
    versions.foldLeft(Maybe.empty[String]): (newest, version) =>
      if newest.forall(newness.lteq(_, version)) then Present(version) else newest

  private val newness: Ordering[String] = (left, right) =>
    numbers(left)
      .zipAll(numbers(right), zero, zero)
      .map(_ compare _)
      .find(_ != 0)
      .getOrElse(Ordering[(Int, BigInt)].compare(maturity(left), maturity(right)))

  /** E.g. `List(5, 0, 0)` for `5.0.0.Alpha2`. */
  private def numbers(version: String): List[BigInt] =
    version.takeWhile(char => char.isDigit || char == '.').split('.').filter(_.nonEmpty).map(BigInt(_)).toList

  /** The rank and number of `version`'s pre-release, e.g. `rc`'s rank and `10` for `RC10`, or `stableMaturity`. */
  private def maturity(version: String): (Int, BigInt) =
    qualifiers(version) match
      // A development build, e.g. `0.19.0+12-1a2b3c4d`.
      case first :: _ if first.forall(_.isDigit) => (0, BigInt(first))
      case all                                   =>
        all
          .collectFirst:
            case qualifier if preReleaseRanks.contains(letters(qualifier)) =>
              val digits = qualifier.dropWhile(_.isLetter).takeWhile(_.isDigit)
              (preReleaseRanks(letters(qualifier)), if digits.isEmpty then zero else BigInt(digits))
          .getOrElse(stableMaturity)

  /** E.g. `List("Alpha2")` for `5.0.0.Alpha2`. */
  private def qualifiers(version: String): List[String] =
    version.dropWhile(char => char.isDigit || char == '.').split("[-._+]").filter(_.nonEmpty).toList

  /** E.g. `rc` for `RC10`. */
  private def letters(qualifier: String): String = qualifier.toLowerCase.takeWhile(_.isLetter)
end LatestVersions
