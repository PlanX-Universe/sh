package org.planx.sh.services

import scala.collection.mutable.ListBuffer

/** Parsed command-line options for the SH client.
  *
  * `parse` accepts the flags `--format`, `--plan`, `--stats` and `--energy`
  * in any position, plus exactly two positional arguments (domain, problem).
  * No argument-parsing library is used (guideline §9).
  */
case class CliOptions(domainPath: String, problemPath: String, format: CliOptions.Format,
                      planPath: Option[String], statsPath: Option[String], energy: Boolean)

object CliOptions {
  sealed abstract class Format(val name: String)
  case object Ipc    extends Format("ipc")
  case object Simple extends Format("simple")

  def parse(args: Array[String]): Either[String, CliOptions] = {
    var i = 0
    // TODO(P6): Ipc is the default per 5.2 — flipped in P6
    var format: Format = Simple
    var formatSeen = false
    var planPath: Option[String] = None
    var statsPath: Option[String] = None
    var energy = false
    val positionals = ListBuffer[String]()

    while (i < args.length) {
      args(i) match {
        case "--format" =>
          if (missingValue(args, i)) return Left("Missing value for --format")
          if (formatSeen) return Left("Duplicate flag: --format")
          args(i + 1) match {
            case "ipc"    => format = Ipc
            case "simple" => format = Simple
            case other    => return Left("Expected --format to be 'ipc' or 'simple' (got '" + other + "')")
          }
          formatSeen = true
          i += 2
        case "--plan" =>
          if (missingValue(args, i)) return Left("Missing value for --plan")
          if (planPath.nonEmpty) return Left("Duplicate flag: --plan")
          val value = args(i + 1)
          if (!hasExtension(value, ".txt")) return Left("--plan path must end with .txt (got '" + value + "')")
          planPath = Some(value)
          i += 2
        case "--stats" =>
          if (missingValue(args, i)) return Left("Missing value for --stats")
          if (statsPath.nonEmpty) return Left("Duplicate flag: --stats")
          val value = args(i + 1)
          if (!hasExtension(value, ".json")) return Left("--stats path must end with .json (got '" + value + "')")
          statsPath = Some(value)
          i += 2
        case "--energy" =>
          energy = true
          i += 1
        case a if a.startsWith("--") =>
          return Left("Unknown option: " + a)
        case a =>
          positionals += a
          i += 1
      }
    }

    positionals.toList match {
      case d :: p :: Nil =>
        if (!hasExtension(d, ".hpdl") || !hasExtension(p, ".hpdl"))
          Left("Domain and problem must be .hpdl files (got '" + d + "', '" + p + "')")
        else
          Right(CliOptions(d, p, format, planPath, statsPath, energy))
      case other =>
        Left("Expected exactly two positional arguments (<domain> <problem>); got " + other.length)
    }
  }

  /** A value flag is malformed when it is the last token or is immediately
    * followed by another `--flag` (nothing to consume as its value).
    */
  private def missingValue(args: Array[String], i: Int): Boolean =
    i + 1 >= args.length || args(i + 1).startsWith("--")

  private def hasExtension(value: String, ext: String): Boolean =
    value.toLowerCase.endsWith(ext)
}
