package org.planx.sh.services

import org.planx.sh.solving.LoopDetection
import scala.collection.mutable.ListBuffer

/** Parsed command-line options for the SH client.
  *
  * `parse` accepts the flags `--format`, `--plan`, `--stats` and `--energy`
  * in any position, plus exactly two positional arguments (domain, problem).
  * No argument-parsing library is used (guideline §9).
  */
case class CliOptions(domainPath: String, problemPath: String, format: CliOptions.Format,
                      planPath: Option[String], statsPath: Option[String], energy: Boolean,
                      loops: LoopDetection = LoopDetection.Off, goalCheck: Boolean = true)

object CliOptions {
  sealed abstract class Format(val name: String)
  case object Ipc    extends Format("ipc")
  case object Simple extends Format("simple")

  def parse(args: Array[String]): Either[String, CliOptions] = {
    var i = 0
    var format: Format = Ipc
    var formatSeen = false
    var planPath: Option[String] = None
    var statsPath: Option[String] = None
    var energy = false
    var loopSetting: Option[String] = None
    var maxRepetitions: Option[Int] = None
    var goalSetting: Option[String] = None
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
        case "--loops" =>
          if (missingValue(args, i)) return Left("Missing value for --loops")
          if (loopSetting.nonEmpty) return Left("Duplicate flag: --loops")
          val value = args(i + 1)
          if (LoopDetection.parse(value, -1).isEmpty) return Left("Expected --loops to be 'off', 'path', 'left' or 'both' (got '" + value + "')")
          loopSetting = Some(value)
          i += 2
        case "--max-repetitions" =>
          if (missingValue(args, i)) return Left("Missing value for --max-repetitions")
          if (maxRepetitions.nonEmpty) return Left("Duplicate flag: --max-repetitions")
          val value = args(i + 1)
          if (!value.matches("[0-9]+")) return Left("Expected --max-repetitions to be a non-negative integer (got '" + value + "')")
          maxRepetitions = Some(value.toInt)
          i += 2
        case "--goal" =>
          if (missingValue(args, i)) return Left("Missing value for --goal")
          if (goalSetting.nonEmpty) return Left("Duplicate flag: --goal")
          val value = args(i + 1)
          if (value != "on" && value != "off") return Left("Expected --goal to be 'on' or 'off' (got '" + value + "')")
          goalSetting = Some(value)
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
        if (!List(".hpdl", ".hddl").exists(hasExtension(d, _)) || !List(".hpdl", ".hddl").exists(hasExtension(p, _)))
          Left("Domain and problem must be .hpdl or .hddl files (got '" + d + "', '" + p + "')")
        else
          Right(CliOptions(d, p, format, planPath, statsPath, energy,
            LoopDetection.parse(loopSetting.getOrElse("off"), maxRepetitions.getOrElse(-1)).get,
            goalSetting.getOrElse("on") == "on"))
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
