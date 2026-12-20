package org.planx.sh.client

import org.planx.sh.ir.IrException
import org.planx.sh.services.{CliOptions, DomainName, PlanningServices}
import org.planx.sh.solution.Plan
import org.planx.sh.storing.FileStorer
import org.planx.sh.utility.{Messaging, Statistics}

import java.io.File
import scala.collection.mutable.ListBuffer

object Client {
  sealed abstract class Outcome(val status: String, val code: Int)
  case object Solved   extends Outcome("solved", 0)
  case object NoPlan   extends Outcome("no plan", 1)
  case object BadUsage extends Outcome("error", 2)
  case object Mismatch extends Outcome("domain mismatch", 3)   // produced from P3 on
  case object Failure  extends Outcome("error", 4)
  /** The search stopped because it ran out of memory or stack; whether a plan exists is unknown. */
  case object ResourceLimit extends Outcome("resource limit", 5)
  /** No plan was found, but loop detection pruned repetitions up to the allowed maximum; a plan that
    * needs more repetitions may exist. */
  case object LoopsPruned extends Outcome("loops pruned", 6)

  def main(args: Array[String]): Unit = {
    val outcome = run(args)
    Console.flush()
    sys.exit(outcome.code)                                     // the only sys.exit (D12)
  }

  private def run(args: Array[String]): Outcome = {
    val parsed = CliOptions.parse(args)

    val outcome: Outcome = parsed match {
      case Left(message) =>
        Console.err.println(usage)
        Console.err.println(message)
        BadUsage
      case Right(options) =>
        planAndWrite(options)
    }

    // The library may set a status the caller cannot observe ("stack overflow").
    Statistics.status = if (Statistics.status.nonEmpty) Statistics.status else outcome.status

    val finalOutcome = parsed match {
      case Right(options) =>
        options.statsPath match {
          case Some(path) =>
            try {
              Statistics.writeJson(path, baseName(options.domainPath), baseName(options.problemPath), "SH-MB")
              outcome
            } catch {
              // A failed write must not swallow the outcome; it maps to Failure (D22).
              case e: java.io.IOException => reportFailure(e); Failure
              case e: RuntimeException    => reportFailure(e); Failure
            }
          case None => outcome
        }
      case Left(_) =>
        // Bad usage: no statistics file is written (D22 narrowed).
        outcome
    }

    parsed match {
      case Right(options) if options.energy =>
        Console.err.println(Messaging.printPlanningSystemMessage + "Energy measurement is not implemented yet.")
      case _ =>
    }

    finalOutcome
  }

  private def planAndWrite(options: CliOptions): Outcome = {
    val outcome =
      try {
        val (domain, problem) = PlanningServices.parseDomainAndProblem(options.domainPath, options.problemPath)
        if (!DomainName.matches(domain.name, problem.domainName)) {
          Console.err.println(Messaging.printPlanningSystemMessage +
            "Domain mismatch: domain '" + domain.name +
            "' does not match the problem's domain '" + problem.domainName + "'")
          Mismatch                                   // exit 3, no planning, no plan file (D28/Q8)
        } else {
          PlanningServices.planWithParsedDomainAndProblem(domain, problem, 1, options.loops, options.goalCheck) match {
            case None =>
              // The search sets the status when it stops on a resource limit (out of memory, stack overflow).
              if (Statistics.status == "out of memory" || Statistics.status == "stack overflow") ResourceLimit
              else if (Statistics.status == "loops pruned") LoopsPruned
              else NoPlan
            case Some(plans) =>
              options.planPath match {
                case Some(path) => FileStorer.writeText(path, planOutput(plans, options.format))
                case None       => printPlan(plans, options.format)
              }
              Solved
          }
        }
      } catch {
        case e: IrException         => reportFailure(e); Failure
        case e: java.io.IOException => reportFailure(e); Failure
        case e: RuntimeException    => reportFailure(e); Failure
      }

    if (options.statsPath.isEmpty && options.format == CliOptions.Simple &&
        outcome != Failure && outcome != Mismatch) Statistics.print()
    outcome
  }

  private def printSimple(plans: ListBuffer[Plan]): Unit = {
    for ((p, i) <- plans.reverse.zipWithIndex) {
      println("Plan %d:".format(i + 1))
      p.print()
      println()
    }
  }

  private def planText(plans: ListBuffer[Plan]): String =
    plans.reverse.map(_.toSimpleText).mkString("\n") + "\n"

  /** 5.2 asks for one plan, so IPC mode renders the (single) plan as 5.4 defines it. */
  private def planOutput(plans: ListBuffer[Plan], format: CliOptions.Format): String = format match {
    case CliOptions.Ipc    => plans.reverse.head.toIPC
    case CliOptions.Simple => planText(plans)
  }

  private def printPlan(plans: ListBuffer[Plan], format: CliOptions.Format): Unit = format match {
    case CliOptions.Ipc    => print(planOutput(plans, format))   // toIPC already ends with '\n'
    case CliOptions.Simple => printSimple(plans)
  }

  private def baseName(path: String): String = new File(path).getName

  private def reportFailure(e: Throwable): Unit =
    Console.err.println(Messaging.printPlanningSystemMessage +
      Option(e.getMessage).filter(_.nonEmpty).getOrElse(e.getClass.getSimpleName))

  private def usage: String =
    "Usage: Client <domain.hpdl|.hddl> <problem.hpdl|.hddl> [--format simple|ipc] [--plan <file>] [--stats <file>]" +
      " [--loops off|path|left|both] [--max-repetitions <n>] [--goal on|off] [--energy]"
}