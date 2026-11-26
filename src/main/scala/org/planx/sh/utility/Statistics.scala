package org.planx.sh.utility

import org.planx.sh.storing.FileStorer
import spray.json._

object Statistics {

  var numberOfPlans = 0
  var planLength = 0
  var parsingTime = 0.0
  var planningTime = 0.0
  var numberOfRecursiveCalls = 0
  var memory = 0.0
  var numberOfEvaluatedStates = 0
  var numberOfDecomposedTasks = 0
  var status: String = ""

  def toSimpleText: String =
    Seq(
      "-------------------------------------------* Statistics *-------------------------------------------",
      "Number of found plans: " + numberOfPlans,
      "First plan length: " + planLength,
      "*************************************************",
      "Parsing time: " + parsingTime + " ms",
      "Plan-generation time: " + planningTime + " ms",
      "Memory usage: " + memory / 1000000 + " MB",
      "*************************************************",
      "Number of evaluated states: " + numberOfEvaluatedStates,
      "Number of decomposed tasks: " + numberOfDecomposedTasks,
      "Number of recursions: " + numberOfRecursiveCalls,
      "----------------------------------------------------------------------------------------------------"
    ).mkString("\n")

  def print(): Unit = println(toSimpleText)

  def writeJson(path: String, domain: String, problem: String, planner: String): Unit = {
    val json = JsObject(
      "domain"            -> JsString(domain),
      "problem"           -> JsString(problem),
      "planner"           -> JsString(planner),
      "status"            -> JsString(status),
      "plan_length"       -> JsNumber(BigDecimal(planLength)),
      "parsing_time_ms"   -> JsNumber(rounded(parsingTime)),
      "planning_time_ms"  -> JsNumber(rounded(planningTime)),
      "evaluated_states"  -> JsNumber(BigDecimal(numberOfEvaluatedStates)),
      "decomposed_tasks"  -> JsNumber(BigDecimal(numberOfDecomposedTasks)),
      "recursive_calls"   -> JsNumber(BigDecimal(numberOfRecursiveCalls)),
      "heap_used_mb"      -> JsNumber(rounded(memory / 1000000.0)),
      "energy_parsing_j"  -> JsString(""),
      "energy_planning_j" -> JsString(""))
    FileStorer.writeText(path, json.compactPrint)
  }

  // Rounding to 3 decimal places, `RoundingMode.HALF_UP` rounds according to the decimal value, i.e. 0.5433 rounds up to 0.543, 0.4346 rounds down to 0.435
  private def rounded(d: Double): BigDecimal =
    BigDecimal(d).setScale(3, BigDecimal.RoundingMode.HALF_UP)
}