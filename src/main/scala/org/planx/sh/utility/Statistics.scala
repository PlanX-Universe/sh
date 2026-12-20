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
  var parsingCpuTime = 0.0
  var planningCpuTime = 0.0
  var allocatedBytes = 0L
  var peakHeapBytes = 0L
  var gcCount = 0L
  var gcTimeMs = 0L
  var unificationCalls = 0L
  var unificationSuccesses = 0L
  var loopDetection = "off"
  var maxRepetitions = -1
  var loopPrunedPath = 0L
  var loopPrunedLeft = 0L
  var deepeningPasses = 0
  var finalRepetitions = 0
  /** "on": the problem has a state goal and it is checked; "off": it has one that is not checked; "none": it has none. */
  var goalCheck = "none"

  /** Per-predicate profile of fact lookups, enabled with -Dsh.profile=true: for each predicate,
    * (lookups, candidate facts scanned, matching facts). Off by default because it costs a map update per lookup. */
  var profiling: Boolean = sys.props.get("sh.profile").contains("true")
  val byPredicate = scala.collection.mutable.LinkedHashMap[String, Array[Long]]()
  def predicateProfile(name: String): Array[Long] = byPredicate.getOrElseUpdate(name, Array(0L, 0L, 0L))

  /** Reset the search counters at the start of a planning run. */
  def resetSearchCounters(): Unit = {
    unificationCalls = 0L; unificationSuccesses = 0L; byPredicate.clear()
    loopPrunedPath = 0L; loopPrunedLeft = 0L; deepeningPasses = 0; finalRepetitions = 0
  }

  /** Times of the parsing phase (wall-clock and CPU, in ms). */
  def recordParsing(m: Measurement): Unit = { parsingTime = m.wallMs; parsingCpuTime = m.cpuMs }

  /** Resource use of the planning phase. `memory` keeps its old meaning: heap in use at the end. */
  def recordPlanning(m: Measurement, heapInUse: Long): Unit = {
    planningTime = m.wallMs; planningCpuTime = m.cpuMs
    allocatedBytes = m.allocatedBytes; peakHeapBytes = m.peakHeapBytes
    gcCount = m.gcCount; gcTimeMs = m.gcTimeMs
    memory = heapInUse.toDouble
  }

  def toSimpleText: String =
    Seq(
      "-------------------------------------------* Statistics *-------------------------------------------",
      "Number of found plans: " + numberOfPlans,
      "First plan length: " + planLength,
      "*************************************************",
      "Parsing time: " + parsingTime + " ms (CPU " + parsingCpuTime + " ms)",
      "Plan-generation time: " + planningTime + " ms (CPU " + planningCpuTime + " ms)",
      "Memory usage: " + memory / 1000000 + " MB",
      "Allocated during planning: " + allocatedBytes / 1000000.0 + " MB, peak heap: " + peakHeapBytes / 1000000.0 + " MB",
      "Garbage collections during planning: " + gcCount + " (" + gcTimeMs + " ms)",
      "Unifications: " + unificationCalls + " (successful: " + unificationSuccesses + ")",
      "Loop detection: " + loopDetection + " (pruned on path: " + loopPrunedPath + ", left: " + loopPrunedLeft +
        "; passes: " + deepeningPasses + ", repetitions allowed: " + finalRepetitions + ")",
      "State goal check: " + goalCheck,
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
      "parsing_cpu_ms"    -> JsNumber(rounded(parsingCpuTime)),
      "planning_cpu_ms"   -> JsNumber(rounded(planningCpuTime)),
      "allocated_mb"      -> JsNumber(rounded(allocatedBytes / 1000000.0)),
      "heap_peak_mb"      -> JsNumber(rounded(peakHeapBytes / 1000000.0)),
      "gc_count"          -> JsNumber(BigDecimal(gcCount)),
      "gc_time_ms"        -> JsNumber(BigDecimal(gcTimeMs)),
      "process_cpu_ms"    -> JsNumber(rounded(Measurement.processCpuMs)),
      "unification_calls" -> JsNumber(BigDecimal(unificationCalls)),
      "unification_successes" -> JsNumber(BigDecimal(unificationSuccesses)),
      "loop_detection"    -> JsString(loopDetection),
      "max_repetitions"   -> JsNumber(BigDecimal(maxRepetitions)),
      "loop_pruned_path"  -> JsNumber(BigDecimal(loopPrunedPath)),
      "loop_pruned_left"  -> JsNumber(BigDecimal(loopPrunedLeft)),
      "deepening_passes"  -> JsNumber(BigDecimal(deepeningPasses)),
      "final_repetitions" -> JsNumber(BigDecimal(finalRepetitions)),
      "goal_check"        -> JsString(goalCheck),
      "energy_parsing_j"  -> JsString(""),
      "energy_planning_j" -> JsString(""))
    val withProfile =
      if (!profiling) json
      else JsObject(json.fields + ("lookups_by_predicate" -> JsObject(byPredicate.toList.map { case (name, p) =>
        name -> JsObject("lookups" -> JsNumber(BigDecimal(p(0))), "candidates" -> JsNumber(BigDecimal(p(1))), "matches" -> JsNumber(BigDecimal(p(2))))
      }: _*)))
    FileStorer.writeText(path, withProfile.compactPrint)
  }

  // Rounding to 3 decimal places, `RoundingMode.HALF_UP` rounds according to the decimal value, i.e. 0.5433 rounds up to 0.543, 0.4346 rounds down to 0.435
  private def rounded(d: Double): BigDecimal =
    BigDecimal(d).setScale(3, BigDecimal.RoundingMode.HALF_UP)
}