package org.planx.sh

import java.io.File
import org.junit._
import org.junit.Assert._
import org.planx.sh.utility.Statistics
import spray.json._

class StatisticsJsonSuite {

  private def tempJson(): File = {
    val f = File.createTempFile("statistics", ".json")
    f.deleteOnExit()
    f
  }

  private def readUtf8(f: File): String = {
    val src = scala.io.Source.fromFile(f, "UTF-8")
    try src.mkString finally src.close()
  }

  // Statistics is a global object, so every field a test reads is set by that test.
  private def reset(): Unit = {
    Statistics.numberOfPlans = 0
    Statistics.planLength = 0
    Statistics.parsingTime = 0.0
    Statistics.planningTime = 0.0
    Statistics.numberOfRecursiveCalls = 0
    Statistics.memory = 0.0
    Statistics.numberOfEvaluatedStates = 0
    Statistics.numberOfDecomposedTasks = 0
    Statistics.status = ""
  }

  private def number(o: JsObject, key: String): BigDecimal =
    o.fields(key).asInstanceOf[JsNumber].value

  private def text(o: JsObject, key: String): String =
    o.fields(key).asInstanceOf[JsString].value

  /** The 13 original keys keep their names and meaning; 9 measurement keys and 6 loop detection keys were added (Dec 2026). */
  @Test def verifyAllTwentyNineKeysPresent() = {
    reset()
    Statistics.planLength = 7
    Statistics.parsingTime = 12.5
    Statistics.planningTime = 34.25
    Statistics.numberOfEvaluatedStates = 42
    Statistics.numberOfDecomposedTasks = 11
    Statistics.numberOfRecursiveCalls = 99
    Statistics.memory = 5000000.0
    Statistics.status = "solved"
    Statistics.parsingCpuTime = 10.0
    Statistics.planningCpuTime = 30.5
    Statistics.allocatedBytes = 8000000L
    Statistics.peakHeapBytes = 6000000L
    Statistics.gcCount = 2L
    Statistics.gcTimeMs = 3L
    Statistics.unificationCalls = 40L
    Statistics.unificationSuccesses = 25L
    Statistics.loopDetection = "left"
    Statistics.maxRepetitions = 4
    Statistics.loopPrunedPath = 0L
    Statistics.loopPrunedLeft = 7L
    Statistics.deepeningPasses = 2
    Statistics.finalRepetitions = 1
    Statistics.goalCheck = "on"

    val f = tempJson()
    Statistics.writeJson(f.getAbsolutePath, "d.hpdl", "p.hpdl", "SH")

    val obj = readUtf8(f).parseJson.asJsObject
    assertEquals(29, obj.fields.size)
    assertEquals("d.hpdl", text(obj, "domain"))
    assertEquals("p.hpdl", text(obj, "problem"))
    assertEquals("SH", text(obj, "planner"))
    assertEquals("solved", text(obj, "status"))
    assertEquals(BigDecimal(7), number(obj, "plan_length"))
    assertEquals(BigDecimal(12.5), number(obj, "parsing_time_ms"))
    assertEquals(BigDecimal(34.25), number(obj, "planning_time_ms"))
    assertEquals(BigDecimal(42), number(obj, "evaluated_states"))
    assertEquals(BigDecimal(11), number(obj, "decomposed_tasks"))
    assertEquals(BigDecimal(99), number(obj, "recursive_calls"))
    assertEquals(BigDecimal(5), number(obj, "heap_used_mb"))
    assertEquals("", text(obj, "energy_parsing_j"))
    assertEquals("", text(obj, "energy_planning_j"))
    assertEquals(BigDecimal(10), number(obj, "parsing_cpu_ms"))
    assertEquals(BigDecimal(30.5), number(obj, "planning_cpu_ms"))
    assertEquals(BigDecimal(8), number(obj, "allocated_mb"))
    assertEquals(BigDecimal(6), number(obj, "heap_peak_mb"))
    assertEquals(BigDecimal(2), number(obj, "gc_count"))
    assertEquals(BigDecimal(3), number(obj, "gc_time_ms"))
    assertTrue(number(obj, "process_cpu_ms") > 0)
    assertEquals(BigDecimal(40), number(obj, "unification_calls"))
    assertEquals(BigDecimal(25), number(obj, "unification_successes"))
    assertEquals("left", text(obj, "loop_detection"))
    assertEquals(BigDecimal(4), number(obj, "max_repetitions"))
    assertEquals(BigDecimal(0), number(obj, "loop_pruned_path"))
    assertEquals(BigDecimal(7), number(obj, "loop_pruned_left"))
    assertEquals(BigDecimal(2), number(obj, "deepening_passes"))
    assertEquals(BigDecimal(1), number(obj, "final_repetitions"))
    assertEquals("on", text(obj, "goal_check"))
  }


  @Test def verifyStatusPassedThrough() = {
    reset()
    Statistics.status = "no plan"
    val f = tempJson()
    Statistics.writeJson(f.getAbsolutePath, "d.hpdl", "p.hpdl", "SH")
    val obj = readUtf8(f).parseJson.asJsObject
    assertEquals("no plan", text(obj, "status"))
  }

  @Test def verifyHeapInMegabytes() = {
    reset()
    Statistics.memory = 5000000.0
    val f = tempJson()
    Statistics.writeJson(f.getAbsolutePath, "d.hpdl", "p.hpdl", "SH")
    val obj = readUtf8(f).parseJson.asJsObject
    assertEquals(BigDecimal(5), number(obj, "heap_used_mb"))
  }

  @Test def verifyRoundedFieldsPrintThreeDecimals() = {
  reset()
  Statistics.parsingTime  = 12.3456
  Statistics.planningTime = 0.1 + 0.2          // 0.30000000000000004 in double
  Statistics.memory       = 1234567.0          // /1e6 = 1.234567
  val f = tempJson()
  Statistics.writeJson(f.getAbsolutePath, "d.hpdl", "p.hpdl", "SH")
  val raw = readUtf8(f)
  assertTrue("raw JSON was: " + raw, raw.contains("\"parsing_time_ms\":12.346"))   // 12.3456 -> 12.346
  assertTrue("raw JSON was: " + raw, raw.contains("\"planning_time_ms\":0.300"))   // FP tail trimmed
  assertTrue("raw JSON was: " + raw, raw.contains("\"heap_used_mb\":1.235"))       // 1.234567 -> 1.235
  }

  @Test def verifyHalfUpRoundsAtBoundary() = {
    reset()
    Statistics.parsingTime  = 2.0005             // rounds up at the 3rd decimal
    Statistics.planningTime = 1.2344             // rounds down, no change
    val f = tempJson()
    Statistics.writeJson(f.getAbsolutePath, "d.hpdl", "p.hpdl", "SH")
    val raw = readUtf8(f)
    assertTrue("raw JSON was: " + raw, raw.contains("\"parsing_time_ms\":2.001"))
    assertTrue("raw JSON was: " + raw, raw.contains("\"planning_time_ms\":1.234"))
  }

  @Test def verifyIntegerFieldsPrintWithoutFraction() = {
    reset()
    Statistics.planLength             = 7
    Statistics.numberOfEvaluatedStates = 42
    Statistics.numberOfDecomposedTasks = 11
    Statistics.numberOfRecursiveCalls  = 99
    Statistics.memory                  = 5000000.0   // /1e6 = 5.0
    val f = tempJson()
    Statistics.writeJson(f.getAbsolutePath, "d.hpdl", "p.hpdl", "SH")
    val raw = readUtf8(f)
    assertTrue("raw JSON was: " + raw, raw.contains("\"plan_length\":7"))
    assertTrue("raw JSON was: " + raw, raw.contains("\"evaluated_states\":42"))
    assertTrue("raw JSON was: " + raw, raw.contains("\"decomposed_tasks\":11"))
    assertTrue("raw JSON was: " + raw, raw.contains("\"recursive_calls\":99"))
    assertTrue("raw JSON was: " + raw, raw.contains("\"heap_used_mb\":5.000"))   // whole value still 3 dp
  }
}
