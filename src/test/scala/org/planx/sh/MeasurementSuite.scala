package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.ir.Pipeline
import org.planx.sh.services.PlanningServices
import org.planx.sh.utility.{Measurement, Statistics}

import java.io.File
import scala.io.Source

/** Measurements of a phase: wall-clock and CPU time, allocation, peak heap, garbage collection. */
class MeasurementSuite {

  @Test def verifyMeasurementOfWorkOnTheCurrentThread(): Unit = {
    val running = Measurement.start()
    var keep: List[Array[Byte]] = Nil
    for (_ <- 1 to 20) keep = new Array[Byte](1000000) :: keep       // allocate 20 MB
    var x = 0L; for (i <- 1 to 5000000) x += i % 7                    // spend some CPU
    val m = running.stop()
    assertTrue("wall " + m.wallMs, m.wallMs > 0)
    assertTrue("wall time is not in whole milliseconds", m.wallMs != math.floor(m.wallMs))
    assertTrue("cpu " + m.cpuMs, m.cpuMs > 0)
    assertTrue("allocated " + m.allocatedBytes, m.allocatedBytes >= 20000000L)
    assertTrue("peak heap " + m.peakHeapBytes, m.peakHeapBytes > 0)
    assertTrue(keep.length + x > 0)
  }

  /** With profiling on, fact lookups are counted per predicate and written to the JSON. */
  @Test def verifyProfileByPredicate(): Unit = {
    Statistics.profiling = true
    try {
      val d = Pipeline.domainFromString(
        """(define (domain d) (:requirements :strips :typing) (:types thing)
          | (:predicates (have ?t - thing))
          | (:action drop :parameters (?p - thing) :precondition (have ?p) :effect (not (have ?p))))""".stripMargin)
      val p = Pipeline.problemFromString(
        """(define (problem p) (:domain d) (:requirements :strips)
          | (:objects kiwi banjo - thing) (:init (have kiwi) (have banjo)) (:goal-tasks (sequence (drop kiwi))))""".stripMargin)
      assertTrue(PlanningServices.planWithParsedDomainAndProblem(d, p, 1).isDefined)
      val have = Statistics.byPredicate("have")
      assertTrue("lookups " + have(0), have(0) >= 1)
      assertTrue("candidates " + have(1), have(1) >= have(2))
      assertTrue("matches " + have(2), have(2) >= 1)
      val f = File.createTempFile("stats", ".json"); f.deleteOnExit()
      Statistics.writeJson(f.getPath, "d", "p", "SH")
      val src = Source.fromFile(f, "UTF-8"); val json = try src.mkString finally src.close()
      assertTrue(json, json.contains("\"lookups_by_predicate\":{"))
    } finally Statistics.profiling = false
  }

  @Test def verifyPlanningFillsTheStatisticsAndTheJson(): Unit = {
    val d = Pipeline.domainFromString(
      """(define (domain d) (:requirements :strips :typing) (:types thing)
        | (:predicates (have ?t - thing))
        | (:action pickup :parameters (?p - thing) :precondition () :effect (have ?p)))""".stripMargin)
    val p = Pipeline.problemFromString(
      """(define (problem p) (:domain d) (:requirements :strips)
        | (:objects kiwi - thing) (:init) (:goal-tasks (sequence (pickup kiwi))))""".stripMargin)
    assertTrue(PlanningServices.planWithParsedDomainAndProblem(d, p, 1).isDefined)
    assertTrue(Statistics.planningTime > 0)
    assertTrue(Statistics.planningCpuTime >= 0)
    assertTrue(Statistics.allocatedBytes > 0)
    assertTrue(Statistics.peakHeapBytes > 0)
    assertTrue(Statistics.unificationCalls > 0)
    assertTrue(Statistics.unificationSuccesses > 0 && Statistics.unificationSuccesses <= Statistics.unificationCalls)

    val f = File.createTempFile("stats", ".json"); f.deleteOnExit()
    Statistics.writeJson(f.getPath, "d", "p", "SH")
    val src = Source.fromFile(f, "UTF-8"); val json = try src.mkString finally src.close()
    for (key <- List("planning_cpu_ms", "parsing_cpu_ms", "allocated_mb", "heap_peak_mb", "gc_count", "gc_time_ms", "process_cpu_ms"))
      assertTrue(key + " missing in " + json, json.contains("\"" + key + "\":"))
  }
}
