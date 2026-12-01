package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices
import org.planx.sh.solution.Plan

import java.io.File

/** 5.4(b) on a non-trivial domain: transport/pfile01 (8 operator steps, 10 recorded decompositions).
  *
  * This is the only fixture that exercises the pop-on-failure path: `load` and `unload` each have
  * four bindings and two are abandoned per package, so a missing `d.pop` would record 18 entries
  * instead of 10.
  */
class TransportPlanDecompositionSuite {

  /** Walk up from the working directory until `data/…` or `task1/data/…` exists. */
  private def dataFile(relative: String): File = {
    var dir: File = new File(sys.props("user.dir")).getAbsoluteFile
    while (dir != null) {
      val direct = new File(dir, relative)
      val nested = new File(new File(dir, "task1"), relative)
      if (direct.isFile) return direct
      if (nested.isFile) return nested
      dir = dir.getParentFile
    }
    fail("cannot locate " + relative + " above " + sys.props("user.dir"))
    null
  }

  private lazy val plan: Plan = {
    val domain = dataFile("data/domains/hpdl/transport.hpdl")
    val problem = dataFile("data/problems/ipc/hpdl/transport/pfile01.hpdl")
    val (d, p) = PlanningServices.parseDomainAndProblem(domain.getAbsolutePath, problem.getAbsolutePath)
    val plans = PlanningServices.planWithParsedDomainAndProblem(d, p, 1)
    assertTrue("transport/pfile01 should solve", plans.isDefined)
    plans.get.head
  }

  @Test def verifyPlanIsUnchanged(): Unit = {
    assertEquals(8, plan.length)
    assertEquals(
      List(
        "   1) drive(truck_0,city_loc_2,city_loc_1)",
        "   2) pick_up(truck_0,city_loc_1,package_0,capacity_0,capacity_1)",
        "   3) drive(truck_0,city_loc_1,city_loc_0)",
        "   4) drop(truck_0,city_loc_0,package_0,capacity_0,capacity_1)",
        "   5) drive(truck_0,city_loc_0,city_loc_1)",
        "   6) pick_up(truck_0,city_loc_1,package_1,capacity_0,capacity_1)",
        "   7) drive(truck_0,city_loc_1,city_loc_2)",
        "   8) drop(truck_0,city_loc_2,package_1,capacity_0,capacity_1)").mkString("\n"),
      plan.toSimpleText)
  }

  /** The 10 entries in push order: root first, then each subtask as it was decomposed. */
  @Test def verifyDecompositionPath(): Unit = {
    assertEquals(
      List(
        ("deliver(package_0,city_loc_0)", "m_deliver_ordering_0",
          List("get_to(truck_0,city_loc_1)", "load(truck_0,city_loc_1,package_0)",
            "get_to(truck_0,city_loc_0)", "unload(truck_0,city_loc_0,package_0)")),
        ("get_to(truck_0,city_loc_1)", "m_drive_to_ordering_0", List("drive(truck_0,city_loc_2,city_loc_1)")),
        ("load(truck_0,city_loc_1,package_0)", "m_load_ordering_0",
          List("pick_up(truck_0,city_loc_1,package_0,capacity_0,capacity_1)")),
        ("get_to(truck_0,city_loc_0)", "m_drive_to_ordering_0", List("drive(truck_0,city_loc_1,city_loc_0)")),
        ("unload(truck_0,city_loc_0,package_0)", "m_unload_ordering_0",
          List("drop(truck_0,city_loc_0,package_0,capacity_0,capacity_1)")),
        ("deliver(package_1,city_loc_2)", "m_deliver_ordering_0",
          List("get_to(truck_0,city_loc_1)", "load(truck_0,city_loc_1,package_1)",
            "get_to(truck_0,city_loc_2)", "unload(truck_0,city_loc_2,package_1)")),
        ("get_to(truck_0,city_loc_1)", "m_drive_to_ordering_0", List("drive(truck_0,city_loc_0,city_loc_1)")),
        ("load(truck_0,city_loc_1,package_1)", "m_load_ordering_0",
          List("pick_up(truck_0,city_loc_1,package_1,capacity_0,capacity_1)")),
        ("get_to(truck_0,city_loc_2)", "m_drive_to_ordering_0", List("drive(truck_0,city_loc_1,city_loc_2)")),
        ("unload(truck_0,city_loc_2,package_1)", "m_unload_ordering_0",
          List("drop(truck_0,city_loc_2,package_1,capacity_0,capacity_1)"))),
      plan.decompositions.map { case (task, name, subtasks) => (task.toString, name, subtasks.map(_.toString)) })
  }

  @Test def verifyRootsAreTheGoalTasks(): Unit = {
    assertEquals(List("deliver(package_0,city_loc_0)", "deliver(package_1,city_loc_2)"),
      plan.roots.map(_.toString))
    assertSame("root 1", plan.roots.head, plan.decompositions.head._1)
    assertSame("root 2", plan.roots(1), plan.decompositions(5)._1)
  }
}
