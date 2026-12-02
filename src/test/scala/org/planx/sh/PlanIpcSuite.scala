package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices
import org.planx.sh.solution.Plan
import org.planx.sh.storing.FileStorer

import java.io.File

/** 5.4(c): `Plan.toIPC` renders the task's plan format — `==>` … `<==`, actions in plan order,
  * a `root` line, one line per recorded decomposition, `bk-` bookkeeping omitted, LF only.
  *
  * The golden text is the plan the planner itself produced for transport/pfile01 on 2026-12-02,
  * byte for byte.
  */
class PlanIpcSuite {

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

  private def resource(name: String): String = {
    val is = getClass.getResourceAsStream(name)
    assertNotNull("missing classpath resource " + name, is)
    val src = scala.io.Source.fromInputStream(is, "UTF-8")
    try src.mkString finally src.close()
  }

  private def tempFile(suffix: String, content: String): File = {
    val f = File.createTempFile("ipc", suffix)
    f.deleteOnExit()
    FileStorer.writeText(f.getAbsolutePath, content)
    f
  }

  private def lines(text: String): List[String] = text.split("\n", -1).toList

  private lazy val transportPlan: Plan = {
    val domain = dataFile("data/domains/hpdl/transport.hpdl")
    val problem = dataFile("data/problems/ipc/hpdl/transport/pfile01.hpdl")
    val (d, p) = PlanningServices.parseDomainAndProblem(domain.getAbsolutePath, problem.getAbsolutePath)
    val plans = PlanningServices.planWithParsedDomainAndProblem(d, p, 1)
    assertTrue("transport/pfile01 should solve", plans.isDefined)
    plans.get.head
  }

  /** The only fixture in the tree whose plan decomposes to a `bk-` action. */
  private lazy val blocksworldPlan: Plan = {
    val d = resource("/repository/blocksworld/blocksworld.hpdl")
    val p = resource("/repository/blocksworld/problem.hpdl")
    val dt = tempFile(".hpdl", d)
    val pt = tempFile(".hpdl", p)
    val (domain, problem) = PlanningServices.parseDomainAndProblem(dt.getAbsolutePath, pt.getAbsolutePath)
    val plans = PlanningServices.planWithParsedDomainAndProblem(domain, problem, 1)
    assertTrue("blocksworld should solve", plans.isDefined)
    plans.get.head
  }

  private val goldenTransportPfile01: String =
    List(
      "==>",
      "6 drive truck_0 city_loc_2 city_loc_1",
      "7 pick_up truck_0 city_loc_1 package_0 capacity_0 capacity_1",
      "8 drive truck_0 city_loc_1 city_loc_0",
      "9 drop truck_0 city_loc_0 package_0 capacity_0 capacity_1",
      "14 drive truck_0 city_loc_0 city_loc_1",
      "15 pick_up truck_0 city_loc_1 package_1 capacity_0 capacity_1",
      "16 drive truck_0 city_loc_1 city_loc_2",
      "17 drop truck_0 city_loc_2 package_1 capacity_0 capacity_1",
      "root 0 1",
      "0 deliver package_0 city_loc_0 -> m_deliver_ordering_0 2 3 4 5",
      "2 get_to truck_0 city_loc_1 -> m_drive_to_ordering_0 6",
      "3 load truck_0 city_loc_1 package_0 -> m_load_ordering_0 7",
      "4 get_to truck_0 city_loc_0 -> m_drive_to_ordering_0 8",
      "5 unload truck_0 city_loc_0 package_0 -> m_unload_ordering_0 9",
      "1 deliver package_1 city_loc_2 -> m_deliver_ordering_0 10 11 12 13",
      "10 get_to truck_0 city_loc_1 -> m_drive_to_ordering_0 14",
      "11 load truck_0 city_loc_1 package_1 -> m_load_ordering_0 15",
      "12 get_to truck_0 city_loc_2 -> m_drive_to_ordering_0 16",
      "13 unload truck_0 city_loc_2 package_1 -> m_unload_ordering_0 17",
      "<==").mkString("\n") + "\n"

  @Test def verifyGoldenTransportPfile01(): Unit = {
    assertEquals(goldenTransportPfile01, transportPlan.toIPC)
  }

  @Test def verifyStructure(): Unit = {
    val text = transportPlan.toIPC
    assertFalse("an uninstantiated argument (?x) leaked into the IPC text", text.contains("?"))

    val body = lines(text).filter(l => l.nonEmpty && l != "==>" && l != "<==")
    val rootIdx = body.indexWhere(_.startsWith("root"))
    assertTrue("no root line", rootIdx >= 0)

    val actionLines = body.take(rootIdx)
    val decompLines = body.drop(rootIdx + 1)
    val rootIds = body(rootIdx).split("[ ]+").toList.drop(1).map(_.toInt)

    def ownId(line: String): Int = line.substring(0, line.indexOf(' ')).toInt

    (actionLines ++ decompLines).foreach { l =>
      val raw = l.takeWhile(_ != ' ')
      assertTrue("line does not start with a non-negative integer id: " + l,
        raw.nonEmpty && raw.forall(_.isDigit))
    }

    assertEquals("one action line per plan step", transportPlan.length, actionLines.size)

    val actionIds = actionLines.map(ownId)
    val decompIds = decompLines.map(ownId)
    val allIds = actionIds ++ decompIds
    assertEquals("each id is used by exactly one line", allIds.size, allIds.distinct.size)

    // The root line carries the ids of the two `deliver` decomposition lines.
    assertEquals("root line must have exactly two ids", 2, rootIds.size)
    val deliverIds = decompLines.filter { l =>
      l.substring(l.indexOf(' ') + 1).startsWith("deliver ")
    }.map(ownId)
    assertEquals(deliverIds.toSet, rootIds.toSet)

    // Every id named as a subtask has a line of its own.
    val ownLineIds = allIds.toSet
    decompLines.foreach { l =>
      val parts = l.substring(l.indexOf(" -> ") + 4).trim.split("[ ]+").toList
      parts.tail.foreach { s => assertTrue("subtask id " + s + " has no line of its own", ownLineIds.contains(s.toInt)) }
    }
  }

  @Test def verifyBookkeepingIsOmitted(): Unit = {
    val plan = blocksworldPlan
    assertTrue("precondition: this fixture must decompose to a bk- subtask, otherwise the test proves nothing",
      plan.decompositions.exists(_._3.exists(_.name.startsWith("bk-"))))

    val text = plan.toIPC
    assertFalse("a bk- bookkeeping task leaked into the IPC text:\n" + text, text.contains("bk-"))
    assertTrue("expected at least one decomposition line that names a method but no subtask ids",
      lines(text).exists(l => l.contains(" -> ") && l.split(" -> ")(1).trim.split("[ ]+").length == 1))
  }

  @Test def verifyMarkersAndTrailingNewline(): Unit = {
    val text = transportPlan.toIPC
    assertTrue("must start with the ==> marker", text.startsWith("==>\n"))
    assertTrue("must end with the <== marker and a newline", text.endsWith("<==\n"))
    assertFalse("must be LF only — no carriage return", text.contains("\r"))
  }
}
