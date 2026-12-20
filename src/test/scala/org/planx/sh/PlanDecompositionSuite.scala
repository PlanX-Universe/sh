package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices
import org.planx.sh.storing.FileStorer

import java.io.File

/** 5.4(b): Plan records the decomposition path and the goal (root) tasks. */
class PlanDecompositionSuite {

  private def resource(name: String): String = {
    val is = getClass.getResourceAsStream(name)
    assertNotNull("missing classpath resource " + name, is)
    val src = scala.io.Source.fromInputStream(is, "UTF-8")
    try src.mkString finally src.close()
  }

  private def tempFile(suffix: String, content: String): File = {
    val f = File.createTempFile("plan", suffix)
    f.deleteOnExit()
    FileStorer.writeText(f.getAbsolutePath, content)
    f
  }

  /** basic/problem solves as swap(banjo,kiwi) -> have-y -> drop(kiwi), pickup(banjo). */
  private lazy val plan = {
    val dt = tempFile(".hpdl", resource("/repository/basic/basic.hpdl"))
    val pt = tempFile(".hpdl", resource("/repository/basic/problem.hpdl"))
    val (d, p) = PlanningServices.parseDomainAndProblem(dt.getAbsolutePath, pt.getAbsolutePath)
    val plans = PlanningServices.planWithParsedDomainAndProblem(d, p, 1)
    assertTrue("basic should solve", plans.isDefined)
    plans.get.head
  }

  @Test def verifyOneNamedDecomposition(): Unit = {
    assertEquals(1, plan.decompositions.size)
    val (task, methodName, subtasks) = plan.decompositions.head
    assertEquals("swap(banjo,kiwi)", task.toString)
    assertEquals("have-y", methodName)
    assertEquals(List("drop(kiwi)", "pickup(banjo)"), subtasks.map(_.toString))
  }

  @Test def verifyRootsAreTheGoalTasks(): Unit = {
    assertEquals(1, plan.roots.size)
    assertEquals("swap(banjo,kiwi)", plan.roots.head.toString)
    assertSame("root task and decomposition task are the same object", plan.roots.head, plan.decompositions.head._1)
  }

  @Test def verifySimpleTextUnchangedByRecording(): Unit = {
    assertEquals("   1) drop(kiwi)\n   2) pickup(banjo)", plan.toSimpleText)
  }
}
