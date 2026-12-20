package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices
import org.planx.sh.storing.FileStorer

import java.io.File

/** Proves the new path-based entry point produces the same plan as the
  * untouched string-based entry point (the GitHub behaviour), using classpath
  * resources rather than `data/` (guideline §7).
  */
class SimpleOutputSuite {

  private val atom = """[A-Za-z0-9_]+\([^)]*\)""".r

  private def resource(name: String): String = {
    val is = getClass.getResourceAsStream(name)
    assertNotNull("missing classpath resource " + name, is)
    val src = scala.io.Source.fromInputStream(is, "UTF-8")
    try src.mkString finally src.close()
  }

  private def tempFile(suffix: String, content: String): File = {
    val f = File.createTempFile("parity", suffix)
    f.deleteOnExit()
    FileStorer.writeText(f.getAbsolutePath, content)
    f
  }

  private def atoms(text: String): List[String] = atom.findAllIn(text).toList

  /** The legacy string entry point iterates the `Option[ListBuffer[Plan]]`,
    * so its result is the buffer's `toString` (`ListBuffer(...)`), which still
    * carries each step's `name(args)` text. Strip the wrapper before matching.
    */
  private def legacyAtoms(text: String): List[String] = {
    val inner =
      if (text.startsWith("ListBuffer(") && text.endsWith(")"))
        text.substring("ListBuffer(".length, text.length - 1)
      else text
    atoms(inner)
  }

  @Test def verifyBlocksworldPlanMatchesLegacy(): Unit = {
    val d = resource("/repository/blocksworld/blocksworld.hpdl")
    val p = resource("/repository/blocksworld/problem.hpdl")

    val legacy = PlanningServices.planWithProvidedDomainAndProblemInString(d, p, 1)

    val dt = tempFile(".hpdl", d)
    val pt = tempFile(".hpdl", p)
    val (domain, problem) = PlanningServices.parseDomainAndProblem(dt.getAbsolutePath, pt.getAbsolutePath)
    val plans = PlanningServices.planWithParsedDomainAndProblem(domain, problem, 1)

    assertTrue("new path returned no plan", plans.isDefined)
    assertEquals(legacyAtoms(legacy), atoms(plans.get.head.toSimpleText))
  }

  @Test def verifyPlanIsNotEmpty(): Unit = {
    val d = resource("/repository/blocksworld/blocksworld.hpdl")
    val p = resource("/repository/blocksworld/problem.hpdl")

    val dt = tempFile(".hpdl", d)
    val pt = tempFile(".hpdl", p)
    val (domain, problem) = PlanningServices.parseDomainAndProblem(dt.getAbsolutePath, pt.getAbsolutePath)
    val plans = PlanningServices.planWithParsedDomainAndProblem(domain, problem, 1)

    assertTrue("new path returned no plan", plans.isDefined)
    assertTrue("plan should contain at least one step", atoms(plans.get.head.toSimpleText).nonEmpty)
  }

  /** 5.3: the split must expose the two parsed objects, and a matching pair must
    * carry equal declared names (guideline §7 — classpath resources, no `data/`).
    */
  @Test def verifyParseExposesMatchingNames(): Unit = {
    val d = resource("/repository/blocksworld/blocksworld.hpdl")
    val p = resource("/repository/blocksworld/problem.hpdl")

    val dt = tempFile(".hpdl", d)
    val pt = tempFile(".hpdl", p)
    val (domain, problem) = PlanningServices.parseDomainAndProblem(dt.getAbsolutePath, pt.getAbsolutePath)

    assertTrue("domain name should be non-empty", domain.name.nonEmpty)
    assertTrue("problem domain name should be non-empty", problem.domainName.nonEmpty)
    assertEquals(domain.name, problem.domainName)
  }
}
