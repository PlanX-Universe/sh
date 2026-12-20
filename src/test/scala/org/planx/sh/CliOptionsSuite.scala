package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.CliOptions

import org.planx.sh.solving.LoopDetection

class CliOptionsSuite {

  private def ok(args: Array[String]): CliOptions = CliOptions.parse(args) match {
    case Right(o) => o
    case Left(m)  => fail("unexpected Left: " + m); throw new RuntimeException(m)
  }

  private def err(args: Array[String]): String = CliOptions.parse(args) match {
    case Left(m)  => m
    case Right(o) => fail("unexpected Right: " + o); throw new RuntimeException("unexpected Right")
  }

  @Test def verifyLoopDetectionDefaultsToOff(): Unit =
    assertEquals(LoopDetection.Off, ok(Array("d.hpdl", "p.hpdl")).loops)

  @Test def verifyLoopDetectionSettings(): Unit = {
    assertEquals(LoopDetection(left = true), ok(Array("--loops", "left", "d.hpdl", "p.hpdl")).loops)
    assertEquals(LoopDetection(path = true, left = true, maxRepetitions = 2),
      ok(Array("d.hpdl", "p.hpdl", "--loops", "both", "--max-repetitions", "2")).loops)
  }

  @Test def verifyLoopDetectionErrors(): Unit = {
    assertTrue(err(Array("--loops", "maybe", "d.hpdl", "p.hpdl")).contains("--loops"))
    assertTrue(err(Array("--max-repetitions", "-1", "d.hpdl", "p.hpdl")).contains("--max-repetitions"))
    assertTrue(err(Array("--loops", "left", "--loops", "path", "d.hpdl", "p.hpdl")).contains("Duplicate"))
  }

  @Test def verifyDefaultsToIpc(): Unit = {
    val o = ok(Array("d.hpdl", "p.hpdl"))
    assertEquals(CliOptions.Ipc, o.format)
    assertTrue(o.planPath.isEmpty)
    assertTrue(o.statsPath.isEmpty)
    assertFalse(o.energy)
  }

  @Test def verifySimpleFormat(): Unit = {
    assertEquals(CliOptions.Simple, ok(Array("d.hpdl", "p.hpdl", "--format", "simple")).format)
  }

  @Test def verifyIpcIsParsed(): Unit = {
    assertEquals(CliOptions.Ipc, ok(Array("d.hpdl", "p.hpdl", "--format", "ipc")).format)
  }

  @Test def verifyPlanAndStatsPaths(): Unit = {
    val o = ok(Array("d.hpdl", "p.hpdl", "--plan", "x.txt", "--stats", "y.json"))
    assertEquals(Some("x.txt"), o.planPath)
    assertEquals(Some("y.json"), o.statsPath)
  }

  @Test def verifyEnergyFlag(): Unit = {
    assertTrue(ok(Array("d.hpdl", "p.hpdl", "--energy")).energy)
  }

  @Test def verifyNoOptionalFlagsLeavesPathsEmpty(): Unit = {
    // Case 8: --plan and --stats not given.
    val o = ok(Array("d.hpdl", "p.hpdl"))
    assertTrue(o.planPath.isEmpty)
    assertTrue(o.statsPath.isEmpty)
  }

  // Case 1 — 0 / 1 / 3 positional file names, with and without optional flags.

  @Test def verifyRejectsZeroPositionals(): Unit = {
    assertEquals("Expected exactly two positional arguments (<domain> <problem>); got 0",
      err(Array()))
  }

  @Test def verifyRejectsZeroPositionalsWithFlags(): Unit = {
    assertEquals("Expected exactly two positional arguments (<domain> <problem>); got 0",
      err(Array("--format", "simple", "--energy")))
  }

  @Test def verifyRejectsOnePositional(): Unit = {
    assertEquals("Expected exactly two positional arguments (<domain> <problem>); got 1",
      err(Array("d.hpdl")))
  }

  @Test def verifyRejectsOnePositionalWithFlags(): Unit = {
    assertEquals("Expected exactly two positional arguments (<domain> <problem>); got 1",
      err(Array("d.hpdl", "--format", "simple")))
  }

  @Test def verifyRejectsThreePositionals(): Unit = {
    assertEquals("Expected exactly two positional arguments (<domain> <problem>); got 3",
      err(Array("a.hpdl", "b.hpdl", "c.hpdl")))
  }

  @Test def verifyRejectsThreePositionalsWithFlags(): Unit = {
    assertEquals("Expected exactly two positional arguments (<domain> <problem>); got 3",
      err(Array("a.hpdl", "b.hpdl", "c.hpdl", "--format", "simple")))
  }

  // Case 2 — wrong extension at the 1st / 2nd positional (one correct, one wrong).

  @Test def verifyRejectsWrongFirstPositional(): Unit = {
    assertEquals("Domain and problem must be .hpdl or .hddl files (got 'd.txt', 'p.hpdl')",
      err(Array("d.txt", "p.hpdl")))
  }

  @Test def verifyRejectsWrongSecondPositional(): Unit = {
    assertEquals("Domain and problem must be .hpdl or .hddl files (got 'd.hpdl', 'p.txt')",
      err(Array("d.hpdl", "p.txt")))
  }

  // Case 3 — .json / .txt extensions used as positionals, with and without flags.

  @Test def verifyRejectsJsonAndTxtPositionals(): Unit = {
    assertEquals("Domain and problem must be .hpdl or .hddl files (got 'd.json', 'p.txt')",
      err(Array("d.json", "p.txt")))
  }

  @Test def verifyRejectsJsonAndTxtPositionalsWithFlags(): Unit = {
    assertEquals("Domain and problem must be .hpdl or .hddl files (got 'd.json', 'p.txt')",
      err(Array("d.json", "p.txt", "--format", "simple")))
  }

  // Case 4 — unknown / duplicate optional flags (the "5th flag" scenarios).

  @Test def verifyRejectsUnknownFlag(): Unit = {
    assertEquals("Unknown option: --bogus",
      err(Array("d.hpdl", "p.hpdl", "--bogus")))
  }

  @Test def verifyRejectsFifthFlagDuplicate(): Unit = {
    assertEquals("Duplicate flag: --format",
      err(Array("d.hpdl", "p.hpdl",
        "--format", "simple", "--plan", "a.txt", "--stats", "b.json", "--energy",
        "--format", "simple")))
  }

  @Test def verifyRejectsFifthFlagUnknown(): Unit = {
    assertEquals("Unknown option: --bogus",
      err(Array("d.hpdl", "p.hpdl",
        "--format", "simple", "--plan", "a.txt", "--stats", "b.json", "--energy",
        "--bogus")))
  }

  @Test def verifyRejectsMissingValue(): Unit = {
    assertEquals("Missing value for --plan",
      err(Array("d.hpdl", "p.hpdl", "--plan")))
  }

  @Test def verifyRejectsDuplicateFlag(): Unit = {
    assertEquals("Duplicate flag: --plan",
      err(Array("d.hpdl", "p.hpdl", "--plan", "a.txt", "--plan", "b.txt")))
  }

  @Test def verifyRejectsFlagAsValue(): Unit = {
    assertEquals("Missing value for --plan",
      err(Array("d.hpdl", "p.hpdl", "--plan", "--stats", "x.json")))
  }

  // Case 5 — --format accepts only ipc / simple.

  @Test def verifyRejectsUnknownFormat(): Unit = {
    assertEquals("Expected --format to be 'ipc' or 'simple' (got 'xml')",
      err(Array("d.hpdl", "p.hpdl", "--format", "xml")))
  }

  // Case 6 — --plan must not accept .json.

  @Test def verifyRejectsNonTxtPlan(): Unit = {
    assertEquals("--plan path must end with .txt (got 'p.json')",
      err(Array("d.hpdl", "p.hpdl", "--plan", "p.json")))
  }

  // Case 7 — --stats must not accept .txt.

  @Test def verifyRejectsNonJsonStats(): Unit = {
    assertEquals("--stats path must end with .json (got 's.txt')",
      err(Array("d.hpdl", "p.hpdl", "--stats", "s.txt")))
  }

  @Test def verifyAcceptsUppercaseExtensions(): Unit = {
    val o = ok(Array("D.HPDL", "P.Hpdl", "--stats", "S.JSON", "--plan", "P.TXT"))
    assertEquals(Some("S.JSON"), o.statsPath)
    assertEquals(Some("P.TXT"), o.planPath)
  }

  @Test def verifyAcceptsHddl(): Unit =
    assertTrue(CliOptions.parse(Array("d.hddl", "p.hddl")).isRight)
}
