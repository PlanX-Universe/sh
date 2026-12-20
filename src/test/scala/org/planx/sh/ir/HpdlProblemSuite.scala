package org.planx.sh.ir

import java.io.File

import org.junit._
import org.junit.Assert._

/** Reading HPDL problems: errors with their positions, files, and parsing the same file twice. */
class HpdlProblemSuite {

  private val WellFormed =
    "(define (problem p) (:domain d) (:requirements) (:init) (:goal-tasks (sequence (t))))"

  private def error(input: String): IrException =
    try { HpdlFrontEnd.parseProblem(input); throw new AssertionError("expected an error for: " + input) }
    catch { case e: IrException => e }

  private def at(e: IrException): (Int, Int) = (e.pos.line, e.pos.column)

  private def tempFile(bytes: Array[Byte]): File = {
    val f = File.createTempFile("problem", ".hpdl")
    f.deleteOnExit()
    val os = new java.io.FileOutputStream(f)
    try os.write(bytes) finally os.close()
    f
  }

  @Test def verifyWellFormedProblemParses(): Unit =
    assertEquals("d", HpdlFrontEnd.parseProblem(WellFormed).domainName)

  @Test def verifyTruncatedProblem(): Unit = assertEquals((1, 32), at(error("(define (problem p) (:domain d)")))

  @Test def verifyEmptyProblem(): Unit = assertEquals((1, 1), at(error("")))

  @Test def verifyUnclosedComment(): Unit = assertEquals((1, 21), at(error("(define (problem p) /* oops")))

  @Test def verifyIllegalCharacters(): Unit = assertEquals((1, 9), at(error("(define @@@)")))

  @Test def verifyMissingFinalParen(): Unit =
    assertEquals((1, 85), at(error("(define (problem p) (:domain d) (:requirements) (:init) (:goal-tasks (sequence (t)))")))

  @Test def verifyMisspelledSection(): Unit = {
    val e = error("(define (problem p) (:domain d) (:int) (:goal-tasks (sequence (t))))")
    assertEquals((1, 34), at(e))
    assertTrue(e.getMessage, e.getMessage.contains("did you mean ':init'"))
  }

  @Test def verifyErrorNamesTheFile(): Unit = {
    val f = tempFile("(define (problem p) (:domain d)".getBytes("UTF-8"))
    val e = try { HpdlFrontEnd.parseProblemFile(f.getAbsolutePath); null } catch { case ex: IrException => ex }
    assertTrue(e.getMessage, e.getMessage.startsWith(f.getAbsolutePath + ", line 1, column 32: "))
  }

  @Test def verifyUtf8CommentFileParses(): Unit = {
    val f = tempFile(("; caf\u00e9\n" + WellFormed + "\n").getBytes("UTF-8"))
    assertEquals("d", HpdlFrontEnd.parseProblemFile(f.getAbsolutePath).domainName)
  }

  /** A UTF-8 byte order mark, which some editors write, is ignored. */
  @Test def verifyBomFileParses(): Unit = {
    val f = tempFile(Array[Byte](0xEF.toByte, 0xBB.toByte, 0xBF.toByte) ++ WellFormed.getBytes("UTF-8"))
    assertEquals("d", HpdlFrontEnd.parseProblemFile(f.getAbsolutePath).domainName)
  }

  @Test def verifySameFileCanBeParsedTwice(): Unit = {
    val f = tempFile((WellFormed + "\n").getBytes("UTF-8"))
    assertEquals(HpdlFrontEnd.parseProblemFile(f.getAbsolutePath), HpdlFrontEnd.parseProblemFile(f.getAbsolutePath))
  }
}
