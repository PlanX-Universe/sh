package org.planx.sh

import java.io.File

import org.junit._
import org.junit.Assert._
import org.planx.sh.parsing.hpdl.{HPDLParseException, HPDLProblemParser}

class HPDLProblemParserSuite {

  private val WELL_FORMED =
    "(define (problem p) (:domain d) (:requirements) (:init) (:goal-tasks (sequence (t))))"

  /** Runs the string parser and returns the thrown HPDLParseException. */
  private def parseError(input: String): HPDLParseException =
    try {
      HPDLProblemParser.processProblemStringToObject(input)
      throw new AssertionError("expected HPDLParseException for: " + input)
    } catch {
      case e: HPDLParseException => e
    }

  private def tempFile(content: String): File = {
    val f = File.createTempFile("problem", ".hpdl")
    f.deleteOnExit()
    val os = new java.io.FileOutputStream(f)
    try os.write(content.getBytes("UTF-8")) finally os.close()
    f
  }

  @Test def verifyWellFormedProblemParses(): Unit = {
    assertEquals("d", HPDLProblemParser.processProblemStringToObject(WELL_FORMED).domainName)
  }

  // Exact error messages (position + reason), not just "line > 0".

  @Test def verifyTruncatedProblemExactError(): Unit = {
    assertEquals("[HPDL parse Failure] at line 1, col 32: end of input",
      parseError("(define (problem p) (:domain d)").getMessage)
  }

  @Test def verifyEmptyProblemExactError(): Unit = {
    assertEquals("[HPDL parse Failure] at line 1, col 1: end of input",
      parseError("").getMessage)
  }

  @Test def verifyUnclosedCommentExactError(): Unit = {
    assertEquals("[HPDL parse Failure] at line 1, col 21: ''('' expected but '/' found",
      parseError("(define (problem p) /* oops").getMessage)
  }

  @Test def verifyIllegalCharactersExactError(): Unit = {
    assertEquals("[HPDL parse Failure] at line 1, col 9: ''('' expected but  found",
      parseError("(define @@@)").getMessage)
  }

  @Test def verifyMissingFinalParenExactError(): Unit = {
    assertEquals("[HPDL parse Failure] at line 1, col 85: end of input",
      parseError("(define (problem p) (:domain d) (:requirements) (:init) (:goal-tasks (sequence (t)))").getMessage)
  }

  @Test def verifyErrorKindIsFailure(): Unit = {
    // For these inputs the parser only ever yields a backtrackable "Failure".
    assertEquals("Failure", parseError("(define (problem p) (:domain d)").kind)
  }

  // UTF-8 file reading (readFile helper).

  @Test def verifyUtf8CommentFileParses(): Unit = {
    val f = tempFile("; caf\u00e9\n" + WELL_FORMED + "\n")
    assertEquals("d", HPDLProblemParser.processProblemFileToObject(f.getAbsolutePath).domainName)
  }

  @Test def verifyBomFileFailsExactError(): Unit = {
    val f = File.createTempFile("bom", ".hpdl")
    f.deleteOnExit()
    val os = new java.io.FileOutputStream(f)
    os.write(Array[Byte](0xEF.toByte, 0xBB.toByte, 0xBF.toByte))
    os.write(WELL_FORMED.getBytes("UTF-8"))
    os.close()
    val e = try {
      HPDLProblemParser.processProblemFileToObject(f.getAbsolutePath)
      throw new AssertionError("expected HPDLParseException for a BOM-prefixed file")
    } catch {
      case ex: HPDLParseException => ex
    }
    assertEquals("[HPDL parse Failure] at line 1, col 1: ''('' expected but  found", e.getMessage)
  }

  @Test def verifySameFileCanBeParsedTwice(): Unit = {
    val f = tempFile(WELL_FORMED + "\n")
    val p1 = HPDLProblemParser.processProblemFileToObject(f.getAbsolutePath)
    val p2 = HPDLProblemParser.processProblemFileToObject(f.getAbsolutePath)
    assertEquals(p1.domainName, p2.domainName)
  }

  // checkProblemStringSyntax / checkProblemFileSyntax now throw on failure.

  @Test def verifyCheckProblemStringSyntaxThrowsOnMalformed(): Unit = {
    val e = try {
      HPDLProblemParser.checkProblemStringSyntax("(define (problem p) (:domain d)")
      throw new AssertionError("expected HPDLParseException")
    } catch {
      case ex: HPDLParseException => ex
    }
    assertEquals("[HPDL parse Failure] at line 1, col 32: end of input", e.getMessage)
  }

  @Test def verifyCheckProblemStringSyntaxAcceptsValid(): Unit = {
    HPDLProblemParser.checkProblemStringSyntax(WELL_FORMED)   // must not throw
  }

  @Test def verifyCheckProblemFileSyntaxReadsUtf8ValidFile(): Unit = {
    val f = tempFile("; caf\u00e9\n" + WELL_FORMED + "\n")
    HPDLProblemParser.checkProblemFileSyntax(f.getAbsolutePath)   // must not throw
  }
}

