package org.planx.sh

import java.io.File
import java.nio.file.Files
import org.junit._
import org.junit.Assert._
import org.planx.sh.storing.FileStorer

class FileStorerSuite {

  private def tempFile(): File = {
    val f = File.createTempFile("filestorer", ".txt")
    f.deleteOnExit()
    f
  }

  private def readUtf8(f: File): String = {
    val src = scala.io.Source.fromFile(f, "UTF-8")
    try src.mkString finally src.close()
  }

  @Test def verifyWritesTextAsGiven() = {
    val f = tempFile()
    FileStorer.writeText(f.getAbsolutePath, "a\nb\n")
    val bytes = Files.readAllBytes(f.toPath)
    assertEquals(4, bytes.length)
    assertFalse(new String(bytes, "UTF-8").contains("\r"))
  }

  @Test def verifyOverwritesExistingContent() = {
    val f = tempFile()
    FileStorer.writeText(f.getAbsolutePath, "first-content")
    FileStorer.writeText(f.getAbsolutePath, "second")
    assertEquals("second", readUtf8(f))
  }

  @Test def verifyRoundTripsNonAscii() = {
    val f = tempFile()
    FileStorer.writeText(f.getAbsolutePath, "caf\u00e9")
    assertEquals("caf\u00e9", readUtf8(f))
  }
}
