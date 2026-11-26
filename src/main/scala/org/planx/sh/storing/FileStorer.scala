package org.planx.sh.storing

import java.io.{File, FileOutputStream, OutputStreamWriter}

object FileStorer {

  // we are using OutputStreamWriter and not FileWriter because the latter uses the platform default encoding, which is not UTF-8 on Windows
  // Non UTF-8 character set mangles non-ASCII text (`café`, non-ASCII identifiers) and produces different bytes on Windows vs Linux. Our parsers read UTF‑8, so we must write UTF‑8 to keep one encoding across the pipeline.
  def writeText(path: String, content: String): Unit = {
    val out = new OutputStreamWriter(new FileOutputStream(new File(path)), "UTF-8")
    try out.write(content) finally out.close()
  }
}
