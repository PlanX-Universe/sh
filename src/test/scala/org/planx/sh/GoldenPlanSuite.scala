package org.planx.sh

import org.junit._
import org.junit.Assert._
import org.planx.sh.services.PlanningServices
import org.planx.sh.solving.LoopDetection

import java.io.File
import scala.collection.mutable.ListBuffer
import scala.io.Source

/** Regression test against golden plans: every case listed in `cases.tsv` of the golden
  * directory is planned again and its IPC output must equal the stored plan byte for byte.
  *
  * The golden directory is kept outside the repository. Its location is taken from the system
  * property `sh.golden` or the environment variable `SH_GOLDEN`; when neither is set, the suite
  * is skipped. Domains and problems are read from three places, chosen by the start of the path in
  * `cases.tsv`: a path without a prefix is read from `src/test/resources/repository` on the
  * classpath, `golden:` from the golden directory, and `domains:` from a checkout of the
  * htn-domains repository, whose location is taken from the system property `sh.domains` or the
  * environment variable `SH_DOMAINS` (cases that use it need it). A fourth column may set the loop
  * detection (`--loops left`). With the system property `sh.golden.cases` (a regular expression),
  * only the cases whose names match are run.
  *
  * Each case runs in its own thread with a large stack (the search is recursive) and a time
  * limit, so a regression that loops shows up as a failure rather than hanging the build.
  */
class GoldenPlanSuite {

  private val StackBytes = 512L * 1024 * 1024
  private val TimeLimitMs = 120000L

  private def goldenDir: Option[File] =
    Option(System.getProperty("sh.golden")).orElse(sys.env.get("SH_GOLDEN"))
      .filter(_.nonEmpty).map(new File(_))

  private def domainsDir: Option[File] =
    Option(System.getProperty("sh.domains")).orElse(sys.env.get("SH_DOMAINS"))
      .filter(_.nonEmpty).map(new File(_))

  private def read(file: File): String = {
    val src = Source.fromFile(file, "UTF-8")
    try src.mkString finally src.close()
  }

  private def caseFile(path: String): File =
    if (path.startsWith("golden:")) new File(goldenDir.get, path.stripPrefix("golden:"))
    else if (path.startsWith("domains:")) {
      if (domainsDir.isEmpty) fail("the case needs the htn-domains checkout (-Dsh.domains or SH_DOMAINS)")
      new File(domainsDir.get, path.stripPrefix("domains:"))
    } else repositoryFile(path)

  private def repositoryFile(relative: String): File = {
    val url = getClass.getResource("/repository/" + relative)
    if (url == null) fail("cannot locate /repository/" + relative + " on the classpath")
    new File(url.toURI)
  }

  /** Plans one case and returns its IPC output, or a description of what went wrong. */
  private def planCase(domain: String, problem: String, loops: LoopDetection): Either[String, String] = {
    @volatile var result: Either[String, String] = Left("did not finish within " + TimeLimitMs / 1000 + " s")
    val worker = new Thread(null, new Runnable {
      def run(): Unit = {
        result =
          try {
            val (d, p) = PlanningServices.parseDomainAndProblem(
              caseFile(domain).getAbsolutePath, caseFile(problem).getAbsolutePath)
            PlanningServices.planWithParsedDomainAndProblem(d, p, 1, loops) match {
              case Some(plans) if plans.nonEmpty => Right(plans.reverse.head.toIPC)
              case _                             => Left("no plan found")
            }
          } catch {
            case e: Throwable => Left(e.getClass.getSimpleName + ": " + e.getMessage)
          }
      }
    }, "golden-case", StackBytes)
    worker.setDaemon(true)
    worker.start()
    worker.join(TimeLimitMs)
    result
  }

  @Test def verifyGoldenPlans(): Unit = {
    val dir = goldenDir
    Assume.assumeTrue("golden directory not set (-Dsh.golden or SH_GOLDEN); skipping", dir.isDefined)
    val selected = Option(System.getProperty("sh.golden.cases")).map(_.r)
    val cases = read(new File(dir.get, "cases.tsv")).split("\n").toList
      .map(_.trim).filter(l => l.nonEmpty && !l.startsWith("#")).map(_.split("\t"))
      .filter(c => selected.forall(_.findFirstIn(c(0)).isDefined))
    assertTrue("cases.tsv lists no cases", cases.nonEmpty)

    val failures = ListBuffer[String]()
    for (c <- cases) {
      val Array(name, domain, problem) = c.take(3)
      val loops = c.lift(3).map(_.trim.split("\\s+").toList) match {
        case Some(List("--loops", setting)) => LoopDetection.parse(setting, -1).getOrElse(throw new AssertionError("bad loop setting in case " + name))
        case Some(other) if other != List("") => throw new AssertionError("unknown options in case " + name + ": " + other.mkString(" "))
        case _ => LoopDetection.Off
      }
      val expected = read(new File(dir.get, "plans/" + name + ".ipc.txt"))
      planCase(domain, problem, loops) match {
        case Right(actual) if actual == expected => ()
        case Right(_)                            => failures += name + ": plan differs from the golden plan"
        case Left(reason)                        => failures += name + ": " + reason
      }
    }
    println(s"Golden plans: ${cases.length - failures.length} of " + cases.length + " match")
    if (failures.nonEmpty) fail(s"${failures.length} of ${cases.length} cases failed:\n" + failures.mkString("\n"))
  }
}
