import sbtassembly.MergeStrategy
import sbtassembly.PathList

val logbackClassicV = "1.2.13"
scalaVersion := "2.13.16"
// Report deprecations, unchecked type tests, features used without import, and other likely mistakes.
// Matches on the open (unsealed) hierarchies of expressions and effects are not reported as inexhaustive.
scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-Xlint", "-Xlint:-strict-unsealed-patmat",
  "-Wunused:imports,privates,locals,patvars")

lazy val shPlanningSystem = (project in file("."))
  .settings(
    name := "SH Planning System",
    libraryDependencies ++= Seq(
      "org.scala-lang.modules" %% "scala-parser-combinators" % "1.1.2",
      "org.clapper"            %% "grizzled-slf4j"           % "1.3.4",
      "ch.qos.logback"         %  "logback-classic"          % logbackClassicV,
      "io.spray"               %% "spray-json"               % "1.3.6",     // statistics as JSON
      "com.typesafe.akka"      %% "akka-actor"               % "2.5.32",    // REST services
      "com.typesafe.akka"      %% "akka-stream"              % "2.5.32",
      "com.typesafe.akka"      %% "akka-http"                % "10.1.15",
      "junit"                  %  "junit"                    % "4.13.2" % Test,
      "com.github.sbt"         %  "junit-interface"          % "0.13.3" % Test
  )
  )

// Run the JUnit 4 suites with `sbt test`; -v lists each test as it runs.
Test / testOptions += Tests.Argument(TestFrameworks.JUnit, "-q", "-v")
// The run statistics are kept in one global object (Statistics), so suites must not run in parallel.
Test / parallelExecution := false

Compile / mainClass := Some("org.planx.sh.client.Client")
assembly / assemblyJarName := "sh-mb.jar"
assembly / assemblyMergeStrategy := {
  case PathList("META-INF", "MANIFEST.MF") => MergeStrategy.discard   // stray HTTPServer manifest
  case PathList("META-INF", xs @ _*)       => MergeStrategy.discard
  case "reference.conf"                    => MergeStrategy.concat     // akka/spray need this
  case "application.conf"                  => MergeStrategy.concat
  case x                                   => MergeStrategy.first
}