val http4sVersion = "0.23.39"
val log4catsVersion = "2.8.0"
val tapirVersion = "1.14.2"
lazy val root = (project in file("."))
  .settings(
    name := "collatex-reptilian",
    version := "0.1.0-SNAPSHOT",
    scalaVersion := "3.9.0",
    assemblyJarName := s"collatex-reptilian-0.1.0-SNAPSHOT.jar",
    fork := true, // Enable forking for all run tasks
    Compile / run / fork := true, // Ensure forking for run
    Compile / run / javaOptions += "-Dcats.effect.warnOnNonMainThreadDetected=false", // Suppress IOApp warning
    Global / excludeLintKeys += (Compile / runMain / fork), // Suppress unused key warning
    Compile / resourceDirectories -= baseDirectory.value / "src" / "main" / "outputs",
    Compile / resourceDirectories -= baseDirectory.value / "src" / "main" / "mockups",
    Compile / resourceDirectories -= baseDirectory.value / "src" / "main" / "docs" / "refs",
    assembly / mainClass := None, // Some("net.collatex.reptilian.manifest"),
    scalacOptions := Seq(
      "-unchecked",
      "-deprecation",
      "-feature",
      "-Wvalue-discard",
      "-Wunused:imports",
      "-Wunused:privates",
      "-Wunused:params",
      "-Wunused:patvars",
      "-Wunused:implicits",
      "-Wunused:locals" // can change to "all" to add unchecked, deprecation, and feature
    ),
    libraryDependencies ++= Seq(
      "org.relaxng" % "jing" % "20241231",
      "com.lihaoyi" %% "os-lib" % "0.11.10",
      "com.lihaoyi" %% "upickle" % "4.4.3",
      "com.github.haifengl" %% "smile-scala" % "7.3.0",
      "org.scalatest" %% "scalatest" % "3.2.20" % Test,
      "com.lihaoyi" %% "scalatags" % "0.13.1",
      "de.sciss" %% "fingertree" % "1.5.5",
      "org.scala-lang.modules" %% "scala-xml" % "2.5.0",
      "io.github.pityka" %% "pairwisealignment" % "2.2.7",
      "de.sciss" %% "linkernighantsp" % "0.1.3",
      "org.typelevel" %% "cats-core" % "2.13.0",
      "org.typelevel" %% "cats-effect-testing-scalatest" % "1.8.0" % Test,
      "org.scala-lang.modules" %% "scala-collection-contrib" % "0.4.0",
      "net.sf.saxon" % "Saxon-HE" % "13.1",
      "com.lihaoyi" %% "requests" % "0.9.3",
      "com.networknt" % "json-schema-validator" % "3.0.9",
      "org.virtuslab" %% "scala-yaml" % "0.3.3",
      "org.http4s" %% "http4s-dsl" % http4sVersion,
      "org.http4s" %% "http4s-ember-server" % http4sVersion,
      "org.http4s" %% "http4s-ember-client" % http4sVersion,
      "org.http4s" %% "http4s-server" % http4sVersion,
      "org.typelevel" %% "log4cats-slf4j" % log4catsVersion,
      "ch.qos.logback" % "logback-classic" % "1.6.8",
      "com.typesafe.scala-logging" %% "scala-logging" % "3.9.6",
      "com.softwaremill.sttp.tapir" %% "tapir-core" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-netty-server" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-netty-server-sync" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-json-upickle" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-cats-effect" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-core" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-cats-effect" % tapirVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-http4s-server" % tapirVersion, // Or your preferred server
      "co.fs2" %% "fs2-core" % "3.16.0",
      "com.softwaremill.ox" %% "core" % "1.1.2",
      "org.rogach" %% "scallop" % "6.0.1"
    ),
    assembly / assemblyMergeStrategy := {
      case PathList("META-INF", "services", _ @_*) => MergeStrategy.concat
      case PathList("META-INF", _ @_*)             => MergeStrategy.discard
      case _                                       => MergeStrategy.first
    }
  )
