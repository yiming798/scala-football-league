scalaVersion := "3.9.0"

lazy val root = rootProject
  .settings(
    name := "riverside-league",
    Compile / mainClass := Some("Main"),
    libraryDependencies ++= Seq(
      "com.outr" %% "scalapass" % "1.2.8",
      "com.lihaoyi" %% "ujson" % "3.3.1",
      "org.scalameta" %% "munit" % "1.0.2" % Test
    ),
    Test / parallelExecution := false
  )
