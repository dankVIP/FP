scalaVersion := "3.9.0"

lazy val root = rootProject
  .settings(
    name := "FPLab0",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "ujson" % "3.3.1"
    )
  )
