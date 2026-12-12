scalaVersion := "3.9.0"

lazy val root = rootProject
  .settings(
    name := "FPLab2",
    libraryDependencies ++= Seq(
      "com.lihaoyi" %% "ujson" % "3.3.1",
      "org.typelevel" %% "cats-effect" % "3.5.7"
    )
  )