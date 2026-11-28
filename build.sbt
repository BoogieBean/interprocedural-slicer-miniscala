ThisBuild / scalaVersion := "3.3.9"

lazy val root = (project in file("."))
  .settings(
    name := "interprocedural-slicer-miniscala",
    Compile / scalaSource := baseDirectory.value / "src" / "miniscala",
    Test / scalaSource := baseDirectory.value / "src" / "tests",
    libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.20" % Test
  )
