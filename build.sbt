import Dependencies.*
import sbt.*

version := "0.1.0-SNAPSHOT"

scalaVersion := "3.9.0"

scalacOptions ++= Seq(
//    "-Vprofile",
  //   "-Yprofile-enabled",
  // "--verbose",
  "-Werror:false",
  "-explain",
  "-feature",
  "-Yprint-debug",
  "-Xcheck-macros",
  "-deprecation",
  "-source:future",
  "-language:strictEquality",
  "-language:experimental.modularity",
  "-no-indent",
  "-Wsafe-init",
  "-Yshow-suppressed-errors",
  "-Xsemanticdb"
)

lazy val root = (project in file(".")).settings(
  name              := "slips",
  scalafmtOnCompile := true,
  Test / sources    := (Test / sources).dependsOn(Test / scalafmt).value,

  libraryDependencies ++= libraries,
  testFrameworks += new TestFramework("zio.test.sbt.ZTestFramework"),

  semanticdbEnabled := true,
  semanticdbVersion := "4.9.8"
)
