ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.3.7"

lazy val root = (project in file("."))
  .settings(
    name                                   := "adventofcodese",
    libraryDependencies += "org.typelevel" %% "cats-effect" % "3.6.3",
    libraryDependencies += "com.lihaoyi"   %% "pprint"      % "0.9.6",
    libraryDependencies += "org.scalatest" %% "scalatest"   % "3.2.18" % Test,
    Compile / scalacOptions ++= Seq(
      "-explain",
      "-explain-types"
    ),
    Compile / compile := (Compile / compile)
      .dependsOn(Compile / scalafmt)
      .value,
    Test / compile := (Test / compile)
      .dependsOn(Test / scalafmt)
      .value
  )
