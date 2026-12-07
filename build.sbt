// Library is compiled with the Scala 3.9 LTS: every user on 3.9 or newer can consume it.
val scala3Lts = "3.9.0"
// Newest Scala 3, used in CI to check that the macros still expand correctly on current compilers.
val scala3Next = "3.10.1"

val skunkVersion = "1.0.0"
val doobieVersion = "1.0.0-RC12"
val slickVersion = "3.6.1"
val postgresJdbcVersion = "42.7.15"
val munitVersion = "1.3.6"
val munitCatsEffectVersion = "2.2.1"
val testcontainersVersion = "2.0.5"

ThisBuild / organization := "com.github.lolgab"
ThisBuild / homepage := Some(uri("https://github.com/lolgab/plscala"))
ThisBuild / licenses := List(License.Apache2)
ThisBuild / developers := List(
  Developer("lolgab", "Lorenzo Gabriele", "", uri("https://github.com/lolgab"))
)
ThisBuild / scmInfo := Some(
  ScmInfo(uri("https://github.com/lolgab/plscala"), "scm:git:git@github.com:lolgab/plscala.git")
)
ThisBuild / scalaVersion := scala3Lts
ThisBuild / crossScalaVersions := Seq(scala3Lts, scala3Next)
ThisBuild / versionScheme := Some("early-semver")

val commonSettings = Seq(
  scalacOptions ++= Seq(
    "-deprecation",
    "-feature",
    "-unchecked",
    "-Wunused:imports"
  ),
  Test / scalacOptions += "-Xcheck-macros",
  // Binary compatibility checks start automatically after the first stable release tag.
  mimaPreviousArtifacts :=
    previousStableVersion.value
      .map(v => organization.value %% moduleName.value % v)
      .toSet,
  libraryDependencies += "org.scalameta" %% "munit" % munitVersion % Test
)

lazy val root = project
  .in(file("."))
  .aggregate(core, jdbc, skunk, doobie, slick, tests)
  .settings(
    name := "plscala-root",
    publish / skip := true,
    mimaPreviousArtifacts := Set.empty
  )

lazy val core = project
  .in(file("modules/core"))
  .settings(commonSettings)
  .settings(
    name := "plscala-core",
    description :=
      "Write PostgreSQL queries and server-side functions in plain Scala; macros compile them to SQL and PL/pgSQL."
  )

lazy val jdbc = project
  .in(file("modules/jdbc"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "plscala-jdbc",
    description := "Run plscala statements on a plain java.sql.Connection.",
    libraryDependencies += "org.postgresql" % "postgresql" % postgresJdbcVersion % Provided
  )

lazy val skunk = project
  .in(file("modules/skunk"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "plscala-skunk",
    description := "Run plscala statements with skunk.",
    libraryDependencies += "org.tpolecat" %% "skunk-core" % skunkVersion
  )

lazy val doobie = project
  .in(file("modules/doobie"))
  .dependsOn(core, jdbc)
  .settings(commonSettings)
  .settings(
    name := "plscala-doobie",
    description := "Run plscala statements with doobie.",
    libraryDependencies += "org.tpolecat" %% "doobie-core" % doobieVersion
  )

lazy val slick = project
  .in(file("modules/slick"))
  .dependsOn(core, jdbc)
  .settings(commonSettings)
  .settings(
    name := "plscala-slick",
    description := "Run plscala statements with Slick.",
    libraryDependencies += "com.typesafe.slick" %% "slick" % slickVersion
  )

// Integration tests against a real PostgreSQL (Testcontainers). Not published.
lazy val tests = project
  .in(file("modules/tests"))
  .dependsOn(core, jdbc, skunk, doobie, slick)
  .settings(commonSettings)
  .settings(
    name := "plscala-tests",
    publish / skip := true,
    mimaPreviousArtifacts := Set.empty,
    Test / fork := true,
    Test / parallelExecution := false,
    Test / envVars ++= sys.env.filter { case (k, _) => k.startsWith("PLSCALA_") },
    Test / javaOptions += s"-Dplscala.tests.base=${baseDirectory.value.getAbsolutePath}",
    libraryDependencies ++= Seq(
      "org.postgresql" % "postgresql" % postgresJdbcVersion % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCatsEffectVersion % Test,
      "org.testcontainers" % "testcontainers-postgresql" % testcontainersVersion % Test,
      "org.slf4j" % "slf4j-nop" % "2.0.17" % Test
    )
  )
