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
// java.time for Scala.js and Scala Native; the version skunk uses.
val scalaJavaTimeVersion = "2.6.0"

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

// Scala.js and Scala Native artifacts: no MiMa (it reads JVM bytecode), java.time polyfill.
val nonJvmSettings = Seq(
  mimaPreviousArtifacts := Set.empty,
  libraryDependencies += "io.github.cquiroz" %% "scala-java-time" % scalaJavaTimeVersion
)

val jsSettings = nonJvmSettings ++ Seq(
  // fs2 uses Node.js modules: tests run as CommonJS on Node.
  Test / scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule))
)

val noPublish = Seq(publish / skip := true, mimaPreviousArtifacts := Set.empty)

lazy val root = project
  .in(file("."))
  .aggregate(jvm, js, native)
  .settings(name := "plscala-root")
  .settings(noPublish)

// Per-platform aggregates, used by CI: `sbt jvm/test`, `sbt js/test`, `sbt native/test`.
lazy val jvm = project
  .in(file("modules/.aggregates/jvm"))
  .aggregate(core.jvm, jdbc, skunk.jvm, doobie, slick, tests)
  .settings(noPublish)

lazy val js = project
  .in(file("modules/.aggregates/js"))
  .aggregate(core.js, skunk.js, skunkTests.js)
  .settings(noPublish)

lazy val native = project
  .in(file("modules/.aggregates/native"))
  .aggregate(core.native, skunk.native, skunkTests.native)
  .settings(noPublish)

lazy val core = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .settings(commonSettings)
  .settings(
    name := "plscala-core",
    description :=
      "Write PostgreSQL queries and server-side functions in plain Scala; macros compile them to SQL and PL/pgSQL."
  )
  .jsSettings(jsSettings)
  .nativeSettings(nonJvmSettings)

lazy val jdbc = project
  .in(file("modules/jdbc"))
  .dependsOn(core.jvm)
  .settings(commonSettings)
  .settings(
    name := "plscala-jdbc",
    description := "Run plscala statements on a plain java.sql.Connection.",
    libraryDependencies += "org.postgresql" % "postgresql" % postgresJdbcVersion % Provided
  )

lazy val skunk = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/skunk"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(
    name := "plscala-skunk",
    description := "Run plscala statements with skunk.",
    libraryDependencies += "org.tpolecat" %% "skunk-core" % skunkVersion
  )
  .jsSettings(jsSettings)
  .nativeSettings(nonJvmSettings)

lazy val doobie = project
  .in(file("modules/doobie"))
  .dependsOn(core.jvm, jdbc)
  .settings(commonSettings)
  .settings(
    name := "plscala-doobie",
    description := "Run plscala statements with doobie.",
    libraryDependencies += "org.tpolecat" %% "doobie-core" % doobieVersion
  )

lazy val slick = project
  .in(file("modules/slick"))
  .dependsOn(core.jvm, jdbc)
  .settings(commonSettings)
  .settings(
    name := "plscala-slick",
    description := "Run plscala statements with Slick.",
    libraryDependencies += "com.typesafe.slick" %% "slick" % slickVersion
  )

// Integration tests against a real PostgreSQL (Testcontainers). Not published.
lazy val tests = project
  .in(file("modules/tests"))
  .dependsOn(core.jvm, jdbc, skunk.jvm, doobie, slick)
  .settings(commonSettings)
  .settings(noPublish)
  .settings(
    name := "plscala-tests",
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

// skunk on Scala.js (Node.js) and Scala Native, against the PostgreSQL in PLSCALA_PG_HOST
// (with PLSCALA_PG_PORT, PLSCALA_PG_USER, PLSCALA_PG_PASSWORD, PLSCALA_PG_DATABASE).
// Skipped when PLSCALA_PG_HOST is not set. Not published.
lazy val skunkTests = crossProject(JSPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/skunk-tests"))
  .dependsOn(core, skunk)
  .settings(commonSettings)
  .settings(noPublish)
  .settings(
    name := "plscala-skunk-tests",
    libraryDependencies += "org.typelevel" %% "munit-cats-effect" % munitCatsEffectVersion % Test
  )
  .jsSettings(jsSettings)
  .nativeSettings(nonJvmSettings)
