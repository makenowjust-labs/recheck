import scala.scalanative.build.BuildTarget
import scala.scalanative.build.Mode

Global / onChangedBuildSource := ReloadOnSourceChanges

ThisBuild / organization := "codes.quine.labs"
ThisBuild / homepage := Some(uri("https://github.com/makenowjust-labs/recheck"))
ThisBuild / licenses := Seq(License.MIT)
ThisBuild / developers := List(
  Developer(
    "makenowjust",
    "TSUYUSATO Kitsune",
    "make.just.on@gmail.com",
    uri("https://quine.codes/")
  )
)
ThisBuild / versionScheme := Some("early-semver")

ThisBuild / scalaVersion := "3.10.1"
ThisBuild / scalacOptions ++= Seq(
  "-encoding",
  "UTF-8",
  "-feature",
  "-deprecation",
  "-Wunused:all"
)

// Scalafix config:
ThisBuild / semanticdbEnabled := true
ThisBuild / semanticdbVersion := scalafixSemanticdb.revision

val releaseVersion = taskKey[String]("A release version")
ThisBuild / releaseVersion := (
  if version.value.endsWith("-SNAPSHOT") then previousStableVersion.value.getOrElse("0.0.0")
  else version.value
)

val generateParameters = taskKey[Seq[File]]("Generate the Scala sources of the parameters from the schema")

val generateUnicodeData = taskKey[Seq[File]]("Generate the Scala sources of the Unicode data")

val generateSnapshots = taskKey[Seq[File]]("Generate the Scala source of the snapshots of the tests")

val generateRuntimeVersions =
  taskKey[Seq[File]]("Generate the Scala source of the versions of the runtimes that the tests run")

val generateVersion = taskKey[Seq[File]]("Generate the Scala source of the version of recheck")

val updateSnapshots = taskKey[Unit]("Replace the snapshots of the tests with the ones that the tests wrote")

/** The target of zig to build the native CLI for, or none to build it for this machine by clang. */
val nativeTarget = sys.env.get("RECHECK_NATIVE_TARGET")

def parametersGenerator(targets: ParametersGen.Target*): Seq[Def.Setting[?]] = Seq(
  Compile / sourceGenerators += generateParameters.taskValue,
  generateParameters := Def.uncached {
    val root = (ThisBuild / baseDirectory).value
    val dir = (Compile / sourceManaged).value
    targets.map(ParametersGen.generate(_, root, dir))
  },
  coverageExcludedFiles := ".*[/\\\\]src_managed[/\\\\].*"
)

lazy val root = project
  .in(file("."))
  .settings(
    publish / skip := true,
    coverageEnabled := false,
    updateSnapshots := Def.uncached {
      val log = streams.value.log
      SnapshotsGen.update((ThisBuild / baseDirectory).value).foreach(name => log.info(s"updated the snapshot $name"))
    }
  )
  .aggregate(
    recheckJVM,
    recheckJS,
    resyntaxJVM,
    resyntaxJS,
    js,
    cliJVM
  )

/** The projects of Scala Native, which `root` leaves out since linking them takes long. */
lazy val native = project
  .in(file("modules"))
  .settings(
    publish / skip := true,
    coverageEnabled := false
  )
  .aggregate(
    recheckNative,
    resyntaxNative,
    c,
    cliNative
  )

lazy val recheck = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .in(file("modules/recheck"))
  .settings(
    name := "recheck",
    parametersGenerator(ParametersGen.Target.Parameters, ParametersGen.Target.Codec),
    Test / sourceGenerators += generateSnapshots.taskValue,
    generateSnapshots := Def.uncached(
      Seq(SnapshotsGen.generate((ThisBuild / baseDirectory).value, (Test / sourceManaged).value))
    ),
    console / initialCommands := """
      |import scala.concurrent.duration.*
      |import scala.util.{Failure, Random, Success, Try}
      |
      |import io.circe.syntax.*
      |
      |import codes.quine.labs.recheck.*
      |import codes.quine.labs.recheck.automaton.*
      |import codes.quine.labs.recheck.codec.{*, given}
      |import codes.quine.labs.recheck.context.*
      |import codes.quine.labs.recheck.exception.*
      |import codes.quine.labs.recheck.exec.*
      |import codes.quine.labs.recheck.data.*
      |import codes.quine.labs.recheck.diagnostics.*
      |import codes.quine.labs.recheck.fuzz.*
      |import codes.quine.labs.recheck.parameters.*
      |import codes.quine.labs.recheck.verification.*
      |import codes.quine.labs.recheck.vm.*
      |import codes.quine.labs.resyntax.ast.FlagSet
      |import codes.quine.labs.resyntax.charset.*
      |import codes.quine.labs.resyntax.dialect.Dialect
      |import codes.quine.labs.resyntax.dialect.PerlSource
      |import codes.quine.labs.resyntax.ir.*
      |import codes.quine.labs.resyntax.ir.alphabet.*
      |import codes.quine.labs.resyntax.ir.build.IRBuilder
      |import codes.quine.labs.resyntax.parser.Parser
      |
      |def logger: Context.Logger = (message: String) =>
      |  val date = java.time.LocalDateTime.now()
      |  Console.out.println(s"[$date] $message")
      |
      |given ctx: Context = Context(timeout = 10.seconds, logger = Some(logger))
      |
      |def time[A](name: String)(body: => A): A =
      |  val start = System.nanoTime()
      |  try body
      |  finally
      |    println(s"$name: ${(System.nanoTime() - start) / 1e9} s")
      |
      |def parse(source: String, flags: String, dialect: Dialect = Dialect.JavaScript): IRPattern =
      |  time("parse"):
      |    val flagSet = FlagSet.parse(flags, dialect)
      |    val unitMode = Parser.determineUnitMode(source, flagSet, dialect)
      |    val node = Parser.parse(source, flagSet, dialect, unitMode)
      |    IRBuilder.build(node, flagSet, dialect, unitMode)
      |
      |def compile(source: String, flags: String, dialect: Dialect = Dialect.JavaScript): Program =
      |  val ir = parse(source, flags, dialect)
      |  time("compile")(ProgramBuilder.build(ir, false))
      |
      |def run(
      |    source: String,
      |    flags: String,
      |    input: String,
      |    limit: Int = Int.MaxValue,
      |    acceleration: Interpreter.Acceleration = Interpreter.Acceleration.On,
      |    needsLoopAnalysis: Boolean = false,
      |    needsFailedPoints: Boolean = false,
      |    needsCoverage: Boolean = false,
      |    needsHeatmap: Boolean = false,
      |    dialect: Dialect = Dialect.JavaScript
      |)(using ctx: Context): Interpreter.Result =
      |  val ir = parse(source, flags, dialect)
      |  val program = time("compile")(ProgramBuilder.build(ir, false))
      |  val opts = Interpreter.Options(
      |    acceleration = acceleration,
      |    needsLoopAnalysis = needsLoopAnalysis,
      |    needsFailedPoints = needsFailedPoints,
      |    needsCoverage = needsCoverage,
      |    needsHeatmap = needsHeatmap,
      |    limit = limit,
      |    accelerationHitRatio = Parameters.DefaultAccelerationHitRatio
      |  )
      |  time("run")(Interpreter.run(program, ir.unitMode.decode(input), opts))
      |
      |def seed(
      |    source: String,
      |    flags: String,
      |    dialect: Dialect = Dialect.JavaScript,
      |    limit: Int = Parameters.DefaultIncubationLimit,
      |    maxSize: Int = Parameters.DefaultMaxGeneStringSize,
      |    alphabetRepresentative: AlphabetRepresentative = Parameters.DefaultAlphabetRepresentative,
      |    maxInitialGenerationSize: Int = Parameters.DefaultMaxInitialGenerationSize,
      |    maxNFASize: Int = Parameters.DefaultMaxNFASize,
      |    maxSimpleRepeatCount: Int = Parameters.DefaultMaxSimpleRepeatCount
      |)(using ctx: Context): Set[FString] =
      |  val ir = parse(source, flags, dialect)
      |  time("seed")(
      |    StaticSeeder.seed(
      |      ir,
      |      limit = limit,
      |      maxSize = maxSize,
      |      alphabetRepresentative = alphabetRepresentative,
      |      maxInitialGenerationSize = maxInitialGenerationSize,
      |      maxNFASize = maxNFASize,
      |      maxSimpleRepeatCount = maxSimpleRepeatCount
      |    )
      |  )
      |
      |def execute(
      |    source: String,
      |    flags: String,
      |    attack: AttackPattern,
      |    dialect: Dialect = Dialect.JavaScript,
      |    runtimeAttackCommand: Map[String, String] = Parameters.DefaultRuntimeAttackCommand,
      |    runtimeAttackCompileTimeout: Duration = Parameters.DefaultRuntimeAttackCompileTimeout,
      |    runtimeAttackTimeout: Duration = Parameters.DefaultRuntimeAttackTimeout
      |)(using ctx: Context): Option[RuntimeAttack] =
      |  val ir = parse(source, flags, dialect)
      |  time("execute")(
      |    RuntimeAttackExecutor.execute(
      |      source,
      |      flags,
      |      dialect,
      |      ir.unitMode,
      |      attack,
      |      runtimeAttackCommand = runtimeAttackCommand,
      |      runtimeAttackCompileTimeout = runtimeAttackCompileTimeout,
      |      runtimeAttackTimeout = runtimeAttackTimeout
      |    )
      |  )
      |
      |""".stripMargin + ParametersGen.consoleCheck((ThisBuild / baseDirectory).value),
    // Dependencies:
    libraryDependencies += "io.circe" %% "circe-core" % "0.14.17",
    // Settings for test:
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,
    testFrameworks += new TestFramework("munit.Framework")
  )
  .jvmSettings(
    Test / sourceGenerators += generateRuntimeVersions.taskValue,
    generateRuntimeVersions := Def.uncached(
      Seq(RuntimeVersionsGen.generate((ThisBuild / baseDirectory).value, (Test / sourceManaged).value))
    )
  )
  .jsSettings(
    // `coverage` is not supported in Scala.js with Scala 3 yet.
    // See https://github.com/scoverage/sbt-scoverage/issues/629.
    coverageEnabled := false,
    libraryDependencies += ("org.scala-js" %% "scalajs-java-securerandom" % "1.0.0" % Test)
      .cross(CrossVersion.for3Use2_13)
  )
  .nativeSettings(
    coverageEnabled := false,
    // `ReDoSSuite` takes too long in the debug mode.
    Test / nativeConfig ~= (_.withMode(Mode.releaseFast))
  )
  .dependsOn(resyntax)

lazy val recheckJVM = recheck.jvm
lazy val recheckJS = recheck.js
lazy val recheckNative = recheck.native

lazy val resyntax = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .in(file("modules/resyntax"))
  .settings(
    name := "resyntax",
    console / initialCommands := """
      |import codes.quine.labs.resyntax.*
      |import codes.quine.labs.resyntax.ast.*
      |import codes.quine.labs.resyntax.charset.*
      |import codes.quine.labs.resyntax.dialect.*
      |import codes.quine.labs.resyntax.ir.*
      |import codes.quine.labs.resyntax.ir.build.*
      |import codes.quine.labs.resyntax.parser.*
      |""".stripMargin,
    coverageExcludedFiles := ".*[/\\\\]src_managed[/\\\\].*",
    // Generators:
    Compile / sourceGenerators += generateUnicodeData.taskValue,
    generateUnicodeData := Def.uncached(
      UnicodeDataGen.generate((ThisBuild / baseDirectory).value / "project", (Compile / sourceManaged).value)
    ),
    // Settings for test:
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,
    testFrameworks += new TestFramework("munit.Framework")
  )
  .jsSettings(
    coverageEnabled := false,
    libraryDependencies += ("org.scala-js" %% "scalajs-java-securerandom" % "1.0.0" % Test)
      .cross(CrossVersion.for3Use2_13)
  )
  .nativeSettings(
    coverageEnabled := false
  )

lazy val resyntaxJVM = resyntax.jvm
lazy val resyntaxJS = resyntax.js
lazy val resyntaxNative = resyntax.native

lazy val js = project
  .in(file("modules/recheck-js"))
  .enablePlugins(ScalaJSPlugin)
  .settings(
    name := "recheck-js",
    publish / skip := true,
    console / initialCommands := """
      |import codes.quine.labs.recheck.*
      |""".stripMargin,
    // Dependencies:
    libraryDependencies += "io.circe" %% "circe-scalajs" % "0.14.17",
    // Settings for test:
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,
    libraryDependencies += ("org.scala-js" %% "scalajs-java-securerandom" % "1.0.0" % Test)
      .cross(CrossVersion.for3Use2_13),
    testFrameworks += new TestFramework("munit.Framework"),
    // ScalaJS config:
    coverageEnabled := false,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)),
    Test / scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.CommonJSModule)),
    // Output `recheck.js` to a path independent of the Scala version.
    Compile / fullLinkJS / scalaJSLinkerOutputDirectory := (ThisBuild / baseDirectory).value / "target" / "recheck-js-opt"
  )
  .dependsOn(recheckJS)

lazy val c = project
  .in(file("modules/recheck-c"))
  .enablePlugins(ScalaNativePlugin)
  .settings(
    name := "recheck-c",
    publish / skip := true,
    // Generators:
    Compile / sourceGenerators += generateVersion.taskValue,
    generateVersion := Def.uncached(Seq(VersionGen.generate(version.value, (Compile / sourceManaged).value))),
    // Dependencies:
    libraryDependencies += "io.circe" %% "circe-parser" % "0.14.17",
    // Settings for test:
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,
    testFrameworks += new TestFramework("munit.Framework"),
    // Scala Native config:
    coverageEnabled := false,
    nativeConfig ~= (_.withMultithreading(true)),
    Compile / nativeConfig ~= (_.withBuildTarget(BuildTarget.libraryStatic).withMode(Mode.releaseFull)),
    Test / nativeConfig ~= (_.withBuildTarget(BuildTarget.application).withMode(Mode.debug))
  )
  .dependsOn(recheckNative)

lazy val cli = crossProject(JVMPlatform, NativePlatform)
  .in(file("modules/recheck-cli"))
  .settings(
    name := "recheck-cli",
    parametersGenerator(ParametersGen.Target.CLI),
    publish / skip := true,
    Compile / mainClass := Some("codes.quine.labs.recheck.cli.Main"),
    console / initialCommands := """
      |import io.circe.*
      |import io.circe.parser.*
      |import io.circe.syntax.*
      |
      |import codes.quine.labs.recheck.cli.*
      |""".stripMargin,
    // Dependencies:
    libraryDependencies += "com.monovore" %% "decline" % "2.6.2",
    libraryDependencies += "io.circe" %% "circe-core" % "0.14.17",
    libraryDependencies += "io.circe" %% "circe-generic" % "0.14.17",
    libraryDependencies += "io.circe" %% "circe-parser" % "0.14.17",
    // Settings for test:
    libraryDependencies += "org.scalameta" %% "munit" % "1.3.7" % Test,
    testFrameworks += new TestFramework("munit.Framework")
  )
  .jvmSettings(
    assembly / mainClass := (Compile / mainClass).value,
    assembly / assemblyJarName := "recheck.jar",
    // Output `recheck.jar` to a path independent of the Scala version.
    assembly / assemblyOutputPath := (ThisBuild / baseDirectory).value / "target" / (assembly / assemblyJarName).value
  )
  .nativeSettings(
    coverageEnabled := false,
    nativeConfig ~= (_.withMultithreading(true).withBaseName("recheck")),
    Compile / nativeConfig := Def.uncached {
      val config = (Compile / nativeConfig).value.withMode(Mode.releaseFull)
      val zig = (ThisBuild / baseDirectory).value.toPath.resolve("project/zig")
      nativeTarget.fold(config): target =>
        config
          .withClang(zig.resolve("clang"))
          .withClangPP(zig.resolve("clang++"))
          .withCompileOptions(Seq(s"--target=$target"))
          .withLinkingOptions(Seq(s"--target=$target", "-s"))
    },
    // Output `recheck` to a path independent of the Scala version.
    Compile / crossTarget := (ThisBuild / baseDirectory).value / "target" / "recheck-native"
  )
  .dependsOn(recheck)

lazy val cliJVM = cli.jvm
lazy val cliNative = cli.native
