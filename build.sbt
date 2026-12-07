import org.scalajs.linker.interface.ESVersion
import org.scalajs.linker.interface.OutputPatterns
import org.typelevel.sbt.gha.PermissionValue
import org.typelevel.sbt.gha.Permissions

ThisBuild / tlBaseVersion                         := "0.298"
ThisBuild / tlCiReleaseBranches                   := Seq("master")
ThisBuild / githubWorkflowEnv += "MUNIT_FLAKY_OK" -> "true"

ThisBuild / tlCiReleaseBranches += "topic/scala3"

Global / concurrentRestrictions += Tags.limit(Tags.Compile, 1)

ThisBuild / crossScalaVersions := Seq("3.9.0")
ThisBuild / scalacOptions += "-language:implicitConversions" // TODO
// Derivation for wide sums (Configuration.ObservingMode) exceeds the default budget of 32.
ThisBuild / scalacOptions += "-Xmax-inlines:64"

ThisBuild / Test / testOptions += Tests.Argument(TestFrameworks.MUnit, "--log=debug")

// sbt-typelevel still emits `status-success`, which Mergify retires on 2027-02-24.
ThisBuild / mergifySuccessConditions ~= (_.map {
  case org.typelevel.sbt.mergify.MergifyCondition.Custom(c) =>
    org.typelevel.sbt.mergify.MergifyCondition.Custom(
      c.replace("status-success=", "check-success=")
    )
  case other                                                => other
})

lazy val catsVersion                = "2.13.0"
lazy val catsCollctionsVersion      = "0.9.10"
lazy val catsEffectVersion          = "3.7.1"
lazy val catsParseVersion           = "1.1.0"
lazy val catsScalacheckVersion      = "0.5.0"
lazy val catsTimeVersion            = "0.6.0"
lazy val circeVersion               = "0.14.17"
lazy val clueVersion                = "0.63.1"
lazy val circeRefinedVersion        = "0.15.1"
lazy val coulombVersion             = "0.9.1"
lazy val fs2Version                 = "3.16.0"
lazy val fs2DataVersion             = "1.15.0"
lazy val geminiLocalesVersion       = "0.12.3"
lazy val http4sVersion              = "0.23.39"
lazy val http4sDomVersion           = "0.2.12"
lazy val http4sJdkHttpClientVersion = "0.10.0"
lazy val jtsVersion                 = "0.5.0"
lazy val kindProjectorVersion       = "0.13.2"
lazy val kittensVersion             = "3.5.0"
lazy val log4catsVersion            = "2.8.0"
lazy val otel4sVersion              = "1.2.0"
lazy val lucumaRefinedVersion       = "0.1.4"
lazy val monocleVersion             = "3.3.0"
lazy val munitVersion               = "1.3.6"
lazy val munitDisciplineVersion     = "2.0.0"
lazy val munitCatsEffectVersion     = "2.2.1"
lazy val pprintVersion              = "0.9.6"
lazy val refinedVersion             = "0.11.4"
lazy val scalaJavaTimeVersion       = "2.11.0"
lazy val scalajsStubVersion         = "1.1.0"
lazy val scalaXmlVersion            = "2.5.0"
lazy val slf4jVersion               = "2.0.20"
lazy val spireVersion               = "0.18.0"

Global / onChangedBuildSource := ReloadOnSourceChanges

val root = tlCrossRootProject.aggregate(core, testkit, tests, testsWasm, catalog, ags, catalogTestkit, catalogTests, horizons, horizonsTests, itac, itacChannel, benchmarks, benchmarksJS, npm)

lazy val core = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("modules/core"))
  .settings(
    name := "lucuma-core",
    libraryDependencies ++= Seq(
      "org.typelevel"  %%% "cats-parse"            % catsParseVersion,
      "org.typelevel"  %%% "cats-core"             % catsVersion,
      "org.typelevel"  %%% "cats-collections-core" % catsCollctionsVersion,
      "org.typelevel"  %%% "cats-effect"           % catsEffectVersion,
      "org.typelevel"  %%% "log4cats-core"         % log4catsVersion,
      "dev.optics"     %%% "monocle-core"          % monocleVersion,
      "dev.optics"     %%% "monocle-macro"         % monocleVersion,
      "dev.optics"     %%% "monocle-state"         % monocleVersion,
      "edu.gemini"     %%% "lucuma-jts"            % jtsVersion,
      "com.manyangled" %%% "coulomb-core"          % coulombVersion,
      "com.manyangled" %%% "coulomb-units"         % coulombVersion,
      "com.manyangled" %%% "coulomb-refined"       % coulombVersion,
      "org.typelevel"  %%% "spire"                 % spireVersion,
      "org.typelevel"  %%% "spire-extras"          % spireVersion,
      "eu.timepit"     %%% "refined"               % refinedVersion,
      "eu.timepit"     %%% "refined-cats"          % refinedVersion,
      "org.typelevel"  %%% "cats-time"             % catsTimeVersion,
      "org.typelevel"  %%% "kittens"               % kittensVersion,
      "io.circe"       %%% "circe-core"            % circeVersion,
      "io.circe"       %%% "circe-refined"         % circeRefinedVersion
    )
  )
  .jvmConfigure(_.enablePlugins(AutomateHeaderPlugin))
  .jvmSettings(
    libraryDependencies ++= Seq(
      "edu.gemini"   %% "lucuma-jts-awt" % jtsVersion,
      "org.scala-js" %% "scalajs-stubs"  % scalajsStubVersion
    )
  )
  .jsSettings(
    libraryDependencies ++= Seq(
      "io.github.cquiroz" %%% "scala-java-time" % scalaJavaTimeVersion,
      "edu.gemini"        %%% "gemini-locales"  % geminiLocalesVersion
    )
  )

lazy val testkit = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/testkit"))
  .dependsOn(core)
  .settings(
    name := "lucuma-core-testkit",
    libraryDependencies ++= Seq(
      "org.typelevel"     %%% "cats-testkit"       % catsVersion,
      "dev.optics"        %%% "monocle-law"        % monocleVersion,
      "org.typelevel"     %%% "spire-laws"         % spireVersion,
      "eu.timepit"        %%% "refined-scalacheck" % refinedVersion,
      "io.circe"          %%% "circe-testing"      % circeVersion,
      "com.manyangled"    %%% "coulomb-testkit"    % coulombVersion,
      "io.chrisdavenport" %%% "cats-scalacheck"    % catsScalacheckVersion,
      "org.scalameta"     %%% "munit"              % munitVersion,
    )
  )
  .jvmConfigure(_.enablePlugins(AutomateHeaderPlugin))

lazy val tests = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("modules/tests"))
  .enablePlugins(NoPublishPlugin)
  .dependsOn(testkit, ags)
  .settings(
    name := "lucuma-core-tests",
    libraryDependencies ++= Seq(
      "org.scalameta" %%% "munit"             % munitVersion % Test,
      "org.typelevel" %%% "discipline-munit"  % munitDisciplineVersion % Test,
      "org.typelevel" %%% "munit-cats-effect" % munitCatsEffectVersion % Test
    )
  )
  .jvmConfigure(_.enablePlugins(AutomateHeaderPlugin))
  .jvmSettings(
    resolvers += "Gemini Repository".at(
      "https://github.com/gemini-hlsw/maven-repo/raw/master/releases"
    ),
    run / fork := true,
    libraryDependencies ++= Seq(
      ("edu.gemini.ocs" %% "edu-gemini-util-skycalc"     % "2020001.1.7" % Test)
        .cross(CrossVersion.for3Use2_13)
        .exclude("org.scala-lang.modules", "scala-xml_2.13"),
      "com.47deg"       %% "scalacheck-toolbox-datetime" % "0.7.0"       % Test
    )
  )

// The wasm kernel suites import the npm package from <repo>/node_modules, so they live apart
// and only this module needs `npm ci`.
lazy val testsWasm = project
  .in(file("modules/tests-wasm"))
  .enablePlugins(ScalaJSPlugin, NoPublishPlugin, AutomateHeaderPlugin)
  .dependsOn(tests.js % "test->test")
  .settings(
    name := "lucuma-core-tests-wasm",
    libraryDependencies ++= Seq(
      "org.scalameta" %%% "munit"             % munitVersion           % Test,
      "org.typelevel" %%% "discipline-munit"  % munitDisciplineVersion % Test,
      "org.typelevel" %%% "munit-cats-effect" % munitCatsEffectVersion % Test
    ),
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)
      .withOutputPatterns(OutputPatterns.fromJSFile("%s.mjs")))
  )

lazy val catalog = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("modules/catalog"))
  .dependsOn(core)
  .settings(
    name := "lucuma-catalog",
    libraryDependencies ++= Seq(
      "co.fs2"        %%% "fs2-core"             % fs2Version,
      "org.gnieh"     %%% "fs2-data-xml"         % fs2DataVersion,
      "org.gnieh"     %%% "fs2-data-csv"         % fs2DataVersion,
      "org.gnieh"     %%% "fs2-data-csv-generic" % fs2DataVersion,
      "edu.gemini"    %%% "lucuma-refined"       % lucumaRefinedVersion,
      "org.typelevel" %%% "cats-core"            % catsVersion,
      "dev.optics"    %%% "monocle-core"         % monocleVersion,
      "dev.optics"    %%% "monocle-state"        % monocleVersion,
      "eu.timepit"    %%% "refined"              % refinedVersion,
      "eu.timepit"    %%% "refined-cats"         % refinedVersion,
      "org.http4s"    %%% "http4s-core"          % http4sVersion,
      "org.http4s"    %%% "http4s-client"        % http4sVersion,
      "io.circe"      %%% "circe-core"           % circeVersion,
      "io.circe"      %%% "circe-parser"         % circeVersion,
      "org.typelevel" %%% "cats-parse"           % catsParseVersion,
      "org.typelevel" %%% "kittens"              % kittensVersion,
      "edu.gemini"    %%% "clue-core"            % clueVersion,
      "edu.gemini"    %%% "clue-http4s"          % clueVersion,
      "org.typelevel" %%% "log4cats-core"        % log4catsVersion,
      "org.typelevel" %%% "otel4s-core"          % otel4sVersion
    )
  )
  .jvmSettings(
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-io" % fs2Version
    )
  )
  .jsConfigure(_.enablePlugins(BundleMonPlugin))

lazy val horizons = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/horizons"))
  .dependsOn(core)
  .settings(
    name := "lucuma-horizons",
    libraryDependencies ++= Seq(
      "org.http4s"    %%% "http4s-core"   % http4sVersion,
      "org.http4s"    %%% "http4s-client" % http4sVersion,
    )
  )
  .jsConfigure(_.enablePlugins(BundleMonPlugin))

lazy val horizonsTests = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("modules/horizons-tests"))
  .enablePlugins(NoPublishPlugin)
  .dependsOn(horizons, testkit)
  .settings(
    name := "lucuma-horizons-tests",
    libraryDependencies ++= Seq(
      "org.typelevel" %%% "munit-cats-effect"   % munitCatsEffectVersion % Test,
    )
  )
  .jvmSettings(
    libraryDependencies ++= Seq(
      "org.http4s"    %% "http4s-ember-client" % http4sVersion % Test,
      "org.slf4j"     %  "slf4j-simple"        % slf4jVersion  % Test,
    )
  )
  .jsSettings(
    scalacOptions ~= (_.filterNot(Set("-Wdead-code"))),
    libraryDependencies ++= Seq(
      "org.http4s" %%% "http4s-dom" % http4sDomVersion % Test,
    ),
  )
  .jsConfigure(_.enablePlugins(BundleMonPlugin))

lazy val itac = project
  .in(file("modules/itac"))
  .dependsOn(core.jvm)
  .settings(
    name := "lucuma-itac",
    libraryDependencies ++= Seq(
      "org.typelevel"          %% "cats-parse"             % catsParseVersion,
      "org.typelevel"          %% "log4cats-slf4j"         % log4catsVersion,
      "org.slf4j"              %  "slf4j-simple"           % slf4jVersion,
      "com.monovore"           %% "decline-effect"         % "2.6.2",
      "com.monovore"           %% "decline"                % "2.6.2",
      "io.circe"               %% "circe-yaml"             % "0.16.1",
      "io.circe"               %% "circe-generic"          % "0.14.17",
      "org.apache.poi"         %  "poi"                    % "4.1.2",
      "org.typelevel"          %% "munit-cats-effect"      % munitCatsEffectVersion % Test,
      "org.scala-lang.modules" %% "scala-xml"              % scalaXmlVersion,
      "org.typelevel"          %% "cats-mtl"               % "1.7.0",
      "edu.gemini"             %% "clue-core"              % clueVersion,
      "edu.gemini"             %% "clue-http4s"            % clueVersion,
      "org.http4s"             %% "http4s-jdk-http-client" % http4sJdkHttpClientVersion,
    ),
    Compile / sourceGenerators += Def.task {
      val outDir = (Compile / sourceManaged).value / "scala" / "itac"
      val outFile = new File(outDir, "BuildInfo.scala")
      outDir.mkdirs
      val v = version.value
      val t = System.currentTimeMillis
      IO.write(outFile,
        s"""|package itac
            |
            |/** Auto-generated build information. */
            |object BuildInfo {
            |  /** Current version of ITAC ($v). */
            |  val version = "$v"
            |  /** Build date (${new java.util.Date(t)}). */
            |  val date    = new java.util.Date(${t}L)
            |}
            |""".stripMargin)
      Seq(outFile)
    }.taskValue
  )

/** This creates and publishes the app descriptor for itac so it can be fetched by Coursier. */
lazy val itacChannel = project
  .in(file("modules/itac-channel"))
  .settings(
    name := "lucuma-itac-channel",

    // Create the app manifest such that it includes the version string.
    Compile / resourceGenerators += Def.task {
      val outDir = resourceManaged.value
      val outFile = new File(outDir, "itac2.json")
      outDir.mkdirs
      val v = version.value
      IO.write(outFile,
        s"""|{
            |  "repositories": [
            |    "central",
            |    "sonatype:public",
            |    "ivy2Local"
            |  ],
            |  "dependencies": [
            |    "edu.gemini:lucuma-itac_3:${version.value}"
            |  ],
            |  "javaOptions": [
            |    "-Djava.awt.headless=true"
            |  ],
            |  "mainClass": "itac.Main"
            |}
            |""".stripMargin)
      Seq(outFile)
    }.taskValue,

    // Don't add _2.12 to the artifact name, and also don't add a dependency to the Scala lib.
    crossPaths := false,
    autoScalaLibrary := false

  )

lazy val ags = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/ags"))
  .settings(
    name := "lucuma-ags",
    libraryDependencies ++= Seq(
      "edu.gemini"    %%% "lucuma-refined" % lucumaRefinedVersion,
      "org.typelevel" %%% "cats-core"      % catsVersion,
      "org.typelevel" %%% "otel4s-core"    % otel4sVersion
    )
  )
  .jsConfigure(_.enablePlugins(BundleMonPlugin))
  .dependsOn(catalog)

lazy val catalogTestkit = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("modules/catalog-testkit"))
  .dependsOn(catalog, testkit, ags)
  .settings(
    name := "lucuma-catalog-testkit",
    libraryDependencies ++= Seq(
      "org.typelevel"          %%% "cats-testkit"        % catsVersion,
      "eu.timepit"             %%% "refined-scalacheck"  % refinedVersion,
      "org.scala-lang.modules" %%% "scala-xml"           % scalaXmlVersion,
      "io.chrisdavenport"      %%% "cats-scalacheck"     % catsScalacheckVersion
    )
  )

lazy val catalogTests = crossProject(JVMPlatform, JSPlatform)
  .crossType(CrossType.Full)
  .in(file("modules/catalog-tests"))
  .enablePlugins(NoPublishPlugin)
  .dependsOn(catalog, catalogTestkit, ags)
  .settings(
    name := "lucuma-catalog-tests",
    libraryDependencies ++= Seq(
      "org.typelevel"          %%% "cats-effect"         % catsEffectVersion      % Test,
      "org.typelevel"          %%% "cats-effect-testkit" % catsEffectVersion      % Test,
      "org.scalameta"          %%% "munit"               % munitVersion           % Test,
      "org.typelevel"          %%% "discipline-munit"    % munitDisciplineVersion % Test,
      "org.typelevel"          %%% "munit-cats-effect"   % munitCatsEffectVersion % Test,
      "org.scala-lang.modules" %%% "scala-xml"           % scalaXmlVersion        % Test,
      "org.http4s"             %%% "http4s-core"         % http4sVersion,
      "com.lihaoyi"            %%% "pprint"              % pprintVersion,
      "org.typelevel"          %%% "cats-time"           % catsTimeVersion
    )
  )
  .jsSettings(
    scalacOptions ~= (_.filterNot(Set("-Wdead-code"))),
    libraryDependencies ++= Seq(
      "org.http4s" %%% "http4s-dom" % http4sDomVersion
    ),
  )
  .jvmSettings(
    libraryDependencies ++= Seq(
      "co.fs2"        %% "fs2-io"                 % fs2Version,
      "org.http4s"    %% "http4s-jdk-http-client" % http4sJdkHttpClientVersion,
      "org.typelevel" %% "log4cats-slf4j"         % log4catsVersion,
      "org.slf4j"     %  "slf4j-simple"           % slf4jVersion
    )
  )


// Workloads shared by the JMH and the Scala.js AGS benchmarks
lazy val benchmarksShared =
  Def.setting((ThisBuild / baseDirectory).value / "modules" / "benchmarks-shared" / "src" / "main" / "scala")

lazy val benchmarks = project
  .in(file("modules/benchmarks"))
  .dependsOn(core.jvm, ags.jvm)
  .enablePlugins(NoPublishPlugin, AutomateHeaderPlugin, JmhPlugin)
  .settings(
    name := "lucuma-benchmarks",
    Compile / unmanagedSourceDirectories += benchmarksShared.value
  )

lazy val benchmarksJS = project
  .in(file("modules/benchmarks-js"))
  .dependsOn(ags.js)
  .enablePlugins(ScalaJSPlugin, NoPublishPlugin, AutomateHeaderPlugin)
  .settings(
    name                            := "lucuma-benchmarks-js",
    Compile / unmanagedSourceDirectories += benchmarksShared.value,
    scalaJSUseMainModuleInitializer := true,
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)
      .withESFeatures(_.withESVersion(ESVersion.ES2022)))
  )

// for publishing to npm
lazy val npmPackage = taskKey[File]("Prepare the npm package")
lazy val npmPublish = taskKey[Unit]("Run npm publish")
lazy val npm        = project
  .in(file("modules/npm"))
  .dependsOn(core.js)
  .enablePlugins(ScalaJSPlugin, NoPublishPlugin, BundleMonPlugin)
  .settings(
    scalaJSLinkerConfig ~= (_.withModuleKind(ModuleKind.ESModule)
      .withESFeatures(_.withESVersion(ESVersion.ES2021).withAvoidLetsAndConsts(false))),
    npmPackage := {
      val _      = (Compile / fullLinkJS).value
      val outDir = (Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value
      IO.write(
        outDir / "package.json",
        s"""|{
            |  "name": "@gemini-hlsw/lucuma-core",
            |  "version": "${version.value}",
            |  "license": "${licenses.value.head._1}",
            |  "main": "main.js",
            |  "types": "main.d.ts",
            |  "type": "module",
            |  "repository": {
            |    "type": "git",
            |    "url": "git+https://github.com/gemini-hlsw/lucuma-core.git"
            |  }
            |}
            |""".stripMargin
      )
      IO.copyDirectory((Compile / sourceDirectory).value / "typescript", outDir)
      streams.value.log.info(s"Created NPM project in ${outDir}")
      outDir
    },
    npmPublish := {
      import scala.sys.process._
      val outDir = npmPackage.value
      Process(List("npm", "publish"), outDir).!!
      streams.value.log.info(s"Published NPM package from ${outDir}")
    },
    libraryDependencies ++= Seq(
      "org.scalameta" %%% "munit" % munitVersion % Test
    )
  )

// JS tests need Node and the npm packages from the root package.json (wasm geometry kernel)
ThisBuild / githubWorkflowBuildPreamble ++= Seq(
  WorkflowStep.Use(
    UseRef.Public("actions", "setup-node", "v6"),
    name = Some("Setup Node"),
    params = Map("node-version" -> "26", "cache" -> "npm"),
    cond = Some("matrix.project == 'rootJS'")
  ),
  WorkflowStep.Run(List("npm ci"), name = Some("npm ci"), cond = Some("matrix.project == 'rootJS'"))
)

ThisBuild / githubWorkflowPublishPreamble +=
  WorkflowStep.Use(
    UseRef.Public("actions", "setup-node", "v6"),
    Map(
      "node-version" -> "24",
      "registry-url" -> "https://registry.npmjs.org"
    )
  )

ThisBuild / githubWorkflowPublish ++= Seq(
  WorkflowStep.Sbt(
    List("npm/npmPublish"),
    name = Some("NPM Publish"),
    cond = Some("startsWith(github.ref, 'refs/tags/v')")
  )
)

// id-token: write is needed for npm trusted publishing.
// contents: write (from defaultPermissive) is needed for dependency submission.
ThisBuild / githubWorkflowPermissions := Some(
  Permissions.Specify.defaultPermissive
    .withIdToken(PermissionValue.Write)
)
