import com.typesafe.tools.mima.core.*
import org.scalajs.linker.interface.ModuleSplitStyle
import sbtcrossproject.CrossPlugin.autoImport.{ crossProject, CrossType }
import sbt.*
import Keys.*

val scala212 = "2.12.21"
val scala213 = "2.13.18"
val scala3   = "3.9.0"
val allScala = Seq(scala212, scala213, scala3)

val akkaVersion               = "2.6.20"
val akkaHttpVersion           = "10.2.10"
val catsEffect3Version        = "3.7.1"
val catsMtlVersion            = "1.5.0"
val circeVersion              = "0.14.17"
val fs2Version                = "3.16.0"
val http4sVersion             = "0.23.39"
val javaTimeVersion           = "2.11.0"
val jsoniterVersion           = "2.45.0"
val laminextVersion           = "0.17.0"
val magnoliaScala2Version     = "1.1.14"
val magnoliaScala3Version     = "1.4.0"
val pekkoHttpVersion          = "1.5.0"
val playVersion               = "3.0.12"
val playJsonVersion           = "3.0.6"
val scalafmtVersion           = "3.11.5"
val sttpVersion               = "4.2.0"
val tapirVersion              = "1.14.5"
val zioVersion                = "2.1.28"
val zioInteropCats2Version    = "22.0.0.0"
val zioInteropCats3Version    = "23.1.0.15"
val zioInteropReactiveVersion = "2.0.2"
val zioConfigVersion          = "4.1.3"
val zqueryVersion             = "0.7.9"
val zioJsonVersion            = "1.1.3"
val zioHttpVersion            = "3.12.1"
val zioOpenTelemetryVersion   = "3.2.0"
val zioMetricsVersion         = "2.6.0"

Global / onChangedBuildSource := ReloadOnSourceChanges

inThisBuild(
  List(
    scalaVersion             := scala213,
    crossScalaVersions       := allScala,
    organization             := "com.github.ghostdogpr",
    homepage                 := Some(url("https://github.com/ghostdogpr/caliban")),
    licenses                 := List(License.Apache2),
    Test / parallelExecution := false,
    scmInfo                  := Some(
      ScmInfo(
        url("https://github.com/ghostdogpr/caliban/"),
        "scm:git:git@github.com:ghostdogpr/caliban.git"
      )
    ),
    developers               := List(
      Developer(
        "ghostdogpr",
        "Pierre Ricadat",
        "ghostdogpr@gmail.com",
        url("https://github.com/ghostdogpr")
      )
    ),
    versionScheme            := Some("pvp"),
    ConsoleHelper.welcomeMessage(scala212, scala213, scala3),
    resolvers += Resolver.sonatypeCentralSnapshots
  )
)

name := "caliban"
addCommandAlias("fmt", "all scalafmtSbt scalafmt test:scalafmt")
addCommandAlias(
  "check",
  "all scalafmtSbtCheck scalafmtCheck test:scalafmtCheck"
)

def assemblyAppSettings(jar: String, main: String) = Def.settings(
  assembly / assemblyJarName       := jar,
  assembly / mainClass             := Some(main),
  assembly / assemblyOutputPath    := {
    (assembly / baseDirectory).value / "target" / (assembly / assemblyJarName).value
  },
  assembly / test                  := {},
  assembly / assemblyMergeStrategy := {
    case x if Assembly.isConfigFile(x)                                                            => MergeStrategy.concat
    case PathList("META-INF", "MANIFEST.MF")                                                      => MergeStrategy.discard
    case PathList("META-INF", x) if x.endsWith(".SF") || x.endsWith(".DSA") || x.endsWith(".RSA") =>
      MergeStrategy.discard
    case _                                                                                        => MergeStrategy.first
  }
)

lazy val scala213OnlySettings = Def.settings(
  skip               := (scalaVersion.value != scala213),
  ideSkipProject     := (scalaVersion.value != scala213),
  crossScalaVersions := Seq(scala213)
)

lazy val allProjects: Seq[ProjectReference] =
  List(
    macrosJVM,
    macrosNative,
    coreJVM,
    coreNative,
    http4s,
    akkaHttp,
    pekkoHttp,
    play,
    quickAdapter,
    catsInterop,
    monixInterop,
    tapirInterop,
    clientJVM,
    clientJS,
    clientNative,
    clientLaminext,
    tools,
    codegen,
    stitching,
    codegenSbt,
    federation,
    gateway,
    gatewayTracing,
    gatewayExamples,
    gatewayAudit,
    gatewayBenchmark,
    reporting,
    tracing,
    apolloCompatibility
  )

lazy val root = project
  .in(file("."))
  .enablePlugins(ScalaJSPlugin)
  .settings(publish / skip := true)
  .settings(crossScalaVersions := Nil)
  .aggregate(allProjects *)

lazy val rootJVM212 = project
  .in(file("target/rootJVM212"))
  .settings(
    crossScalaVersions := Nil,
    publish / skip     := true,
    ideSkipProject     := true
  )
  .aggregate({
    val excluded: Set[ProjectReference] =
      Set(
        clientJS,
        clientNative,
        clientLaminext,
        macrosNative,
        coreNative,
        play,
        apolloCompatibility,
        gatewayAudit,
        gatewayBenchmark
      )
    allProjects.filterNot(excluded.contains)
  } *)

lazy val rootJVM213 = project
  .in(file("target/rootJVM213"))
  .settings(
    crossScalaVersions := Nil,
    publish / skip     := true,
    ideSkipProject     := true
  )
  .aggregate({
    val excluded: Set[ProjectReference] =
      Set(clientJS, clientNative, clientLaminext, macrosNative, coreNative, codegenSbt)
    allProjects.filterNot(excluded.contains)
  } *)

lazy val rootJVM3 = project
  .in(file("target/rootJVM3"))
  .settings(
    crossScalaVersions := Nil,
    publish / skip     := true,
    ideSkipProject     := true
  )
  .aggregate({
    val excluded: Set[ProjectReference] =
      Set(
        clientJS,
        clientNative,
        clientLaminext,
        macrosNative,
        coreNative,
        codegenSbt,
        akkaHttp,
        gatewayAudit,
        gatewayBenchmark
      )
    allProjects.filterNot(excluded.contains)
  } *)

lazy val rootNative213 = project
  .in(file("target/rootNative213"))
  .settings(
    crossScalaVersions := Nil,
    publish / skip     := true,
    ideSkipProject     := true
  )
  .aggregate(macrosNative, coreNative)

lazy val rootNative3 = project
  .in(file("target/rootNative3"))
  .settings(
    crossScalaVersions := Nil,
    publish / skip     := true,
    ideSkipProject     := true
  )
  .aggregate(macrosNative, coreNative)

lazy val macros       = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("macros"))
  .settings(name := "caliban-macros")
  .settings(commonSettings)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= {
      if (scalaVersion.value == scala3) {
        Seq(
          "com.softwaremill.magnolia1_3" %%% "magnolia" % magnoliaScala3Version
        )
      } else {
        Seq(
          "com.softwaremill.magnolia1_2" %%% "magnolia"      % magnoliaScala2Version,
          "org.scala-lang"                 % "scala-reflect" % scalaVersion.value
        )
      }
    }
  )
lazy val macrosJVM    = macros.jvm.settings(enableMimaSettingsJVM)
lazy val macrosNative = macros.native
  .settings(
    scalaVersion       := scala213,
    crossScalaVersions := Seq(scala213, scala3),
    ideSkipProject     := (scalaVersion.value == scala212),
    bspEnabled         := false
  )

lazy val core       = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("core"))
  .settings(name := "caliban")
  .settings(commonSettings)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++=
      Seq(
        "com.lihaoyi"                           %%% "fastparse"               % "3.1.1",
        "org.scala-lang.modules"                %%% "scala-collection-compat" % "2.14.0",
        "dev.zio"                               %%% "zio"                     % zioVersion,
        "dev.zio"                               %%% "zio-streams"             % zioVersion,
        "dev.zio"                               %%% "zio-query"               % zqueryVersion,
        "dev.zio"                               %%% "zio-test"                % zioVersion      % Test,
        "dev.zio"                               %%% "zio-test-sbt"            % zioVersion      % Test,
        "dev.zio"                               %%% "zio-json"                % zioJsonVersion  % Optional,
        "com.softwaremill.sttp.tapir"           %%% "tapir-core"              % tapirVersion    % Optional,
        "io.circe"                              %%% "circe-core"              % circeVersion    % Optional,
        "com.github.plokhotnyuk.jsoniter-scala" %%% "jsoniter-scala-core"     % jsoniterVersion,
        "com.github.plokhotnyuk.jsoniter-scala" %%% "jsoniter-scala-macros"   % jsoniterVersion % Provided
      )
  )
  .dependsOn(macros)
lazy val coreJVM    = core.jvm
  .settings(enableMimaSettingsJVM)
  .settings(
    Test / fork := true,
    run / fork  := true,
    libraryDependencies ++= Seq(
      "org.playframework" %% "play-json"     % playJsonVersion % Optional,
      "org.apache.commons" % "commons-lang3" % "3.22.0"        % Test
    )
  )
lazy val coreNative = core.native
  .settings(
    scalaVersion       := scala213,
    crossScalaVersions := Seq(scala213, scala3),
    ideSkipProject     := (scalaVersion.value == scala212),
    bspEnabled         := false,
    Test / fork        := false,
    Test / nativeConfig ~= (_.withEmbedResources(true)),
    libraryDependencies ++= Seq(
      "io.github.cquiroz" %%% "scala-java-time"     % javaTimeVersion,
      "com.github.lolgab" %%% "scala-native-crypto" % "0.3.0"
    )
  )

lazy val tools = project
  .in(file("tools"))
  .enablePlugins(BuildInfoPlugin)
  .settings(name := "caliban-tools")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.client4" %% "zio"          % sttpVersion,
      "dev.zio"                       %% "zio-test"     % zioVersion % Test,
      "dev.zio"                       %% "zio-test-sbt" % zioVersion % Test
    )
  )
  .dependsOn(coreJVM, clientJVM, quickAdapter % Test)

lazy val codegen = project
  .in(file("codegen"))
  .enablePlugins(BuildInfoPlugin)
  .settings(name := "caliban-codegen")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    buildInfoKeys    := Seq[BuildInfoKey](
      "scalaPartialVersion" -> CrossVersion.partialVersion(scalaVersion.value),
      "scalafmtVersion"     -> scalafmtVersion
    ),
    buildInfoPackage := "caliban.codegen",
    buildInfoObject  := "BuildInfo"
  )
  .settings(
    libraryDependencies ++= Seq(
      "org.scalameta"   % "scalafmt-interfaces" % scalafmtVersion,
      "io.get-coursier" % "interface"           % "1.0.31",
      "dev.zio"        %% "zio-test"            % zioVersion % Test,
      "dev.zio"        %% "zio-test-sbt"        % zioVersion % Test
    ),
    Test / publishArtifact := true,

    // Include test artifact for publishLocal
    publishLocalConfiguration := {
      val config        = publishLocalConfiguration.value
      val testArtifacts = (Test / packagedArtifacts).value
      config.withArtifacts(config.artifacts ++ testArtifacts).withOverwrite(true)
    },
    // Exclude test artifact from publish
    publishConfiguration      := {
      val config = publishConfiguration.value
      config
        .withArtifacts(config.artifacts.filterNot { case (artifact, _) =>
          artifact.configurations.exists(_.name == "test")
        })
        .withOverwrite(true)
    }
  )
  .dependsOn(tools)

lazy val stitching = project
  .in(file("stitching"))
  .enablePlugins(BuildInfoPlugin)
  .settings(name := "caliban-stitching")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .settings(
    libraryDependencies ++= Seq(
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % jsoniterVersion % Provided,
      "dev.zio"                               %% "zio-test"              % zioVersion      % Test,
      "dev.zio"                               %% "zio-test-sbt"          % zioVersion      % Test
    ),
    // Scaladoc re-expands the jsoniter macro in CacheInvalidator and can crash, so skip it on all versions
    Compile / doc / sources := Nil
  )
  .disablePlugins(AssemblyPlugin)
  .dependsOn(tools)

lazy val tracing = project
  .in(file("tracing"))
  .enablePlugins(BuildInfoPlugin)
  .settings(name := "caliban-tracing")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    buildInfoPackage := "caliban.tracing",
    buildInfoObject  := "BuildInfo"
  )
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio"         %% "zio-opentelemetry"         % zioOpenTelemetryVersion,
      "dev.zio"         %% "zio-test"                  % zioVersion % Test,
      "dev.zio"         %% "zio-test-sbt"              % zioVersion % Test,
      "io.opentelemetry" % "opentelemetry-sdk-testing" % "1.69.1"   % Test
    )
  )
  .dependsOn(coreJVM % "compile->compile;test->test")

lazy val codegenSbt = project
  .in(file("codegen-sbt"))
  .settings(name := "caliban-codegen-sbt")
  .settings(commonSettings)
  .enablePlugins(BuildInfoPlugin)
  .disablePlugins(AssemblyPlugin)
  .settings(
    skip             := !crossScalaVersions.value.contains(scalaVersion.value),
    ideSkipProject   := !crossScalaVersions.value.contains(scalaVersion.value),
    buildInfoKeys    := Seq[BuildInfoKey](version),
    buildInfoPackage := "caliban.codegen.sbt",
    buildInfoObject  := "BuildInfo"
  )
  .settings(
    sbtPlugin                     := true,
    crossScalaVersions            := Seq(scala212, scala3),
    pluginCrossBuild / sbtVersion := (scalaBinaryVersion.value match {
      case "2.12" => sbtVersion.value
      case _      => "2.1.0"
    }),
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-config"          % zioConfigVersion,
      "dev.zio" %% "zio-config-magnolia" % zioConfigVersion,
      "dev.zio" %% "zio-test-sbt"        % zioVersion % Test
    )
  )
  .enablePlugins(SbtPlugin)
  .settings(
    scriptedLaunchOpts        := {
      scriptedLaunchOpts.value ++
        Seq(
          "-Xmx1024M",
          "-Xss4M",
          "-Dplugin.version=" + version.value,
          "-Dzio.test.version=" + ScriptedDependency.Version.zioTest,
          "-Dsttp.version=" + ScriptedDependency.Version.sttp,
          s"-Dproject.dir=${baseDirectory.value.getAbsolutePath}"
        )
    },
    scriptedBufferLog         := false,
    scriptedBatchExecution    := true,
    scriptedParallelInstances := 2,
    scriptedDependencies      := scriptedDependencies
      .dependsOn(
        macrosJVM / publishLocal,
        coreJVM / publishLocal,
        clientJVM / publishLocal,
        tools / publishLocal,
        codegen / publishLocal,
        publishLocal
      )
      .value
  )
  .dependsOn(codegen % "compile->compile;test->test")

lazy val catsInterop = project
  .in(file("interop/cats"))
  .settings(name := "caliban-cats")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= {
      if (scalaVersion.value == scala3) Seq()
      else Seq(compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full)))
    } ++ Seq(
      "org.typelevel" %% "cats-effect"      % catsEffect3Version,
      "co.fs2"        %% "fs2-core"         % fs2Version,
      "dev.zio"       %% "zio-interop-cats" % zioInteropCats3Version,
      "dev.zio"       %% "zio-test"         % zioVersion % Test,
      "dev.zio"       %% "zio-test-sbt"     % zioVersion % Test
    )
  )
  .dependsOn(coreJVM)

lazy val monixInterop = project
  .in(file("interop/monix"))
  .settings(name := "caliban-monix")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio"  %% "zio-interop-reactivestreams" % zioInteropReactiveVersion,
      "dev.zio"  %% "zio-interop-cats"            % zioInteropCats2Version,
      "io.monix" %% "monix"                       % "3.4.1"
    )
  )
  .dependsOn(coreJVM)

lazy val tapirInterop = project
  .in(file("interop/tapir"))
  .settings(name := "caliban-tapir")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= {
      if (scalaVersion.value == scala3) Seq()
      else Seq(compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full)))
    } ++
      Seq(
        "com.softwaremill.sttp.tapir"           %% "tapir-core"            % tapirVersion,
        "com.softwaremill.sttp.tapir"           %% "tapir-zio"             % tapirVersion,
        "com.softwaremill.sttp.tapir"           %% "tapir-jsoniter-scala"  % tapirVersion,
        "com.softwaremill.sttp.tapir"           %% "tapir-sttp-client4"    % tapirVersion    % Test,
        "com.softwaremill.sttp.client4"         %% "zio"                   % sttpVersion     % Test,
        "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros" % jsoniterVersion % Test,
        "dev.zio"                               %% "zio-test"              % zioVersion      % Test,
        "dev.zio"                               %% "zio-test-sbt"          % zioVersion      % Test
      )
  )
  .dependsOn(coreJVM)

lazy val http4s = project
  .in(file("adapters/http4s"))
  .settings(name := "caliban-http4s")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= {
      if (scalaVersion.value == scala3) Seq()
      else Seq(compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full)))
    } ++
      Seq(
        "dev.zio"                     %% "zio-interop-cats"        % zioInteropCats3Version,
        "org.typelevel"               %% "cats-effect"             % catsEffect3Version,
        "com.softwaremill.sttp.tapir" %% "tapir-http4s-server-zio" % tapirVersion,
        "org.http4s"                  %% "http4s-ember-server"     % http4sVersion % Test,
        "dev.zio"                     %% "zio-test"                % zioVersion    % Test,
        "dev.zio"                     %% "zio-test-sbt"            % zioVersion    % Test
      )
  )
  .dependsOn(coreJVM % "compile->compile;test->test", tapirInterop % "compile->compile;test->test", catsInterop)

lazy val quickAdapter = project
  .in(file("adapters/quick"))
  .settings(name := "caliban-quick")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-http" % zioHttpVersion
    )
  )
  .dependsOn(coreJVM, tapirInterop % "test->test")

lazy val akkaHttp = project
  .in(file("adapters/akka-http"))
  .settings(name := "caliban-akka-http")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    skip           := (scalaVersion.value == scala3),
    ideSkipProject := (scalaVersion.value == scala3),
    crossScalaVersions -= scala3,
    libraryDependencies ++= Seq(
      "com.typesafe.akka"           %% "akka-http"                  % akkaHttpVersion,
      "com.typesafe.akka"           %% "akka-serialization-jackson" % akkaVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-akka-http-server"     % tapirVersion,
      compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full))
    )
  )
  .dependsOn(coreJVM, tapirInterop % "compile->compile;test->test")

lazy val pekkoHttp = project
  .in(file("adapters/pekko-http"))
  .settings(name := "caliban-pekko-http")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= {
      if (scalaVersion.value == scala3) Seq()
      else Seq(compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full)))
    } ++ Seq(
      "org.apache.pekko"            %% "pekko-http"              % pekkoHttpVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-pekko-http-server" % tapirVersion
    )
  )
  .dependsOn(coreJVM, tapirInterop % "compile->compile;test->test")

lazy val play = project
  .in(file("adapters/play"))
  .settings(name := "caliban-play")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    skip           := (scalaVersion.value == scala212),
    ideSkipProject := (scalaVersion.value == scala212),
    crossScalaVersions -= scala212,
    libraryDependencies ++= {
      if (scalaVersion.value == scala3) Seq()
      else Seq(compilerPlugin(("org.typelevel" %% "kind-projector" % "0.13.4").cross(CrossVersion.full)))
    },
    libraryDependencies ++= Seq(
      "org.playframework"           %% "play"                   % playVersion,
      "com.softwaremill.sttp.tapir" %% "tapir-play-server"      % tapirVersion,
      "dev.zio"                     %% "zio-test"               % zioVersion  % Test,
      "dev.zio"                     %% "zio-test-sbt"           % zioVersion  % Test,
      "org.playframework"           %% "play-pekko-http-server" % playVersion % Test
    )
  )
  .dependsOn(coreJVM, tapirInterop % "compile->compile;test->test")

lazy val client    = crossProject(JSPlatform, JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("client"))
  .settings(name := "caliban-client")
  .settings(commonSettings)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.client4"         %%% "core"                  % sttpVersion,
      "com.softwaremill.sttp.client4"         %%% "jsoniter"              % sttpVersion,
      "com.github.plokhotnyuk.jsoniter-scala" %%% "jsoniter-scala-core"   % jsoniterVersion,
      "com.github.plokhotnyuk.jsoniter-scala" %%% "jsoniter-scala-macros" % jsoniterVersion % Provided,
      "dev.zio"                               %%% "zio-test"              % zioVersion      % Test,
      "dev.zio"                               %%% "zio-test-sbt"          % zioVersion      % Test
    )
  )
lazy val clientJVM = client.jvm.settings(enableMimaSettingsJVM)
lazy val clientJS  = client.js
  .settings(enableMimaSettingsJS)
  .settings(
    libraryDependencies ++= {
      Seq(
        "org.scala-js"      %%% "scalajs-java-securerandom" % "1.0.0" cross CrossVersion.for3Use2_13,
        "io.github.cquiroz" %%% "scala-java-time"           % javaTimeVersion % Test
      )
    }
  )
  .settings(scalaVersion := scala213)
  .settings(crossScalaVersions := allScala)

lazy val clientNative = client.native
  .settings(
    libraryDependencies ++= Seq(
      "com.github.lolgab" %%% "scala-native-crypto" % "0.3.0",
      "io.github.cquiroz" %%% "scala-java-time"     % javaTimeVersion % Test
    ),
    Test / fork := false,
    bspEnabled  := false
  )

lazy val clientLaminext = crossProject(JSPlatform)
  .crossType(CrossType.Pure)
  .js
  .in(file("client-laminext"))
  .settings(scalaVersion := scala213)
  .settings(crossScalaVersions := Seq(scala213, scala3))
  .settings(name := "caliban-client-laminext")
  .settings(commonSettings)
  .settings(enableMimaSettingsJS)
  .dependsOn(clientJS)
  .disablePlugins(AssemblyPlugin)
  .settings(
    Test / scalaJSLinkerConfig ~= { _.withModuleKind(ModuleKind.ESModule) },
    Test / scalaJSLinkerConfig ~= { _.withModuleSplitStyle(ModuleSplitStyle.FewestModules) },
    Test / scalaJSLinkerConfig ~= { _.withSourceMap(false) },
    Test / scalaJSUseMainModuleInitializer := true,
    Test / scalaJSUseTestModuleInitializer := false,
    libraryDependencies ++= Seq(
      "io.laminext" %%% "core"         % laminextVersion,
      "io.laminext" %%% "fetch"        % laminextVersion,
      "io.laminext" %%% "websocket"    % laminextVersion,
      "dev.zio"     %%% "zio-test"     % zioVersion % Test,
      "dev.zio"     %%% "zio-test-sbt" % zioVersion % Test
    )
  )

lazy val examples = project
  .in(file("examples"))
  .settings(commonSettings)
  .disablePlugins(AssemblyPlugin)
  .settings(
    publish / skip     := true,
    run / fork         := true,
    run / connectInput := true
  )
  .settings(scala213OnlySettings)
  .settings(
    libraryDependencies ++= Seq(
      "org.typelevel"                         %% "cats-mtl"                % catsMtlVersion,
      "org.http4s"                            %% "http4s-ember-server"     % http4sVersion,
      "org.http4s"                            %% "http4s-dsl"              % http4sVersion,
      "com.softwaremill.sttp.client4"         %% "zio"                     % sttpVersion,
      "dev.zio"                               %% "zio-http"                % zioHttpVersion,
      "org.playframework"                     %% "play-pekko-http-server"  % playVersion,
      "com.typesafe.akka"                     %% "akka-actor-typed"        % akkaVersion,
      "com.softwaremill.sttp.tapir"           %% "tapir-zio-http-server"   % tapirVersion,
      "com.softwaremill.sttp.tapir"           %% "tapir-swagger-ui-bundle" % tapirVersion,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros"   % jsoniterVersion % Provided
    )
  )
  .dependsOn(
    akkaHttp,
    pekkoHttp,
    http4s,
    catsInterop,
    quickAdapter,
    play,
    /*monixInterop,*/
    tapirInterop,
    clientJVM,
    federation,
    tools,
    stitching
  )

lazy val apolloCompatibility =
  project
    .in(file("apollo-compatibility"))
    .settings(commonSettings)
    .settings(
      name               := "apollo-compatibility",
      publish / skip     := true,
      run / fork         := true,
      run / connectInput := true
    )
    .settings(
      skip               := (scalaVersion.value == scala212),
      ideSkipProject     := (scalaVersion.value == scala212),
      crossScalaVersions := Seq(scala213, scala3)
    )
    .settings(assemblyAppSettings("apollo-subgraph-compatibility.jar", "Main"))
    .dependsOn(federation, coreJVM, quickAdapter)

lazy val reporting = project
  .in(file("reporting"))
  .settings(name := "caliban-reporting")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .dependsOn(clientJVM, coreJVM)
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio"                       %% "zio"          % zioVersion,
      "com.softwaremill.sttp.client4" %% "core"         % sttpVersion,
      "dev.zio"                       %% "zio-test"     % zioVersion % Test,
      "dev.zio"                       %% "zio-test-sbt" % zioVersion % Test
    )
  )

lazy val benchmarks = project
  .in(file("benchmarks"))
  .settings(commonSettings)
  .disablePlugins(AssemblyPlugin)
  .settings(
    skip               := (scalaVersion.value == scala212),
    ideSkipProject     := (scalaVersion.value == scala212),
    publish / skip     := true,
    crossScalaVersions := Seq(scala213, scala3)
  )
  .dependsOn(coreJVM % "compile->compile")
  .enablePlugins(JmhPlugin)
  .settings(
    libraryDependencySchemes ++= Seq(
      "org.typelevel" %% "cats-parse" % VersionScheme.Always
    ),
    libraryDependencies ++= Seq(
      "org.sangria-graphql"  %% "sangria"         % "4.2.5",
      "org.sangria-graphql"  %% "sangria-circe"   % "1.3.2",
      "org.typelevel"        %% "grackle-generic" % "0.23.0",
      "io.github.valdemargr" %% "gql-server"      % "0.4.1",
      "dev.zio"              %% "zio-test"        % zioVersion % Test,
      "dev.zio"              %% "zio-test-sbt"    % zioVersion % Test
    )
  )

lazy val federation = project
  .in(file("federation"))
  .settings(name := "caliban-federation")
  .settings(commonSettings)
  .settings(enableMimaSettingsJVM)
  .dependsOn(coreJVM % "compile->compile;test->test")
  .disablePlugins(AssemblyPlugin)
  .settings(
    libraryDependencies ++= Seq(
      "dev.zio"                               %% "zio"                  % zioVersion,
      "dev.zio"                               %% "zio-test"             % zioVersion      % Test,
      "dev.zio"                               %% "zio-test-sbt"         % zioVersion      % Test,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-circe" % jsoniterVersion % Test
    ),
    Compile / PB.targets := Seq(
      scalapb.gen(grpc = false, scala3Sources = isScala3.value) -> (Compile / sourceManaged).value / "scalapb"
    ),
    libraryDependencies ++= Seq(
      "com.thesamet.scalapb" %% "scalapb-runtime" % scalapb.compiler.Version.scalapbVersion % "protobuf"
    )
  )

lazy val gateway = project
  .in(file("gateway"))
  .settings(name := "caliban-gateway")
  .settings(commonSettings)
  .dependsOn(coreJVM, quickAdapter % "test->compile", federation % "test->compile")
  .disablePlugins(AssemblyPlugin)
  .settings(
    mimaPreviousArtifacts := Set.empty,
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-http"     % zioHttpVersion,
      "dev.zio" %% "zio-test"     % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test
    )
  )

lazy val gatewayExamples = project
  .in(file("gateway-examples"))
  .settings(name := "caliban-gateway-examples")
  .settings(commonSettings)
  .settings(publish / skip := true)
  .disablePlugins(AssemblyPlugin)
  .dependsOn(gateway, quickAdapter, federation)

lazy val gatewayTracing = project
  .in(file("gateway-tracing"))
  .settings(name := "caliban-gateway-tracing")
  .settings(commonSettings)
  .settings(
    mimaPreviousArtifacts := Set.empty
  )
  .disablePlugins(AssemblyPlugin)
  .dependsOn(gateway % "compile->compile;test->test", tracing % "compile->compile;test->test")

lazy val gatewayAudit = project
  .in(file("gateway-audit"))
  .settings(commonSettings)
  .settings(scala213OnlySettings)
  .settings(assemblyAppSettings("caliban-gateway-audit.jar", "caliban.gateway.audit.Main"))
  .settings(
    name           := "caliban-gateway-audit",
    publish / skip := true
  )
  .dependsOn(gateway, quickAdapter)

lazy val gatewayBenchmark = project
  .in(file("gateway-benchmark"))
  .settings(commonSettings)
  .settings(scala213OnlySettings)
  .settings(assemblyAppSettings("caliban-gateway-benchmark.jar", "caliban.gateway.benchmark.Main"))
  .settings(
    name           := "caliban-gateway-benchmark",
    publish / skip := true,
    libraryDependencies ++= Seq(
      "dev.zio" %% "zio-http"     % zioHttpVersion,
      "dev.zio" %% "zio-test"     % zioVersion % Test,
      "dev.zio" %% "zio-test-sbt" % zioVersion % Test
    )
  )
  .dependsOn(gateway, quickAdapter)

lazy val docs = project
  .in(file("mdoc"))
  .enablePlugins(MdocPlugin)
  .settings(commonSettings)
  .disablePlugins(AssemblyPlugin)
  .settings(
    skip               := (scalaVersion.value == scala3),
    ideSkipProject     := (scalaVersion.value == scala3),
    crossScalaVersions := Seq(scala212, scala213),
    name               := "caliban-docs",
    mdocIn             := (ThisBuild / baseDirectory).value / "docs",
    // only the Markdown pages need checking, not the VitePress setup or its build output
    mdocExtraArguments := Seq("--exclude", ".vitepress", "--exclude", "node_modules", "--exclude", "public"),
    // the docs workflow replaces @VERSION@ with the released version, so mdoc only needs a value for it
    mdocVariables      := Map("VERSION" -> version.value),
    run / fork         := true,
    scalacOptions -= "-Xfatal-warnings",
    scalacOptions += "-Wunused:imports",
    libraryDependencies ++= Seq(
      "com.softwaremill.sttp.client4"         %% "zio"                               % sttpVersion,
      "org.typelevel"                         %% "cats-mtl"                          % catsMtlVersion,
      "com.github.plokhotnyuk.jsoniter-scala" %% "jsoniter-scala-macros"             % jsoniterVersion,
      "dev.zio"                               %% "zio-metrics-connectors-prometheus" % zioMetricsVersion
    )
  )
  .dependsOn(coreJVM, catsInterop, tapirInterop, http4s, tools, quickAdapter, federation, gateway, gatewayTracing)

lazy val commonSettings = Def.settings(
  apiMappingSettings,
  scalacOptions ++= Seq(
    "-deprecation",
    "-encoding",
    "UTF-8",
    "-feature",
    "-language:higherKinds",
    "-language:existentials",
    "-unchecked",
    "-release",
    "17"
  ) ++ (CrossVersion.partialVersion(scalaVersion.value) match {
    case Some((2, 12)) =>
      Seq(
        "-Xfatal-warnings",
        "-Xsource:2.13",
        "-Yno-adapted-args",
        "-Ypartial-unification",
        "-Ywarn-extra-implicit",
        "-Ywarn-inaccessible",
        "-Ywarn-infer-any",
        "-Ywarn-unused:-nowarn",
        "-Ywarn-nullary-override",
        "-Ywarn-nullary-unit",
        "-opt-warnings",
        "-opt:l:method",
        "-opt:l:inline",
        "-opt-inline-from:scala.**",
        "-explaintypes"
      )
    case Some((2, 13)) =>
      Seq(
        "-Xfatal-warnings",
        "-Xlint:-byname-implicit",
        "-Ybackend-parallelism:4",
        "-opt:l:method",
        "-opt:l:inline",
        "-opt-inline-from:scala.**",
        "-explaintypes"
      )

    case Some((3, _)) =>
      val warningFilters = Seq(
        "-Wconf:msg=Implicit parameters should be provided with a `using` clause:s",
        "-Wconf:msg=Ignoring \\[this\\] qualifier:s",
        "-Wconf:msg=with as a type operator has been deprecated:s",
        "-Wconf:msg=The trailing ` _` for eta-expansion is unnecessary:s",
        "-Wconf:msg=no longer supported for vararg splices:s"
      )

      Seq(
        "-Werror",
        "-explain-types",
        "-Xkind-projector",
        "-no-indent",
        "-Ybackend-parallelism:4",
        "-opt",
        "-opt-inline:scala.**"
      ) ++ warningFilters
    case _            => Nil
  })
)

lazy val enforceMimaCompatibility = true // Enable / disable failing CI on binary incompatibilities

lazy val enableMimaSettingsJVM =
  Def.settings(
    mimaFailOnProblem      := enforceMimaCompatibility,
    mimaPreviousArtifacts  := previousStableVersion.value.map(organization.value %% moduleName.value % _).toSet,
    mimaBinaryIssueFilters := Seq(
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.*.<clinit>"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("mdg.engine.proto.reports.*.<clinit>"),
      // ScalaPB 1.0 generates a sealed abstract class instead of a sealed trait for each oneof,
      // and lenses are no longer implicit classes on Scala 3
      ProblemFilters.exclude[IncompatibleTemplateDefProblem]("mdg.engine.proto.reports.*"),
      ProblemFilters.exclude[MissingTypesProblem]("mdg.engine.proto.reports.*"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("mdg.engine.proto.reports.*Lens"),
      // package-private validation helper removed after its last internal caller
      ProblemFilters.exclude[MissingClassProblem]("caliban.validation.FieldMap$FieldMapOps"),
      ProblemFilters.exclude[MissingClassProblem]("caliban.validation.FieldMap$FieldMapOps$"),
      // private internal method; extra param added to fix nested-list null propagation
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.execution.Executor#StepReducer.reduceStep"),
      // private implementation details replaced by direct jsoniter codecs
      ProblemFilters.exclude[MissingClassProblem]("caliban.interop.jsoniter.ErrorJsoniter$ErrorDTO*"),
      ProblemFilters.exclude[MissingClassProblem](
        "caliban.interop.jsoniter.GraphQLResponseJsoniter$GraphQLResponseDTO*"
      ),
      // private implementation class; construction is handled by QuickAdapter
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.QuickRequestHandler.this"),
      // opt-in status codes of the GraphQL over HTTP spec added to HttpConfig
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.quick.HttpConfig.copy"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.quick.HttpConfig.this"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.quick.HttpConfig.apply"),
      // Accept header parsing replaced by HttpUtils.ResponseEncoding
      ProblemFilters.exclude[MissingClassProblem]("caliban.HttpUtils$AcceptsGqlEncodings"),
      // includeDeprecated is now Boolean! = false, as required by the September 2025 spec
      ProblemFilters.exclude[IncompatibleResultTypeProblem]("caliban.introspection.adt.__DeprecatedArgs.*"),
      ProblemFilters.exclude[IncompatibleMethTypeProblem]("caliban.introspection.adt.__DeprecatedArgs.*"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.parsing.adt.Definition#ExecutableDefinition#*"),
      ProblemFilters.exclude[MissingTypesProblem]("caliban.parsing.adt.Definition$ExecutableDefinition$*"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.parsing.adt.VariableDefinition.*"),
      ProblemFilters.exclude[MissingTypesProblem]("caliban.parsing.adt.VariableDefinition$"),
      ProblemFilters.exclude[IncompatibleResultTypeProblem]("caliban.parsing.adt.Selection#Field.*"),
      ProblemFilters.exclude[IncompatibleMethTypeProblem]("caliban.parsing.adt.Selection#Field.*"),
      // directives on directive definitions, as required by the September 2026 spec
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.introspection.adt.__Directive.*"),
      ProblemFilters.exclude[MissingTypesProblem]("caliban.introspection.adt.__Directive$"),
      ProblemFilters.exclude[IncompatibleResultTypeProblem]("caliban.introspection.adt.__Schema.*"),
      ProblemFilters.exclude[IncompatibleMethTypeProblem]("caliban.introspection.adt.__Schema.*"),
      ProblemFilters.exclude[DirectMissingMethodProblem](
        "caliban.parsing.adt.Definition#TypeSystemDefinition#DirectiveDefinition.*"
      ),
      ProblemFilters.exclude[MissingTypesProblem](
        "caliban.parsing.adt.Definition$TypeSystemDefinition$DirectiveDefinition$"
      ),
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.codegen.CalibanCommonSettings.*"),
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.codegen.Options.*"),
      ProblemFilters.exclude[MissingTypesProblem]("caliban.codegen.Options$"),
      ProblemFilters.exclude[DirectMissingMethodProblem](
        "caliban.codegen.compiletime.Config#ClientGenerationSettings.*"
      ),
      // Schema derivation's split now takes the parent interfaces of a sealed trait
      ProblemFilters.exclude[DirectMissingMethodProblem]("caliban.schema.*.split")
    )
  )

lazy val enableMimaSettingsJS =
  Def.settings(
    mimaFailOnProblem     := enforceMimaCompatibility,
    mimaPreviousArtifacts := previousStableVersion.value.map(organization.value %%% moduleName.value % _).toSet,
    mimaBinaryIssueFilters ++= Seq()
  )

lazy val apiMappingSettings = Def.settings(
  autoAPIMappings := true,
  apiMappings ++= {
    val depsByModule = (Compile / dependencyClasspathAsJars).value.flatMap { dep =>
      dep.get(moduleID.key).map((_, dep.data))
    }.groupBy { case (moduleID, _) => (moduleID.organization, moduleID.name) }
      .mapValues(_.head)

    val cross = CrossVersion(crossVersion.value, scalaVersion.value, scalaBinaryVersion.value)
      .getOrElse((s: String) => s)

    def depFile(org: String, name: String) = depsByModule.get((org, cross(name)))

    def javadocIOUrl(id: ModuleID) = url(s"https://javadoc.io/doc/${id.organization}/${id.name}/${id.revision}/")

    def javadocIO(org: String, name: String) = depFile(org, name).map { case (id, f) => f -> javadocIOUrl(id) }

    Seq(
      javadocIO("dev.zio", "zio"),
      javadocIO("dev.zio", "zio-query")
    ).flatten.toMap
  }
)

lazy val isScala3 = Def.setting {
  CrossVersion.partialVersion(scalaVersion.value) match {
    case Some((3, _)) => true
    case _            => false
  }
}

Global / excludeLintKeys += ideSkipProject
