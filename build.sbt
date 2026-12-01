ThisBuild / scalaVersion := "3.3.8"
ThisBuild / organization := "io.forge.jam"
ThisBuild / version := "0.1.0-SNAPSHOT"

// Common compiler options for all modules
ThisBuild / scalacOptions ++= Seq(
  "-Wunused:all" // Warn on unused imports, privates, locals, params, etc.
)

val SerialIOTest = Tags.Tag("serial-io-test")
Global / concurrentRestrictions += Tags.limit(SerialIOTest, 1)
def serialTestSettings = Seq(
  Test / tags := Seq(SerialIOTest -> 1)
)

// Coverage settings
ThisBuild / coverageEnabled := false
ThisBuild / coverageMinimumStmtTotal := 70
ThisBuild / coverageFailOnMinimum := false
ThisBuild / coverageHighlighting := true
ThisBuild / coverageExcludedPackages := ".*benchmark.*"

val spire = "org.typelevel" %% "spire" % "0.18.0"
val bouncyCastleVersion = "1.87"
val bcprov = "org.bouncycastle" % "bcprov-jdk18on" % bouncyCastleVersion
val bcpkix = "org.bouncycastle" % "bcpkix-jdk18on" % bouncyCastleVersion
val circeVersion = "0.14.17"
val circeCore = "io.circe" %% "circe-core" % circeVersion
val circeParser = "io.circe" %% "circe-parser" % circeVersion
val scalaLogging = "com.typesafe.scala-logging" %% "scala-logging" % "3.9.5"
val logback = "ch.qos.logback" % "logback-classic" % "1.5.38"
val scalatest = "org.scalatest" %% "scalatest" % "3.2.17" % Test
val scalacheck = Seq(
  "org.scalacheck" %% "scalacheck" % "1.17.0" % Test,
  "org.scalatestplus" %% "scalacheck-1-17" % "3.2.17.0" % Test
)

// Detect OS for native library paths
val osName = System.getProperty("os.name").toLowerCase
val osDirName = if (osName.contains("mac")) "mac"
else if (osName.contains("linux")) "linux"
else if (osName.contains("win")) "windows"
else "mac"

val libSuffix = if (osName.contains("mac")) "dylib"
else if (osName.contains("linux")) "so"
else if (osName.contains("win")) "dll"
else "dylib"

val commonScalacOptions = Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-language:implicitConversions"
)

val commonScalacOptionsHK = commonScalacOptions :+ "-language:higherKinds"

val strictTests = sys.props.get("jam.test.strict").exists(_.toBoolean)

val allowedCancels = Map(
  "io.forge.jam.conformance.FuzzReportTraceSpec" -> 5,
  "io.forge.jam.conformance.FuzzReportRegressionSpec" -> 1,
  "io.forge.jam.node.TwoNodeSyncSpec" -> 2,
  "io.forge.jam.node.StateRangeSpec" -> 1,
  "io.forge.jam.node.NodeOperationsSpec" -> 1
)

val excludedTags: Seq[String] =
  sys.props.get("jam.test.excludeTags").toSeq.flatMap(_.split(',')).map(_.trim).filter(_.nonEmpty)

def commonSettings = Seq(
  publish / skip := true,
  Test / testOptions ++= (
    if (excludedTags.isEmpty) Seq.empty
    else Seq(Tests.Argument(TestFrameworks.ScalaTest, "-l", excludedTags.mkString(" ")))
  ),
  // Main sources must compile without warnings; test sources may still warn.
  Compile / compile / scalacOptions += "-Werror",
  Test / envVars ++= (if (sys.env.contains("LOG_LEVEL")) Map.empty[String, String] else Map("LOG_LEVEL" -> "DEBUG")),
  Test / executeTests := {
    val out = (Test / executeTests).value
    val log = streams.value.log
    val unexpected =
      if (!strictTests) Seq.empty
      else
        out.events.toSeq.collect {
          case (suite, r) if r.canceledCount > allowedCancels.getOrElse(suite, 0) => (suite, r.canceledCount)
        }.sortBy(_._1)
    if (unexpected.isEmpty) out
    else {
      unexpected.foreach { case (suite, n) =>
        log.error(s"[jam.test.strict] $suite canceled $n test(s); allowed: ${allowedCancels.getOrElse(suite, 0)}")
      }
      log.error("[jam.test.strict] a canceled test did not run: fetch what it needs, or allow it in build.sbt")
      Tests.Output(TestResult.Failed, out.events, out.summaries)
    }
  }
)

def fatJarSettings = Seq(
  assembly / assemblyMergeStrategy := {
    // Discard signature files from signed JARs (e.g., Bouncy Castle)
    case x if x.endsWith(".SF") => MergeStrategy.discard
    case x if x.endsWith(".DSA") => MergeStrategy.discard
    case x if x.endsWith(".RSA") => MergeStrategy.discard
    case PathList("META-INF", "versions", _*) => MergeStrategy.first
    case PathList("META-INF", "MANIFEST.MF") => MergeStrategy.discard
    case PathList("META-INF", _*) => MergeStrategy.first
    case "module-info.class" => MergeStrategy.discard
    case x if x.endsWith(".class") => MergeStrategy.first
    case _ => MergeStrategy.first
  }
)

val hasNativeRecompiler = (osName.contains("mac") || osName.contains("linux")) && {
  val arch = System.getProperty("os.arch").toLowerCase
  // The recompiler emits AArch64 and x86-64 (System V) code.
  arch.contains("aarch64") || arch.contains("arm64") || arch.contains("amd64") || arch.contains("x86_64")
}

def recompilerLibJavaOptions(baseDir: File): Seq[String] =
  if (hasNativeRecompiler)
    Seq(s"-Djam.pvm.recompiler.lib=$baseDir/modules/pvm/native/build/$osDirName/libpvm_recompiler.$libSuffix")
  else Seq.empty

def nativeLibJavaOptions(baseDir: File, extra: Seq[String] = Seq.empty): Seq[String] =
  Seq(
    s"-Djava.library.path=$baseDir/modules/crypto/native/build/$osDirName:$baseDir/modules/crypto/src/main/resources",
    s"-Djam.base.dir=$baseDir",
    "--enable-native-access=ALL-UNNAMED"
  ) ++ sys.props.get("jam.pvm.executionMode").map(v => s"-Djam.pvm.executionMode=$v").toSeq ++
    // Tests fork, so -Djam.fuzz.* given to sbt must be passed on or FuzzReportTraceSpec never sees it.
    sys.props.toSeq.collect { case (k, v) if k.startsWith("jam.fuzz.") => s"-D$k=$v" }.sorted ++ extra

def jamDbProperties: Seq[String] =
  sys.props.toSeq.collect { case (k, v) if k.startsWith("jam.db.") => s"-D$k=$v" }.sorted

lazy val buildNativeLib = taskKey[Unit]("Build native Bandersnatch VRF library")
lazy val buildEd25519ZebraLib = taskKey[Unit]("Build native Ed25519-Zebra library")
lazy val buildErasureCodingLib = taskKey[Unit]("Build native Erasure Coding library")
lazy val buildPvmRecompilerLib = taskKey[Unit]("Build native PVM recompiler library")
lazy val benchmark = taskKey[Unit]("Run benchmark tests")
lazy val stressTest = taskKey[Unit]("Run long-running stress test (100K blocks)")
val nettyQuicVersion = "0.0.75.Final"
val nettyVersion = "4.1.141.Final"
ThisBuild / dependencyOverrides ++= Seq(
  "netty-buffer", "netty-codec", "netty-common", "netty-handler", "netty-resolver", "netty-transport",
  "netty-transport-native-unix-common"
).map("io.netty" % _ % nettyVersion)
val quicNativeClassifier = {
  val arch = System.getProperty("os.arch").toLowerCase
  val archName =
    if (arch.contains("aarch64") || arch.contains("arm64")) "aarch_64" else "x86_64"
  if (osName.contains("mac")) s"osx-$archName" else s"linux-$archName"
}

// Benchmark suites (trie/DB, signature verification, erasure coding); see BENCHMARKS.md.
addCommandAlias("benchTrieDb", "db/Test/runMain io.forge.jam.db.benchmark.TrieDbBench")
addCommandAlias("benchSignatures", "crypto/Test/runMain io.forge.jam.crypto.benchmark.SignatureVerifyBench")
addCommandAlias("benchErasureCoding", "crypto/Test/runMain io.forge.jam.crypto.benchmark.ErasureCodingBench")
addCommandAlias("benchComponents", ";benchTrieDb ;benchSignatures ;benchErasureCoding")
addCommandAlias("benchGrowHeap", "pvm/Test/runMain io.forge.jam.pvm.benchmark.GrowHeapBench")
// Block-import bench and heap soak over binary traces; see BENCHMARKS.md. Not part of `sbt test`.
addCommandAlias("benchImport", "conformance/Test/runMain io.forge.jam.conformance.bench.ImportBench")
addCommandAlias("benchGenTrace", "protocol/Test/runMain io.forge.jam.protocol.benchmark.FuzzSpecTraceGen")
addCommandAlias("soakNodes", "node/Test/runMain io.forge.jam.node.bench.NodeSoak")
addCommandAlias("benchAuthorImport", "node/Test/runMain io.forge.jam.node.bench.AuthorImportBench")

lazy val root = (project in file("."))
  .aggregate(core, crypto, pvm, protocol, conformance, network, db, node)
  .settings(
    commonSettings,
    name := "jam",
    benchmark := (protocol / Test / runMain).toTask(" io.forge.jam.protocol.benchmark.TracesBenchmark").value,
    stressTest := (protocol / Test / runMain).toTask(" io.forge.jam.protocol.benchmark.StressTestApp --blocks=100000 --window=1000 --force-gc=10").value
  )

lazy val core = (project in file("modules/core"))
  .settings(
    commonSettings,
    name := "jam-core",
    libraryDependencies ++= Seq(
      spire,
      bcprov,
      circeCore,
      circeParser,
      scalaLogging,
      logback % Test,
      scalatest
    ),
    scalacOptions ++= commonScalacOptions
  )

lazy val crypto = (project in file("modules/crypto"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name := "jam-crypto",
    libraryDependencies ++= Seq(
      spire,
      scalaLogging,
      logback % Test,
      scalatest
    ),
    scalacOptions ++= commonScalacOptions,
    buildNativeLib := {
      val baseDir = (ThisBuild / baseDirectory).value
      NativeBuild.cargoLib(
        rustProjectDir = baseDir / "modules" / "crypto" / "native" / "bandersnatch-vrfs-wrapper",
        targetDir = baseDir / "modules" / "crypto" / "native" / "build" / osDirName,
        libName = s"libbandersnatch_vrfs_wrapper.$libSuffix",
        displayName = "Native library",
        isWindows = osName.contains("win"),
        pathDependencies = Seq("ark-vrf", "ring-proof").map(baseDir / "modules" / "crypto" / "native" / _)
      )
    },
    // Ed25519-Zebra native library build task
    buildEd25519ZebraLib := {
      val baseDir = (ThisBuild / baseDirectory).value
      NativeBuild.cargoLib(
        rustProjectDir = baseDir / "modules" / "crypto" / "native" / "ed25519-zebra-wrapper",
        targetDir = baseDir / "modules" / "crypto" / "native" / "build" / osDirName,
        libName = s"libed25519_zebra_wrapper.$libSuffix",
        displayName = "Ed25519-Zebra native library",
        isWindows = osName.contains("win")
      )
    },
    // Erasure Coding native library build task
    buildErasureCodingLib := {
      val baseDir = (ThisBuild / baseDirectory).value
      NativeBuild.cargoLib(
        rustProjectDir = baseDir / "modules" / "crypto" / "native" / "erasure-coding-wrapper",
        targetDir = baseDir / "modules" / "crypto" / "native" / "build" / osDirName,
        libName = s"liberasure_coding_wrapper.$libSuffix",
        displayName = "Erasure Coding native library",
        isWindows = osName.contains("win")
      )
    },
    // Run all native lib builds before compile
    Compile / compile := (Compile / compile).dependsOn(buildNativeLib, buildEd25519ZebraLib, buildErasureCodingLib).value,
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value,
    Test / javaOptions ++= nativeLibJavaOptions(
      (ThisBuild / baseDirectory).value,
      extra = Seq("-Xmx4g", "-XX:+HeapDumpOnOutOfMemoryError")
    )
  )

lazy val pvm = (project in file("modules/pvm"))
  .dependsOn(core)
  .settings(
    commonSettings,
    name := "jam-pvm",
    libraryDependencies ++= Seq(
      spire,
      scalaLogging,
      logback % Test,
      scalatest,
      circeCore % Test,
      circeParser % Test
    ) ++ scalacheck,
    scalacOptions ++= commonScalacOptionsHK,
    buildPvmRecompilerLib := {
      val baseDir = (ThisBuild / baseDirectory).value
      NativeBuild.cargoLib(
        rustProjectDir = baseDir / "modules" / "pvm" / "native" / "pvm-recompiler",
        targetDir = baseDir / "modules" / "pvm" / "native" / "build" / osDirName,
        libName = s"libpvm_recompiler.$libSuffix",
        displayName = "PVM recompiler native library",
        isWindows = osName.contains("win")
      )
    },
    Compile / compile := (Compile / compile).dependsOn(buildPvmRecompilerLib).value,
    // The differential-oracle test forks a JVM that loads the recompiler dylib.
    Test / fork := true,
    Test / javaOptions ++= nativeLibJavaOptions(
      (ThisBuild / baseDirectory).value,
      recompilerLibJavaOptions((ThisBuild / baseDirectory).value)
    )
  )

lazy val protocol = (project in file("modules/protocol"))
  .dependsOn(core, crypto, pvm)
  .settings(
    commonSettings,
    name := "jam-protocol",
    libraryDependencies ++= Seq(
      spire,
      bcprov,
      scalaLogging,
      logback % Test,
      circeCore,
      circeParser,
      scalatest
    ) ++ scalacheck,
    scalacOptions ++= commonScalacOptionsHK,
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value,
    Test / javaOptions ++= nativeLibJavaOptions(
      (ThisBuild / baseDirectory).value,
      recompilerLibJavaOptions((ThisBuild / baseDirectory).value)
    )
  )

lazy val db = (project in file("modules/db"))
  .dependsOn(core)
  .settings(
    commonSettings,
    serialTestSettings,
    name := "jam-db",
    libraryDependencies ++= Seq(
      "org.rocksdb" % "rocksdbjni" % "10.10.1",
      scalaLogging,
      logback % Test,
      scalatest
    ),
    scalacOptions ++= commonScalacOptions,
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value,
    Test / javaOptions ++= jamDbProperties
  )

lazy val network = (project in file("modules/network"))
  .dependsOn(core, crypto)
  .settings(
    commonSettings,
    serialTestSettings,
    name := "jam-network",
    libraryDependencies ++= Seq(
      // JAMNP-S transport: QUIC via the Netty incubator codec (BoringSSL),
      // which supports TLS 1.3 mutual auth with Ed25519 certificates.
      "io.netty.incubator" % "netty-incubator-codec-classes-quic" % nettyQuicVersion,
      "io.netty.incubator" % "netty-incubator-codec-native-quic" % nettyQuicVersion classifier quicNativeClassifier,
      // Ed25519 self-signed certificate generation
      bcprov,
      bcpkix,
      scalaLogging,
      logback % Test,
      scalatest
    ),
    scalacOptions ++= commonScalacOptionsHK,
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value
  )

lazy val node = (project in file("modules/node"))
  .dependsOn(core, crypto, protocol, network, db)
  .settings(
    commonSettings,
    serialTestSettings,
    name := "jam-node",
    libraryDependencies ++= Seq(
      spire,
      circeCore,
      circeParser,
      "io.netty" % "netty-codec-http" % nettyVersion,
      scalaLogging,
      logback,
      scalatest
    ),
    scalacOptions ++= commonScalacOptionsHK,
    Compile / mainClass := Some("io.forge.jam.node.Main"),
    Compile / sourceGenerators += Def.task {
      val out = (Compile / sourceManaged).value / "io" / "forge" / "jam" / "node" / "BuildInfo.scala"
      val gitSha = sys.env.get("JAM_BUILD_GIT_SHA").map(_.trim).filter(s => s.nonEmpty && s != "unknown")
      def quoted(s: String) = "\"" + s.flatMap(c => if (c == '"' || c == '\\') s"\\$c" else c.toString) + "\""
      val content =
        s"""package io.forge.jam.node
           |
           |/** Generated by build.sbt from the build's settings. */
           |object BuildInfo:
           |  val name: String = "jam-forge"
           |  val version: String = ${quoted(version.value)}
           |  val gitSha: Option[String] = ${gitSha.fold("None")(s => s"Some(${quoted(s)})")}
           |""".stripMargin
      if (!out.exists || IO.read(out) != content) IO.write(out, content)
      Seq(out)
    }.taskValue,
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value,
    Test / javaOptions ++= nativeLibJavaOptions(
      (ThisBuild / baseDirectory).value,
      recompilerLibJavaOptions((ThisBuild / baseDirectory).value)
    ),
    Test / javaOptions += s"-Djam.build.version=${version.value}",
    Test / javaOptions ++= sys.props.get("jam.bench.jvmOpts").toSeq.flatMap(_.trim.split("\\s+")).filter(_.nonEmpty),
    Test / javaOptions ++= jamDbProperties,
    assembly / mainClass := Some("io.forge.jam.node.Main"),
    assembly / assemblyJarName := "jam-node.jar",
    fatJarSettings
  )

lazy val conformance = (project in file("modules/conformance"))
  .dependsOn(core, crypto, protocol)
  .settings(
    commonSettings,
    name := "jam-conformance",
    libraryDependencies ++= Seq(
      spire,
      scalaLogging,
      logback,
      // CRaC for checkpoint/restore (instant JVM warmup)
      "org.crac" % "crac" % "1.4.0",
      scalatest
    ),
    scalacOptions ++= commonScalacOptionsHK,
    Test / fork := true,
    Test / baseDirectory := (ThisBuild / baseDirectory).value,
    Test / envVars ++= sys.env.get("LOG_LEVEL").map("LOG_LEVEL" -> _).toMap,
    Test / javaOptions ++= nativeLibJavaOptions(
      (ThisBuild / baseDirectory).value,
      recompilerLibJavaOptions((ThisBuild / baseDirectory).value)
    ),
    // Extra flags for the forked JVM, e.g. sbt -Djam.bench.jvmOpts="-XX:+UseZGC -Xms4g -Xmx4g" benchImport
    Test / javaOptions ++= sys.props.get("jam.bench.jvmOpts").toSeq.flatMap(_.trim.split("\\s+")).filter(_.nonEmpty),
    // Assembly settings for creating fat JAR
    assembly / mainClass := Some("io.forge.jam.conformance.ConformanceServerApp"),
    assembly / assemblyJarName := "jam-conformance.jar",
    fatJarSettings
  )
