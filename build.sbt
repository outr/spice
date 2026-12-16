name := "spice"
ThisBuild / organization := "com.outr"
ThisBuild / version := "1.10.23-SNAPSHOT"

val scala3: String = "3.10.1"

ThisBuild / scalaVersion := scala3
// -Ylegacy-lazy-vals: Scala 3 holds a lazy val in a java.lang.invoke.VarHandle, whose compareAndSet is
// signature-polymorphic. Android has no such thing before API 33, so every class with a lazy val -- ContentType
// among them, which is to say every HTTP call -- is thrown out by the verifier on an Android 11 television. The
// older scheme is a synchronized block and costs nothing anyone can measure here.
ThisBuild / scalacOptions ++= Seq("-deprecation", "-Xmax-inlines", "64", "-language:implicitConversions",
  "-Ylegacy-lazy-vals")
ThisBuild / javacOptions ++= Seq("-source", "11", "-target", "11")

ThisBuild / sonatypeCredentialHost := xerial.sbt.Sonatype.sonatypeCentralHost
ThisBuild / publishTo := sonatypePublishToBundle.value
ThisBuild / sonatypeProfileName := "com.outr"
ThisBuild / licenses := Seq("MIT" -> url("https://github.com/outr/spice/blob/master/LICENSE"))
ThisBuild / sonatypeProjectHosting := Some(xerial.sbt.Sonatype.GitHubHosting("outr", "spice", "matt@matthicks.com"))
ThisBuild / homepage := Some(url("https://github.com/outr/spice"))
ThisBuild / scmInfo := Some(
	ScmInfo(
		url("https://github.com/outr/spice"),
		"scm:git@github.com:outr/spice.git"
	)
)
ThisBuild / developers := List(
	Developer(id="darkfrog", name="Matt Hicks", email="matt@matthicks.com", url=url("https://matthicks.com"))
)

ThisBuild / versionScheme := Some("semver-spec")
ThisBuild / outputStrategy := Some(StdoutOutput)
ThisBuild / Test / testOptions += Tests.Argument("-oDF")

def groupTests(tests: Seq[TestDefinition]): Seq[Tests.Group] = tests.map { test =>
	Tests.Group(
		name = test.name,
		tests = Seq(test),
		runPolicy = Tests.SubProcess(ForkOptions())
	)
}

def dep: Dependencies.type = Dependencies

// -Ylegacy-lazy-vals is for Android (above); Scala Native cannot compile its lazy vals, and needs none of it
lazy val nativeScalacOptions = scalacOptions ~= (_.filterNot(_ == "-Ylegacy-lazy-vals"))

// the JVM clients' specs share a local server that stands in for the public ones (LocalHttpServer)
lazy val localServerTestSources = Test / unmanagedSourceDirectories +=
	(ThisBuild / baseDirectory).value / "client" / "implementation" / "shared-test" / "scala"

lazy val root = project.in(file("."))
	.aggregate(
		coreJS, coreJVM, coreNative,
		clientJS, clientJVM, clientNative, clientImplementationOkHttp, clientImplementationJVM, clientImplementationNetty,
		clientImplementationCurl,
		delta,
		server, serverImplementationUndertow,
		openAPI, openAPIDartTests,
		mcp,
		apiJS, apiJVM, apiNative
	)
	.settings(
		publish := {},
		publishLocal := {}
	)

lazy val core = crossProject(JSPlatform, JVMPlatform, NativePlatform)
	.in(file("core"))
	.settings(
		name := "spice-core",
		description := "Core functionality leveraged and shared by most other sub-projects of Spice."
	)
	.platformsSettings(JSPlatform, JVMPlatform)(
		libraryDependencies ++= Seq(
			dep.profig, dep.scribe, dep.fabricParse, dep.reactify, dep.rapid,
			dep.literally, dep.moduload,
			dep.scalaTest
		)
	)
	.nativeSettings(
		nativeScalacOptions,
		// Scala Native has no profig or moduload: an implementation registers itself (see ImplementationManager)
		libraryDependencies ++= Seq(
			"org.scala-lang.modules" %%% "scala-collection-compat" % dep.version.collectionCompat,
			"com.outr" %%% "scribe" % dep.version.scribe,
			"org.typelevel" %%% "fabric-io" % dep.version.fabric,
			"com.outr" %%% "reactify" % dep.version.reactify,
			"com.outr" %%% "rapid-core" % dep.version.rapid,
			"org.typelevel" %%% "literally" % dep.version.literally,
			"io.github.cquiroz" %%% "scala-java-time" % dep.version.scalaJavaTime,
			// java.security.SecureRandom (UUID.randomUUID, as DurableSocketClient uses): an app brings its own, as on Scala.js
			"com.github.lolgab" %%% "scala-native-crypto" % dep.version.scalaNativeCrypto % Test,
			"org.scalatest" %%% "scalatest" % dep.version.scalaTest % Test
		),
		// its own URLContent, which streams without rapid's Stream.fromInputStream (the JVM's rapid alone has it)
		Compile / unmanagedSources := (Compile / unmanagedSources).value
			.filterNot(_.getPath.endsWith("shared/src/main/scala/spice/http/content/URLContent.scala")),
		// an AsyncWordSpec: ScalaTest on Native runs one only where its futures complete on its own serial executor, as in
		// a browser, and rapid completes them on other threads; its scenarios run on the JVM
		Test / unmanagedSources := (Test / unmanagedSources).value
			.filterNot(_.getPath.endsWith("shared/src/test/scala/spec/FileChannelSpec.scala"))
	)
	.jsSettings(
		libraryDependencies ++= Seq(
			"org.scala-js" %%% "scalajs-dom" % dep.version.scalaJSDOM
		)
	)

lazy val coreJS = core.js
lazy val coreJVM = core.jvm
lazy val coreNative = core.native

lazy val client = crossProject(JSPlatform, JVMPlatform, NativePlatform)
	.in(file("client"))
	.dependsOn(core)
	.settings(
		name := "spice-client"
	)
	.platformsSettings(JSPlatform, JVMPlatform)(
		libraryDependencies ++= Seq(
			dep.scalaTest
		)
	)
	.nativeSettings(
		nativeScalacOptions,
		libraryDependencies ++= Seq(
			"org.scalatest" %%% "scalatest" % dep.version.scalaTest % Test
		)
	)

lazy val clientJS = client.js
lazy val clientJVM = client.jvm
lazy val clientNative = client.native

lazy val clientImplementationOkHttp = project
	.dependsOn(clientJVM)
	.in(file("client/implementation/okhttp"))
	.settings(
		name := "spice-client-okhttp",
		localServerTestSources,
		fork := true,
		libraryDependencies ++= Seq(
			dep.okHttp,
			dep.scalaTest
		)
	)

lazy val clientImplementationJVM = project
	.dependsOn(clientJVM)
	.in(file("client/implementation/jvm"))
	.settings(
		name := "spice-client-jvm",
		localServerTestSources,
		fork := true,
		libraryDependencies ++= Seq(
			dep.httpMime,
			dep.scalaTest
		)
	)

lazy val clientImplementationNetty = project
	.dependsOn(clientJVM)
	.in(file("client/implementation/netty"))
	.settings(
		name := "spice-client-netty",
		localServerTestSources,
		fork := true,
		libraryDependencies ++= Seq(
			dep.nettyCodecHttp,
			dep.nettyHandler,
			dep.nettyHandlerProxy,
			dep.nettyTransport,
			dep.nettyBuffer,
			dep.nettyCommon,
			dep.nettyResolver,
			dep.scalaTest
		)
	)


lazy val clientImplementationCurl = project
	.enablePlugins(ScalaNativePlugin)
	.dependsOn(clientNative)
	.in(file("client/implementation/curl"))
	.settings(
		name := "spice-client-curl",
		nativeScalacOptions,
		libraryDependencies ++= Seq(
			"org.scalatest" %%% "scalatest" % dep.version.scalaTest % Test
		)
	)

lazy val delta = project
	.dependsOn(coreJVM)
	.in(file("delta"))
	.settings(
		name := "spice-delta",
		libraryDependencies ++= Seq(
			dep.scalaTest
		)
	)

lazy val server = project
	.dependsOn(coreJVM, delta, clientJVM, clientImplementationJVM % "test->test")
	.in(file("server"))
	.settings(
		name := "spice-server",
		Test / testGrouping := groupTests((Test / definedTests).value),
		libraryDependencies ++= Seq(
			dep.acme4j,
			dep.scalaTest
		)
	)

lazy val serverImplementationUndertow = project
	.dependsOn(
		server,
		clientImplementationJVM % "test->test",
		clientImplementationOkHttp % "test"
	)
	.in(file("server/implementation/undertow"))
	.settings(
		name := "spice-server-undertow",
		fork := true,
		libraryDependencies ++= Seq(
			dep.undertow, dep.scribeSlf4j,
			dep.scalaTest
		)
	)

lazy val mcp = project
	.dependsOn(coreJVM, server)
	.in(file("mcp"))
	.settings(
		name := "spice-mcp",
		fork := true,
		libraryDependencies ++= Seq(
			dep.scalaTest
		)
	)

lazy val openAPI = project
	.dependsOn(apiJVM, server % "test->test")
	.in(file("openapi"))
	.settings(
		name := "spice-openapi",
		fork := true,
		libraryDependencies ++= Seq(
			dep.scalaTest
		)
	)

lazy val openAPIDartTests = project
	.dependsOn(openAPI, serverImplementationUndertow)
	.in(file("openapi/dart-tests"))
	.settings(
		name := "spice-openapi-dart-tests",
		publish := {},
		publishLocal := {},
		fork := true,
		libraryDependencies ++= Seq(
			dep.scalaTest
		)
	)

lazy val api = crossProject(JSPlatform, JVMPlatform, NativePlatform)
	.in(file("api"))
	.dependsOn(client)
	.jvmConfigure(_.dependsOn(server, serverImplementationUndertow % "test", clientImplementationJVM % "test"))
	.nativeConfigure(_.dependsOn(clientImplementationCurl % "test"))
	.settings(
		name := "spice-api"
	)
	.platformsSettings(JSPlatform, JVMPlatform)(
		libraryDependencies ++= Seq(
			dep.scalaTest
		)
	)
	.nativeSettings(
		nativeScalacOptions,
		libraryDependencies ++= Seq(
			"org.scalatest" %%% "scalatest" % dep.version.scalaTest % Test
		)
	)
	.jvmSettings(
		fork := true
	)

lazy val apiJS = api.js
lazy val apiJVM = api.jvm
lazy val apiNative = api.native

lazy val docs = project
	.in(file("documentation"))
	.dependsOn(serverImplementationUndertow, clientImplementationJVM, openAPI)
	.enablePlugins(MdocPlugin)
	.settings(
		name := "spice-docs",
		mdocIn := file("documentation/docs"),
		mdocVariables := Map("VERSION" -> version.value),
		mdocOut := file("."),
		publish := {},
		publishLocal := {}
	)