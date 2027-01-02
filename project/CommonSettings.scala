// these two imports are needed for sbt syntax to work
import com.typesafe.sbt.SbtNativePackager.autoImport.packageName
import com.typesafe.sbt.SbtNativePackager.{Docker, Universal}
import com.typesafe.sbt.packager.Keys.*
import com.typesafe.sbt.packager.archetypes.jlink.JlinkPlugin.autoImport.JlinkIgnore
import com.typesafe.sbt.packager.docker.DockerPlugin.autoImport.dockerBaseImage
import sbt.*
import sbt.Keys.*
import sbtassembly.AssemblyKeys.*
import sbtdynver.DynVer

import java.nio.file.{Files, Paths}
import scala.sys.process.Process
import scala.util.Properties

object CommonSettings {

  val previousStableVersion: String = "1.10.0"

  private def isCI = {
    Properties
      .envOrNone("CI")
      .isDefined
  }

  lazy val settings: Seq[Setting[_]] = Vector(
    organization := "org.bitcoin-s",
    homepage := Some(url("https://bitcoin-s.org")),
    maintainer := "Chris Stewart <stewart.chris1234@gmail.com>",
    developers := List(
      Developer(
        "christewart",
        "Chris Stewart",
        "stewart.chris1234@gmail.com",
        url("https://twitter.com/Chris_Stewart_5")
      )
    ),
    Compile / scalacOptions ++= compilerOpts,
    Test / scalacOptions ++= testCompilerOpts,
    Test / scalacOptions --= scala2_13SourceCompilerOpts,
    // remove annoying import unused things in the scala console
    // https://stackoverflow.com/questions/26940253/in-sbt-how-do-you-override-scalacoptions-for-console-in-all-configurations
    Compile / console / scalacOptions ~= (_ filterNot (s =>
      s == "-Xfatal-warnings" || s == "-Xlint:unused")),
    // we don't want -Xfatal-warnings for publishing with publish/publishLocal either
    Compile / doc / scalacOptions ~= (_ filterNot (s =>
      s == "-Xfatal-warnings")),
    // silence all scaladoc warnings generated from invalid syntax
    // see: https://github.com/bitcoin-s/bitcoin-s/issues/3232
    Compile / doc / scalacOptions ++= Vector(s"-Wconf:any:ws"),
    Test / console / scalacOptions ++= (Compile / console / scalacOptions).value,
    licenses += ("MIT", url("http://opensource.org/licenses/MIT")),
    assembly / test := {},
    Compile / doc := {
      if (!isCI) (target.value / "none")
      else (Compile / doc).value
    }
  )

  lazy val jvmSettings: Seq[Setting[_]] = List(
    ////
    // scaladoc settings
    Compile / doc / scalacOptions ++= List(
      "-doc-title",
      "Bitcoin-S",
      "-doc-version",
      version.value
    ),
    // Set apiURL to define the base URL for the Scaladocs for our library.
    // This will enable clients of our library to automatically link against
    // the API documentation using autoAPIMappings.
    apiURL := homepage.value.map(_.toString + "/api").map(url(_)),
    // scaladoc settings end
    ////
    Compile / compile / javacOptions ++= {
      // https://github.com/eclipse/jetty.project/issues/3244#issuecomment-495322586
      Seq("--release", "8")
    }
  )

  lazy val jlinkModules = {
    val base = Seq(
      "jdk.crypto.ec"
    )
    val dev = {
      // needed for visualvm to profile/debug apps
      Vector("jdk.management.agent", "java.instrument")
    }
    if (!isCI) base ++ dev
    else base
  }

  // these are java modules we do not need
  // our artifacts do not use java.desktop
  // there may be others we don't need
  // but this is the most obvious and reduces
  // artifact size by 15MB
  // do 'show jlinkModules' in the module
  // to see what ones are used
  lazy val rmJlinkModules = Seq(
    "java.desktop"
  )

  lazy val rmCliJlinkModules = {
    rmJlinkModules ++ Vector(
      "java.logging",
      "jdk.unsupported"
    )
  }

  lazy val jlinkOptions = Seq(
    "--no-header-files",
    "--no-man-pages"
  )

  private val commonCompilerOpts: Vector[String] = {
    Vector(
      // https://stackoverflow.com/a/43103038/967713
      "-release",
      "8"
    )
  }

  /** Linting options for scalac */
  private val scala2_13CompilerLinting: Vector[String] = {
    Vector(
      "-Xfatal-warnings",
      "-Xlint"
    )
  }

  /** Compiler options for source code */
  private val scala2_13SourceCompilerOpts: Vector[String] = {
    Vector("-Xlint:valpattern")
  }
  // https://docs.scala-lang.org/overviews/compiler-options/index.html
  lazy val compilerOpts: Seq[String] = {
    Vector(
      "-unchecked",
      "-feature",
      "-deprecation",
      "-Ypatmat-exhaust-depth",
      "off"
    ) ++ commonCompilerOpts ++ {
      scala2_13SourceCompilerOpts ++ scala2_13CompilerLinting
    }
  }

  lazy val testCompilerOpts: Vector[String] = {
    // initialization checks: https://docs.scala-lang.org/tutorials/FAQ/initialization-order.html
    Vector("-Xcheckinit")
  }

  lazy val testSettings: Seq[Setting[_]] = Seq(
    // show full stack trace (-oF) of failed tests and duration of tests (-oD)
    Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest, "-oDF"),
    // Test / testOptions += Tests.Argument(TestFrameworks.ScalaTest,"-S","-2582694989510866987"),
    Test / logBuffered := false,
    skip / publish := true
  ) ++ settings

  lazy val prodSettings: Seq[Setting[_]] = settings

  lazy val appSettings: Seq[Setting[_]] = prodSettings ++ Vector(
    // gives us the 'universal' directory in build artifacts
    Compile / unmanagedResourceDirectories += baseDirectory.value / "src" / "universal",
    Universal / mappings += {
      // 1. Define the Logback file you want to be dynamic (e.g., logback.xml)
      val logbackFile = (Compile / resourceDirectory).value / "logback.xml"

      // 2. Map the Logback file to the application's 'conf' directory
      // The 'Universal' setting is inherited by most other package types (Debian, RPM, etc.)
      logbackFile -> "conf/logback.xml"
    },
    bashScriptExtraDefines += """addJava "-Dlogback.configurationFile=$app_home/../conf/logback.xml""""
  )

  lazy val dockerSettings: Seq[Setting[_]] = {
    Vector(
      // https://sbt-native-packager.readthedocs.io/en/latest/formats/docker.html
      dockerBaseImage := "eclipse-temurin:21",
      dockerRepository := Some("bitcoinscala"),
      Docker / daemonUser := "bitcoin-s",
      // needed for umbrel environment, container uids and host uids must matchup so we can
      // properly write to volumes on the host machine
      // see: https://medium.com/@mccode/understanding-how-uid-and-gid-work-in-docker-containers-c37a01d01cf
      // Docker / daemonUserUid := Some("1000"),
      Docker / packageName := packageName.value,
      Docker / version := version.value,
      // add a default exposed volume of /bitcoin-s so we can always write data here
      dockerExposedVolumes += "/bitcoin-s",
      dockerUpdateLatest := DynVer.isSnapshot
    )
  }

  // See https://softwaremill.com/how-to-build-multi-platform-docker-image-with-sbt-and-docker-buildx/
  lazy val ensureDockerBuildx =
    taskKey[Unit]("Ensure that docker buildx configuration exists")

  lazy val dockerBuildWithBuildx =
    taskKey[Unit]("Build docker images using buildx")

  /** These settings are needed to produce docker images across different chip
    * architectures such as amd64 and arm64
    * @see
    *   https://softwaremill.com/how-to-build-multi-platform-docker-image-with-sbt-and-docker-buildx/
    */
  lazy val dockerBuildxSettings = {
    Seq(
      ensureDockerBuildx := {
        if (Process("docker buildx inspect multi-arch-builder").! == 1) {
          Process("docker buildx create --use --name multi-arch-builder",
                  baseDirectory.value).!
        }
      },
      dockerBuildWithBuildx := {
        streams.value.log("Building and pushing image with Buildx")
        dockerAliases.value.foreach { alias =>
          // issue the command below in to the terminal in the same directory that
          // our sbt plugin generates the docker file.
          // if you want to reproduce the docker file, run docker:stage
          // in your sbt terminal and you should find it in target/docker/stage/
          val cmd =
            "docker buildx build --platform=linux/amd64,linux/arm64 --push -t " +
              alias + " ."
          val dockerFileDir =
            baseDirectory.value / "target" / "docker" / "stage"
          Process(cmd, dockerFileDir).!
        }
      },
      Docker / publish := Def
        .sequential(
          Docker / publishLocal,
          ensureDockerBuildx,
          dockerBuildWithBuildx
        )
        .value
    )
  }

  lazy val binariesPath = {
    val base = Paths.get(Properties.userHome, ".bitcoin-s", "binaries")
    if (EnvUtil.isLinux) {
      base
    } else if (EnvUtil.isMac) {
      // migration code to use proper location on mac
      val full = Paths
        .get(Properties.userHome)
        .resolve("Library")
        .resolve("Application Support")
        .resolve("bitcoin-s")
        .resolve("binaries")
      if (Files.exists(full)) {
        full
      } else {
        if (Files.exists(base)) {
          // just use old directory for now
          // we will eventually migrate this in the future
          base
        } else {
          // fresh install, so use the proper spot
          Files.createDirectories(full)
          full
        }
      }
    } else if (EnvUtil.isWindows) {
      // windows
      base
    } else {
      sys.error(s"Unsupported os=${EnvUtil.osName}")
    }
  }

  lazy val cryptoJlinkIgnore = {
    Vector(
      "org.bouncycastle" -> "junit.framework"
    ) // bouncy castle 1.74 requires junit as a transitive dep
  }

  lazy val dbCommonsJlinkIgnore = {
    // we don't use android
    Vector(
      "org.flywaydb.core.api.android" -> "android.content",
      "org.flywaydb.core.internal.logging.android" -> "android.util",
      "org.flywaydb.core.internal.resource.android" -> "android.content.res",
      "org.flywaydb.core.internal.scanner.android" -> "android.content",
      "org.flywaydb.core.internal.scanner.android" -> "android.content.pm",
      "org.flywaydb.core.internal.scanner.android" -> "android.content.res",
      "org.flywaydb.core.internal.scanner.android" -> "dalvik.system",
      // we don't use hibernate
      "com.zaxxer.hikari.hibernate" -> "org.hibernate",
      // we don't ship with support for any aws products
      "org.flywaydb.core.internal.resource.s3" -> "software.amazon.awssdk.awscore.exception",
      "org.flywaydb.core.internal.resource.s3" -> "software.amazon.awssdk.core",
      "org.flywaydb.core.internal.resource.s3" -> "software.amazon.awssdk.services.s3",
      "org.flywaydb.core.internal.resource.s3" -> "software.amazon.awssdk.services.s3.model",
      "org.flywaydb.core.internal.scanner.cloud.s3" -> "software.amazon.awssdk.core.exception",
      "org.flywaydb.core.internal.scanner.cloud.s3" -> "software.amazon.awssdk.services.s3",
      "org.flywaydb.core.internal.scanner.cloud.s3" -> "software.amazon.awssdk.services.s3.model",
      "org.flywaydb.core.api.configuration" -> "software.amazon.awssdk.services.s3",
      "org.flywaydb.core.internal.configuration" -> "org.apache.commons.text.similarity",
      // we don't use oracle database products
      "org.flywaydb.core.internal.database.oracle" -> "oracle.jdbc",
      // we don't use jboss
      "org.flywaydb.core.internal.scanner.classpath.jboss" -> "org.jboss.vfs",
      "org.flywaydb.core.internal.logging.log4j2" -> "org.apache.logging.log4j",
      "slick.jdbc" -> "javax.xml.bind",
      "com.zaxxer.hikari.metrics.prometheus" -> "io.prometheus.client",
      "com.zaxxer.hikari.util" -> "javassist",
      "com.zaxxer.hikari.util" -> "javassist.bytecode",
      // postgres requires this weird waffle dep
      "waffle.jaas" -> "java.security.acl",
      // no native image support for now
      // https://github.com/xerial/sqlite-jdbc/commit/6f426839c56f3924be6cad8920d9192400a37d5f#diff-b335630551682c19a781afebcf4d07bf978fb1f8ac04c6bf87428ed5106870f5R117
      "org.sqlite.nativeimage" -> "org.graalvm.nativeimage.hosted",
      // we use slf4j, not apache commons so ignore it
      "org.flywaydb.core.internal.logging.apachecommons" -> "org.apache.commons.logging",
      // flyway 13.5.0 added an optional Jackson 3.x (tools.jackson) based
      // config resolver; we don't use Flyway's placeholder/config resolvers
      // feature and only carry classic com.fasterxml.jackson 2.x
      "org.flywaydb.core.api.configuration" -> "tools.jackson.databind",
      "org.flywaydb.core.extensibility" -> "tools.jackson.databind",
      "org.flywaydb.core.internal.configuration.resolvers" -> "tools.jackson.core",
      "org.flywaydb.core.internal.configuration.resolvers" -> "tools.jackson.databind",
      "org.flywaydb.core.internal.configuration.resolvers" -> "tools.jackson.databind.cfg",
      "org.flywaydb.core.internal.configuration.resolvers" -> "tools.jackson.databind.exc"
    )
  }

  lazy val loggingJlinkIgnore = {
    Vector(
      "ch.qos.logback.core.net" -> "javax.mail",
      "ch.qos.logback.core.net" -> "javax.mail.internet",
      "ch.qos.logback.core" -> "org.jline.jansi",
      "org.apache.log4j.jmx" -> "com.sun.jdmk.comm",
      "ch.qos.logback.classic" -> "jakarta.servlet.http",
      "ch.qos.logback.classic.helpers" -> "jakarta.servlet",
      "ch.qos.logback.classic.helpers" -> "jakarta.servlet.http",
      "ch.qos.logback.classic.selector.servlet" -> "jakarta.servlet",
      "ch.qos.logback.classic.servlet" -> "jakarta.servlet",
      "ch.qos.logback.core.net" -> "jakarta.mail",
      "ch.qos.logback.core.net" -> "jakarta.mail.internet",
      "ch.qos.logback.core.status" -> "jakarta.servlet",
      "ch.qos.logback.core.status" -> "jakarta.servlet.http",
      // commons-logging 1.4.0 added an optional Jakarta Servlet adapter;
      // we don't use it
      "org.apache.commons.logging.jakarta" -> "jakarta.servlet"
    )
  }

  /** Micrometer exposes many optional binders/integrations (AspectJ, servlet,
    * Kafka, JPA, Mongo, OkHttp, Jetty, etc). bitcoin-s does not enable those
    * binders at runtime; we only need Micrometer classes to satisfy optional
    * references pulled in during jdeps static analysis. Ignoring these missing
    * packages is safe for our packaged apps.
    */
  private val micrometerJlinkIgnore = {
    Vector(
      // reactor-core has optional Micrometer hooks; we do not enable those
      // metrics integrations in bitcoin-s server/oracle-server runtimes
      "reactor.core.publisher" -> "io.micrometer",
      "reactor.core.scheduler" -> "io.micrometer",
      "reactor.util" -> "io.micrometer",
      "reactor.util.context" -> "io.micrometer.context",
      "io.micrometer.common.annotation" -> "org.aspectj",
      "io.micrometer.core.aop" -> "org.aspectj",
      "io.micrometer.observation.aop" -> "org.aspectj",
      "io.micrometer.core.instrument.binder.cache" -> "javax.cache",
      "io.micrometer.core.instrument.binder.cache" -> "net.sf.ehcache",
      // micrometer-core 1.18.0 added an optional Hazelcast cache binder
      "io.micrometer.core.instrument.binder.cache" -> "com.hazelcast.config",
      "io.micrometer.core.instrument.binder.db" -> "org.jooq",
      "io.micrometer.core.instrument.binder.http" -> "jakarta.servlet",
      "io.micrometer.core.instrument.binder.httpcomponents" -> "org.apache.http",
      "io.micrometer.core.instrument.binder.httpcomponents.hc5" -> "org.apache.hc",
      "io.micrometer.core.instrument.binder.hystrix" -> "com.netflix.hystrix",
      "io.micrometer.core.instrument.binder.hystrix" -> "rx",
      "io.micrometer.core.instrument.binder.jersey" -> "org.glassfish.jersey",
      "io.micrometer.core.instrument.binder.jetty" -> "org.eclipse.jetty",
      "io.micrometer.core.instrument.binder.jpa" -> "javax.persistence",
      "io.micrometer.core.instrument.binder.jpa" -> "org.hibernate",
      "io.micrometer.core.instrument.binder.kafka" -> "org.apache.kafka",
      "io.micrometer.core.instrument.binder.netty4" -> "io.netty.channel",
      "io.micrometer.core.instrument.binder.logging" -> "org.apache.logging.log4j.core",
      "io.micrometer.core.instrument.binder.mongodb" -> "com.mongodb",
      "io.micrometer.core.instrument.binder.mongodb" -> "org.bson",
      "io.micrometer.core.instrument.binder.okhttp3" -> "okhttp3",
      "io.micrometer.core.instrument.binder.tomcat" -> "org.apache.catalina",
      "io.micrometer.core.instrument.kotlin" -> "io.grpc.kotlin",
      "io.micrometer.core.instrument.kotlin" -> "kotlin",
      "io.micrometer.core.instrument.kotlin" -> "kotlinx.coroutines",
      "io.micrometer.core.ipc.http" -> "okhttp3",
      // micrometer-core 1.17.0 started referencing LatencyUtils' pause
      // detector directly; it's an optional histogram dependency we don't use
      "io.micrometer.core.instrument" -> "org.LatencyUtils"
    )
  }

  /** Needed for waffle-jna "3.4.0" I tried just adding javax.annotation as a
    * transitive dependency but couldn't get the build to work, unsure why so
    * just ignore the dependencies for now as waffle-jna is only relevant on
    * windows
    * @see
    *   https://github.com/bitcoin-s/bitcoin-s/pull/5571
    */
  private val byteBuddyJlinkIgnore = {
    Vector(
      "net.bytebuddy" -> "org.objectweb.asm",
      "net.bytebuddy.agent.utility.nullability" -> "javax.annotation",
      "net.bytebuddy.agent.utility.nullability" -> "javax.annotation.meta",
      "net.bytebuddy.asm" -> "javax.annotation",
      "net.bytebuddy.asm" -> "org.objectweb.asm",
      "net.bytebuddy.description" -> "javax.annotation",
      "net.bytebuddy.description" -> "org.objectweb.asm",
      "net.bytebuddy.description.field" -> "javax.annotation",
      "net.bytebuddy.description.method" -> "javax.annotation",
      "net.bytebuddy.description.method" -> "org.objectweb.asm",
      "net.bytebuddy.description.modifier" -> "org.objectweb.asm",
      "net.bytebuddy.description.type" -> "javax.annotation",
      "net.bytebuddy.description.type" -> "org.objectweb.asm",
      "net.bytebuddy.dynamic" -> "javax.annotation",
      "net.bytebuddy.dynamic" -> "org.objectweb.asm",
      "net.bytebuddy.dynamic.scaffold" -> "javax.annotation",
      "net.bytebuddy.dynamic.scaffold" -> "org.objectweb.asm",
      "net.bytebuddy.dynamic.scaffold.inline" -> "javax.annotation",
      "net.bytebuddy.dynamic.scaffold.inline" -> "org.objectweb.asm",
      "net.bytebuddy.dynamic.scaffold.subclass" -> "org.objectweb.asm",
      "net.bytebuddy.implementation" -> "javax.annotation",
      "net.bytebuddy.implementation" -> "org.objectweb.asm",
      "net.bytebuddy.implementation.auxiliary" -> "org.objectweb.asm",
      "net.bytebuddy.implementation.bind.annotation" -> "org.objectweb.asm",
      "net.bytebuddy.implementation.bytecode.assign.primitive" -> "org.objectweb.asm",
      "net.bytebuddy.implementation.bytecode.collection" -> "org.objectweb.asm",
      "net.bytebuddy.implementation.bytecode.member" -> "org.objectweb.asm",
      "net.bytebuddy.matcher" -> "org.objectweb.asm",
      "net.bytebuddy.pool" -> "javax.annotation",
      "net.bytebuddy.pool" -> "org.objectweb.asm",
      "net.bytebuddy.utility" -> "org.objectweb.asm",
      "net.bytebuddy.utility.dispatcher" -> "org.objectweb.asm",
      "net.bytebuddy.utility.nullability" -> "javax.annotation",
      "net.bytebuddy.utility.nullability" -> "javax.annotation.meta",
      // blockhound 1.0.17.RELEASE started referencing byte-buddy's shaded
      // ASM classes; byte-buddy is not on the runtime classpath, so ignore it
      "reactor.blockhound" -> "net.bytebuddy.jar.asm"
    )
  }

  /** Netty includes optional Graal substitution annotation references for
    * native image support. We do not ship native-image classes in our JVM
    * runtimes, so these missing packages are safe to ignore for jlink static
    * analysis.
    */
  private val nettySvmJlinkIgnore = {
    Vector(
      "io.grpc.netty.shaded.io.netty.util" -> "com.oracle.svm.core.annotate",
      "io.grpc.netty.shaded.io.netty.util.internal.svm" -> "com.oracle.svm.core.annotate",
      "io.netty.util" -> "com.oracle.svm.core.annotate",
      "io.netty.util.internal.svm" -> "com.oracle.svm.core.annotate",
      // newer shaded grpc netty references an optional certificate testing
      // package that is not shipped in the shaded jar
      "io.grpc.netty.shaded.io.netty.handler.ssl.util" -> "io.grpc.netty.shaded.io.netty.pkitesting"
    )
  }

  private val monixJlinkIgnore = {
    Vector(
      "monix.execution.misc" -> "scala.tools.nsc",
      "monix.execution.atomic.internal" -> "scala.tools.nsc"
    )
  }

  lazy val oracleServerJlinkIgnore = {
    val oracleServerIgnore = Vector(
      "java.xml" -> "java.activation",
      "com.github.benmanes.caffeine" -> "javax.annotation",
      "com.github.benmanes.caffeine.cache" -> "javax.annotation",
      "com.github.benmanes.caffeine.cache.stats" -> "javax.annotation",
      // optional
      "org.codehaus.janino" -> "org.apache.tools.ant"
    )
      .++(loggingJlinkIgnore)
      .++(micrometerJlinkIgnore)
      .++(dbCommonsJlinkIgnore)
      .++(cryptoJlinkIgnore)
      .++(byteBuddyJlinkIgnore)
      .++(nettySvmJlinkIgnore)
      .++(monixJlinkIgnore)
    JlinkIgnore.byPackagePrefix(oracleServerIgnore: _*)
  }

  lazy val appServerJlinkIgnore = {

    val appServerIgnore = loggingJlinkIgnore
      .++(micrometerJlinkIgnore)
      .++(dbCommonsJlinkIgnore)
      .++(cryptoJlinkIgnore)
      .++(byteBuddyJlinkIgnore)
      .++(nettySvmJlinkIgnore)
      .++(monixJlinkIgnore)
      .++(
        Vector(
          // https://github.com/janino-compiler/janino/blob/f6bb39d3137ad2e99b41ecc48aaaf8ab2644bd1c/janino/pom.xml#L37
          "org.codehaus.janino" -> "org.apache.tools.ant",
          "com.github.benmanes.caffeine" -> "javax.annotation",
          "com.github.benmanes.caffeine.cache" -> "javax.annotation",
          "com.github.benmanes.caffeine.cache.stats" -> "javax.annotation"
        ))
    JlinkIgnore.byPackagePrefix(appServerIgnore: _*)
  }

  lazy val cliJlinkIgnore = {
    val cliIgnore = Vector(
      "scala.meta.internal.svm_subs" -> "com.oracle.svm.core.annotate",
      // pekko 2.0 streams reference optional zstd compression and jspecify
      // nullability annotations that are not on the cli classpath
      "org.apache.pekko.stream.impl.io.compression" -> "com.github.luben.zstd",
      "org.apache.pekko.stream.javadsl" -> "org.jspecify.annotations"
    ).++(cryptoJlinkIgnore)
      .++(loggingJlinkIgnore)

    JlinkIgnore.byPackagePrefix(cliIgnore: _*)
  }

  lazy val cliGrpcJlinkIgnore = {
    // bitcoin-s-cli-grpc pulls in the gRPC client stack (shaded netty) on top
    // of what the cli needs
    val cliGrpcIgnore = loggingJlinkIgnore
      .++(cryptoJlinkIgnore)
      .++(nettySvmJlinkIgnore)
      .++(Vector(
        "scala.meta.internal.svm_subs" -> "com.oracle.svm.core.annotate",
        "org.apache.pekko.stream.impl.io.compression" -> "com.github.luben.zstd",
        "org.apache.pekko.stream.javadsl" -> "org.jspecify.annotations",
        "org.codehaus.janino" -> "org.apache.tools.ant",
        // optional compression, tls and logging backends of grpc's shaded netty
        "io.grpc.netty.shaded" -> "com.aayushatharva.brotli4j",
        "io.grpc.netty.shaded" -> "com.github.luben.zstd",
        "io.grpc.netty.shaded" -> "com.jcraft.jzlib",
        "io.grpc.netty.shaded" -> "com.ning.compress",
        "io.grpc.netty.shaded" -> "lzma.sdk",
        "io.grpc.netty.shaded" -> "net.jpountz",
        "io.grpc.netty.shaded" -> "org.conscrypt",
        "io.grpc.netty.shaded" -> "org.jetbrains.annotations",
        "io.grpc.netty.shaded" -> "reactor.blockhound",
        "io.grpc.netty.shaded" -> "org.apache.commons.logging",
        "io.grpc.netty.shaded" -> "org.apache.log4j",
        "io.grpc.netty.shaded" -> "org.apache.logging.log4j",
        "io.grpc.netty.shaded" -> "org.bouncycastle"
      ))

    JlinkIgnore.byPackagePrefix(cliGrpcIgnore: _*)
  }

  def buildPackageName(packageName: String): String = {
    val osName = getSimpleOSName
    val split = packageName.split("-")
    val versionIdx = split.zipWithIndex.find(_._1.count(_ == '.') > 1).get._2
    val insertedOSName = split.take(versionIdx) ++ Vector(osName)
    if (isRelease) {
      // bitcoin-s-server-linux-1.9.3-1-60bfd603-SNAPSHOT.zip -> bitcoin-s-server-linux-1.9.3.zip
      insertedOSName.mkString("-") ++ "-" ++ split(versionIdx)
    } else {
      // bitcoin-s-server-1.9.2-1-59aaf330-20220616-1614-SNAPSHOT -> bitcoin-s-server-linux-1.9.2-1-59aaf330-20220616-1614-SNAPSHOT
      // bitcoin-s-cli-1.9.2-1-59aaf330-20220616-1614-SNAPSHOT.zip -> bitcoin-s-cli-linux-1.9.2-1-59aaf330-20220616-1614-SNAPSHOT.zip
      (insertedOSName ++ split.drop(versionIdx)).mkString("-")
    }
  }

  /** @see https://github.com/sbt/sbt-dynver#detail */
  def isRelease: Boolean = {
    DynVer.isVersionStable && !DynVer.isSnapshot
  }

  private def getSimpleOSName: String = {
    if (Properties.isWin) {
      "windows"
    } else if (Properties.isMac) {
      // the zips bundle a jlink'd JRE for the build machine's architecture,
      // so the intel and apple silicon builds need different names
      if (System.getProperty("os.arch") == "aarch64") "mac-arm64"
      else "mac-x86_64"
    } else if (Properties.isLinux) {
      "linux"
    } else {
      "unknown-os"
    }
  }
}
