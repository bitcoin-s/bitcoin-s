import java.nio.file.Files
import java.security.MessageDigest
import scala.collection.JavaConverters._
import scala.concurrent.duration.DurationInt
import scala.concurrent.{Await, Future, Promise}
import scala.util.Properties

name := "bitcoin-s-bitcoind-rpc"

libraryDependencies ++= Deps.bitcoindRpc

CommonSettings.prodSettings

TaskKeys.downloadBitcoind := {
  val logger = streams.value.log
  import scala.sys.process._

  val binaryDir = CommonSettings.binariesPath.resolve("bitcoind")

  if (Files.notExists(binaryDir)) {
    logger.info(s"Creating directory for bitcoind binaries: $binaryDir")
    Files.createDirectories(binaryDir)
  }

  val versions =
    List("31.3", "30.5", "29.5")

  logger.debug(
    s"(Maybe) downloading Bitcoin Core binaries for versions: ${versions.mkString(",")}")

  def isAarch64: Boolean = {
    System.getProperty("os.arch") == "aarch64"
  }

  def getPlatformAndSuffix(version: String): (String, String) = {
    if (Properties.isLinux) ("x86_64-linux-gnu", "tar.gz")
    else if (Properties.isMac) {
      if (versions.contains(version)) {
        if (isAarch64)
          ("arm64-apple-darwin", "tar.gz")
        else ("x86_64-apple-darwin", "tar.gz")
      } else ("osx64", "tar.gz")
    } else if (Properties.isWin) ("win64", "zip")
    else sys.error(s"Unsupported OS: ${Properties.osName}")
  }

  implicit val ec = scala.concurrent.ExecutionContext.global
  val downloads = Future.traverse(versions) { version =>
    val (platform, suffix) = getPlatformAndSuffix(version)
    val archiveLocation = binaryDir resolve s"$version.$suffix"
    val location =
      if (version.init.endsWith("rc")) { // if it is a release candidate
        val (base, rc) = version.splitAt(version.length - 3)
        s"https://bitcoincore.org/bin/bitcoin-core-$base/test.$rc/bitcoin-$version-$platform.$suffix"
      } else
        s"https://bitcoincore.org/bin/bitcoin-core-$version/bitcoin-$version-$platform.$suffix"

    val expectedEndLocation = binaryDir resolve s"bitcoin-$version"

    if (
      Files
        .list(binaryDir)
        .iterator
        .asScala
        .map(_.toString)
        .exists(expectedEndLocation.toString.startsWith(_))
    ) {
      logger.debug(
        s"Directory $expectedEndLocation already exists, skipping download of version $version")
      Future.unit
    } else {
      // copy of FutureUtil.makeAsync
      def makeAsync(func: () => Unit): Future[Unit] = {
        val resultP = Promise[Unit]()

        ec.execute { () =>
          val result: Unit = func()
          resultP.success(result)
        }

        resultP.future
      }

      makeAsync { () =>
        logger.info(
          s"Downloading bitcoind version $version from location: $location")
        logger.info(s"Placing the file in $archiveLocation")
        val downloadCommand = url(location) #> archiveLocation.toFile
        downloadCommand.!!

        val bytes = Files.readAllBytes(archiveLocation)
        val hash = MessageDigest
          .getInstance("SHA-256")
          .digest(bytes)
          .map("%02x" format _)
          .mkString

        val expectedHash =
          if (Properties.isLinux)
            Map(
              "29.5" -> "09a6d539c32186efc1dbda8808a70be35b8f0b44632cb51c77181d6caa0bd791",
              "30.5" -> "593de13690ea3ef15e7ac3a695cc60ca9c2d576a184aeec69c69f458c7707568",
              "31.3" -> "864a06a5106e437a1b87b3c048cd7f14ee6140555262aae9d0e9e3b7bea87568"
            )
          else if (Properties.isMac)
            Map(
              "29.5" -> (if (isAarch64)
                           "3bef18d92a297f1728ae893d13227539d9226132ac764467847e268280e643b3"
                         else
                           "ac42a4e8b8d6a983035a21982ce507ae5a1e3741beebfc58925bcf15146db529"),
              "30.5" -> (if (isAarch64)
                           "4c69d3519af2dafe94b695a8c128dd7756a8ded73799fae609085f2e4aeb5a9e"
                         else
                           "02b315c0eac29b2a0e677d232579f5a49ba9b48c55d1c7e4266530223bb2f463"),
              "31.3" -> (if (isAarch64)
                           "f932dcdf49c8ec7620551c297ea273c2a67da696c9a06743905fe0372780b7a0"
                         else
                           "8b1a32bc5aa1cf37ee12ee5417b367fd34c420aadcf934994aa96396adab6187")
            )
          else if (Properties.isWin)
            Map(
              "29.5" -> "814052442b6f688833b71829896c4c5a515a257651e174436b3c0dab3027898d",
              "30.5" -> "e6434a42bbc353e8b23d5251aa6bee746e44ed9b792260bfad6108677313c3c0",
              "31.3" -> "c6f1e81aa74ada6d0c1905dd1956d2dbe9a801d9fb41dcd05ace3c930c79f92f"
            )
          else sys.error(s"Unsupported OS: ${Properties.osName}")

        val success = hash.equalsIgnoreCase(expectedHash(version))
        if (success) {
          logger.info(s"Download complete and verified, unzipping result")
          val cmds = Vector(
            "tar",
            "-xzf",
            archiveLocation.toString,
            "--directory",
            binaryDir.toString
          )
          // val extractCommand = s"""tar -xzf \"$archiveLocation\" --directory \"$binaryDir\""""
          logger.info(s"Extracting archive with command: $cmds")
          cmds.!!
        } else {
          Files.deleteIfExists(expectedEndLocation)
          logger.error(
            s"Downloaded invalid version of bitcoind v$version, got $hash, expected ${expectedHash(version)}")
        }

        logger.info(s"Deleting archive")
        Files.delete(archiveLocation)

        if (!success)
          throw new RuntimeException(s"Failed to download bitcoind v$version")
      }

    }
  }

  // timeout if we cannot download in 5 minutes
  Await.result(downloads, 2.minutes)
}
