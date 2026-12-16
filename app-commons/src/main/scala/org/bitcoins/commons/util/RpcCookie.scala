package org.bitcoins.commons.util

import scodec.bits.ByteVector

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{
  FileSystems,
  Files,
  Path,
  StandardCopyOption,
  StandardOpenOption
}
import java.security.SecureRandom
import scala.util.Try

/** Cookie authentication for the RPC servers, as Bitcoin Core does it.
  *
  * A server with no password configured generates a random one at startup and
  * writes it to a cookie file in its datadir as `bitcoins:<password>`, readable
  * only by its owner. Local clients read the password from that file, so any
  * user who can read the datadir can use the server and nobody else can. The
  * server deletes the file when it stops, and a new password is generated on
  * every start.
  *
  * The file's contents work as a curl `--user` argument.
  */
object RpcCookie extends BitcoinSLogger {

  /** The user name in the cookie file. The servers don't check it. */
  val user: String = "bitcoins"

  /** The wallet server's cookie file name, in the base datadir */
  val serverFileName: String = ".cookie"

  /** The oracle server's cookie file name, in the base datadir */
  val oracleServerFileName: String = ".oracle_cookie"

  private val passwordBytes: Int = 32

  /** The configured password, or if it is empty, a generated password written
    * to a new cookie file at `cookiePath`. Returns the password and whether a
    * cookie was written, in which case the server should [[delete]] it when it
    * stops.
    */
  def passwordOrCookie(
      configured: String,
      cookiePath: Path): (String, Boolean) = {
    if (configured.nonEmpty) {
      (configured, false)
    } else {
      val password = write(cookiePath)
      logger.info(
        s"No RPC password configured, generated one in the cookie file $cookiePath")
      (password, true)
    }
  }

  /** Generates a password and writes it to `cookiePath`, replacing any old
    * cookie. Returns the password.
    */
  def write(cookiePath: Path): String = {
    val bytes = new Array[Byte](passwordBytes)
    new SecureRandom().nextBytes(bytes)
    val password = ByteVector(bytes).toHex
    val absolute = cookiePath.toAbsolutePath
    Option(absolute.getParent).foreach(Files.createDirectories(_))
    // Write to a temporary file created with owner-only permissions, then
    // rename it, so the password is never readable by others and a client
    // never reads a half-written cookie
    val tmp = absolute.resolveSibling(absolute.getFileName.toString + ".tmp")
    Files.deleteIfExists(tmp)
    if (isPosix) {
      Files.createFile(tmp,
                       PosixFilePermissions.asFileAttribute(
                         PosixFilePermissions.fromString("rw-------")))
    } else {
      Files.createFile(tmp)
    }
    Files.write(tmp,
                s"$user:$password".getBytes(StandardCharsets.UTF_8),
                StandardOpenOption.TRUNCATE_EXISTING)
    Files.move(tmp,
               absolute,
               StandardCopyOption.REPLACE_EXISTING,
               StandardCopyOption.ATOMIC_MOVE)
    password
  }

  /** The password in the cookie file at `cookiePath` */
  def readPassword(cookiePath: Path): Try[String] = Try {
    val contents =
      new String(Files.readAllBytes(cookiePath), StandardCharsets.UTF_8).trim
    contents.indexOf(':') match {
      case -1 =>
        throw new IllegalArgumentException(
          s"Malformed cookie file $cookiePath, expected user:password")
      case i => contents.substring(i + 1)
    }
  }

  /** Deletes the cookie file at `cookiePath`, if it exists */
  def delete(cookiePath: Path): Unit = {
    Try(Files.deleteIfExists(cookiePath)).failed.foreach { err =>
      logger.warn(s"Could not delete the cookie file $cookiePath", err)
    }
  }

  private def isPosix: Boolean =
    FileSystems.getDefault.supportedFileAttributeViews().contains("posix")
}
