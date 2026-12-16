package org.bitcoins.commons.util

import org.bitcoins.testkitcore.util.BitcoinSUnitTest

import java.nio.charset.StandardCharsets
import java.nio.file.attribute.PosixFilePermission
import java.nio.file.{FileSystems, Files, Path}
import scala.jdk.CollectionConverters.*

class RpcCookieTest extends BitcoinSUnitTest {

  behavior of "RpcCookie"

  private def tmpCookiePath(): Path =
    Files.createTempDirectory("rpc-cookie").resolve(RpcCookie.serverFileName)

  it must "use the configured password without writing a cookie" in {
    val path = tmpCookiePath()
    val (password, wrote) =
      RpcCookie.passwordOrCookie(configured = "topsecret", cookiePath = path)
    assert(password == "topsecret")
    assert(!wrote)
    assert(!Files.exists(path))
  }

  it must "generate a password in a cookie file when none is configured" in {
    val path = tmpCookiePath()
    val (password, wrote) =
      RpcCookie.passwordOrCookie(configured = "", cookiePath = path)
    assert(wrote)
    assert(password.length == 64)
    val contents =
      new String(Files.readAllBytes(path), StandardCharsets.UTF_8)
    assert(contents == s"${RpcCookie.user}:$password")
    assert(RpcCookie.readPassword(path).get == password)
    assert(!Files.exists(path.resolveSibling(s"${path.getFileName}.tmp")))
  }

  it must "make the cookie file readable only by its owner" in {
    assume(
      FileSystems.getDefault.supportedFileAttributeViews().contains("posix"))
    val path = tmpCookiePath()
    RpcCookie.write(path)
    val perms = Files.getPosixFilePermissions(path).asScala.toSet
    assert(
      perms == Set(PosixFilePermission.OWNER_READ,
                   PosixFilePermission.OWNER_WRITE))
  }

  it must "generate a new password on every write, replacing the old cookie" in {
    val path = tmpCookiePath()
    val first = RpcCookie.write(path)
    val second = RpcCookie.write(path)
    assert(first != second)
    assert(RpcCookie.readPassword(path).get == second)
  }

  it must "delete the cookie file" in {
    val path = tmpCookiePath()
    RpcCookie.write(path)
    RpcCookie.delete(path)
    assert(!Files.exists(path))
    // deleting a missing cookie is fine
    RpcCookie.delete(path)
    succeed
  }

  it must "fail to read a missing or malformed cookie file" in {
    val path = tmpCookiePath()
    assert(RpcCookie.readPassword(path).isFailure)
    Files.write(path, "no-colon".getBytes(StandardCharsets.UTF_8))
    assert(RpcCookie.readPassword(path).isFailure)
  }
}
