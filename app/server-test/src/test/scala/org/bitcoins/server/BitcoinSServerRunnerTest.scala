package org.bitcoins.server

import org.apache.pekko.actor.ActorSystem
import org.bitcoins.commons.util.{RpcCookie, ServerArgParser}
import org.bitcoins.server.routes.BitcoinSServerRunner
import org.bitcoins.testkit.util.BitcoinSAsyncTest

import java.nio.file.{Files, Path}
import scala.concurrent.Future

class BitcoinSServerRunnerTest extends BitcoinSAsyncTest {

  behavior of "BitcoinSServerRunner"

  /** A server that only sets up its RPC password */
  private class TestRunner(configured: String, cookiePath: Path)(implicit
      override val system: ActorSystem)
      extends BitcoinSServerRunner[String] {

    override protected val serverArgParser: ServerArgParser =
      ServerArgParser(Vector.empty)

    override def start(): Future[String] = Future.successful(
      initRpcPassword(configured = configured, cookiePath = cookiePath))

    override def stop(): Future[String] = {
      deleteRpcCookie()
      Future.successful("")
    }
  }

  private def tmpCookiePath(): Path =
    Files.createTempDirectory("runner-cookie").resolve(RpcCookie.serverFileName)

  it must "write a cookie on start and delete it on stop" in {
    val path = tmpCookiePath()
    val runner = new TestRunner(configured = "", cookiePath = path)
    for {
      password <- runner.start()
      _ = assert(RpcCookie.readPassword(path).get == password)
      _ <- runner.stop()
    } yield assert(!Files.exists(path))
  }

  it must "leave another server's cookie alone when a password is configured" in {
    val path = tmpCookiePath()
    val other = RpcCookie.write(path)
    val runner = new TestRunner(configured = "topsecret", cookiePath = path)
    for {
      password <- runner.start()
      _ = assert(password == "topsecret")
      _ <- runner.stop()
    } yield assert(RpcCookie.readPassword(path).get == other)
  }

  it must "leave another server's cookie alone when stopped before starting" in {
    val path = tmpCookiePath()
    val other = RpcCookie.write(path)
    val runner = new TestRunner(configured = "", cookiePath = path)
    runner.stop().map { _ =>
      assert(RpcCookie.readPassword(path).get == other)
    }
  }
}
