package org.bitcoins.server.routes

import org.apache.pekko.actor.ActorSystem
import org.bitcoins.commons.util.{BitcoinSLogger, RpcCookie, ServerArgParser}
import org.bitcoins.core.util.{EnvUtil, StartStopAsync}

import java.nio.file.Path
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.{ExecutionContext, Future}

trait BitcoinSRunner[T] extends StartStopAsync[T] with BitcoinSLogger {

  implicit def system: ActorSystem

  implicit lazy val ec: ExecutionContext = system.dispatcher

  // start everything!
  final def run(): Future[T] = {

    // We need to set the system property before any logger instances
    // are in instantiated. If we don't do this, we will not log to
    // the correct location
    // see: https://github.com/bitcoin-s/bitcoin-s/issues/2496
    // System.setProperty("bitcoins.log.location", usedDir.toAbsolutePath.toString)

    logger.info(
      s"version=${EnvUtil.getVersion} jdkVersion=${EnvUtil.getJdkVersion}"
    )

    // logger.info(s"using directory ${usedDir.toAbsolutePath.toString}")
    val runner: Future[T] = start()
    runner.failed.foreach { err =>
      logger.error(s"Failed to startup server!", err)
    }(using scala.concurrent.ExecutionContext.Implicits.global)

    runner
  }

  /** [[run]], but exit the JVM with status 1 if startup fails. For the main
    * method of an application, so that a server that failed to start (for
    * example, because its gRPC server couldn't bind) stops instead of running
    * half started.
    */
  final def runOrExit(): Future[T] = {
    val runner = run()
    runner.failed.foreach { _ =>
      // run() has logged the error
      sys.exit(1)
    }(using scala.concurrent.ExecutionContext.Implicits.global)
    runner
  }
}

trait BitcoinSServerRunner[T] extends BitcoinSRunner[T] {
  protected def serverArgParser: ServerArgParser

  /** The cookie file this server wrote, if it has written one. Empty when a
    * password is configured, or when the server stops before it got as far as
    * generating a password. We must not delete a cookie file in those cases, as
    * it isn't ours: another server using the same datadir may have written it.
    */
  private val writtenCookieOpt: AtomicReference[Option[Path]] =
    new AtomicReference(None)

  /** The password clients must authenticate with: `configured`, or if that is
    * empty, one generated in a cookie file at `cookiePath`. Call
    * [[deleteRpcCookie]] when the server stops.
    */
  protected def initRpcPassword(
      configured: String,
      cookiePath: Path): String = {
    val (password, wroteCookie) =
      RpcCookie.passwordOrCookie(configured = configured,
                                 cookiePath = cookiePath)
    if (wroteCookie) writtenCookieOpt.set(Some(cookiePath))
    password
  }

  /** Deletes the cookie file if [[initRpcPassword]] wrote one */
  protected def deleteRpcCookie(): Unit = {
    writtenCookieOpt.getAndSet(None).foreach(RpcCookie.delete)
  }
}
