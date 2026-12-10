package org.bitcoins.server.util

import java.util.concurrent.ConcurrentHashMap
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.jdk.CollectionConverters._

/** Tracks running work, so a caller can wait for everything started so far to
  * finish.
  *
  * The wallet loader uses this for node callbacks: when it switches wallets it
  * swaps the new wallet in, then waits for the callbacks that were already
  * running, which may be using the previous wallet, before closing the previous
  * wallet's databases. Closing them under a running callback fails the
  * callback, and can leave its SQLite database locked.
  */
final class InFlightWork {

  private val running: java.util.Set[Future[Unit]] =
    ConcurrentHashMap.newKeySet[Future[Unit]]()

  /** Runs `work`, tracking it until it completes. `work` is only evaluated
    * after it is registered, so anything it reads (like the loaded wallet) is
    * read after the registration.
    */
  def track(work: => Future[Unit])(implicit
      ec: ExecutionContext): Future[Unit] = {
    val done = Promise[Unit]()
    running.add(done.future)
    done.future.onComplete(_ => running.remove(done.future))
    val result = Future.delegate(work)
    done.completeWith(result)
    result
  }

  /** Completes once all work started before this call has completed, whether it
    * succeeded or failed
    */
  def awaitRunning()(implicit ec: ExecutionContext): Future[Unit] = {
    val snapshot = running.asScala.toVector
    Future
      .sequence(snapshot.map(_.recover { case _ => () }))
      .map(_ => ())
  }
}
