package org.bitcoins.commons.util

import org.apache.pekko.stream.{
  BoundedSourceQueue,
  QueueOfferResult,
  StreamDetachedException
}

import org.apache.pekko.Done
import org.apache.pekko.stream.scaladsl.Sink

import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal

/** Helpers for the synchronous [[BoundedSourceQueue]] api introduced in pekko
  * 2.0
  */
object SourceQueueUtil extends BitcoinSLogger {

  /** Thrown when an element could not be enqueued because the queue's buffer is
    * full
    */
  case class QueueFullException(queueName: String, bufferSize: Int)
      extends RuntimeException(
        s"Queue=$queueName is full (bufferSize=$bufferSize), element was dropped"
      )

  /** Offers the element to the queue and converts the result into a Future.
    *
    *   - Enqueued: succeeds
    *   - QueueClosed: fails with [[StreamDetachedException]], the stream was
    *     completed (e.g. after stop()) so the element was not processed. This
    *     matches what pekko 1.x's SourceQueueWithComplete did, so callers can
    *     keep recovering on [[StreamDetachedException]] if a closed queue is
    *     expected
    *   - Dropped: fails with [[QueueFullException]] so the element is never
    *     lost silently
    *   - Failure: fails with the stream's failure
    */
  def offer[T](
      queue: BoundedSourceQueue[T],
      elem: T,
      queueName: String,
      bufferSize: Int
  ): Future[Unit] = {
    queue.offer(elem) match {
      case QueueOfferResult.Enqueued => Future.unit
      case QueueOfferResult.QueueClosed =>
        Future.failed(
          new StreamDetachedException(
            s"Queue=$queueName is closed, element was not enqueued"
          )
        )
      case QueueOfferResult.Dropped =>
        Future.failed(QueueFullException(queueName, bufferSize))
      case QueueOfferResult.Failure(ex) => Future.failed(ex)
    }
  }

  /** A sink that runs `f` on each element, one at a time. If `f` fails for an
    * element the failure is logged and the element skipped, instead of failing
    * the stream: a failed stream closes its queue for good, so every later
    * element would be rejected too.
    */
  def loggingForeachAsync[T](streamName: String)(f: T => Future[Unit])(implicit
      ec: ExecutionContext): Sink[T, Future[Done]] = {
    Sink.foreachAsync[T](1) { elem =>
      // Future.unit.flatMap so an exception thrown by f is recovered too
      Future.unit.flatMap(_ => f(elem)).recover { case NonFatal(err) =>
        logger.error(
          s"Callback failed in stream=$streamName, skipping the element",
          err)
      }
    }
  }

  /** Completes `queue`, doing nothing if its stream has already terminated.
    * [[BoundedSourceQueue.complete]] throws in that case.
    */
  def completeQuietly[T](
      queue: BoundedSourceQueue[T],
      queueName: String): Unit = {
    try {
      queue.complete()
    } catch {
      case err: IllegalStateException =>
        logger.debug(s"Queue=$queueName was already completed", err)
    }
  }
}
