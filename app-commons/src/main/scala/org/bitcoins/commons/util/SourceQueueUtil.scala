package org.bitcoins.commons.util

import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.pattern.after
import org.apache.pekko.stream.{
  BoundedSourceQueue,
  QueueOfferResult,
  StreamDetachedException
}

import scala.concurrent.Future
import scala.concurrent.duration.{DurationInt, FiniteDuration}

/** Helpers for the synchronous [[BoundedSourceQueue]] api introduced in pekko
  * 2.0
  */
object SourceQueueUtil {

  /** How long to wait before offering again to a full queue */
  val retryDelay: FiniteDuration = 5.milliseconds

  /** Offers the element to the queue, waiting for space if it is full, and
    * converts the result into a Future.
    *
    * This is pekko 1.x's `Source.queue(size, OverflowStrategy.backpressure)`
    * behavior: the returned Future completes once the element is enqueued, so a
    * caller that waits on it slows down to the rate the stream consumes at
    * instead of losing elements when it produces faster.
    *
    *   - Enqueued: succeeds
    *   - Dropped (the buffer is full): offers again after [[retryDelay]]
    *   - QueueClosed: fails with [[StreamDetachedException]], the stream was
    *     completed (e.g. after stop()) so the element was not processed. This
    *     matches what pekko 1.x's SourceQueueWithComplete did, so callers can
    *     keep recovering on [[StreamDetachedException]] if a closed queue is
    *     expected
    *   - Failure: fails with the stream's failure
    */
  def offer[T](queue: BoundedSourceQueue[T], elem: T, queueName: String)(
      implicit system: ActorSystem): Future[Unit] = {
    queue.offer(elem) match {
      case QueueOfferResult.Enqueued => Future.unit
      case QueueOfferResult.Dropped =>
        after(retryDelay, system.scheduler)(offer(queue, elem, queueName))(
          system.dispatcher)
      case QueueOfferResult.QueueClosed =>
        Future.failed(
          new StreamDetachedException(
            s"Queue=$queueName is closed, element was not enqueued"
          )
        )
      case QueueOfferResult.Failure(ex) => Future.failed(ex)
    }
  }
}
