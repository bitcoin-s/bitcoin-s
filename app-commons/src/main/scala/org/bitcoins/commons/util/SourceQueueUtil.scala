package org.bitcoins.commons.util

import org.apache.pekko.stream.{
  BoundedSourceQueue,
  QueueOfferResult,
  StreamDetachedException
}

import scala.concurrent.Future

/** Helpers for the synchronous [[BoundedSourceQueue]] api introduced in pekko
  * 2.0
  */
object SourceQueueUtil {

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
}
