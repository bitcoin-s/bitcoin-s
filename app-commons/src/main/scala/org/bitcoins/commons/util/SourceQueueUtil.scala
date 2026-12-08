package org.bitcoins.commons.util

import org.apache.pekko.stream.{BoundedSourceQueue, QueueOfferResult}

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
    *   - QueueClosed: succeeds, the stream was completed (e.g. during
    *     shutdown), so there is nothing left to do with the element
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
      case QueueOfferResult.Enqueued    => Future.unit
      case QueueOfferResult.QueueClosed => Future.unit
      case QueueOfferResult.Dropped =>
        Future.failed(QueueFullException(queueName, bufferSize))
      case QueueOfferResult.Failure(ex) => Future.failed(ex)
    }
  }
}
