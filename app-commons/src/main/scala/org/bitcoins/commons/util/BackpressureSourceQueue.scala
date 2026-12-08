package org.bitcoins.commons.util

import org.apache.pekko.Done
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.pattern.after
import org.apache.pekko.stream.{BoundedSourceQueue, QueueOfferResult}
import org.apache.pekko.stream.scaladsl.{Source, SourceQueueWithComplete}

import scala.concurrent.Future
import scala.concurrent.duration._

/** Pekko 2.0 removed `Source.queue(size, OverflowStrategy.backpressure)`. Its
  * replacement, [[BoundedSourceQueue]], offers synchronously and reports
  * [[QueueOfferResult.Dropped]] when the buffer is full instead of returning a
  * Future that completes once there is space.
  *
  * This adapter restores the old backpressure behavior on top of a
  * [[BoundedSourceQueue]]: an offer that hits a full buffer is retried until it
  * is enqueued, the queue is closed, or the stream fails. The returned Future
  * only completes when the element has been enqueued (or definitively
  * rejected), so callers can keep chaining on `offer`.
  */
class BackpressureSourceQueue[T] private (
    queue: BoundedSourceQueue[T],
    completionF: Future[Done],
    retryDelay: Option[FiniteDuration]
)(implicit system: ActorSystem)
    extends SourceQueueWithComplete[T] {
  import system.dispatcher

  override def offer(elem: T): Future[QueueOfferResult] = {
    queue.offer(elem) match {
      case QueueOfferResult.Dropped if retryDelay.isDefined =>
        // buffer is full, wait for the stream to make room
        after(retryDelay.get, system.scheduler)(offer(elem))
      case other => Future.successful(other)
    }
  }

  override def complete(): Unit = queue.complete()

  override def fail(ex: Throwable): Unit = queue.fail(ex)

  override def watchCompletion(): Future[Done] = completionF
}

object BackpressureSourceQueue {

  val defaultRetryDelay: FiniteDuration = 5.milliseconds

  /** A replacement for `Source.queue(bufferSize,
    * OverflowStrategy.backpressure)`
    */
  def source[T](
      bufferSize: Int,
      retryDelay: FiniteDuration = defaultRetryDelay
  )(implicit system: ActorSystem): Source[T, SourceQueueWithComplete[T]] =
    create(bufferSize, Some(retryDelay))

  /** A replacement for `Source.queue(bufferSize, OverflowStrategy.dropNew)`.
    * Offers to a full buffer complete with [[QueueOfferResult.Dropped]]
    */
  def droppingSource[T](
      bufferSize: Int
  )(implicit system: ActorSystem): Source[T, SourceQueueWithComplete[T]] =
    create(bufferSize, None)

  private def create[T](bufferSize: Int, retryDelay: Option[FiniteDuration])(
      implicit system: ActorSystem
  ): Source[T, SourceQueueWithComplete[T]] = {
    Source
      .queue[T](bufferSize)
      .watchTermination { (queue, doneF) =>
        new BackpressureSourceQueue[T](queue, doneF, retryDelay)
      }
  }
}
