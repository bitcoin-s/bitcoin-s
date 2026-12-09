package org.bitcoins.node

import org.apache.pekko.NotUsed
import org.apache.pekko.stream.BoundedSourceQueue
import org.apache.pekko.stream.scaladsl.{Keep, MergeHub, Sink, Source}
import org.bitcoins.commons.util.SourceQueueUtil

import scala.concurrent.Future

/** The entry point for messages into the node's p2p message processing stream.
  *
  * There are two ways in:
  *   - [[peerSink]] for the high volume stream of messages received from a
  *     peer. Each materialization is a separate producer that is backpressured
  *     by the node stream, so a slow node slows down reading from the peer's
  *     socket rather than dropping messages.
  *   - [[offer]] for one off messages (timeouts, gossip, outbound messages,
  *     shutdown, ...). These go through a bounded buffer and the returned
  *     Future fails if the buffer is full or the stream is closed, they are
  *     never dropped silently.
  *
  * Messages from a single producer are delivered in order, there is no ordering
  * guarantee between different producers or between a producer and [[offer]].
  */
trait NodeStreamQueue {

  def offer(msg: NodeStreamMessage): Future[Unit]

  def peerSink: Sink[NodeStreamMessage, NotUsed]
}

/** A [[NodeStreamQueue]] that is backing a running stream */
trait NodeStreamQueueWithComplete extends NodeStreamQueue {

  /** Completes the stream. Elements already buffered may not be processed */
  def complete(): Unit

  def fail(ex: Throwable): Unit
}

object NodeStreamQueue {

  private case class NodeStreamQueueImpl(
      queue: BoundedSourceQueue[NodeStreamMessage],
      peerSink: Sink[NodeStreamMessage, NotUsed],
      bufferSize: Int)
      extends NodeStreamQueueWithComplete {

    override def offer(msg: NodeStreamMessage): Future[Unit] = {
      SourceQueueUtil.offer(queue = queue,
                            elem = msg,
                            queueName = "NodeStreamQueue",
                            bufferSize = bufferSize)
    }

    override def complete(): Unit = queue.complete()

    override def fail(ex: Throwable): Unit = queue.fail(ex)
  }

  /** @param bufferSize
    *   size of the buffer for messages passed to [[NodeStreamQueue.offer]]
    * @param perProducerBufferSize
    *   size of the buffer for each producer materialized from
    *   [[NodeStreamQueue.peerSink]]
    */
  def source(
      bufferSize: Int,
      perProducerBufferSize: Int
  ): Source[NodeStreamMessage, NodeStreamQueueWithComplete] = {
    val offerSource = Source.queue[NodeStreamMessage](bufferSize)
    val peerSource = MergeHub.source[NodeStreamMessage](perProducerBufferSize)
    // eagerComplete so that completing the offer queue completes the stream,
    // the MergeHub never completes on its own
    offerSource
      .mergeMat(peerSource, eagerComplete = true)(Keep.both)
      .mapMaterializedValue { case (queue, sink) =>
        NodeStreamQueueImpl(queue, sink, bufferSize)
      }
  }

  /** A [[NodeStreamQueue]] for when there is no running stream, all messages
    * are rejected
    */
  def notStarted(reason: String): NodeStreamQueue = new NodeStreamQueue {

    override def offer(msg: NodeStreamMessage): Future[Unit] =
      Future.failed(new IllegalStateException(reason))

    override def peerSink: Sink[NodeStreamMessage, NotUsed] =
      Sink
        .cancelled[NodeStreamMessage]
        .mapMaterializedValue(_ => NotUsed)
  }
}
