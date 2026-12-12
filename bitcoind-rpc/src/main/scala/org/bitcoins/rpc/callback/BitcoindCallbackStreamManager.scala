package org.bitcoins.rpc.callback

import org.apache.pekko.Done
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.BoundedSourceQueue
import org.apache.pekko.stream.scaladsl.{Keep, Sink, Source}
import org.bitcoins.commons.util.SourceQueueUtil
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.CallbackHandler
import org.bitcoins.core.api.callback.{OnBlockReceived, OnTxReceived}
import org.bitcoins.core.protocol.blockchain.Block
import org.bitcoins.core.protocol.transaction.Transaction

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.{ExecutionContext, Future}

case class BitcoindCallbackStreamManager(
    callbacks: BitcoindCallbacks,
    maxBufferSize: Int = 128)(implicit system: ActorSystem)
    extends BitcoindCallbacks
    with BitcoinSLogger {

  import system.dispatcher

  override def start(): Future[Unit] = Future.unit

  private val isStopped: AtomicBoolean = new AtomicBoolean(false)
  override def stop(): Future[Unit] = {
    val start = System.currentTimeMillis()
    if (!isStopped.get()) {
      // complete all queues
      blockQueue.complete()
      txQueue.complete()
      isStopped.set(true)
    }

    for {
      _ <- blockSinkCompleteF
      _ <- txSinkCompleteF
    } yield {
      logger.info(
        s"Done draining akka streams for BitcoindCallbackStreamManager, it took=${System
            .currentTimeMillis() - start}ms"
      )
      ()
    }
  }

  private val blockQueueSource: Source[Block, BoundedSourceQueue[Block]] = {
    Source.queue(maxBufferSize)
  }

  private val blockSink: Sink[Block, Future[Done]] = {
    Sink.foreachAsync(1) { case block =>
      callbacks.executeOnBlockReceivedCallbacks(block)
    }
  }

  private val (blockQueue, blockSinkCompleteF) =
    matSourceAndQueue(blockQueueSource, blockSink)

  private val txQueueSource
      : Source[Transaction, BoundedSourceQueue[Transaction]] = {
    Source.queue(maxBufferSize)
  }

  private val txSink: Sink[Transaction, Future[Done]] = {
    Sink.foreachAsync(1) { case tx =>
      callbacks.executeOnTxReceivedCallbacks(tx)
    }
  }

  private val (txQueue, txSinkCompleteF) =
    matSourceAndQueue(txQueueSource, txSink)

  private def matSourceAndQueue[T](
      source: Source[T, BoundedSourceQueue[T]],
      sink: Sink[T, Future[Done]]
  ): (BoundedSourceQueue[T], Future[Done]) = {
    source
      .toMat(sink)(Keep.both)
      .run()
  }

  override def onBlockReceived: CallbackHandler[Block, OnBlockReceived] =
    callbacks.onBlockReceived

  override def onTxReceived: CallbackHandler[Transaction, OnTxReceived] = {
    callbacks.onTxReceived
  }

  /** Consider calling [[stop()]] before creating a new instance of callbacks
    * this is because the previous stream will keep running and a new stream
    * will be created
    */
  /** Combines the callbacks this manager wraps with `other` and wraps the
    * result in a single new manager. `other`'s handlers are read through its
    * handler accessors, which a manager delegates to the callbacks it wraps, so
    * adding two managers doesn't nest them.
    *
    * Previously this was `BitcoindCallbackStreamManager(other.+(this))`, which
    * recursed forever when `other` was also a manager: each side's `+` called
    * the other's.
    *
    * This manager's streams keep running, call [[stop()]] on it once it's
    * replaced.
    */
  override def +(other: BitcoindCallbacks): BitcoindCallbacks = {
    copy(callbacks = callbacks.+(other))
  }

  override def executeOnTxReceivedCallbacks(
      tx: Transaction
  )(implicit ec: ExecutionContext): Future[Unit] = {
    SourceQueueUtil.offer(txQueue, tx, "txQueue", maxBufferSize)
  }

  override def executeOnBlockReceivedCallbacks(
      block: Block
  )(implicit ec: ExecutionContext): Future[Unit] = {
    SourceQueueUtil.offer(blockQueue, block, "blockQueue", maxBufferSize)
  }
}
