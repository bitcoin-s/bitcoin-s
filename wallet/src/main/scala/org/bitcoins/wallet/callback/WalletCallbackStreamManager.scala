package org.bitcoins.wallet.callback

import org.apache.pekko.Done
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.BoundedSourceQueue
import org.apache.pekko.stream.scaladsl.{Keep, Sink, Source}
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.CallbackHandler
import org.bitcoins.core.api.wallet.db.SpendingInfoDb
import org.bitcoins.core.protocol.BitcoinAddress
import org.bitcoins.core.protocol.blockchain.Block
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.core.util.StartStopAsync
import org.bitcoins.core.wallet.fee.FeeUnit

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.Future

case class WalletCallbackStreamManager(
    callbacks: WalletCallbacks,
    maxBufferSize: Int = 128
)(implicit system: ActorSystem)
    extends WalletCallbacks
    with StartStopAsync[Unit]
    with BitcoinSLogger {
  import system.dispatcher

  private val txProcessedQueueSource
      : Source[Transaction, BoundedSourceQueue[Transaction]] = {
    Source.queue(maxBufferSize)
  }

  private val txProcessedSink: Sink[Transaction, Future[Done]] = {
    Sink.foreachAsync(1) { case tx =>
      callbacks.executeOnTransactionProcessed(tx)
    }
  }

  private val (txProcessedQueue, txProcessedSinkF) = {
    matSourceAndQueue(txProcessedQueueSource, txProcessedSink)
  }

  private val txBroadcastQueueSource
      : Source[Transaction, BoundedSourceQueue[Transaction]] = {
    Source.queue(maxBufferSize)
  }

  private val txBroadcastSink: Sink[Transaction, Future[Done]] = {
    Sink.foreachAsync(1) { case tx =>
      callbacks.executeOnTransactionBroadcast(tx)
    }
  }

  private val (txBroadcastQueue, txBroadcastSinkF) = {
    matSourceAndQueue(txBroadcastQueueSource, txBroadcastSink)
  }

  private val onReservedUtxosSource
      : Source[Vector[
                 SpendingInfoDb
               ],
               BoundedSourceQueue[Vector[SpendingInfoDb]]] = {
    Source.queue(maxBufferSize)
  }

  private val onReservedUtxosSink
      : Sink[Vector[SpendingInfoDb], Future[Done]] = {
    Sink.foreachAsync(1) { case utxos =>
      callbacks.executeOnReservedUtxos(utxos)
    }
  }

  private val (onReservedUtxosQueue, onReservedUtxosSinkF) = {
    matSourceAndQueue(onReservedUtxosSource, onReservedUtxosSink)
  }

  private val onAddressGeneratedSource
      : Source[BitcoinAddress, BoundedSourceQueue[BitcoinAddress]] = {
    Source.queue(maxBufferSize)
  }

  private val onAddressGeneratedSink: Sink[BitcoinAddress, Future[Done]] = {
    Sink.foreachAsync(1) { case addr =>
      callbacks.executeOnNewAddressGenerated(addr)
    }
  }

  private val (onAddressGeneratedQueue, onAddressGeneratedSinkF) = {
    matSourceAndQueue(onAddressGeneratedSource, onAddressGeneratedSink)
  }

  private val onBlockProcessedSource
      : Source[Block, BoundedSourceQueue[Block]] = {
    Source.queue(maxBufferSize)
  }

  private val onBockProcessedSink: Sink[Block, Future[Done]] = {
    Sink.foreachAsync(1) { case block =>
      callbacks.executeOnBlockProcessed(block)
    }
  }

  private val (onBlockProcessedQueue, onBlockProcessedSinkF) = {
    matSourceAndQueue(onBlockProcessedSource, onBockProcessedSink)
  }

  private val onRescanCompleteSource
      : Source[String, BoundedSourceQueue[String]] = {
    Source.queue(maxBufferSize)
  }

  private val onRescanCompleteSink: Sink[String, Future[Done]] = {
    Sink.foreachAsync(1) { case str =>
      callbacks.executeOnRescanComplete(str)
    }
  }

  private val (onRescanCompleteQueue, onRescanCompleteSinkF) = {
    matSourceAndQueue(onRescanCompleteSource, onRescanCompleteSink)
  }

  private val onFeeChangeSource
      : Source[FeeUnit, BoundedSourceQueue[FeeUnit]] = {
    Source.queue(maxBufferSize)
  }

  private val onFeeChangeSink: Sink[FeeUnit, Future[Done]] = {
    Sink.foreachAsync(1) { case feeRate =>
      callbacks.executeOnFeeRateChanged(feeRate)
    }
  }

  private val (onFeeChangeSourceQueue, onFeeChangeSinkF) = {
    matSourceAndQueue(onFeeChangeSource, onFeeChangeSink)
  }

  override def start(): Future[Unit] = Future.unit

  private val isStopped: AtomicBoolean = new AtomicBoolean(false)

  override def stop(): Future[Unit] = {
    val start = System.currentTimeMillis()

    // can't complete a stream twice
    if (!isStopped.get()) {
      // complete all queues
      txProcessedQueue.complete()
      txBroadcastQueue.complete()
      onReservedUtxosQueue.complete()
      onAddressGeneratedQueue.complete()
      onBlockProcessedQueue.complete()
      onRescanCompleteQueue.complete()
      onFeeChangeSourceQueue.complete()
      isStopped.set(true)
    } else {
      logger.warn(
        s"Already stopped all queues associated with this NodeCallBackStreamManager"
      )
    }

    for {
      _ <- txProcessedSinkF
      _ <- txBroadcastSinkF
      _ <- onReservedUtxosSinkF
      _ <- onAddressGeneratedSinkF
      _ <- onBlockProcessedSinkF
      _ <- onRescanCompleteSinkF
      _ <- onFeeChangeSinkF
    } yield {
      logger.info(
        s"Done draining akka streams for WalletCallbackStreamManager, it took=${System
            .currentTimeMillis() - start}ms"
      )
      ()
    }
  }

  private def matSourceAndQueue[T](
      source: Source[T, BoundedSourceQueue[T]],
      sink: Sink[T, Future[Done]]
  ): (BoundedSourceQueue[T], Future[Done]) = {
    source
      .toMat(sink)(Keep.both)
      .run()
  }

  override def onTransactionProcessed
      : CallbackHandler[Transaction, OnTransactionProcessed] = {
    callbacks.onTransactionProcessed
  }

  override def onTransactionBroadcast
      : CallbackHandler[Transaction, OnTransactionBroadcast] = {
    callbacks.onTransactionBroadcast
  }

  override def onReservedUtxos
      : CallbackHandler[Vector[SpendingInfoDb], OnReservedUtxos] = {
    callbacks.onReservedUtxos
  }

  override def onNewAddressGenerated
      : CallbackHandler[BitcoinAddress, OnNewAddressGenerated] = {
    callbacks.onNewAddressGenerated
  }

  override def onBlockProcessed: CallbackHandler[Block, OnBlockProcessed] = {
    callbacks.onBlockProcessed
  }

  override def onRescanComplete: CallbackHandler[String, OnRescanComplete] = {
    callbacks.onRescanComplete
  }

  override def onFeeRateChanged: CallbackHandler[FeeUnit, OnFeeRateChanged] = {
    callbacks.onFeeRateChanged
  }

  /** Combines the callbacks this manager wraps with `other` and wraps the
    * result in a single new manager. `other`'s handlers are read through its
    * handler accessors, which a manager delegates to the callbacks it wraps, so
    * adding two managers doesn't nest them.
    *
    * Previously this was `WalletCallbackStreamManager(other.+(this))`, which
    * recursed forever when `other` was also a manager: each side's `+` called
    * the other's.
    *
    * This manager's streams keep running, call [[stop()]] on it once it's
    * replaced.
    */
  override def +(other: WalletCallbacks): WalletCallbacks = {
    copy(callbacks = callbacks.+(other))
  }
}
