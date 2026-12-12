package org.bitcoins.dlc.wallet.callback

import org.apache.pekko.Done
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.BoundedSourceQueue
import org.apache.pekko.stream.scaladsl.{Keep, Sink, Source}
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.CallbackHandler
import org.bitcoins.core.api.dlc.wallet.db.IncomingDLCOfferDb
import org.bitcoins.core.protocol.dlc.models.DLCStatus
import org.bitcoins.core.util.StartStopAsync
import org.bitcoins.crypto.Sha256Digest

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.Future

case class DLCWalletCallbackStreamManager(
    callbacks: DLCWalletCallbacks,
    maxBufferSize: Int = 128
)(implicit system: ActorSystem)
    extends DLCWalletCallbacks
    with StartStopAsync[Unit]
    with BitcoinSLogger {

  import system.dispatcher

  private val stateChangeSource
      : Source[DLCStatus, BoundedSourceQueue[DLCStatus]] = {
    Source.queue(maxBufferSize)
  }

  private val stateChangeSink: Sink[DLCStatus, Future[Done]] = {
    Sink.foreachAsync(1) { case state =>
      callbacks.executeOnDLCStateChange(state)
    }
  }

  private val (stateChangeQueue, stateChangeSinkCompleteF) = {
    matSourceAndQueue(stateChangeSource, stateChangeSink)
  }

  private val offerAddSource: Source[IncomingDLCOfferDb,
                                     BoundedSourceQueue[
                                       IncomingDLCOfferDb
                                     ]] = {
    Source.queue(maxBufferSize)
  }

  private val offerAddSink: Sink[IncomingDLCOfferDb, Future[Done]] = {
    Sink.foreachAsync(1) { case offer =>
      callbacks.executeOnDLCOfferAdd(offer)
    }
  }

  private val (offerAddQueue, offerAddSinkCompleteF) = {
    matSourceAndQueue(offerAddSource, offerAddSink)
  }

  private val offerRemoveSource
      : Source[Sha256Digest, BoundedSourceQueue[Sha256Digest]] = {
    Source.queue(maxBufferSize)
  }

  private val offerRemoveSink: Sink[Sha256Digest, Future[Done]] = {
    Sink.foreachAsync(1) { case offer =>
      callbacks.executeOnDLCOfferRemove(offer)
    }
  }

  private val (offerRemoveQueue, offerRemoveSinkCompleteF) = {
    matSourceAndQueue(offerRemoveSource, offerRemoveSink)
  }

  override def onStateChange: CallbackHandler[DLCStatus, OnDLCStateChange] = {
    callbacks.onStateChange
  }

  override def onOfferAdd
      : CallbackHandler[IncomingDLCOfferDb, OnDLCOfferAdd] = {
    callbacks.onOfferAdd
  }

  override def onOfferRemove
      : CallbackHandler[Sha256Digest, OnDLCOfferRemove] = {
    callbacks.onOfferRemove
  }

  /** Combines the callbacks this manager wraps with `other` and wraps the
    * result in a single new manager. `other`'s handlers are read through its
    * handler accessors, which a manager delegates to the callbacks it wraps, so
    * adding two managers doesn't nest them.
    *
    * Previously this was `DLCWalletCallbackStreamManager(other.+(this))`, which
    * recursed forever when `other` was also a manager: each side's `+` called
    * the other's.
    *
    * This manager's streams keep running, call [[stop()]] on it once it's
    * replaced.
    */
  override def +(other: DLCWalletCallbacks): DLCWalletCallbacks = {
    copy(callbacks = callbacks.+(other))
  }

  override def start(): Future[Unit] = Future.unit

  private val isStopped: AtomicBoolean = new AtomicBoolean(false)

  /** Completes all streams and waits until they are fully drained */
  override def stop(): Future[Unit] = {
    val start = System.currentTimeMillis()

    // can't complete a stream twice
    if (!isStopped.get()) {
      // complete all queues
      offerAddQueue.complete()
      offerRemoveQueue.complete()
      stateChangeQueue.complete()
      isStopped.set(true)
    } else {
      logger.warn(
        s"Already stopped all queues associated with this DLCWalletCallbackManagerStream"
      )
    }

    for {
      _ <- stateChangeSinkCompleteF
      _ <- offerAddSinkCompleteF
      _ <- offerRemoveSinkCompleteF
    } yield {
      logger.info(
        s"Done draining akka streams for DLCWalletCallbackManagerStream, it took=${System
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
}
