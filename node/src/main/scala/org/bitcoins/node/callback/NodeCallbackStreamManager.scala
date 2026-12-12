package org.bitcoins.node.callback

import org.apache.pekko.Done
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.BoundedSourceQueue
import org.apache.pekko.stream.scaladsl.{Keep, Sink, Source}
import org.bitcoins.commons.util.SourceQueueUtil
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.CallbackHandler
import org.bitcoins.core.api.callback.{OnBlockReceived, OnTxReceived}
import org.bitcoins.core.gcs.GolombFilter
import org.bitcoins.core.protocol.blockchain.{Block, BlockHeader, MerkleBlock}
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.crypto.DoubleSha256DigestBE
import org.bitcoins.node.*

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.{ExecutionContext, Future}

/** Creates a wrapper around the give node callbacks with a stream */
case class NodeCallbackStreamManager(
    callbacks: NodeCallbacks,
    maxBufferSize: Int = 128
)(implicit system: ActorSystem)
    extends NodeCallbacks
    with BitcoinSLogger {
  import system.dispatcher

  private val filterQueueSource: Source[
    Vector[
      (DoubleSha256DigestBE, GolombFilter)
    ],
    BoundedSourceQueue[Vector[(DoubleSha256DigestBE, GolombFilter)]]] = {
    Source.queue(maxBufferSize)
  }

  private val filterSink
      : Sink[Vector[(DoubleSha256DigestBE, GolombFilter)], Future[Done]] = {
    Sink.foreachAsync(1) { case vec =>
      callbacks.executeOnCompactFiltersReceivedCallbacks(vec)
    }
  }

  private val (filterQueue, filterSinkCompleteF) =
    matSourceAndQueue(filterQueueSource, filterSink)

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

  private val headerQueueSource
      : Source[Vector[
                 BlockHeader
               ],
               BoundedSourceQueue[Vector[BlockHeader]]] = {
    Source.queue(maxBufferSize)
  }

  private val headerSink: Sink[Vector[BlockHeader], Future[Done]] = {
    Sink.foreachAsync(1) { case headers =>
      callbacks.executeOnBlockHeadersReceivedCallbacks(headers)
    }
  }

  private val (headerQueue, headerSinkCompleteF) =
    matSourceAndQueue(headerQueueSource, headerSink)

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

  private val merkleBlockQueueSource
      : Source[(MerkleBlock, Vector[Transaction]),
               BoundedSourceQueue[
                 (MerkleBlock, Vector[Transaction])
               ]] = {
    Source.queue(maxBufferSize)
  }

  private val merkleBlockSink
      : Sink[(MerkleBlock, Vector[Transaction]), Future[Done]] = {
    Sink.foreachAsync(1) { case tuple =>
      callbacks.executeOnMerkleBlockReceivedCallbacks(
        merkleBlock = tuple._1,
        txs = tuple._2
      )
    }
  }

  private val (merkleBlockQueue, merkleBlockCompleteF) =
    matSourceAndQueue(merkleBlockQueueSource, merkleBlockSink)

  override def start(): Future[Unit] = Future.unit

  private val isStopped: AtomicBoolean = new AtomicBoolean(false)

  /** Completes all streams and waits until they are fully drained */
  override def stop(): Future[Unit] = {
    val start = System.currentTimeMillis()

    // can't complete a stream twice
    if (!isStopped.get()) {
      // complete all queues
      filterQueue.complete()
      txQueue.complete()
      headerQueue.complete()
      merkleBlockQueue.complete()
      blockQueue.complete()
      isStopped.set(true)
    }

    for {
      _ <- filterSinkCompleteF
      _ <- txSinkCompleteF
      _ <- headerSinkCompleteF
      _ <- merkleBlockCompleteF
      _ <- blockSinkCompleteF
    } yield {
      logger.info(
        s"Done draining akka streams for NodeCallbackStreamManager, it took=${System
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

  override def onCompactFiltersReceived
      : CallbackHandler[Vector[
                          (DoubleSha256DigestBE, GolombFilter)
                        ],
                        OnCompactFiltersReceived] = {
    callbacks.onCompactFiltersReceived
  }

  override def onTxReceived: CallbackHandler[Transaction, OnTxReceived] = {
    callbacks.onTxReceived
  }

  override def onBlockReceived: CallbackHandler[Block, OnBlockReceived] =
    callbacks.onBlockReceived

  override def onMerkleBlockReceived: CallbackHandler[
    (MerkleBlock, Vector[Transaction]),
    OnMerkleBlockReceived
  ] = callbacks.onMerkleBlockReceived

  override def onBlockHeadersReceived
      : CallbackHandler[Vector[BlockHeader], OnBlockHeadersReceived] =
    callbacks.onBlockHeadersReceived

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

  override def executeOnCompactFiltersReceivedCallbacks(
      blockFilters: Vector[(DoubleSha256DigestBE, GolombFilter)]
  )(implicit ec: ExecutionContext): Future[Unit] = {
    SourceQueueUtil.offer(filterQueue,
                          blockFilters,
                          "filterQueue",
                          maxBufferSize)
  }

  override def executeOnMerkleBlockReceivedCallbacks(
      merkleBlock: MerkleBlock,
      txs: Vector[Transaction]
  )(implicit ec: ExecutionContext): Future[Unit] = {
    SourceQueueUtil.offer(merkleBlockQueue,
                          (merkleBlock, txs),
                          "merkleBlockQueue",
                          maxBufferSize)
  }

  override def executeOnBlockHeadersReceivedCallbacks(
      headers: Vector[BlockHeader]
  )(implicit ec: ExecutionContext): Future[Unit] = {
    SourceQueueUtil.offer(headerQueue, headers, "headerQueue", maxBufferSize)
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
    * Previously this was `NodeCallbackStreamManager(other.+(this))`, which
    * recursed forever when `other` was also a manager: each side's `+` called
    * the other's.
    *
    * This manager's streams keep running, call [[stop()]] on it once it's
    * replaced.
    */
  override def +(other: NodeCallbacks): NodeCallbacks = {
    copy(callbacks = callbacks.+(other))
  }
}
