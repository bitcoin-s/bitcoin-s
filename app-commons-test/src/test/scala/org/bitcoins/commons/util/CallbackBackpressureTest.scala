package org.bitcoins.commons.util

import org.apache.pekko.pattern.{after => delayed}
import org.apache.pekko.stream.StreamDetachedException
import org.apache.pekko.stream.scaladsl.{Keep, Sink, Source}
import org.bitcoins.core.api.callback.OnBlockReceived
import org.bitcoins.core.config.RegTest
import org.bitcoins.core.protocol.blockchain.Block
import org.bitcoins.rpc.callback.{
  BitcoindCallbackStreamManager,
  BitcoindCallbacks
}
import org.bitcoins.testkit.util.BitcoinSAsyncTest

import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.Future
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters._

class CallbackBackpressureTest extends BitcoinSAsyncTest {

  behavior of "SourceQueueUtil.offer"

  it must "wait for space instead of dropping when the buffer is full" in {
    val (queue, doneF) = Source
      .queue[Int](2)
      .mapAsync(1)(i =>
        delayed(5.millis, system.scheduler)(Future.successful(i)))
      .toMat(Sink.seq)(Keep.both)
      .run()

    val elems = 0.until(30).toVector
    // offer everything up front, far more than the buffer holds
    val offersF =
      Future.sequence(elems.map(i => SourceQueueUtil.offer(queue, i, "test")))
    for {
      _ <- offersF
      _ = queue.complete()
      seen <- doneF
    } yield assert(seen.sorted == elems)
  }

  it must "fail an offer to a closed queue" in {
    val (queue, doneF) = Source
      .queue[Int](2)
      .toMat(Sink.ignore)(Keep.both)
      .run()
    queue.complete()
    for {
      _ <- doneF
      err <- SourceQueueUtil.offer(queue, 1, "test").failed
    } yield assert(err.isInstanceOf[StreamDetachedException])
  }

  behavior of "BitcoindCallbackStreamManager"

  it must "deliver every block to a slow callback without dropping" in {
    val block: Block = RegTest.chainParams.genesisBlock
    val processed = new ConcurrentLinkedQueue[Int]()
    val counter = new java.util.concurrent.atomic.AtomicInteger(0)
    val onBlock: OnBlockReceived = { _ =>
      // slower than blocks arrive, like a wallet processing matched blocks
      // during filter sync
      delayed(10.millis, system.scheduler) {
        processed.add(counter.incrementAndGet())
        Future.unit
      }
    }
    val manager =
      BitcoindCallbackStreamManager(BitcoindCallbacks.onBlockReceived(onBlock),
                                    maxBufferSize = 2)

    val n = 20
    for {
      // the way DataMessageHandler offers: all at once, without waiting
      _ <- Future.sequence(
        0.until(n).map(_ => manager.executeOnBlockReceivedCallbacks(block)))
      _ <- manager.stop()
    } yield assert(processed.asScala.toVector == 1.to(n).toVector)
  }
}
