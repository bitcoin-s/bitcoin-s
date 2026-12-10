package org.bitcoins.commons.util

import org.apache.pekko.stream.scaladsl.{Keep, Source}
import org.bitcoins.core.api.callback.OnBlockReceived
import org.bitcoins.core.config.RegTest
import org.bitcoins.core.protocol.blockchain.Block
import org.bitcoins.rpc.callback.{
  BitcoindCallbackStreamManager,
  BitcoindCallbacks
}
import org.bitcoins.testkit.util.BitcoinSAsyncTest

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.Future

class SourceQueueUtilTest extends BitcoinSAsyncTest {

  behavior of "SourceQueueUtil"

  it must "keep a stream running after an element fails" in {
    val processed = new AtomicInteger(0)
    val (queue, doneF) = Source
      .queue[Int](8)
      .toMat(SourceQueueUtil.loggingForeachAsync[Int]("test") { i =>
        if (i == 1) Future.failed(new RuntimeException("boom"))
        else if (i == 2) throw new RuntimeException("thrown")
        else Future.successful(processed.incrementAndGet()).map(_ => ())
      })(Keep.both)
      .run()

    for {
      _ <- SourceQueueUtil.offer(queue, 1, "test", 8)
      _ <- SourceQueueUtil.offer(queue, 2, "test", 8)
      _ <- SourceQueueUtil.offer(queue, 3, "test", 8)
      _ = SourceQueueUtil.completeQuietly(queue, "test")
      // completing twice is a no-op
      _ = SourceQueueUtil.completeQuietly(queue, "test")
      _ <- doneF
    } yield assert(processed.get() == 1)
  }

  behavior of "BitcoindCallbackStreamManager"

  it must "process later blocks after a block callback fails, and stop" in {
    val block: Block = RegTest.chainParams.genesisBlock
    val calls = new AtomicInteger(0)
    val onBlock: OnBlockReceived = { _ =>
      // the first call fails, like processing a block against a wallet whose
      // configs were stopped by a wallet switch
      if (calls.incrementAndGet() == 1)
        Future.failed(new RuntimeException("wallet config stopped"))
      else Future.unit
    }
    val manager =
      BitcoindCallbackStreamManager(BitcoindCallbacks.onBlockReceived(onBlock),
                                    maxBufferSize = 8)

    for {
      _ <- manager.executeOnBlockReceivedCallbacks(block)
      _ <- manager.executeOnBlockReceivedCallbacks(block)
      _ <- manager.stop()
      // stopping again must not throw
      _ <- manager.stop()
    } yield assert(calls.get() == 2)
  }
}
