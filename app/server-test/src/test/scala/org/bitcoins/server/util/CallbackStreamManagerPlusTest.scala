package org.bitcoins.server.util

import org.bitcoins.core.api.callback.OnBlockReceived
import org.bitcoins.core.config.RegTest
import org.bitcoins.dlc.wallet.callback.{
  DLCWalletCallbackStreamManager,
  DLCWalletCallbacks,
  OnDLCStateChange
}
import org.bitcoins.node.NodeCallbacks
import org.bitcoins.node.callback.NodeCallbackStreamManager
import org.bitcoins.rpc.callback.{
  BitcoindCallbackStreamManager,
  BitcoindCallbacks
}
import org.bitcoins.testkit.util.BitcoinSAsyncTest
import org.bitcoins.wallet.callback.{
  OnTransactionProcessed,
  WalletCallbackStreamManager,
  WalletCallbacks
}

import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.Future
import scala.jdk.CollectionConverters._

class CallbackStreamManagerPlusTest extends BitcoinSAsyncTest {

  private val block = RegTest.chainParams.genesisBlock

  private def recordingBlockCallback(
      seen: ConcurrentLinkedQueue[String],
      name: String): OnBlockReceived = { _ =>
    seen.add(name)
    Future.unit
  }

  behavior of "NodeCallbackStreamManager.+"

  it must "add two managers into one manager running both callbacks" in {
    val seen = new ConcurrentLinkedQueue[String]()
    // NodeCallbacks.apply already returns a NodeCallbackStreamManager
    val a = NodeCallbacks.onBlockReceived(recordingBlockCallback(seen, "a"))
    val b = NodeCallbacks.onBlockReceived(recordingBlockCallback(seen, "b"))
    assert(a.isInstanceOf[NodeCallbackStreamManager])
    assert(b.isInstanceOf[NodeCallbackStreamManager])

    val combined = a + b
    val notNested = combined match {
      case m: NodeCallbackStreamManager =>
        !m.callbacks.isInstanceOf[NodeCallbackStreamManager]
      case other => fail(s"Expected a NodeCallbackStreamManager: $other")
    }
    assert(notNested)
    assert(combined.onBlockReceived.size == 2)

    for {
      _ <- combined.executeOnBlockReceivedCallbacks(block)
      _ <- combined.stop()
      _ <- a.stop()
      _ <- b.stop()
    } yield assert(seen.asScala.toVector.sorted == Vector("a", "b"))
  }

  behavior of "BitcoindCallbackStreamManager.+"

  it must "add two managers into one manager running both callbacks" in {
    val seen = new ConcurrentLinkedQueue[String]()
    val a = BitcoindCallbackStreamManager(
      BitcoindCallbacks.onBlockReceived(recordingBlockCallback(seen, "a")),
      maxBufferSize = 16)
    val b = BitcoindCallbackStreamManager(
      BitcoindCallbacks.onBlockReceived(recordingBlockCallback(seen, "b")),
      maxBufferSize = 16)

    val combined = a + b
    val (notNested, bufferSize) = combined match {
      case m: BitcoindCallbackStreamManager =>
        (!m.callbacks.isInstanceOf[BitcoindCallbackStreamManager],
         m.maxBufferSize)
      case other => fail(s"Expected a BitcoindCallbackStreamManager: $other")
    }
    assert(notNested)
    assert(bufferSize == 16)
    assert(combined.onBlockReceived.size == 2)

    for {
      _ <- combined.executeOnBlockReceivedCallbacks(block)
      _ <- combined.stop()
      _ <- a.stop()
      _ <- b.stop()
    } yield assert(seen.asScala.toVector.sorted == Vector("a", "b"))
  }

  behavior of "WalletCallbackStreamManager.+"

  it must "add two managers without nesting them" in {
    val noop: OnTransactionProcessed = _ => Future.unit
    val a =
      WalletCallbackStreamManager(WalletCallbacks.onTransactionProcessed(noop),
                                  maxBufferSize = 16)
    val b =
      WalletCallbackStreamManager(WalletCallbacks.onTransactionProcessed(noop),
                                  maxBufferSize = 16)

    val combined = a + b match {
      case m: WalletCallbackStreamManager => m
      case other => fail(s"Expected a WalletCallbackStreamManager: $other")
    }
    val notNested =
      !combined.callbacks.isInstanceOf[WalletCallbackStreamManager]
    for {
      _ <- combined.stop()
      _ <- a.stop()
      _ <- b.stop()
    } yield {
      assert(notNested)
      assert(combined.onTransactionProcessed.size == 2)
    }
  }

  behavior of "DLCWalletCallbackStreamManager.+"

  it must "add two managers without nesting them" in {
    val noop: OnDLCStateChange = _ => Future.unit
    val a =
      DLCWalletCallbackStreamManager(DLCWalletCallbacks.onDLCStateChange(noop),
                                     maxBufferSize = 16)
    val b =
      DLCWalletCallbackStreamManager(DLCWalletCallbacks.onDLCStateChange(noop),
                                     maxBufferSize = 16)

    val combined = a + b match {
      case m: DLCWalletCallbackStreamManager => m
      case other => fail(s"Expected a DLCWalletCallbackStreamManager: $other")
    }
    val notNested =
      !combined.callbacks.isInstanceOf[DLCWalletCallbackStreamManager]
    for {
      _ <- combined.stop()
      _ <- a.stop()
      _ <- b.stop()
    } yield {
      assert(notNested)
      assert(combined.onStateChange.size == 2)
    }
  }
}
