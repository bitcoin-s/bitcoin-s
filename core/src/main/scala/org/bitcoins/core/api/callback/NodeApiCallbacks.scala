package org.bitcoins.core.api.callback

import org.bitcoins.core.api.{Callback, CallbackHandler}
import org.bitcoins.core.protocol.blockchain.Block
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.core.util.StartStopAsync

import scala.concurrent.{ExecutionContext, Future}

/** Callback for handling a received block */
trait OnBlockReceived extends Callback[Block]
trait OnTxReceived extends Callback[Transaction]

/** Callbacks for blocks and transactions received from a node. Implementations
  * that run callbacks on their own resources (e.g. a stream) release them in
  * [[stop]].
  */
trait NodeApiCallbacks[T <: ModuleCallbacks[T]]
    extends ModuleCallbacks[T]
    with StartStopAsync[Unit] {
  def onBlockReceived: CallbackHandler[Block, OnBlockReceived]
  def executeOnBlockReceivedCallbacks(
      block: Block
  )(implicit ec: ExecutionContext): Future[Unit] = {
    onBlockReceived.execute(block)
  }

  def onTxReceived: CallbackHandler[Transaction, OnTxReceived]
  def executeOnTxReceivedCallbacks(
      tx: Transaction
  )(implicit ec: ExecutionContext): Future[Unit] = {
    onTxReceived.execute(tx)
  }

}
