package org.bitcoins.wallet.internal

import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.wallet.db.SpendingInfoDb
import org.bitcoins.core.consensus.Consensus
import org.bitcoins.core.wallet.utxo.*
import org.bitcoins.crypto.DoubleSha256DigestBE

/** Every rule for how a utxo's [[TxoState]] changes, in one place.
  *
  * This is pure: it never reads or writes the database. Callers work out what
  * happened to a utxo, describe it as a [[TxoStateMachine.TxoEvent]], and write
  * the utxo that [[TxoStateMachine.transition]] returns.
  *
  * A transition that should never happen throws, as the wallet did before these
  * rules were collected here.
  */
object TxoStateMachine extends BitcoinSLogger {

  sealed trait TxoEvent

  object TxoEvent {

    /** The transaction that created the utxo now has `confs` confirmations */
    case class ReceiveConfirmations(confs: Int) extends TxoEvent

    /** The transaction that spends the utxo now has `confs` confirmations */
    case class SpendConfirmations(confs: Int) extends TxoEvent

    /** We saw a transaction that spends the utxo */
    case class Spent(spendingTxId: DoubleSha256DigestBE) extends TxoEvent

    /** The wallet is reserving the utxo to fund a transaction */
    case object Reserve extends TxoEvent

    /** The wallet released its reservation of the utxo. The utxo goes to
      * [[TxoState.PendingConfirmationsReceived]], and callers then apply
      * [[ReceiveConfirmations]] to put it in the state its confirmations call
      * for.
      */
    case object Unreserve extends TxoEvent
  }

  /** The states a utxo can be reserved from. [[SpendingInfoDAO]] checks this in
    * the same SQL statement that reserves the utxos, so two callers can't
    * reserve the same utxo.
    */
  val reservableStates: Set[TxoState] = TxoState.receivedStates

  /** The state of a utxo we have just found, given the confirmations of the
    * transaction that created it
    */
  def initialState(
      isCoinbase: Boolean,
      confs: Int,
      requiredConfirmations: Int
  ): TxoState = {
    if (isCoinbase && confs <= Consensus.coinbaseMaturity) {
      TxoState.ImmatureCoinbase
    } else {
      receiveConfsState(confs, requiredConfirmations)
    }
  }

  /** Given a number of confirmations and the required confirmations for the
    * wallet this method returns the appropriate [[ReceivedState]] for the
    * number of confirmations
    */
  def receiveConfsState(
      confs: Int,
      requiredConfirmations: Int
  ): ReceivedState = {
    if (confs < 0) {
      sys.error(
        s"Cannot have negative confirmations, got=$confs. Did the block get reorged or exist?"
      )
    } else if (confs == 0) {
      TxoState.BroadcastReceived
    } else if (confs >= requiredConfirmations) {
      TxoState.ConfirmedReceived
    } else {
      TxoState.PendingConfirmationsReceived
    }
  }

  /** When we find a utxo that is already in the database, whether to keep the
    * existing record instead of writing the new one. We keep it when it is
    * spent (or reserved) and the new one says the utxo is unspent, so seeing
    * the receiving transaction again can't undo a spend.
    */
  def keepExisting(existing: TxoState, found: TxoState): Boolean = {
    existing.isInstanceOf[SpentState] && found.isInstanceOf[ReceivedState]
  }

  /** Applies `event` to `txo`.
    * @return
    *   the updated utxo, or None if the utxo must not be written again
    */
  def transition(
      txo: SpendingInfoDb,
      event: TxoEvent,
      requiredConfirmations: Int
  ): Option[SpendingInfoDb] = {
    event match {
      case TxoEvent.ReceiveConfirmations(confs) =>
        Some(receiveConfirmations(txo, confs, requiredConfirmations))
      case TxoEvent.SpendConfirmations(confs) =>
        Some(spendConfirmations(txo, confs, requiredConfirmations))
      case TxoEvent.Spent(spendingTxId) =>
        spent(txo, spendingTxId)
      case TxoEvent.Reserve =>
        Some(txo.copyWithState(TxoState.Reserved))
      case TxoEvent.Unreserve =>
        Some(txo.copyWithState(TxoState.PendingConfirmationsReceived))
    }
  }

  private def receiveConfirmations(
      txo: SpendingInfoDb,
      confs: Int,
      requiredConfirmations: Int
  ): SpendingInfoDb = {
    txo.state match {
      case TxoState.ImmatureCoinbase =>
        if (confs > Consensus.coinbaseMaturity) {
          if (confs >= requiredConfirmations)
            txo.copyWithState(TxoState.ConfirmedReceived)
          else
            txo.copyWithState(TxoState.PendingConfirmationsReceived)
        } else txo
      case TxoState.PendingConfirmationsReceived | TxoState.BroadcastReceived |
          TxoState.ConfirmedReceived =>
        val state = receiveConfsState(confs, requiredConfirmations)
        txo.copyWithState(state)
      case TxoState.Reserved =>
        // do nothing if we have reserved the utxo
        txo
      case state: SpentState =>
        sys.error(s"Cannot update spendingInfoDb in spent state=$state")
    }
  }

  private def spendConfirmations(
      txo: SpendingInfoDb,
      confs: Int,
      requiredConfirmations: Int
  ): SpendingInfoDb = {
    txo.state match {
      case TxoState.ImmatureCoinbase =>
        sys.error(
          s"Cannot update txo with received state=${TxoState.ImmatureCoinbase}"
        )
      case TxoState.Reserved | TxoState.PendingConfirmationsSpent |
          TxoState.ConfirmedSpent | TxoState.BroadcastSpent |
          TxoState.PendingConfirmationsReceived | TxoState.BroadcastReceived |
          TxoState.ConfirmedReceived =>
        if (confs >= requiredConfirmations) {
          txo.copyWithState(TxoState.ConfirmedSpent)
        } else if (confs == 0) {
          txo.copyWithState(TxoState.BroadcastSpent)
        } else {
          txo.copyWithState(TxoState.PendingConfirmationsSpent)
        }
    }
  }

  private def spent(
      txo: SpendingInfoDb,
      spendingTxId: DoubleSha256DigestBE
  ): Option[SpendingInfoDb] = {
    txo.state match {
      case TxoState.ConfirmedReceived | TxoState.PendingConfirmationsReceived |
          TxoState.BroadcastReceived =>
        val updated =
          txo
            .copyWithSpendingTxId(spendingTxId)
            .copyWithState(state = TxoState.BroadcastSpent)
        logger.debug(
          s"Marked utxo=${updated.toHumanReadableString} as state=${updated.state}"
        )
        Some(updated)
      case TxoState.Reserved =>
        val updated =
          txo
            .copyWithSpendingTxId(spendingTxId)
            .copyWithState(state = TxoState.BroadcastSpent)
        Some(updated)
      case TxoState.BroadcastSpent =>
        if (!txo.spendingTxIdOpt.contains(spendingTxId)) {
          logger.warn(
            s"Updating the spendingTxId of a transaction that is already spent, " +
              s"old state=${TxoState.BroadcastSpent} old spendingTxId=${txo.spendingTxIdOpt
                  .map(_.hex)} new spendingTxId=${spendingTxId.hex}"
          )
        }
        val updated =
          txo.copyWithSpendingTxId(spendingTxId)
        Some(updated)
      case TxoState.ImmatureCoinbase =>
        throw new RuntimeException(
          s"Attempting to spend an ImmatureCoinbase ${txo.outPoint.hex}, this should not be possible until it is confirmed."
        )
      case TxoState.ConfirmedSpent | TxoState.PendingConfirmationsSpent =>
        if (!txo.spendingTxIdOpt.contains(spendingTxId)) {
          throw new RuntimeException(
            s"Attempted to mark an already spent utxo ${txo.outPoint.hex} with a new spending tx ${spendingTxId.hex}"
          )
        } else {
          // do not want to update again
          None
        }
    }
  }
}
