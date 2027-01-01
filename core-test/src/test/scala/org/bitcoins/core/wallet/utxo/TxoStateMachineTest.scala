package org.bitcoins.core.wallet.utxo

import org.bitcoins.core.api.wallet.db.{SegwitV0SpendingInfo, SpendingInfoDb}
import org.bitcoins.core.currency.Bitcoins
import org.bitcoins.core.hd.{HDChainType, HDCoinType, SegWitHDPath}
import org.bitcoins.core.number.UInt32
import org.bitcoins.core.protocol.script.{P2WPKHWitnessSPKV0, P2WPKHWitnessV0}
import org.bitcoins.core.protocol.transaction.{
  TransactionOutPoint,
  TransactionOutput
}
import org.bitcoins.core.wallet.utxo.TxoState.*
import org.bitcoins.core.wallet.utxo.TxoStateMachine.TxoEvent
import org.bitcoins.crypto.{DoubleSha256DigestBE, ECPublicKey}
import org.bitcoins.testkitcore.util.BitcoinSUnitTest

import scala.util.{Failure, Success, Try}

/** The whole transition table of [[TxoStateMachine]]: every state with every
  * event. If a rule changes, the row for it here has to change too.
  */
class TxoStateMachineTest extends BitcoinSUnitTest {

  behavior of "TxoStateMachine"

  private val requiredConfs = 6

  /** the spending tx of utxos that start in a spent state */
  private val spendingTxId = DoubleSha256DigestBE.fromHex("aa" * 32)
  private val otherTxId = DoubleSha256DigestBE.fromHex("bb" * 32)

  private val spentStates: Vector[TxoState] =
    Vector(BroadcastSpent, PendingConfirmationsSpent, ConfirmedSpent)

  private val base: SpendingInfoDb = {
    val key = ECPublicKey.freshPublicKey
    SegwitV0SpendingInfo(
      outPoint = TransactionOutPoint(DoubleSha256DigestBE.fromHex("cc" * 32),
                                     UInt32.one),
      output = TransactionOutput(Bitcoins.one, P2WPKHWitnessSPKV0(key)),
      privKeyPath = SegWitHDPath(HDCoinType.Testnet,
                                 accountIndex = 0,
                                 HDChainType.External,
                                 addressIndex = 0),
      scriptWitness = P2WPKHWitnessV0(key),
      state = ConfirmedReceived,
      spendingTxIdOpt = None,
      id = None
    )
  }

  /** A utxo in `state`. Spent states need a spending txid, so those always get
    * one; `withSpendingTx` gives one to the other states too, like the wallet
    * does before it applies spend confirmations.
    */
  private def utxoIn(
      state: TxoState,
      withSpendingTx: Boolean): SpendingInfoDb = {
    val txo =
      if (withSpendingTx || spentStates.contains(state))
        base.copyWithSpendingTxId(spendingTxId)
      else base
    txo.copyWithState(state)
  }

  sealed trait Outcome
  case class To(state: TxoState) extends Outcome
  case object NoWrite extends Outcome
  case object Throws extends Outcome

  private val receiveTable: Vector[(TxoState, Int, Outcome)] = {
    val unspent = for {
      state <- Vector(BroadcastReceived,
                      PendingConfirmationsReceived,
                      ConfirmedReceived)
      row <- Vector(
        (state, -1, Throws),
        (state, 0, To(BroadcastReceived)),
        (state, 1, To(PendingConfirmationsReceived)),
        (state, requiredConfs, To(ConfirmedReceived)),
        (state, 101, To(ConfirmedReceived))
      )
    } yield row
    val coinbase = Vector(
      (ImmatureCoinbase, -1, To(ImmatureCoinbase)),
      (ImmatureCoinbase, 0, To(ImmatureCoinbase)),
      (ImmatureCoinbase, 1, To(ImmatureCoinbase)),
      (ImmatureCoinbase, requiredConfs, To(ImmatureCoinbase)),
      (ImmatureCoinbase, 100, To(ImmatureCoinbase)),
      (ImmatureCoinbase, 101, To(ConfirmedReceived))
    )
    val reserved =
      Vector(-1, 0, 1, requiredConfs).map(c => (Reserved, c, To(Reserved)))
    val spent = for {
      state <- spentStates
      c <- Vector(0, 1, requiredConfs)
    } yield (state, c, Throws)
    unspent ++ coinbase ++ reserved ++ spent
  }

  private val spendTable: Vector[(TxoState, Int, Outcome)] = {
    val coinbase =
      Vector(0, 1, requiredConfs).map(c => (ImmatureCoinbase, c, Throws))
    val others = for {
      state <- TxoState.all.filterNot(_ == ImmatureCoinbase)
      row <- Vector(
        // negative confirmations are not rejected for spends
        (state, -1, To(PendingConfirmationsSpent)),
        (state, 0, To(BroadcastSpent)),
        (state, 1, To(PendingConfirmationsSpent)),
        (state, requiredConfs, To(ConfirmedSpent))
      )
    } yield row
    coinbase ++ others
  }

  /** (state, spent by the tx the utxo already records?, outcome) */
  private val spentTable: Vector[(TxoState, Boolean, Outcome)] = {
    val unspent = for {
      state <- Vector(BroadcastReceived,
                      PendingConfirmationsReceived,
                      ConfirmedReceived,
                      Reserved)
      same <- Vector(true, false)
    } yield (state, same, To(BroadcastSpent))
    unspent ++ Vector(
      (ImmatureCoinbase, true, Throws),
      (ImmatureCoinbase, false, Throws),
      (BroadcastSpent, true, To(BroadcastSpent)),
      (BroadcastSpent, false, To(BroadcastSpent)),
      (PendingConfirmationsSpent, true, NoWrite),
      (PendingConfirmationsSpent, false, Throws),
      (ConfirmedSpent, true, NoWrite),
      (ConfirmedSpent, false, Throws)
    )
  }

  private def run(txo: SpendingInfoDb, event: TxoEvent): Outcome = {
    Try(TxoStateMachine.transition(txo, event, requiredConfs)) match {
      case Success(Some(updated)) =>
        assert(updated.outPoint == txo.outPoint)
        To(updated.state)
      case Success(None) => NoWrite
      case Failure(_)    => Throws
    }
  }

  it must "cover every state for every event" in {
    val all = TxoState.all.toSet
    assert(receiveTable.map(_._1).toSet == all)
    assert(spendTable.map(_._1).toSet == all)
    assert(spentTable.map(_._1).toSet == all)
  }

  it must "apply receive confirmations" in {
    receiveTable.foreach { case (state, confs, expected) =>
      withClue(s"state=$state confs=$confs") {
        assert(
          run(utxoIn(state, withSpendingTx = false),
              TxoEvent.ReceiveConfirmations(confs)) == expected)
      }
    }
    succeed
  }

  it must "apply spend confirmations" in {
    spendTable.foreach { case (state, confs, expected) =>
      withClue(s"state=$state confs=$confs") {
        assert(
          run(utxoIn(state, withSpendingTx = true),
              TxoEvent.SpendConfirmations(confs)) == expected)
      }
    }
    succeed
  }

  it must "apply a spend" in {
    spentTable.foreach { case (state, same, expected) =>
      val txId = if (same) spendingTxId else otherTxId
      val txo = utxoIn(state, withSpendingTx = false)
      withClue(s"state=$state sameSpendingTx=$same") {
        assert(run(txo, TxoEvent.Spent(txId)) == expected)
        expected match {
          case To(_) =>
            val updated = TxoStateMachine
              .transition(txo, TxoEvent.Spent(txId), requiredConfs)
              .get
            assert(updated.spendingTxIdOpt.contains(txId))
          case NoWrite | Throws => ()
        }
      }
    }
    succeed
  }

  it must "reserve and unreserve from any state" in {
    TxoState.all.foreach { state =>
      withClue(s"state=$state") {
        assert(run(utxoIn(state, withSpendingTx = false),
                   TxoEvent.Reserve) == To(Reserved))
        assert(run(utxoIn(state, withSpendingTx = false),
                   TxoEvent.Unreserve) == To(PendingConfirmationsReceived))
      }
    }
    succeed
  }

  it must "only reserve utxos in a received state" in {
    assert(TxoStateMachine.reservableStates == TxoState.receivedStates)
  }

  it must "pick the initial state of a new utxo" in {
    val rows = Vector(
      // (isCoinbase, confs, expected)
      (false, 0, BroadcastReceived),
      (false, 1, PendingConfirmationsReceived),
      (false, requiredConfs, ConfirmedReceived),
      (true, 0, ImmatureCoinbase),
      (true, 100, ImmatureCoinbase),
      (true, 101, ConfirmedReceived)
    )
    rows.foreach { case (isCoinbase, confs, expected) =>
      withClue(s"isCoinbase=$isCoinbase confs=$confs") {
        assert(
          TxoStateMachine.initialState(isCoinbase,
                                       confs,
                                       requiredConfs) == expected)
      }
    }
    assertThrows[RuntimeException](
      TxoStateMachine.initialState(isCoinbase = false, -1, requiredConfs))
  }

  it must "keep an existing spent or reserved utxo over a newly found unspent one" in {
    for {
      existing <- TxoState.all
      found <- TxoState.all
    } {
      val existingSpent =
        existing == Reserved || spentStates.contains(existing)
      val foundUnspent =
        !(found == Reserved || spentStates.contains(found))
      withClue(s"existing=$existing found=$found") {
        assert(
          TxoStateMachine
            .keepExisting(existing, found) == (existingSpent && foundUnspent))
      }
    }
    succeed
  }
}
