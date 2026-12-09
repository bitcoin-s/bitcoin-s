package org.bitcoins.server

import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.model.HttpEntity
import org.apache.pekko.http.scaladsl.server.Directives.complete
import org.apache.pekko.http.scaladsl.server.Route
import org.apache.pekko.stream.Materializer
import org.bitcoins.commons.jsonmodels.server.{DLCDataFromFile, GetDLCOffer}
import org.bitcoins.commons.rpc.*
import org.bitcoins.commons.serializers.Picklers
import org.bitcoins.commons.serializers.Picklers.*
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.wallet.db.SpendingInfoDb
import org.bitcoins.core.currency.*
import org.bitcoins.core.protocol.tlv.*
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.core.wallet.fee.{FeeUnit, SatoshisPerVirtualByte}
import org.bitcoins.core.wallet.rescan.RescanState
import org.bitcoins.core.wallet.rescan.RescanState.RescanDone
import org.bitcoins.core.wallet.utxo.{
  AddressLabelTagName,
  AddressLabelTagType,
  TxoState
}
import org.bitcoins.crypto.NetworkElement
import org.bitcoins.keymanager.*
import org.bitcoins.keymanager.config.KeyManagerAppConfig
import org.bitcoins.server.routes.{Server, ServerCommand, ServerRoute}
import org.bitcoins.wallet.WalletHolder
import org.bitcoins.wallet.config.WalletAppConfig
import ujson.*
import upickle.default.*

import java.nio.file.{Files, Path}
import java.time.Instant
import scala.concurrent.duration.DurationInt
import scala.concurrent.{Await, Future}
import scala.util.{Failure, Success}

case class WalletRoutes(loadWalletApi: DLCWalletLoaderApi)(implicit
    system: ActorSystem
) extends ServerRoute
    with BitcoinSLogger {
  import system.dispatcher

  /** The loaded wallet that requests should be directed against */
  private val wallet: WalletHolder = loadWalletApi.walletHolder

  /** Looked up on every use so that it always belongs to the loaded wallet */
  implicit private def kmConf: KeyManagerAppConfig = loadWalletApi.kmConf

  private var rescanStateOpt: Option[RescanState] = None

  private def spendingInfoDbToJson(spendingInfoDb: SpendingInfoDb): Value = {
    Obj(
      "outpoint" -> Obj(
        "txid" -> Str(spendingInfoDb.txid.hex),
        "vout" -> Num(spendingInfoDb.outPoint.vout.toLong.toDouble)
      ),
      "value" -> Num(spendingInfoDb.output.value.satoshis.toLong.toDouble)
    )
  }

  implicit val materializer: Materializer =
    Materializer.createMaterializer(system)

  private def handleBroadcastable(
      tx: Transaction,
      noBroadcast: Boolean
  ): Future[NetworkElement] = {
    if (noBroadcast) {
      Future.successful(tx)
    } else {
      wallet.broadcastTransaction(tx).map(_ => tx.txIdBE)
    }
  }

  private def handleDestinationOpt(
      returnedStr: String,
      destinationOpt: Option[Path]
  ): String = {
    destinationOpt match {
      case Some(path) =>
        Files.write(path, returnedStr.getBytes)
        val absPath = path.toAbsolutePath.toString
        s"Written to $absPath"
      case None => returnedStr
    }
  }

  override def handleCommand: PartialFunction[ServerCommand, Route] = {

    case ServerCommand("isempty", _) =>
      complete {
        wallet.isEmpty().map { empty =>
          Server.httpSuccess(empty)
        }
      }

    case ServerCommand("walletinfo", _) =>
      complete {
        getInfo.map { json =>
          Server.httpSuccess(json)
        }
      }

    case ServerCommand("getbalance", arr) =>
      withValidServerCommand(GetBalance.fromJsArr(arr)) {
        case GetBalance(isSats) =>
          complete {
            wallet.getBalance().map { balance =>
              val result: Double =
                formatCurrencyUnit(currencyUnit = balance, isSats = isSats)
              Server.httpSuccess(result)
            }
          }
      }

    case ServerCommand("getconfirmedbalance", arr) =>
      withValidServerCommand(GetBalance.fromJsArr(arr)) {
        case GetBalance(isSats) =>
          complete {
            wallet.getConfirmedBalance().map { balance =>
              val result: Double =
                formatCurrencyUnit(currencyUnit = balance, isSats = isSats)
              Server.httpSuccess(result)
            }
          }
      }

    case ServerCommand("getunconfirmedbalance", arr) =>
      withValidServerCommand(GetBalance.fromJsArr(arr)) {
        case GetBalance(isSats) =>
          complete {
            wallet.getUnconfirmedBalance().map { balance =>
              val result: Double =
                formatCurrencyUnit(currencyUnit = balance, isSats = isSats)
              Server.httpSuccess(result)
            }
          }
      }

    case ServerCommand("getbalances", arr) =>
      GetBalance.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(GetBalance(isSats)) =>
          complete {
            for {
              confirmed <- wallet.getConfirmedBalance()
              unconfirmed <- wallet.getUnconfirmedBalance()
              reservedUtxos <- wallet.utxoHandling.getUtxos(TxoState.Reserved)
            } yield {

              val reserved = reservedUtxos.map(_.output.value).sum
              val total = confirmed + unconfirmed + reserved

              val json = Obj(
                "confirmed" -> Num(
                  formatCurrencyUnit(confirmed, isSats).toDouble
                ),
                "unconfirmed" -> Num(
                  formatCurrencyUnit(unconfirmed, isSats).toDouble
                ),
                "reserved" -> Num(
                  formatCurrencyUnit(reserved, isSats).toDouble
                ),
                "total" -> Num(formatCurrencyUnit(total, isSats).toDouble)
              )
              Server.httpSuccess(json)
            }
          }
      }

    case ServerCommand("getnewaddress", arr) =>
      withValidServerCommand(GetNewAddress.fromJsArr(arr)) {
        case GetNewAddress(labelOpt) =>
          complete {
            val addressF = labelOpt match {
              case Some(label) =>
                wallet.addressHandling.getNewAddress(Vector(label))
              case None =>
                wallet.addressHandling.getNewAddress()
            }
            addressF.map(address => Server.httpSuccess(address))
          }
      }

    case ServerCommand("gettransaction", arr) =>
      withValidServerCommand(GetTransaction.fromJsArr(arr)) {
        case GetTransaction(txId) =>
          complete {
            val resultF = wallet.transactionProcessing.findByTxId(txId).map {
              case None =>
                Server.httpSuccess(ujson.Null)
              case Some(txDb) =>
                Server.httpSuccess(txDb.transaction.hex)
            }
            resultF
          }
      }

    case ServerCommand("lockunspent", arr) =>
      withValidServerCommand(LockUnspent.fromJsArr(arr)) {
        case LockUnspent(unlock, outputParams) =>
          complete {
            val func: Vector[SpendingInfoDb] => Future[Vector[SpendingInfoDb]] =
              utxos => {
                if (unlock) wallet.utxoHandling.unmarkUTXOsAsReserved(utxos)
                else wallet.utxoHandling.markUTXOsAsReserved(utxos)
              }

            for {
              utxos <-
                if (unlock) {
                  wallet.utxoHandling.getUtxos(TxoState.Reserved)
                } else wallet.utxoHandling.getUtxos()

              filtered =
                if (outputParams.nonEmpty) {
                  utxos.filter(utxo =>
                    outputParams.exists(_.outPoint == utxo.outPoint))
                } else utxos

              reserved <- func(filtered)
            } yield Server.httpSuccess(reserved.nonEmpty)
          }
      }

    case ServerCommand("labeladdress", arr) =>
      withValidServerCommand(LabelAddress.fromJsArr(arr)) {
        case LabelAddress(address, label) =>
          complete {
            wallet.addressHandling.tagAddress(address, label).map { tagDb =>
              Server.httpSuccess(
                s"Added label \'${tagDb.tagName.name}\' to ${tagDb.address.value}"
              )
            }
          }
      }

    case ServerCommand("getaddresstags", arr) =>
      withValidServerCommand(GetAddressTags.fromJsArr(arr)) {
        case GetAddressTags(address) =>
          complete {
            wallet.addressHandling.getAddressTags(address).map { tagDbs =>
              val retStr = tagDbs.map(_.tagName.name)
              Server.httpSuccess(retStr)
            }
          }
      }

    case ServerCommand("getaddresslabel", arr) =>
      withValidServerCommand(GetAddressLabel.fromJsArr(arr)) {
        case GetAddressLabel(address) =>
          complete {
            wallet.addressHandling
              .getAddressTags(address, AddressLabelTagType)
              .map { tagDbs =>
                val retStr = tagDbs.map(_.tagName.name)
                Server.httpSuccess(retStr)
              }
          }
      }

    case ServerCommand("getaddresslabels", _) =>
      complete {
        val allTagsF = wallet.addressHandling.getAddressTags()
        for {
          allTags <- allTagsF
          grouped = allTags.groupBy(_.address)
        } yield {
          val json: Vector[ujson.Obj] = grouped.map { case (address, labels) =>
            val tagNames: Vector[ujson.Str] =
              labels.map(l => ujson.Str(l.tagName.name))
            ujson.Obj(
              ("address", address.toString),
              ("labels", ujson.Arr.from(tagNames))
            )
          }.toVector
          Server.httpSuccess(ujson.Arr.from(json))
        }
      }
    case ServerCommand("dropaddresslabel", arr) =>
      withValidServerCommand(DropAddressLabel.fromJsArr(arr)) {
        case DropAddressLabel(address, label) =>
          complete {
            val tagName = AddressLabelTagName(label)
            val droppedF =
              wallet.addressHandling.dropAddressTagName(address, tagName)
            droppedF.map(handleTagResponse)
          }
      }
    case ServerCommand("dropaddresslabels", arr) =>
      withValidServerCommand(DropAddressLabels.fromJsArr(arr)) {
        case DropAddressLabels(address) =>
          complete {
            val droppedF =
              wallet.addressHandling.dropAddressTagType(address,
                                                        AddressLabelTagType)
            droppedF.map(handleTagResponse)
          }
      }

    case ServerCommand("getdlcoffer", arr) =>
      GetDLCOffer.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(GetDLCOffer(tempContractId)) =>
          complete {
            for {
              dlcOpt <- wallet.findDLCByTemporaryContractId(tempContractId)
              dlc = dlcOpt.getOrElse(
                throw new IllegalArgumentException(
                  s"Cannot find a DLC with temp contact ID $tempContractId"
                )
              )
              offerOpt <- wallet.getDLCOffer(dlc.dlcId)
              offer = offerOpt.getOrElse(
                throw new IllegalArgumentException(
                  s"Cannot find an offer with for DLC ID ${dlc.dlcId}"
                )
              )
            } yield {
              Server.httpSuccess(offer.toMessage.hex)
            }
          }
      }

    case ServerCommand("getdlcs", arr) =>
      GetDLCs.fromJsArr(arr) match {
        case Success(GetDLCs(Some(contactId))) =>
          complete {
            wallet.listDLCsByContact(contactId).map { dlcs =>
              Server.httpSuccess(dlcs.map(writeJs(_)))
            }
          }
        case Success(GetDLCs(None)) =>
          complete {
            wallet.listDLCs().map { dlcs =>
              Server.httpSuccess(dlcs.map(writeJs(_)))
            }
          }
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
      }

    case ServerCommand("getdlc", arr) =>
      GetDLC.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(GetDLC(paramHash)) =>
          complete {
            wallet.findDLC(paramHash).map {
              case None => Server.httpSuccess(ujson.Null)
              case Some(dlc) =>
                Server.httpSuccess(writeJs(dlc))
            }
          }
      }

    case ServerCommand("canceldlc", arr) =>
      GetDLC.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(GetDLC(paramHash)) =>
          complete {
            wallet.cancelDLC(paramHash).map { _ =>
              Server.httpSuccess("Success")
            }
          }
      }

    case ServerCommand("createdlcoffer", arr) =>
      CreateDLCOffer.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(
              CreateDLCOffer(
                contractInfo,
                collateral,
                feeRateOpt,
                locktimeOpt,
                refundLT,
                payoutAddressOpt,
                changeAddressOpt,
                peerAddressOpt
              )
            ) =>
          complete {
            val announcements = contractInfo.oracleInfo match {
              case OracleInfoV0TLV(announcement)        => Vector(announcement)
              case OracleInfoV1TLV(_, announcements)    => announcements
              case OracleInfoV2TLV(_, announcements, _) => announcements
            }
            if (!announcements.forall(_.validateSignature)) {
              throw new RuntimeException(
                s"Received Oracle announcement with invalid signature! ${announcements
                    .map(_.hex)}"
              )
            }

            val offerF = locktimeOpt match {
              case Some(locktime) =>
                wallet
                  .createDLCOffer(
                    contractInfo,
                    collateral,
                    feeRateOpt,
                    locktime,
                    refundLT,
                    peerAddressOpt,
                    payoutAddressOpt,
                    changeAddressOpt
                  )
              case None =>
                wallet
                  .createDLCOffer(
                    contractInfo,
                    collateral,
                    feeRateOpt,
                    refundLT,
                    peerAddressOpt,
                    payoutAddressOpt,
                    changeAddressOpt
                  )
            }

            offerF.map { offer =>
              Server.httpSuccess(offer.toMessage.hex)
            }
          }
      }

    case ServerCommand("acceptdlcoffer", arr) =>
      AcceptDLCOffer.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(
              AcceptDLCOffer(
                offer,
                payoutAddressOpt,
                changeAddressOpt,
                peerAddressOpt
              )
            ) =>
          complete {
            wallet
              .acceptDLCOffer(
                offer.tlv,
                peerAddressOpt,
                payoutAddressOpt,
                changeAddressOpt
              )
              .map { accept =>
                Server.httpSuccess(accept.toMessage.hex)
              }
          }
      }

    case ServerCommand("acceptdlcofferfromfile", arr) =>
      DLCDataFromFile.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(
              DLCDataFromFile(path, destOpt, payoutAddressOpt, changeAddressOpt)
            ) =>
          complete {

            val hex = Files.readAllLines(path).get(0)

            val offerMessage = LnMessageFactory(DLCOfferTLV)
              .fromHexT(hex)
              .getOrElse(LnMessage(DLCOfferTLV.fromHex(hex)))

            wallet
              .acceptDLCOffer(
                offerMessage.tlv,
                None,
                payoutAddressOpt,
                changeAddressOpt
              )
              .map { accept =>
                val ret = handleDestinationOpt(accept.toMessage.hex, destOpt)
                Server.httpSuccess(ret)
              }
          }
      }

    case ServerCommand("signdlc", arr) =>
      SignDLC.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(SignDLC(accept)) =>
          complete {
            wallet
              .signDLC(accept.tlv)
              .map { sign =>
                Server.httpSuccess(sign.toMessage.hex)
              }
          }
      }

    case ServerCommand("signdlcfromfile", arr) =>
      DLCDataFromFile.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(DLCDataFromFile(path, destOpt, _, _)) =>
          complete {

            val hex = Files.readAllLines(path).get(0)

            val acceptMessage = LnMessageFactory(DLCAcceptTLV)
              .fromHexT(hex)
              .getOrElse(LnMessage(DLCAcceptTLV.fromHex(hex)))

            wallet
              .signDLC(acceptMessage.tlv)
              .map { sign =>
                val ret = handleDestinationOpt(sign.toMessage.hex, destOpt)
                Server.httpSuccess(ret)
              }
          }
      }

    case ServerCommand("adddlcsigs", arr) =>
      AddDLCSigs.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(AddDLCSigs(sigs)) =>
          complete {
            wallet.addDLCSigs(sigs.tlv).map { db =>
              Server.httpSuccess(
                s"Successfully added sigs to DLC ${db.contractIdOpt.get.toHex}"
              )
            }
          }
      }

    case ServerCommand("adddlcsigsfromfile", arr) =>
      DLCDataFromFile.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(DLCDataFromFile(path, _, _, _)) =>
          complete {

            val hex = Files.readAllLines(path).get(0)

            val signMessage = LnMessageFactory(DLCSignTLV)
              .fromHexT(hex)
              .getOrElse(LnMessage(DLCSignTLV.fromHex(hex)))

            wallet.addDLCSigs(signMessage.tlv).map { db =>
              Server.httpSuccess(
                s"Successfully added sigs to DLC ${db.contractIdOpt.get.toHex}"
              )
            }
          }
      }

    case ServerCommand("adddlcsigsandbroadcast", arr) =>
      AddDLCSigs.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(AddDLCSigs(sigs)) =>
          complete {
            for {
              _ <- wallet.addDLCSigs(sigs.tlv)
              tx <- wallet.broadcastDLCFundingTx(sigs.tlv.contractId)
            } yield Server.httpSuccess(tx.txIdBE.hex)
          }
      }

    case ServerCommand("adddlcsigsandbroadcastfromfile", arr) =>
      DLCDataFromFile.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(DLCDataFromFile(path, _, _, _)) =>
          val hex = Files.readAllLines(path).get(0)

          val signMessage = LnMessageFactory(DLCSignTLV)
            .fromHexT(hex)
            .getOrElse(LnMessage(DLCSignTLV.fromHex(hex)))
          complete {
            for {
              _ <- wallet.addDLCSigs(signMessage.tlv)
              tx <- wallet.broadcastDLCFundingTx(signMessage.tlv.contractId)
            } yield Server.httpSuccess(tx.txIdBE.hex)
          }
      }

    case ServerCommand("getdlcfundingtx", arr) =>
      GetDLCFundingTx.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(GetDLCFundingTx(contractId)) =>
          complete {
            wallet.getDLCFundingTx(contractId).map { tx =>
              Server.httpSuccess(tx.hex)
            }
          }
      }

    case ServerCommand("broadcastdlcfundingtx", arr) =>
      BroadcastDLCFundingTx.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(BroadcastDLCFundingTx(contractId)) =>
          complete {
            wallet.broadcastDLCFundingTx(contractId).map { tx =>
              Server.httpSuccess(tx.txIdBE.hex)
            }
          }
      }

    case ServerCommand("executedlc", arr) =>
      ExecuteDLC.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(ExecuteDLC(contractId, sigs, noBroadcast)) =>
          complete {
            for {
              txOpt <- wallet.executeDLC(contractId, sigs)
              retOpt <- {
                txOpt match {
                  case Some(tx) =>
                    handleBroadcastable(tx, noBroadcast)
                      .map(_.hex)
                      .map(Some(_))
                  case None =>
                    Future.successful(None)
                }
              }
            } yield {
              retOpt match {
                case Some(ret) =>
                  Server.httpSuccess(ret)
                case None =>
                  Server.httpError(
                    s"Cannot execute DLC with contractId=${contractId.toHex}"
                  )
              }
            }
          }
      }

    case ServerCommand("executedlcrefund", arr) =>
      ExecuteDLCRefund.fromJsArr(arr) match {
        case Failure(exception) =>
          complete(Server.httpBadRequest(exception))
        case Success(ExecuteDLCRefund(contractId, noBroadcast)) =>
          complete {
            for {
              tx <- wallet.executeDLCRefund(contractId)
              ret <- handleBroadcastable(tx, noBroadcast)
            } yield {
              Server.httpSuccess(ret.hex)
            }
          }
      }

    case ServerCommand("sendtoaddress", arr) =>
      withValidServerCommand(SendToAddress.fromJsArr(arr)) {
        case SendToAddress(
              address,
              bitcoins,
              satoshisPerVirtualByteOpt,
              noBroadcast
            ) =>
          complete {
            for {
              tx <- wallet.sendFundsHandling.sendToAddress(
                address,
                bitcoins,
                satoshisPerVirtualByteOpt
              )
              retStr <- handleBroadcastable(tx, noBroadcast)
            } yield {
              Server.httpSuccess(retStr.hex)
            }
          }
      }
    case ServerCommand("sendfromoutpoints", arr) =>
      withValidServerCommand(SendFromOutPoints.fromJsArr(arr)) {
        case SendFromOutPoints(
              outPoints,
              address,
              bitcoins,
              satoshisPerVirtualByteOpt
            ) =>
          complete {
            for {
              tx <- wallet.sendFundsHandling.sendFromOutPoints(
                outPoints,
                address,
                bitcoins,
                satoshisPerVirtualByteOpt
              )
              _ <- wallet.broadcastTransaction(tx)
            } yield Server.httpSuccess(tx.txIdBE)
          }
      }

    case ServerCommand("sweepwallet", arr) =>
      withValidServerCommand(SweepWallet.fromJsArr(arr)) {
        case SweepWallet(address, feeRateOpt) =>
          complete {
            val f = for {
              tx <- wallet.sendFundsHandling.sweepWallet(address, feeRateOpt)
              _ <- wallet.broadcastTransaction(tx)
            } yield Server.httpSuccess(tx.txIdBE)

            f.failed.foreach(err => logger.error(s"f.err", err))
            f
          }
      }

    case ServerCommand("sendwithalgo", arr) =>
      withValidServerCommand(SendWithAlgo.fromJsArr(arr)) {
        case SendWithAlgo(address, bitcoins, satoshisPerVirtualByteOpt, algo) =>
          complete {
            for {
              tx <- wallet.sendFundsHandling.sendWithAlgo(
                address,
                bitcoins,
                satoshisPerVirtualByteOpt,
                algo
              )
              _ <- wallet.broadcastTransaction(tx)
            } yield Server.httpSuccess(tx.txIdBE)
          }
      }

    case ServerCommand("signpsbt", arr) =>
      withValidServerCommand(SignPSBT.fromJsArr(arr)) { case SignPSBT(psbt) =>
        complete {
          wallet.sendFundsHandling.signPSBT(psbt).map { signed =>
            Server.httpSuccess(signed.base64)
          }
        }
      }

    case ServerCommand("opreturncommit", arr) =>
      withValidServerCommand(OpReturnCommit.fromJsArr(arr)) {
        case OpReturnCommit(message, hashMessage, satoshisPerVirtualByteOpt) =>
          complete {
            for {
              tx <- wallet.sendFundsHandling.makeOpReturnCommitment(
                message,
                hashMessage,
                satoshisPerVirtualByteOpt
              )
              _ <- wallet.broadcastTransaction(tx)
            } yield {
              Server.httpSuccess(tx.txIdBE)
            }
          }
      }

    case ServerCommand("bumpfeerbf", arr) =>
      withValidServerCommand(BumpFee.fromJsArr(arr)) {
        case BumpFee(txId, feeRate) =>
          complete {
            for {
              tx <- wallet.sendFundsHandling.bumpFeeRBF(txId, feeRate)
              _ <- wallet.broadcastTransaction(tx)
            } yield Server.httpSuccess(tx.txIdBE)
          }
      }

    case ServerCommand("bumpfeecpfp", arr) =>
      withValidServerCommand(BumpFee.fromJsArr(arr)) {
        case BumpFee(txId, feeRate) =>
          complete {
            for {
              tx <- wallet.sendFundsHandling.bumpFeeCPFP(txId, feeRate)
              _ <- wallet.broadcastTransaction(tx)
            } yield Server.httpSuccess(tx.txIdBE)
          }
      }

    case ServerCommand("rescan", arr) =>
      withValidServerCommand(Rescan.fromJsArr(arr)) { case r: Rescan =>
        complete {
          val msgF: Future[String] = if (loadWalletApi.isRescanStateEmpty) {
            handleRescan(r)
          } else {
            val msg = getRescanMsg(RescanState.RescanAlreadyStarted)
            Future.successful(msg)
          }
          msgF.map(msg => Server.httpSuccess(msg))
        }
      }

    case ServerCommand("getutxos", _) =>
      complete {
        wallet.utxoHandling.getUtxos().map { utxos =>
          val json = utxos.map(spendingInfoDbToJson)
          Server.httpSuccess(json)
        }
      }

    case ServerCommand("getreservedutxos", _) =>
      complete {
        wallet.utxoHandling.getUtxos(TxoState.Reserved).map { utxos =>
          val json = utxos.map(spendingInfoDbToJson)
          Server.httpSuccess(json)
        }
      }

    case ServerCommand("getaddresses", _) =>
      complete {
        wallet.addressHandling.getAddresses().map { addressDbs =>
          val addresses = addressDbs.map(_.address)
          Server.httpSuccess(addresses)
        }
      }

    case ServerCommand("getspentaddresses", _) =>
      complete {
        wallet.addressHandling.getSpentAddresses().map { addressDbs =>
          val addresses = addressDbs.map(_.address)
          Server.httpSuccess(addresses)
        }
      }

    case ServerCommand("getfundedaddresses", _) =>
      complete {
        wallet.addressHandling.getFundedAddresses().map { addressDbs =>
          val addressAndValues = addressDbs.map { case (addressDb, value) =>
            Obj(
              "address" -> Str(addressDb.address.value),
              "value" -> Num(value.satoshis.toLong.toDouble)
            )
          }

          Server.httpSuccess(addressAndValues)
        }
      }

    case ServerCommand("getunusedaddresses", _) =>
      complete {
        wallet.addressHandling.getUnusedAddresses().map { addressDbs =>
          val addresses = addressDbs.map(_.address)
          Server.httpSuccess(addresses)
        }
      }

    case ServerCommand("getaccounts", _) =>
      complete {
        wallet.accountHandling.getAccounts().map { accounts =>
          val xpubs = accounts.map(_.xpub)
          Server.httpSuccess(xpubs)
        }
      }

    case ServerCommand("getaddressinfo", arr) =>
      withValidServerCommand(GetAddressInfo.fromJsArr(arr)) {
        case GetAddressInfo(address) =>
          complete {
            wallet.addressHandling.getAddressInfo(address).map {
              case Some(addressInfo) =>
                val json = Obj(
                  "pubkey" -> Str(addressInfo.pubkey.hex),
                  "path" -> Str(addressInfo.path.toString)
                )
                Server.httpSuccess(json)
              case None =>
                Server.httpSuccess("Wallet does not contain address")
            }
          }
      }

    case ServerCommand("createnewaccount", arr) =>
      withValidServerCommand(CreateNewAccount.fromJsArr(arr)) {
        case CreateNewAccount(purpose) =>
          complete {
            for {
              _ <- wallet.accountHandling.createNewAccount(purpose)
              accounts <- wallet.accountHandling.getAccounts()
            } yield {
              val xpubs = accounts.map(_.xpub)
              val json =
                xpubs.map(
                  upickle.default.writeJs(_)(using Picklers.extPubKeyPickler))
              Server.httpSuccess(Arr.from(json))
            }
          }
      }

    case ServerCommand("keymanagerpassphrasechange", arr) =>
      withValidServerCommand(KeyManagerPassphraseChange.fromJsArr(arr)) {
        case KeyManagerPassphraseChange(oldPassword, newPassword) =>
          complete {
            val path = loadWalletApi.walletConf.seedPath
            WalletStorage.changeAesPassword(
              path,
              Some(oldPassword),
              Some(newPassword)
            )

            Server.httpSuccess(ujson.Null)
          }
      }

    case ServerCommand("keymanagerpassphraseset", arr) =>
      withValidServerCommand(KeyManagerPassphraseSet.fromJsArr(arr)) {
        case KeyManagerPassphraseSet(password) =>
          complete {
            val path = loadWalletApi.walletConf.seedPath
            WalletStorage.changeAesPassword(path, None, Some(password))

            Server.httpSuccess(ujson.Null)
          }
      }

    case ServerCommand("importseed", arr) =>
      withValidServerCommand(ImportSeed.fromJsArr(arr)) {
        case ImportSeed(walletNameOpt, mnemonic, passwordOpt) =>
          complete {
            val seedPath = getSeedPath(walletNameOpt)

            val creationTime = Instant.ofEpochSecond(WalletStorage.GENESIS_TIME)

            val mnemonicState = passwordOpt match {
              case Some(pass) =>
                DecryptedMnemonic(
                  mnemonic,
                  creationTime,
                  backupTimeOpt = None,
                  imported = true
                )
                  .encrypt(pass)
              case None =>
                DecryptedMnemonic(
                  mnemonic,
                  creationTime,
                  backupTimeOpt = None,
                  imported = true
                )
            }

            if (Files.exists(seedPath)) {
              logger.warn(
                s"Seed already exists at file path=$seedPath, ignoring import request")
              Server.httpSuccess(ujson.Bool(false))
            } else {
              WalletStorage.writeSeedToDisk(seedPath, mnemonicState)
              Server.httpSuccess(ujson.Bool(true))
            }
          }
      }

    case ServerCommand("exportseed", arr) =>
      withValidServerCommand(ExportSeed.fromJsArr(arr)) {
        case ExportSeed(walletNameOpt, passwordOpt) =>
          complete {
            val seedPath = getSeedPath(walletNameOpt)

            Server.httpSuccess(
              WalletStorage
                .readDecryptedSeedPhraseForBackup(seedPath, passwordOpt)
                .get
            )
          }
      }

    case ServerCommand("markseedasbackedup", arr) =>
      withValidServerCommand(MarkSeedAsBackedUp.fromJsArr(arr)) {
        case MarkSeedAsBackedUp(walletNameOpt, passwordOpt) =>
          complete {
            val seedPath = getSeedPath(walletNameOpt)

            WalletStorage.markSeedAsBackedUp(seedPath, passwordOpt).get
            Server.httpSuccess("ok")
          }
      }

    case ServerCommand("getseedbackuptime", arr) =>
      withValidServerCommand(GetSeedBackupTime.fromJsArr(arr)) {
        case GetSeedBackupTime(walletNameOpt, passwordOpt) =>
          complete {
            val seedPath = getSeedPath(walletNameOpt)

            val backupTimeOpt = WalletStorage
              .getSeedBackupTime(seedPath, passwordOpt)
              .get

            val backupTimeJs: ujson.Value = backupTimeOpt match {
              case Some(value) => ujson.Num(value.getEpochSecond.toDouble)
              case None        => ujson.Null
            }

            Server.httpSuccess(backupTimeJs)
          }
      }

    case ServerCommand("importxprv", arr) =>
      withValidServerCommand(ImportXprv.fromJsArr(arr)) {
        case ImportXprv(walletNameOpt, xprv, passwordOpt) =>
          complete {
            val seedPath = getSeedPath(walletNameOpt)

            val creationTime = Instant.ofEpochSecond(WalletStorage.GENESIS_TIME)

            val mnemonicState = passwordOpt match {
              case Some(pass) =>
                DecryptedExtPrivKey(
                  xprv,
                  creationTime,
                  backupTimeOpt = None,
                  imported = true
                )
                  .encrypt(pass)
              case None =>
                DecryptedExtPrivKey(
                  xprv,
                  creationTime,
                  backupTimeOpt = None,
                  imported = true
                )
            }

            WalletStorage.writeSeedToDisk(seedPath, mnemonicState)

            Server.httpSuccess(ujson.Null)
          }
      }

    case ServerCommand("sendrawtransaction", arr) =>
      withValidServerCommand(SendRawTransaction.fromJsArr(arr)) {
        case SendRawTransaction(tx) =>
          complete {
            wallet.broadcastTransaction(tx).map { _ =>
              Server.httpSuccess(tx.txIdBE)
            }
          }
      }

    case ServerCommand("estimatefee", _) =>
      complete {
        val start = System.currentTimeMillis()
        val feeRateF = getFeeRate()

        feeRateF.map { f =>
          logger.info(s"Retrieved fee rate ${f.toSatsPerVByte}, it took ${System
              .currentTimeMillis() - start}ms")
          Server.httpSuccess(f.toSatsPerVByte)
        }
      }

    case ServerCommand("getdlcwalletaccounting", _) =>
      complete {
        wallet.getWalletAccounting().map { accounting =>
          Server.httpSuccess(writeJs(accounting))
        }
      }

    case ServerCommand("listwallets", _) =>
      complete {
        val list = kmConf.seedFolder.toFile
          .list()
          .toVector
          .flatMap { fn =>
            fn
              .split(WalletStorage.ENCRYPTED_SEED_FILE_NAME)
              .headOption
              .flatMap(wn =>
                if (wn.endsWith("-")) Some(wn.substring(0, wn.length - 1))
                else None)
          }
        Server.httpSuccess(list)
      }

    case ServerCommand("loadwallet", arr) =>
      withValidServerCommand(LoadWallet.fromJsArr(arr)) {
        case LoadWallet(walletNameOpt, aesPasswordOpt, _) =>
          complete {
            loadWalletApi.load(walletNameOpt, aesPasswordOpt).map { _ =>
              val walletName =
                walletNameOpt.getOrElse(WalletAppConfig.DEFAULT_WALLET_NAME)
              Server.httpSuccess(walletName)
            }
          }
      }

  }

  private def getSeedPath(walletNameOpt: Option[String]): Path = {
    val walletName = walletNameOpt
      .map(_ + "-")
      .getOrElse(WalletAppConfig.DEFAULT_WALLET_NAME)
    kmConf.seedFolder.resolve(
      walletName + WalletStorage.ENCRYPTED_SEED_FILE_NAME
    )
  }

  /** Returns information about the state of our wallet */
  def getInfo: Future[Value] = {
    for {
      info <- wallet.getInfo()
    } yield {
      upickle.default.writeJs(info)(using Picklers.walletInfo)
    }
  }

  private def formatCurrencyUnit(
      currencyUnit: CurrencyUnit,
      isSats: Boolean
  ): Double = {
    if (isSats) {
      currencyUnit.satoshis.toBigDecimal.toDouble
    } else {
      Bitcoins(currencyUnit.satoshis).toBigDecimal.toDouble
    }
  }

  private def handleTagResponse(numDropped: Int): HttpEntity.Strict = {
    if (numDropped <= 0) {
      Server.httpSuccess(s"Address had no labels")
    } else if (numDropped == 1) {
      Server.httpSuccess(s"$numDropped label dropped")
    } else {
      Server.httpSuccess(s"$numDropped labels dropped")
    }
  }

  /** Gets the fee rate for the wallet with a timeout on the request of 1 second
    */
  private def getFeeRate(): Future[FeeUnit] = {
    val resultF = wallet
      .getFeeRate()
      .recover { case scala.util.control.NonFatal(exn) =>
        logger.error(
          s"Failed to fetch fee rate from wallet, returning -1 sats/vbyte",
          exn
        )
        SatoshisPerVirtualByte.negativeOne
      }
    // due to tor variability, we need to make sure we give a prompt response.
    // timeout the fee rate request after 1 second
    // see: https://github.com/bitcoin-s/bitcoin-s/issues/4460#issuecomment-1182325014
    try {
      val result = Await.result(resultF, 1.second)
      Future.successful(result)
    } catch {
      case scala.util.control.NonFatal(_) =>
        Future.successful(SatoshisPerVirtualByte.negativeOne)
    }
  }

  private def handleRescan(rescan: Rescan): Future[String] = {
    if (loadWalletApi.isRescanStateEmpty) {
      val res = for {
        rescanState <- {
          rescanStateOpt match {
            case Some(rescanState) =>
              val stateF: Future[RescanState] = rescanState match {
                case started: RescanState.RescanStarted =>
                  if (started.isStopped) {
                    // means rescan is done, reset the variable
                    rescanStateOpt = Some(RescanDone)
                    Future.successful(RescanDone)
                  } else {
                    // do nothing, we don't want to reset/stop a rescan that is running
                    Future.successful(started)
                  }
                case RescanState.RescanDone | RescanState.RescanNotNeeded =>
                  // if the previous rescan is done, start another rescan
                  startRescan(rescan)
                case RescanState.RescanAlreadyStarted =>
                  Future.successful(RescanState.RescanAlreadyStarted)
              }

              stateF
            case None =>
              startRescan(rescan)
          }
        }
        _ = loadWalletApi.setRescanState(rescanState)
        msg = getRescanMsg(rescanState)
      } yield msg

      res
    } else {
      Future.failed(
        new IllegalArgumentException(
          s"Cannot rescan when a rescan is already ongoing for wallet"
        )
      )
    }

  }

  /** Only call this if we know we are in a state */
  private def startRescan(rescan: Rescan): Future[RescanState] = {
    val rescanHandling = wallet.rescanHandling
    val stateF = rescanHandling
      .rescanNeutrinoWallet(
        startOpt = rescan.startBlock,
        endOpt = rescan.endBlock,
        addressBatchSize =
          rescan.batchSize.getOrElse(rescanHandling.discoveryBatchSize()),
        useCreationTime = !rescan.ignoreCreationTime,
        force = false
      )

    stateF.map {
      case started: RescanState.RescanStarted =>
        started.entireRescanDoneF.map { _ =>
          logger.info(s"Rescan finished, setting state to RescanDone")
          rescanStateOpt = Some(RescanState.RescanDone)
        }
      case RescanState.RescanAlreadyStarted | RescanState.RescanDone |
          RescanState.RescanNotNeeded =>
      // do nothing in these cases, no state needs to be reset
    }

    stateF
  }

  private def getRescanMsg(rescanState: RescanState): String = {
    rescanState match {
      case RescanState.RescanAlreadyStarted | _: RescanState.RescanStarted =>
        "Rescan started."
      case RescanState.RescanDone | RescanState.RescanNotNeeded =>
        "Rescan done."
    }
  }
}
