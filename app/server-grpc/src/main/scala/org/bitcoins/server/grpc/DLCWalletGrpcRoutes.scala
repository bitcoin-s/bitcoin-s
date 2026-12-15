package org.bitcoins.server.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.bitcoins.commons.jsonmodels.server.{DLCDataFromFile, GetDLCOffer}
import org.bitcoins.commons.rpc.{
  AcceptDLCOffer,
  AddDLCSigs,
  BroadcastDLCFundingTx,
  CreateDLCOffer,
  ExecuteDLC,
  ExecuteDLCRefund,
  GetDLC,
  GetDLCFundingTx,
  GetDLCs,
  SignDLC
}
import org.bitcoins.commons.serializers.Picklers.*
import org.bitcoins.core.api.dlc.wallet.DLCNeutrinoHDWalletApi
import org.bitcoins.core.protocol.dlc.models.DLCStatus
import org.bitcoins.core.protocol.tlv.{
  DLCAcceptTLV,
  DLCOfferTLV,
  DLCSignTLV,
  LnMessage,
  LnMessageFactory,
  OracleInfoV0TLV,
  OracleInfoV1TLV,
  OracleInfoV2TLV
}
import org.bitcoins.core.protocol.transaction.Transaction
import upickle.default.writeJs

import java.nio.file.{Files, Path}
import scala.concurrent.{ExecutionContext, Future}
import scala.util.control.NonFatal
import scala.util.{Failure, Success, Try}

/** gRPC service implementation for the DLC endpoints of
  * [[org.bitcoins.server.WalletRoutes]].
  *
  * Requests are parsed with the same parsers the HTTP routes use, so both
  * accept the same inputs. Invalid input fails with INVALID_ARGUMENT, a DLC
  * that doesn't exist with NOT_FOUND and the wallet refusing an operation, for
  * example because the DLC is in the wrong state, with FAILED_PRECONDITION.
  */
class DLCWalletGrpcRoutes(wallet: DLCNeutrinoHDWalletApi)(implicit
    ec: ExecutionContext)
    extends DLCWalletRoutes {

  private def invalidArg(
      commandName: String,
      err: Throwable): StatusRuntimeException = {
    Status.INVALID_ARGUMENT
      .withDescription(s"Invalid arguments for $commandName: ${err.getMessage}")
      .withCause(err)
      .asRuntimeException()
  }

  private def notFound(msg: String): StatusRuntimeException =
    Status.NOT_FOUND.withDescription(msg).asRuntimeException()

  /** Parses the request with the HTTP route's parser and runs `f` on the parsed
    * command. Failures of `f` that aren't already a gRPC status become
    * INVALID_ARGUMENT for an [[IllegalArgumentException]] and
    * FAILED_PRECONDITION otherwise.
    */
  private def run[T, R](
      commandName: String,
      params: Seq[ujson.Value],
      parse: ujson.Arr => Try[T])(f: T => Future[R]): Future[R] = {
    Try(parse(ujson.Arr.from(params))).flatten match {
      case Failure(err) => Future.failed(invalidArg(commandName, err))
      case Success(command) =>
        Future.delegate(f(command)).recoverWith {
          case err: StatusRuntimeException => Future.failed(err)
          case err: IllegalArgumentException =>
            Future.failed(invalidArg(commandName, err))
          case NonFatal(err) =>
            Future.failed(
              Status.FAILED_PRECONDITION
                .withDescription(s"$commandName failed: ${err.getMessage}")
                .withCause(err)
                .asRuntimeException())
        }
    }
  }

  private def strOrNull(opt: Option[String]): ujson.Value =
    opt.map(ujson.Str(_)).getOrElse(ujson.Null)

  /** Writes `hex` to `destinationOpt`, like the HTTP server does, and returns
    * the absolute path written to
    */
  private def writeToDestination(
      hex: String,
      destinationOpt: Option[Path]): Option[String] = {
    destinationOpt.map { path =>
      Files.write(path, hex.getBytes)
      path.toAbsolutePath.toString
    }
  }

  private def readMessage[T](path: Path, parseHex: String => T): T = {
    val hex = Files.readAllLines(path).get(0)
    parseHex(hex)
  }

  private def readOffer(path: Path): LnMessage[DLCOfferTLV] =
    readMessage(path,
                hex =>
                  LnMessageFactory(DLCOfferTLV)
                    .fromHexT(hex)
                    .getOrElse(LnMessage(DLCOfferTLV.fromHex(hex))))

  private def readAccept(path: Path): LnMessage[DLCAcceptTLV] =
    readMessage(path,
                hex =>
                  LnMessageFactory(DLCAcceptTLV)
                    .fromHexT(hex)
                    .getOrElse(LnMessage(DLCAcceptTLV.fromHex(hex))))

  private def readSign(path: Path): LnMessage[DLCSignTLV] =
    readMessage(path,
                hex =>
                  LnMessageFactory(DLCSignTLV)
                    .fromHexT(hex)
                    .getOrElse(LnMessage(DLCSignTLV.fromHex(hex))))

  private def dlcJson(dlc: DLCStatus): String = writeJs(dlc).render()

  /** Broadcasts `tx` unless `noBroadcast`, like the HTTP server does */
  private def closingTxResponse(
      tx: Transaction,
      noBroadcast: Boolean): Future[DlcClosingTxResponse] = {
    if (noBroadcast) {
      Future.successful(
        DlcClosingTxResponse(txid = tx.txIdBE.hex, txHex = Some(tx.hex)))
    } else {
      wallet
        .broadcastTransaction(tx)
        .map(_ => DlcClosingTxResponse(txid = tx.txIdBE.hex, txHex = None))
    }
  }

  override def getDlcs(in: GetDlcsRequest): Future[GetDlcsResponse] =
    run("getdlcs", in.contact.map(ujson.Str(_)).toSeq, GetDLCs.fromJsArr) {
      command =>
        val dlcsF = command.contactId match {
          case Some(contact) => wallet.listDLCsByContact(contact)
          case None          => wallet.listDLCs()
        }
        dlcsF.map(dlcs =>
          GetDlcsResponse(json = ujson.Arr.from(dlcs.map(writeJs(_))).render()))
    }

  override def getDlc(in: GetDlcRequest): Future[GetDlcResponse] =
    run("getdlc", Seq(ujson.Str(in.dlcId)), GetDLC.fromJsArr) { command =>
      wallet
        .findDLC(command.dlcId)
        .map(dlcOpt => GetDlcResponse(json = dlcOpt.map(dlcJson)))
    }

  override def getDlcOffer(in: GetDlcOfferRequest): Future[DlcOfferResponse] =
    run("getdlcoffer",
        Seq(ujson.Str(in.tempContractId)),
        GetDLCOffer.fromJsArr) { command =>
      for {
        dlcOpt <- wallet.findDLCByTemporaryContractId(command.tempContractId)
        dlc <- dlcOpt match {
          case Some(dlc) => Future.successful(dlc)
          case None =>
            Future.failed(notFound(
              s"Cannot find a DLC with temp contract ID ${command.tempContractId.hex}"))
        }
        offerOpt <- wallet.getDLCOffer(dlc.dlcId)
        offer <- offerOpt match {
          case Some(offer) => Future.successful(offer)
          case None =>
            Future.failed(
              notFound(s"Cannot find an offer for DLC ID ${dlc.dlcId.hex}"))
        }
      } yield DlcOfferResponse(offerHex = offer.toMessage.hex)
    }

  override def cancelDlc(in: CancelDlcRequest): Future[CancelDlcResponse] =
    run("canceldlc", Seq(ujson.Str(in.dlcId)), GetDLC.fromJsArr) { command =>
      wallet.cancelDLC(command.dlcId).map(_ => CancelDlcResponse())
    }

  override def createDlcOffer(
      in: CreateDlcOfferRequest): Future[DlcOfferResponse] = {
    val params = Seq(
      ujson.Str(in.contractInfoHex),
      ujson.Num(in.collateralSats.toDouble),
      in.feeRateSatsPerVbyte
        .map(r => ujson.Num(r.toDouble))
        .getOrElse(ujson.Null),
      in.locktime.map(l => ujson.Str(l.toString)).getOrElse(ujson.Null),
      ujson.Str(in.refundLocktime.toString),
      strOrNull(in.externalPayoutAddress),
      strOrNull(in.externalChangeAddress),
      strOrNull(in.peerAddress)
    )
    run("createdlcoffer", params, CreateDLCOffer.fromJsArr) { command =>
      val announcements = command.contractInfoTLV.oracleInfo match {
        case OracleInfoV0TLV(announcement)        => Vector(announcement)
        case OracleInfoV1TLV(_, announcements)    => announcements
        case OracleInfoV2TLV(_, announcements, _) => announcements
      }
      if (!announcements.forall(_.validateSignature)) {
        Future.failed(
          new IllegalArgumentException(
            "Received Oracle announcement with invalid signature!"))
      } else {
        val offerF = command.locktimeOpt match {
          case Some(locktime) =>
            wallet.createDLCOffer(
              command.contractInfoTLV,
              command.collateral,
              command.feeRateOpt,
              locktime,
              command.refundLocktime,
              command.peerAddressOpt,
              command.externalPayoutAddressOpt,
              command.externalChangeAddressOpt
            )
          case None =>
            wallet.createDLCOffer(
              command.contractInfoTLV,
              command.collateral,
              command.feeRateOpt,
              command.refundLocktime,
              command.peerAddressOpt,
              command.externalPayoutAddressOpt,
              command.externalChangeAddressOpt
            )
        }
        offerF.map(offer => DlcOfferResponse(offerHex = offer.toMessage.hex))
      }
    }
  }

  override def acceptDlcOffer(
      in: AcceptDlcOfferRequest): Future[DlcAcceptResponse] = {
    val params = Seq(
      ujson.Str(in.offerHex),
      strOrNull(in.externalPayoutAddress),
      strOrNull(in.externalChangeAddress),
      strOrNull(in.peerAddress)
    )
    run("acceptdlcoffer", params, AcceptDLCOffer.fromJsArr) { command =>
      wallet
        .acceptDLCOffer(command.offer.tlv,
                        command.peerAddress,
                        command.externalPayoutAddressOpt,
                        command.externalChangeAddressOpt)
        .map(accept =>
          DlcAcceptResponse(acceptHex = accept.toMessage.hex, writtenTo = None))
    }
  }

  override def acceptDlcOfferFromFile(
      in: AcceptDlcOfferFromFileRequest): Future[DlcAcceptResponse] = {
    val params = Seq(
      ujson.Str(in.path),
      strOrNull(in.destination),
      strOrNull(in.externalPayoutAddress),
      strOrNull(in.externalChangeAddress)
    )
    run("acceptdlcofferfromfile", params, DLCDataFromFile.fromJsArr) {
      command =>
        for {
          offer <- Future(readOffer(command.path))
          accept <- wallet.acceptDLCOffer(offer.tlv,
                                          None,
                                          command.externalPayoutAddressOpt,
                                          command.externalChangeAddressOpt)
        } yield {
          val hex = accept.toMessage.hex
          DlcAcceptResponse(acceptHex = hex,
                            writtenTo =
                              writeToDestination(hex, command.destinationOpt))
        }
    }
  }

  override def signDlc(in: SignDlcRequest): Future[DlcSignResponse] =
    run("signdlc", Seq(ujson.Str(in.acceptHex)), SignDLC.fromJsArr) { command =>
      wallet
        .signDLC(command.accept.tlv)
        .map(sign =>
          DlcSignResponse(signHex = sign.toMessage.hex, writtenTo = None))
    }

  override def signDlcFromFile(
      in: SignDlcFromFileRequest): Future[DlcSignResponse] =
    run("signdlcfromfile",
        Seq(ujson.Str(in.path), strOrNull(in.destination)),
        DLCDataFromFile.fromJsArr) { command =>
      for {
        accept <- Future(readAccept(command.path))
        sign <- wallet.signDLC(accept.tlv)
      } yield {
        val hex = sign.toMessage.hex
        DlcSignResponse(signHex = hex,
                        writtenTo =
                          writeToDestination(hex, command.destinationOpt))
      }
    }

  override def addDlcSigs(in: AddDlcSigsRequest): Future[AddDlcSigsResponse] =
    run("adddlcsigs", Seq(ujson.Str(in.signHex)), AddDLCSigs.fromJsArr) {
      command => addSigs(command.sigs)
    }

  override def addDlcSigsFromFile(
      in: DlcFromFileRequest): Future[AddDlcSigsResponse] =
    run("adddlcsigsfromfile",
        Seq(ujson.Str(in.path)),
        DLCDataFromFile.fromJsArr) { command =>
      Future(readSign(command.path)).flatMap(addSigs)
    }

  private def addSigs(
      sigs: LnMessage[DLCSignTLV]): Future[AddDlcSigsResponse] = {
    wallet.addDLCSigs(sigs.tlv).map { db =>
      AddDlcSigsResponse(contractId = db.contractIdOpt.get.toHex)
    }
  }

  override def addDlcSigsAndBroadcast(
      in: AddDlcSigsRequest): Future[DlcBroadcastResponse] =
    run("adddlcsigsandbroadcast",
        Seq(ujson.Str(in.signHex)),
        AddDLCSigs.fromJsArr) { command =>
      addSigsAndBroadcast(command.sigs)
    }

  override def addDlcSigsAndBroadcastFromFile(
      in: DlcFromFileRequest): Future[DlcBroadcastResponse] =
    run("adddlcsigsandbroadcastfromfile",
        Seq(ujson.Str(in.path)),
        DLCDataFromFile.fromJsArr) { command =>
      Future(readSign(command.path)).flatMap(addSigsAndBroadcast)
    }

  private def addSigsAndBroadcast(
      sigs: LnMessage[DLCSignTLV]): Future[DlcBroadcastResponse] = {
    for {
      _ <- wallet.addDLCSigs(sigs.tlv)
      tx <- wallet.broadcastDLCFundingTx(sigs.tlv.contractId)
    } yield DlcBroadcastResponse(txid = tx.txIdBE.hex)
  }

  override def getDlcFundingTx(
      in: GetDlcFundingTxRequest): Future[GetDlcFundingTxResponse] =
    run("getdlcfundingtx",
        Seq(ujson.Str(in.contractId)),
        GetDLCFundingTx.fromJsArr) { command =>
      wallet
        .getDLCFundingTx(command.contractId)
        .map(tx => GetDlcFundingTxResponse(txHex = tx.hex))
    }

  override def broadcastDlcFundingTx(
      in: BroadcastDlcFundingTxRequest): Future[DlcBroadcastResponse] =
    run("broadcastdlcfundingtx",
        Seq(ujson.Str(in.contractId)),
        BroadcastDLCFundingTx.fromJsArr) { command =>
      wallet
        .broadcastDLCFundingTx(command.contractId)
        .map(tx => DlcBroadcastResponse(txid = tx.txIdBE.hex))
    }

  override def executeDlc(in: ExecuteDlcRequest): Future[DlcClosingTxResponse] =
    run(
      "executedlc",
      Seq(ujson.Str(in.contractId),
          ujson.Arr.from(in.oracleSigs.map(ujson.Str(_))),
          ujson.Bool(in.noBroadcast)),
      ExecuteDLC.fromJsArr
    ) { command =>
      wallet.executeDLC(command.contractId, command.oracleSigs).flatMap {
        case Some(tx) => closingTxResponse(tx, command.noBroadcast)
        case None =>
          Future.failed(Status.FAILED_PRECONDITION
            .withDescription(
              s"Cannot execute DLC with contractId=${command.contractId.toHex}")
            .asRuntimeException())
      }
    }

  override def executeDlcRefund(
      in: ExecuteDlcRefundRequest): Future[DlcClosingTxResponse] =
    run("executedlcrefund",
        Seq(ujson.Str(in.contractId), ujson.Bool(in.noBroadcast)),
        ExecuteDLCRefund.fromJsArr) { command =>
      wallet
        .executeDLCRefund(command.contractId)
        .flatMap(tx => closingTxResponse(tx, command.noBroadcast))
    }

  override def getDlcWalletAccounting(in: GetDlcWalletAccountingRequest)
      : Future[GetDlcWalletAccountingResponse] =
    run("getdlcwalletaccounting", Seq.empty, (_: ujson.Arr) => Success(())) {
      _ =>
        wallet
          .getWalletAccounting()
          .map(accounting =>
            GetDlcWalletAccountingResponse(json = writeJs(accounting).render()))
    }
}
