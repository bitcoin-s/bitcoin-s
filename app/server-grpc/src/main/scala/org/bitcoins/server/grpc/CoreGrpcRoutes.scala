package org.bitcoins.server.grpc

import io.grpc.Status
import org.bitcoins.commons.jsonmodels.server.{
  DecodeAccept,
  DecodeAttestations,
  DecodeSign
}
import org.bitcoins.commons.jsonmodels.{SerializedPSBT, SerializedTransaction}
import org.bitcoins.commons.rpc.{
  AnalyzePSBT,
  CombinePSBTs,
  ConvertToPSBT,
  CreateMultisig,
  DecodeAnnouncement,
  DecodeContractInfo,
  DecodeOffer,
  DecodePSBT,
  DecodeRawTransaction,
  ExtractFromPSBT,
  FinalizePSBT,
  JoinPSBTs
}
import org.bitcoins.commons.serializers.Picklers.*
import org.bitcoins.core.config.BitcoinNetwork
import org.bitcoins.core.hd.AddressType
import org.bitcoins.core.protocol.script.{
  MultiSignatureScriptPubKey,
  P2SHScriptPubKey,
  P2WSHWitnessSPKV0
}
import org.bitcoins.core.protocol.{Bech32Address, P2SHAddress}
import org.bitcoins.core.psbt.PSBT
import upickle.default.writeJs

import scala.concurrent.Future
import scala.util.{Failure, Success, Try}

/** gRPC service implementation for the CoreRoutes endpoints.
  *
  * This implements the same functionality as [[org.bitcoins.server.CoreRoutes]]
  * but over gRPC instead of HTTP. Requests are parsed with the same parsers the
  * HTTP routes use, so both accept the same inputs.
  */
class CoreGrpcRoutes(network: BitcoinNetwork) extends CoreRoutes {

  private def invalidArg(
      commandName: String,
      err: Throwable): RuntimeException = {
    Status.INVALID_ARGUMENT
      .withDescription(s"Invalid arguments for $commandName: ${err.getMessage}")
      .withCause(err)
      .asRuntimeException()
  }

  /** Parses the request with the HTTP route's parser, then runs `f` on the
    * parsed command. Fails with INVALID_ARGUMENT if parsing or `f` fails, since
    * none of these commands depend on anything but their input.
    */
  private def run[T, R](
      commandName: String,
      params: Seq[ujson.Value],
      parse: ujson.Arr => Try[T])(f: T => Try[R]): Future[R] = {
    Try(parse(ujson.Arr.from(params))).flatten.flatMap(f) match {
      case Success(result) => Future.successful(result)
      case Failure(err)    => Future.failed(invalidArg(commandName, err))
    }
  }

  private def psbtResponse(psbt: PSBT): PsbtResponse =
    PsbtResponse(psbtBase64 = psbt.base64)

  private def jsonResponse(json: ujson.Value): JsonResponse =
    JsonResponse(json = json.render())

  override def finalizePsbt(in: FinalizePsbtRequest): Future[PsbtResponse] =
    run("finalizepsbt", Seq(ujson.Str(in.psbt)), FinalizePSBT.fromJsArr) {
      cmd => cmd.psbt.finalizePSBT.map(psbtResponse)
    }

  override def extractFromPsbt(
      in: ExtractFromPsbtRequest): Future[TransactionResponse] =
    run("extractfrompsbt", Seq(ujson.Str(in.psbt)), ExtractFromPSBT.fromJsArr) {
      cmd =>
        cmd.psbt.extractTransactionAndValidate.map(tx =>
          TransactionResponse(txHex = tx.hex))
    }

  override def convertToPsbt(in: ConvertToPsbtRequest): Future[PsbtResponse] =
    run("converttopsbt", Seq(ujson.Str(in.txHex)), ConvertToPSBT.fromJsArr) {
      cmd => Try(psbtResponse(PSBT.fromUnsignedTx(cmd.tx)))
    }

  override def combinePsbts(in: CombinePsbtsRequest): Future[PsbtResponse] =
    run("combinepsbts",
        Seq(ujson.Arr.from(in.psbts.map(ujson.Str(_)))),
        CombinePSBTs.fromJsArr) { cmd =>
      combinePSBTs(cmd.psbts.toVector).map(psbtResponse)
    }

  override def joinPsbts(in: JoinPsbtsRequest): Future[PsbtResponse] =
    run("joinpsbts",
        Seq(ujson.Arr.from(in.psbts.map(ujson.Str(_)))),
        JoinPSBTs.fromJsArr) { cmd =>
      combinePSBTs(cmd.psbts.toVector).map(psbtResponse)
    }

  override def analyzePsbt(
      in: AnalyzePsbtRequest): Future[AnalyzePsbtResponse] =
    run("analyzepsbt", Seq(ujson.Str(in.psbt)), AnalyzePSBT.fromJsArr) { cmd =>
      Try(analyze(cmd.psbt))
    }

  override def decodePsbt(in: DecodePsbtRequest): Future[JsonResponse] =
    run("decodepsbt", Seq(ujson.Str(in.psbt)), DecodePSBT.fromJsArr) { cmd =>
      Try(
        JsonResponse(json =
          SerializedPSBT.decodePSBT(cmd.psbt).toJson.toString()))
    }

  override def decodeRawTransaction(
      in: DecodeRawTransactionRequest): Future[JsonResponse] =
    run("decoderawtransaction",
        Seq(ujson.Str(in.txHex)),
        DecodeRawTransaction.fromJsArr) { cmd =>
      Try(
        JsonResponse(json = SerializedTransaction
          .decodeRawTransaction(cmd.tx)
          .toJson
          .toString()))
    }

  override def decodeOffer(in: DecodeOfferRequest): Future[JsonResponse] =
    run("decodeoffer", Seq(ujson.Str(in.offerHex)), DecodeOffer.fromJsArr) {
      cmd => Try(jsonResponse(writeJs(cmd.offer)))
    }

  override def decodeAccept(in: DecodeAcceptRequest): Future[JsonResponse] =
    run("decodeaccept", Seq(ujson.Str(in.acceptHex)), DecodeAccept.fromJsArr) {
      cmd => Try(jsonResponse(writeJs(cmd.accept)))
    }

  override def decodeSign(in: DecodeSignRequest): Future[JsonResponse] =
    run("decodesign", Seq(ujson.Str(in.signHex)), DecodeSign.fromJsArr) { cmd =>
      Try(jsonResponse(writeJs(cmd.sign)))
    }

  override def decodeContractInfo(
      in: DecodeContractInfoRequest): Future[JsonResponse] =
    run("decodecontractinfo",
        Seq(ujson.Str(in.contractInfoHex)),
        DecodeContractInfo.fromJsArr) { cmd =>
      Try(
        jsonResponse(
          writeJs(cmd.contractInfo)(using contractInfoV0TLVJsonWriter)))
    }

  override def decodeAnnouncement(
      in: DecodeAnnouncementRequest): Future[JsonResponse] =
    run("decodeannouncement",
        Seq(ujson.Str(in.announcementHex)),
        DecodeAnnouncement.fromJsArr) { cmd =>
      Try(
        jsonResponse(
          writeJs(cmd.announcement)(using oracleAnnouncementTLVJsonWriter)))
    }

  override def decodeAttestments(
      in: DecodeAttestmentsRequest): Future[JsonResponse] =
    run("decodeattestments",
        Seq(ujson.Str(in.attestmentsHex)),
        DecodeAttestations.fromJsArr) { cmd =>
      Try(
        jsonResponse(writeJs(cmd.announcement)(using oracleAttestmentV0Writer)))
    }

  override def createMultisig(
      in: CreateMultisigRequest): Future[CreateMultisigResponse] =
    run(
      "createmultisig",
      Seq(ujson.Num(in.requiredKeys.toDouble),
          ujson.Arr.from(in.publicKeys.map(ujson.Str(_))),
          ujson.Str(in.addressType)),
      CreateMultisig.fromJsArr
    ) { cmd =>
      Try {
        val sorted = cmd.keys.sortBy(_.hex)
        val spk = MultiSignatureScriptPubKey(cmd.requiredKeys, sorted)
        val address = cmd.addressType match {
          case AddressType.SegWit =>
            Bech32Address(P2WSHWitnessSPKV0(spk), network)
          case AddressType.NestedSegWit =>
            P2SHAddress(P2SHScriptPubKey(P2WSHWitnessSPKV0(spk)), network)
          case AddressType.Legacy =>
            P2SHAddress(P2SHScriptPubKey(spk), network)
          case AddressType.P2TR =>
            throw new UnsupportedOperationException(
              s"Taproot not supported for multisig generations yet")
        }
        CreateMultisigResponse(address = address.toString,
                               redeemScript = spk.hex)
      }
    }

  private def combinePSBTs(psbts: Vector[PSBT]): Try[PSBT] = {
    if (psbts.isEmpty) {
      Failure(new IllegalArgumentException("No PSBTs given"))
    } else {
      Try {
        val empty = PSBT.fromUnsignedTx(psbts.head.transaction)
        psbts.foldLeft(empty)((accum, psbt) => accum.combinePSBT(psbt))
      }
    }
  }

  private def analyze(psbt: PSBT): AnalyzePsbtResponse = {
    val inputs = psbt.inputMaps.zipWithIndex.map { case (inputMap, index) =>
      val txIn = psbt.transaction.inputs(index)
      val vout = txIn.previousOutput.vout.toInt
      AnalyzePsbtInput(
        hasUtxo = inputMap.prevOutOpt(vout).isDefined,
        isFinal = inputMap.isFinalized,
        missingSigs = inputMap.missingSignatures(vout).map(_.hex),
        next = inputMap.nextRole(txIn).shortName
      )
    }

    AnalyzePsbtResponse(
      inputs = inputs,
      feeSats = psbt.feeOpt.map(_.satoshis.toLong),
      estimatedVsize = psbt.estimateVSize.map(_.toLong),
      estimatedSatsPerVbyte = psbt.estimateSatsPerVByte.map(_.toLong),
      next = psbt.nextRole.shortName
    )
  }
}
