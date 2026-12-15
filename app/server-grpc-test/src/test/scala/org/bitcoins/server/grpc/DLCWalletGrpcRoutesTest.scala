package org.bitcoins.server.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.bitcoins.core.protocol.dlc.models.DLCMessage.DLCOffer
import org.bitcoins.core.protocol.tlv.{
  DLCAcceptTLV,
  DLCOfferTLV,
  DLCSignTLV,
  LnMessageFactory
}
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.core.wallet.fee.SatoshisPerVirtualByte
import org.bitcoins.crypto.Sha256Digest
import org.bitcoins.dlc.wallet.DLCWallet
import org.bitcoins.testkit.fixtures.ServerGrpcFixture
import org.bitcoins.testkit.util.FileUtil
import org.bitcoins.testkit.wallet.{
  BitcoinSWalletTest,
  DLCWalletUtil,
  FundWalletUtil
}
import org.scalatest.{Assertion, FutureOutcome}

import java.nio.file.{Files, Path}
import scala.concurrent.Future

class DLCWalletGrpcRoutesTest extends ServerGrpcFixture {
  override type GrpcClient = DLCWalletRoutesClient

  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withDLCWalletRoutesClient(test)
  }

  behavior of "DLCWalletGrpcRoutes"

  private val contractInfo = DLCWalletUtil.sampleContractInfo
  private val feeRate = SatoshisPerVirtualByte.fromLong(10)
  private val locktime = DLCWalletUtil.dummyTimeouts.contractMaturity.toUInt32
  private val refundLocktime =
    DLCWalletUtil.dummyTimeouts.contractTimeout.toUInt32

  private val createOfferRequest = CreateDlcOfferRequest(
    contractInfoHex = contractInfo.toTLV.hex,
    collateralSats = DLCWalletUtil.half.toLong,
    feeRateSatsPerVbyte = Some(feeRate.toLong),
    locktime = Some(locktime.toLong),
    refundLocktime = refundLocktime.toLong,
    externalPayoutAddress = None,
    externalChangeAddress = None,
    peerAddress = None
  )

  /** Funds the server's wallet with fake utxos, see
    * [[FundWalletUtil.fundWallet]]
    */
  private def fundServerWallet(clientServer: FixtureParam): Future[Unit] = {
    val wallet = clientServer.walletApi
    FundWalletUtil.fundWallet(wallet, wallet.walletConfig).map(_ => ())
  }

  /** Runs `f` with a funded wallet that is the other party of the DLCs, and
    * destroys that wallet afterwards
    */
  private def withCounterparty(clientServer: FixtureParam)(
      f: DLCWallet => Future[Assertion]): Future[Assertion] = {
    val config = getFreshConfig
    for {
      _ <- fundServerWallet(clientServer)
      funded <- FundWalletUtil.createFundedDLCWallet(
        nodeApi = clientServer.nodeApi,
        chainQueryApi = clientServer.chainApi)(using config, system)
      counterparty = funded.wallet
      result <- f(counterparty).transformWith { result =>
        BitcoinSWalletTest
          .destroyDLCWallet(counterparty)
          .transform(_ => result)
      }
    } yield result
  }

  private def counterpartyOffer(counterparty: DLCWallet): Future[DLCOffer] =
    counterparty.createDLCOffer(
      contractInfo = contractInfo,
      collateral = DLCWalletUtil.half,
      feeRateOpt = Some(feeRate),
      locktime = locktime,
      refundLocktime = refundLocktime,
      peerAddressOpt = None,
      externalPayoutAddressOpt = None,
      externalChangeAddressOpt = None
    )

  private def parseOffer(hex: String): DLCOfferTLV =
    LnMessageFactory(DLCOfferTLV).fromHex(hex).tlv

  private def parseAccept(hex: String): DLCAcceptTLV =
    LnMessageFactory(DLCAcceptTLV).fromHex(hex).tlv

  private def parseSign(hex: String): DLCSignTLV =
    LnMessageFactory(DLCSignTLV).fromHex(hex).tlv

  private def tmpFile(): Path =
    FileUtil.tmpDir().toPath.resolve(FileUtil.randomDirName)

  private def writeFile(hex: String): Path = {
    val path = tmpFile()
    Files.write(path, hex.getBytes)
    path
  }

  private def assertStatus(code: Status.Code)(
      responseF: Future[?]): Future[Assertion] = {
    recoverToExceptionIf[StatusRuntimeException](responseF).map { err =>
      assert(err.getStatus.getCode == code)
    }
  }

  it must "create, look up and cancel an offer" in { clientServer =>
    val client = clientServer.client
    for {
      _ <- fundServerWallet(clientServer)
      created <- client.createDlcOffer(createOfferRequest)
      offer = parseOffer(created.offerHex)
      fetched <- client.getDlcOffer(
        GetDlcOfferRequest(tempContractId = offer.tempContractId.hex))
      dlcs <- clientServer.walletApi.listDLCs()
      dlcId = dlcs.head.dlcId
      listed <- client.getDlcs(GetDlcsRequest(contact = None))
      found <- client.getDlc(GetDlcRequest(dlcId = dlcId.hex))
      _ <- client.cancelDlc(CancelDlcRequest(dlcId = dlcId.hex))
      afterCancel <- client.getDlc(GetDlcRequest(dlcId = dlcId.hex))
      listedAfterCancel <- client.getDlcs(GetDlcsRequest(contact = None))
      _ <- assertStatus(Status.Code.NOT_FOUND)(
        client.getDlcOffer(
          GetDlcOfferRequest(tempContractId = offer.tempContractId.hex)))
    } yield {
      assert(offer.contractInfo == contractInfo.toTLV)
      assert(fetched.offerHex == created.offerHex)
      assert(dlcs.size == 1)
      assert(ujson.read(listed.json).arr.map(_("dlcId").str) == Seq(dlcId.hex))
      val foundJson = ujson.read(found.json.get)
      assert(foundJson("dlcId").str == dlcId.hex)
      assert(foundJson("state").str == "Offered")
      assert(afterCancel.json.isEmpty)
      assert(ujson.read(listedAfterCancel.json).arr.isEmpty)
    }
  }

  it must "getdlcwalletaccounting" in { clientServer =>
    clientServer.client
      .getDlcWalletAccounting(GetDlcWalletAccountingRequest())
      .map { response =>
        val json = ujson.read(response.json)
        assert(json.obj.nonEmpty)
      }
  }

  it must "accept an offer, add the sigs, then fund and execute the DLC" in {
    clientServer =>
      val client = clientServer.client
      withCounterparty(clientServer) { counterparty =>
        for {
          offer <- counterpartyOffer(counterparty)
          accepted <- client.acceptDlcOffer(
            AcceptDlcOfferRequest(offerHex = offer.toMessage.hex,
                                  peerAddress = None,
                                  externalPayoutAddress = None,
                                  externalChangeAddress = None))
          sign <- counterparty.signDLC(parseAccept(accepted.acceptHex))
          contractId = sign.contractId.toHex
          added <- client.addDlcSigs(
            AddDlcSigsRequest(signHex = sign.toMessage.hex))
          fundingTx <- client.getDlcFundingTx(
            GetDlcFundingTxRequest(contractId = contractId))
          broadcast <- client.broadcastDlcFundingTx(
            BroadcastDlcFundingTxRequest(contractId = contractId))
          (_, recipientWinSig) = DLCWalletUtil.getSigs(contractInfo)
          executed <- client.executeDlc(
            ExecuteDlcRequest(contractId = contractId,
                              oracleSigs = Vector(recipientWinSig.hex),
                              noBroadcast = true))
        } yield {
          assert(accepted.writtenTo.isEmpty)
          assert(added.contractId == contractId)
          assert(broadcast.txid == Transaction(fundingTx.txHex).txIdBE.hex)
          val closingTx = Transaction(executed.txHex.get)
          assert(executed.txid == closingTx.txIdBE.hex)
          assert(
            closingTx.inputs.exists(
              _.previousOutput.txIdBE.hex == broadcast.txid))
        }
      }
  }

  it must "add the sigs and broadcast, then broadcast the execution" in {
    clientServer =>
      val client = clientServer.client
      withCounterparty(clientServer) { counterparty =>
        for {
          offer <- counterpartyOffer(counterparty)
          accepted <- client.acceptDlcOffer(
            AcceptDlcOfferRequest(offerHex = offer.toMessage.hex,
                                  peerAddress = None,
                                  externalPayoutAddress = None,
                                  externalChangeAddress = None))
          sign <- counterparty.signDLC(parseAccept(accepted.acceptHex))
          contractId = sign.contractId.toHex
          broadcast <- client.addDlcSigsAndBroadcast(
            AddDlcSigsRequest(signHex = sign.toMessage.hex))
          fundingTx <- client.getDlcFundingTx(
            GetDlcFundingTxRequest(contractId = contractId))
          (_, recipientWinSig) = DLCWalletUtil.getSigs(contractInfo)
          executed <- client.executeDlc(
            ExecuteDlcRequest(contractId = contractId,
                              oracleSigs = Vector(recipientWinSig.hex),
                              noBroadcast = false))
        } yield {
          assert(broadcast.txid == Transaction(fundingTx.txHex).txIdBE.hex)
          assert(executed.txHex.isEmpty)
          assert(executed.txid.nonEmpty)
        }
      }
  }

  it must "accept an offer and add the sigs from files" in { clientServer =>
    val client = clientServer.client
    withCounterparty(clientServer) { counterparty =>
      val acceptPath = tmpFile()
      for {
        offer <- counterpartyOffer(counterparty)
        offerPath = writeFile(offer.toMessage.hex)
        accepted <- client.acceptDlcOfferFromFile(
          AcceptDlcOfferFromFileRequest(path = offerPath.toString,
                                        destination = Some(acceptPath.toString),
                                        externalPayoutAddress = None,
                                        externalChangeAddress = None))
        sign <- counterparty.signDLC(parseAccept(accepted.acceptHex))
        signPath = writeFile(sign.toMessage.hex)
        added <- client.addDlcSigsFromFile(
          DlcFromFileRequest(path = signPath.toString))
      } yield {
        assert(accepted.writtenTo.contains(acceptPath.toAbsolutePath.toString))
        assert(new String(Files.readAllBytes(acceptPath)) == accepted.acceptHex)
        assert(added.contractId == sign.contractId.toHex)
      }
    }
  }

  it must "add the sigs from a file and broadcast" in { clientServer =>
    val client = clientServer.client
    withCounterparty(clientServer) { counterparty =>
      for {
        offer <- counterpartyOffer(counterparty)
        offerPath = writeFile(offer.toMessage.hex)
        accepted <- client.acceptDlcOfferFromFile(
          AcceptDlcOfferFromFileRequest(path = offerPath.toString,
                                        destination = None,
                                        externalPayoutAddress = None,
                                        externalChangeAddress = None))
        sign <- counterparty.signDLC(parseAccept(accepted.acceptHex))
        signPath = writeFile(sign.toMessage.hex)
        broadcast <- client.addDlcSigsAndBroadcastFromFile(
          DlcFromFileRequest(path = signPath.toString))
        fundingTx <- client.getDlcFundingTx(
          GetDlcFundingTxRequest(contractId = sign.contractId.toHex))
      } yield {
        assert(accepted.writtenTo.isEmpty)
        assert(broadcast.txid == Transaction(fundingTx.txHex).txIdBE.hex)
      }
    }
  }

  it must "sign an accepted offer and refund the DLC" in { clientServer =>
    val client = clientServer.client
    withCounterparty(clientServer) { counterparty =>
      for {
        created <- client.createDlcOffer(createOfferRequest)
        accept <- counterparty.acceptDLCOffer(parseOffer(created.offerHex),
                                              None,
                                              None,
                                              None)
        signed <- client.signDlc(
          SignDlcRequest(acceptHex = accept.toMessage.hex))
        sign = parseSign(signed.signHex)
        _ <- counterparty.addDLCSigs(sign)
        fundingTx <- counterparty.broadcastDLCFundingTx(sign.contractId)
        refunded <- client.executeDlcRefund(
          ExecuteDlcRefundRequest(contractId = sign.contractId.toHex,
                                  noBroadcast = true))
      } yield {
        assert(signed.writtenTo.isEmpty)
        val refundTx = Transaction(refunded.txHex.get)
        assert(refunded.txid == refundTx.txIdBE.hex)
        assert(
          refundTx.inputs.exists(_.previousOutput.txIdBE == fundingTx.txIdBE))
      }
    }
  }

  it must "sign an accepted offer from a file" in { clientServer =>
    val client = clientServer.client
    withCounterparty(clientServer) { counterparty =>
      val signPath = tmpFile()
      for {
        created <- client.createDlcOffer(createOfferRequest)
        accept <- counterparty.acceptDLCOffer(parseOffer(created.offerHex),
                                              None,
                                              None,
                                              None)
        acceptPath = writeFile(accept.toMessage.hex)
        signed <- client.signDlcFromFile(
          SignDlcFromFileRequest(path = acceptPath.toString,
                                 destination = Some(signPath.toString)))
        // the counterparty takes the sigs, so they are valid
        dlcDb <- counterparty.addDLCSigs(parseSign(signed.signHex))
      } yield {
        assert(signed.writtenTo.contains(signPath.toAbsolutePath.toString))
        assert(new String(Files.readAllBytes(signPath)) == signed.signHex)
        assert(
          dlcDb.contractIdOpt.contains(parseSign(signed.signHex).contractId))
      }
    }
  }

  it must "fail with INVALID_ARGUMENT for an invalid dlc id" in {
    clientServer =>
      assertStatus(Status.Code.INVALID_ARGUMENT)(
        clientServer.client.getDlc(GetDlcRequest(dlcId = "notahash")))
  }

  it must "fail with INVALID_ARGUMENT for an invalid offer" in { clientServer =>
    assertStatus(Status.Code.INVALID_ARGUMENT)(
      clientServer.client.acceptDlcOffer(
        AcceptDlcOfferRequest(offerHex = "00",
                              peerAddress = None,
                              externalPayoutAddress = None,
                              externalChangeAddress = None)))
  }

  it must "fail with NOT_FOUND for an unknown offer" in { clientServer =>
    assertStatus(Status.Code.NOT_FOUND)(
      clientServer.client.getDlcOffer(
        GetDlcOfferRequest(tempContractId = Sha256Digest.empty.hex)))
  }
}
