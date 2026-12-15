package org.bitcoins.server.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.bitcoins.commons.jsonmodels.{SerializedPSBT, SerializedTransaction}
import org.bitcoins.commons.serializers.Picklers
import org.bitcoins.core.config.RegTest
import org.bitcoins.core.protocol.Bech32Address
import org.bitcoins.core.protocol.script.{
  MultiSignatureScriptPubKey,
  P2WSHWitnessSPKV0
}
import org.bitcoins.core.protocol.tlv.{
  ContractInfoV0TLV,
  OracleAnnouncementTLV,
  OracleAnnouncementV0TLV,
  OracleAttestmentV0TLV
}
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.core.psbt.{InputPSBTMap, PSBT, PSBTRole}
import org.bitcoins.crypto.ECPublicKey
import org.bitcoins.testkit.fixtures.ServerGrpcFixture
import org.bitcoins.testkit.wallet.DLCWalletUtil
import org.bitcoins.testkitcore.dlc.DLCTestUtil
import org.scalatest.{Assertion, FutureOutcome}

import scala.concurrent.Future

class CoreGrpcRoutesTest extends ServerGrpcFixture {
  override type GrpcClient = CoreRoutesClient

  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withCoreRoutesClient(test)
  }

  behavior of "CoreGrpcRoutes"

  // A signed BIP 174 PSBT, the PSBT finalizing it gives and the transaction
  // extracted from that, from PSBTUnitTest
  private val signedPsbt = PSBT(
    "70736274ff01009a020000000258e87a21b56daf0c23be8e7070456c336f7cbaa5c8757924f545887bb2abdd750000000000ffffffff838d0427d0ec650a68aa46bb0b098aea4422c071b2ca78352a077959d07cea1d0100000000ffffffff0270aaf00800000000160014d85c2b71d0060b09c9886aeb815e50991dda124d00e1f5050000000016001400aea9a2e5f0f876a588df5546e8742d1d87008f00000000000100bb0200000001aad73931018bd25f84ae400b68848be09db706eac2ac18298babee71ab656f8b0000000048473044022058f6fc7c6a33e1b31548d481c826c015bd30135aad42cd67790dab66d2ad243b02204a1ced2604c6735b6393e5b41691dd78b00f0c5942fb9f751856faa938157dba01feffffff0280f0fa020000000017a9140fb9463421696b82c833af241c78c17ddbde493487d0f20a270100000017a91429ca74f8a08f81999428185c97b5d852e4063f6187650000002202029583bf39ae0a609747ad199addd634fa6108559d6c5cd39b4c2183f1ab96e07f473044022074018ad4180097b873323c0015720b3684cc8123891048e7dbcd9b55ad679c99022073d369b740e3eb53dcefa33823c8070514ca55a7dd9544f157c167913261118c01220202dab61ff49a14db6a7d02b0cd1fbb78fc4b18312b5b4e54dae4dba2fbfef536d7483045022100f61038b308dc1da865a34852746f015772934208c6d24454393cd99bdf2217770220056e675a675a6d0a02b85b14e5e29074d8a25a9b5760bea2816f661910a006ea01010304010000000104475221029583bf39ae0a609747ad199addd634fa6108559d6c5cd39b4c2183f1ab96e07f2102dab61ff49a14db6a7d02b0cd1fbb78fc4b18312b5b4e54dae4dba2fbfef536d752ae2206029583bf39ae0a609747ad199addd634fa6108559d6c5cd39b4c2183f1ab96e07f10d90c6a4f000000800000008000000080220602dab61ff49a14db6a7d02b0cd1fbb78fc4b18312b5b4e54dae4dba2fbfef536d710d90c6a4f000000800000008001000080000100f80200000000010158e87a21b56daf0c23be8e7070456c336f7cbaa5c8757924f545887bb2abdd7501000000171600145f275f436b09a8cc9a2eb2a2f528485c68a56323feffffff02d8231f1b0100000017a914aed962d6654f9a2b36608eb9d64d2b260db4f1118700c2eb0b0000000017a914b7f5faf40e3d40a5a459b1db3535f2b72fa921e88702483045022100a22edcc6e5bc511af4cc4ae0de0fcd75c7e04d8c1c3a8aa9d820ed4b967384ec02200642963597b9b1bc22c75e9f3e117284a962188bf5e8a74c895089046a20ad770121035509a48eb623e10aace8bfd0212fdb8a8e5af3c94b0b133b95e114cab89e4f79650000002202023add904f3d6dcf59ddb906b0dee23529b7ffb9ed50e5e86151926860221f0e73473044022065f45ba5998b59a27ffe1a7bed016af1f1f90d54b3aa8f7450aa5f56a25103bd02207f724703ad1edb96680b284b56d4ffcb88f7fb759eabbe08aa30f29b851383d201220203089dc10c7ac6db54f91329af617333db388cead0c231f723379d1b99030b02dc473044022062eb7a556107a7c73f45ac4ab5a1dddf6f7075fb1275969a7f383efff784bcb202200c05dbb7470dbf2f08557dd356c7325c1ed30913e996cd3840945db12228da5f010103040100000001042200208c2353173743b595dfb4a07b72ba8e42e3797da74e87fe7d9d7497e3b2028903010547522103089dc10c7ac6db54f91329af617333db388cead0c231f723379d1b99030b02dc21023add904f3d6dcf59ddb906b0dee23529b7ffb9ed50e5e86151926860221f0e7352ae2206023add904f3d6dcf59ddb906b0dee23529b7ffb9ed50e5e86151926860221f0e7310d90c6a4f000000800000008003000080220603089dc10c7ac6db54f91329af617333db388cead0c231f723379d1b99030b02dc10d90c6a4f00000080000000800200008000220203a9a4c37f5996d3aa25dbac6b570af0650394492942460b354753ed9eeca5877110d90c6a4f000000800000008004000080002202027f6399757d2eff55a136ad02c684b1838b6556e5f1b6b34282a94b6b5005109610d90c6a4f00000080000000800500008000"
  )

  private val finalizedPsbt = PSBT(
    "70736274ff01009a020000000258e87a21b56daf0c23be8e7070456c336f7cbaa5c8757924f545887bb2abdd750000000000ffffffff838d0427d0ec650a68aa46bb0b098aea4422c071b2ca78352a077959d07cea1d0100000000ffffffff0270aaf00800000000160014d85c2b71d0060b09c9886aeb815e50991dda124d00e1f5050000000016001400aea9a2e5f0f876a588df5546e8742d1d87008f00000000000100bb0200000001aad73931018bd25f84ae400b68848be09db706eac2ac18298babee71ab656f8b0000000048473044022058f6fc7c6a33e1b31548d481c826c015bd30135aad42cd67790dab66d2ad243b02204a1ced2604c6735b6393e5b41691dd78b00f0c5942fb9f751856faa938157dba01feffffff0280f0fa020000000017a9140fb9463421696b82c833af241c78c17ddbde493487d0f20a270100000017a91429ca74f8a08f81999428185c97b5d852e4063f6187650000000107da00473044022074018ad4180097b873323c0015720b3684cc8123891048e7dbcd9b55ad679c99022073d369b740e3eb53dcefa33823c8070514ca55a7dd9544f157c167913261118c01483045022100f61038b308dc1da865a34852746f015772934208c6d24454393cd99bdf2217770220056e675a675a6d0a02b85b14e5e29074d8a25a9b5760bea2816f661910a006ea01475221029583bf39ae0a609747ad199addd634fa6108559d6c5cd39b4c2183f1ab96e07f2102dab61ff49a14db6a7d02b0cd1fbb78fc4b18312b5b4e54dae4dba2fbfef536d752ae000100f80200000000010158e87a21b56daf0c23be8e7070456c336f7cbaa5c8757924f545887bb2abdd7501000000171600145f275f436b09a8cc9a2eb2a2f528485c68a56323feffffff02d8231f1b0100000017a914aed962d6654f9a2b36608eb9d64d2b260db4f1118700c2eb0b0000000017a914b7f5faf40e3d40a5a459b1db3535f2b72fa921e88702483045022100a22edcc6e5bc511af4cc4ae0de0fcd75c7e04d8c1c3a8aa9d820ed4b967384ec02200642963597b9b1bc22c75e9f3e117284a962188bf5e8a74c895089046a20ad770121035509a48eb623e10aace8bfd0212fdb8a8e5af3c94b0b133b95e114cab89e4f79650000000107232200208c2353173743b595dfb4a07b72ba8e42e3797da74e87fe7d9d7497e3b20289030108da0400473044022062eb7a556107a7c73f45ac4ab5a1dddf6f7075fb1275969a7f383efff784bcb202200c05dbb7470dbf2f08557dd356c7325c1ed30913e996cd3840945db12228da5f01473044022065f45ba5998b59a27ffe1a7bed016af1f1f90d54b3aa8f7450aa5f56a25103bd02207f724703ad1edb96680b284b56d4ffcb88f7fb759eabbe08aa30f29b851383d20147522103089dc10c7ac6db54f91329af617333db388cead0c231f723379d1b99030b02dc21023add904f3d6dcf59ddb906b0dee23529b7ffb9ed50e5e86151926860221f0e7352ae00220203a9a4c37f5996d3aa25dbac6b570af0650394492942460b354753ed9eeca5877110d90c6a4f000000800000008004000080002202027f6399757d2eff55a136ad02c684b1838b6556e5f1b6b34282a94b6b5005109610d90c6a4f00000080000000800500008000"
  )

  private val extractedTx = Transaction.fromHex(
    "0200000000010258e87a21b56daf0c23be8e7070456c336f7cbaa5c8757924f545887bb2abdd7500000000da00473044022074018ad4180097b873323c0015720b3684cc8123891048e7dbcd9b55ad679c99022073d369b740e3eb53dcefa33823c8070514ca55a7dd9544f157c167913261118c01483045022100f61038b308dc1da865a34852746f015772934208c6d24454393cd99bdf2217770220056e675a675a6d0a02b85b14e5e29074d8a25a9b5760bea2816f661910a006ea01475221029583bf39ae0a609747ad199addd634fa6108559d6c5cd39b4c2183f1ab96e07f2102dab61ff49a14db6a7d02b0cd1fbb78fc4b18312b5b4e54dae4dba2fbfef536d752aeffffffff838d0427d0ec650a68aa46bb0b098aea4422c071b2ca78352a077959d07cea1d01000000232200208c2353173743b595dfb4a07b72ba8e42e3797da74e87fe7d9d7497e3b2028903ffffffff0270aaf00800000000160014d85c2b71d0060b09c9886aeb815e50991dda124d00e1f5050000000016001400aea9a2e5f0f876a588df5546e8742d1d87008f000400473044022062eb7a556107a7c73f45ac4ab5a1dddf6f7075fb1275969a7f383efff784bcb202200c05dbb7470dbf2f08557dd356c7325c1ed30913e996cd3840945db12228da5f01473044022065f45ba5998b59a27ffe1a7bed016af1f1f90d54b3aa8f7450aa5f56a25103bd02207f724703ad1edb96680b284b56d4ffcb88f7fb759eabbe08aa30f29b851383d20147522103089dc10c7ac6db54f91329af617333db388cead0c231f723379d1b99030b02dc21023add904f3d6dcf59ddb906b0dee23529b7ffb9ed50e5e86151926860221f0e7352ae00000000"
  )

  private def assertInvalidArgument(responseF: Future[?]): Future[Assertion] = {
    recoverToExceptionIf[StatusRuntimeException](responseF).map { err =>
      assert(err.getStatus.getCode == Status.Code.INVALID_ARGUMENT)
    }
  }

  it must "finalizepsbt" in { clientServer =>
    clientServer.client
      .finalizePsbt(FinalizePsbtRequest(psbt = signedPsbt.base64))
      .map { response =>
        assert(PSBT.fromBase64(response.psbtBase64) == finalizedPsbt)
      }
  }

  it must "finalizepsbt with a hex PSBT" in { clientServer =>
    clientServer.client
      .finalizePsbt(FinalizePsbtRequest(psbt = signedPsbt.hex))
      .map { response =>
        assert(PSBT.fromBase64(response.psbtBase64) == finalizedPsbt)
      }
  }

  it must "fail to finalizepsbt with an invalid PSBT" in { clientServer =>
    assertInvalidArgument(
      clientServer.client.finalizePsbt(FinalizePsbtRequest(psbt = "notapsbt")))
  }

  it must "extractfrompsbt" in { clientServer =>
    clientServer.client
      .extractFromPsbt(ExtractFromPsbtRequest(psbt = finalizedPsbt.base64))
      .map { response =>
        assert(response.txHex == extractedTx.hex)
      }
  }

  it must "fail to extractfrompsbt from an unfinalized PSBT" in {
    clientServer =>
      val unfinalized = PSBT.fromUnsignedTx(finalizedPsbt.transaction)
      assertInvalidArgument(
        clientServer.client.extractFromPsbt(
          ExtractFromPsbtRequest(psbt = unfinalized.base64)))
  }

  it must "converttopsbt" in { clientServer =>
    val tx = finalizedPsbt.transaction
    clientServer.client
      .convertToPsbt(ConvertToPsbtRequest(txHex = tx.hex))
      .map { response =>
        assert(response.psbtBase64 == PSBT.fromUnsignedTx(tx).base64)
      }
  }

  it must "combinepsbts and joinpsbts" in { clientServer =>
    // each half holds one of the finalized PSBT's inputs
    val first =
      PSBT(finalizedPsbt.globalMap,
           Vector(finalizedPsbt.inputMaps.head, InputPSBTMap(Vector.empty)),
           finalizedPsbt.outputMaps)
    val second =
      PSBT(finalizedPsbt.globalMap,
           Vector(InputPSBTMap(Vector.empty), finalizedPsbt.inputMaps.last),
           finalizedPsbt.outputMaps)
    val psbts = Vector(first.base64, second.base64)
    for {
      combined <- clientServer.client.combinePsbts(
        CombinePsbtsRequest(psbts = psbts))
      joined <- clientServer.client.joinPsbts(JoinPsbtsRequest(psbts = psbts))
    } yield {
      assert(PSBT.fromBase64(combined.psbtBase64) == finalizedPsbt)
      assert(PSBT.fromBase64(joined.psbtBase64) == finalizedPsbt)
    }
  }

  it must "fail to combinepsbts without any PSBTs" in { clientServer =>
    assertInvalidArgument(
      clientServer.client.combinePsbts(
        CombinePsbtsRequest(psbts = Vector.empty)))
  }

  it must "analyzepsbt" in { clientServer =>
    // an unsigned transaction whose utxo hasn't been added yet
    val psbt = PSBT.fromUnsignedTx(finalizedPsbt.transaction)
    clientServer.client
      .analyzePsbt(AnalyzePsbtRequest(psbt = psbt.base64))
      .map { response =>
        assert(response.inputs.size == psbt.inputMaps.size)
        assert(
          response.inputs.forall(input => !input.hasUtxo && !input.isFinal))
        assert(response.inputs.forall(_.missingSigs.isEmpty))
        assert(
          response.inputs.forall(_.next == PSBTRole.UpdaterPSBTRole.shortName))
        assert(response.feeSats.isEmpty)
        assert(response.estimatedVsize.isEmpty)
        assert(response.estimatedSatsPerVbyte.isEmpty)
        assert(response.next == PSBTRole.UpdaterPSBTRole.shortName)
      }
  }

  it must "decodepsbt" in { clientServer =>
    clientServer.client
      .decodePsbt(DecodePsbtRequest(psbt = finalizedPsbt.base64))
      .map { response =>
        val expected =
          ujson.read(SerializedPSBT.decodePSBT(finalizedPsbt).toJson.toString())
        assert(ujson.read(response.json) == expected)
      }
  }

  it must "decoderawtransaction" in { clientServer =>
    clientServer.client
      .decodeRawTransaction(
        DecodeRawTransactionRequest(txHex = extractedTx.hex))
      .map { response =>
        val expected = ujson.read(
          SerializedTransaction
            .decodeRawTransaction(extractedTx)
            .toJson
            .toString())
        assert(ujson.read(response.json) == expected)
      }
  }

  it must "decodeaccept" in { clientServer =>
    clientServer.client
      .decodeAccept(DecodeAcceptRequest(acceptHex = DLCTestUtil.acceptHex))
      .map { response =>
        assert(
          ujson.read(response.json) == DLCTestUtil.expectedAccept("result"))
      }
  }

  it must "decodesign" in { clientServer =>
    clientServer.client
      .decodeSign(DecodeSignRequest(signHex = DLCTestUtil.signHex))
      .map { response =>
        assert(ujson.read(response.json) == DLCTestUtil.expectedSign("result"))
      }
  }

  it must "decodeoffer" in { clientServer =>
    val offer = DLCWalletUtil.sampleDLCOffer.toTLV
    clientServer.client
      .decodeOffer(DecodeOfferRequest(offerHex = offer.hex))
      .map { response =>
        val expected =
          upickle.default.writeJs(offer)(using Picklers.offerTLVWriter)
        assert(ujson.read(response.json) == expected)
      }
  }

  it must "fail to decodeoffer with an invalid offer" in { clientServer =>
    assertInvalidArgument(
      clientServer.client.decodeOffer(DecodeOfferRequest(offerHex = "00")))
  }

  it must "decodecontractinfo" in { clientServer =>
    val contractInfo = ContractInfoV0TLV.dummy
    clientServer.client
      .decodeContractInfo(
        DecodeContractInfoRequest(contractInfoHex = contractInfo.hex))
      .map { response =>
        val expected = upickle.default.writeJs(contractInfo)(
          using Picklers.contractInfoV0TLVJsonWriter)
        assert(ujson.read(response.json) == expected)
      }
  }

  it must "decodeannouncement" in { clientServer =>
    val announcement: OracleAnnouncementTLV = OracleAnnouncementV0TLV.dummy
    clientServer.client
      .decodeAnnouncement(
        DecodeAnnouncementRequest(announcementHex = announcement.hex))
      .map { response =>
        val expected = upickle.default.writeJs(announcement)(
          using Picklers.oracleAnnouncementTLVJsonWriter)
        assert(ujson.read(response.json) == expected)
      }
  }

  it must "decodeattestments" in { clientServer =>
    val attestments = OracleAttestmentV0TLV.dummy
    clientServer.client
      .decodeAttestments(
        DecodeAttestmentsRequest(attestmentsHex = attestments.hex))
      .map { response =>
        val expected = upickle.default.writeJs(attestments)(
          using Picklers.oracleAttestmentV0Writer)
        assert(ujson.read(response.json) == expected)
      }
  }

  it must "createmultisig" in { clientServer =>
    val keys = Vector.fill(3)(ECPublicKey.freshPublicKey)
    val spk = MultiSignatureScriptPubKey(2, keys.sortBy(_.hex))
    clientServer.client
      .createMultisig(
        CreateMultisigRequest(requiredKeys = 2,
                              publicKeys = keys.map(_.hex),
                              addressType = "segwit"))
      .map { response =>
        val expected = Bech32Address(P2WSHWitnessSPKV0(spk), RegTest)
        assert(response.address == expected.toString)
        assert(response.redeemScript == spk.hex)
      }
  }

  it must "fail to createmultisig for taproot" in { clientServer =>
    val keys = Vector.fill(2)(ECPublicKey.freshPublicKey)
    assertInvalidArgument(
      clientServer.client.createMultisig(
        CreateMultisigRequest(requiredKeys = 1,
                              publicKeys = keys.map(_.hex),
                              addressType = "p2tr")))
  }
}
