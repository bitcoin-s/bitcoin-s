package org.bitcoins.commons.serializers

import org.bitcoins.commons.jsonmodels.*
import org.bitcoins.commons.jsonmodels.bitcoind.RpcOpts.{
  AddressType,
  LabelPurpose
}
import org.bitcoins.commons.jsonmodels.bitcoind.*
import org.bitcoins.commons.jsonmodels.clightning.CLightningJsonModels.*
import org.bitcoins.commons.jsonmodels.eclair.WebSocketEvent.{
  ChannelClosed,
  ChannelConfirmed,
  ChannelCreated,
  ChannelFundingCreated,
  ChannelReady,
  ChannelStateChange
}
import org.bitcoins.commons.jsonmodels.eclair.*
import org.bitcoins.commons.serializers.JsonSerializers.*
import org.bitcoins.core.config.*
import org.bitcoins.core.currency.*
import org.bitcoins.core.number.*
import org.bitcoins.core.p2p.ServiceIdentifier
import org.bitcoins.core.protocol.blockchain.{Block, BlockHeader, MerkleBlock}
import org.bitcoins.core.protocol.ln.*
import org.bitcoins.core.protocol.ln.channel.*
import org.bitcoins.core.protocol.ln.currency.*
import org.bitcoins.core.protocol.ln.fee.FeeProportionalMillionths
import org.bitcoins.core.protocol.ln.node.{Feature, FeatureSupport, NodeId}
import org.bitcoins.core.protocol.ln.routing.{ChannelRoute, NodeRoute, Route}
import org.bitcoins.core.protocol.script.*
import org.bitcoins.core.protocol.script.descriptor.Descriptor
import org.bitcoins.core.protocol.tlv.{
  OracleAnnouncementV0TLV,
  OracleAttestmentV0TLV
}
import org.bitcoins.core.protocol.transaction.*
import org.bitcoins.core.protocol.{
  Address,
  Bech32mAddress,
  BitcoinAddress,
  P2PKHAddress,
  P2SHAddress
}
import org.bitcoins.core.psbt.PSBT
import org.bitcoins.core.script.ScriptType
import org.bitcoins.core.wallet.fee.*
import org.bitcoins.crypto.*
import org.bitcoins.crypto.frost.{FrostNoncePriv, FrostNoncePub}
import org.bitcoins.crypto.musig.{MuSigNoncePriv, MuSigNoncePub}
import play.api.libs.json.*
import ujson.{Num, Str, Value}
import scodec.bits.ByteVector

import java.io.File
import java.net.*
import java.nio.file.Path
import java.time.*
import java.util.UUID
import scala.concurrent.duration.*
import scala.util.{Failure, Success, Try}

object JsonReaders {

  implicit val byteVectorReads: Reads[ByteVector] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(str => ByteVector.fromHex(str))(jsValue)
    }
  }

  /** Tries to prase the provided JSON into a map with keys of type `K` and
    * values of type `V`
    */
  def mapReads[K, V](
      js: JsValue
  )(implicit readsK: Reads[K], readsV: Reads[V]): JsResult[Map[K, V]] = {
    js.validate[JsObject].flatMap { jsObj =>
      val jsResults: scala.collection.Seq[(JsResult[K], JsResult[V])] =
        jsObj.fields.map { case (key, value) =>
          JsString(key).validate[K] -> value.validate[V]
        }

      val allErrors: scala.collection.Seq[
        (JsPath, scala.collection.Seq[JsonValidationError])
      ] =
        jsResults.collect {
          case (JsError(keyErrors), _)   => keyErrors
          case (_, JsError(valueErrors)) => valueErrors
        }.flatten

      if (allErrors.nonEmpty) {
        JsError(allErrors)
      } else {
        JsSuccess(jsResults.collect { case (JsSuccess(k, _), JsSuccess(v, _)) =>
          k -> v
        }.toMap)
      }
    }
  }

  implicit object URLReads extends Reads[URL] {

    override def reads(json: JsValue): JsResult[URL] =
      SerializerUtil.processJsString[URL](str => new URI(str).toURL)(json)
  }

  implicit object ZonedDateTimeReads extends Reads[ZonedDateTime] {

    override def reads(json: JsValue): JsResult[ZonedDateTime] =
      SerializerUtil.processJsNumberBigInt[ZonedDateTime](bigInt =>
        ZonedDateTime.ofInstant(
          Instant.ofEpochSecond(bigInt.toLong),
          ZoneOffset.UTC
        ))(json)
  }

  implicit object LocalDateTimeReads extends Reads[LocalDateTime] {

    override def reads(json: JsValue): JsResult[LocalDateTime] =
      SerializerUtil.processJsNumberBigInt[LocalDateTime](bigInt =>
        LocalDateTime.ofInstant(
          Instant.ofEpochSecond(bigInt.toLong),
          ZoneId.systemDefault()
        ))(json)
  }

  implicit object BigIntReads extends Reads[BigInt] {

    override def reads(json: JsValue): JsResult[BigInt] =
      SerializerUtil.processJsNumber[BigInt](_.toBigInt)(json)
  }

  implicit object Sha256DigestReads extends Reads[Sha256Digest] {

    override def reads(json: JsValue): JsResult[Sha256Digest] =
      SerializerUtil.processJsString[Sha256Digest](Sha256Digest.fromHex)(json)
  }

  implicit object RipeMd160DigestReads extends Reads[RipeMd160Digest] {

    override def reads(json: JsValue): JsResult[RipeMd160Digest] =
      SerializerUtil.processJsString[RipeMd160Digest](RipeMd160Digest.fromHex)(
        json
      )
  }

  implicit object RipeMd160DigestBEReads extends Reads[RipeMd160DigestBE] {

    override def reads(json: JsValue): JsResult[RipeMd160DigestBE] =
      SerializerUtil.processJsString[RipeMd160DigestBE](
        RipeMd160DigestBE.fromHex
      )(json)
  }

  implicit object DoubleSha256DigestReads extends Reads[DoubleSha256Digest] {

    override def reads(json: JsValue): JsResult[DoubleSha256Digest] =
      SerializerUtil.processJsString[DoubleSha256Digest](
        DoubleSha256Digest.fromHex
      )(json)
  }

  implicit object DoubleSha256DigestBEReads
      extends Reads[DoubleSha256DigestBE] {

    override def reads(json: JsValue): JsResult[DoubleSha256DigestBE] =
      SerializerUtil.processJsString[DoubleSha256DigestBE](
        DoubleSha256DigestBE.fromHex
      )(json)
  }

  implicit object BitcoinsReads extends Reads[Bitcoins] {

    override def reads(json: JsValue): JsResult[Bitcoins] =
      SerializerUtil.processJsNumber[Bitcoins](Bitcoins(_))(json)
  }

  implicit object CurrencyUnitReads extends Reads[CurrencyUnit] {

    override def reads(json: JsValue): JsResult[CurrencyUnit] =
      SerializerUtil.processJsNumber[CurrencyUnit](num =>
        Satoshis(num.toBigInt))(json)
  }

  implicit object SatoshisReads extends Reads[Satoshis] {

    override def reads(json: JsValue): JsResult[Satoshis] =
      SerializerUtil.processJsNumber[Satoshis](num => Satoshis(num.toBigInt))(
        json
      )
  }

  implicit object BlockHeaderReads extends Reads[BlockHeader] {

    override def reads(json: JsValue): JsResult[BlockHeader] =
      SerializerUtil.processJsString[BlockHeader](BlockHeader.fromHex)(json)
  }

  implicit object UInt16Reads extends Reads[UInt16] {

    override def reads(json: JsValue): JsResult[UInt16] =
      json match {
        case JsNumber(n) =>
          n.toBigIntExact match {
            case Some(num) => JsSuccess(UInt16(num))
            case None      => SerializerUtil.buildErrorMsg("UInt16", n)
          }
        case JsString(s) => JsSuccess(UInt16.fromHex(s))
        case err @ (JsNull | _: JsBoolean | _: JsArray | _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsnumber", err)
      }
  }

  implicit object Int32Reads extends Reads[Int32] {

    override def reads(json: JsValue): JsResult[Int32] =
      json match {
        case JsNumber(n) =>
          n.toBigIntExact match {
            case Some(num) => JsSuccess(Int32(num))
            case None      => SerializerUtil.buildErrorMsg("Int32", n)
          }
        case JsString(s) => JsSuccess(Int32.fromHex(s))
        case err @ (JsNull | _: JsBoolean | _: JsArray | _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsnumber", err)
      }
  }

  implicit object UInt32Reads extends Reads[UInt32] {

    override def reads(json: JsValue): JsResult[UInt32] =
      json match {
        case JsNumber(n) =>
          n.toBigIntExact match {
            case Some(num) =>
              if (num >= 0) {
                JsSuccess(UInt32(num))
              } else {
                SerializerUtil.buildErrorMsg("positive_value", num)
              }
            case None => SerializerUtil.buildErrorMsg("UInt32", n)
          }
        case JsString(s) => JsSuccess(UInt32.fromHex(s))
        case err @ (JsNull | _: JsBoolean | _: JsArray | _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsnumber", err)
      }
  }

  implicit object UInt64Reads extends Reads[UInt64] {

    override def reads(json: JsValue): JsResult[UInt64] =
      json match {
        case JsNumber(n) =>
          n.toBigIntExact match {
            case Some(num) =>
              if (num >= 0) {
                JsSuccess(UInt64(num))
              } else {
                SerializerUtil.buildErrorMsg("positive_value", num)
              }
            case None => SerializerUtil.buildErrorMsg("UInt32", n)
          }
        case JsString(s) => JsSuccess(UInt64.fromHex(s))
        case err @ (JsNull | _: JsBoolean | _: JsArray | _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsnumber", err)
      }
  }

  implicit object AddressTypeReads extends Reads[AddressType] {

    override def reads(json: JsValue): JsResult[AddressType] =
      SerializerUtil.processJsStringOpt(AddressType.fromStringOpt)(json)
  }

  implicit object LabelPurposeReads extends Reads[LabelPurpose] {

    override def reads(json: JsValue): JsResult[LabelPurpose] =
      json match {
        case JsString("send")    => JsSuccess(LabelPurpose.Send)
        case JsString("receive") => JsSuccess(LabelPurpose.Receive)
        // TODO better error message?
        case err =>
          SerializerUtil.buildErrorMsg(expected = "send or receive", err)
      }
  }

  implicit object WitnessVersionReads extends Reads[WitnessVersion] {

    override def reads(json: JsValue): JsResult[WitnessVersion] =
      json match {
        case JsNumber(num) if num == 0 => JsSuccess(WitnessVersion0)
        case JsNumber(num) if num != 0 =>
          SerializerUtil.buildErrorMsg("Expected witness_version 0", num)
        case err =>
          SerializerUtil.buildErrorMsg(
            "Expected numerical witness_version",
            err
          )
      }
  }

  implicit object AddressReads extends Reads[Address] {

    override def reads(json: JsValue): JsResult[Address] =
      json match {
        case JsString(s) =>
          Address.fromStringT(s) match {
            case Success(address) => JsSuccess(address)
            case Failure(err) =>
              SerializerUtil.buildErrorMsg("address", err)
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object BitcoinNetworkReads extends Reads[BitcoinNetwork] {

    override def reads(json: JsValue): JsResult[BitcoinNetwork] =
      SerializerUtil.processJsString(BitcoinNetworks.fromString)(json)

  }

  // Errors for Unit return types are caught in RpcClient::checkUnit
  implicit object UnitReads extends Reads[Unit] {
    override def reads(json: JsValue): JsResult[Unit] = JsSuccess(())
  }

  implicit object InetAddressReads extends Reads[InetAddress] {

    override def reads(json: JsValue): JsResult[InetAddress] =
      SerializerUtil.processJsString[InetAddress](InetAddress.getByName)(json)
  }

  implicit object ECDigitalSignatureReads extends Reads[ECDigitalSignature] {

    override def reads(json: JsValue): JsResult[ECDigitalSignature] = {
      SerializerUtil.processJsString(ECDigitalSignature.fromHex)(json)
    }
  }

  implicit object ScriptPubKeyReads extends Reads[ScriptPubKey] {

    override def reads(json: JsValue): JsResult[ScriptPubKey] =
      SerializerUtil.processJsString[ScriptPubKey](ScriptPubKey.fromAsmHex)(
        json
      )
  }

  implicit object ScriptWitnessReads extends Reads[ScriptWitness] {

    override def reads(json: JsValue): JsResult[ScriptWitness] =
      SerializerUtil.processJsStringOpt[ScriptWitness](
        ScriptWitness.fromHexOpt
      )(json)
  }

  implicit object DescriptorReads extends Reads[Descriptor] {

    override def reads(json: JsValue): JsResult[Descriptor] = {
      SerializerUtil.processJsStringOpt[Descriptor](Descriptor.fromStringOpt)(
        json
      )
    }
  }

  implicit object BlockReads extends Reads[Block] {

    override def reads(json: JsValue): JsResult[Block] =
      SerializerUtil.processJsString[Block](Block.fromHex)(json)
  }

  implicit object Sha256Hash160DigestReads extends Reads[Sha256Hash160Digest] {

    override def reads(json: JsValue): JsResult[Sha256Hash160Digest] =
      SerializerUtil.processJsString[Sha256Hash160Digest](
        Sha256Hash160Digest.fromHex
      )(json)
  }

  implicit object ECPublicKeyReads extends Reads[ECPublicKey] {

    override def reads(json: JsValue): JsResult[ECPublicKey] =
      SerializerUtil.processJsString[ECPublicKey](ECPublicKey.fromHex)(json)
  }

  implicit object ECPublicKeyBytesReads extends Reads[ECPublicKeyBytes] {

    override def reads(json: JsValue): JsResult[ECPublicKeyBytes] =
      SerializerUtil.processJsString[ECPublicKeyBytes](
        ECPublicKeyBytes.fromHex
      )(json)
  }

  implicit object SchnorrPublicKeyReads extends Reads[SchnorrPublicKey] {

    override def reads(json: JsValue): JsResult[SchnorrPublicKey] =
      SerializerUtil.processJsString[SchnorrPublicKey](
        SchnorrPublicKey.fromHex
      )(json)
  }

  implicit object XOnlyPubKeyReads extends Reads[XOnlyPubKey] {
    override def reads(json: JsValue): JsResult[XOnlyPubKey] = {
      SerializerUtil.processJsString(XOnlyPubKey.fromHex)(json)
    }
  }

  implicit object MuSigNoncePrivReads extends Reads[MuSigNoncePriv] {

    override def reads(json: JsValue): JsResult[MuSigNoncePriv] =
      SerializerUtil.processJsString[MuSigNoncePriv](MuSigNoncePriv.fromHex)(
        json
      )
  }

  implicit object MuSigNoncePubReads extends Reads[MuSigNoncePub] {

    override def reads(json: JsValue): JsResult[MuSigNoncePub] =
      SerializerUtil.processJsString[MuSigNoncePub](MuSigNoncePub.fromHex)(
        json
      )
  }

  implicit object FrostNoncePrivReads extends Reads[FrostNoncePriv] {

    override def reads(json: JsValue): JsResult[FrostNoncePriv] =
      SerializerUtil.processJsString[FrostNoncePriv](FrostNoncePriv.fromHex)(
        json
      )
  }
  implicit object FrostNoncePubReads extends Reads[FrostNoncePub] {

    override def reads(json: JsValue): JsResult[FrostNoncePub] =
      SerializerUtil.processJsString[FrostNoncePub](FrostNoncePub.fromHex)(json)
  }

  implicit object SchnorrNonceReads extends Reads[SchnorrNonce] {

    override def reads(json: JsValue): JsResult[SchnorrNonce] =
      SerializerUtil.processJsString[SchnorrNonce](SchnorrNonce.fromHex)(json)
  }

  implicit object SchnorrDigitalSignatureReads
      extends Reads[SchnorrDigitalSignature] {

    override def reads(json: JsValue): JsResult[SchnorrDigitalSignature] =
      SerializerUtil.processJsString[SchnorrDigitalSignature](
        SchnorrDigitalSignature.fromHex
      )(json)
  }

  implicit object FieldElementReads extends Reads[FieldElement] {

    override def reads(json: JsValue): JsResult[FieldElement] =
      SerializerUtil.processJsString[FieldElement](FieldElement.fromHex)(json)
  }

  implicit object P2PKHAddressReads extends Reads[P2PKHAddress] {

    override def reads(json: JsValue): JsResult[P2PKHAddress] =
      json match {
        case JsString(s) =>
          P2PKHAddress.fromStringT(s) match {
            case Success(address) => JsSuccess(address)
            case Failure(err) =>
              SerializerUtil.buildErrorMsg("p2pkhaddress", err)
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object P2SHAddressReads extends Reads[P2SHAddress] {

    override def reads(json: JsValue): JsResult[P2SHAddress] =
      json match {
        case JsString(s) =>
          P2SHAddress.fromStringT(s) match {
            case Success(address) => JsSuccess(address)
            case Failure(err) =>
              SerializerUtil.buildErrorMsg("p2shaddress", err)
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object ScriptSignatureReads extends Reads[ScriptSignature] {

    override def reads(json: JsValue): JsResult[ScriptSignature] =
      SerializerUtil.processJsString[ScriptSignature](
        ScriptSignature.fromAsmHex
      )(json)
  }

  implicit object TransactionInputReads extends Reads[TransactionInput] {

    override def reads(json: JsValue): JsResult[TransactionInput] = {
      (json \ "sequence").validate[UInt32].flatMap { sequence =>
        (json \ "coinbase").validate[String] match {
          case s: JsSuccess[String] =>
            JsSuccess(
              CoinbaseInput(ScriptSignature.fromAsmHex(s.value), sequence)
            )
          case _ =>
            (json \ "txid").validate[DoubleSha256DigestBE].flatMap { txid =>
              (json \ "vout").validate[UInt32].flatMap { vout =>
                (json \ "scriptSig" \ "hex")
                  .validate[ScriptSignature]
                  .flatMap { scriptSig =>
                    JsSuccess(
                      TransactionInput(
                        TransactionOutPoint(txid.flip, vout),
                        scriptSig,
                        sequence
                      )
                    )
                  }
              }
            }
        }
      }
    }
  }

  implicit object Bech32mAddressReads extends Reads[Bech32mAddress] {
    override def reads(json: JsValue): JsResult[Bech32mAddress] =
      json match {
        case JsString(s) =>
          Bech32mAddress.fromStringT(s) match {
            case Success(address) =>
              JsSuccess(address)
            case Failure(err) =>
              SerializerUtil.buildErrorMsg("Bech32mAddress", err)
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object BitcoinAddressReads extends Reads[BitcoinAddress] {

    override def reads(json: JsValue): JsResult[BitcoinAddress] =
      json match {
        case JsString(s) =>
          BitcoinAddress.fromStringT(s) match {
            case Success(address) =>
              JsSuccess(address)
            case Failure(err) =>
              SerializerUtil.buildErrorMsg("address", err)
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object MerkleBlockReads extends Reads[MerkleBlock] {

    override def reads(json: JsValue): JsResult[MerkleBlock] =
      SerializerUtil.processJsString[MerkleBlock](MerkleBlock.fromHex)(json)
  }

  implicit object TransactionReads extends Reads[Transaction] {

    override def reads(json: JsValue): JsResult[Transaction] =
      SerializerUtil.processJsString[Transaction](Transaction.fromHex)(json)
  }

  implicit object PSBTReads extends Reads[PSBT] {

    override def reads(json: JsValue): JsResult[PSBT] =
      SerializerUtil.processJsString[PSBT](PSBT.fromString)(json)
  }

  implicit object TransactionOutPointReads extends Reads[TransactionOutPoint] {
    private case class OutPoint(txid: DoubleSha256DigestBE, vout: UInt32)

    override def reads(json: JsValue): JsResult[TransactionOutPoint] = {
      implicit val outPointReads: Reads[OutPoint] = Json.reads[OutPoint]
      json.validate[OutPoint] match {
        case JsSuccess(op, _) =>
          JsSuccess(TransactionOutPoint(op.txid.flip, op.vout))
        case JsError(err) =>
          JsError(s"Could not parse TransactionOutPoint, got ${err.toString()}")
      }
    }
  }

  implicit object RpcAddressReads extends Reads[RpcAddress] {

    def reads(json: JsValue): JsResult[RpcAddress] =
      json match {
        case array: JsArray =>
          val bitcoinResult = array.value.find(_.isInstanceOf[JsNumber]) match {
            case Some(JsNumber(n)) => JsSuccess(Bitcoins(n))
            case Some(
                  err @ (JsNull | _: JsBoolean | _: JsString | _: JsArray |
                  _: JsObject)
                ) =>
              SerializerUtil.buildJsErrorMsg("jsnumber", err)
            case None => JsError("error.expected.balance")
          }
          bitcoinResult.flatMap { bitcoins =>
            val jsStrings =
              array.value
                .filter(_.isInstanceOf[JsString])
                .map(_.asInstanceOf[JsString].value)
            val addressResult = jsStrings.find(BitcoinAddress.isValid) match {
              case Some(s) =>
                BitcoinAddress.fromStringT(s) match {
                  case Success(a) => JsSuccess(a)
                  case Failure(err) =>
                    SerializerUtil.buildErrorMsg("address", err)
                }
              case None => JsError("error.expected.address")
            }
            addressResult.flatMap { address =>
              val account = jsStrings.find(s => !BitcoinAddress.isValid(s))
              JsSuccess(RpcAddress(address, bitcoins, account))
            }
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsString |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsarray", err)
      }
  }

  implicit object HashTypeReads extends Reads[HashType] {

    override def reads(json: JsValue): JsResult[HashType] =
      SerializerUtil.processJsString {
        case "ALL"                 => HashType.sigHashAll
        case "NONE"                => HashType.sigHashNone
        case "SINGLE"              => HashType.sigHashSingle
        case "ALL|ANYONECANPAY"    => HashType.sigHashAllAnyoneCanPay
        case "NONE|ANYONECANPAY"   => HashType.sigHashNoneAnyoneCanPay
        case "SINGLE|ANYONECANPAY" => HashType.sigHashSingleAnyoneCanPay
      }(json)
  }

  implicit object FinalizedPsbtReads extends Reads[FinalizedPsbt] {

    override def reads(json: JsValue): JsResult[FinalizedPsbt] =
      (json \ "complete").validate[Boolean].flatMap { completed =>
        if (completed) {
          (json \ "hex").validate[Transaction].flatMap { tx =>
            JsSuccess(FinalizedPsbt(tx))
          }
        } else {
          JsError("PSBT was not completed!")
        }
      }
  }

  implicit object NonFinalizedPsbtReads extends Reads[NonFinalizedPsbt] {

    override def reads(json: JsValue): JsResult[NonFinalizedPsbt] =
      if ((json \ "hex").isDefined) {
        JsError("PSBT was submitted as a serialized hex transaction!")
      } else {
        (json \ "psbt").validate[PSBT].map(NonFinalizedPsbt.apply)
      }
  }

  implicit object FinalizePsbtResultReads extends Reads[FinalizePsbtResult] {

    override def reads(json: JsValue): JsResult[FinalizePsbtResult] =
      if ((json \ "hex").isDefined) {
        json.validate[FinalizedPsbt]
      } else {
        json.validate[NonFinalizedPsbt]
      }
  }

  implicit object RpcPsbtOutputReads extends Reads[RpcPsbtOutput] {

    override def reads(json: JsValue): JsResult[RpcPsbtOutput] =
      for {
        redeemScript <- (json \ "redeem_script").validateOpt[RpcPsbtScript]
        witnessScript <- (json \ "witness_script").validateOpt[RpcPsbtScript]
        unknown <- (json \ "unknown").validateOpt[Map[String, String]]
        bip32Derivs <- (json \ "bip32_derivs")
          .validateOpt[Vector[PsbtBIP32Deriv]]
      } yield RpcPsbtOutput(redeemScript, witnessScript, bip32Derivs, unknown)
  }

  implicit object PsbtBIP32DerivsReads extends Reads[PsbtBIP32Deriv] {

    override def reads(json: JsValue): JsResult[PsbtBIP32Deriv] =
      for {
        pubkey <- (json \ "pubkey").validate[ECPublicKey]
        masterFingerprint <- (json \ "master_fingerprint").validate[String]
        path <- (json \ "path").validate[String]
      } yield PsbtBIP32Deriv(
        pubkey = pubkey,
        masterFingerprint = masterFingerprint,
        path = path
      )
  }

  implicit object RpcPsbtScriptReads extends Reads[RpcPsbtScript] {

    override def reads(json: JsValue): JsResult[RpcPsbtScript] =
      for {
        asm <- (json \ "asm").validate[String]
        hex <- (json \ "hex").validate[ScriptPubKey]
        scriptType <- (json \ "type").validateOpt[ScriptType]
        address <- (json \ "address").validateOpt[BitcoinAddress]
      } yield RpcPsbtScript(
        asm = asm,
        hex = hex,
        scriptType = scriptType,
        address = address
      )
  }

  implicit object MapPubKeySignatureReads
      extends Reads[Map[ECPublicKey, ECDigitalSignature]] {

    override def reads(
        json: JsValue
    ): JsResult[Map[ECPublicKey, ECDigitalSignature]] =
      JsonReaders.mapReads(json)(
        using implicitly[Reads[ECPublicKey]],
        implicitly[Reads[ECDigitalSignature]]
      )
  }

  implicit object RpcPsbtInputV22Reads extends Reads[RpcPsbtInputV22] {

    override def reads(json: JsValue): JsResult[RpcPsbtInputV22] =
      for {
        nonWitnessUtxo <- (json \ "non_witness_utxo")
          .validateOpt[RpcTransactionV22]
        witnessUtxo <- (json \ "witness_utxo").validateOpt[PsbtWitnessUtxoInput]
        finalScriptSig <- (json \ "final_scriptSig").validateOpt[RpcPsbtScript]
        redeemScript <- (json \ "redeem_script").validateOpt[RpcPsbtScript]
        sighash <- (json \ "sighash").validateOpt[HashType]
        partialSignatures <- (json \ "partial_signatures")
          .validateOpt[Map[ECPublicKey, ECDigitalSignature]]
        witnessScript <- (json \ "witness_script").validateOpt[RpcPsbtScript]
        bip32Derivs <- (json \ "bi32_derivs")
          .validateOpt[Vector[PsbtBIP32Deriv]]
        finalScriptWitness <-
          JsSuccess(None) // todo(torkelrogstad) find an example of this
        unknown <- (json \ "unknown").validateOpt[Map[String, String]]
      } yield {
        bitcoind.RpcPsbtInputV22(
          nonWitnessUtxo = nonWitnessUtxo,
          witnessUtxo = witnessUtxo,
          partialSignatures = partialSignatures,
          sighash = sighash,
          redeemScript = redeemScript,
          witnessScript = witnessScript,
          bip32Derivs = bip32Derivs,
          finalScriptSig = finalScriptSig,
          finalScriptwitness = finalScriptWitness,
          unknown = unknown
        )
      }

  }

  implicit object ScriptTypeReads extends Reads[ScriptType] {

    override def reads(json: JsValue): JsResult[ScriptType] =
      json
        .validate[String]
        .map(ScriptType.fromString)
  }

  implicit object TestMempoolAcceptResultReads
      extends Reads[TestMempoolAcceptResult] {

    override def reads(json: JsValue): JsResult[TestMempoolAcceptResult] =
      for {
        txid <- (json \ "txid").validate[DoubleSha256DigestBE]
        allowed <- (json \ "allowed").validate[Boolean]
        rejectReason <- (json \ "reject-reason").validateOpt[String]
      } yield TestMempoolAcceptResult(txid, allowed, rejectReason)
  }

  // Currently takes in BTC/kB
  implicit object BitcoinFeeUnitReads extends Reads[BitcoinFeeUnit] {

    override def reads(json: JsValue): JsResult[BitcoinFeeUnit] =
      SerializerUtil.processJsNumber[BitcoinFeeUnit](num =>
        SatoshisPerByte(Satoshis((num * 100000).toBigInt)))(json)
  }

  implicit object SatoshisPerVByteReads extends Reads[SatoshisPerVirtualByte] {

    override def reads(json: JsValue): JsResult[SatoshisPerVirtualByte] =
      SerializerUtil.processJsNumberBigInt[SatoshisPerVirtualByte](num =>
        SatoshisPerVirtualByte.fromLong(num.toLong))(json)
  }

  implicit object SatoshisPerKWReads extends Reads[SatoshisPerKW] {
    override def reads(json: JsValue): JsResult[SatoshisPerKW] = {
      SerializerUtil.processJsNumberBigInt(num =>
        SatoshisPerKW(Satoshis(num.toLong)))(json)
    }
  }

  implicit object FileReads extends Reads[File] {

    override def reads(json: JsValue): JsResult[File] =
      SerializerUtil.processJsString[File](new File(_))(json)
  }

  implicit object PathReads extends Reads[Path] {

    override def reads(json: JsValue): JsResult[Path] =
      SerializerUtil.processJsString[Path](new File(_).toPath)(json)
  }

  implicit object URIReads extends Reads[URI] {

    override def reads(json: JsValue): JsResult[URI] =
      SerializerUtil.processJsString[URI](str => new URI("http://" + str))(json)
  }

  implicit object NetworkParamsReads extends Reads[NetworkParameters] {

    def reads(json: JsValue): JsResult[NetworkParameters] =
      json.validate[String].map(_.toLowerCase()).map {
        case "regtest" => RegTest
        case "main"    => MainNet
        case "test"    => TestNet3
      }
  }

  implicit object ServiceIdentifierReads extends Reads[ServiceIdentifier] {

    override def reads(json: JsValue): JsResult[ServiceIdentifier] =
      json match {
        case JsString(s) =>
          Try(ServiceIdentifier.fromString(s)) match {
            case Success(serviceIdentifier) => JsSuccess(serviceIdentifier)
            case Failure(err) =>
              SerializerUtil.buildJsErrorMsg(
                s"Unexpected Service Identifier: $err",
                json
              )
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object OracleAnnouncementV0TLVReads
      extends Reads[OracleAnnouncementV0TLV] {

    override def reads(json: JsValue): JsResult[OracleAnnouncementV0TLV] =
      json match {
        case JsString(s) =>
          OracleAnnouncementV0TLV.fromHexT(s) match {
            case Success(ann) => JsSuccess(ann)
            case Failure(err) =>
              SerializerUtil.buildJsErrorMsg(
                s"Unexpected Service Identifier: $err",
                json
              )
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit object OracleAttestmentV0TLVReads
      extends Reads[OracleAttestmentV0TLV] {

    override def reads(json: JsValue): JsResult[OracleAttestmentV0TLV] =
      json match {
        case JsString(s) =>
          OracleAttestmentV0TLV.fromHexT(s) match {
            case Success(att) => JsSuccess(att)
            case Failure(err) =>
              SerializerUtil.buildJsErrorMsg(
                s"Unexpected Service Identifier: $err",
                json
              )
          }
        case err @ (JsNull | _: JsBoolean | _: JsNumber | _: JsArray |
            _: JsObject) =>
          SerializerUtil.buildJsErrorMsg("jsstring", err)
      }
  }

  implicit val feeProportionalMillionthsReads
      : Reads[FeeProportionalMillionths] = Reads { js =>
    SerializerUtil.processJsNumberBigInt(FeeProportionalMillionths.fromBigInt)(
      js
    )
  }

  implicit val channelStateReads: Reads[ChannelState] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsStringOpt(ChannelState.fromStringOpt)(jsValue)
    }
  }

  implicit val normalChannelStateReads: Reads[ChannelState.NORMAL.type] =
    Reads { jsValue =>
      jsValue
        .validate[ChannelState]
        .flatMap {
          case ChannelState.NORMAL => JsSuccess(ChannelState.NORMAL)
          case state: ChannelState =>
            JsError(s"$state is not ChannelState.NORMAL")
        }
    }

  implicit val peerStateReads: Reads[PeerState] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsStringOpt(PeerState.fromString)(jsValue)
    }
  }

  implicit val picoBitcoinsReads: Reads[PicoBitcoins] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsNumberBigInt(PicoBitcoins.apply)(jsValue)
    }
  }

  implicit val msatReads: Reads[MilliSatoshis] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil
        .processJsNumberBigInt(MilliSatoshis.apply)(jsValue)
        .orElse {
          SerializerUtil.processJsString { str =>
            require(str.endsWith("msat"))
            val withoutUnit = str.dropRight(4)
            val num = BigInt(withoutUnit)
            MilliSatoshis(num)
          }(jsValue)
        }
    }
  }

  implicit val nodeIdReads: Reads[NodeId] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsString(NodeId.fromHex)(jsValue)
    }
  }

  implicit val lnHrpReads: Reads[LnHumanReadablePart] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(LnHumanReadablePart.fromStringOpt(_))(
        jsValue
      )
    }
  }

  implicit val lnInvoiceSignatureReads: Reads[LnInvoiceSignature] = {
    Reads { jsValue =>
      SerializerUtil.processJsString(LnInvoiceSignature.fromHex)(jsValue)
    }
  }

  implicit val inetSocketAddressReads: Reads[InetSocketAddress] = {
    Reads { jsValue =>
      SerializerUtil.processJsString { addr =>
        addr.split(":") match {
          case Array(host, portStr) =>
            val port = Try(portStr.toInt).getOrElse(
              throw new RuntimeException(s"Invalid port number `$portStr`")
            )
            InetSocketAddress.createUnresolved(host, port.toInt)
          case _ => throw new RuntimeException(s"Invalid inet address `$addr`")
        }
      }(jsValue)
    }
  }

  implicit val featureSupportReads: Reads[FeatureSupport] =
    Reads { jsValue =>
      SerializerUtil.processJsString {
        case "mandatory" => FeatureSupport.Mandatory
        case "optional"  => FeatureSupport.Optional
        case err: String =>
          throw new RuntimeException(s"Invalid feature support value: `$err`")
      }(jsValue)
    }

  lazy val featuresByName: Map[String, Feature] =
    org.bitcoins.core.protocol.ln.node.Features.knownFeatures
      .map(f => (f.rfcName, f))
      .toMap

  implicit val featureReads: Reads[Feature] =
    Reads { jsValue =>
      SerializerUtil.processJsString(featuresByName)(jsValue)
    }

  implicit val unknownFeatureReads: Reads[UnknownFeature] =
    Reads { jsValue =>
      SerializerUtil.processJsString(s => UnknownFeature(s.toInt))(jsValue)
    }

  implicit val featuresReads: Reads[Features] = {
    Reads { jsValue =>
      for {
        activatedObj <- (jsValue \ "activated")
          .validate[Map[String, FeatureSupport]]
        // eclair v0.14 omits `unknown` when there are none
        unknown <- (jsValue \ "unknown")
          .validateOpt[Set[UnknownFeature]]
          .map(_.getOrElse(Set.empty[UnknownFeature]))
      } yield {
        val activated = activatedObj.toSeq.map(x =>
          ActivatedFeature(featuresByName.apply(x._1), x._2))
        Features(
          activated = activated.toSet,
          unknown = unknown
        )
      }
    }
  }

  implicit val getInfoResultReads: Reads[GetInfoResult] = {
    Json.reads[GetInfoResult]
  }

  implicit val peerInfoReads: Reads[PeerInfo] = {
    Json.reads[PeerInfo]
  }

  implicit val shortChannelIdReads: Reads[ShortChannelId] = {
    Reads { jsValue =>
      SerializerUtil.processJsString(ShortChannelId.fromHumanReadableString)(
        jsValue
      )
    }
  }

  implicit val realChannelIdReads: Reads[RealChannelId] =
    Json.reads[RealChannelId]

  implicit val tempChannelIdReads: Reads[TempChannelId] =
    Reads {
      case string: JsString =>
        byteVectorReads.reads(string).map(TempChannelId(_))
      case x @ (_: JsBoolean | _: JsNumber | _: JsArray | _: JsObject |
          JsNull) =>
        JsError(s"Invalid json type for tempChannelId, got=$x")
    }

  implicit val shortIdsReads: Reads[ShortIds] =
    Json.reads[ShortIds]

  implicit val nodeInfoReads: Reads[NodeInfo] = {
    Reads { jsValue =>
      for {
        signature <- (jsValue \ "signature").validate[ECDigitalSignature]
        features <- (jsValue \ "features").validate[Features]
        timestamp <- (jsValue \ "timestamp" \ "unix")
          .validate[Instant](using instantReadsSeconds)
        nodeId <- (jsValue \ "nodeId").validate[NodeId]
        rgbColor <- (jsValue \ "rgbColor").validate[String]
        alias <- (jsValue \ "alias").validate[String]
        addresses <- (jsValue \ "addresses").validate[Vector[InetSocketAddress]]
      } yield NodeInfo(
        signature,
        features,
        timestamp,
        nodeId,
        rgbColor,
        alias,
        addresses
      )
    }
  }

  implicit val paymentPreimageReads: Reads[PaymentPreimage] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsString(PaymentPreimage.fromHex)(jsValue)
    }
  }

  implicit val paymentSecretReads: Reads[PaymentSecret] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsString(PaymentSecret.fromHex)(jsValue)
    }
  }

  implicit val fundedChannelIdReads: Reads[FundedChannelId] = {
    Reads { (jsValue: JsValue) =>
      SerializerUtil.processJsString(FundedChannelId.fromHex)(jsValue)
    }
  }

  implicit val channelDescReads: Reads[ChannelDesc] = {
    Json.reads[ChannelDesc]
  }

  implicit val createInvoiceResultReads: Reads[InvoiceResult] = {
    Reads { jsValue =>
      for {
        prefix <- (jsValue \ "prefix").validate[LnHumanReadablePart]
        timestamp <- (jsValue \ "timestamp")
          .validate[Instant](using instantReadsSeconds)
        nodeId <- (jsValue \ "nodeId").validate[NodeId]
        serialized <- (jsValue \ "serialized").validate[String]
        description <- (jsValue \ "description").validate[String]
        paymentHash <- (jsValue \ "paymentHash").validate[Sha256Digest]
        expiry <- (jsValue \ "expiry").validate[Long]
      } yield InvoiceResult(
        prefix,
        timestamp,
        nodeId,
        serialized,
        description,
        paymentHash,
        expiry.seconds
      )
    }
  }

  implicit val openChannelInfoReads: Reads[OpenChannelInfo] = Reads { jsValue =>
    for {
      nodeId <- (jsValue \ "nodeId").validate[NodeId]
      channelId <- (jsValue \ "channelId").validate[FundedChannelId]
      state <- (jsValue \ "state").validate[ChannelState.NORMAL.type]
      data <- (jsValue \ "data").validate[JsObject]
      active <- (data \ "commitments" \ "active")
        .validate[Vector[JsObject]]
      remoteMsat <-
        (active.head \ "localCommit" \ "spec" \ "toRemote")
          .validate[MilliSatoshis]
      localMsat <-
        (active.head \ "localCommit" \ "spec" \ "toLocal")
          .validate[MilliSatoshis]

    } yield OpenChannelInfo(
      nodeId = nodeId,
      channelId = channelId,
      localMsat = localMsat,
      remoteMsat = remoteMsat,
      state = state,
      data
    )
  }

  implicit val baseChannelInfoReads: Reads[BaseChannelInfo] = Reads { jsValue =>
    for {
      nodeId <- (jsValue \ "nodeId").validate[NodeId]
      channelId <- (jsValue \ "channelId").validate[FundedChannelId]
      state <- (jsValue \ "state").validate[ChannelState]
      data = jsValue \ "data"
      activeOpt <- (data \ "commitments" \ "active")
        .validateOpt[Vector[JsObject]]
      (localMsat, remoteMsat) <- activeOpt match {
        case Some(active) =>
          for {
            remote <- (active.head \ "localCommit" \ "spec" \ "toRemote")
              .validate[MilliSatoshis]
            local <- (active.head \ "localCommit" \ "spec" \ "toLocal")
              .validate[MilliSatoshis]
          } yield (local, remote)
        case None =>
          // eclair v0.14+ reports closed channels as a DATA_CLOSED summary
          // without commitments, carrying the final balances directly
          for {
            local <- (data \ "localBalance").validate[MilliSatoshis]
            remote <- (data \ "remoteBalance").validate[MilliSatoshis]
          } yield (local, remote)
      }
    } yield BaseChannelInfo(
      nodeId = nodeId,
      channelId = channelId,
      localMsat = localMsat,
      remoteMsat = remoteMsat,
      state = state
    )
  }

  implicit val channelInfoReads: Reads[ChannelInfo] = Reads { jsValue =>
    (jsValue \ "state")
      .validate[ChannelState]
      .flatMap {
        case ChannelState.NORMAL =>
          jsValue.validate[OpenChannelInfo]
        case _: ChannelState =>
          jsValue.validate[BaseChannelInfo]
      }
  }

  implicit val channelCommandResultStateReads: Reads[State] = Reads { jsValue =>
    SerializerUtil.processJsString(ChannelCommandResult.fromString)(jsValue)
  }

  implicit val channelCommandResultReads: Reads[ChannelCommandResult] = Reads {
    case obj: JsObject =>
      JsSuccess(ChannelCommandResult(obj.value.map { x =>
        val channelId = Try(FundedChannelId.fromHex(x._1)) match {
          case Success(id) => Right(id)
          case Failure(_)  => Left(ShortChannelId.fromHumanReadableString(x._1))
        }
        (channelId, x._2.validate[State].get)
      }))
    case err @ (JsNull | _: JsBoolean | _: JsString | _: JsArray |
        _: JsNumber) =>
      SerializerUtil.buildJsErrorMsg("jsobject", err)
  }

  implicit val updateRelayFeeResultReads: Reads[UpdateRelayFeeResult] =
    Reads {
      case obj: JsObject =>
        JsSuccess(UpdateRelayFeeResult(obj.value.map { x =>
          val channelId = Try(FundedChannelId.fromHex(x._1)) match {
            case Success(id) => Right(id)
            case Failure(_) =>
              Left(ShortChannelId.fromHumanReadableString(x._1))
          }
          val result = Try(
            UpdateRelayFee.OK(
              channelId = FundedChannelId.fromHex(
                (x._2 \ "channelId").validate[String].get
              ),
              feeBaseMsat =
                (x._2 \ "cmd" \ "feeBase").validate[MilliSatoshis].get,
              feeProportionalMillionths =
                (x._2 \ "cmd" \ "feeProportionalMillionths").validate[Long].get
            )
          ) match {
            case Success(ok) => ok
            case Failure(_)  => UpdateRelayFee.Error(x._2.toString())
          }
          (channelId, result)
        }.toMap))

      case err @ (JsNull | _: JsBoolean | _: JsString | _: JsArray |
          _: JsNumber) =>
        SerializerUtil.buildJsErrorMsg("jsobject", err)
    }

  implicit val channelFlagsReads: Reads[ChannelFlags] =
    Json.reads[ChannelFlags]

  implicit val channelUpdateReads: Reads[ChannelUpdate] = {
    Reads { jsValue =>
      for {
        signature <- (jsValue \ "signature").validate[ECDigitalSignature]
        chainHash <- (jsValue \ "chainHash").validate[DoubleSha256Digest]
        shortChannelId <- (jsValue \ "shortChannelId").validate[ShortChannelId]
        timestamp <- (jsValue \ "timestamp" \ "unix")
          .validate[Instant](using instantReadsSeconds)
        channelFlags <- (jsValue \ "channelFlags").validate[ChannelFlags]
        cltvExpiryDelta <- (jsValue \ "cltvExpiryDelta").validate[Int]
        htlcMinimumMsat <- (jsValue \ "htlcMinimumMsat").validate[MilliSatoshis]
        feeProportionalMillionths <- (jsValue \ "feeProportionalMillionths")
          .validate[FeeProportionalMillionths]
        htlcMaximumMsat <- (jsValue \ "htlcMaximumMsat")
          .validateOpt[MilliSatoshis]
        feeBaseMsat <- (jsValue \ "feeBaseMsat").validate[MilliSatoshis]
      } yield ChannelUpdate(
        signature,
        chainHash,
        shortChannelId,
        timestamp,
        channelFlags,
        cltvExpiryDelta,
        htlcMinimumMsat,
        feeProportionalMillionths,
        htlcMaximumMsat,
        feeBaseMsat
      )
    }
  }

  implicit val paymentIdReads: Reads[PaymentId] = Reads { jsValue =>
    SerializerUtil.processJsString(s => PaymentId(UUID.fromString(s)))(jsValue)
  }

  implicit val sendToRouteResultReads: Reads[SendToRouteResult] =
    Json.reads[SendToRouteResult]

  // don't make this implicit so we don't accidentally read the wrong time unit
  val finiteDurationReadsMilliseconds: Reads[FiniteDuration] =
    Reads { js =>
      SerializerUtil.processJsNumberBigInt(_.longValue.millis)(js)
    }

  // don't make this implicit so we don't accidentally read the wrong time unit
  val finiteDurationReadsSeconds: Reads[FiniteDuration] = Reads { js =>
    SerializerUtil.processJsNumberBigInt(_.longValue.seconds)(js)
  }

  val instantReadsMilliseconds: Reads[Instant] =
    Reads { js =>
      SerializerUtil.processJsNumberBigInt(x =>
        Instant.ofEpochMilli(x.longValue))(js)
    }

  val instantReadsSeconds: Reads[Instant] = Reads { js =>
    SerializerUtil.processJsNumberBigInt(x =>
      Instant.ofEpochSecond(x.longValue))(js)
  }

  implicit val paymentTypeReads: Reads[PaymentType] = Reads { jsValue =>
    SerializerUtil.processJsString(PaymentType.fromString)(jsValue)
  }

  implicit val paymentReceivedReads: Reads[IncomingPaymentStatus.Received] =
    Reads { js =>
      for {
        amount <- (js \ "amount").validate[MilliSatoshis]
        receivedAt <- (js \ "receivedAt" \ "unix")
          .validate[Instant](using instantReadsMilliseconds)
      } yield IncomingPaymentStatus.Received(amount, receivedAt)
    }

  implicit val hopReads: Reads[Hop] =
    Json.reads[Hop]

  implicit val paymentSentReads: Reads[OutgoingPaymentStatus.Succeeded] =
    Reads { js =>
      for {
        preimage <- (js \ "paymentPreimage").validate[PaymentPreimage]
        feesPaid <- (js \ "feesPaid").validate[MilliSatoshis]
        route <- (js \ "route").validate[Seq[Hop]]
        completed <- (js \ "completedAt")
          .validate[RelayTimestamp]
      } yield OutgoingPaymentStatus.Succeeded(
        paymentPreimage = preimage,
        feesPaid = feesPaid,
        route = route,
        completedAt = completed
      )
    }

  implicit val paymentFailureTypeReads: Reads[PaymentFailure.Type] = Reads {
    jsValue =>
      jsValue
        .validate[String]
        .flatMap { s =>
          s.toLowerCase match {
            case "local"  => JsSuccess(PaymentFailure.Local)
            case "remote" => JsSuccess(PaymentFailure.Remote)
            case "unreadableremote" =>
              JsSuccess(PaymentFailure.UnreadableRemote)
            case _ =>
              throw new RuntimeException(s"Unknown payment failure type `$s`")
          }
        }
  }

  implicit val paymentFailureReads: Reads[PaymentFailure] =
    Json.reads[PaymentFailure]

  implicit val relayTimestampReads: Reads[RelayTimestamp] =
    Json.reads[RelayTimestamp]

  implicit val paymentFailedReads: Reads[OutgoingPaymentStatus.Failed] =
    Json.reads[OutgoingPaymentStatus.Failed]

  implicit val outgoingPaymentStatusReads: Reads[OutgoingPaymentStatus] =
    Reads { jsValue =>
      (jsValue \ "type")
        .validate[String]
        .flatMap {
          case "pending" => JsSuccess(OutgoingPaymentStatus.Pending)
          case "sent"    => jsValue.validate[OutgoingPaymentStatus.Succeeded]
          case "failed"  => jsValue.validate[OutgoingPaymentStatus.Failed]
        }
    }

  implicit val incomingPaymentStatusReads: Reads[IncomingPaymentStatus] =
    Reads { jsValue =>
      (jsValue \ "type")
        .validate[String]
        .flatMap {
          case "pending"  => JsSuccess(IncomingPaymentStatus.Pending)
          case "expired"  => JsSuccess(IncomingPaymentStatus.Expired)
          case "received" => jsValue.validate[IncomingPaymentStatus.Received]
        }
    }

  implicit val paymentRequestReads: Reads[PaymentRequest] = Reads { js =>
    for {
      prefix <- (js \ "prefix").validate[LnHumanReadablePart]
      timestamp <- (js \ "timestamp")
        .validate[Instant](using instantReadsSeconds)
      nodeId <- (js \ "nodeId").validate[NodeId]
      serialized <- (js \ "serialized").validate[String]
      description <- (js \ "serialized").validate[String]
      paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
      paymentMetadata <- (js \ "paymentMetadata").validate[String]
      expiry <- (js \ "expiry")
        .validate[FiniteDuration](using finiteDurationReadsSeconds)
      amount <- (js \ "amount").validateOpt[MilliSatoshis]
      minFinalCltvExpiry <- (js \ "minFinalCltvExpiry").validate[Int]
      features <- (js \ "features").validate[Features]
    } yield PaymentRequest(
      prefix,
      timestamp,
      nodeId,
      serialized,
      description,
      paymentHash,
      paymentMetadata,
      expiry,
      minFinalCltvExpiry,
      amount,
      features
    )
  }

  implicit val paymentSucceededReads: Reads[OutgoingPayment] = Reads { js =>
    for {
      id <- (js \ "id").validate[PaymentId]
      parentId <- (js \ "parentId").validate[PaymentId]
      externalId <- (js \ "externalId").validateOpt[String]
      paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
      paymentType <- (js \ "paymentType").validate[PaymentType]
      amount <- (js \ "amount").validate[MilliSatoshis]
      recipientAmount <- (js \ "recipientAmount").validate[MilliSatoshis]
      recipientNodeId <- (js \ "recipientNodeId").validate[NodeId]
      createdAt <- (js \ "createdAt" \ "unix")
        .validate[Instant](using instantReadsMilliseconds)
      paymentRequest <- (js \ "paymentRequest").validateOpt[PaymentRequest]
      status <- (js \ "status").validate[OutgoingPaymentStatus]
    } yield OutgoingPayment(
      id,
      parentId,
      externalId,
      paymentHash,
      paymentType,
      amount,
      recipientAmount,
      recipientNodeId,
      createdAt,
      paymentRequest,
      status
    )
  }

  implicit val receivedPaymentResultReads: Reads[IncomingPayment] = Reads {
    js =>
      for {
        paymentRequest <- (js \ "invoice").validate[PaymentRequest]
        paymentPreimage <- (js \ "paymentPreimage").validate[PaymentPreimage]
        paymentType <- (js \ "paymentType").validate[PaymentType]
        createdAt <- (js \ "createdAt" \ "unix")
          .validate[Instant](using instantReadsMilliseconds)
        status <- (js \ "status").validate[IncomingPaymentStatus]
      } yield IncomingPayment(
        paymentRequest,
        paymentPreimage,
        paymentType,
        createdAt,
        status
      )
  }

  implicit val channelResultReads: Reads[ChannelResult] = Reads { js =>
    for {
      nodeId <- (js \ "nodeId").validate[NodeId]
      channelId <- (js \ "channelId").validate[FundedChannelId]
      state <- (js \ "state").validate[ChannelState]
      feeBaseMsat <- (js \ "data" \ "channelUpdate" \ "feeBaseMsat")
        .validateOpt[MilliSatoshis]
      feeProportional <-
        (js \ "data" \ "channelUpdate" \ "feeProportionalMillionths")
          .validateOpt[FeeProportionalMillionths]
      data <- (js \ "data").validate[JsObject]
    } yield ChannelResult(
      nodeId = nodeId,
      state = state,
      channelId = channelId,
      feeBaseMsat = feeBaseMsat,
      feeProportionalMillionths = feeProportional,
      data = data
    )
  }

  implicit val lnInvoiceReads: Reads[LnInvoice] =
    Reads[LnInvoice] {
      case JsString(invoice) =>
        LnInvoice.fromStringT(invoice) match {
          case Success(paymentRequest) => JsSuccess(paymentRequest)
          case Failure(err) =>
            JsError(s"Invalid refund invoice: ${err.toString}")
        }
      case bad @ (_: JsNumber | _: JsObject | _: JsArray | _: JsBoolean |
          JsNull) =>
        JsError(s"Invalid type on refund invoice: $bad, expected JsString")
    }

  /** An incoming HTLC of a received or relayed payment, as serialized by eclair
    * v0.14+: `{channelId, remoteNodeId, amount, receivedAt}`
    */
  private case class EclairIncomingPart(
      channelId: FundedChannelId,
      amount: MilliSatoshis,
      receivedAt: RelayTimestamp)

  /** An outgoing HTLC of a relayed payment, as serialized by eclair v0.14+:
    * `{channelId, remoteNodeId, amount, settledAt}`
    */
  private case class EclairOutgoingPart(
      channelId: FundedChannelId,
      amount: MilliSatoshis,
      settledAt: RelayTimestamp)

  implicit private val eclairIncomingPartReads: Reads[EclairIncomingPart] =
    Reads { js =>
      for {
        channelId <- (js \ "channelId").validate[FundedChannelId]
        amount <- (js \ "amount").validate[MilliSatoshis]
        receivedAt <- (js \ "receivedAt").validate[RelayTimestamp]
      } yield EclairIncomingPart(channelId, amount, receivedAt)
    }

  implicit private val eclairOutgoingPartReads: Reads[EclairOutgoingPart] =
    Reads { js =>
      for {
        channelId <- (js \ "channelId").validate[FundedChannelId]
        amount <- (js \ "amount").validate[MilliSatoshis]
        settledAt <- (js \ "settledAt").validate[RelayTimestamp]
      } yield EclairOutgoingPart(channelId, amount, settledAt)
    }

  /** eclair serializes timestamps as `{"iso": ..., "unix": <seconds>}` */
  private def eclairTimestamp(js: JsLookupResult): JsResult[Instant] =
    (js \ "unix").validate[Instant](using instantReadsSeconds)

  /** The parts of a relayed payment (eclair v0.14+ `incoming`/`outgoing`
    * lists), flattened to the single from/to channel bitcoin-s models
    */
  private case class EclairRelay(
      amountIn: MilliSatoshis,
      amountOut: MilliSatoshis,
      paymentHash: Sha256Digest,
      fromChannelId: FundedChannelId,
      toChannelId: FundedChannelId,
      receivedAt: RelayTimestamp,
      settledAt: RelayTimestamp)

  private val eclairRelayReads: Reads[EclairRelay] = Reads { js =>
    for {
      paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
      incoming <- (js \ "incoming").validate[Vector[EclairIncomingPart]]
      outgoing <- (js \ "outgoing").validate[Vector[EclairOutgoingPart]]
      relay <-
        if (incoming.isEmpty || outgoing.isEmpty)
          JsError(s"relayed payment must have incoming and outgoing parts")
        else
          JsSuccess(
            EclairRelay(
              amountIn = incoming.map(_.amount).reduce(_ + _),
              amountOut = outgoing.map(_.amount).reduce(_ + _),
              paymentHash = paymentHash,
              fromChannelId = incoming.head.channelId,
              toChannelId = outgoing.head.channelId,
              receivedAt = incoming.map(_.receivedAt).minBy(_.unix),
              settledAt = outgoing.map(_.settledAt).maxBy(_.unix)
            ))
    } yield relay
  }

  implicit val receivedPaymentPartReads: Reads[ReceivedPayment.Part] = Reads {
    js =>
      for {
        amount <- (js \ "amount").validate[MilliSatoshis]
        fromChannelId <- (js \ "channelId").validate[FundedChannelId]
        timestamp <- eclairTimestamp(js \ "receivedAt")
      } yield ReceivedPayment.Part(amount, fromChannelId, timestamp)
  }

  implicit val receivedPaymentReads: Reads[ReceivedPayment] =
    Json.reads[ReceivedPayment]

  // eclair v0.14+ payment part: {id, channelId, nextNodeId, amountWithFees,
  // fees, route, startedAt, settledAt}. `amount` is what the recipient got.
  implicit val sentPaymentPartReads: Reads[SentPayment.Part] = Reads { js =>
    for {
      id <- (js \ "id").validate[PaymentId]
      amountWithFees <- (js \ "amountWithFees").validate[MilliSatoshis]
      fees <- (js \ "fees").validate[MilliSatoshis]
      toChannelId <- (js \ "channelId").validate[FundedChannelId]
      timestamp <- eclairTimestamp(js \ "settledAt")
    } yield SentPayment.Part(id,
                             amountWithFees - fees,
                             fees,
                             toChannelId,
                             timestamp)
  }

  implicit val sentPaymentReads: Reads[SentPayment] = Json.reads[SentPayment]

  implicit val relayedPaymentReads: Reads[RelayedPayment] = Reads { js =>
    js.validate[EclairRelay](using eclairRelayReads).map { r =>
      RelayedPayment(
        r.amountIn,
        r.amountOut,
        r.paymentHash,
        r.fromChannelId,
        r.toChannelId,
        r.receivedAt,
        r.settledAt
      )
    }
  }
  implicit val auditResultReads: Reads[AuditResult] = Json.reads[AuditResult]

  implicit val relayStatsReads: Reads[RelayStats] = Reads { js =>
    for {
      remoteNodeId <- (js \ "remoteNodeId").validate[NodeId]
      incomingPaymentCount <- (js \ "incomingPaymentCount").validate[Int]
      totalAmountIn <- (js \ "totalAmountIn").validate[MilliSatoshis]
      outgoingPaymentCount <- (js \ "outgoingPaymentCount").validate[Int]
      totalAmountOut <- (js \ "totalAmountOut").validate[MilliSatoshis]
      relayFeeEarned <- (js \ "relayFeeEarned").validate[MilliSatoshis]
      onChainTransactionsCount <- (js \ "onChainTransactionsCount")
        .validate[Int]
      onChainFeePaid <- (js \ "onChainFeePaid").validate[Satoshis]
      liquidityFeeEarned <- (js \ "liquidityFeeEarned").validate[Satoshis]
      liquidityFeePaid <- (js \ "liquidityFeePaid").validate[Satoshis]
      // eclair serializes timestamps as {"iso": ..., "unix": <seconds>}
      from <- (js \ "from" \ "unix")
        .validate[Instant](using instantReadsSeconds)
      to <- (js \ "to" \ "unix").validate[Instant](using instantReadsSeconds)
    } yield RelayStats(
      remoteNodeId = remoteNodeId,
      incomingPaymentCount = incomingPaymentCount,
      totalAmountIn = totalAmountIn,
      outgoingPaymentCount = outgoingPaymentCount,
      totalAmountOut = totalAmountOut,
      relayFeeEarned = relayFeeEarned,
      onChainTransactionsCount = onChainTransactionsCount,
      onChainFeePaid = onChainFeePaid,
      liquidityFeeEarned = liquidityFeeEarned,
      liquidityFeePaid = liquidityFeePaid,
      from = from,
      to = to
    )
  }

  implicit val usableBalancesResultReads: Reads[UsableBalancesResult] =
    Json.reads[UsableBalancesResult]

  implicit val paymentRelayedEventReads: Reads[WebSocketEvent.PaymentRelayed] =
    Reads { js =>
      js.validate[EclairRelay](using eclairRelayReads).map { r =>
        WebSocketEvent.PaymentRelayed(
          r.amountIn,
          r.amountOut,
          r.paymentHash,
          r.fromChannelId,
          r.toChannelId,
          Instant.ofEpochSecond(r.settledAt.unix)
        )
      }
    }

  implicit val paymentReceivedEventPartReads
      : Reads[WebSocketEvent.PaymentReceived.Part] = Reads { js =>
    for {
      amount <- (js \ "amount").validate[MilliSatoshis]
      fromChannelId <- (js \ "channelId").validate[FundedChannelId]
      timestamp <- eclairTimestamp(js \ "receivedAt")
    } yield WebSocketEvent.PaymentReceived.Part(
      amount,
      fromChannelId,
      timestamp
    )
  }

  implicit val paymentReceivedEventReads
      : Reads[WebSocketEvent.PaymentReceived] = Reads { js =>
    for {
      paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
      parts <- (js \ "parts")
        .validate[Vector[WebSocketEvent.PaymentReceived.Part]]
    } yield WebSocketEvent.PaymentReceived(paymentHash, parts)
  }

  implicit val paymentFailedEventReads: Reads[WebSocketEvent.PaymentFailed] =
    Reads { js =>
      for {
        id <- (js \ "id").validate[PaymentId]
        paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
        failures <- (js \ "failures").validate[Vector[JsObject]]
        timestamp <- eclairTimestamp(js \ "settledAt")
      } yield WebSocketEvent.PaymentFailed(
        id,
        paymentHash,
        failures.map(_.toString()),
        timestamp
      )
    }

  implicit val paymentSentEventPartReads
      : Reads[WebSocketEvent.PaymentSent.Part] = Reads { js =>
    for {
      id <- (js \ "id").validate[PaymentId]
      amountWithFees <- (js \ "amountWithFees").validate[MilliSatoshis]
      fees <- (js \ "fees").validate[MilliSatoshis]
      toChannelId <- (js \ "channelId").validate[FundedChannelId]
      timestamp <- eclairTimestamp(js \ "settledAt")
    } yield WebSocketEvent.PaymentSent.Part(
      id,
      amountWithFees - fees,
      fees,
      toChannelId,
      timestamp
    )
  }

  implicit val paymentSentEventReads: Reads[WebSocketEvent.PaymentSent] =
    Reads { js =>
      for {
        id <- (js \ "id").validate[PaymentId]
        paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
        paymentPreimage <- (js \ "paymentPreimage").validate[PaymentPreimage]
        parts <- (js \ "parts")
          .validate[Vector[WebSocketEvent.PaymentSent.Part]]
      } yield WebSocketEvent.PaymentSent(
        id,
        paymentHash,
        paymentPreimage,
        parts
      )
    }

  implicit val paymentSettlingOnchainEventReads
      : Reads[WebSocketEvent.PaymentSettlingOnchain] = Reads { js =>
    for {
      amount <- (js \ "amount").validate[MilliSatoshis]
      paymentHash <- (js \ "paymentHash").validate[Sha256Digest]
      timestamp <- (js \ "timestamp" \ "unix")
        .validate[Instant](using instantReadsMilliseconds)
    } yield WebSocketEvent.PaymentSettlingOnchain(
      amount,
      paymentHash,
      timestamp
    )
  }

  implicit val channelStateChangeReads: Reads[ChannelStateChange] = {
    Json.reads[ChannelStateChange]
  }

  implicit val channelCreatedReads: Reads[ChannelCreated] = {
    Json.reads[ChannelCreated]
  }

  implicit val channelClosedReads: Reads[ChannelClosed] = {
    Json.reads[ChannelClosed]
  }

  implicit val channelFundingCreatedReads: Reads[ChannelFundingCreated] = {
    Json.reads[ChannelFundingCreated]
  }

  implicit val channelConfirmedReads: Reads[ChannelConfirmed] = {
    Json.reads[ChannelConfirmed]
  }

  implicit val channelReadyReads: Reads[ChannelReady] = {
    Json.reads[ChannelReady]
  }

  implicit val webSocketEventReads: Reads[WebSocketEvent] =
    Reads { js =>
      (js \ "type")
        .validate[String]
        .flatMap {
          case "payment-relayed"  => js.validate[WebSocketEvent.PaymentRelayed]
          case "payment-received" => js.validate[WebSocketEvent.PaymentReceived]
          case "payment-failed" =>
            js.validate[WebSocketEvent.PaymentFailed]
          case "payment-sent" =>
            js.validate[WebSocketEvent.PaymentSent]
          case "payment-settling-onchain" =>
            js.validate[WebSocketEvent.PaymentSettlingOnchain]
          case "channel-state-changed" =>
            js.validate[WebSocketEvent.ChannelStateChange]
          case "channel-created" =>
            js.validate[WebSocketEvent.ChannelCreated]
          case "channel-funding-created" =>
            js.validate[WebSocketEvent.ChannelFundingCreated]
          case "channel-confirmed" =>
            js.validate[WebSocketEvent.ChannelConfirmed]
          case "channel-ready" =>
            js.validate[WebSocketEvent.ChannelReady]
          case "channel-closed" =>
            js.validate[WebSocketEvent.ChannelClosed]
        }
    }

  implicit val onChainBalanceReads: Reads[OnChainBalance] =
    Json.reads[OnChainBalance]

  implicit val walletTransactionReads: Reads[WalletTransaction] =
    Json.reads[WalletTransaction]

  def jsToSatoshis(js: Value): Satoshis =
    js match {
      case str: Str =>
        Satoshis(BigInt(str.value))
      case num: Num =>
        Satoshis(num.value.toLong)
      case _: Value =>
        throw Value.InvalidData(js, "Expected value in Satoshis")
    }

  implicit val outputStatusReads: Reads[OutputStatus] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(OutputStatus.fromStringOpt)(jsValue)
    }
  }

  implicit val connectionDirectionReads: Reads[ConnectionDirection] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(ConnectionDirection.fromStringOpt)(
        jsValue
      )
    }
  }

  implicit val localOrRemoteReads: Reads[LocalOrRemote] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(LocalOrRemote.fromStringOpt)(jsValue)
    }
  }

  implicit val invoiceStatusReads: Reads[InvoiceStatus] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(InvoiceStatus.fromStringOpt)(jsValue)
    }
  }

  implicit val closedChannelTypeReads: Reads[ClosedChannelType] = {
    Reads { jsValue =>
      SerializerUtil.processJsStringOpt(ClosedChannelType.fromStringOpt)(
        jsValue
      )
    }
  }

  implicit val routeReads: Reads[Route] = {
    Reads { js =>
      for {
        amount <- (js \ "amount").validate[MilliSatoshis]
        nodeIds <- (js \ "nodeIds").validateOpt[Vector[NodeId]]
        shortChannelIds <- (js \ "shortChannelIds")
          .validateOpt[Vector[ShortChannelId]]
      } yield {
        if (shortChannelIds.nonEmpty) {
          ChannelRoute(amount, shortChannelIds.get)
        } else {
          NodeRoute(amount, nodeIds.getOrElse(Vector.empty))
        }
      }
    }

  }

  implicit val findRouteResultReads: Reads[Vector[Route]] = {
    Reads { js =>
      (js \ "routes").validate[JsArray].map(_.value.toVector.map(_.as[Route]))
    }
  }

  implicit val createWalletDescriptorReads
      : Reads[CreateWalletDescriptorResult] = {
    Json.reads[CreateWalletDescriptorResult]
  }

  implicit val toLocalOutputReads: Reads[ToLocalOutput] =
    Json.reads[ToLocalOutput]
  implicit val publishClosingTxReads: Reads[PublishedClosingTx] =
    Json.reads[PublishedClosingTx]

}
