package org.bitcoins.cli.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.bitcoins.cli.Config
import org.bitcoins.commons.util.RpcCookie
import org.bitcoins.core.util.EnvUtil
import org.bitcoins.commons.jsonmodels.{
  BitcoinSServerInfo,
  SerializedPSBT,
  SerializedTransaction
}
import org.bitcoins.commons.serializers.Picklers
import org.bitcoins.core.config.RegTest
import org.bitcoins.core.hd.HDPurpose
import org.bitcoins.core.protocol.{BitcoinAddress, P2SHAddress}
import org.bitcoins.core.protocol.script.{
  MultiSignatureScriptPubKey,
  P2SHScriptPubKey,
  P2WPKHWitnessSPKV0
}
import org.bitcoins.core.protocol.dlc.models.DLCMessage.DLCOffer
import org.bitcoins.core.protocol.tlv.{
  ContractInfoV0TLV,
  DLCAcceptTLV,
  DLCOfferTLV,
  DLCSignTLV,
  LnMessageFactory,
  OracleAnnouncementTLV,
  OracleAnnouncementV0TLV,
  OracleAttestmentV0TLV
}
import org.bitcoins.core.protocol.transaction.Transaction
import org.bitcoins.core.psbt.{PSBT, PSBTRole}
import org.bitcoins.crypto.{DoubleSha256DigestBE, ECPublicKey}
import org.bitcoins.server.grpc.CommonRoutesClient
import org.bitcoins.testkit.dlc.MockDLCNodeApi
import org.bitcoins.testkit.fixtures.ServerGrpcFixture
import org.bitcoins.testkit.util.FileUtil
import org.bitcoins.core.wallet.fee.SatoshisPerVirtualByte
import org.bitcoins.dlc.wallet.DLCWallet
import org.bitcoins.testkit.wallet.{
  BitcoinSWalletTest,
  DLCWalletUtil,
  FundWalletUtil
}
import org.scalatest.{Assertion, FutureOutcome}

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import scala.concurrent.{ExecutionContext, Future}

class ConsoleCliGrpcTest extends ServerGrpcFixture {
  private val rpcPassword = grpcPassword

  implicit val ec: ExecutionContext = system.dispatcher
  override type GrpcClient = CommonRoutesClient
  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withCommonRoutesClient(test)
  }

  behavior of "ConsoleCliGrpc"

  private def exec(
      port: Int,
      tlsCertPath: Path,
      args: String*): Future[String] = {
    ConsoleCliGrpc.exec(
      Vector("--rpcport",
             port.toString,
             "--password",
             rpcPassword,
             "--tlscert",
             tlsCertPath.toString) ++ args
    )
  }

  it must "execute getversion" in { case clientServer =>
    val port = clientServer.server.getPort
    val expected =
      ujson
        .Obj(
          "version" -> Option(EnvUtil.getVersion)
            .map(ujson.Str.apply)
            .getOrElse(ujson.Null)
        )
        .render(2)

    exec(port, clientServer.appConfig.grpcTlsCertPath, "getversion").map {
      response =>
        assert(response == expected)
    }
  }

  it must "read the password from the cookie file when --password isn't given" in {
    case clientServer =>
      val cookie = FileUtil.tmpDir().toPath.resolve(RpcCookie.serverFileName)
      Files.write(
        cookie,
        s"${RpcCookie.user}:$rpcPassword".getBytes(StandardCharsets.UTF_8))
      ConsoleCliGrpc
        .exec(
          Vector(
            "--rpcport",
            clientServer.server.getPort.toString,
            "--rpccookiefile",
            cookie.toString,
            "--tlscert",
            clientServer.appConfig.grpcTlsCertPath.toString,
            "getversion"
          ))
        .map { response =>
          assert(response.contains("version"))
        }
  }

  it must "explain how to authenticate when the cookie is wrong" in {
    case clientServer =>
      val cookie = FileUtil.tmpDir().toPath.resolve(RpcCookie.serverFileName)
      Files.write(cookie,
                  s"${RpcCookie.user}:wrong".getBytes(StandardCharsets.UTF_8))
      ConsoleCliGrpc
        .exec(
          Vector(
            "--rpcport",
            clientServer.server.getPort.toString,
            "--rpccookiefile",
            cookie.toString,
            "--tlscert",
            clientServer.appConfig.grpcTlsCertPath.toString,
            "getversion"
          ))
        .failed
        .map { err =>
          assert(err.getMessage.contains("--password"))
          assert(err.getMessage.contains(cookie.toString))
        }
  }

  it must "execute zipdatadir" in { case clientServer =>
    val port = clientServer.server.getPort
    val fileName = FileUtil.randomDirName
    val dirName = FileUtil.randomDirName
    val dir = FileUtil.tmpDir().toPath
    val target = dir.resolve(dirName).resolve(fileName)

    assert(!Files.exists(target))
    assert(!Files.exists(target.getParent))

    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "zipdatadir",
         target.toString).map { response =>
      assert(response.isEmpty)
      assert(Files.exists(target))
    }
  }

  it must "execute getinfo" in { case clientServer =>
    val port = clientServer.server.getPort
    val chainApi = clientServer.chainApi
    for {
      blockCount <- chainApi.getBlockCount()
      bestBlockHash <- chainApi.getBestBlockHash()
      response <- exec(port, clientServer.appConfig.grpcTlsCertPath, "getinfo")
    } yield {
      val expected = BitcoinSServerInfo(
        network = network,
        blockHeight = blockCount,
        blockHash = bestBlockHash,
        torStarted = true,
        syncing = false,
        isInitialBlockDownload = false
      ).toJson.render(2)
      assert(response == expected)
    }
  }

  it must "execute getblockcount" in { case clientServer =>
    val port = clientServer.server.getPort
    val chainApi = clientServer.chainApi
    for {
      blockCount <- chainApi.getBlockCount()
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "getblockcount")
    } yield {
      assert(response == blockCount.toString)
    }
  }

  it must "execute getfiltercount" in { case clientServer =>
    val port = clientServer.server.getPort
    val chainApi = clientServer.chainApi
    for {
      filterCount <- chainApi.getFilterCount()
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "getfiltercount")
    } yield {
      assert(response == filterCount.toString)
    }
  }

  it must "execute getfilterheadercount" in { case clientServer =>
    val port = clientServer.server.getPort
    val chainApi = clientServer.chainApi
    for {
      filterHeaderCount <- chainApi.getFilterHeaderCount()
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "getfilterheadercount")
    } yield {
      assert(response == filterHeaderCount.toString)
    }
  }

  it must "execute getbestblockhash" in { case clientServer =>
    val port = clientServer.server.getPort
    val chainApi = clientServer.chainApi
    for {
      bestBlockHash <- chainApi.getBestBlockHash()
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "getbestblockhash")
    } yield {
      assert(response == bestBlockHash.hex)
    }
  }

  it must "execute getblockheader" in { case clientServer =>
    val port = clientServer.server.getPort
    // Use an unknown block hash - should return null
    val unknownHash = DoubleSha256DigestBE.empty.hex

    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "getblockheader",
         unknownHash).map { response =>
      assert(response == "null")
    }
  }

  it must "execute getmediantimepast" in { case clientServer =>
    val port = clientServer.server.getPort
    val chainApi = clientServer.chainApi
    for {
      medianTimePast <- chainApi.getMedianTimePast()
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "getmediantimepast")
    } yield {
      assert(response == medianTimePast.toString)
    }
  }

  it must "execute getconnectioncount" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getconnectioncount")
      .map { response =>
        assert(response.toInt >= 0)
      }
  }

  it must "execute isempty" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "isempty").map {
      response =>
        assert(response == "true")
    }
  }

  it must "execute getbalance" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getbalance").map {
      response =>
        assert(response == "0")
    }
  }

  it must "execute getconfirmedbalance" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getconfirmedbalance")
      .map { response =>
        assert(response == "0")
      }
  }

  it must "execute getunconfirmedbalance" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getunconfirmedbalance")
      .map { response =>
        assert(response == "0")
      }
  }

  it must "execute getbalances" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getbalances").map {
      response =>
        val json = ujson.read(response)
        assert(json("confirmed").num == 0)
        assert(json("unconfirmed").num == 0)
        assert(json("reserved").num == 0)
        assert(json("total").num == 0)
    }
  }

  it must "execute getutxos" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getutxos").map {
      response =>
        assert(response == "[]")
    }
  }

  it must "execute getreservedutxos" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getreservedutxos").map {
      response =>
        assert(response == "[]")
    }
  }

  it must "execute getaddresses" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getaddresses").map {
      response =>
        assert(response == "[]")
    }
  }

  it must "execute getspentaddresses" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getspentaddresses")
      .map { response =>
        assert(response == "[]")
      }
  }

  it must "execute getfundedaddresses" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getfundedaddresses")
      .map { response =>
        assert(response == "[]")
      }
  }

  it must "execute getunusedaddresses" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getunusedaddresses")
      .map { response =>
        assert(response == "[]")
      }
  }

  it must "execute getaccounts" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getaccounts").map {
      response =>
        val accounts = ujson.read(response).arr
        assert(accounts.nonEmpty)
    }
  }

  it must "execute getaddresslabels" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getaddresslabels").map {
      response =>
        assert(response == "[]")
    }
  }

  it must "execute getdlchostaddress" in { case clientServer =>
    val port = clientServer.server.getPort
    for {
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "getdlchostaddress")
      expected <- clientServer.dlcNode.getHostAddress
    } yield assert(response == expected.toString)
  }

  it must "execute offers-list" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "incoming-offers-list")
      .map { response =>
        assert(response == "[]")
      }
  }

  it must "execute addoffer" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "addoffer",
         MockDLCNodeApi.offerLnMessageHex,
         "note",
         "peer-1")
      .map { response =>
        assert(response.nonEmpty)
      }
  }

  it must "execute removeoffer" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "removeoffer",
         org.bitcoins.crypto.Sha256Digest.empty.hex).map { response =>
      assert(response == org.bitcoins.crypto.Sha256Digest.empty.hex)
    }
  }

  it must "execute contact-add and contacts-list" in { case clientServer =>
    val port = clientServer.server.getPort
    for {
      addResponse <- exec(port,
                          clientServer.appConfig.grpcTlsCertPath,
                          "contact-add",
                          "alice",
                          "localhost:2862",
                          "memo")
      listResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "contacts-list")
    } yield {
      assert(addResponse == "ok")
      val contacts = ujson.read(listResponse).arr
      assert(contacts.nonEmpty)
      assert(contacts.head.obj("alias").str == "alice")
    }
  }

  it must "execute dlc-contact-add" in { case clientServer =>
    val port = clientServer.server.getPort
    val dlcDb = DLCWalletUtil.sampleDLCDb
    val dlcId = dlcDb.dlcId.hex
    for {
      dlcAddress <- clientServer.dlcNode.getHostAddress
      peerAddress = s"localhost:${dlcAddress.getPort}"
      _ <- clientServer.walletApi.dlcDAO.create(dlcDb)
      _ <- exec(port,
                clientServer.appConfig.grpcTlsCertPath,
                "contact-add",
                "bob",
                peerAddress,
                "memo")
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "dlc-contact-add",
                       dlcId,
                       peerAddress)
    } yield {
      val json = ujson.read(response)
      assert(json.obj("dlcId").str == dlcId)
      assert(json.obj("contactId").str == peerAddress)
    }
  }

  it must "execute offer-send" in { case clientServer =>
    val port = clientServer.server.getPort
    val tempContractId = DLCWalletUtil.sampleDLCOffer.tempContractId.hex
    for {
      dlcAddress <- clientServer.dlcNode.getHostAddress
      peerAddress = s"localhost:${dlcAddress.getPort}"
      response <- exec(port,
                       clientServer.appConfig.grpcTlsCertPath,
                       "offer-send",
                       MockDLCNodeApi.offerLnMessageHex,
                       peerAddress,
                       "message")
    } yield assert(response == tempContractId)
  }

  it must "execute walletinfo" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "walletinfo").map {
      response =>
        val json = ujson.read(response)
        assert(json.obj.contains("walletName"))
        assert(json.obj.contains("rootXpub"))
        assert(json.obj.contains("xpub"))
        assert(json.obj.contains("hdAccount"))
        assert(json.obj.contains("height"))
        assert(json.obj.contains("blockHash"))
    }
  }

  it must "execute getnewaddress" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "getnewaddress").map {
      response =>
        assert(response.nonEmpty)
    }
  }

  it must "execute getnewaddress with label" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "getnewaddress",
         "--label",
         "test-label").map { response =>
      assert(response.nonEmpty)
    }
  }

  it must "execute gettransaction for unknown txid" in { case clientServer =>
    val port = clientServer.server.getPort
    val zeroTxId = "0" * 64
    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "gettransaction",
         zeroTxId).map { response =>
      assert(response == "null")
    }
  }

  it must "execute getaddresstags returns empty for fresh address" in {
    case clientServer =>
      val port = clientServer.server.getPort
      for {
        addrResponse <- exec(port,
                             clientServer.appConfig.grpcTlsCertPath,
                             "getnewaddress")
        tagsResponse <- exec(port,
                             clientServer.appConfig.grpcTlsCertPath,
                             "getaddresstags",
                             addrResponse)
      } yield {
        assert(tagsResponse == "[]")
      }
  }

  it must "execute getaddresslabel returns empty for fresh address" in {
    case clientServer =>
      val port = clientServer.server.getPort
      for {
        addrResponse <- exec(port,
                             clientServer.appConfig.grpcTlsCertPath,
                             "getnewaddress")
        labelResponse <- exec(port,
                              clientServer.appConfig.grpcTlsCertPath,
                              "getaddresslabel",
                              addrResponse)
      } yield {
        assert(labelResponse == "[]")
      }
  }

  it must "execute labeladdress then getaddresstags" in { case clientServer =>
    val port = clientServer.server.getPort
    val label = "my-test-label"
    for {
      addrResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getnewaddress")
      labelResult <- exec(port,
                          clientServer.appConfig.grpcTlsCertPath,
                          "labeladdress",
                          addrResponse,
                          label)
      tagsResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getaddresstags",
                           addrResponse)
    } yield {
      assert(labelResult.contains(label))
      val tags = ujson.read(tagsResponse).arr.map(_.str)
      assert(tags.contains(label))
    }
  }

  it must "execute labeladdress then getaddresslabel" in { case clientServer =>
    val port = clientServer.server.getPort
    val label = "label-for-label-test"
    for {
      addrResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getnewaddress")
      _ <- exec(port,
                clientServer.appConfig.grpcTlsCertPath,
                "labeladdress",
                addrResponse,
                label)
      labelResponse <- exec(port,
                            clientServer.appConfig.grpcTlsCertPath,
                            "getaddresslabel",
                            addrResponse)
    } yield {
      val labels = ujson.read(labelResponse).arr.map(_.str)
      assert(labels.contains(label))
    }
  }

  it must "execute dropaddresslabel" in { case clientServer =>
    val port = clientServer.server.getPort
    val label = "drop-me"
    for {
      addrResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getnewaddress")
      _ <- exec(port,
                clientServer.appConfig.grpcTlsCertPath,
                "labeladdress",
                addrResponse,
                label)
      dropResult <- exec(port,
                         clientServer.appConfig.grpcTlsCertPath,
                         "dropaddresslabel",
                         addrResponse,
                         label)
      tagsAfter <- exec(port,
                        clientServer.appConfig.grpcTlsCertPath,
                        "getaddresstags",
                        addrResponse)
    } yield {
      assert(dropResult.contains("dropped"))
      val tags = ujson.read(tagsAfter).arr.map(_.str)
      assert(!tags.contains(label))
    }
  }

  it must "execute dropaddresslabels" in { case clientServer =>
    val port = clientServer.server.getPort
    for {
      addrResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getnewaddress")
      _ <- exec(port,
                clientServer.appConfig.grpcTlsCertPath,
                "labeladdress",
                addrResponse,
                "lbl1")
      _ <- exec(port,
                clientServer.appConfig.grpcTlsCertPath,
                "labeladdress",
                addrResponse,
                "lbl2")
      dropResult <- exec(port,
                         clientServer.appConfig.grpcTlsCertPath,
                         "dropaddresslabels",
                         addrResponse)
      tagsAfter <- exec(port,
                        clientServer.appConfig.grpcTlsCertPath,
                        "getaddresstags",
                        addrResponse)
    } yield {
      assert(dropResult.nonEmpty)
      assert(tagsAfter == "[]")
    }
  }

  it must "execute lockunspent unlock with empty wallet" in {
    case clientServer =>
      val port = clientServer.server.getPort
      exec(port,
           clientServer.appConfig.grpcTlsCertPath,
           "lockunspent",
           "true",
           "[]").map { response =>
        assert(response == "false")
      }
  }

  it must "execute getaddressinfo for a known address" in { case clientServer =>
    val port = clientServer.server.getPort
    for {
      addrResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getnewaddress")
      infoResponse <- exec(port,
                           clientServer.appConfig.grpcTlsCertPath,
                           "getaddressinfo",
                           addrResponse)
    } yield {
      val json = ujson.read(infoResponse)
      assert(!json("pubkey").isNull)
      assert(json("pubkey").str.nonEmpty)
    }
  }

  it must "execute getaddressinfo for unknown address returns null pubkey" in {
    case clientServer =>
      val port = clientServer.server.getPort
      val p2wpkh = P2WPKHWitnessSPKV0(ECPublicKey.freshPublicKey)
      val unknownAddr = BitcoinAddress.fromScriptPubKey(p2wpkh, RegTest)
      exec(port,
           clientServer.appConfig.grpcTlsCertPath,
           "getaddressinfo",
           unknownAddr.toString).map { response =>
        val json = ujson.read(response)
        assert(json("pubkey").isNull)
        assert(json("hdPath").isNull)
      }
  }

  it must "execute createnewaccount with segwit purpose" in {
    case clientServer =>
      val port = clientServer.server.getPort
      exec(port,
           clientServer.appConfig.grpcTlsCertPath,
           "createnewaccount",
           HDPurpose.SegWit.toString).map { response =>
        // response is a JSON array of xpubs
        val xpubs = ujson.read(response).arr
        assert(xpubs.nonEmpty)
      }
  }

  it must "execute rescan" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port,
         clientServer.appConfig.grpcTlsCertPath,
         "rescan",
         "--ignorecreationtime").map { response =>
      assert(
        response.contains("Rescan started.") || response.contains(
          "Rescan done."))
    }
  }

  it must "execute estimatefee" in { case clientServer =>
    val port = clientServer.server.getPort
    exec(port, clientServer.appConfig.grpcTlsCertPath, "estimatefee").map {
      response =>
        val value = response.toDouble
        assert(value >= -1.0)
    }
  }

  it must "fail authentication when an invalid password is provided" in {
    case clientServer =>
      val port = clientServer.server.getPort
      ConsoleCliGrpc
        .exec(
          Vector(
            "--rpcport",
            port.toString,
            "--password",
            "bad-password",
            "--tlscert",
            clientServer.appConfig.grpcTlsCertPath.toString,
            "getversion"
          ))
        .failed
        .map { err =>
          assert(err.getMessage == "Incorrect RPC password")
          assert(err.getCause.isInstanceOf[StatusRuntimeException])
          val grpcErr = err.getCause.asInstanceOf[StatusRuntimeException]
          assert(grpcErr.getStatus.getCode == Status.Code.UNAUTHENTICATED)
        }
  }

  it must "default to the gRPC port, not the HTTP port" in { _ =>
    assert(ConsoleCliGrpc.grpcPort(Config.empty) == 10000)
    assert(
      ConsoleCliGrpc.grpcPort(
        Config.empty.copy(rpcPortOpt = Some(1234))) == 1234)
  }

  it must "reject --tlscert together with --notls" in { case clientServer =>
    ConsoleCliGrpc
      .exec(
        Vector("--rpcport",
               clientServer.server.getPort.toString,
               "--tlscert",
               clientServer.appConfig.grpcTlsCertPath.toString,
               "--notls",
               "getversion"))
      .failed
      .map(err => assert(err.isInstanceOf[IllegalArgumentException]))
  }

  // An unsigned transaction and the PSBT made from it, from PSBTUnitTest
  private val unsignedTx = Transaction(
    "02000000019dfc6628c26c5899fe1bd3dc338665bfd55d7ada10f6220973df2d386dec12760100000000ffffffff01f03dcd1d000000001600147b3a00bfdc14d27795c2b74901d09da6ef13357900000000"
  )
  private val unsignedPsbt = PSBT.fromUnsignedTx(unsignedTx)

  private def assertInvalidArgument(
      responseF: Future[String]): Future[Assertion] = {
    recoverToExceptionIf[StatusRuntimeException](responseF).map { err =>
      assert(err.getStatus.getCode == Status.Code.INVALID_ARGUMENT)
    }
  }

  it must "execute converttopsbt" in { case clientServer =>
    exec(clientServer.server.getPort,
         clientServer.appConfig.grpcTlsCertPath,
         "converttopsbt",
         unsignedTx.hex).map { response =>
      assert(response == unsignedPsbt.base64)
    }
  }

  it must "execute combinepsbts and joinpsbts" in { case clientServer =>
    val port = clientServer.server.getPort
    val certPath = clientServer.appConfig.grpcTlsCertPath
    val psbts = s"${unsignedPsbt.base64},${unsignedPsbt.hex}"
    for {
      combined <- exec(port, certPath, "combinepsbts", psbts)
      joined <- exec(port, certPath, "joinpsbts", psbts)
    } yield {
      assert(combined == unsignedPsbt.base64)
      assert(joined == unsignedPsbt.base64)
    }
  }

  it must "fail to execute finalizepsbt and extractfrompsbt on an unsigned PSBT" in {
    case clientServer =>
      val port = clientServer.server.getPort
      val certPath = clientServer.appConfig.grpcTlsCertPath
      for {
        _ <- assertInvalidArgument(
          exec(port, certPath, "finalizepsbt", unsignedPsbt.base64))
        result <- assertInvalidArgument(
          exec(port, certPath, "extractfrompsbt", unsignedPsbt.base64))
      } yield result
  }

  it must "execute analyzepsbt" in { case clientServer =>
    exec(clientServer.server.getPort,
         clientServer.appConfig.grpcTlsCertPath,
         "analyzepsbt",
         unsignedPsbt.base64).map { response =>
      val updater = PSBTRole.UpdaterPSBTRole.shortName
      val expected = ujson.Obj(
        "inputs" -> ujson.Arr(
          ujson.Obj("has_utxo" -> false,
                    "is_final" -> false,
                    "next" -> updater)),
        "next" -> updater
      )
      assert(response == expected.render(2))
    }
  }

  it must "execute decodepsbt and decoderawtransaction" in {
    case clientServer =>
      val port = clientServer.server.getPort
      val certPath = clientServer.appConfig.grpcTlsCertPath
      for {
        psbtJson <- exec(port, certPath, "decodepsbt", unsignedPsbt.base64)
        txJson <- exec(port, certPath, "decoderawtransaction", unsignedTx.hex)
      } yield {
        val expectedPsbt =
          ujson.read(SerializedPSBT.decodePSBT(unsignedPsbt).toJson.toString())
        val expectedTx = ujson.read(
          SerializedTransaction
            .decodeRawTransaction(unsignedTx)
            .toJson
            .toString())
        assert(psbtJson == expectedPsbt.render(2))
        assert(txJson == expectedTx.render(2))
      }
  }

  it must "execute the DLC decode commands" in { case clientServer =>
    val port = clientServer.server.getPort
    val certPath = clientServer.appConfig.grpcTlsCertPath
    val offer = DLCWalletUtil.sampleDLCOffer.toTLV
    val contractInfo = ContractInfoV0TLV.dummy
    val announcement: OracleAnnouncementTLV = OracleAnnouncementV0TLV.dummy
    val attestments = OracleAttestmentV0TLV.dummy
    for {
      offerJson <- exec(port, certPath, "decodeoffer", offer.hex)
      contractInfoJson <- exec(port,
                               certPath,
                               "decodecontractinfo",
                               contractInfo.hex)
      announcementJson <- exec(port,
                               certPath,
                               "decodeannouncement",
                               announcement.hex)
      attestmentsJson <- exec(port,
                              certPath,
                              "decodeattestments",
                              attestments.hex)
    } yield {
      assert(
        offerJson == upickle.default
          .writeJs(offer)(using Picklers.offerTLVWriter)
          .render(2))
      assert(
        contractInfoJson == upickle.default
          .writeJs(contractInfo)(using Picklers.contractInfoV0TLVJsonWriter)
          .render(2))
      assert(
        announcementJson == upickle.default
          .writeJs(announcement)(using Picklers.oracleAnnouncementTLVJsonWriter)
          .render(2))
      assert(
        attestmentsJson == upickle.default
          .writeJs(attestments)(using Picklers.oracleAttestmentV0Writer)
          .render(2))
    }
  }

  it must "execute createmultisig" in { case clientServer =>
    val keys = Vector.fill(2)(ECPublicKey.freshPublicKey)
    val spk = MultiSignatureScriptPubKey(2, keys.sortBy(_.hex))
    exec(clientServer.server.getPort,
         clientServer.appConfig.grpcTlsCertPath,
         "createmultisig",
         "2",
         keys.map(_.hex).mkString(","),
         "legacy").map { response =>
      val expected = ujson.Obj(
        "address" -> P2SHAddress(P2SHScriptPubKey(spk), network).toString,
        "redeemScript" -> spk.hex
      )
      assert(response == expected.render(2))
    }
  }

  // DLC commands. The fixture's wallet is one party of each DLC, and a second
  // wallet, made by withCounterparty, is the other.

  private val dlcContractInfo = DLCWalletUtil.sampleContractInfo
  private val dlcFeeRate = SatoshisPerVirtualByte.fromLong(10)
  private val dlcLocktime =
    DLCWalletUtil.dummyTimeouts.contractMaturity.toUInt32
  private val dlcRefundLocktime =
    DLCWalletUtil.dummyTimeouts.contractTimeout.toUInt32

  private def withCounterparty(clientServer: FixtureParam)(
      f: DLCWallet => Future[Assertion]): Future[Assertion] = {
    val wallet = clientServer.walletApi
    val config = getFreshConfig
    for {
      _ <- FundWalletUtil.fundWallet(wallet, wallet.walletConfig)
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
      contractInfo = dlcContractInfo,
      collateral = DLCWalletUtil.half,
      feeRateOpt = Some(dlcFeeRate),
      locktime = dlcLocktime,
      refundLocktime = dlcRefundLocktime,
      peerAddressOpt = None,
      externalPayoutAddressOpt = None,
      externalChangeAddressOpt = None
    )

  private def createDLCOfferArgs: Vector[String] =
    Vector(
      "createdlcoffer",
      dlcContractInfo.toTLV.hex,
      DLCWalletUtil.half.toLong.toString,
      dlcFeeRate.toLong.toString,
      dlcRefundLocktime.toLong.toString,
      "--cetlocktime",
      dlcLocktime.toLong.toString
    )

  private def writeTmpFile(hex: String): Path = {
    val path = FileUtil.tmpDir().toPath.resolve(FileUtil.randomDirName)
    Files.write(path, hex.getBytes)
    path
  }

  it must "execute createdlcoffer, getdlcs, getdlc and canceldlc" in {
    case clientServer =>
      val port = clientServer.server.getPort
      val certPath = clientServer.appConfig.grpcTlsCertPath
      val wallet = clientServer.walletApi
      for {
        _ <- FundWalletUtil.fundWallet(wallet, wallet.walletConfig)
        offerHex <- exec(port, certPath, createDLCOfferArgs*)
        dlcs <- wallet.listDLCs()
        dlcId = dlcs.head.dlcId.hex
        listed <- exec(port, certPath, "getdlcs")
        found <- exec(port, certPath, "getdlc", dlcId)
        cancelled <- exec(port, certPath, "canceldlc", dlcId)
        afterCancel <- exec(port, certPath, "getdlc", dlcId)
      } yield {
        val offer = LnMessageFactory(DLCOfferTLV).fromHex(offerHex).tlv
        assert(offer.contractInfo == dlcContractInfo.toTLV)
        assert(ujson.read(listed).arr.map(_("dlcId").str) == Seq(dlcId))
        assert(ujson.read(found)("state").str == "Offered")
        assert(cancelled == "Success")
        assert(afterCancel == "null")
      }
  }

  it must "execute acceptdlcoffer, adddlcsigs, getdlcfundingtx, broadcastdlcfundingtx and executedlc" in {
    case clientServer =>
      val port = clientServer.server.getPort
      val certPath = clientServer.appConfig.grpcTlsCertPath
      withCounterparty(clientServer) { counterparty =>
        for {
          offer <- counterpartyOffer(counterparty)
          acceptHex <- exec(port,
                            certPath,
                            "acceptdlcoffer",
                            offer.toMessage.hex)
          sign <- counterparty.signDLC(
            LnMessageFactory(DLCAcceptTLV).fromHex(acceptHex).tlv)
          contractId = sign.contractId.toHex
          added <- exec(port, certPath, "adddlcsigs", sign.toMessage.hex)
          fundingTxHex <- exec(port, certPath, "getdlcfundingtx", contractId)
          txid <- exec(port, certPath, "broadcastdlcfundingtx", contractId)
          (_, recipientWinSig) = DLCWalletUtil.getSigs(dlcContractInfo)
          closingTxHex <- exec(port,
                               certPath,
                               "executedlc",
                               contractId,
                               recipientWinSig.hex,
                               "--noBroadcast")
        } yield {
          assert(added == s"Successfully added sigs to DLC $contractId")
          assert(Transaction(fundingTxHex).txIdBE.hex == txid)
          assert(
            Transaction(closingTxHex).inputs.exists(
              _.previousOutput.txIdBE.hex == txid))
        }
      }
  }

  it must "execute acceptdlcofferfromfile and adddlcsigsfromfile" in {
    case clientServer =>
      val port = clientServer.server.getPort
      val certPath = clientServer.appConfig.grpcTlsCertPath
      val acceptPath =
        FileUtil.tmpDir().toPath.resolve(FileUtil.randomDirName)
      withCounterparty(clientServer) { counterparty =>
        for {
          offer <- counterpartyOffer(counterparty)
          offerPath = writeTmpFile(offer.toMessage.hex)
          written <- exec(port,
                          certPath,
                          "acceptdlcofferfromfile",
                          offerPath.toString,
                          acceptPath.toString)
          acceptHex = new String(Files.readAllBytes(acceptPath))
          sign <- counterparty.signDLC(
            LnMessageFactory(DLCAcceptTLV).fromHex(acceptHex).tlv)
          signPath = writeTmpFile(sign.toMessage.hex)
          added <- exec(port, certPath, "adddlcsigsfromfile", signPath.toString)
        } yield {
          assert(written == s"Written to ${acceptPath.toAbsolutePath}")
          assert(
            added == s"Successfully added sigs to DLC ${sign.contractId.toHex}")
        }
      }
  }

  it must "execute adddlcsigsandbroadcast" in { case clientServer =>
    val port = clientServer.server.getPort
    val certPath = clientServer.appConfig.grpcTlsCertPath
    withCounterparty(clientServer) { counterparty =>
      for {
        offer <- counterpartyOffer(counterparty)
        acceptHex <- exec(port, certPath, "acceptdlcoffer", offer.toMessage.hex)
        sign <- counterparty.signDLC(
          LnMessageFactory(DLCAcceptTLV).fromHex(acceptHex).tlv)
        txid <- exec(port,
                     certPath,
                     "adddlcsigsandbroadcast",
                     sign.toMessage.hex)
        fundingTxHex <- exec(port,
                             certPath,
                             "getdlcfundingtx",
                             sign.contractId.toHex)
      } yield assert(Transaction(fundingTxHex).txIdBE.hex == txid)
    }
  }

  it must "execute adddlcsigsandbroadcastfromfile" in { case clientServer =>
    val port = clientServer.server.getPort
    val certPath = clientServer.appConfig.grpcTlsCertPath
    withCounterparty(clientServer) { counterparty =>
      for {
        offer <- counterpartyOffer(counterparty)
        acceptHex <- exec(port, certPath, "acceptdlcoffer", offer.toMessage.hex)
        sign <- counterparty.signDLC(
          LnMessageFactory(DLCAcceptTLV).fromHex(acceptHex).tlv)
        signPath = writeTmpFile(sign.toMessage.hex)
        txid <- exec(port,
                     certPath,
                     "adddlcsigsandbroadcastfromfile",
                     signPath.toString)
        fundingTxHex <- exec(port,
                             certPath,
                             "getdlcfundingtx",
                             sign.contractId.toHex)
      } yield assert(Transaction(fundingTxHex).txIdBE.hex == txid)
    }
  }

  it must "execute signdlc and executedlcrefund" in { case clientServer =>
    val port = clientServer.server.getPort
    val certPath = clientServer.appConfig.grpcTlsCertPath
    withCounterparty(clientServer) { counterparty =>
      for {
        offerHex <- exec(port, certPath, createDLCOfferArgs*)
        accept <- counterparty.acceptDLCOffer(
          LnMessageFactory(DLCOfferTLV).fromHex(offerHex).tlv,
          None,
          None,
          None)
        signHex <- exec(port, certPath, "signdlc", accept.toMessage.hex)
        sign = LnMessageFactory(DLCSignTLV).fromHex(signHex).tlv
        _ <- counterparty.addDLCSigs(sign)
        fundingTx <- counterparty.broadcastDLCFundingTx(sign.contractId)
        refundTxHex <- exec(port,
                            certPath,
                            "executedlcrefund",
                            sign.contractId.toHex,
                            "--noBroadcast")
      } yield {
        assert(
          Transaction(refundTxHex).inputs.exists(
            _.previousOutput.txIdBE == fundingTx.txIdBE))
      }
    }
  }

  it must "execute signdlcfromfile" in { case clientServer =>
    val port = clientServer.server.getPort
    val certPath = clientServer.appConfig.grpcTlsCertPath
    withCounterparty(clientServer) { counterparty =>
      for {
        offerHex <- exec(port, certPath, createDLCOfferArgs*)
        accept <- counterparty.acceptDLCOffer(
          LnMessageFactory(DLCOfferTLV).fromHex(offerHex).tlv,
          None,
          None,
          None)
        acceptPath = writeTmpFile(accept.toMessage.hex)
        signHex <- exec(port, certPath, "signdlcfromfile", acceptPath.toString)
        dlcDb <- counterparty.addDLCSigs(
          LnMessageFactory(DLCSignTLV).fromHex(signHex).tlv)
      } yield assert(dlcDb.contractIdOpt.isDefined)
    }
  }
}
