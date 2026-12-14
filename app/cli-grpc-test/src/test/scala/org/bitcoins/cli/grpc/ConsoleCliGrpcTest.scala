package org.bitcoins.cli.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.bitcoins.cli.Config
import org.bitcoins.core.util.EnvUtil
import org.bitcoins.commons.jsonmodels.BitcoinSServerInfo
import org.bitcoins.crypto.DoubleSha256DigestBE
import org.bitcoins.server.grpc.CommonRoutesClient
import org.bitcoins.testkit.dlc.MockDLCNodeApi
import org.bitcoins.testkit.fixtures.ServerGrpcFixture
import org.bitcoins.testkit.util.FileUtil
import org.bitcoins.testkit.wallet.DLCWalletUtil
import org.scalatest.FutureOutcome

import java.nio.file.Files
import java.nio.file.Path
import scala.concurrent.{ExecutionContext, Future}

class ConsoleCliGrpcTest extends ServerGrpcFixture {
  private val rpcPassword = "topsecret"

  implicit val ec: ExecutionContext = system.dispatcher
  override type GrpcClient = CommonRoutesClient
  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withCommonRoutesClient(test, rpcPassword = rpcPassword)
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
          assert(err.isInstanceOf[StatusRuntimeException])
          val grpcErr = err.asInstanceOf[StatusRuntimeException]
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
}
