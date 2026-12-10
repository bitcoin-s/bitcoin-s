package org.bitcoins.server.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.bitcoins.core.util.EnvUtil
import org.bitcoins.server.LoaderWalletGrpcLifecycleApi
import org.bitcoins.testkit.chain.MockChainApi
import org.bitcoins.testkit.dlc.MockDLCNodeApi
import org.bitcoins.testkit.fixtures.ServerGrpcFixture
import org.bitcoins.testkit.node.MockNodeApi
import org.bitcoins.testkit.util.FileUtil
import org.scalatest.FutureOutcome

import java.nio.file.Files
import scala.concurrent.{ExecutionContext, Future}

class CommonGrpcRoutesTest extends ServerGrpcFixture {

  implicit val ec: ExecutionContext = system.dispatcher

  behavior of "CommonGrpcRoutes"

  override type GrpcClient = CommonRoutesClient
  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withCommonRoutesClient(test)
  }

  it must "getversion" in { case clientServer =>
    val client = clientServer.client
    val responseF =
      client.getVersion(GetVersionRequest())
    val expectedVersion = Option(EnvUtil.getVersion)
    responseF.map { response =>
      assert(response.version == expectedVersion)
    }
  }

  it must "zipdatadir" in { case clientServer =>
    val client = clientServer.client
    val fileName = FileUtil.randomDirName
    val dirName = FileUtil.randomDirName
    val dir = FileUtil.tmpDir().toPath
    val target = dir.resolve(dirName).resolve(fileName)

    assert(!Files.exists(target))
    assert(!Files.exists(target.getParent))

    client.zipDataDir(ZipDataDirRequest(path = target.toString)).map { _ =>
      assert(Files.exists(target))
    }
  }

  it must "authenticate with the configured password" in { clientServer =>
    val password = "topsecret"
    val dlcNode = MockDLCNodeApi.fresh()
    val walletApi = clientServer.walletApi
    val server = new ServerGrpc(
      datadir = FileUtil.tmpDir().toPath,
      rpchost = "localhost",
      port = 0,
      rpcPassword = password,
      chainApi = MockChainApi,
      network = network,
      startedTorConfigF = Future.unit,
      nodeApiF = Future.successful(clientServer.nodeApi),
      dlcNodeF = Future.successful(dlcNode),
      walletApiF = Future.successful(walletApi),
      walletLifecycleApiF = Future.successful(
        new LoaderWalletGrpcLifecycleApi(clientServer.walletLoader))
    )

    withAuthClient(server, password) { client =>
      client.getVersion(GetVersionRequest())
    }
      .map { response =>
        assert(response.version == Option(EnvUtil.getVersion))
      }
  }

  it must "reject authentication with an invalid password" in { clientServer =>
    val serverPassword = "topsecret"
    val clientPassword = "wrong-password"
    val dlcNode = MockDLCNodeApi.fresh()
    val walletApi = clientServer.walletApi
    val server = new ServerGrpc(
      datadir = FileUtil.tmpDir().toPath,
      rpchost = "localhost",
      port = 0,
      rpcPassword = serverPassword,
      chainApi = MockChainApi,
      network = network,
      startedTorConfigF = Future.unit,
      nodeApiF = Future.successful(MockNodeApi),
      dlcNodeF = Future.successful(dlcNode),
      walletApiF = Future.successful(walletApi),
      walletLifecycleApiF = Future.successful(
        new LoaderWalletGrpcLifecycleApi(clientServer.walletLoader))
    )

    withAuthClient(server, clientPassword) { client =>
      client.getVersion(GetVersionRequest()).failed
    }
      .map { err =>
        assert(err.isInstanceOf[StatusRuntimeException])
        val grpcErr = err.asInstanceOf[StatusRuntimeException]
        assert(grpcErr.getStatus.getCode == Status.Code.UNAUTHENTICATED)
      }
  }

  /** Starts `server`, which binds port 0, then connects a client to the port it
    * got. Closes the client and stops the server once `f` completes.
    */
  private def withAuthClient[T](server: ServerGrpc, password: String)(
      f: CommonRoutesClient => Future[T]): Future[T] = {
    server.start().flatMap { _ =>
      val clientSettings = org.apache.pekko.grpc.GrpcClientSettings
        .connectToServiceAt("localhost", server.getPort)
        .withTls(false)
        .withCallCredentials(GrpcAuth.basicCallCredentials(password))
      val client = CommonRoutesClient(clientSettings)
      f(client).transformWith { result =>
        client
          .close()
          .flatMap(_ => server.stop())
          .transform(_ => result)
      }
    }
  }
}
