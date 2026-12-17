package org.bitcoins.server.grpc

import io.grpc.{Status, StatusRuntimeException}
import org.apache.pekko.http.scaladsl.HttpsConnectionContext
import org.bitcoins.core.util.EnvUtil
import org.bitcoins.testkit.chain.MockChainApi
import org.bitcoins.testkit.dlc.MockDLCNodeApi
import org.bitcoins.testkit.fixtures.ServerGrpcFixture
import org.bitcoins.testkit.node.MockNodeApi
import org.bitcoins.testkit.util.FileUtil
import org.scalatest.FutureOutcome

import java.nio.file.{Files, Path}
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
    val tls = freshTls()
    val dlcNode = MockDLCNodeApi.fresh()
    val walletApi = clientServer.walletApi
    val server = new ServerGrpc(
      datadir = FileUtil.tmpDir().toPath,
      rpchost = "localhost",
      port = 0,
      rpcPassword = password,
      tlsOpt = Some(tls.context),
      chainApi = MockChainApi,
      network = network,
      startedTorConfigF = Future.unit,
      nodeApiF = Future.successful(clientServer.nodeApi),
      dlcNodeF = Future.successful(dlcNode),
      walletApiF = Future.successful(walletApi),
      walletLoaderApiF = Future.successful(clientServer.walletLoader)
    )

    withClient(server, GrpcClientTls.TrustCert(tls.certPath), password) {
      client =>
        client.getVersion(GetVersionRequest())
    }
      .map { response =>
        assert(response.version == Option(EnvUtil.getVersion))
      }
  }

  it must "reject authentication with an invalid password" in { clientServer =>
    val serverPassword = "topsecret"
    val clientPassword = "wrong-password"
    val tls = freshTls()
    val dlcNode = MockDLCNodeApi.fresh()
    val walletApi = clientServer.walletApi
    val server = new ServerGrpc(
      datadir = FileUtil.tmpDir().toPath,
      rpchost = "localhost",
      port = 0,
      rpcPassword = serverPassword,
      tlsOpt = Some(tls.context),
      chainApi = MockChainApi,
      network = network,
      startedTorConfigF = Future.unit,
      nodeApiF = Future.successful(MockNodeApi),
      dlcNodeF = Future.successful(dlcNode),
      walletApiF = Future.successful(walletApi),
      walletLoaderApiF = Future.successful(clientServer.walletLoader)
    )

    withClient(server, GrpcClientTls.TrustCert(tls.certPath), clientPassword) {
      client =>
        client.getVersion(GetVersionRequest()).failed
    }
      .map { err =>
        assert(err.isInstanceOf[StatusRuntimeException])
        val grpcErr = err.asInstanceOf[StatusRuntimeException]
        assert(grpcErr.getStatus.getCode == Status.Code.UNAUTHENTICATED)
      }
  }

  it must "reject a client that connects without TLS" in { clientServer =>
    val tls = freshTls()
    val server = mockServer(clientServer = clientServer,
                            rpchost = "localhost",
                            tlsOpt = Some(tls.context))
    withClient(server, GrpcClientTls.Plaintext, "topsecret") { client =>
      client.getVersion(GetVersionRequest()).failed
    }.map { err =>
      assert(err.isInstanceOf[StatusRuntimeException])
    }
  }

  it must "reject a server certificate the client doesn't trust" in {
    clientServer =>
      val serverTls = freshTls()
      val otherTls = freshTls()
      val server =
        mockServer(clientServer = clientServer,
                   rpchost = "localhost",
                   tlsOpt = Some(serverTls.context))
      withClient(server,
                 GrpcClientTls.TrustCert(otherTls.certPath),
                 "topsecret") { client =>
        client.getVersion(GetVersionRequest()).failed
      }.map { err =>
        assert(err.isInstanceOf[StatusRuntimeException])
        val grpcErr = err.asInstanceOf[StatusRuntimeException]
        assert(grpcErr.getStatus.getCode == Status.Code.UNAVAILABLE)
      }
  }

  it must "serve without TLS on a loopback address when TLS is off" in {
    clientServer =>
      val server = mockServer(clientServer = clientServer,
                              rpchost = "localhost",
                              tlsOpt = None)
      withClient(server, GrpcClientTls.Plaintext, "topsecret") { client =>
        client.getVersion(GetVersionRequest())
      }.map { response =>
        assert(response.version == Option(EnvUtil.getVersion))
      }
  }

  it must "refuse to serve without TLS on a non-loopback address" in {
    clientServer =>
      assertThrows[IllegalArgumentException] {
        mockServer(clientServer = clientServer,
                   rpchost = "0.0.0.0",
                   tlsOpt = None)
      }
  }

  it must "refuse to start without a password, even on a loopback address" in {
    clientServer =>
      assertThrows[IllegalArgumentException] {
        new ServerGrpc(
          datadir = FileUtil.tmpDir().toPath,
          rpchost = "127.0.0.1",
          port = 0,
          rpcPassword = "",
          tlsOpt = Some(freshTls().context),
          chainApi = MockChainApi,
          network = network,
          startedTorConfigF = Future.unit,
          nodeApiF = Future.successful(MockNodeApi),
          dlcNodeF = Future.successful(MockDLCNodeApi.fresh()),
          walletApiF = Future.successful(clientServer.walletApi),
          walletLoaderApiF = Future.successful(clientServer.walletLoader)
        )
      }
  }

  private case class TestTls(certPath: Path, context: HttpsConnectionContext)

  /** A self-signed certificate and key generated in a fresh temp directory */
  private def freshTls(): TestTls = {
    val dir = FileUtil.tmpDir().toPath
    val certPath = dir.resolve(GrpcTls.defaultCertFileName)
    val context = GrpcTls.loadOrCreateServerContext(
      certPath = certPath,
      keyPath = dir.resolve(GrpcTls.defaultKeyFileName),
      hosts = Vector.empty)
    TestTls(certPath, context)
  }

  private def mockServer(
      clientServer: FixtureParam,
      rpchost: String,
      tlsOpt: Option[HttpsConnectionContext]): ServerGrpc = {
    new ServerGrpc(
      datadir = FileUtil.tmpDir().toPath,
      rpchost = rpchost,
      port = 0,
      rpcPassword = "topsecret",
      tlsOpt = tlsOpt,
      chainApi = MockChainApi,
      network = network,
      startedTorConfigF = Future.unit,
      nodeApiF = Future.successful(MockNodeApi),
      dlcNodeF = Future.successful(MockDLCNodeApi.fresh()),
      walletApiF = Future.successful(clientServer.walletApi),
      walletLoaderApiF = Future.successful(clientServer.walletLoader)
    )
  }

  /** Starts `server`, which binds port 0, then connects a client to the port it
    * got. Closes the client and stops the server once `f` completes.
    */
  private def withClient[T](
      server: ServerGrpc,
      tls: GrpcClientTls,
      password: String)(f: CommonRoutesClient => Future[T]): Future[T] = {
    server.start().flatMap { _ =>
      val clientSettings = tls
        .configure(org.apache.pekko.grpc.GrpcClientSettings
          .connectToServiceAt("localhost", server.getPort))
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
