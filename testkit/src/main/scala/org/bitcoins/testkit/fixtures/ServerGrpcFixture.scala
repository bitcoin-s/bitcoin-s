package org.bitcoins.testkit.fixtures
import com.typesafe.config.ConfigFactory
import org.apache.pekko.grpc.GrpcClientSettings
import org.apache.pekko.grpc.scaladsl.PekkoGrpcClient
import org.bitcoins.core.api.chain.ChainApi
import org.bitcoins.core.config.{BitcoinNetwork, RegTest}
import org.bitcoins.crypto.AesPassword
import org.bitcoins.keymanager.config.KeyManagerAppConfig
import org.bitcoins.dlc.node.DLCNode
import org.bitcoins.node.Node
import org.bitcoins.server.BitcoinSAppConfig
import org.bitcoins.server.grpc.{
  ChainRoutesClient,
  CommonRoutesClient,
  DLCRoutesClient,
  NodeRoutesClient,
  GrpcClientTls,
  ServerGrpc,
  WalletGrpcLifecycleApi,
  WalletRoutesClient
}
import org.bitcoins.testkit.BitcoinSTestAppConfig
import org.bitcoins.testkit.util.FileUtil
import org.bitcoins.testkit.node.{
  NodeTestUtil,
  NodeTestWithCachedBitcoindNewest
}
import org.bitcoins.testkit.wallet.BitcoinSWalletTest
import org.bitcoins.dlc.wallet.DLCWallet
import org.scalatest.FutureOutcome

import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.Future

/** A [[WalletGrpcLifecycleApi]] for tests. Actually swapping wallets would stop
  * the fixture's configs, so [[loadWallet]] only records the request.
  */
class TestWalletGrpcLifecycleApi(baseKmConf: KeyManagerAppConfig)
    extends WalletGrpcLifecycleApi {

  /** Lets a test point "the current wallet" at a different seed file, so it
    * does not mutate the seed of the wallet backing the fixture.
    */
  @volatile var kmConfOverrideOpt: Option[KeyManagerAppConfig] = None

  override def kmConf: KeyManagerAppConfig =
    kmConfOverrideOpt.getOrElse(baseKmConf)

  val loadRequests =
    new ConcurrentLinkedQueue[(Option[String], Option[AesPassword])]()

  override def loadWallet(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword]): Future[Unit] = {
    loadRequests.add((walletNameOpt, aesPasswordOpt))
    Future.unit
  }
}

trait ServerGrpcFixture extends NodeTestWithCachedBitcoindNewest {
  lazy val network: BitcoinNetwork = RegTest
  case class GrpcClientServerFixture[T <: PekkoGrpcClient](
      client: T,
      server: ServerGrpc,
      chainApi: ChainApi,
      nodeApi: Node,
      walletApi: DLCWallet,
      dlcNode: DLCNode,
      appConfig: BitcoinSAppConfig,
      lifecycleApi: TestWalletGrpcLifecycleApi)

  type GrpcClient <: PekkoGrpcClient
  final override type FixtureParam = GrpcClientServerFixture[GrpcClient]

  override protected def getFreshConfig: BitcoinSAppConfig = {
    // use the random fee provider so wallet routes (e.g. estimatefee) don't
    // depend on reaching an external fee API like mempool.space
    val feeProviderConf =
      ConfigFactory.parseString("bitcoin-s.fee-provider.name = random")
    BitcoinSTestAppConfig.getMultiPeerNeutrinoWithEmbeddedDbTestConfig(
      postgresOpt,
      Vector(feeProviderConf)
    )
  }
  private type ServerPackage =
    (ServerGrpc,
     ChainApi,
     Node,
     DLCWallet,
     DLCNode,
     BitcoinSAppConfig,
     TestWalletGrpcLifecycleApi)

  /** The server binds port 0 so the OS picks a free port atomically, so the
    * client can only be built once the server has started and we know which
    * port it got.
    */
  private def buildClient[T <: PekkoGrpcClient](
      host: String,
      build: GrpcClientSettings => T,
      serverPackageF: Future[ServerPackage])
      : Future[GrpcClientServerFixture[T]] = {
    for {
      (server,
       chainApi,
       nodeApi,
       walletApi,
       dlcNode,
       appConfig,
       lifecycleApi) <-
        serverPackageF
      _ <- server.start()
    } yield {
      val clientSettings = GrpcClientTls
        .TrustCert(appConfig.grpcTlsCertPath)
        .configure(GrpcClientSettings.connectToServiceAt(host, server.getPort))
      val client: T = build(clientSettings)
      GrpcClientServerFixture(client,
                              server,
                              chainApi,
                              nodeApi,
                              walletApi,
                              dlcNode,
                              appConfig,
                              lifecycleApi)
    }
  }

  private def buildGrpcServer(
      tmpDir: java.io.File,
      host: String,
      rpcPassword: String)(implicit
      appConfig: BitcoinSAppConfig): Future[ServerPackage] = {
    val neutrinoNodeF = cachedBitcoindWithFundsF
      .flatMap(createNeutrinoNodeConnectedToBitcoindCached(_)(appConfig))
    for {
      neutrinoNode <- neutrinoNodeF
      chainApi <- neutrinoNode.node.chainApiFromDb()
      walletApi <- BitcoinSWalletTest.createDLCWallet2Accounts(
        nodeApi = neutrinoNode.node,
        chainQueryApi = chainApi
      )(using appConfig, system)
      // a real DLCNode listening on an OS-assigned port (the test config uses
      // port 0).
      // ServerGrpc.stop() stops it.
      dlcNode = DLCNode(walletApi)(using system, appConfig.dlcNodeConf)
      dlcNodeStartedF = dlcNode.start()
      nodeCallbacks <- BitcoinSWalletTest.createNeutrinoNodeCallbacksForWallet(
        walletApi.walletApi
      )(using system)
      _ = appConfig.nodeConf.addCallbacks(nodeCallbacks)
      // serve over TLS the same way the server does: a self-signed
      // certificate generated in the config's datadir, which clients trust
      tlsOpt = appConfig.grpcTlsOpt
      lifecycleApi = new TestWalletGrpcLifecycleApi(appConfig.walletConf.kmConf)
      server = new ServerGrpc(
        tmpDir.toPath,
        host,
        0,
        rpcPassword = rpcPassword,
        tlsOpt = tlsOpt,
        chainApi = chainApi,
        network = network,
        startedTorConfigF = Future.unit,
        nodeApiF = neutrinoNodeF.map(_.node),
        dlcNodeF = dlcNodeStartedF.map(_ => dlcNode),
        walletApiF = Future.successful(walletApi),
        walletLifecycleApiF = Future.successful(lifecycleApi)
      )
      bitcoind <- cachedBitcoindWithFundsF
      _ <- NodeTestUtil.awaitAllSync(neutrinoNode.node, bitcoind)
    } yield (server,
             chainApi,
             neutrinoNode.node,
             walletApi,
             dlcNode,
             appConfig,
             lifecycleApi)
  }

  def withCommonRoutesClient(
      test: OneArgAsyncTest,
      rpcPassword: String = ""): FutureOutcome = {
    val host = "localhost"
    val config = getFreshConfig
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = rpcPassword)(
        config)
    val build: () => Future[GrpcClientServerFixture[CommonRoutesClient]] =
      () => {
        buildClient(host, CommonRoutesClient.apply, serverPackageF)
      }

    makeDependentFixture[GrpcClientServerFixture[CommonRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withChainRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = "")(getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[ChainRoutesClient]] =
      () => buildClient(host, ChainRoutesClient.apply, serverPackageF)
    makeDependentFixture[GrpcClientServerFixture[ChainRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withNodeRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = "")(getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[NodeRoutesClient]] =
      () => buildClient(host, NodeRoutesClient.apply, serverPackageF)

    makeDependentFixture[GrpcClientServerFixture[NodeRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withDLCRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = "")(getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[DLCRoutesClient]] =
      () => buildClient(host, DLCRoutesClient.apply, serverPackageF)

    makeDependentFixture[GrpcClientServerFixture[DLCRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withWalletRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = "")(getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[WalletRoutesClient]] =
      () => buildClient(host, WalletRoutesClient.apply, serverPackageF)

    makeDependentFixture[GrpcClientServerFixture[WalletRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  private def destroyClientServer[T <: PekkoGrpcClient](
      cs: GrpcClientServerFixture[T]): Future[Unit] = {
    val (client, server) = (cs.client, cs.server)
    val node = cs.nodeApi
    for {
      _ <- client.close()
      _ <- server.stop()
      _ <- BitcoinSWalletTest.destroyDLCWallet(cs.walletApi)
      _ <- tearDownNode(node, cs.appConfig)
      _ <- cs.appConfig.stop()
    } yield ()
  }
}
