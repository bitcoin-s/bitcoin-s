package org.bitcoins.testkit.fixtures
import com.typesafe.config.ConfigFactory
import org.apache.pekko.grpc.GrpcClientSettings
import org.apache.pekko.grpc.scaladsl.PekkoGrpcClient
import org.bitcoins.core.api.chain.ChainApi
import org.bitcoins.core.config.{BitcoinNetwork, RegTest}
import org.bitcoins.dlc.node.DLCNode
import org.bitcoins.node.Node
import org.bitcoins.server.{
  BitcoinSAppConfig,
  DLCWalletLoaderApi,
  DLCWalletNeutrinoBackendLoader,
  LastLoadedWalletStore,
  WalletSessionCallbacks
}
import org.bitcoins.server.grpc.{
  ChainRoutesClient,
  CommonRoutesClient,
  CoreRoutesClient,
  DLCRoutesClient,
  DLCWalletRoutesClient,
  GrpcAuth,
  NodeRoutesClient,
  GrpcClientTls,
  ServerGrpc,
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
import org.bitcoins.wallet.WalletHolder
import org.scalatest.FutureOutcome

import scala.concurrent.Future

trait ServerGrpcFixture extends NodeTestWithCachedBitcoindNewest {

  /** The password the fixture's gRPC server requires, which its clients send */
  protected val grpcPassword: String = "topsecret"
  lazy val network: BitcoinNetwork = RegTest
  case class GrpcClientServerFixture[T <: PekkoGrpcClient](
      client: T,
      server: ServerGrpc,
      chainApi: ChainApi,
      nodeApi: Node,
      walletApi: DLCWallet,
      dlcNode: DLCNode,
      appConfig: BitcoinSAppConfig,
      walletLoader: DLCWalletLoaderApi)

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
     DLCWalletLoaderApi)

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
       walletLoader) <-
        serverPackageF
      _ <- server.start()
    } yield {
      val clientSettings = GrpcClientTls
        .TrustCert(appConfig.grpcTlsCertPath)
        .configure(GrpcClientSettings.connectToServiceAt(host, server.getPort))
        .withCallCredentials(GrpcAuth.basicCallCredentials(grpcPassword))
      val client: T = build(clientSettings)
      GrpcClientServerFixture(client,
                              server,
                              chainApi,
                              nodeApi,
                              walletApi,
                              dlcNode,
                              appConfig,
                              walletLoader)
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
      // the wallet loader gets its own config, with its own datadir and seed
      // folder. Loading a wallet stops the loader's startup wallet configs, so
      // sharing the fixture's config would stop the wallet backing the fixture.
      loaderConf = getFreshConfig
      walletLoader = DLCWalletNeutrinoBackendLoader(
        walletHolder = WalletHolder.empty,
        chainQueryApi = chainApi,
        nodeApi = neutrinoNode.node,
        sessionCallbacks = WalletSessionCallbacks.empty,
        // record loaded wallet names in the fixture's own, already started,
        // node database
        lastLoadedWalletStore = LastLoadedWalletStore.nodeDb(appConfig.nodeConf)
      )(using loaderConf, system)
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
        walletLoaderApiF = Future.successful(walletLoader)
      )
      bitcoind <- cachedBitcoindWithFundsF
      _ <- NodeTestUtil.awaitAllSync(neutrinoNode.node, bitcoind)
    } yield (server,
             chainApi,
             neutrinoNode.node,
             walletApi,
             dlcNode,
             appConfig,
             walletLoader)
  }

  def withCommonRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val config = getFreshConfig
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        config)
    val build: () => Future[GrpcClientServerFixture[CommonRoutesClient]] =
      () => {
        buildClient(host, CommonRoutesClient.apply, serverPackageF)
      }

    makeDependentFixture[GrpcClientServerFixture[CommonRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withCoreRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[CoreRoutesClient]] =
      () => buildClient(host, CoreRoutesClient.apply, serverPackageF)
    makeDependentFixture[GrpcClientServerFixture[CoreRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withDLCWalletRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[DLCWalletRoutesClient]] =
      () => buildClient(host, DLCWalletRoutesClient.apply, serverPackageF)
    makeDependentFixture[GrpcClientServerFixture[DLCWalletRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withChainRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[ChainRoutesClient]] =
      () => buildClient(host, ChainRoutesClient.apply, serverPackageF)
    makeDependentFixture[GrpcClientServerFixture[ChainRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withNodeRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[NodeRoutesClient]] =
      () => buildClient(host, NodeRoutesClient.apply, serverPackageF)

    makeDependentFixture[GrpcClientServerFixture[NodeRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withDLCRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        getFreshConfig)
    val build: () => Future[GrpcClientServerFixture[DLCRoutesClient]] =
      () => buildClient(host, DLCRoutesClient.apply, serverPackageF)

    makeDependentFixture[GrpcClientServerFixture[DLCRoutesClient]](
      build,
      destroyClientServer)(test)
  }

  def withWalletRoutesClient(test: OneArgAsyncTest): FutureOutcome = {
    val host = "localhost"
    val serverPackageF =
      buildGrpcServer(FileUtil.tmpDir(), host, rpcPassword = grpcPassword)(
        getFreshConfig)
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
      _ <- cs.walletLoader.stop()
      _ <- cs.walletLoader.conf.stop()
    } yield {
      BitcoinSTestAppConfig.deleteAppConfig(cs.walletLoader.conf)
      ()
    }
  }
}
