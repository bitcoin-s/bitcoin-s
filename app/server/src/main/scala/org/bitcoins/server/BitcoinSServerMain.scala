package org.bitcoins.server

import org.apache.pekko.{Done, NotUsed}
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.stream.scaladsl.{
  BroadcastHub,
  Keep,
  Sink,
  Source,
  SourceQueueWithComplete
}
import org.bitcoins.commons.util.BackpressureSourceQueue
import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.asyncutil.AsyncUtil.Exponential
import org.bitcoins.chain.ChainCallbacks
import org.bitcoins.chain.blockchain.ChainHandler
import org.bitcoins.chain.config.ChainAppConfig
import org.bitcoins.commons.jsonmodels.bitcoind.GetBlockChainInfoResult
import org.bitcoins.commons.jsonmodels.ws.WsNotification
import org.bitcoins.commons.util.{DatadirParser, ServerArgParser}
import org.bitcoins.core.api.chain.ChainApi
import org.bitcoins.core.api.node.{
  InternalImplementationNodeType,
  NodeApi,
  NodeType
}
import org.bitcoins.core.api.wallet.{NeutrinoHDWalletApi, WalletApi}
import org.bitcoins.core.util.TimeUtil
import org.bitcoins.dlc.node.DLCNode
import org.bitcoins.dlc.node.config.DLCNodeAppConfig
import org.bitcoins.dlc.wallet.*
import org.bitcoins.feeprovider.*
import org.bitcoins.node.Node
import org.bitcoins.node.config.NodeAppConfig
import org.bitcoins.commons.rpc.BitcoindException.InWarmUp
import org.bitcoins.rpc.callback.BitcoindCallbacks
import org.bitcoins.rpc.client.common.BitcoindRpcClient
import org.bitcoins.rpc.config.{BitcoindRpcAppConfig, ZmqConfig}
import org.bitcoins.server.bitcoind.BitcoindSyncState
import org.bitcoins.server.grpc.ServerGrpc
import org.bitcoins.server.routes.{BitcoinSServerRunner, CommonRoutes, Server}
import org.bitcoins.server.util.*
import org.bitcoins.tor.config.TorAppConfig
import org.bitcoins.wallet.WalletHolder
import org.bitcoins.wallet.config.WalletAppConfig

import java.time.Instant
import scala.concurrent.duration.DurationInt
import scala.concurrent.{Await, Future, Promise}

class BitcoinSServerMain(override val serverArgParser: ServerArgParser)(implicit
    override val system: ActorSystem,
    val conf: BitcoinSAppConfig
) extends BitcoinSServerRunner[Unit] {

  implicit lazy val nodeConf: NodeAppConfig = conf.nodeConf
  implicit lazy val chainConf: ChainAppConfig = conf.chainConf
  implicit lazy val dlcNodeConf: DLCNodeAppConfig = conf.dlcNodeConf
  implicit lazy val bitcoindRpcConf: BitcoindRpcAppConfig = conf.bitcoindRpcConf
  implicit lazy val torConf: TorAppConfig = conf.torConf
  lazy val network = conf.walletConf.network

  override def start(): Future[Unit] = {
    logger.info("Starting appServer")
    val startTime = TimeUtil.currentEpochMs
    val startedConfigF = conf.start()

    logger.info(s"Start on network $network")

    startedConfigF.failed.foreach { err =>
      logger.error(
        s"Failed to initialize configuration for BitcoinServerMain",
        err
      )
    }

    for {
      startedConfig <- startedConfigF
      chainApi = ChainHandler.fromDatabase()
      nodeType = nodeConf.nodeType
      // on server startup we assume we are out of sync with the bitcoin network
      // so we set this flag to true.
      _ <- initializeChainState(chainApi, nodeType)
      _ <- {
        nodeType match {
          case _: InternalImplementationNodeType =>
            startBitcoinSBackend(startedConfig.torStartedF)
          case NodeType.BitcoindBackend =>
            startBitcoindBackend(startedConfig.torStartedF)
        }
      }
    } yield {
      logger.info(
        s"Done start BitcoinSServerMain, it took=${TimeUtil.currentEpochMs - startTime}ms"
      )
      ()
    }
  }

  private def initializeChainState(
      chainHandler: ChainHandler,
      nodeType: NodeType
  ): Future[Unit] = {
    val syncF = chainHandler.setSyncing(true)
    val blockCountF = chainHandler.getBlockCount()
    nodeType match {
      case NodeType.NeutrinoNode =>
        blockCountF.flatMap { blockCount =>
          if (blockCount == 0) {
            // means we are starting a fresh node, set IBD to true
            chainHandler
              .setIBD(true)
              .map(_ => ())
          } else {
            Future.unit
          }
        }
      case NodeType.BitcoindBackend =>
        // don't need to do anything as we outsource chain management to bitcoind
        syncF.map(_ => ())
      case NodeType.FullNode =>
        sys.error(
          s"Full not is not implemented, not sure what to do with chainstate"
        )
    }
  }

  override def stop(): Future[Unit] = {
    logger.info(s"Exiting process")
    for {
      _ <- {
        bitcoindSyncStateOpt match {
          case Some(bitcoindSyncState) =>
            bitcoindSyncState.stop()
          case None => Future.unit
        }
      }
      _ <- nodeOpt match {
        case Some(node) => node.stop()
        case None       => Future.unit
      }
      _ <- walletLoaderApiOpt match {
        case Some(l) => l.stop()
        case None    => Future.unit
      }
      _ <- serverBindingsOpt match {
        case Some(bindings) => bindings.stop()
        case None           => Future.unit
      }
      _ <- conf.stop()
      _ = logger.info(s"Stopped ${nodeConf.nodeType.shortName} node")
    } yield {
      resetState()
      // return empty wallet holder
      ()
    }
  }

  private def resetState(): Unit = {
    bitcoindSyncStateOpt = None
    nodeOpt = None
    walletLoaderApiOpt = None
    serverBindingsOpt = None
  }

  /** Start the bitcoin-s wallet server with a neutrino backend
    * @param startedTorConfigF
    *   a future that is completed when tor is fully started
    * @return
    */
  def startBitcoinSBackend(
      startedTorConfigF: Future[Unit]
  ): Future[Unit] = {
    logger.info(s"startBitcoinSBackend()")
    val start = System.currentTimeMillis()

    val chainApi = ChainHandler.fromDatabase()
    val creationTime: Instant = conf.walletConf.creationTime

    // get a node that isn't started
    val nodeF = nodeConf.createNode(
      peers = nodeConf.peers,
      walletCreationTimeOpt = Some(creationTime)
    )(chainConf, system)

    val tuple = buildWsSource

    val wsQueue: SourceQueueWithComplete[WsNotification[?]] = tuple._1
    val wsSource: Source[WsNotification[?], NotUsed] = tuple._2

    // get our wallet
    val walletHolder = WalletHolder.empty
    val neutrinoWalletLoaderF = {
      for {
        node <- nodeF
      } yield {
        val l = DLCWalletNeutrinoBackendLoader(
          walletHolder,
          chainApi,
          nodeApi = node,
          sessionCallbacks = buildWalletSessionCallbacks(wsQueue),
          lastLoadedWalletStore = lastLoadedWalletStore
        )
        walletLoaderApiOpt = Some(l)
        l
      }
    }

    val torCallbacks = WebsocketUtil.buildTorCallbacks(wsQueue)
    torConf.addCallbacks(torCallbacks)

    val isTorStartedF = if (torConf.torProvided) {
      // if tor is provided we need to execute the tor started callback immediately
      torConf.callBacks.executeOnTorStarted()
    } else {
      Future.unit
    }
    val startedNodeF = {
      // can't start connecting to peers until tor is done starting
      for {
        _ <- startedTorConfigF
        _ <- isTorStartedF
        node <- nodeF
        started <- node.start()
      } yield started
    }

    val configuredWalletF = for {
      walletNameOpt <- getLastLoadedWalletName()
      neutrinoWalletLoader <- neutrinoWalletLoaderF
      _ <- startedNodeF
      walletWithConfigs <- neutrinoWalletLoader.load(
        walletNameOpt = walletNameOpt,
        aesPasswordOpt = conf.walletConf.aesPasswordOpt
      )
    } yield {
      walletWithConfigs
    }

    val callbacksF: Future[Unit] = for {
      _ <- configuredWalletF
    } yield buildNeutrinoCallbacks(wsQueue, chainApi)

    val dlcNodeF = for {
      (wallet, _, _) <- configuredWalletF
      node = dlcNodeConf.createDLCNode(wallet)
    } yield node

    val startedDLCNodeF = {
      for {
        dlcNode <- dlcNodeF
        _ <- dlcNode.start()
      } yield dlcNode
    }

    // start our http server now that we are synced
    val startedF = for {
      _ <- configuredWalletF
      _ <- startHttpServer(
        nodeApiF = startedNodeF,
        chainApi = chainApi,
        walletLoaderF = neutrinoWalletLoaderF,
        dlcNodeF = startedDLCNodeF,
        torConfStarted = startedTorConfigF,
        serverCmdLineArgs = serverArgParser,
        wsSource = wsSource
      )
      _ = {
        logger.info(
          s"Starting ${nodeConf.nodeType.shortName} node sync, it took=${System
              .currentTimeMillis() - start}ms"
        )
      }
      // make sure callbacks are registered before we start sync
      _ <- callbacksF
      node <- startedNodeF
      _ <- startedTorConfigF
    } yield {
      nodeOpt = Some(node)
      logger.info(
        s"Done starting Main! It took ${System.currentTimeMillis() - start}ms"
      )
      ()
    }

    for {
      _ <- startedF
      _ <- configuredWalletF.map(_._1)
    } yield ()
  }

  /** Websocket callbacks for each wallet the loader loads */
  private def buildWalletSessionCallbacks(
      wsQueue: SourceQueueWithComplete[WsNotification[?]]
  ): WalletSessionCallbacks = {
    WalletSessionCallbacks(
      wallet = WebsocketUtil.buildWalletCallbacks(wsQueue, _),
      dlcWallet = _ => WebsocketUtil.buildDLCWalletCallbacks(wsQueue)
    )
  }

  private def buildNeutrinoCallbacks(
      wsQueue: SourceQueueWithComplete[WsNotification[?]],
      chainApi: ChainApi
  ): Unit = {
    val chainCallbacks = WebsocketUtil.buildChainCallbacks(wsQueue, chainApi)
    chainConf.addCallbacks(chainCallbacks)

    val torCallbacks = WebsocketUtil.buildTorCallbacks(wsQueue)
    torConf.addCallbacks(torCallbacks)

    val dlcNodeCallbacks = WebsocketUtil.buildDLCNodeCallbacks(wsQueue)
    dlcNodeConf.addCallbacks(dlcNodeCallbacks)

    ()
  }

  /** Returns blockchain info, in case of [[InWarmUp]] exception it retries.
    */
  private def getBlockChainInfo(
      client: BitcoindRpcClient
  ): Future[GetBlockChainInfoResult] = {
    val promise = Promise[GetBlockChainInfoResult]()
    val interval = 1.second
    val maxTries = 12
    for {
      _ <- AsyncUtil.retryUntilSatisfiedF(
        conditionF = { () =>
          val infoF = client.getBlockChainInfo
          val res = infoF.map(promise.success).map(_ => true)
          res.recover { case _: InWarmUp =>
            logger.info(s"Bitcoind still in warmup, trying again in $interval")
            false

          }
        },
        // retry for approximately 2 hours
        mode = Exponential,
        interval = interval,
        maxTries = maxTries
      )
      info <- promise.future
    } yield {
      logger.info(s"Retrieved blockchainInfo=$info")
      info
    }
  }

  /** The wallet loader that is being used for our wallet. */
  private var walletLoaderApiOpt: Option[DLCWalletLoaderApi] = None

  private var bitcoindSyncStateOpt: Option[BitcoindSyncState] = None

  private var nodeOpt: Option[Node] = None

  /** Start the bitcoin-s wallet server with a bitcoind backend
    * @param startedTorConfigF
    *   a future that is completed when tor is fully started
    * @return
    */
  private def startBitcoindBackend(
      startedTorConfigF: Future[Unit]
  ): Future[WalletHolder] = {
    logger.info(s"startBitcoindBackend()")
    val bitcoindF = for {
      client <- bitcoindRpcConf.clientF
      _ <- client.start()
    } yield {
      logger.info("Started bitcoind")
      client
    }
    val tuple = buildWsSource
    val wsQueue: SourceQueueWithComplete[WsNotification[?]] = tuple._1
    val wsSource: Source[WsNotification[?], NotUsed] = tuple._2
    val torCallbacks = WebsocketUtil.buildTorCallbacks(wsQueue)
    val _ = torConf.addCallbacks(torCallbacks)
    val isTorStartedF = if (torConf.torProvided) {
      // if tor is provided we need to emit a tor started event immediately
      torConf.callBacks.executeOnTorStarted()
    } else {
      Future.unit
    }
    val walletNameF = for {
      lastLoadedWallet <- getLastLoadedWalletName()
      walletName = lastLoadedWallet.getOrElse(
        WalletAppConfig.DEFAULT_WALLET_NAME
      )
    } yield walletName

    val walletHolder = WalletHolder.empty
    val chainCallbacksF = for {
      bitcoind <- bitcoindF
    } yield {
      WebsocketUtil.buildChainCallbacks(wsQueue, bitcoind)
    }

    val feeProviderF = bitcoindF.map { bitcoind =>
      FeeProviderFactory.getFeeProviderOrElse(
        bitcoind,
        feeProviderNameStrOpt = conf.walletConf.feeProviderNameOpt,
        feeProviderTargetOpt = conf.walletConf.feeProviderTargetOpt,
        proxyParamsOpt = torConf.socks5ProxyParams,
        network = network
      )
    }

    val loadWalletApiF = {
      for {
        bitcoind <- bitcoindF
        feeProvider <- feeProviderF
      } yield {
        val l = DLCWalletBitcoindBackendLoader(
          walletHolder = walletHolder,
          bitcoind = bitcoind,
          nodeApi = bitcoind,
          feeProvider = feeProvider,
          sessionCallbacks = buildWalletSessionCallbacks(wsQueue),
          lastLoadedWalletStore = lastLoadedWalletStore
        )

        walletLoaderApiOpt = Some(l)
        l
      }
    }

    val walletF: Future[(WalletHolder, WalletAppConfig, DLCAppConfig)] = {
      for {
        _ <- isTorStartedF
        loadWalletApi <- loadWalletApiF
        walletName <- walletNameF
        result <- loadWalletApi.load(
          Some(walletName),
          conf.walletConf.aesPasswordOpt
        )
      } yield result
    }

    val dlcNodeF = {
      for {
        (wallet, _, _) <- walletF
        dlcNode = dlcNodeConf.createDLCNode(wallet)
        _ <- dlcNode.start()
      } yield dlcNode
    }

    val bitcoindSyncStateF: Future[BitcoindSyncState] = {
      for {
        bitcoind <- bitcoindF
        blockchainInfo <- getBlockChainInfo(bitcoind)
        _ <- bitcoind.setSyncing(blockchainInfo.initialblockdownload)
        bitcoindNetwork = blockchainInfo.chain
        _ = require(
          bitcoindNetwork == network,
          s"bitcoind ($bitcoindNetwork) on different network than wallet ($network)"
        )
        _ <- startHttpServer(
          nodeApiF = Future.successful(bitcoind),
          chainApi = bitcoind,
          walletLoaderF = loadWalletApiF,
          dlcNodeF = dlcNodeF,
          torConfStarted = startedTorConfigF,
          serverCmdLineArgs = serverArgParser,
          wsSource = wsSource
        )
        chainCallbacks <- chainCallbacksF
        (wallet, _, _) <- walletF

        bitcoindSyncState <- syncWalletWithBitcoindAndStartPolling(
          bitcoind,
          wallet,
          bitcoind.bitcoindRpcAppConfig.callBacks,
          Some(chainCallbacks)
        )
        _ = {
          bitcoindSyncStateOpt = Some(bitcoindSyncState)
        }
        dlcNodeCallbacks = WebsocketUtil.buildDLCNodeCallbacks(wsQueue)
        _ = dlcNodeConf.addCallbacks(dlcNodeCallbacks)
        _ <- startedTorConfigF
      } yield {
        logger.info(s"Done starting Main!")
        bitcoindSyncState
      }
    }

    // don't return the Future that represents the full syncing of the wallet with bitcoind
    for {
      _ <- bitcoindSyncStateF // drop nested Future here
      walletHolder <- walletF.map(_._1)
    } yield walletHolder
  }

  private var serverBindingsOpt: Option[ServerBindings] = None

  private def serverBindings: ServerBindings = {
    serverBindingsOpt.getOrElse(
      sys.error(s"BitcoinSServerMain has not been started"))
  }

  /** The port the rpc server is listening on. Differs from
    * [[BitcoinSAppConfig.rpcPort]] when that is configured as 0.
    */
  def rpcPort: Int = serverBindings.rpcPort

  /** The port the websocket server is listening on. Differs from
    * [[BitcoinSAppConfig.wsPort]] when that is configured as 0.
    */
  def wsPort: Int = {
    serverBindings.wsPortOpt.getOrElse(
      sys.error(s"Websocket server is not running"))
  }

  /** The gRPC server listens on the port after the rpc port. When the rpc port
    * is 0 (let the OS choose) the gRPC port is chosen by the OS as well.
    */
  private def grpcPortFor(rpcport: Int): Int = {
    if (rpcport == 0) 0 else rpcport + 1
  }

  private def startHttpServer(
      nodeApiF: Future[NodeApi],
      chainApi: ChainApi,
      walletLoaderF: Future[DLCWalletLoaderApi],
      dlcNodeF: Future[DLCNode],
      torConfStarted: Future[Unit],
      serverCmdLineArgs: ServerArgParser,
      wsSource: Source[WsNotification[?], NotUsed]
  )(implicit system: ActorSystem, conf: BitcoinSAppConfig): Future[Server] = {
    implicit val nodeConf: NodeAppConfig = conf.nodeConf

    val walletRoutesF = {
      walletLoaderF.map { w =>
        WalletRoutes(w)
      }
    }
    val nodeRoutesF = nodeApiF.map(NodeRoutes(_))
    val chainRoutes =
      ChainRoutes(chainApi, nodeConf.network, torConfStarted)
    val coreRoutes = CoreRoutes()
    val dlcRoutesF = dlcNodeF.map(DLCRoutes(_))
    val commonRoutes = CommonRoutes(conf.baseDatadir)

    val handlers =
      Seq(
        Future.successful(commonRoutes),
        Future.successful(coreRoutes),
        Future.successful(chainRoutes),
        // dependent on tor, slow start up
        walletRoutesF,
        nodeRoutesF,
        dlcRoutesF
      )

    val rpcBindConfOpt = serverCmdLineArgs.rpcBindOpt match {
      case Some(rpcbind) => Some(rpcbind)
      case None          => conf.rpcBindOpt
    }

    val wsBindConfOpt = serverCmdLineArgs.wsBindOpt match {
      case Some(wsbind) => Some(wsbind)
      case None         => conf.wsBindOpt
    }

    val wsPort = serverCmdLineArgs.wsPortOpt match {
      case Some(wsPort) => wsPort
      case None         => conf.wsPort
    }

    val wsServerConfig =
      WsServerConfig(wsBindConfOpt.getOrElse("localhost"), wsPort = wsPort)

    val server = {
      serverCmdLineArgs.rpcPortOpt match {
        case Some(rpcport) =>
          val serverGrpcOpt =
            Some(
              new ServerGrpc(
                datadir = conf.baseDatadir,
                rpchost = rpcBindConfOpt.getOrElse("localhost"),
                port = grpcPortFor(rpcport),
                rpcPassword = conf.rpcPassword,
                chainApi = chainApi,
                network = nodeConf.network,
                startedTorConfigF = torConfStarted,
                nodeApiF = nodeApiF,
                dlcNodeF = dlcNodeF,
                walletApiF = walletLoaderF.map(_.walletHolder),
                walletLifecycleApiF =
                  walletLoaderF.map(new LoaderWalletGrpcLifecycleApi(_))
              ))
          Server(
            conf = nodeConf,
            handlersF = handlers,
            rpcbindOpt = rpcBindConfOpt,
            rpcport = rpcport,
            rpcPassword = conf.rpcPassword,
            wsConfigOpt = Some(wsServerConfig),
            wsSource = wsSource,
            serverGrpcOpt = serverGrpcOpt
          )
        case None =>
          val serverGrpcOpt =
            Some(
              new ServerGrpc(
                datadir = conf.baseDatadir,
                rpchost = rpcBindConfOpt.getOrElse("localhost"),
                port = grpcPortFor(conf.rpcPort),
                rpcPassword = conf.rpcPassword,
                chainApi = chainApi,
                network = nodeConf.network,
                startedTorConfigF = torConfStarted,
                nodeApiF = nodeApiF,
                dlcNodeF = dlcNodeF,
                walletApiF = walletLoaderF.map(_.walletHolder),
                walletLifecycleApiF =
                  walletLoaderF.map(new LoaderWalletGrpcLifecycleApi(_))
              ))
          Server(
            conf = nodeConf,
            handlersF = handlers,
            rpcbindOpt = rpcBindConfOpt,
            rpcport = conf.rpcPort,
            rpcPassword = conf.rpcPassword,
            wsConfigOpt = Some(wsServerConfig),
            wsSource = wsSource,
            serverGrpcOpt = serverGrpcOpt
          )
      }
    }
    val bindingF = server.start()

    bindingF.map { bindings =>
      serverBindingsOpt = Some(bindings)
      server
    }
  }

  /** Syncs the bitcoin-s wallet against bitcoind and then starts rpc polling if
    * zmq isn't enabled, otherwise it starts zmq polling.
    *
    * The key thing this helper method does is it logs errors based on the
    * future returned by this method. This is needed because we don't want to
    * block the rest of the application from starting if we have to do a ton of
    * syncing. However, we don't want to swallow exceptions thrown by this
    * method.
    * @return
    *   the [[Cancellable]] representing the schedule job that polls the
    *   mempool. You can call .cancel() to stop this
    */
  private def syncWalletWithBitcoindAndStartPolling(
      bitcoind: BitcoindRpcClient,
      wallet: NeutrinoHDWalletApi,
      bitcoindCallbacks: BitcoindCallbacks,
      chainCallbacksOpt: Option[ChainCallbacks]
  ): Future[BitcoindSyncState] = {
    val f = for {
      _ <- handlePotentialBitcoindLostBlock(bitcoind, wallet)
      syncF = BitcoindRpcBackendUtil.syncWalletToBitcoind(
        bitcoind,
        wallet,
        chainCallbacksOpt
      )(using system)
      _ = syncF.map(_ => wallet.utxoHandling.updateUtxoPendingStates())

      // don't start polling until initial sync is done
      pollingCancellable <- syncF.flatMap { _ =>
        if (bitcoindRpcConf.zmqConfig == ZmqConfig.empty) {
          val blockingPollingCancellable = BitcoindRpcBackendUtil
            .startBitcoindBlockPolling(wallet, bitcoind, chainCallbacksOpt)(
              bitcoindCallbacks.executeOnBlockReceivedCallbacks(_))
          val mempoolCancellable = BitcoindRpcBackendUtil
            .startBitcoindMempoolPolling(wallet, bitcoind) { tx =>
              bitcoindCallbacks
                .executeOnTxReceivedCallbacks(tx)
            }
          val combinedCancellable =
            BitcoindPollingCancellable(
              blockingPollingCancellable,
              mempoolCancellable
            )

          Future.successful(combinedCancellable)
        } else {
          Future {
            BitcoindRpcBackendUtil.startZMQWalletCallbacks(
              wallet,
              bitcoindRpcConf.zmqConfig
            )
            BitcoindPollingCancellabe.none
          }
        }
      }

    } yield BitcoindSyncState(syncF, pollingCancellable)

    f.failed.foreach(err =>
      logger.error(s"Error syncing bitcoin-s wallet with bitcoind", err))
    f
  }

  /** Surprisingly on some OSes like umbrel bitcoind can lose blocks during the
    * shutdown process This means next time we boot up, our wallet will have
    * more blocks than bitcoind! Eventually bitcoind will synchrnoize with the
    * network. This waits until bitcoind is synced
    */
  private def handlePotentialBitcoindLostBlock(
      bitcoind: BitcoindRpcClient,
      wallet: WalletApi
  ): Future[Unit] = {
    AsyncUtil.retryUntilSatisfiedF(
      conditionF = { () =>
        for {
          bitcoindHeight <- bitcoind.getBlockCount()
          walletStateOpt <- wallet.getSyncDescriptorOpt()
        } yield walletStateOpt.forall(bitcoindHeight >= _.height)
      },
      // retry for approximately 2 hours
      mode = Exponential,
      interval = 1.second,
      maxTries = 12
    )
  }

  /** Builds a websocket queue that you can feed elements to. The Source can be
    * wired up with Directives.handleWebSocketMessages to create a flow that
    * emits websocket messages
    */
  private def buildWsSource: (
      SourceQueueWithComplete[WsNotification[?]],
      Source[WsNotification[?], NotUsed]
  ) = {
    val maxBufferSize: Int = 25

    /** This will queue [[maxBufferSize]] elements in the queue. Once the buffer
      * size is reached, we will drop the newest element (pekko 2.0 no longer
      * supports dropping the head of a source queue)
      */
    val tuple = {
      // from: https://github.com/akka/akka-http/issues/3039#issuecomment-610263181
      // the BroadcastHub.sink is needed to avoid these errors
      // 'Websocket handler failed with Processor actor'
      BackpressureSourceQueue
        .droppingSource[WsNotification[?]](maxBufferSize)
        .toMat(BroadcastHub.sink)(Keep.both)
        .run()
    }

    // need to drain the websocket queue if no one is connected
    val _: Future[Done] = tuple._2.runWith(Sink.ignore)

    tuple
  }

  private lazy val lastLoadedWalletStore: LastLoadedWalletStore =
    LastLoadedWalletStore.nodeDb(nodeConf)

  private def getLastLoadedWalletName(): Future[Option[String]] =
    lastLoadedWalletStore.get()

}

object BitcoinSServerMain extends BitcoinSAppScalaDaemon {

  override val actorSystemName =
    s"bitcoin-s-server-${System.currentTimeMillis()}"

  /** Directory specific for current network or custom dir */
  override val customFinalDirOpt: Option[String] = None

  val serverCmdLineArgs = ServerArgParser(args.toVector)

  val datadirParser =
    DatadirParser(serverCmdLineArgs, customFinalDirOpt)

  System.setProperty("bitcoins.log.location", datadirParser.networkDir.toString)

  implicit lazy val conf: BitcoinSAppConfig =
    BitcoinSAppConfig(
      datadirParser.datadir,
      Vector(datadirParser.baseConfig, serverCmdLineArgs.toConfig)
    )(using system)

  val m = new BitcoinSServerMain(serverCmdLineArgs)

  m.run()

  sys.addShutdownHook {
    logger.info(
      s"@@@@@@@@@@@@@@@@@@@@@ Shutting down ${getClass.getSimpleName} @@@@@@@@@@@@@@@@@@@@@"
    )
    Await.result(m.stop(), 10.seconds)
    ()
  }
}
