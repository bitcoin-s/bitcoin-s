package org.bitcoins.server

import org.apache.pekko.actor.ActorSystem
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.callback.NodeApiCallbacks
import org.bitcoins.core.api.chain.ChainQueryApi
import org.bitcoins.core.api.commons.ArgumentSource
import org.bitcoins.core.api.dlc.wallet.DLCNeutrinoHDWalletApi
import org.bitcoins.core.api.node.NodeApi
import org.bitcoins.core.wallet.rescan.RescanState
import org.bitcoins.crypto.AesPassword
import org.bitcoins.dlc.wallet.DLCAppConfig
import org.bitcoins.keymanager.config.KeyManagerAppConfig
import org.bitcoins.wallet.config.WalletAppConfig

import scala.concurrent.{ExecutionContext, Future}

/** A loaded wallet and the configs it was started with. Created by
  * [[WalletSession.open]]; the session owns its configs and node callbacks, and
  * [[close]] stops them.
  *
  * @param nodeCallbacksOpt
  *   the callbacks that feed blocks, filters and transactions from the node
  *   into this session's wallet, bound to [[wallet]] itself
  * @param rescanOpt
  *   the rescan running against this wallet, if any. We don't persist rescan
  *   state anywhere else.
  */
case class WalletSession(
    wallet: DLCNeutrinoHDWalletApi,
    walletConf: WalletAppConfig,
    dlcConf: DLCAppConfig,
    nodeCallbacksOpt: Option[NodeApiCallbacks[?]],
    rescanOpt: Option[RescanState.RescanStarted])
    extends BitcoinSLogger {
  def kmConf: KeyManagerAppConfig = walletConf.kmConf

  /** Stops the rescan running against this wallet, if any */
  def stopRescan()(implicit ec: ExecutionContext): Future[Unit] = {
    rescanOpt match {
      case Some(state) => state.stop().map(_ => ())
      case None        => Future.unit
    }
  }

  /** Resumes a rescan of this wallet that was interrupted, for example by the
    * server shutting down part way through
    */
  def restartRescanIfNeeded()(implicit
      ec: ExecutionContext): Future[RescanState] = {
    val rescanHandling = wallet.rescanHandling
    for {
      isRescanning <- rescanHandling.isRescanning()
      res <-
        if (isRescanning)
          rescanHandling.rescanNeutrinoWallet(
            startOpt = None,
            endOpt = None,
            addressBatchSize = rescanHandling.discoveryBatchSize(),
            useCreationTime = true,
            force = true
          )
        else Future.successful(RescanState.RescanDone)
    } yield res
  }

  /** Stops the session's node callbacks, then the configs it was opened with.
    *
    * Stopping the callbacks completes their streams and waits until they are
    * drained: every element already queued or running is processed against this
    * wallet before its database is closed. Uninstall the callbacks first
    * (replace them on the node's config) so nothing new is queued.
    *
    * If a callback fails while draining, the failure is logged and the configs
    * are stopped anyway.
    */
  def close()(implicit ec: ExecutionContext): Future[Unit] = {
    val callbacksStoppedF = nodeCallbacksOpt match {
      case Some(callbacks) =>
        Future.delegate(callbacks.stop()).recover { case err =>
          logger.error(
            s"Failed to drain node callbacks for walletName=${walletConf.walletName}, closing its configs anyway",
            err)
        }
      case None => Future.unit
    }
    callbacksStoppedF.flatMap(_ =>
      WalletSession.stopConfigs(walletConf, dlcConf))
  }
}

object WalletSession extends BitcoinSLogger {

  /** Opens the wallet named `walletName`: derives its configs from the base
    * configs, starts them and creates the wallet. If any of that fails the
    * configs are stopped again.
    */
  def open(
      baseWalletConf: WalletAppConfig,
      baseDlcConf: DLCAppConfig,
      walletName: String,
      aesPasswordOpt: Option[AesPassword],
      callbacks: WalletSessionCallbacks,
      chainQueryApi: ChainQueryApi,
      nodeApi: NodeApi)(implicit system: ActorSystem): Future[WalletSession] = {
    import system.dispatcher
    logger.info(s"Opening wallet walletName=$walletName")
    for {
      (walletConfig, dlcConfig) <- configsFor(baseWalletConf = baseWalletConf,
                                              baseDlcConf = baseDlcConf,
                                              walletName = walletName,
                                              aesPasswordOpt = aesPasswordOpt,
                                              callbacks = callbacks)
      dlcWallet <- {
        for {
          _ <- walletConfig.start()
          _ <- dlcConfig.start()
          dlcWallet <- dlcConfig.createDLCWallet(
            nodeApi = nodeApi,
            chainQueryApi = chainQueryApi
          )(using walletConfig)
        } yield dlcWallet
      }.recoverWith { case err =>
        // don't leak the configs (and their callbacks) of a failed open
        stopConfigs(walletConfig, dlcConfig)
          .transformWith(_ => Future.failed(err))
      }
    } yield WalletSession(wallet = dlcWallet,
                          walletConf = dlcWallet.walletConfig,
                          dlcConf = dlcWallet.dlcConfig,
                          nodeCallbacksOpt = None,
                          rescanOpt = None)
  }

  /** The wallet and dlc configs for `walletName`, copied from the base configs,
    * with the session callbacks registered on them
    */
  private def configsFor(
      baseWalletConf: WalletAppConfig,
      baseDlcConf: DLCAppConfig,
      walletName: String,
      aesPasswordOpt: Option[AesPassword],
      callbacks: WalletSessionCallbacks)(implicit
      system: ActorSystem): Future[(WalletAppConfig, DLCAppConfig)] = {
    import system.dispatcher
    val aesPasswordArg = aesPasswordOpt match {
      case None     => ArgumentSource.NoArgument
      case Some(pw) => ArgumentSource.RpcArgument(pw)
    }
    val kmConfig = baseWalletConf.kmConf.copy(
      walletNameOverride = Some(ArgumentSource.RpcArgument(walletName)),
      aesPasswordOverride = Some(aesPasswordArg)
    )

    for {
      // start the key manager first to fail fast if the password is invalid
      _ <- kmConfig.start()
    } yield {
      val walletConfig = baseWalletConf.copy(kmConfOpt = Some(kmConfig))
      val dlcConfig = baseDlcConf.copy(walletConfigOpt = Some(walletConfig))
      require(
        walletConfig.walletName == dlcConfig.walletName,
        s"Wallet name in wallet config and dlc config must match, got walletConfig=${walletConfig.walletName} dlcConfig=${dlcConfig.walletName}"
      )
      // register before the wallet is created, parts of the wallet capture
      // walletConfig.callBacks when they are constructed
      walletConfig.addCallbacks(callbacks.wallet(walletConfig.walletName))
      dlcConfig.addCallbacks(callbacks.dlcWallet(walletConfig.walletName))
      (walletConfig, dlcConfig)
    }
  }

  private def stopConfigs(walletConf: WalletAppConfig, dlcConf: DLCAppConfig)(
      implicit ec: ExecutionContext): Future[Unit] = {
    for {
      _ <- walletConf.stop()
      _ <- dlcConf.stop()
    } yield ()
  }
}
