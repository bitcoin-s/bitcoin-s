package org.bitcoins.server

import org.apache.pekko.actor.ActorSystem
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.callback.NodeApiCallbacks
import org.bitcoins.core.api.chain.ChainQueryApi
import org.bitcoins.core.api.dlc.wallet.DLCNeutrinoHDWalletApi
import org.bitcoins.core.api.feeprovider.FeeRateApi
import org.bitcoins.core.api.node.NodeApi
import org.bitcoins.core.util.StartStopAsync
import org.bitcoins.core.wallet.rescan.RescanState
import org.bitcoins.crypto.AesPassword
import org.bitcoins.dlc.wallet.DLCAppConfig
import org.bitcoins.dlc.wallet.callback.DLCWalletCallbacks
import org.bitcoins.keymanager.config.KeyManagerAppConfig
import org.bitcoins.rpc.client.common.BitcoindRpcClient
import org.bitcoins.server.util.{CallbackUtil, InFlightWork}
import org.bitcoins.wallet.WalletHolder
import org.bitcoins.wallet.callback.WalletCallbacks
import org.bitcoins.wallet.config.WalletAppConfig

import java.util.concurrent.atomic.{AtomicBoolean, AtomicReference}
import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.util.{Failure, Success}

/** A trait used to help load a different load and discard the current wallet in
  * memory This trait encapsulates the heavy lifting done in the 'loadwallet'
  * RPC command
  */
sealed trait DLCWalletLoaderApi
    extends BitcoinSLogger
    with StartStopAsync[Unit] {

  override def start(): Future[Unit] = Future.unit
  def conf: BitcoinSAppConfig

  implicit protected def system: ActorSystem
  implicit private def ec: ExecutionContext = system.dispatcher

  def walletHolder: WalletHolder

  /** Callbacks registered on the configs of every wallet this loader loads */
  def sessionCallbacks: WalletSessionCallbacks

  /** Where the loaded wallet's name is recorded, so the server loads it again
    * on restart
    */
  def lastLoadedWalletStore: LastLoadedWalletStore

  /** Determine if a wallet has been loaded */
  def isWalletLoaded: Boolean = walletHolder.isInitialized

  def load(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword]
  ): Future[(WalletHolder, WalletAppConfig, DLCAppConfig)]

  /** The wallet that is currently loaded, along with the configs it was started
    * with. This is the single source of truth for "what is loaded": it is only
    * replaced as a whole, and only by [[loadHelper]] or [[stop]].
    */
  private val sessionRef: AtomicReference[Option[WalletSession]] =
    new AtomicReference(None)

  def currentSession: Option[WalletSession] = sessionRef.get()

  /** Makes a wallet that was started outside of this loader the loaded wallet.
    * The loader takes ownership of the configs and stops them on the next load
    * or on [[stop]].
    */
  private[server] def adoptWallet(
      wallet: DLCNeutrinoHDWalletApi,
      walletConf: WalletAppConfig,
      dlcConf: DLCAppConfig): Future[Unit] = serialized {
    sessionRef.set(Some(WalletSession(wallet, walletConf, dlcConf, None)))
    walletHolder.replaceWallet(wallet).map(_ => ())
  }

  /** The wallet config of the loaded wallet, or the startup wallet config if
    * nothing has been loaded yet
    */
  def walletConf: WalletAppConfig =
    currentSession.map(_.walletConf).getOrElse(conf.walletConf)

  /** The key manager config of the loaded wallet, or the startup key manager
    * config if nothing has been loaded yet
    */
  def kmConf: KeyManagerAppConfig = walletConf.kmConf

  /** Tail of the chain of loads/stops, used to run them one at a time */
  private val lifecycleTail: AtomicReference[Future[Any]] =
    new AtomicReference(Future.unit)

  /** Runs `thunk` after every previously submitted load/stop has finished, so
    * concurrent `loadwallet` calls cannot interleave
    */
  private def serialized[A](thunk: => Future[A]): Future[A] = {
    val promise = Promise[A]()
    val prev = lifecycleTail.getAndSet(promise.future)
    prev.transformWith(_ => thunk).onComplete(promise.complete)
    promise.future
  }

  private def updateCurrent(
      f: WalletSession => WalletSession
  ): Option[WalletSession] = {
    sessionRef.updateAndGet(_.map(f))
  }

  /** Clears the rescan state only if `started` is still the rescan of the
    * currently loaded wallet, so a rescan of a previously loaded wallet
    * finishing late cannot clear the state of the current one
    */
  private def clearRescanIfCurrent(started: RescanState.RescanStarted): Unit = {
    updateCurrent { s =>
      if (s.rescanOpt.exists(_ eq started)) s.copy(rescanOpt = None) else s
    }
    ()
  }

  /** Store a rescan state for the wallet that is currently loaded This is
    * needed because we don't save rescan state anywhere else.
    */
  def setRescanState(rescanState: RescanState): Unit = {
    rescanState match {
      case RescanState.RescanAlreadyStarted =>
      // do nothing in this case, we don't need to keep these states around
      // don't overwrite the existing reference to RescanStarted
      case RescanState.RescanDone | RescanState.RescanNotNeeded =>
        // rescan is done, reset state
        clearRescanState()
      case started: RescanState.RescanStarted =>
        val updated = updateCurrent { s =>
          if (s.rescanOpt.isEmpty) s.copy(rescanOpt = Some(started)) else s
        }
        updated match {
          case Some(s) if s.rescanOpt.exists(_ eq started) =>
            // reset state when the rescan is done
            started.entireRescanDoneF.onComplete {
              case Success(_) | Failure(RescanState.RescanTerminatedEarly) =>
                clearRescanIfCurrent(started)
              case Failure(exn) =>
                logger.error(
                  s"Failed to reset rescanState in wallet loader. Resetting rescan state",
                  exn
                )
                clearRescanIfCurrent(started)
            }
          case Some(s) =>
            sys.error(
              s"Cannot run multiple rescans at the same time, got=$started have=${s.rescanOpt}"
            )
          case None =>
            sys.error(s"Cannot set rescan state, no wallet is loaded")
        }
    }
  }

  def isRescanStateEmpty: Boolean =
    currentSession.forall(_.rescanOpt.isEmpty)

  def isRescanStateDefined: Boolean = !isRescanStateEmpty

  def clearRescanState(): Unit = {
    updateCurrent(_.copy(rescanOpt = None))
    ()
  }

  /** Whether [[releaseStartupConfigs]] has run */
  private val startupConfigsReleased: AtomicBoolean = new AtomicBoolean(false)

  /** The startup wallet and dlc configs in [[conf]] are started with the rest
    * of the app config, and the loader builds each session's configs from them.
    * Once the first session is loaded nothing else uses them, so stop them then
    * rather than keep a second connection to the wallet database open.
    */
  private def releaseStartupConfigs(): Future[Unit] = {
    if (startupConfigsReleased.compareAndSet(false, true)) {
      for {
        _ <- conf.walletConf.stop()
        _ <- conf.dlcConf.stop()
      } yield ()
    } else {
      Future.unit
    }
  }

  /** Creates the node callbacks that feed blocks, filters and transactions into
    * the wallet, and installs them on the node's config. They are bound to
    * [[walletHolder]] rather than to a specific wallet, so they are created
    * once and keep working across wallet loads.
    */
  protected def installNodeCallbacks(): Future[NodeApiCallbacks[?]]

  /** Node callbacks running against the loaded wallet, see [[InFlightWork]] */
  protected val inFlightWork: InFlightWork = new InFlightWork

  /** Completed with the installed node callbacks on the first load */
  private val nodeCallbacksP: Promise[NodeApiCallbacks[?]] = Promise()

  /** Only called from inside [[serialized]], so the check-then-complete can't
    * race
    */
  private def ensureNodeCallbacksInstalled(): Future[Unit] = {
    if (!nodeCallbacksP.isCompleted) {
      nodeCallbacksP.completeWith(installNodeCallbacks())
    }
    nodeCallbacksP.future.map(_ => ())
  }

  private def stopNodeCallbacks(): Future[Unit] = {
    nodeCallbacksP.future.value match {
      case Some(Success(callbacks)) => callbacks.stop()
      case Some(Failure(_)) | None  => Future.unit
    }
  }

  override def stop(): Future[Unit] = serialized {
    val sessionOpt = sessionRef.getAndSet(None)
    for {
      _ <- sessionOpt.map(_.stopRescan()).getOrElse(Future.unit)
      _ <- stopNodeCallbacks()
      _ <- sessionOpt.map(_.close()).getOrElse(Future.unit)
    } yield {
      logger.info(s"DLCWalletLoaderApi stopped")
      ()
    }
  }

  protected def loadHelper(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword],
      chainQueryApi: ChainQueryApi,
      nodeApi: NodeApi): Future[(WalletHolder, WalletAppConfig, DLCAppConfig)] =
    serialized {
      logger.info(s"Beginning to load=$walletNameOpt")
      val prevOpt = sessionRef.get()
      for {
        _ <- prevOpt.map(_.stopRescan()).getOrElse(Future.unit)
        session <- WalletSession.open(
          baseWalletConf = conf.walletConf,
          baseDlcConf = conf.dlcConf,
          walletName =
            walletNameOpt.getOrElse(WalletAppConfig.DEFAULT_WALLET_NAME),
          aesPasswordOpt = aesPasswordOpt,
          callbacks = sessionCallbacks,
          chainQueryApi = chainQueryApi,
          nodeApi = nodeApi
        )
        // swap in the new wallet before closing the old configs, so requests
        // and node callbacks never reach a wallet whose database has already
        // been closed
        _ = sessionRef.set(Some(session))
        _ <- walletHolder.replaceWallet(session.wallet)
        _ <- ensureNodeCallbacksInstalled()
        // callbacks that started before the swap may still be using the
        // previous wallet; let them finish before closing its databases
        _ <- inFlightWork.awaitRunning()
        _ <- prevOpt match {
          case Some(prev) => prev.close()
          case None       => releaseStartupConfigs()
        }
        _ <- lastLoadedWalletStore.set(walletNameOpt)
        rescanState <- session.restartRescanIfNeeded()
        _ = setRescanState(rescanState)
      } yield {
        logger.info(s"Done loading=$walletNameOpt")
        (walletHolder, session.walletConf, session.dlcConf)
      }
    }
}

/** Builds the callbacks to register on a loaded wallet's configs, given the
  * wallet's name. A new set is built for every load because each config owns
  * its callbacks and stops them when it is stopped.
  */
case class WalletSessionCallbacks(
    wallet: String => WalletCallbacks,
    dlcWallet: String => DLCWalletCallbacks)

object WalletSessionCallbacks {

  val empty: WalletSessionCallbacks =
    WalletSessionCallbacks(_ => WalletCallbacks.empty,
                           _ => DLCWalletCallbacks.empty)
}

case class DLCWalletNeutrinoBackendLoader(
    walletHolder: WalletHolder,
    chainQueryApi: ChainQueryApi,
    nodeApi: NodeApi,
    sessionCallbacks: WalletSessionCallbacks,
    lastLoadedWalletStore: LastLoadedWalletStore
)(implicit
    override val conf: BitcoinSAppConfig,
    override val system: ActorSystem
) extends DLCWalletLoaderApi {

  override def isWalletLoaded: Boolean = walletHolder.isInitialized

  override def load(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword]
  ): Future[(WalletHolder, WalletAppConfig, DLCAppConfig)] = {
    loadHelper(
      walletNameOpt = walletNameOpt,
      aesPasswordOpt = aesPasswordOpt,
      chainQueryApi = chainQueryApi,
      nodeApi = nodeApi
    )
  }

  override protected def installNodeCallbacks(): Future[NodeApiCallbacks[?]] = {
    import system.dispatcher
    CallbackUtil
      .createNeutrinoNodeCallbacksForWallet(walletHolder, inFlightWork)
      .map { callbacks =>
        conf.nodeConf.replaceCallbacks(callbacks)
        callbacks
      }
  }
}

case class DLCWalletBitcoindBackendLoader(
    walletHolder: WalletHolder,
    bitcoind: BitcoindRpcClient,
    nodeApi: NodeApi,
    feeProvider: FeeRateApi,
    sessionCallbacks: WalletSessionCallbacks,
    lastLoadedWalletStore: LastLoadedWalletStore
)(implicit
    override val conf: BitcoinSAppConfig,
    override val system: ActorSystem
) extends DLCWalletLoaderApi {

  override def load(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword]
  ): Future[(WalletHolder, WalletAppConfig, DLCAppConfig)] = {
    loadHelper(
      walletNameOpt = walletNameOpt,
      aesPasswordOpt = aesPasswordOpt,
      chainQueryApi = bitcoind,
      nodeApi = nodeApi
    )
  }

  override protected def installNodeCallbacks(): Future[NodeApiCallbacks[?]] = {
    import system.dispatcher
    CallbackUtil
      .createBitcoindNodeCallbacksForWallet(walletHolder, inFlightWork)
      .map { callbacks =>
        bitcoind.bitcoindRpcAppConfig.replaceCallbacks(callbacks)
        callbacks
      }
  }
}
