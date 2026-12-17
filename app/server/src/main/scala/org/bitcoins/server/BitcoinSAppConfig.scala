package org.bitcoins.server

import com.typesafe.config.{Config, ConfigFactory}
import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.http.scaladsl.HttpsConnectionContext
import org.bitcoins.chain.config.ChainAppConfig
import org.bitcoins.commons.config.AppConfig.DEFAULT_BITCOIN_S_CONF_FILE
import org.bitcoins.commons.config.{AppConfig, ConfigOps}
import org.bitcoins.commons.util.{BitcoinSLogger, RpcCookie, ServerArgParser}
import org.bitcoins.core.config.NetworkParameters
import org.bitcoins.core.util.{StartStopAsync, TimeUtil}
import org.bitcoins.dlc.node.config.DLCNodeAppConfig
import org.bitcoins.dlc.wallet.DLCAppConfig
import org.bitcoins.keymanager.config.KeyManagerAppConfig
import org.bitcoins.node.config.NodeAppConfig
import org.bitcoins.rpc.config.BitcoindRpcAppConfig
import org.bitcoins.server.grpc.GrpcTls
import org.bitcoins.server.util.{
  AppConfigMarker,
  StartedBitcoinSAppConfig,
  StoppedBitcoinSAppConfig
}
import org.bitcoins.tor.config.TorAppConfig
import org.bitcoins.wallet.config.WalletAppConfig

import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.TimeUnit
import scala.concurrent.Future
import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.jdk.CollectionConverters._

/** A unified config class for all submodules of Bitcoin-S that accepts
  * configuration. Thanks to implicit definitions in this case class' companion
  * object an instance of this class can be passed in anywhere a wallet, chain
  * or node config is required.
  *
  * @param directory
  *   The data directory of this app configuration
  * @param confs
  *   A sequence of optional configuration overrides
  */
case class BitcoinSAppConfig(
    baseDatadir: Path,
    configOverrides: Vector[Config]
)(implicit system: ActorSystem)
    extends StartStopAsync[AppConfigMarker]
    with BitcoinSLogger {
  import system.dispatcher

  lazy val walletConf: WalletAppConfig =
    WalletAppConfig(baseDatadir, configOverrides)
  lazy val nodeConf: NodeAppConfig = NodeAppConfig(baseDatadir, configOverrides)

  lazy val chainConf: ChainAppConfig =
    ChainAppConfig(baseDatadir, configOverrides)
  lazy val dlcConf: DLCAppConfig = DLCAppConfig(baseDatadir, configOverrides)

  lazy val torConf: TorAppConfig =
    TorAppConfig(baseDatadir, None, configOverrides)

  lazy val dlcNodeConf: DLCNodeAppConfig =
    DLCNodeAppConfig(baseDatadir, configOverrides)

  lazy val kmConf: KeyManagerAppConfig =
    KeyManagerAppConfig(baseDatadir, configOverrides)

  lazy val bitcoindRpcConf: BitcoindRpcAppConfig =
    BitcoindRpcAppConfig(baseDatadir,
                         configOverrides,
                         authCredentinalsOpt = None)

  def copyWithConfig(newConfs: Vector[Config]): BitcoinSAppConfig = {
    val configs = newConfs ++ configOverrides
    BitcoinSAppConfig(baseDatadir, configs)
  }

  lazy val network: NetworkParameters = chainConf.network

  /** Initializes the wallet, node and chain projects */
  override def start(): Future[StartedBitcoinSAppConfig] = {
    val start = TimeUtil.currentEpochMs
    // configurations that don't depend on tor startup
    // start these in parallel as an optimization
    val nonTorConfigs = Vector(kmConf, chainConf, walletConf, dlcConf)

    val torConfig = torConf.start()
    val torDependentConfigs: Vector[AppConfig] =
      Vector(nodeConf, bitcoindRpcConf, dlcNodeConf)

    val startedTorDependentConfigsF = for {
      _ <- torConfig
      _ <- Future.traverse(torDependentConfigs)(_.start())
    } yield ()

    val startedNonTorConfigsF = {
      for {
        _ <- Future.traverse(nonTorConfigs)(_.start())
      } yield ()
    }

    for {
      _ <- startedTorDependentConfigsF
      _ <- startedNonTorConfigsF
    } yield {
      logger.info(
        s"Done starting BitcoinSAppConfig, it took=${TimeUtil.currentEpochMs - start}ms"
      )
      StartedBitcoinSAppConfig(startedTorDependentConfigsF.map(_ => ()))
    }
  }

  override def stop(): Future[StoppedBitcoinSAppConfig.type] = {
    for {
      _ <- nodeConf.stop()
      _ <- dlcNodeConf.stop()
      _ <- dlcConf.stop()
      _ <- walletConf.stop()
      _ <- kmConf.stop()
      _ <- chainConf.stop()
      _ <- bitcoindRpcConf.stop()
      _ <- torConf.stop()
    } yield {
      StoppedBitcoinSAppConfig
    }
  }

  /** The underlying config the result of our fields derive from */
  lazy val config: Config = {
    val finalConfig =
      AppConfig.getBaseConfig(
        baseDatadir = baseDatadir,
        DEFAULT_BITCOIN_S_CONF_FILE,
        configOverrides
      )
    val resolved = finalConfig.resolve()

    resolved.checkValid(ConfigFactory.defaultReference(), "bitcoin-s")

    resolved
  }

  def rpcPort: Int = config.getInt("bitcoin-s.server.rpcport")

  def wsPort: Int = config.getIntOrElse("bitcoin-s.server.wsport", 19999)

  /** How long until we forcefully terminate connections to the server when
    * shutting down the server
    */
  def terminationDeadline: FiniteDuration = {
    val opt = config.getDurationOpt("bitcoin-s.server.termination-deadline")
    opt match {
      case Some(duration) =>
        if (duration.isFinite) {
          new FiniteDuration(duration.toNanos, TimeUnit.NANOSECONDS)
        } else {
          sys.error(
            s"Can only have a finite duration for termination deadline, got=$duration"
          )
        }
      case None => 5.seconds // 5 seconds by default
    }
  }

  def rpcBindOpt: Option[String] = {
    if (config.hasPath("bitcoin-s.server.rpcbind")) {
      Some(config.getString("bitcoin-s.server.rpcbind"))
    } else {
      None
    }
  }

  def wsBindOpt: Option[String] = {
    if (config.hasPath("bitcoin-s.server.wsbind")) {
      Some(config.getString("bitcoin-s.server.wsbind"))
    } else {
      None
    }
  }

  /** The configured RPC password. If it is empty, the server generates one at
    * startup in [[rpcCookiePath]].
    */
  def rpcPassword: String = config.getString("bitcoin-s.server.password")

  /** Where the server writes its generated password when [[rpcPassword]] is
    * empty, see [[RpcCookie]]
    */
  def rpcCookiePath: Path = baseDatadir.resolve(RpcCookie.serverFileName)

  /** The port the gRPC server binds on, 0 to let the OS pick one */
  def grpcPort: Int = config.getInt("bitcoin-s.server.grpc.port")

  /** The address the gRPC server binds on */
  def grpcBind: String = config.getString("bitcoin-s.server.grpc.bind")

  /** Whether the gRPC server is served over TLS */
  def grpcTlsEnabled: Boolean =
    config.getBooleanOrElse("bitcoin-s.server.grpc.tls.enabled", true)

  /** The gRPC server's TLS certificate, generated here if it doesn't exist */
  def grpcTlsCertPath: Path =
    config
      .getStringOrNone("bitcoin-s.server.grpc.tls.cert-file")
      .map(Paths.get(_))
      .getOrElse(baseDatadir.resolve(GrpcTls.defaultCertFileName))

  /** The gRPC server's TLS key, generated here if it doesn't exist */
  def grpcTlsKeyPath: Path =
    config
      .getStringOrNone("bitcoin-s.server.grpc.tls.key-file")
      .map(Paths.get(_))
      .getOrElse(baseDatadir.resolve(GrpcTls.defaultKeyFileName))

  /** The TLS context to serve gRPC over, or None if TLS is disabled. Generates
    * a self-signed certificate at [[grpcTlsCertPath]] on first use, valid for
    * [[grpcBind]] and [[grpcTlsExtraHosts]]; clients trust that file.
    */
  def grpcTlsOpt: Option[HttpsConnectionContext] = {
    if (grpcTlsEnabled) {
      Some(
        GrpcTls.loadOrCreateServerContext(
          certPath = grpcTlsCertPath,
          keyPath = grpcTlsKeyPath,
          hosts = grpcBind +: grpcTlsExtraHosts
        ))
    } else {
      logger.warn(
        s"gRPC TLS is disabled, the gRPC password is sent in plaintext (bind=$grpcBind)")
      None
    }
  }

  /** Extra host names and IPs for a generated gRPC TLS certificate */
  def grpcTlsExtraHosts: Vector[String] = {
    val key = "bitcoin-s.server.grpc.tls.extra-hosts"
    if (config.hasPath(key)) config.getStringList(key).asScala.toVector
    else Vector.empty
  }

  def exists(): Boolean = {
    baseDatadir.resolve("bitcoin-s.conf").toFile.isFile
  }

  def withOverrides(configs: Vector[Config]): BitcoinSAppConfig = {
    BitcoinSAppConfig(baseDatadir, configs ++ configOverrides)
  }
}

/** Implicit conversions that allow a unified configuration to be passed in
  * wherever a specializes one is required
  */
object BitcoinSAppConfig extends BitcoinSLogger {

  def fromConfig(
      config: Config
  )(implicit system: ActorSystem): BitcoinSAppConfig = {
    val configDataDir: Path = Paths.get(config.getString("bitcoin-s.datadir"))
    BitcoinSAppConfig(configDataDir, Vector(config))
  }

  def fromClassPathConfig()(implicit system: ActorSystem): BitcoinSAppConfig = {
    fromConfig(ConfigFactory.load())
  }

  def fromDatadir(datadir: Path, confs: Config*)(implicit
      system: ActorSystem
  ): BitcoinSAppConfig = {
    BitcoinSAppConfig(datadir, confs.toVector)
  }

  def fromDatadirWithServerArgs(
      datadir: Path,
      serverArgsParser: ServerArgParser
  )(implicit system: ActorSystem): BitcoinSAppConfig = {
    fromDatadir(datadir, serverArgsParser.toConfig)
  }

  /** Constructs an app configuration from the default Bitcoin-S data directory
    * and given list of configuration overrides.
    */
  def fromDefaultDatadir(confs: Config*)(implicit
      system: ActorSystem
  ): BitcoinSAppConfig =
    BitcoinSAppConfig(AppConfig.DEFAULT_BITCOIN_S_DATADIR, confs.toVector)

  def fromDefaultDatadirWithBundleConf(
      confs: Vector[Config] = Vector.empty
  )(implicit system: ActorSystem): BitcoinSAppConfig = {
    fromDatadirWithBundleConf(AppConfig.DEFAULT_BITCOIN_S_DATADIR, confs)
  }

  def fromDatadirWithBundleConf(
      datadir: Path,
      confs: Vector[Config] = Vector.empty
  )(implicit system: ActorSystem): BitcoinSAppConfig = {
    val baseConf: BitcoinSAppConfig =
      fromDatadir(datadir, confs*)

    // Grab saved bundle config
    val bundleConfFile =
      toChainConf(baseConf).baseDatadir.resolve("bitcoin-s-bundle.conf")
    val extraConfig = if (Files.isReadable(bundleConfFile)) {
      ConfigFactory.parseFile(bundleConfFile.toFile)
    } else {
      logger.debug("No saved bundle config found")
      ConfigFactory.empty()
    }

    baseConf.copyWithConfig(extraConfig +: confs)
  }

  /** Resolve BitcoinSAppConfig in the following order of precedence
    *   1. Server args 2. bitcoin-s-bundle.conf 3. bitcoin-s.conf 4.
    *      application.conf 5. reference.conf
    */
  def fromDatadirWithBundleConfWithServerArgs(
      datadir: Path,
      serverArgParser: ServerArgParser
  )(implicit system: ActorSystem): BitcoinSAppConfig = {
    fromDatadirWithBundleConf(datadir, Vector(serverArgParser.toConfig))
  }

  /** Creates a BitcoinSAppConfig the the given daemon args to a server */
  def fromDefaultDatadirWithServerArgs(
      serverArgParser: ServerArgParser
  )(implicit system: ActorSystem): BitcoinSAppConfig = {
    val config = serverArgParser.toConfig
    fromConfig(config)
  }

  /** Converts the given config to a wallet config */
  def toWalletConf(conf: BitcoinSAppConfig): WalletAppConfig = {
    conf.walletConf
  }

  /** Converts the given config to a chain config */
  def toChainConf(conf: BitcoinSAppConfig): ChainAppConfig = {
    conf.chainConf
  }

  /** Converts the given config to a node config */
  def toNodeConf(conf: BitcoinSAppConfig): NodeAppConfig = {
    conf.nodeConf
  }

  /** Converts the given config to a bitcoind rpc config */
  def toBitcoindRpcConf(conf: BitcoinSAppConfig): BitcoindRpcAppConfig = {
    conf.bitcoindRpcConf
  }
}
