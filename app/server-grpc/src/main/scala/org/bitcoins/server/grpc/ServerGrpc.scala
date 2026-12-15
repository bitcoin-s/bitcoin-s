package org.bitcoins.server.grpc

import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.grpc.scaladsl.ServiceHandler
import org.apache.pekko.http.scaladsl.{Http, HttpsConnectionContext}
import org.apache.pekko.http.scaladsl.Http.ServerBinding
import org.apache.pekko.http.scaladsl.model.{
  ContentType,
  HttpEntity,
  HttpRequest,
  HttpResponse
}
import org.apache.pekko.http.scaladsl.model.StatusCodes
import org.apache.pekko.http.scaladsl.model.headers.{
  Authorization,
  BasicHttpCredentials,
  RawHeader
}
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.core.api.chain.ChainApi
import org.bitcoins.core.api.dlc.wallet.DLCNeutrinoHDWalletApi
import org.bitcoins.core.api.wallet.WalletLoaderApi
import org.bitcoins.core.api.dlc.node.DLCNodeApi
import org.bitcoins.core.api.node.NodeApi
import org.bitcoins.core.config.BitcoinNetwork
import org.bitcoins.core.util.{NetworkUtil, StartStopAsync}

import java.net.InetSocketAddress
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.security.MessageDigest
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.Future

/** A gRPC server that exposes the CommonRoutes endpoints.
  *
  * @param datadir
  *   the Bitcoin-S data directory
  * @param rpchost
  *   the host to bind the server on
  * @param port
  *   the port to bind the server on (use 0 for a random available port)
  * @param rpcPassword
  *   the password required for HTTP Basic authentication on gRPC requests
  * @param tlsOpt
  *   the TLS context to serve gRPC over, see [[GrpcTls]]. Serving without TLS
  *   sends the password in the clear, so it is only allowed when `rpchost` is a
  *   loopback address.
  * @param chainApi
  *   the chain API used by chain gRPC routes
  * @param network
  *   the active Bitcoin network for server responses
  * @param startedTorConfigF
  *   a future that completes when Tor startup/configuration is finished
  * @param nodeApiF
  *   a future that yields the node API used by node gRPC routes. The reason
  *   this is a Future is because if bitcoin-s is used with Tor, starting up the
  *   nodeApi can take a while. For now we will block the gRPC server from
  *   starting until the nodeApi is ready, but in the future we may want to
  *   allow the gRPC server to start up and return an error if a request is made
  *   before the nodeApi is ready.
  * @param dlcNodeF
  *   a future that yields the DLC node API used by dlc gRPC routes.
  * @param walletApiF
  *   a future that yields the wallet API used by wallet gRPC routes.
  */
class ServerGrpc(
    datadir: Path,
    rpchost: String,
    port: Int,
    rpcPassword: String,
    tlsOpt: Option[HttpsConnectionContext],
    chainApi: ChainApi,
    network: BitcoinNetwork,
    startedTorConfigF: Future[Unit],
    nodeApiF: Future[NodeApi],
    dlcNodeF: Future[DLCNodeApi],
    walletApiF: Future[DLCNeutrinoHDWalletApi],
    walletLoaderApiF: Future[WalletLoaderApi]
)(implicit system: ActorSystem)
    extends StartStopAsync[Unit]
    with BitcoinSLogger {
  import system.dispatcher

  require(
    tlsOpt.isDefined || NetworkUtil.isLoopbackAddress(rpchost),
    s"gRPC TLS must be enabled when binding to a non-loopback address, the password would otherwise be sent in plaintext (rpchost=$rpchost)"
  )

  if (rpcPassword.isEmpty) {
    if (NetworkUtil.isLoopbackAddress(rpchost)) {
      logger.warn(s"RPC password is not set (rpchost=$rpchost)")
    } else {
      require(
        rpcPassword.nonEmpty,
        s"RPC password must be set (rpchost=$rpchost)"
      )
    }
  }

  /** The port the server is listening on once started, otherwise the configured
    * port. These differ when the configured port is 0.
    */
  def getPort: Int = localAddressOpt.map(_.getPort).getOrElse(port)
  private val commonImpl = new CommonGrpcRoutes(datadir)
  private val coreImpl = new CoreGrpcRoutes(network)
  private val chainImpl =
    new ChainGrpcRoutes(chainApi, network, startedTorConfigF)
  private val nodeImplF = nodeApiF.map(n => new NodeGrpcRoutes(n))
  private val dlcImplF = dlcNodeF.map(n => new DLCGrpcRoutes(n))
  private val walletImplF = for {
    w <- walletApiF
    walletLoader <- walletLoaderApiF
  } yield new WalletGrpcRoutes(w, walletLoader)
  private val dlcWalletImplF = walletApiF.map(w => new DLCWalletGrpcRoutes(w))

  private val handlerF: Future[HttpRequest => Future[HttpResponse]] = {
    for {
      nodeImpl <- nodeImplF
      dlcImpl <- dlcImplF
      walletImpl <- walletImplF
      dlcWalletImpl <- dlcWalletImplF
    } yield {
      ServiceHandler.concatOrNotFound(
        CommonRoutesHandler.partial(commonImpl),
        CoreRoutesHandler.partial(coreImpl),
        ChainRoutesHandler.partial(chainImpl),
        NodeRoutesHandler.partial(nodeImpl),
        DLCRoutesHandler.partial(dlcImpl),
        WalletRoutesHandler.partial(walletImpl),
        DLCWalletRoutesHandler.partial(dlcWalletImpl)
      )
    }
  }

  private val bindingOpt: AtomicReference[Option[ServerBinding]] =
    new AtomicReference(None)

  /** The address the server is listening on, once it has been started. Differs
    * from `port` when `port` is 0.
    */
  def localAddressOpt: Option[InetSocketAddress] =
    bindingOpt.get().map(_.localAddress)

  private val grpcStatusHeader = "grpc-status"
  private val grpcMessageHeader = "grpc-message"
  private val grpcContentType: ContentType =
    ContentType.parse("application/grpc") match {
      case Right(contentType) => contentType
      case Left(error) =>
        throw new IllegalArgumentException(
          s"Could not parse gRPC content type: $error")
    }

  private val unauthenticatedResponse =
    HttpResponse(
      status = StatusCodes.OK,
      entity = HttpEntity(grpcContentType, Array.emptyByteArray),
      headers = List(
        RawHeader(grpcStatusHeader,
                  io.grpc.Status.UNAUTHENTICATED.getCode.value().toString),
        RawHeader(grpcMessageHeader, "Unauthenticated")
      )
    )

  private def isAuthenticated(request: HttpRequest): Boolean = {
    request.header[Authorization] match {
      case Some(Authorization(credentials: BasicHttpCredentials)) =>
        passwordsMatch(credentials.password, rpcPassword)
      case _ => false
    }
  }

  private val authedHandlerF: Future[HttpRequest => Future[HttpResponse]] =
    handlerF.map { handler =>
      if (rpcPassword.isEmpty) {
        logger.warn(
          s"gRPC authentication is disabled because bitcoin-s.server.password is empty (host=$rpchost, port=$port)"
        )
        handler
      } else { request =>
        if (isAuthenticated(request)) {
          handler.apply(request)
        } else {
          Future.successful(unauthenticatedResponse)
        }
      }
    }

  private def passwordsMatch(provided: String, expected: String): Boolean = {
    val providedBytes = provided.getBytes(StandardCharsets.UTF_8)
    val expectedBytes = expected.getBytes(StandardCharsets.UTF_8)
    MessageDigest.isEqual(providedBytes, expectedBytes)
  }

  /** Starts the gRPC server and returns the server binding.
    *
    * The returned [[Future]] completes once the server is bound and ready to
    * accept connections. The caller is responsible for managing the server
    * lifecycle by calling [[Http.ServerBinding.unbind]] when the server is no
    * longer needed.
    *
    * Example usage:
    * {{{
    *   val server = new GrpcServer(datadir, "localhost", 8980)
    *   val bindingF = server.start()
    *   // ... handle requests ...
    *   bindingF.flatMap(_.unbind())
    * }}}
    */
  override def start(): Future[Unit] = {
    authedHandlerF.flatMap { authedHandler =>
      val serverBuilder = Http().newServerAt(rpchost, port)
      val bindingF = tlsOpt
        .map(serverBuilder.enableHttps)
        .getOrElse(serverBuilder)
        .bind(authedHandler)
      bindingF.map { b =>
        bindingOpt.set(Some(b))
        ()
      }
    }
  }

  override def stop(): Future[Unit] = {
    val dlcNodeStopF = dlcNodeF.flatMap(_.stop())
    bindingOpt.get() match {
      case Some(binding) =>
        val bindingStopF = binding
          .unbind()
          .map { _ =>
            bindingOpt.set(None)
          }
        for {
          _ <- dlcNodeStopF
          _ <- bindingStopF
        } yield ()
      case None => dlcNodeStopF
    }
  }
}
