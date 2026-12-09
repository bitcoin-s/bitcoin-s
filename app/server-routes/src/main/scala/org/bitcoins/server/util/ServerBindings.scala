package org.bitcoins.server.util

import org.apache.pekko.http.scaladsl.Http
import org.bitcoins.commons.util.BitcoinSLogger
import org.bitcoins.server.grpc.ServerGrpc

import scala.concurrent.duration.DurationInt
import scala.concurrent.{ExecutionContext, Future}

case class ServerBindings(
    httpServer: Http.ServerBinding,
    webSocketServerOpt: Option[Http.ServerBinding],
    serverGrpcOpt: Option[ServerGrpc]
) extends BitcoinSLogger {

  private val terminateTimeout = 5.seconds

  /** The port the http rpc server is listening on. Differs from the configured
    * port when that is 0.
    */
  def rpcPort: Int = httpServer.localAddress.getPort

  /** The port the websocket server is listening on, if it was started */
  def wsPortOpt: Option[Int] = webSocketServerOpt.map(_.localAddress.getPort)

  def stop()(implicit ec: ExecutionContext): Future[Unit] = {
    val stopHttp = httpServer.terminate(terminateTimeout)
    val stopGrpc = serverGrpcOpt match {
      case Some(s) => s.stop()
      case None    => Future.unit
    }
    val stopWsFOpt = webSocketServerOpt.map(_.terminate(terminateTimeout))
    for {
      _ <- stopHttp
      _ <- stopGrpc
      _ <- stopWsFOpt match {
        case Some(doneF) =>
          doneF
        case None =>
          Future.unit
      }
    } yield {
      logger.info(s"ServerBindings stopped")
      ()
    }
  }
}
