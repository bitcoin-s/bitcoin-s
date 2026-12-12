package org.bitcoins.server.grpc

import org.apache.pekko.grpc.GrpcClientSettings

import java.nio.file.Path

/** How a gRPC client connects to the bitcoin-s gRPC server */
sealed trait GrpcClientTls {

  /** `settings` configured to connect this way */
  def configure(settings: GrpcClientSettings): GrpcClientSettings
}

object GrpcClientTls {

  /** Connect over TLS, trusting exactly the certificate at `certPath`: the
    * server's `tls.cert`, self-signed or not
    */
  case class TrustCert(certPath: Path) extends GrpcClientTls {

    override def configure(settings: GrpcClientSettings): GrpcClientSettings =
      settings
        .withTls(true)
        .withTrustManager(GrpcTls.clientTrustManager(certPath))
  }

  /** Connect without TLS, for a server that has it turned off. Only possible
    * when the server is bound to a loopback address.
    */
  case object Plaintext extends GrpcClientTls {

    override def configure(settings: GrpcClientSettings): GrpcClientSettings =
      settings.withTls(false)
  }
}
