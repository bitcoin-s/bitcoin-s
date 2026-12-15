package org.bitcoins.server.grpc

import org.apache.pekko.grpc.GrpcClientSettings

import java.nio.file.{Files, Path}
import java.security.KeyStore
import java.security.cert.{CertificateFactory, X509Certificate}
import javax.net.ssl.{TrustManager, TrustManagerFactory}
import scala.util.Using

/** How a gRPC client connects to the bitcoin-s gRPC server */
sealed trait GrpcClientTls {

  /** `settings` configured to connect this way */
  def configure(settings: GrpcClientSettings): GrpcClientSettings
}

object GrpcClientTls {

  /** File name of the server's certificate in its data directory */
  val defaultCertFileName: String = "tls.cert"

  /** Connect over TLS, trusting exactly the certificate at `certPath`: the
    * server's `tls.cert`, self-signed or not
    */
  case class TrustCert(certPath: Path) extends GrpcClientTls {

    override def configure(settings: GrpcClientSettings): GrpcClientSettings =
      settings
        .withTls(true)
        .withTrustManager(trustManager(certPath))
  }

  /** Connect without TLS, for a server that has it turned off. Only possible
    * when the server is bound to a loopback address.
    */
  case object Plaintext extends GrpcClientTls {

    override def configure(settings: GrpcClientSettings): GrpcClientSettings =
      settings.withTls(false)
  }

  /** A trust manager that trusts exactly the certificate at `certPath`, for
    * clients connecting to a server using it
    */
  def trustManager(certPath: Path): TrustManager = {
    val keyStore = KeyStore.getInstance(KeyStore.getDefaultType)
    keyStore.load(null, null)
    keyStore.setCertificateEntry("bitcoin-s-grpc", readCertificate(certPath))
    val tmf =
      TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
    tmf.init(keyStore)
    tmf.getTrustManagers.head
  }

  /** Reads a PEM encoded X.509 certificate */
  def readCertificate(path: Path): X509Certificate = {
    Using.resource(Files.newInputStream(path)) { in =>
      CertificateFactory
        .getInstance("X.509")
        .generateCertificate(in)
        .asInstanceOf[X509Certificate]
    }
  }
}
