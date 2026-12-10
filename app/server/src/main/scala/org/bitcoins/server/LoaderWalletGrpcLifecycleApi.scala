package org.bitcoins.server

import org.bitcoins.crypto.AesPassword
import org.bitcoins.keymanager.config.KeyManagerAppConfig
import org.bitcoins.server.grpc.WalletGrpcLifecycleApi

import scala.concurrent.{ExecutionContext, Future}

/** Backs the gRPC wallet lifecycle endpoints with a [[DLCWalletLoaderApi]], the
  * same thing the HTTP `loadwallet` route uses.
  */
class LoaderWalletGrpcLifecycleApi(loader: DLCWalletLoaderApi)(implicit
    ec: ExecutionContext)
    extends WalletGrpcLifecycleApi {

  /** The loaded wallet's key manager config, so key manager routes act on the
    * wallet that was loaded last, not the one the server started with
    */
  override def kmConf: KeyManagerAppConfig = loader.kmConf

  override def loadWallet(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword]): Future[Unit] =
    loader.load(walletNameOpt, aesPasswordOpt).map(_ => ())
}
