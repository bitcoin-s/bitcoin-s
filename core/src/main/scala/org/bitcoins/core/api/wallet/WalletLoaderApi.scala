package org.bitcoins.core.api.wallet

import org.bitcoins.crypto.AesPassword

import java.nio.file.Path
import scala.concurrent.Future

/** Loads wallets and locates their seeds.
  *
  * The server's wallet loader implements this. It lives in core so that modules
  * which can't depend on the server, such as the gRPC routes, can still load
  * wallets and act on the loaded wallet's seed.
  */
trait WalletLoaderApi {

  /** The folder that holds the seed of every wallet */
  def seedFolder: Path

  /** The seed of the currently loaded wallet. This changes when a different
    * wallet is loaded, so don't keep it across a [[loadWallet]].
    */
  def seedPath: Path

  /** Loads the wallet named `walletNameOpt`, or the default wallet if it is
    * None, and makes it the loaded wallet.
    */
  def loadWallet(
      walletNameOpt: Option[String],
      aesPasswordOpt: Option[AesPassword]): Future[Unit]
}
