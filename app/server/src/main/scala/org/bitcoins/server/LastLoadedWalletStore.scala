package org.bitcoins.server

import org.bitcoins.node.config.NodeAppConfig
import org.bitcoins.node.models.NodeStateDescriptorDAO

import java.sql.SQLException
import scala.concurrent.{ExecutionContext, Future}

/** Remembers which wallet was loaded last, so the server loads the same wallet
  * when it restarts
  */
trait LastLoadedWalletStore {

  /** The name of the wallet loaded last, or None for the default wallet */
  def get(): Future[Option[String]]

  /** Records the wallet that was just loaded, None for the default wallet */
  def set(walletNameOpt: Option[String]): Future[Unit]
}

object LastLoadedWalletStore {

  /** Stores the name in the node database. Each wallet has its own database, so
    * the name lives in the node's, which is shared by all of them.
    */
  def nodeDb(nodeConf: NodeAppConfig)(implicit
      ec: ExecutionContext): LastLoadedWalletStore =
    new LastLoadedWalletStore {
      // lazy: building the DAO needs nodeConf to be started, which callers
      // that never load a wallet don't do
      private lazy val dao: NodeStateDescriptorDAO =
        NodeStateDescriptorDAO()(using ec, nodeConf)

      override def get(): Future[Option[String]] =
        dao
          .getWalletName()
          .recover { case _: SQLException => None }
          .map(_.map(_.walletName))

      override def set(walletNameOpt: Option[String]): Future[Unit] =
        dao.updateWalletName(walletNameOpt)
    }
}
