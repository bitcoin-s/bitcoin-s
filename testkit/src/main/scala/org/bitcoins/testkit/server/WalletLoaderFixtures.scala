package org.bitcoins.testkit.server

import org.bitcoins.server.{
  LastLoadedWalletStore,
  DLCWalletBitcoindBackendLoader,
  WalletSessionCallbacks
}
import org.bitcoins.server.util.WalletHolderWithBitcoindLoaderApi
import org.bitcoins.testkit.PostgresTestDatabase
import org.bitcoins.testkit.fixtures.BitcoinSFixture
import org.bitcoins.testkit.rpc.CachedBitcoindNewest
import org.bitcoins.wallet.WalletHolder
import org.scalatest.FutureOutcome

import scala.concurrent.Future

trait WalletLoaderFixtures
    extends BitcoinSFixture
    with PostgresTestDatabase
    with CachedBitcoindNewest {

  def withBitcoindBackendLoader(test: OneArgAsyncTest): FutureOutcome = {
    val builder: () => Future[WalletHolderWithBitcoindLoaderApi] = { () =>
      for {
        bitcoind <- cachedBitcoindWithFundsF
        config = BitcoinSServerMainUtil.buildBitcoindBitcoinSAppConfig(bitcoind)
        _ <- config.start()
        // initialize the default wallet so it can be used in tests
        _ <- config.walletConf.createHDWallet(
          nodeApi = bitcoind,
          chainQueryApi = bitcoind
        )

        walletHolder = WalletHolder.empty
        loader = DLCWalletBitcoindBackendLoader(
          walletHolder = walletHolder,
          bitcoind = bitcoind,
          nodeApi = bitcoind,
          feeProvider = bitcoind,
          sessionCallbacks = WalletSessionCallbacks.empty,
          lastLoadedWalletStore = LastLoadedWalletStore.nodeDb(config.nodeConf)
        )(using config, system)
      } yield WalletHolderWithBitcoindLoaderApi(walletHolder, loader)
    }

    val destroy: WalletHolderWithBitcoindLoaderApi => Future[Unit] = {
      walletHolderWithLoaderApi =>
        val loader = walletHolderWithLoaderApi.loaderApi
        val stopF = loader.stop()
        for {
          _ <- stopF
          _ <- BitcoinSServerMainUtil.destroyBitcoinSAppConfig(loader.conf)
        } yield ()
    }

    makeDependentFixture(builder, destroy)(test)
  }

  override def afterAll(): Unit = {
    super[CachedBitcoindNewest].afterAll()
    super[PostgresTestDatabase].afterAll()
    super[BitcoinSFixture].afterAll()
  }
}
