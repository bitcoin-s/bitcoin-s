package org.bitcoins.server

import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.core.protocol.BitcoinAddress
import org.bitcoins.dlc.wallet.callback.DLCWalletCallbacks
import org.bitcoins.wallet.callback.WalletCallbacks
import org.bitcoins.core.currency.CurrencyUnits
import org.bitcoins.server.util.WalletHolderWithBitcoindLoaderApi
import org.bitcoins.testkit.server.WalletLoaderFixtures
import org.bitcoins.wallet.models.WalletStateDescriptorDAO
import org.scalatest.FutureOutcome

import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.Future
import scala.concurrent.duration.DurationInt
import scala.jdk.CollectionConverters.CollectionHasAsScala

class DLCWalletBitcoindBackendLoaderTest extends WalletLoaderFixtures {

  override type FixtureParam = WalletHolderWithBitcoindLoaderApi

  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withBitcoindBackendLoader(test)
  }

  behavior of "DLCWalletBitcoindBackendLoader"

  it must "load a wallet" in { walletHolderWithLoader =>
    val loader = walletHolderWithLoader.loaderApi
    assert(!loader.isWalletLoaded)

    val loadedWalletF = loader.load(
      walletNameOpt = None,
      aesPasswordOpt = None
    )
    loadedWalletF.map { _ =>
      assert(loader.isWalletLoaded)
    }
  }

  it must "remember the loaded wallet so the server loads it again on restart" in {
    walletHolderWithLoader =>
      val loader = walletHolderWithLoader.loaderApi
      val store = loader.lastLoadedWalletStore
      for {
        _ <- loader.load(walletNameOpt = Some("rememberme"),
                         aesPasswordOpt = None)
        afterNamed <- store.get()
        _ <- loader.load(walletNameOpt = None, aesPasswordOpt = None)
        afterDefault <- store.get()
      } yield {
        assert(afterNamed.contains("rememberme"))
        assert(afterDefault.isEmpty)
      }
  }

  it must "keep delivering bitcoind blocks to the wallet after loading another wallet" in {
    walletHolderWithLoader =>
      val loader = walletHolderWithLoader.loaderApi
      val walletHolder = walletHolderWithLoader.walletHolder
      val bitcoind = walletHolderWithLoader.bitcoind
      for {
        _ <- loader.load(walletNameOpt = None, aesPasswordOpt = None)
        // block polling captures the node callbacks once, at server startup
        capturedCallbacks = bitcoind.bitcoindRpcAppConfig.callBacks
        _ <- loader.load(
          walletNameOpt = Some("secondwallet"),
          aesPasswordOpt = None
        )
        address <- walletHolder.getNewAddress()
        hashes <- bitcoind.generateToAddress(1, address)
        block <- bitcoind.getBlockRaw(hashes.head)
        _ <- capturedCallbacks.executeOnBlockReceivedCallbacks(block)
        _ <- AsyncUtil.retryUntilSatisfiedF(
          () => walletHolder.getBalance().map(_ != CurrencyUnits.zero),
          250.millis
        )
      } yield succeed
  }

  it must "register session callbacks on every wallet it loads" in {
    walletHolderWithLoader =>
      val generated =
        new ConcurrentLinkedQueue[(String, BitcoinAddress)]()
      val sessionCallbacks = WalletSessionCallbacks(
        wallet = { walletName =>
          WalletCallbacks.onNewAddressGenerated { address =>
            generated.add((walletName, address))
            Future.unit
          }
        },
        dlcWallet = _ => DLCWalletCallbacks.empty
      )
      val fixtureLoader = walletHolderWithLoader.loaderApi
      val loader = fixtureLoader.copy(sessionCallbacks = sessionCallbacks)(
        using fixtureLoader.conf,
        system)
      val walletHolder = walletHolderWithLoader.walletHolder
      for {
        _ <- loader.load(walletNameOpt = None, aesPasswordOpt = None)
        _ <- loader.load(
          walletNameOpt = Some("secondwallet"),
          aesPasswordOpt = None
        )
        address <- walletHolder.getNewAddress()
        _ <- AsyncUtil.retryUntilSatisfied(
          generated.asScala.exists(_ == (("secondwallet", address))),
          250.millis
        )
        _ <- loader.stop()
      } yield succeed
  }

  it must "track rescan state accurately" in { walletHolderWithLoader =>
    val loader = walletHolderWithLoader.loaderApi
    val bitcoind = walletHolderWithLoader.bitcoind
    // need some blocks to make rescans last longer for the test case
    val blocksF = bitcoind.generate(250)

    val loadedWalletF = loader.load(walletNameOpt = None, aesPasswordOpt = None)

    val walletConfigF = loadedWalletF.map(_._2)
    val walletF = loadedWalletF.map(_._1)

    // as a hack, set rescanning to true, so next time we load it starts a rescan
    val setRescanF = for {
      _ <- blocksF
      walletConfig <- walletConfigF
      wallet <- walletF
      address <- wallet.getNewAddress()
      // send some funds to get discovered during the rescan
      _ <- bitcoind.generateToAddress(1, address)
      balance <- wallet.getBalance()
      _ = assert(balance == CurrencyUnits.zero)
      descriptorDAO = WalletStateDescriptorDAO()(
        using system.dispatcher,
        walletConfig
      )
      set <- descriptorDAO.compareAndSetRescanning(false, true)
    } yield assert(set)

    // now that we have set rescanning, we should see a rescan next time we load wallet
    for {
      _ <- setRescanF
      (loadWallet2, _, _) <- loader.load(
        walletNameOpt = None,
        aesPasswordOpt = None
      ) // load wallet again
      balanceBeforeRescan <- loadWallet2.getBalance()
      _ = assert(balanceBeforeRescan == CurrencyUnits.zero)
      isRescanning <- loadWallet2.isRescanning()
      _ = assert(isRescanning)
      _ = assert(loader.isRescanStateDefined)
      // wait until rescanning is done
      _ <- AsyncUtil.retryUntilSatisfiedF(
        { () =>
          loadWallet2.isRescanning().map(isRescanning => isRescanning == false)
        },
        1.second
      )
      balanceAfterRescan <- loadWallet2.getBalance()
    } yield {
      assert(loader.isRescanStateEmpty)
      assert(balanceAfterRescan != CurrencyUnits.zero)
    }
  }
}
