package org.bitcoins.server

import org.apache.pekko.stream.StreamDetachedException
import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.core.api.wallet.WalletLoaderApi
import org.bitcoins.core.protocol.BitcoinAddress
import org.bitcoins.dlc.wallet.callback.DLCWalletCallbacks
import org.bitcoins.wallet.callback.WalletCallbacks
import org.bitcoins.core.currency.CurrencyUnits
import org.bitcoins.server.util.WalletHolderWithBitcoindLoaderApi
import org.bitcoins.testkit.server.WalletLoaderFixtures
import org.bitcoins.wallet.models.WalletStateDescriptorDAO
import org.scalatest.FutureOutcome

import java.nio.file.Files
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

  it must "load wallets and follow the loaded wallet's seed through WalletLoaderApi" in {
    walletHolderWithLoader =>
      val loader: WalletLoaderApi = walletHolderWithLoader.loaderApi
      for {
        _ <- loader.loadWallet(walletNameOpt = Some("seedwallet"),
                               aesPasswordOpt = None)
        namedSeed = loader.seedPath
        _ <- loader.loadWallet(walletNameOpt = None, aesPasswordOpt = None)
        defaultSeed = loader.seedPath
      } yield {
        assert(namedSeed.getParent == loader.seedFolder)
        assert(namedSeed.getFileName.toString.startsWith("seedwallet-"))
        assert(Files.exists(namedSeed))
        assert(defaultSeed.getParent == loader.seedFolder)
        assert(defaultSeed != namedSeed)
        assert(Files.exists(defaultSeed))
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

  it must "deliver bitcoind blocks to the newly loaded wallet after a wallet switch" in {
    walletHolderWithLoader =>
      val loader = walletHolderWithLoader.loaderApi
      val walletHolder = walletHolderWithLoader.walletHolder
      val bitcoind = walletHolderWithLoader.bitcoind
      val config = bitcoind.bitcoindRpcAppConfig
      for {
        _ <- loader.load(walletNameOpt = None, aesPasswordOpt = None)
        firstCallbacks = config.callBacks
        _ <- loader.load(
          walletNameOpt = Some("secondwallet"),
          aesPasswordOpt = None
        )
        address <- walletHolder.getNewAddress()
        hashes <- bitcoind.generateToAddress(1, address)
        block <- bitcoind.getBlockRaw(hashes.head)
        // the first wallet's callbacks were replaced and stopped, so anything
        // still holding them gets an error instead of feeding a closed wallet
        _ <- recoverToSucceededIf[StreamDetachedException](
          firstCallbacks.executeOnBlockReceivedCallbacks(block))
        // producers read the installed callbacks for every element
        _ <- config.executeOnCallbacks(_.executeOnBlockReceivedCallbacks(block))
        _ <- AsyncUtil.retryUntilSatisfiedF(
          () => walletHolder.getBalance().map(_ != CurrencyUnits.zero),
          250.millis
        )
      } yield succeed
  }

  it must "process blocks queued for the previous wallet into that wallet before closing it" in {
    walletHolderWithLoader =>
      val loader = walletHolderWithLoader.loaderApi
      val walletHolder = walletHolderWithLoader.walletHolder
      val bitcoind = walletHolderWithLoader.bitcoind
      val numBlocks = 10
      for {
        _ <- loader.load(walletNameOpt = Some("firstwallet"),
                         aesPasswordOpt = None)
        firstCallbacks = bitcoind.bitcoindRpcAppConfig.callBacks
        address <- walletHolder.getNewAddress()
        hashes <- bitcoind.generateToAddress(numBlocks, address)
        blocks <- Future.traverse(hashes)(bitcoind.getBlockRaw)
        // queue the blocks without waiting for the wallet to process them,
        // then switch wallets straight away
        _ <- Future.traverse(blocks)(
          firstCallbacks.executeOnBlockReceivedCallbacks)
        _ <- loader.load(walletNameOpt = Some("secondwallet"),
                         aesPasswordOpt = None)
        secondUtxos <- walletHolder.utxoHandling.getUtxos()
        _ <- loader.load(walletNameOpt = Some("firstwallet"),
                         aesPasswordOpt = None)
        firstUtxos <- walletHolder.utxoHandling.getUtxos()
      } yield {
        assert(secondUtxos.isEmpty)
        assert(firstUtxos.size == numBlocks)
      }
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
