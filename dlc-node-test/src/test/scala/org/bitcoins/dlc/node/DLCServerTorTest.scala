package org.bitcoins.dlc.node

import org.apache.pekko.actor.ActorRef
import org.apache.pekko.testkit.{TestActorRef, TestProbe}
import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.core.api.node.Peer
import org.bitcoins.core.api.tor.Socks5ProxyParams
import org.bitcoins.core.number.UInt16
import org.bitcoins.core.protocol.BigSizeUInt
import org.bitcoins.core.protocol.tlv.{LnMessage, PingTLV, PongTLV}
import org.bitcoins.dlc.node.DLCDataHandler.Received
import org.bitcoins.server.BitcoinSAppConfig
import org.bitcoins.testkit.tor.CachedTor
import org.bitcoins.testkit.util.{BitcoinSActorFixtureWithDLCWallet, TorUtil}
import org.bitcoins.testkit.util.TorUtil._
import org.bitcoins.testkit.wallet.FundWalletUtil.FundedDLCWallet
import org.bitcoins.tor.{TorController, TorProtocolHandler}
import org.scalatest.{Assertion, FutureOutcome}
import scodec.bits.ByteVector

import java.io.File
import java.net.InetSocketAddress
import scala.concurrent.duration.DurationInt
import scala.concurrent.{Future, Promise}

class DLCServerTorTest
    extends BitcoinSActorFixtureWithDLCWallet
    with CachedTor {

  override type FixtureParam = FundedDLCWallet

  implicit val conf: BitcoinSAppConfig = getFreshConfig

  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    if (TorUtil.torEnabled) {
      withFundedDLCWallet(test)
    } else FutureOutcome.succeeded
  }

  private val handleWriteFn: (BigSizeUInt, ByteVector) => Future[Unit] = {
    case (_: BigSizeUInt, _: ByteVector) =>
      Future.unit
  }

  private val handleWriteErrorFn
      : (BigSizeUInt, ByteVector, Throwable) => Future[Unit] = {
    case (_: BigSizeUInt, _: ByteVector, _: Throwable) =>
      Future.unit
  }

  it must "send/receive Ping and Pong TLVs over Tor" in { fundedDLCWallet =>
    val timeout = 30.seconds

    val resultF: Future[Assertion] = withTempFile("onion_", "_private_key") {
      pkFile =>
        // port 0 lets the OS pick a free port, the hidden service is pointed
        // at whatever we got
        val bindAddress =
          new InetSocketAddress("0.0.0.0", 0)

        var serverConnectionHandlerOpt = Option.empty[ActorRef]
        val serverProbe = TestProbe()

        val boundAddressPromise = Promise[InetSocketAddress]()

        TestActorRef(
          DLCServer.props(
            fundedDLCWallet.wallet,
            bindAddress,
            Some(boundAddressPromise),
            { (_, _, _, connectionHandler) =>
              serverConnectionHandlerOpt = Some(connectionHandler)
              serverProbe.ref
            },
            handleWriteFn,
            handleWriteErrorFn
          )
        )

        val resultF: Future[Future[Assertion]] = for {
          boundAddress <- boundAddressPromise.future
          connectedAddressPromise = Promise[InetSocketAddress]()
          connectAddress <- TorController.setUpHiddenService(
            torControlAddress,
            TorProtocolHandler.SafeCookie(),
            pkFile.toPath,
            boundAddress.getPort
          )
        } yield {
          var clientConnectionHandlerOpt = Option.empty[ActorRef]
          val clientProbe = TestProbe()
          val client = TestActorRef(
            DLCClient.props(
              fundedDLCWallet.wallet,
              fundedDLCWallet.wallet.incomingOfferHandling,
              Some(connectedAddressPromise),
              None,
              { (_, _, _, connectionHandler) =>
                clientConnectionHandlerOpt = Some(connectionHandler)
                clientProbe.ref
              },
              handleWriteFn,
              handleWriteErrorFn
            )
          )

          client ! DLCClient.Connect(
            Peer(
              connectAddress,
              socks5ProxyParams = Some(
                Socks5ProxyParams(
                  address = torProxyAddress,
                  credentialsOpt = None,
                  randomizeCredentials = true
                )
              )
            )
          )

          for {
            _ <- connectedAddressPromise.future
            _ <- AsyncUtil.retryUntilSatisfied(
              serverConnectionHandlerOpt.isDefined
            )
            _ <- AsyncUtil.retryUntilSatisfied(
              clientConnectionHandlerOpt.isDefined
            )
            pingTLV =
              PingTLV(
                UInt16.one,
                ByteVector.fromValidHex("00112233445566778899aabbccddeeff")
              )
            clientConnectionHandler = clientConnectionHandlerOpt.get
            _ = clientProbe.send(clientConnectionHandler, pingTLV)
            _ = serverProbe.expectMsg(timeout, Received(LnMessage(pingTLV)))
            pongTLV = PongTLV.forIgnored(
              ByteVector.fromValidHex("00112233445566778899aabbccddeeff")
            )
            serverConnectionHandler = serverConnectionHandlerOpt.get
            _ = serverProbe.send(serverConnectionHandler, pongTLV)
            _ = clientProbe.expectMsg(timeout, Received(LnMessage(pongTLV)))
            // 131063 - is a magic size for OS X when this test case starts failing (131073 overall TLV size)
            ignored = ByteVector.fill(65000)(0x55)
            bigTLV = PongTLV.forIgnored(ignored)
            _ = clientProbe.send(clientConnectionHandler, bigTLV)
            _ = serverProbe.expectMsg(timeout, Received(LnMessage(bigTLV)))
            _ = clientProbe.send(
              clientConnectionHandler,
              DLCConnectionHandler.CloseConnection
            )
            _ = clientProbe.send(clientConnectionHandler, pingTLV)
            _ = serverProbe.expectNoMessage()
            _ = serverProbe.send(serverConnectionHandler, pongTLV)
            _ = clientProbe.expectNoMessage()
          } yield {
            succeed
          }
        }
        resultF.flatten
    }

    resultF
  }

  private def withTempFile(
      prefix: String,
      suffix: String,
      create: Boolean = false
  )(f: File => Future[Assertion]): Future[Assertion] = {
    val tempFile = File.createTempFile(prefix, suffix)
    if (!create) {
      tempFile.delete()
    }
    try {
      f(tempFile)
    } finally {
      val _ = tempFile.delete()
    }
  }

}
