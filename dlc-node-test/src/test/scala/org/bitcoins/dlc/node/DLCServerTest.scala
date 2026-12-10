package org.bitcoins.dlc.node

import org.apache.pekko.actor.ActorRef
import org.apache.pekko.testkit.{TestActorRef, TestProbe}
import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.core.api.node.Peer
import org.bitcoins.core.number.UInt16
import org.bitcoins.core.protocol.BigSizeUInt
import org.bitcoins.core.protocol.tlv.{LnMessage, PingTLV, PongTLV}
import org.bitcoins.testkit.util.BitcoinSActorFixtureWithDLCWallet
import org.bitcoins.testkit.wallet.FundWalletUtil.FundedDLCWallet
import org.scalatest.{Assertion, FutureOutcome}
import scodec.bits.ByteVector

import java.net.InetSocketAddress
import scala.concurrent.{Future, Promise}

class DLCServerTest extends BitcoinSActorFixtureWithDLCWallet {

  override type FixtureParam = FundedDLCWallet

  override def withFixture(test: OneArgAsyncTest): FutureOutcome = {
    withFundedDLCWallet(test)(using getFreshConfig)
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

  it must "send/receive Ping and Pong TLVs over clearnet" in { dlcWalletApi =>
    // port 0 lets the OS pick a free port, we connect to whatever we got
    val bindAddress =
      new InetSocketAddress("0.0.0.0", 0)

    var serverConnectionHandlerOpt = Option.empty[ActorRef]
    val serverProbe = TestProbe()

    val boundAddressPromise = Promise[InetSocketAddress]()

    TestActorRef(
      DLCServer.props(
        dlcWalletApi.wallet,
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
      connectAddress =
        InetSocketAddress.createUnresolved("localhost", boundAddress.getPort)
      connectedAddressPromise = Promise[InetSocketAddress]()
    } yield {
      var clientConnectionHandlerOpt = Option.empty[ActorRef]
      val clientProbe = TestProbe()
      val client = TestActorRef(
        DLCClient.props(
          dlcWalletApi.wallet,
          dlcWalletApi.wallet.incomingOfferHandling,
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
      client ! DLCClient.Connect(Peer(connectAddress, socks5ProxyParams = None))

      for {
        _ <- connectedAddressPromise.future
        _ <- AsyncUtil.retryUntilSatisfied(serverConnectionHandlerOpt.isDefined)
        _ <- AsyncUtil.retryUntilSatisfied(clientConnectionHandlerOpt.isDefined)
        pingTLV =
          PingTLV(
            UInt16.one,
            ByteVector.fromValidHex("00112233445566778899aabbccddeeff")
          )
        clientConnectionHandler = clientConnectionHandlerOpt.get
        _ = clientProbe.send(clientConnectionHandler, pingTLV)
        _ = serverProbe.expectMsg(DLCDataHandler.Received(LnMessage(pingTLV)))
        pongTLV = PongTLV.forIgnored(
          ByteVector.fromValidHex("00112233445566778899aabbccddeeff")
        )
        serverConnectionHandler = serverConnectionHandlerOpt.get
        _ = serverProbe.send(serverConnectionHandler, pongTLV)
        _ = clientProbe.expectMsg(DLCDataHandler.Received(LnMessage(pongTLV)))
        // 131063 - is a magic size for OS X when this test case starts failing (131073 overall TLV size)
        ignored = ByteVector.fill(65000)(0x55)
        bigTLV =
          PongTLV.forIgnored(ignored)
        _ = clientProbe.send(clientConnectionHandler, bigTLV)
        _ = serverProbe.expectMsg(DLCDataHandler.Received(LnMessage(bigTLV)))
        _ = clientProbe.send(
          clientConnectionHandler,
          DLCConnectionHandler.CloseConnection
        )
        _ = clientProbe.send(clientConnectionHandler, pingTLV)
        _ = serverProbe.expectNoMessage()
        _ = serverProbe.send(serverConnectionHandler, pongTLV)
        _ = clientProbe.expectNoMessage()
      } yield succeed
    }

    resultF.flatten
  }
}
