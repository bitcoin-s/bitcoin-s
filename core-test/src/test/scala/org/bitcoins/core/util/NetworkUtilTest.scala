package org.bitcoins.core.util

import org.bitcoins.core.config.{RegTest, TestNet3}
import org.bitcoins.core.number.{Int32, UInt32, UInt64}
import org.bitcoins.core.p2p.{
  HeadersMessage,
  NetworkHeader,
  NetworkMessage,
  VerAckMessage
}
import org.bitcoins.core.protocol.CompactSizeUInt
import org.bitcoins.core.protocol.blockchain.{BlockHeader, MainNetChainParams}
import org.bitcoins.crypto.{CryptoUtil, DoubleSha256Digest}
import org.bitcoins.testkitcore.chain.ChainTestUtil
import scodec.bits.ByteVector

import java.time.Instant
import java.time.temporal.ChronoUnit

class NetworkUtilTest extends BitcoinSUtilTest {

  private val np = RegTest

  "NetworkUtil" must "convert torV3 pubkey to correct .onion address and vice versa" in {
    val pubkey = ByteVector.fromValidHex(
      "98908ec971ad17171365865a249c420d04a66f103f973a62d8404ce2f4af1ee2"
    )
    val address =
      "tcii5slrvulroe3fqzncjhccbuckm3yqh6ltuywyibgof5fpd3rpycyd.onion"
    val addressFromKey = NetworkUtil.parseUnresolvedInetSocketAddress(pubkey)
    val pubkeyFromAddress = ByteVector(NetworkUtil.torV3AddressToBytes(address))
    assert(address == addressFromKey)
    assert(pubkey == pubkeyFromAddress)
  }

  it must "determine if a block header is stale" in {
    val staleHeader = ChainTestUtil.regTestGenesisHeaderDb
    assert(
      NetworkUtil.isBlockHeaderStale(
        staleHeader.blockHeader,
        MainNetChainParams
      )
    )

    val nonStale = BlockHeader(
      staleHeader.version,
      staleHeader.previousBlockHashBE.flip,
      staleHeader.merkleRootHashBE.flip,
      time = UInt32(Instant.now.getEpochSecond),
      nBits = staleHeader.nBits,
      nonce = staleHeader.nonce
    )

    assert(!NetworkUtil.isBlockHeaderStale(nonStale, MainNetChainParams))

    val barleyStaleHeader = {
      val timestamp = Instant.now.minus(31, ChronoUnit.MINUTES).getEpochSecond
      BlockHeader(
        staleHeader.version,
        staleHeader.previousBlockHashBE.flip,
        staleHeader.merkleRootHashBE.flip,
        time = UInt32(timestamp),
        nBits = staleHeader.nBits,
        nonce = staleHeader.nonce
      )
    }

    assert(
      NetworkUtil.isBlockHeaderStale(barleyStaleHeader, MainNetChainParams)
    )

    val barleyNotStaleHeader = {
      val timestamp = Instant.now.minus(29, ChronoUnit.MINUTES).getEpochSecond
      BlockHeader(
        staleHeader.version,
        staleHeader.previousBlockHashBE.flip,
        staleHeader.merkleRootHashBE.flip,
        time = UInt32(timestamp),
        nBits = staleHeader.nBits,
        nonce = staleHeader.nonce
      )
    }

    assert(
      !NetworkUtil.isBlockHeaderStale(barleyNotStaleHeader, MainNetChainParams)
    )
  }

  it must "block header message that is not aligned with a tcp frame" in {

    val headersMsg = HeadersMessage(
      CompactSizeUInt(UInt64(2), 1),
      Vector(
        BlockHeader(
          Int32(315017594),
          DoubleSha256Digest(
            "177e777f078d2deeaa3ad4b82e78a00ad2f4738c5217f7a36d9cf3bd11e41817"
          ),
          DoubleSha256Digest(
            "1dcaebebd620823bb344bd18a18276de508910d66b4e3cbb3426a14eced66224"
          ),
          UInt32(2845833462L),
          UInt32(2626024374L),
          UInt32(2637850613L)
        ),
        BlockHeader(
          Int32(1694049746),
          DoubleSha256Digest(
            "07b6d61809476830bc7ef862a983a7222997df3f639e0d2aa5902a5a48018430"
          ),
          DoubleSha256Digest(
            "68c65f803b70b72563e86ac3e8e20ad11fbfa2eac3f9fddf4bc624d03a14f084"
          ),
          UInt32(202993555),
          UInt32(4046619225L),
          UInt32(1231236881)
        )
      )
    )
    val networkMsg = NetworkMessage(np, headersMsg)
    // split the network msg at a random index to simulate a tcp frame not being aligned
    val randomIndex = scala.util.Random.nextInt().abs % networkMsg.bytes.size
    val (firstHalf, secondHalf) = networkMsg.bytes.splitAt(randomIndex)
    val (firstHalfParseHeaders, remainingBytes) =
      NetworkUtil.parseIndividualMessages(firstHalf)
    firstHalfParseHeaders must be(empty)

    val (secondHalfParsedHeaders, _) =
      NetworkUtil.parseIndividualMessages(remainingBytes ++ secondHalf)
    val parsedNetworkMsg = secondHalfParsedHeaders.head
    val parsedHeadersMsg = parsedNetworkMsg.payload.asInstanceOf[HeadersMessage]
    parsedNetworkMsg.header must be(networkMsg.header)
    parsedHeadersMsg.headers.head must be(headersMsg.headers.head)
    parsedHeadersMsg.headers(1) must be(parsedHeadersMsg.headers(1))

  }

  it must "return the entire byte array if a message is not aligned to a byte frame" in {
    val networkMsg = NetworkMessage(
      "fabfb5da76657273696f6e00000000006e000000b12d23e97d1101000000000000000000b487c95f00000000000000000000000000000000000000000000ffffc0f1a38e480c010000000000000000000000000000000000ffff7f000101480c0000000000000000182f626974636f696e732d7370762d6e6f64652f302e302e310000000000"
    )
    // remove last byte so the message is not aligned
    val bytes = networkMsg.bytes.slice(0, networkMsg.bytes.size - 1)
    val (_, unAlignedBytes) = NetworkUtil.parseIndividualMessages(bytes)

    unAlignedBytes must be(bytes)
  }

  // we had a bug where we didn't consume the right number of bytes
  // when parsing a merkle block message, thereby screwing up
  // the parsing of the remainder
  it must "parse a byte vector with three messages in it" in {
    val bytes =
      ByteVector.fromValidHex(
        "fabfb5da6d65726b6c65626c6f636b0097000000b4b6e45d00000020387191f7d488b849b4080fdf105c71269fc841a2f0f2944fc5dc785c830c716e37f36373098aae06a668cc74e388caf50ecdcb5504ce936490b4b72940e08859548c305dffff7f20010000000200000002ecd1c722709bfc241f8b94fc64034dcba2c95409dc4cd1d7b864e1128a04e5b044133327b04ff8ac576e7748a4dae4111f0c765dacbfe0c5a9fddbeb8f60d5af0105fabfb5da747800000000000000000000cc0100004413332702000000065b7f0f3eec398047e921037815aa41709b6243a1897f1423194b7558399ae0300000000017160014008dc9d88d1797305f3fbd30d2b36d6bde984a09feffffffe9145055d671fd705a09f028033da614b619205b9926fe5ebe45e15ae8b3231e0100000017160014d74cfac04bb0e6838c35f1f4a0a60d13655be2fbfeffffff797f8ff9c10fa618b6254343a648be995410e82c03fd8accb0de2271a3fb1abd00000000171600143ee832c09db48eca28a64a358ed7a01dbe52d31bfeffffffc794dba971b9479dfcbc662a3aacd641553bdb2418b15c0221c5dfd4471a7a70000000001716001452c13ba0314f7718c234ed6adfea6422ce03a545feffffffb7c3bf1762b15f3b0e0eaa5beb46fe96a9e2829a7413fd900b9b7e0d192ab64800000000171600143ee832c09db48eca28a64a358ed7a01dbe52d31bfeffffffb6ced6cb8dfc2f7f5b37561938ead3bc5ca4036e2b45d9738cc086a10eed4e010100000017160014aebb17e245fe8c98a75f0b6717fcadca30e491e2feffffff02002a7515000000001976a9148374ff8beb55ea2945039881ca26071b5749fafe88ac485620000000000017a91405d36a2b0bdedf3fc58bed6f9e4026f8934a2716876b050000fabfb5da686561646572730000000000010000001406e05800")
    val (messages, leftover) = NetworkUtil.parseIndividualMessages(bytes)
    assert(messages.length == 3)

    val commandNames = messages.map(_.header.commandName)
    assert(commandNames == Vector("merkleblock", "tx", "headers"))

    assert(leftover.isEmpty)
  }

  it must "parse an unknown command" in {
    val header: NetworkHeader =
      NetworkHeader(
        TestNet3,
        "madeup",
        UInt32.zero,
        CryptoUtil.doubleSHA256(ByteVector.empty).bytes.take(4)
      )

    val (messages, leftover) = NetworkUtil.parseIndividualMessages(header.bytes)
    assert(messages.isEmpty)
    assert(leftover.isEmpty)
  }

  it must "not wedge forever on unparseable bytes at the start of the stream" in {
    // A "filterload" message whose declared payload (1 byte) is too short
    // to contain a bloom filter: the header parses fine, but the payload
    // parse fails deterministically (RawBloomFilterSerializer reads the
    // flags byte at index 9). Once the full declared payload is present,
    // this failure can never be fixed by waiting for more bytes -- the
    // parser must skip it and keep going rather than wedging forever.
    val badPayload = ByteVector(0.toByte)
    val badHeader =
      NetworkHeader(np,
                    "filterload",
                    UInt32(badPayload.size),
                    CryptoUtil.doubleSHA256(badPayload).bytes.take(4))
    val badBytes = badHeader.bytes ++ badPayload

    val validMessage = NetworkMessage(np, VerAckMessage)

    // feed the stream chunk by chunk, as a TCP stream would arrive
    val (firstMessages, leftover) =
      NetworkUtil.parseIndividualMessages(badBytes)
    val (secondMessages, _) =
      NetworkUtil.parseIndividualMessages(leftover ++ validMessage.bytes)

    // the valid trailing message must eventually be surfaced
    (firstMessages ++ secondMessages).map(_.payload) must contain(VerAckMessage)
  }

  it must "pick random ports below the OS ephemeral ranges" in {
    val ports = Vector.fill(200)(NetworkUtil.randomPort())
    assert(ports.forall { p =>
      p >= NetworkUtil.randomPortMin && p <= NetworkUtil.randomPortMax
    })
    assert(NetworkUtil.randomPortMax < 32768) // Linux ephemeral range start
  }
}
