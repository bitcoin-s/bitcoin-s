package org.bitcoins.node

import org.bitcoins.testkitcore.util.BitcoinSUnitTest

class PeerFinderTest extends BitcoinSUnitTest {

  behavior of "PeerFinder.isReachable"

  it must "accept IPv4 and IPv6 peers, with or without a comment" in {
    assert(PeerFinder.isReachable("3.11.75.34:8333", torEnabled = false))
    assert(
      PeerFinder.isReachable("3.11.75.34:8333 # AS16509", torEnabled = false))
    assert(
      PeerFinder.isReachable("[2001:41d0:203:3739::]:8333", torEnabled = false))
  }

  it must "reject I2P and CJDNS peers, even with Tor enabled" in {
    val i2p =
      "23zqyu5dxq3gilx5dihlyjh6tbkwombyaks4pbeyg2pqjvv7putq.b32.i2p:0"
    val cjdns = "[fc10:efa7:ca6:1548:f8c:6bb9:1cc4:63ae]:8333"
    Vector(true, false).foreach { tor =>
      assert(!PeerFinder.isReachable(i2p, torEnabled = tor))
      assert(!PeerFinder.isReachable(cjdns, torEnabled = tor))
    }
    succeed
  }

  it must "only accept onion peers with Tor enabled" in {
    val onion =
      "2bqghnldu6mcug4pikzprwhtjjnsyederctvci6klcwzepnjd46ikjyd.onion:8333"
    assert(PeerFinder.isReachable(onion, torEnabled = true))
    assert(!PeerFinder.isReachable(onion, torEnabled = false))
  }

  it must "reject blank lines" in {
    assert(!PeerFinder.isReachable("", torEnabled = false))
    assert(!PeerFinder.isReachable("   ", torEnabled = false))
  }

  it must "leave peers to try in the shipped hardcoded-peers.txt" in {
    val source =
      scala.io.Source.fromURL(getClass.getResource("/hardcoded-peers.txt"))
    val lines =
      try source.getLines().toVector
      finally source.close()
    val reachable = lines.filter(PeerFinder.isReachable(_, torEnabled = false))
    assert(reachable.size > 500)
    assert(reachable.forall(l => !l.contains(".i2p") && !l.startsWith("[fc")))
  }
}
