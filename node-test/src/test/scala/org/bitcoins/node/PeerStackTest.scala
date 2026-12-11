package org.bitcoins.node

import org.bitcoins.core.api.node.Peer
import org.bitcoins.testkitcore.util.BitcoinSUnitTest

import java.net.InetSocketAddress

class PeerStackTest extends BitcoinSUnitTest {

  private def peer(host: String): Peer =
    Peer(InetSocketAddress.createUnresolved(host, 8333), None, None)

  behavior of "PeerStack"

  it must "not push the same ip address twice" in {
    val stack = PeerStack()
    val c0 = PeerCandidate(peer("127.0.0.1"), isPersistent = true)
    stack.pushAll(Vector(c0, c0), priority = 0)
    assert(stack.size == 1)

    val c1 = PeerCandidate(peer("128.0.0.1"), isPersistent = false)
    stack.pushAll(Vector(c1, c1), priority = 0)
    assert(stack.size == 2)
    assert(stack.pop() == c1)
    assert(stack.pop() == c0)
    assert(stack.size == 0)
  }

  it must "pop the highest priority candidate first" in {
    val stack = PeerStack()
    val low = PeerCandidate(peer("10.0.0.1"), isPersistent = false)
    val high = PeerCandidate(peer("10.0.0.2"), isPersistent = true)
    stack.push(high, priority = 2)
    stack.push(low, priority = 0)
    assert(stack.pop() == high)
    assert(stack.pop() == low)
  }

  it must "accept a peer again after it was popped or cleared" in {
    val stack = PeerStack()
    val c = PeerCandidate(peer("10.0.0.3"), isPersistent = false)
    stack.push(c, priority = 0)
    assert(stack.pop() == c)
    stack.push(c, priority = 0)
    assert(stack.size == 1)
    stack.clear()
    stack.push(c, priority = 0)
    assert(stack.size == 1)
  }

  it must "evict the lowest priority candidate when full, and forget it" in {
    val stack = PeerStack()
    val lows = 0.until(5000).toVector.map { i =>
      PeerCandidate(peer(s"10.${i / 256}.${i % 256}.1"), isPersistent = false)
    }
    stack.pushAll(lows, priority = 0)
    assert(stack.size == 5000)

    val high = PeerCandidate(peer("11.0.0.1"), isPersistent = true)
    stack.push(high, priority = 1)
    assert(stack.size == 5000)
    assert(stack.pop() == high)

    // the evicted candidate (the oldest low priority one) can be pushed again
    val evicted = lows.head
    stack.push(evicted, priority = 1)
    assert(stack.pop() == evicted)
  }
}
