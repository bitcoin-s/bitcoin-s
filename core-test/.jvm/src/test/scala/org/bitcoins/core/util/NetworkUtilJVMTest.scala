package org.bitcoins.core.util

/** [[NetworkUtil.randomPort]] binds a java.net.ServerSocket, which Scala.js
  * doesn't have, so it's only tested on the JVM
  */
class NetworkUtilJVMTest extends BitcoinSUtilTest {

  it must "pick random ports below the OS ephemeral ranges" in {
    val ports = Vector.fill(200)(NetworkUtil.randomPort())
    assert(ports.forall { p =>
      p >= NetworkUtil.randomPortMin && p <= NetworkUtil.randomPortMax
    })
    assert(NetworkUtil.randomPortMax < 32768) // Linux ephemeral range start
  }
}
