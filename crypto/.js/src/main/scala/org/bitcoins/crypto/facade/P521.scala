package org.bitcoins.crypto.facade

import scala.scalajs.js
import scala.scalajs.js.annotation._

/** Scala wrapper for
  * https://github.com/bcoin-org/bcrypto/blob/master/lib/js/p521.js
  */
@js.native
@JSImport("bcrypto/lib/js/p521.js", JSImport.Namespace)
object P521 extends js.Object {

  def privateKeyGenerate(): Buffer = js.native

  def publicKeyCreate(key: Buffer, compressed: Boolean): Buffer = js.native

  def publicKeyVerify(key: Buffer): Boolean = js.native

  def publicKeyConvert(key: Buffer, compressed: Boolean): Buffer = js.native

  def sign(msg: Buffer, key: Buffer): Buffer = js.native

  def verify(msg: Buffer, sig: Buffer, key: Buffer): Boolean = js.native
}
