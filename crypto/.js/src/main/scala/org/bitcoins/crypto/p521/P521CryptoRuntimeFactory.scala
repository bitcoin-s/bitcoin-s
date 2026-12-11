package org.bitcoins.crypto.p521

import org.bitcoins.crypto.CryptoJsUtil
import org.bitcoins.crypto.facade.{P521 => BCryptoP521}
import scodec.bits.ByteVector

import scala.util.Try

private[p521] object P521CryptoRuntimeFactory {
  val runtime: P521CryptoRuntime = BCryptoP521CryptoRuntime
}

/** P-521 on bcrypto's pure JS implementation */
private[p521] object BCryptoP521CryptoRuntime extends P521CryptoRuntime {

  import CryptoJsUtil.{toByteVector, toNodeBuffer}

  override def freshPrivateKey: ByteVector =
    toByteVector(BCryptoP521.privateKeyGenerate())

  override def publicKey(privateKey: ByteVector): ByteVector =
    toByteVector(BCryptoP521.publicKeyCreate(toNodeBuffer(privateKey), true))

  override def compressPublicKey(publicKey: ByteVector): Option[ByteVector] = {
    val buffer = toNodeBuffer(publicKey)
    if (BCryptoP521.publicKeyVerify(buffer)) {
      Try(toByteVector(BCryptoP521.publicKeyConvert(buffer, true))).toOption
    } else {
      None
    }
  }

  // bcrypto derives the nonce per RFC 6979 with HMAC-SHA512 and normalizes
  // to low-S, matching the JVM runtime
  override def sign(privateKey: ByteVector, hash: ByteVector): ByteVector =
    toByteVector(BCryptoP521.sign(toNodeBuffer(hash), toNodeBuffer(privateKey)))

  override def verify(
      publicKey: ByteVector,
      hash: ByteVector,
      signature: ByteVector): Boolean =
    BCryptoP521.verify(toNodeBuffer(hash),
                       toNodeBuffer(signature),
                       toNodeBuffer(publicKey))
}
