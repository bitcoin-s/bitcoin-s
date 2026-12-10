package org.bitcoins.crypto.p521

import org.bitcoins.crypto.{MaskedToString, NetworkElement, Factory}
import scodec.bits.ByteVector

/** Constants for NIST P-521 (secp521r1, SEC 2 / FIPS 186-5).
  *
  * P-521 is the classical curve proposed for a new Bitcoin output type in
  * [[https://delvingbitcoin.org/t/design-for-a-bitcoin-cryptography-upgrade/3338 Design for a Bitcoin cryptography upgrade]].
  * That proposal does not yet specify encodings or a signature scheme, so this
  * package only provides the parts that are standard: keys with SEC1 encodings
  * and ECDSA with RFC 6979 deterministic nonces.
  */
object P521 {

  /** Size of a serialized private key: a 521 bit scalar, big endian */
  val privateKeySize: Int = 66

  /** Size of a SEC1 compressed public key: a 0x02/0x03 prefix and x */
  val compressedPublicKeySize: Int = 67

  /** Size of a SEC1 uncompressed public key: a 0x04 prefix, x and y */
  val uncompressedPublicKeySize: Int = 133

  /** Size of a compact signature: r and s, 66 bytes each */
  val signatureSize: Int = 132

  /** The order of the curve's group */
  val n: BigInt = BigInt(
    "01FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFA51868783BF2F966B7FCC0148F709A5D03BB5C9B8899C47AEBB6FB71E91386409",
    16)

  /** n / 2, the largest `s` a low-S signature can have */
  val halfN: BigInt = n >> 1

  private[p521] val runtime: P521CryptoRuntime =
    P521CryptoRuntimeFactory.runtime

  /** Encodes a non-negative integer below 2^528 as 66 big endian bytes */
  private[p521] def encodeScalar(x: BigInt): ByteVector = {
    require(x.signum >= 0, s"Can't encode a negative scalar")
    val bytes = ByteVector(x.toByteArray).dropWhile(_ == 0)
    require(bytes.length <= privateKeySize, s"Scalar too large to encode")
    bytes.padLeft(privateKeySize)
  }
}

/** Platform specific P-521 operations. Keys and signatures passed in have
  * already been validated by the types in this package.
  */
trait P521CryptoRuntime {

  /** A uniformly random valid private key */
  def freshPrivateKey: ByteVector

  /** The compressed public key for `privateKey` */
  def publicKey(privateKey: ByteVector): ByteVector

  /** The compressed form of a compressed or uncompressed public key, or None if
    * it is not a point on the curve
    */
  def compressPublicKey(publicKey: ByteVector): Option[ByteVector]

  /** ECDSA signature of `hash` with an RFC 6979 nonce using HMAC-SHA512,
    * normalized to low-S, as compact r || s
    */
  def sign(privateKey: ByteVector, hash: ByteVector): ByteVector

  /** Verifies an ECDSA signature. Accepts high-S signatures. */
  def verify(
      publicKey: ByteVector,
      hash: ByteVector,
      signature: ByteVector): Boolean
}

/** A P-521 private key: a scalar in [1, n - 1], as 66 big endian bytes */
case class P521PrivateKey(bytes: ByteVector)
    extends NetworkElement
    with MaskedToString {
  require(bytes.length == P521.privateKeySize,
          s"P-521 private key must be ${P521.privateKeySize} bytes")
  require({
            val d = BigInt(1, bytes.toArray)
            d > 0 && d < P521.n
          },
          "P-521 private key must be in [1, n - 1]")

  lazy val publicKey: P521PublicKey =
    P521PublicKey.fromBytes(P521.runtime.publicKey(bytes))

  /** Signs `hash`, the digest of the message, with ECDSA. The nonce is derived
    * deterministically per RFC 6979 with HMAC-SHA512, and the signature is
    * normalized to low-S. A digest longer than 521 bits is truncated, as ECDSA
    * specifies; SHA-512 digests are used as is.
    */
  def sign(hash: ByteVector): P521Signature =
    P521Signature.fromBytes(P521.runtime.sign(bytes, hash))

  override def toStringSensitive: String = s"P521PrivateKey(${bytes.toHex})"
}

object P521PrivateKey extends Factory[P521PrivateKey] {

  override def fromBytes(bytes: ByteVector): P521PrivateKey =
    new P521PrivateKey(bytes)

  def freshPrivateKey: P521PrivateKey =
    new P521PrivateKey(P521.runtime.freshPrivateKey)
}

/** A P-521 public key, stored as a 67 byte SEC1 compressed point */
case class P521PublicKey(bytes: ByteVector) extends NetworkElement {
  require(
    bytes.length == P521.compressedPublicKeySize &&
      (bytes.head == 0x02 || bytes.head == 0x03),
    s"P-521 public key must be a ${P521.compressedPublicKeySize} byte compressed point"
  )
  require(P521.runtime.compressPublicKey(bytes).contains(bytes),
          "P-521 public key is not a point on the curve")

  /** Verifies an ECDSA signature of `hash`. High-S signatures are accepted, see
    * [[P521Signature.isLowS]] to require low-S.
    */
  def verify(hash: ByteVector, signature: P521Signature): Boolean =
    P521.runtime.verify(bytes, hash, signature.bytes)
}

object P521PublicKey extends Factory[P521PublicKey] {

  /** Parses a SEC1 compressed or uncompressed point, storing it compressed */
  override def fromBytes(bytes: ByteVector): P521PublicKey = {
    require(
      bytes.length == P521.compressedPublicKeySize ||
        bytes.length == P521.uncompressedPublicKeySize,
      s"P-521 public key must be ${P521.compressedPublicKeySize} or ${P521.uncompressedPublicKeySize} bytes, got ${bytes.length}"
    )
    P521.runtime.compressPublicKey(bytes) match {
      case Some(compressed) => new P521PublicKey(compressed)
      case None =>
        throw new IllegalArgumentException(
          s"P-521 public key is not a point on the curve: ${bytes.toHex}")
    }
  }
}

/** A P-521 ECDSA signature in compact form: r || s, each 66 bytes big endian
  * and in [1, n - 1]
  */
case class P521Signature(bytes: ByteVector) extends NetworkElement {
  require(bytes.length == P521.signatureSize,
          s"P-521 signature must be ${P521.signatureSize} bytes")

  lazy val r: BigInt = BigInt(1, bytes.take(P521.privateKeySize).toArray)
  lazy val s: BigInt = BigInt(1, bytes.drop(P521.privateKeySize).toArray)

  require(r > 0 && r < P521.n, "P-521 signature r must be in [1, n - 1]")
  require(s > 0 && s < P521.n, "P-521 signature s must be in [1, n - 1]")

  /** Whether s <= n / 2. [[P521PrivateKey.sign]] always produces low-S
    * signatures; for any valid signature (r, s), (r, n - s) is also valid.
    */
  def isLowS: Boolean = s <= P521.halfN

  /** This signature with s replaced by n - s if it is high */
  def toLowS: P521Signature =
    if (isLowS) this else P521Signature.fromRS(r, P521.n - s)
}

object P521Signature extends Factory[P521Signature] {

  override def fromBytes(bytes: ByteVector): P521Signature =
    new P521Signature(bytes)

  def fromRS(r: BigInt, s: BigInt): P521Signature =
    new P521Signature(P521.encodeScalar(r) ++ P521.encodeScalar(s))
}
