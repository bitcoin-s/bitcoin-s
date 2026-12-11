package org.bitcoins.crypto.p521

import org.bouncycastle.asn1.sec.SECNamedCurves
import org.bouncycastle.crypto.digests.SHA512Digest
import org.bouncycastle.crypto.params.{
  ECDomainParameters,
  ECPrivateKeyParameters,
  ECPublicKeyParameters
}
import org.bouncycastle.crypto.signers.{ECDSASigner, HMacDSAKCalculator}
import org.bouncycastle.math.ec.ECPoint
import scodec.bits.ByteVector

import java.math.BigInteger
import java.security.SecureRandom
import scala.util.Try

private[p521] object P521CryptoRuntimeFactory {
  val runtime: P521CryptoRuntime = BouncyCastleP521CryptoRuntime
}

/** P-521 on BouncyCastle */
private[p521] object BouncyCastleP521CryptoRuntime extends P521CryptoRuntime {

  private val domain: ECDomainParameters = {
    val params = SECNamedCurves.getByName("secp521r1")
    new ECDomainParameters(params.getCurve,
                           params.getG,
                           params.getN,
                           params.getH)
  }

  private val random = new SecureRandom()

  override def freshPrivateKey: ByteVector = {
    val n = domain.getN
    // rejection sampling for a uniform scalar in [1, n - 1]
    @annotation.tailrec
    def loop(): BigInteger = {
      val d = new BigInteger(n.bitLength(), random)
      if (d.signum() > 0 && d.compareTo(n) < 0) d else loop()
    }
    P521.encodeScalar(BigInt(loop()))
  }

  override def publicKey(privateKey: ByteVector): ByteVector = {
    val d = new BigInteger(1, privateKey.toArray)
    ByteVector(domain.getG.multiply(d).normalize().getEncoded(true))
  }

  override def compressPublicKey(publicKey: ByteVector): Option[ByteVector] =
    decodePoint(publicKey).map(p => ByteVector(p.getEncoded(true)))

  override def sign(privateKey: ByteVector, hash: ByteVector): ByteVector = {
    val d = new BigInteger(1, privateKey.toArray)
    val signer = new ECDSASigner(new HMacDSAKCalculator(new SHA512Digest()))
    signer.init(true, new ECPrivateKeyParameters(d, domain))
    // generateSignature returns Array(r, s)
    val rs = signer.generateSignature(hash.toArray)
    P521Signature.fromRS(BigInt(rs(0)), BigInt(rs(1))).toLowS.bytes
  }

  override def verify(
      publicKey: ByteVector,
      hash: ByteVector,
      signature: ByteVector): Boolean = {
    val sig = P521Signature(signature)
    decodePoint(publicKey).exists { point =>
      val signer = new ECDSASigner()
      signer.init(false, new ECPublicKeyParameters(point, domain))
      signer.verifySignature(hash.toArray, sig.r.bigInteger, sig.s.bigInteger)
    }
  }

  /** Decodes a SEC1 point, None if it isn't a valid non-infinity point */
  private def decodePoint(bytes: ByteVector): Option[ECPoint] = {
    Try(domain.getCurve.decodePoint(bytes.toArray)).toOption
      .filter(p => !p.isInfinity && p.isValid)
  }
}
