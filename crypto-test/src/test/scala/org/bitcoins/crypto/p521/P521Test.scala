package org.bitcoins.crypto.p521

import org.bitcoins.crypto.BitcoinSCryptoTest
import org.scalacheck.Gen
import scodec.bits.ByteVector

class P521Test extends BitcoinSCryptoTest {

  // P-521 is slow, especially on JS, so keep property checks small
  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 10)

  private def hex(s: String): ByteVector = ByteVector.fromValidHex(s)

  // RFC 6979 A.2.7, ECDSA on P-521 with SHA-512
  private val rfcPrivateKey = hex(
    "00fad06daa62ba3b25d2fb40133da757205de67f5bb0018fee8c86e1b68c7e75ca" +
      "a896eb32f1f47c70855836a6d16fcc1466f6d8fbec67db89ec0c08b0e996b83538")

  private val rfcCompressed = hex(
    "0301894550d0785932e00eaa23b694f213f8c3121f86dc97a04e5a7167db4e5bcd" +
      "371123d46e45db6b5d5370a7f20fb633155d38ffa16d2bd761dcac474b9a2f5023" +
      "a4")

  private val rfcUncompressed = hex(
    "0401894550d0785932e00eaa23b694f213f8c3121f86dc97a04e5a7167db4e5bcd" +
      "371123d46e45db6b5d5370a7f20fb633155d38ffa16d2bd761dcac474b9a2f5023" +
      "a400493101c962cd4d2fddf782285e64584139c2f91b47f87ff82354d6630f746a" +
      "28a0db25741b5b34a828008b22acc23f924faafbd4d33f81ea66956dfeaa2bfdfc" +
      "f5")

  /** (SHA-512 of the message, signature from RFC 6979, the low-S form) */
  private val rfcVectors: Vector[(ByteVector, ByteVector, ByteVector)] =
    Vector(
      // message = "sample", s is already low
      (hex(
         "39a5e04aaff7455d9850c605364f514c11324ce64016960d23d5dc57d3ffd8f49a" +
           "739468ab8049bf18eef820cdb1ad6c9015f838556bc7fad4138b23fdf986c7"),
       hex("00c328fafcbd79dd77850370c46325d987cb525569fb63c5d3bc53950e6d4c5f17" +
         "4e25a1ee9017b5d450606add152b534931d7d4e8455cc91f9b15bf05ec36e377fa" +
         "00617cce7cf5064806c467f678d3b4080d6f1cc50af26ca209417308281b68af28" +
         "2623eaa63e5b5c0723d8b8c37ff0777b1a20f8ccb1dccc43997f1ee0e44da4a67a"),
       hex("00c328fafcbd79dd77850370c46325d987cb525569fb63c5d3bc53950e6d4c5f17" +
         "4e25a1ee9017b5d450606add152b534931d7d4e8455cc91f9b15bf05ec36e377fa" +
         "00617cce7cf5064806c467f678d3b4080d6f1cc50af26ca209417308281b68af28" +
         "2623eaa63e5b5c0723d8b8c37ff0777b1a20f8ccb1dccc43997f1ee0e44da4a67a")),
      // message = "test", s is high
      (hex(
         "ee26b0dd4af7e749aa1a8ee3c10ae9923f618980772e473f8819a5d4940e0db27a" +
           "c185f8a0e1d5f84f88bc887fd67b143732c304cc5fa9ad8e6f57f50028a8ff"),
       hex("013e99020abf5cee7525d16b69b229652ab6bdf2affcaef38773b4b7d08725f10c" +
         "db93482fdcc54edcee91eca4166b2a7c6265ef0ce2bd7051b7cef945babd47ee6d" +
         "01fbd0013c674aa79cb39849527916ce301c66ea7ce8b80682786ad60f98f7e78a" +
         "19ca69eff5c57400e3b3a0ad66ce0978214d13baf4e9ac60752f7b155e2de4dce3"),
       hex("013e99020abf5cee7525d16b69b229652ab6bdf2affcaef38773b4b7d08725f10c" +
         "db93482fdcc54edcee91eca4166b2a7c6265ef0ce2bd7051b7cef945babd47ee6d" +
         "00042ffec398b558634c67b6ad86e931cfe39915831747f97d879529f067081875" +
         "e0871c978df9bb9587cc2b53e229002daeeea20ec39fefe7398bf4a1c063538726"))
    )

  private val hashGen: Gen[ByteVector] =
    Gen
      .listOfN(64, Gen.choose(Byte.MinValue, Byte.MaxValue))
      .map(bytes => ByteVector(bytes))

  behavior of "P521"

  it must "derive the RFC 6979 public key" in {
    val privateKey = P521PrivateKey(rfcPrivateKey)
    assert(privateKey.publicKey.bytes == rfcCompressed)
    assert(P521PublicKey.fromBytes(rfcUncompressed).bytes == rfcCompressed)
  }

  it must "produce the RFC 6979 signatures, normalized to low-S" in {
    val privateKey = P521PrivateKey(rfcPrivateKey)
    rfcVectors.foreach { case (hash, rfcSig, lowSig) =>
      val sig = privateKey.sign(hash)
      assert(sig.bytes == lowSig)
      assert(sig.isLowS)
      assert(privateKey.publicKey.verify(hash, sig))
      // the RFC's own signature verifies too, high-S included
      val rfc = P521Signature(rfcSig)
      assert(privateKey.publicKey.verify(hash, rfc))
      assert(rfc.toLowS == sig)
    }
    assert(!P521Signature(rfcVectors(1)._2).isLowS)
  }

  it must "sign deterministically and verify" in {
    forAll(hashGen) { hash =>
      val privateKey = P521PrivateKey.freshPrivateKey
      val sig = privateKey.sign(hash)
      assert(sig.isLowS)
      assert(privateKey.sign(hash) == sig)
      assert(privateKey.publicKey.verify(hash, sig))

      val otherHash = hash.update(0, (hash(0) ^ 1).toByte)
      assert(!privateKey.publicKey.verify(otherHash, sig))
      assert(!P521PrivateKey.freshPrivateKey.publicKey.verify(hash, sig))
    }
  }

  it must "round trip public key encodings" in {
    val publicKey = P521PrivateKey.freshPrivateKey.publicKey
    assert(publicKey.bytes.length == P521.compressedPublicKeySize)
    assert(P521PublicKey.fromBytes(publicKey.bytes) == publicKey)
    assert(P521PublicKey.fromHex(publicKey.hex) == publicKey)
  }

  it must "reject invalid private keys" in {
    val n = P521.encodeScalar(P521.n)
    assertThrows[IllegalArgumentException](
      P521PrivateKey(ByteVector.fill(P521.privateKeySize)(0)))
    assertThrows[IllegalArgumentException](P521PrivateKey(n))
    assertThrows[IllegalArgumentException](
      P521PrivateKey(ByteVector.fill(P521.privateKeySize)(0xff)))
    assertThrows[IllegalArgumentException](P521PrivateKey(rfcPrivateKey.tail))
  }

  it must "reject invalid public keys" in {
    // y no longer on the curve
    val offCurve = rfcUncompressed.update(P521.uncompressedPublicKeySize - 1,
                                          (rfcUncompressed.last ^ 1).toByte)
    assertThrows[IllegalArgumentException](P521PublicKey.fromBytes(offCurve))
    assertThrows[IllegalArgumentException](
      P521PublicKey.fromBytes(hex("05") ++ rfcCompressed.tail))
    assertThrows[IllegalArgumentException](
      P521PublicKey.fromBytes(rfcCompressed.tail))
    // the constructor only takes compressed points
    assertThrows[IllegalArgumentException](new P521PublicKey(rfcUncompressed))
  }

  it must "reject signatures with r or s out of range" in {
    val one = P521.encodeScalar(BigInt(1))
    val zero = P521.encodeScalar(BigInt(0))
    val n = P521.encodeScalar(P521.n)
    assertThrows[IllegalArgumentException](P521Signature(zero ++ one))
    assertThrows[IllegalArgumentException](P521Signature(one ++ zero))
    assertThrows[IllegalArgumentException](P521Signature(n ++ one))
    assertThrows[IllegalArgumentException](P521Signature(one ++ n))
    assertThrows[IllegalArgumentException](P521Signature(one ++ one.tail))
  }

  it must "mask the private key in toString" in {
    val privateKey = P521PrivateKey(rfcPrivateKey)
    assert(!privateKey.toString.contains(rfcPrivateKey.toHex))
  }
}
