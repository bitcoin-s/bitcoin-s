---
id: adaptor-signatures
title: Adaptor Signatures
---

Bitcoin-S now has support
for [ECDSA Adaptor Signatures](https://github.com/discreetlogcontracts/dlcspecs/blob/03bf7095c2016e1ce9c9fb612920872d4456f179/ECDSA-adaptor.md).

There are four relevant functions to adaptor signatures:

* `sign` (aka encrypt)
    * This function belongs to `ECPrivateKey` and creates an adaptor signature given a message (`ByteVector`) and an
      adaptor point (`ECPublicKey`).
* `verify`
    * Verifies an adaptor signature given the signing public key, the message and the adaptor point.
* `complete` (aka decrypt)
    * This function belongs to `ECPrivateKey` and computes a valid ECDSA signature given a valid adaptor signature whose
      adaptor point is this private key's public key.
* `extract` (aka recover)
    * This function belongs to `ECPublicKey` and computes the adaptor secret (private key to this public key) given a
      valid adaptor signature for this adaptor point, and the valid ECDSA signature computed using `complete`.

The following code shows each function to do with adaptor signature usage:


```scala
// Alice generates an adaptor signature using her private key and the adaptor point
val adaptorSig = privKey.adaptorSign(adaptorPoint, msg)
// adaptorSig: org.bitcoins.crypto.ECAdaptorSignature = ECAdaptorSignature(ByteVector(162 bytes, 0x033fd92a4234206a7a64ebe1378c9b474acd382b82b1dd51a9e0d289d6daa8634b02033dfc2859900056227e662ee6b6032583bf1889a23164e8d148bacc35de8716f2c7701c2ec6a7bfe7da11cc99d048bca6342ea1fe36739ff2f5f85b79f3540d2e0dc6a7c3a88eed51bd51789e7136477ca90b549a2910f46747e929dec190f7b92396ec42ae46cd13c3a2af9f55d972bdae7d5a5acaed3e82f2acebdbc4c7fa))

// Bob verifies this adaptor signature using Alice's public key and the adaptor point
require(pubKey.adaptorVerify(msg, adaptorPoint, adaptorSig))

// Bob computes a valid ECDSA signature using the adaptorSignature, which he knows
val sig = adaptorSecret.completeAdaptorSignature(adaptorSig)
// sig: org.bitcoins.crypto.ECDigitalSignature = ECDigitalSignature(304402203fd92a4234206a7a64ebe1378c9b474acd382b82b1dd51a9e0d289d6daa8634b0220344aae0dbc60eea0d6dc42be1aeb169225968a04290fd3e9d349ac93eb9f1087)

// Anyone can validate this signature
require(pubKey.verify(msg, sig))

// Alice can compute the adaptor secret from the signatures
val secret = adaptorPoint.extractAdaptorSecret(adaptorSig, sig)
// secret: ECPrivateKey = Masked(ECPrivateKey)
require(secret == adaptorSecret)
```

## Schnorr Adaptor Signatures

Bitcoin-S also supports Schnorr Adaptor Signatures which are BIP340 compatible.

The functions are located in `AdaptorUtil`:

* `schnorrAdaptorSign`
    * Creates an adaptor signature given a private key, an adaptor point (`ECPublicKey`), and a message (`ByteVector`).
* `schnorrAdaptorVerify`
    * Verifies an adaptor signature given the signing public key (`XOnlyPubKey`), the message and the adaptor point.
* `schnorrAdaptorComplete`
    * Computes a valid Schnorr signature given a valid adaptor signature and the adaptor secret.
* `schnorrExtractSecret`
    * Computes the adaptor secret given a valid adaptor signature and the valid Schnorr signature computed using
      `schnorrAdaptorComplete`.

```scala
import org.bitcoins.crypto._

val privKey = ECPrivateKey.freshPrivateKey
// privKey: ECPrivateKey = Masked(ECPrivateKey)
val pubKey = privKey.schnorrPublicKey
// pubKey: SchnorrPublicKey = SchnorrPublicKey(363d825aae72ee51a4f6cc2abe7ab62e3056233844a7ff4b3184eb04a2fd202d)
val adaptorSecret = ECPrivateKey.freshPrivateKey
// adaptorSecret: ECPrivateKey = Masked(ECPrivateKey)
val adaptorPoint = adaptorSecret.publicKey
// adaptorPoint: ECPublicKey = ECPublicKey(026d74ff0fba781d5342a6654e2b1c762887333582e5431f95113aa3dbb1c1c948)
val msg = CryptoUtil.sha256(scodec.bits.ByteVector("Hello".getBytes)).bytes
// msg: scodec.bits.ByteVector = ByteVector(32 bytes, 0x185f8db32271fe25f561a6fc938b2e264306ec304eda518007d1764826381969)
val auxRand = scodec.bits.ByteVector.fill(32)(0x55)
// auxRand: scodec.bits.ByteVector = ByteVector(32 bytes, 0x5555555555555555555555555555555555555555555555555555555555555555)

// Alice generates an adaptor signature using her private key and the adaptor point
val adaptorSig = AdaptorUtil.schnorrAdaptorSign(privKey, adaptorPoint, msg, auxRand)
// adaptorSig: SchnorrAdaptorSignature = SchnorrAdaptorSignature(ByteVector(65 bytes, 0x02f941aef00c93d495423466155a978f84da8b8dbe3d6334243031bcfbe4553af772f9c34331a99d18a000dc4f4e9d6b179e6bb4a2869717108e9066f0a49fea2f))

// Bob verifies this adaptor signature using Alice's public key from the schnorr public key
// Note: verify uses XOnlyPubKey
require(AdaptorUtil.schnorrAdaptorVerify(adaptorSig, pubKey.toXOnly, msg, adaptorPoint))

// Bob computes a valid Schnorr signature using the adaptorSignature, which he knows
val sig = AdaptorUtil.schnorrAdaptorComplete(adaptorSecret, adaptorSig)
// sig: SchnorrDigitalSignature = SchnorrDigitalSignature(SchnorrNonce(f941aef00c93d495423466155a978f84da8b8dbe3d6334243031bcfbe4553af7),FieldElement(290fc5d12be1db52254fbe6efbfaaf30f55db754d9f015b8463e8d6ff3ae19cb),None)

// Anyone can validate this signature
require(pubKey.verify(msg, sig))

// Alice can compute the adaptor secret from the signatures
val secret = AdaptorUtil.schnorrExtractSecret(sig, adaptorSig, adaptorPoint)
// secret: ECPrivateKey = Masked(ECPrivateKey)
require(secret == adaptorSecret)
```
