---
id: intro
title: Introduction
---

Bitcoin-S is a Bitcoin toolkit for the JVM, written in Scala. You can use it in two ways:

- **Run the bitcoin-s server.** A self-hosted wallet server that keeps track of the chain with a
  Neutrino light client (or your own `bitcoind`), manages an HD wallet, and can enter into
  Discreet Log Contracts. You drive it through its [gRPC API](applications/grpc.md), from
  `bitcoin-s-cli-grpc` or a client generated in any language.
- **Use the libraries.** The server is built from a set of loosely coupled libraries that you can
  add to your own JVM application, from Bitcoin data structures and cryptography up to the
  wallet itself and typed clients for `bitcoind` and Lightning nodes.

## Running the server

The server bundles the chain, node, wallet and DLC modules into one application:

- **Light client sync.** Sync with [compact block filters](node/node.md) (BIP 157/158) from a
  peer, or point it at your own [bitcoind](config/configuration.md).
- **HD wallet.** BIP 32/39/44/49/84 accounts, [address and UTXO tagging](wallet/address-tagging.md),
  PSBT signing, RBF and CPFP fee bumping, [rescans](wallet/wallet-rescan.md) and
  [backups](wallet/backups.md).
- **Discreet Log Contracts.** Create, accept, sign and execute [DLCs](wallet/dlc.md) with
  peers, over [Tor](tor/tor.md) if you like, using attestations from an
  [oracle](oracle/oracle-server.md).
- **gRPC API.** Typed [protobuf services](applications/grpc.md) for the wallet, chain, node and
  DLCs, served over TLS, with `bitcoin-s-cli-grpc` as a ready-made client.

Start with the [Quickstart](quickstart.md) to get a server running.

## Using the libraries

Every module is published to Maven Central under the `org.bitcoin-s` organization, so you only
pull in what you need. See [Installation](getting-started.md) for the full list.

| Module | What it gives you |
|---|---|
| [`bitcoin-s-crypto`](crypto/crypto-intro.md) | Keys, ECDSA and Schnorr signatures, [MuSig](crypto/musig.md), [FROST](crypto/frost.md), [adaptor signatures](crypto/adaptor-signatures.md) |
| [`bitcoin-s-core`](core/core-intro.md) | Transactions, scripts, [addresses](core/addresses.md), [HD keys](core/hd-keys.md), [PSBTs](core/psbts.md), [transaction building](core/txbuilder.md), the script interpreter, DLC messages |
| [`bitcoin-s-chain`](chain/chain.md) | Block header and compact filter validation and storage |
| [`bitcoin-s-node`](node/node.md) | The Neutrino P2P light client |
| [`bitcoin-s-wallet`](wallet/wallet.md), `bitcoin-s-dlc-wallet` | The HD wallet and its DLC extension |
| [`bitcoin-s-dlc-oracle`](oracle/oracle-server.md) | Oracle announcement and attestation signing |
| [`bitcoin-s-bitcoind-rpc`](rpc/bitcoind.md), [`bitcoin-s-eclair-rpc`](rpc/eclair.md), [`bitcoin-s-lnd-rpc`](rpc/lnd.md) | Typed RPC clients that return bitcoin-s data structures |
| [`bitcoin-s-key-manager`](key-manager/key-manager.md) | BIP 39 seed storage and key derivation |
| [`bitcoin-s-fee-provider`](fee-provider/fee-provider.md) | Fee rate estimates from public APIs |
| [`bitcoin-s-testkit`](testkit/testkit.md) | Fixtures and generators for testing against regtest nodes |

For example, with `bitcoin-s-core` on your classpath, this makes a native SegWit address:

```scala
import org.bitcoins.core.config.MainNet
import org.bitcoins.core.protocol.Bech32Address
import org.bitcoins.core.protocol.script.P2WPKHWitnessSPKV0
import org.bitcoins.crypto.ECPrivateKey

val privKey = ECPrivateKey.freshPrivateKey
// privKey: ECPrivateKey = Masked(ECPrivateKey)
val spk = P2WPKHWitnessSPKV0(privKey.publicKey)
// spk: P2WPKHWitnessSPKV0 = wpkh(fee7b6a9f86df5b5d25b427ed96a5bc26cf33379)
val address = Bech32Address(spk, MainNet)
// address: Bech32Address = bc1qlmnmd20cdh6mt5jmgfldj6jmcfk0xvmepvxc7v
```

## Getting help

Ask in [GitHub Discussions](https://github.com/bitcoin-s/bitcoin-s/discussions), or
[open an issue](https://github.com/bitcoin-s/bitcoin-s/issues) if you found a bug.
