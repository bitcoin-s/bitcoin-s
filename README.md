![Bitcoin-S logo](website/static/img/bitcoin-s-dark-logo.png)

[![Release](https://github.com/bitcoin-s/bitcoin-s/actions/workflows/release.yml/badge.svg)](https://github.com/bitcoin-s/bitcoin-s/actions/workflows/release.yml)
[![Maven Central](https://img.shields.io/maven-central/v/org.bitcoin-s/bitcoin-s-core_2.13?label=Maven%20Central)](https://mvnrepository.com/artifact/org.bitcoin-s)
[![Coverage Status](https://coveralls.io/repos/github/bitcoin-s/bitcoin-s/badge.svg?branch=master)](https://coveralls.io/github/bitcoin-s/bitcoin-s?branch=master)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

Bitcoin infrastructure for the JVM, written in Scala. You can use bitcoin-s in two ways:

- **Run the server.** A self-hosted wallet server that syncs the chain with a Neutrino light
  client (or your own `bitcoind`), manages an HD wallet and executes Discreet Log Contracts. You
  control it through a gRPC API.
- **Use the libraries.** The server is built from loosely coupled modules on Maven Central, from
  Bitcoin data structures and cryptography up to the wallet itself. Add the ones you need to your
  own application.

Documentation lives at **[bitcoin-s.org](https://bitcoin-s.org)**.

## Contents

- [Run the server](#run-the-server)
- [Use the libraries](#use-the-libraries)
- [Features](#features)
- [Build from source](#build-from-source)
- [Repository layout](#repository-layout)
- [Contributing](#contributing)
- [Getting help](#getting-help)
- [License](#license)

## Run the server

1. Download `bitcoin-s-server` and `bitcoin-s-cli-grpc` for your platform from the
   [latest release](https://github.com/bitcoin-s/bitcoin-s/releases/latest) and unzip them. Each
   zip bundles the Java runtime it needs.
2. Set a password for the API in `~/.bitcoin-s/bitcoin-s.conf`:

   ```
   bitcoin-s {
     network = mainnet # mainnet, testnet3, signet or regtest
     server.password = "change-me"
   }
   ```

3. Start the server, then talk to it from another terminal:

   ```bash
   ./bitcoin-s-server-linux-<version>/bin/bitcoin-s-server

   CLI=./bitcoin-s-cli-grpc-linux-<version>/bin/bitcoin-s-cli-grpc
   $CLI getblockcount --password change-me
   $CLI getnewaddress --password change-me
   ```

The gRPC API listens on `127.0.0.1:10000` over TLS, using a certificate the server generates at
`~/.bitcoin-s/tls.cert`. The services are plain protobuf
([`app/grpc-api/src/main/protobuf`](app/grpc-api/src/main/protobuf)), so you can generate a
client in any language.

> `bitcoin-s-cli-grpc` ships in releases after 1.9.12. Until then, build it from source with
> `sbt cliGrpc/stage`; it ends up in `app/cli-grpc/target/universal/stage/bin`.

See the [Quickstart](https://bitcoin-s.org/docs/quickstart) for the details, and the
[gRPC API](https://bitcoin-s.org/docs/applications/grpc) for every service.

Docker images of the server and the oracle server are published to Docker Hub
([`bitcoinscala/bitcoin-s-server`](https://hub.docker.com/r/bitcoinscala/bitcoin-s-server),
[`bitcoinscala/bitcoin-s-oracle-server`](https://hub.docker.com/r/bitcoinscala/bitcoin-s-oracle-server))
for every release and every merge to master.

## Use the libraries

Every module is published to Maven Central under `org.bitcoin-s`, for Scala 2.13:

```scala
libraryDependencies += "org.bitcoin-s" %% "bitcoin-s-core" % "1.9.12"
```

| Module | What it gives you |
|---|---|
| `bitcoin-s-crypto` | Keys, ECDSA and BIP 340 Schnorr signatures, MuSig, FROST, adaptor signatures |
| `bitcoin-s-core` | Transactions, scripts, addresses, HD keys, PSBTs, transaction building, the script interpreter, DLC messages |
| `bitcoin-s-secp256k1jni` | JNI bindings to libsecp256k1 |
| `bitcoin-s-chain` | Block header and compact filter validation and storage |
| `bitcoin-s-node` | The Neutrino (BIP 157/158) P2P light client |
| `bitcoin-s-wallet`, `bitcoin-s-dlc-wallet` | The HD wallet and its DLC extension |
| `bitcoin-s-dlc-oracle` | Oracle announcement and attestation signing |
| `bitcoin-s-key-manager` | BIP 39 seed storage and key derivation |
| `bitcoin-s-bitcoind-rpc`, `bitcoin-s-eclair-rpc`, `bitcoin-s-lnd-rpc` | Typed RPC clients that return bitcoin-s data structures |
| `bitcoin-s-fee-provider` | Fee rate estimates from public APIs |
| `bitcoin-s-testkit` | Fixtures and generators for testing against regtest nodes |

For example, a native SegWit address:

```scala
import org.bitcoins.core.config.MainNet
import org.bitcoins.core.protocol.Bech32Address
import org.bitcoins.core.protocol.script.P2WPKHWitnessSPKV0
import org.bitcoins.crypto.ECPrivateKey

val privKey = ECPrivateKey.freshPrivateKey
val address = Bech32Address(P2WPKHWitnessSPKV0(privKey.publicKey), MainNet)
```

[Installation](https://bitcoin-s.org/docs/getting-started) lists every module and how to use
snapshot builds of master.

## Features

- **Neutrino light client.** Sync with compact block filters from any peer that serves them, or
  use your own `bitcoind` as the backend.
- **HD wallet.** BIP 32/39/44/49/84 accounts, PSBT signing, RBF and CPFP fee bumping, address and
  UTXO tagging, rescans and backups.
- **Discreet Log Contracts.** Offer, accept, sign and execute DLCs with peers over Tor, and run
  your own oracle to attest to outcomes.
- **gRPC API.** Protobuf services for the wallet, chain, node and DLCs, over TLS with password
  authentication.
- **Cryptography.** ECDSA and Schnorr signatures, MuSig, FROST and adaptor signatures, backed by
  libsecp256k1.
- **Typed RPC clients.** Clients for `bitcoind`, Eclair and LND.

## Build from source

You need a JDK (CI uses Java 25) and [sbt](https://www.scala-sbt.org/). Clone with submodules,
since libsecp256k1 is one:

```bash
git clone --recurse-submodules https://github.com/bitcoin-s/bitcoin-s.git
cd bitcoin-s
sbt compile
```

Common tasks:

```bash
sbt appServer/stage                # the server, in app/server/target/universal/stage
sbt cliGrpc/stage                  # the gRPC CLI, in app/cli-grpc/target/universal/stage
sbt walletTest/test                # the tests of one module
sbt "coreTestJVM/testOnly *Bech32Test"
sbt scalafmtAll                    # format the code; CI checks this
sbt docs/mdoc                      # compile the docs in docs/ for the website
```

sbt project ids are the camelCase form of the module directory (`wallet-test` is `walletTest`).
`crypto`, `core`, `async-utils` and their tests also build for Scala.js, so their JVM projects
have a `JVM` suffix, such as `coreTestJVM`. Modules whose tests run against `bitcoind` or Eclair
download those binaries before `test`; before a `testOnly`, run `sbt bitcoindRpc/downloadBitcoind`
(or `eclairRpc/downloadEclair`) once yourself.

[Development setup](https://bitcoin-s.org/docs/getting-setup) has the full setup, including
Scala.js and IDE configuration.

## Repository layout

Dependencies flow downward: lower modules never depend on higher ones.

| Directory | Contents |
|---|---|
| `crypto`, `secp256k1jni` | Cryptographic primitives and the libsecp256k1 bindings |
| `core` | Bitcoin protocol data structures, serialization and the script interpreter. No I/O. |
| `app-commons`, `db-commons`, `key-manager` | Configuration, database access (Slick and Flyway), seed storage |
| `chain`, `node`, `wallet`, `dlc-wallet`, `dlc-oracle`, `dlc-node`, `fee-provider`, `tor`, `zmq`, `esplora` | The domain modules |
| `bitcoind-rpc`, `eclair-rpc`, `lnd-rpc`, `clightning-rpc` | RPC clients |
| `app/server`, `app/oracle-server` | The wallet server and the oracle server |
| `app/grpc-api`, `app/server-grpc`, `app/cli-grpc` | The gRPC protobuf definitions, the server's implementation, and the CLI |
| `testkit`, `testkit-core` | Test fixtures; each module's tests live in `<module>-test` |
| `docs`, `website` | Documentation and the [bitcoin-s.org](https://bitcoin-s.org) site |

## Contributing

Code, tests, documentation and bug reports are all welcome. Read the
[contributing guide](https://bitcoin-s.org/docs/contributing), then have a look at the
[good first issues](https://github.com/bitcoin-s/bitcoin-s/issues?q=is%3Aopen+is%3Aissue+label%3A%22good+first+issue%22).

To report a security vulnerability, follow the [security policy](https://bitcoin-s.org/docs/security)
instead of opening a public issue.

## Getting help

- [`#bitcoin-s` on the Suredbits Slack](https://join.slack.com/t/suredbits/shared_invite/zt-eavycu0x-WQL7XOakzQo8tAy7jHHZUw)
- [GitHub issues](https://github.com/bitcoin-s/bitcoin-s/issues)
- [Gitter](https://gitter.im/bitcoin-s-core)

## License

Bitcoin-S is MIT licensed; see [LICENSE](LICENSE).
