---
id: getting-started
title: Installation
---

## Server packages

Each [release](https://github.com/bitcoin-s/bitcoin-s/releases/latest) has zips of the server,
the oracle server and `bitcoin-s-cli-grpc`, the command line client for the server's
[gRPC API](applications/grpc.md), for Linux, macOS and Windows. They bundle the Java runtime they
need, so you only have to unzip them. `SHA256SUMS.asc` lists the checksums of every file, signed
by the release key.

Packages are also built for every commit to master. You can find them on the
[Release workflow](https://github.com/bitcoin-s/bitcoin-s/actions/workflows/release.yml) runs:

![The release workflow's artifacts](/img/doc-imgs/github-artifacts.png)

See the [Quickstart](quickstart.md) for running the server once you have it.

## Docker images

Images of the [server](https://hub.docker.com/r/bitcoinscala/bitcoin-s-server/tags?page=1&ordering=last_updated)
and the [oracle server](https://hub.docker.com/r/bitcoinscala/bitcoin-s-oracle-server/tags?page=1&ordering=last_updated)
are published to Docker Hub for every release and every merge to master.

## Library jars

The libraries are published to [Maven Central](https://repo1.maven.org/maven2/org/bitcoin-s/).
Add the modules you need to your `build.sbt`:

```scala
libraryDependencies += "org.bitcoin-s" %% "bitcoin-s-core" % "@STABLE_VERSION@"
```

| Artifact | Contents |
|---|---|
| `bitcoin-s-crypto` | Keys, hashes and signature schemes |
| `bitcoin-s-core` | Bitcoin protocol data structures, PSBTs, the script interpreter and DLC messages |
| `bitcoin-s-secp256k1jni` | JNI bindings to libsecp256k1, a Java artifact (`%` rather than `%%`) |
| `bitcoin-s-chain` | Block header and compact filter validation and storage |
| `bitcoin-s-node` | The Neutrino P2P light client |
| `bitcoin-s-wallet` | The HD wallet |
| `bitcoin-s-dlc-wallet` | The wallet's DLC support |
| `bitcoin-s-dlc-node` | Sending DLC messages to peers |
| `bitcoin-s-dlc-oracle` | Oracle announcements and attestations |
| `bitcoin-s-key-manager` | BIP 39 seed storage and key derivation |
| `bitcoin-s-fee-provider` | Fee rate estimates |
| `bitcoin-s-bitcoind-rpc` | Typed `bitcoind` RPC client |
| `bitcoin-s-eclair-rpc` | Typed Eclair RPC client |
| `bitcoin-s-lnd-rpc` | Typed LND gRPC client |
| `bitcoin-s-zmq` | Subscribing to `bitcoind`'s ZMQ notifications |
| `bitcoin-s-tor` | Tor support |
| `bitcoin-s-app-commons`, `bitcoin-s-db-commons` | Configuration and database code shared by the modules |
| `bitcoin-s-testkit-core`, `bitcoin-s-testkit` | Test fixtures and generators |

```scala mdoc:passthrough
val isUnstable = "@UNSTABLE_VERSION@" != "@STABLE_VERSION@"
if (isUnstable) {
    println(s"""
### Snapshots

Every merge to master is published as a snapshot. The most recent one is `@UNSTABLE_VERSION@`.
To use snapshots, add the Maven Central snapshot repository to your `build.sbt`:

    resolvers += "Central snapshots" at "https://central.sonatype.com/repository/maven-snapshots/"
""")
}
```

## Building from source

To build bitcoin-s yourself, or to work on it, see [Development setup](getting-setup.md).
