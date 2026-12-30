# 1.10.0

This release is backwards incompatible with the 1.9.x series of bitcoin-s.

- The app server and the oracle server now always authenticate RPC requests. If you don't configure
  `bitcoin-s.server.password` (or `bitcoin-s.oracle.password`), the server generates a random password at startup and
  writes it to a cookie file in the datadir, like Bitcoin Core does.
- The gRPC server is served over TLS by default.
- Chain API types moved from `chain` into `core`, and `BlockHeader.difficulty` was renamed to `BlockHeader.target`.
- Support for bitcoind v28 was removed.
- The Electron GUI release was removed.

## Looking ahead to 2.x

- bitcoin-s will move to Scala 3.
- The JSON RPC server will be removed in favor of the gRPC API. If you use the JSON RPC or `bitcoin-s-cli`, we
  recommend moving to gRPC and `bitcoin-s-cli-grpc`, both available in this release.

See the individual module sections for more information on lower level updates to the codebase.

Want to get started quickly? See our `docker-compose.yml`
file. [See instructions here](https://github.com/bitcoin-s/bitcoin-s/#docker)

# Executive Summary

This release

- Adds a gRPC API for the app server, covering the common, chain, node, core, wallet and DLC wallet routes, and
  ships `bitcoin-s-cli-grpc` with a bundled JRE to use it
- Serves gRPC over TLS by default, with a self-signed certificate generated on first start
- Always authenticates RPC requests, with Bitcoin Core style cookie authentication when no password is configured
- Fixes dozens of security findings in `crypto` and `core`: P2P message parsing, transaction/TLV parsing, the script
  interpreter, sighash/taproot signature checking, merkle/consensus checks, PSBT parsing and BIP32 seeds
- Upgrades to pekko 2.0 and pekko-grpc 2.0
- Adds support for bitcoind v31 and removes support for v28
- Makes the neutrino node faster to find peers: TCP connections time out after 5 seconds, a search that finds no
  peers is retried after 1 second, and the hardcoded peer list is refreshed from Bitcoin Core
- Moves the website to Docusaurus 3 and redesigns it around the gRPC API and the libraries

## Running bitcoin-s

If you want to run the standalone server binary, after verifying gpg signatures, you
can `unzip bitcoin-s-server-1.10.0.zip` and then run it with `chmod +x ./bin/bitcoin-s-server && ./bin/bitcoin-s-server`
to start the node. You will need to
configure the node properly first, you can find example
configurations [here](https://bitcoin-s.org/docs/config/configuration#example-configuration-file).

You can then unzip the `bitcoin-s-cli-grpc-1.10.0.zip` folder and start using `bitcoin-s-cli-grpc` like this.
It reads the password from the server's cookie file, `~/.bitcoin-s/.cookie`, unless you pass `--password`.

```bashrc
./bin/bitcoin-s-cli-grpc --help
```

For more information on what commands `bitcoin-s-cli-grpc` supports check the documentation, here is where to
start: https://bitcoin-s.org/docs/next/applications/grpc

`bitcoin-s-cli`, which talks to the JSON RPC server, is still released as `bitcoin-s-cli-1.10.0.zip`.

## Verifying signatures

This release is signed with [Chris's signing key](https://bitcoin-s.org/docs/next/security#disclosure) with
fingerprint `9234F4D6AF47C71B741A390F8976CA0AF71A7A2A`

To do the verification, first hash the executable using `sha256sum`. You should check that the result is listed in
the `SHA256SUMS.asc` file next to its file name. After doing that you can use `gpg --verify` to authenticate the
signature.

Example:

```
$ gpg -d SHA256SUMS.asc > SHA256SUMS.stripped
gpg: Signature made Mon 18 Apr 2022 02:19:54 PM CDT
gpg:                using RSA key 9234F4D6AF47C71B741A390F8976CA0AF71A7A2A
gpg: Good signature from "Chris Stewart <stewart.chris1234@gmail.com>" [ultimate]

$ sha256sum -c SHA256SUMS.stripped

```

### Website

https://bitcoin-s.org/

### Releases

https://repo1.maven.org/maven2/org/bitcoin-s/

### Snapshot releases

https://central.sonatype.com/repository/maven-snapshots/

# Modules

## app commons

`RpcCookie` writes, reads and deletes the RPC cookie file shared by the servers and the CLIs.
JSON models used by both the server and the CLIs moved here from the app server.

52e27e1d583 Always authenticate RPC requests, with cookie auth when no password is configured (#6663)
971ed482b0e refactor: Move ServeJsonModels to app-commons (#6355)

## App server

This release adds a gRPC server alongside the JSON RPC server. It listens on `127.0.0.1:10000` by default,
configured with `bitcoin-s.server.grpc.port` and `bitcoin-s.server.grpc.bind`, and is served over TLS by default
(`bitcoin-s.server.grpc.tls.enabled`). If there is no certificate in the datadir, a self-signed `tls.cert` and
`tls.key` are generated on startup.

Requests to both servers are always authenticated. If `bitcoin-s.server.password` is empty, the server writes a
random password to `~/.bitcoin-s/.cookie` (`~/.bitcoin-s/.oracle_cookie` for the oracle server), readable only by its
owner, and deletes it when it stops. The server and oracle server now exit when startup fails.

The wallet loader was reworked: the loaded wallet is tracked as a single `WalletSession`, and each wallet session gets
its own node callback stream.

52e27e1d583 Always authenticate RPC requests, with cookie auth when no password is configured (#6663)
e003036047b Exit the server and oracle server when startup fails (#6662)
c8ed246543b Serve gRPC over TLS by default (#6634)
b3b9a5d34fb Add bitcoin-s.server.grpc.port and bitcoin-s.server.grpc.bind (#6637)
ef586d2a807 Add DLC wallet gRPC endpoints and cli-grpc support (#6653)
f737d289bb3 Add CoreRoutes gRPC endpoints and cli-grpc support (#6652)
3ec0f8cc93b Add WalletRoutes gRPC endpoints and cli-grpc command parity (#6359)
82e1f2f910d feat: Add DLC gRPC routes and gRPC CLI client (#6354)
6f8bb31f0f4 Implement NodeRoutes in gRPC (#6352)
efa18ee6fe8 cliGrpc: serverGrpc: Implement chain routes in gRPC (#6348)
3891d9cbe1b Add password-based authentication to bitcoin-s gRPC server and CLI (#6334)
ad7280f97c0 Implement gRPC server module for CommonRoutes endpoints (#6307)
f7c191d2b4b Split the gRPC protos and client helpers into a grpcApi module (#6659)
3a186e9cf88 Compute `getblockheader` `mediantime` from header ancestry instead of header timestamp (#6363)
0e7a1bcdc25 Confirm pending utxos when zmq delivers later blocks (#6648)
7785fc0b837 Fix bitcoind block polling dropping heights past the queue buffer (#6630)
e753117f7ef Serialize ZMQ wallet callback processing (#6476)
bddf13eeb45 Don't wrap neutrino wallet callbacks in two stream managers (#6642)
ad1d29cf8d0 Give each wallet session its own node callback stream (#6643)
c26004d34eb Bind wallet callbacks to the loader instead of to each loaded wallet (#6623)
d297a7a79e0 Pass the last loaded wallet store to the wallet loader (#6633)
8450a672c82 Move wallet session lifecycle from DLCWalletLoaderApi to WalletSession (#6632)
5ae8ca5cac1 Track the loaded wallet as a single WalletSession in DLCWalletLoaderApi (#6622)
5ff9087511d Add WalletLoaderApi to core (#6649)

## bitcoind rpc

This release adds support for bitcoind v31 and removes support for v28, which is EOL. Supported versions are
v29.5, v30.5 and v31.3.

b5c31a6524d Implement bitcoind-rpc v31 (#6288)
8c2116bba01 Remove v28 bitcoind RPC support (EOL) (#6290)
5594b3f45ca Bump bitcoind minor versions to 29.5, 30.5, 31.3 (#6613)
018252b080a Bump bitcoind minor versions to 29.4, 30.3, 31.1 (#6419)

## Build

This release upgrades to pekko 2.0, pekko-grpc 2.0 and scalapb 1.0.0-alpha.8, and stops releasing the Electron GUI.

b957c30e4ed Upgrade to pekko 2.0, pekko-grpc 2.0, scalapb 1.0.0-alpha.8 (#6611)
7abcf22c682 Ship bitcoin-s-cli-grpc in releases with a bundled JRE (#6658)
81959ca78ea Remove electron release job and docs (#6615)
bfa1129a5ee Use dotted withSources().withJavadoc() so project/Deps.scala compiles on sbt 2.x (#6651)
aac4973073f build: Pull over more scala3 syntax from #5713 (#6272)
6a50f198531 ci: consolidate macOS PR workflows from 3 jobs to 2 (#6619)
634c4cc4cde ci: cut CI minutes on PR workflows (#6616)
e74912b0cab Fix recurring Release and Dependabot CI failures (#6475)
4524926379c Add dependabot (#6437)
90b55b2d462 Fix stale CI dependency cache keys in GitHub Actions workflows (#6438)
ab627483881 Bump github actions deps (#6420)
0991c5c9573 Bump actions/setup-java from 5 to 6 in the github-actions group (#6464)
18cfbf82084 ci: Update copilot instructions to always rebase onto master rather than merge master into it's feature branches (#6347)
c1caf999701 Add initial CLAUDE.md (#6414)

## chain

The chain API types (`ChainApi` and friends) moved into `core`, and a `TipValidationApi` was introduced.
Median time past is now computed from header ancestry, including near genesis.

64f07c3131c refactor(core): move chain API types into core and introduce TipValidationApi (#6364)
4daa584e856 feat(chain-api): add `getBlockchainFrom` methods to `ChainApi` (#6365)
52934cd92da feat(chain): add Blockchain.getMedianTimePast(header) overload with targeted test coverage (#6368)

## cli

`bitcoin-s-cli` uses `--password` if given, otherwise the password in the server's cookie file. The new
`--rpccookiefile` option overrides the cookie's location.

52e27e1d583 Always authenticate RPC requests, with cookie auth when no password is configured (#6663)

## cli grpc

This release adds `bitcoin-s-cli-grpc`, a command line client for the gRPC server. It supports the same commands as
`bitcoin-s-cli`, authenticates with `--password` or the cookie file, and trusts the server's certificate with
`--tlscert`.

4c3067818ba cliGrpc: Implement bitcoin-s-cli-grpc (#6329)
fa997cdc575 Refactor `cli-grpc` argument parsing to use scopt (#6331)
0e62f11a15d cliGrpc: Refactor cliGrpc to use both the cli command line argument parser, and the CliCommand ADTs (#6345)

## clightning rpc

## Core

This release fixes a large set of security findings in `core`, covering P2P message parsing, transaction and TLV
parsing, the script interpreter, sighash and taproot signature checking, merkle/consensus checks and PSBT parsing.

`BlockHeader.difficulty` was renamed to `BlockHeader.target`, and segwit v0 witnesses now require compressed public
keys.

270daa06731 Fix P2P message parsing security findings (7 bugs, 1 commit per bug) (#6458)
20dbaba1eb6 core: fix 8 transaction/TLV parsing security findings (#6459)
f70e92dcd66 core: fix 8 script interpreter findings in locktime/arithmetic/stack opcodes (#6457)
3810d0abd1e core: fix 12 sighash/taproot signature-checking security findings (#6460)
d2f82276c71 core: fix 6 merkle/consensus security findings (#6461)
97d502f5e81 Fix PSBT map-parsing desync when a record's value doesn't re-serialize byte-identically (#6415)
26087211b2d Enforce BIP32 seed length invariants in master key generation (#6416)
cb98cb4e312 core: require compressed public keys when building segwit v0 witnesses (#6531)
d36ce01363b Compute median time past near genesis over existing ancestors (#6534)
1c352d0a304 core: Refactor BlockHeader.difficulty -> BlockHeader.target (#6361)
cfab6ee65b9 Pick random ports below the OS ephemeral ranges (#6631)

## Crypto

This release fixes 8 lax or unsafe parsing findings in `crypto`, and grinds for low R by the R value, as Bitcoin Core
does.

0bdc0b52229 crypto: fix 8 lax/unsafe parsing findings in the crypto module (#6453)
86a5aa1bf27 Grind for low R by the R value, as Bitcoin Core does (#6533)

## db commons

The new `bitcoin-s.node.connect-timeout` setting (5 seconds by default) bounds how long we wait for a TCP connection
to a peer.

8d67e339b4b Time out peer connections after 5 seconds and refresh the hardcoded peer list (#6671)
754e3cec4cd Fix flyway.clean() not removing tables in SQLite databases (#6303)
694ef231763 dbCommons: Cleanup noisy INFO log (#6332)

## DLC node

## DLC Oracle

The oracle server always authenticates RPC requests. Without `bitcoin-s.oracle.password` it writes its password to
`~/.bitcoin-s/.oracle_cookie`.

52e27e1d583 Always authenticate RPC requests, with cookie auth when no password is configured (#6663)

## DLC Server

## DLC wallet

## Eclair rpc

a16d18134da Bump lnd to v0.21.8-beta and eclair to v0.14.7 (#6620)

## gui

The Electron GUI is no longer released.

81959ca78ea Remove electron release job and docs (#6615)

## fee rate

## keymanager

## Lnd rpc

a16d18134da Bump lnd to v0.21.8-beta and eclair to v0.14.7 (#6620)

## node

This release makes the neutrino node faster to find peers. TCP connections to peers time out after 5 seconds
(`bitcoin-s.node.connect-timeout`) instead of waiting for the OS, the hardcoded peer list is refreshed from Bitcoin
Core's `contrib/seeds/nodes_main.txt`, and peers we can't reach (I2P, CJDNS, and onion without Tor) are skipped.
When a search for peers connects to none of the peers it tried, the node searches again after 1 second instead of
waiting for the next health check a minute later. Candidate peers no longer each build a `PeerConnection`.

Callback queues now wait for space instead of dropping elements.

21be16a4f68 Search for peers again right away when a search connects to nobody (#6673)
8d67e339b4b Time out peer connections after 5 seconds and refresh the hardcoded peer list (#6671)
51bc6a54c4b Don't build a PeerConnection for every candidate peer (#6639)
d73d75d34bb Wait for space in callback queues instead of dropping elements (#6640)
f9c31cbb58d Use BoundedSourceQueue directly in callback stream managers (#6614)
e2d09874dba Fix infinite recursion when adding two callback stream managers (#6641)

## wallet

e2d09874dba Fix infinite recursion when adding two callback stream managers (#6641)

## scripts

## testkit-core

## testkit

This release runs the gRPC tests against a real chain, node, DLC node and wallet, and fixes several CI flakes.

9277c170c2f Run gRPC tests against a real DLCNode and wallet (#6612)
559601bb98a Refactor ServerGrpc test fixtures to run against a real chain/node rather than mock (#6360)
4c64a89f58f testkit: Remove ChainDbUnitTest to fix bug where we weren't testing chain tests against postgres database (#6302)
e67a41bcb8e tesktit: Bump default postgres container image to postgres:18-alpine (#6382)
9233d9327ae Bind in-JVM test servers to port 0 (#6629)
3a69974ebab Fix two CI flakes: bitcoind startup hang and server port collisions (#6627)
fdebe083277 Don't abort lnd test suites when lnd is already gone at teardown (#6628)
a89708cb4fe Fix testkit zmq queue race causing chain MTP flake (#6490)
b3215f455b4 Wait for the RescanComplete notification in WebsocketTests (#6650)
82393f486cb test: cover chain commands in grpc cli tests (#6349)
d7f88de3e31 Add bitcoinWalletName as parameter to LndRpcTestUtil methods (#6298)

## tor

## Website / Deps

The website moved from Docusaurus 1 to Docusaurus 3 and was redesigned around the gRPC API and the libraries.
`docker-compose.yml` now runs the server for use over gRPC.

6903a4b0f64 Migrate the website from Docusaurus 1 to Docusaurus 3 (#6656)
6af2db68d30 Redesign the website around the gRPC API and the libraries (#6657)
391414ea567 Restructure the README around the server and the libraries (#6660)
f7a527616e4 Document the gRPC server and bitcoin-s-cli-grpc (#6655)
d5b6fad839e Make docker compose run the server for use over gRPC (#6661)
afba227d2b0 Pin docusaurusVersion to V1 to fix docs/publishWebsite (#6421)
2e09884663b docs: fix DLC source file links (#6675)
c5f1ebc5a04 docs: fix broken sbt setup link (#6609)
f543ccfe345 Bump flyway to 13.4.0 (#6469)
be548da9ff6 Update pekko-actor, pekko-discovery, ... to 2.1.0 (#6674)
22d1fa0301d Update zstd-jni to 1.6.0-3 (#6672)
18de3c5a8ea Update sbt-bloop to 2.1.5 (#6664)
ab0fe0c2771 Update flyway-core, ... to 13.15.0 (#6668)
c9d544ec2f9 Update micrometer-core to 1.18.1 (#6666)
fcdc227505d Update client3:core, ... to 3.11.1 (#6669)
10c65a25947 Update reactor-core to 3.9.1 (#6667)
87e8b6532f5 Update logback-classic to 1.6.10 (#6665)
1b2b824994d Update scalapb-runtime to 1.0.0 (#6646)
1dfdb13e611 Update xz to 1.13 (#6647)
79975757a90 Update jackson-dataformat-toml to 2.23.1 (#6644)
776dddacf36 Update zstd-jni to 1.6.0-2 (#6645)
13327a3be71 Update flyway-core, ... to 13.14.0 (#6638)
1883981e971 Update sbt-scoverage to 2.4.5 (#6625)
8767db70ed7 Update netty-buffer to 4.2.22.Final (#6624)
d2babd43a24 Update sqlite-jdbc to 3.55.0.0 (#6626)
50e218e6c7c Update micrometer-core to 1.18.0 (#6605)
050593456bb Update sbt-mdoc to 2.10.0 (#6608)
ef9b2cca39f Bump @babel/plugin-transform-modules-systemjs in /website (#6618)
a218e0ecf03 Bump websocket-driver from 0.7.5 to 0.8.3 in /website (#6617)
6f7173ed3f3 Update sbt, scripted-plugin to 1.13.2 (#6610)
b98e4cb2f48 Update sbt-bloop to 2.1.4 (#6606)
c4a95955aca Update sbt-mdoc to 2.9.3 (#6602)
92ee6d874d2 Update sbt-git to 3.0.0 (#6587)
bcab3b317aa Update blockhound to 1.0.19.RELEASE (#6590)
97cd38777c6 Update zstd-jni to 1.6.0-1 (#6603)
5b5c6e875a5 Update scala-java-time to 2.11.0 (#6582)
d3fc2817d08 Update sbt-scalajs, scalajs-compiler, ... to 1.23.0 (#6593)
7fdbb7cd098 Update sbt-api-mappings to 3.1.1 (#6604)
d7a8331c168 Update logback-classic to 1.6.8 (#6585)
f4d87d6872b Update micrometer-core to 1.17.3 (#6588)
2214be8a7d0 Update conscrypt-openjdk-uber to 2.10.0 (#6596)
d58f817c68a Update postgresql to 42.7.15 (#6597)
e4fa6bb4912 Update reactor-core to 3.9.0 (#6600)
ad20f3d14cf Update zstd-jni to 1.5.7-29 (#6599)
a928f388b51 Update reactor-core to 3.8.9 (#6589)
1ee07c52783 Update sbt-buildinfo to 0.14.0 (#6586)
da6a85050f3 Update netty-buffer to 4.2.21.Final (#6583)
33d6c277a04 Update zstd-jni to 1.5.7-28 (#6581)
10bde2ec3d9 Update flyway-core, ... to 13.13.0 (#6592)
7d7e8f702d5 Update sbt-native-image to 0.7.0 (#6595)
f4ad7c98174 Update flyway-core, ... to 13.12.2 (#6577)
0baeb7181db Update jackson-dataformat-toml to 2.23.0 (#6572)
3cd4cff1544 Update bcpkix-jdk18on, bcprov-jdk18on to 1.87 (#6574)
e3e459a8e2c Update scala-java-time to 2.10.0 (#6575)
d4c6b0bd5ac Update clightning to 26.06.10, add Ubuntu 26.04 support (#6578)
8e86ef2c0f3 Update zstd-jni to 1.5.7-26 (#6573)
0f7a2d6119f Update guava to 33.8.0-jre (#6563)
157d69e7226 Update netty-buffer to 4.2.20.Final (#6564)
df7dde66779 Update conscrypt-openjdk-uber to 2.9.0 (#6566)
8d2e6f7dea8 Update flyway-core, ... to 13.12.1 (#6567)
3025caab597 Update scalamock-scalatest to 7.6.3 (#6568)
8aa49426d32 Update typesafe:config to 1.4.10 (#6569)
fd0c9dda0e5 Bump qs from 6.15.0 to 6.17.1 in /website (#6571)
5295172cbef Bump lodash from 4.17.23 to 4.18.1 in /website (#6565)
218f19403f3 Update scala-java-time to 2.9.0 (#6554)
9047553691d Update sbt-bloop to 2.1.3 (#6557)
07030ef642f Update scalamock-scalatest to 7.6.2 (#6560)
d87335bd8b2 Bump undici from 7.30.0 to 7.30.1 in /website (#6562)
66adef03fb2 Update sqlite-jdbc to 3.54.1.0 (#6561)
e60412c6760 Update zstd-jni to 1.5.7-25 (#6553)
2bbe97d76a5 Update flyway-core, ... to 13.12.0 (#6558)
94606b31264 Update micrometer-core to 1.17.2 (#6544)
d29de7604bc Update scalamock to 7.6.0 (#6506)
5bfaf009e10 Update reactor-core to 3.8.8 (#6545)
8b97c7c7647 Update brotli4j to 1.24.0 (#6550)
8a37273c1b2 Update blockhound to 1.0.18.RELEASE (#6546)
81e13669284 Update conscrypt-openjdk-uber to 2.8.0 (#6547)
840253aa7b8 Update logback-classic to 1.6.6 (#6552)
046e9b151c4 Update sbt, scripted-plugin to 1.13.1 (#6555)
b0e3cf665d5 Update gson to 2.15.0 (#6551)
eb8686e7f3d Update scala-java-time to 2.8.0 (#6541)
4bda1f65014 Update zstd-jni to 1.5.7-24 (#6540)
b345699b03c Update flyway-core, ... to 13.10.3 (#6538)
af002f0680b Update pekko-http, pekko-http-testkit to 1.4.2 (#6537)
7003b1df934 Bump proxy-addr from 2.0.7 to 2.0.8 in /website (#6536)
adbcd20e595 Update jackson-dataformat-toml to 2.22.4 (#6539)
8d0744853de Update flyway-core, ... to 13.10.0 (#6529)
727f1acbe9c Update monix-execution to 3.5.2 (#6528)
ffdb069d586 Update postgresql to 42.7.14 (#6530)
8d79fae9eb0 Update pekko-http, pekko-http-testkit to 1.4.1 (#6525)
c8ad0c2f210 Update zstd-jni to 1.5.7-22 (#6526)
c8cd1a11041 Update sbt-native-packager to 1.13.0 (#6527)
b5ba3a2dd20 Update netty-buffer to 4.2.19.Final (#6524)
bee81968b20 Update scopt to 4.2.0 (#6522)
49ab568d3cf Update pekko-actor, pekko-discovery, ... to 1.7.1 (#6520)
b7ecd14ab13 Update flyway-core, ... to 13.9.0 (#6518)
b1405b23e55 Update bcpkix-jdk18on, bcprov-jdk18on to 1.86 (#6497)
4cfa46e5b6e Update scalapb-runtime to 0.11.21 (#6523)
85ee1b3a58e Update logback-classic to 1.6.5 (#6517)
31da72729c7 Bump undici from 7.29.0 to 7.30.0 in /website (#6516)
9b152b7d49c Bump brace-expansion from 1.1.18 to 1.1.21 in /website (#6515)
969f9939fbf Bump baseline-browser-mapping from 2.10.8 to 2.11.21 in /website (#6496)
62b26045077 Update sbt-buildinfo to 0.13.2 (#6498)
ead8651e7b6 Update jackson-dataformat-toml to 2.22.3 (#6499)
923a428177e Update sbt-api-mappings to 3.1.0 (#6503)
82a140f7925 Update slf4j-api to 2.0.20 (#6509)
d9355e2b536 Update guava to 33.7.2-jre (#6513)
7f56ff7ecd8 Update sbt-native-packager to 1.12.0 (#6501)
1156c86ca59 Update waffle-jna to 3.7.0 (#6502)
8b7a352f0ce Update logback-classic to 1.6.4 (#6510)
a7630c4d869 Update flyway-core, ... to 13.8.1 (#6514)
6eb23d6374c Update flyway-core, ... to 13.5.0 (#6486)
f467112bc06 Update ant to 1.10.18 (#6492)
e0a155a631b Update sbt-git to 2.2.0 (#6493)
2236274eb80 Update netty-buffer to 4.2.18.Final (#6494)
e844a411488 Update sbt-mdoc to 2.9.2 (#6488)
6e0d7391896 Update slf4j-api to 2.0.19 (#6489)
56de680b95d Update conscrypt-openjdk-uber to 2.7.0 (#6485)
10b42819b3d Update jackson-dataformat-toml to 2.22.2 (#6483)
a9a938d6be5 Update junixsocket-core to 2.11.1 (#6484)
747148fad08 Update jackson-dataformat-toml to 2.17.3 (#6477)
ceb530423eb Update zstd-jni to 1.5.7-16 (#6478)
f95a325944e Update metrics-core, metrics-healthchecks, ... to 4.2.40 (#6479)
0dd38f20795 Update scalacheck to 1.20.0 (#6482)
876c05c3134 Update metrics-core to 5.0.8 (#6480)
01c1646f640 Bump websocket-driver from 0.7.4 to 0.7.5 in /website (#6471)
354f9a352b8 Bump @babel/core from 7.29.0 to 7.29.7 in /website (#6472)
66d03883bd0 Bump brace-expansion from 1.1.12 to 1.1.18 in /website (#6470)
bcdfb8bbb39 Update sbt-ci-release to 1.12.1 (#6447)
c16236e1226 Bump js-yaml from 3.14.2 to 3.15.2 in /website (#6467)
cc4dbb941e7 Update flyway-core, ... to 11.8.2 (#5994)
2992ff7051e Bump undici from 7.24.4 to 7.29.0 in /website (#6468)
3c872a24cdf Update logback-classic to 1.6.3 (#6443)
81e6d411c84 Update sbt-assembly to 2.5.0 (#6465)
037c62c62e4 Update monix-execution to 3.5.0 (#6462)
1bb900edd20 Update sqlite-jdbc to 3.53.4.0 (#6466)
727a12a07f3 Update junixsocket-core to 2.11.0 (#6440)
35c23d705d0 Update sbt-bloop to 2.1.2 (#6455)
42d963b1916 Update sbt-assembly to 2.4.2 (#6444)
f9b2c5f1764 Update zstd-jni to 1.5.7-15 (#6445)
bc948c84e1b Update reactor-core to 3.8.7 (#6449)
57f2568e456 Update conscrypt-openjdk-uber to 2.6.3 (#6451)
bc40d80a3df Update sbt, scripted-plugin to 1.13.0 (#6452)
497cb568f89 Update pekko-actor, pekko-discovery, ... to 1.7.0 (#6450)
ea5a05dd649 Update guava to 33.7.1-jre (#6446)
3a408b18b89 Update micrometer-core to 1.17.1 (#6448)
9302b0c8fc7 Update sbt-scalajs-crossproject to 1.4.0 (#6442)
23a1cd8f529 Update scalacheck-1-18 to 3.2.20.0 (#6436)
c25dcd4efbe Update compress-lzf to 1.2.1 (#6428)
c4e4a18ba24 Update zstd-jni to 1.5.7-13 (#6434)
6c0b7dce43a Update netty-buffer to 4.2.17.Final (#6429)
c91cbe9968f Update scalacheck-1-17 to 3.2.19.0 (#6431)
d81c883f5d8 Update sbt, scripted-plugin to 1.12.15 (#6433)
6877f1d21b2 Update logback-classic to 1.6.1 (#6425)
4f755aa251d Update pekko-http, pekko-http-testkit to 1.4.0 (#6424)
5b8bb652fb6 Update zstd-jni to 1.5.7-12 (#6426)
7d20f3c3bd0 Update logback-classic to 1.6.0 (#6422)
1969180110a Update sbt-assembly to 2.4.1 (#6423)
e863f9dc31d Update commons-logging to 1.4.0 (#6391)
1a0f1b0a526 Update sqlite-jdbc to 3.53.2.1 (#6413)
89f322244fc Update sbt-mdoc to 2.9.1 (#6409)
d6221cdf37e Update sbt-scalafmt to 2.6.2 (#6410)
32787b79dfb Update sbt, scripted-plugin to 1.12.14 (#6408)
20d78c2658f Update bcpkix-jdk18on, bcprov-jdk18on to 1.85 (#6405)
311659e25a7 Update conscrypt-openjdk-uber to 2.6.1 (#6406)
55932a321e8 Update blockhound to 1.0.17.RELEASE (#6381)
17e086485f9 Update micrometer-core to 1.17.0 (#6383)
6b2151e6c21 Update conscrypt-openjdk-uber to 2.6.0 (#6404)
d34ebc1860c Update logback-classic to 1.5.38 (#6403)
8d383dd4619 Update sbt-bloop to 2.1.1 (#6399)
1a70897f43c Update netty-buffer to 4.2.16.Final (#6401)
bab1891397a Update postgresql to 42.7.13 (#6402)
3d3cddf179c Update log4j-api to 2.26.1 (#6398)
f277154c20b Update postgresql to 42.7.12 (#6396)
6b00a0b5fa8 Update logback-classic to 1.5.37 (#6395)
98da4f7641d Update logback-classic to 1.5.35 (#6394)
3515dc2e4a1 Update sbt-scalajs, scalajs-compiler, ... to 1.22.0 (#6392)
dbb309c93d1 Update sbt, scripted-plugin to 1.12.13 (#6393)
3b6f2f40d8c Update sbt-api-mappings to 3.0.3 (#6385)
bb2fe1cfb6a Update zstd-jni to 1.5.7-11 (#6384)
9bdefe512a4 Update scala-java-time to 2.7.0 (#6386)
d96d075fa71 Update jna to 5.19.1 (#6387)
3f58e9377e9 Update sbt-native-image to 0.5.0 (#6389)
919929dc244 Update sbt, scripted-plugin to 1.12.12 (#6388)
affb575b6e7 Update reactor-core to 3.8.6 (#6380)
86ba14fc528 Update micrometer-core to 1.16.6 (#6379)
0b0ed02af1c Update sqlite-jdbc to 3.53.2.0 (#6378)
8e709764a52 Update jna to 5.19.0 (#6377)
fc22a155e16 Update typesafe:config to 1.4.9 (#6376)
2e247241b84 Update zstd-jni to 1.5.7-10 (#6375)
fb68db03a6a Update netty-buffer to 4.2.15.Final (#6374)
864b66d9780 Update logback-classic to 1.5.34 (#6373)
c696cb97e45 Update sbt-bloop to 2.1.0 (#6371)
cb7da50ad5e Update metrics-core to 5.0.7 (#6367)
615c1c9e239 Update metrics-core, metrics-healthchecks, ... to 4.2.39 (#6366)
940c4570ec2 Update zstd-jni to 1.5.7-9 (#6356)
62dcc627dc5 Update netty-buffer to 4.2.14.Final (#6357)
0e9741e53a9 Update micrometer-core to 1.16.5 (#6336)
b4b469c15e1 Update netty-buffer to 4.2.13.Final (#6337)
36d87771989 Update reactor-core to 3.8.5 (#6338)
da8bb87692a Update slf4j-api to 2.0.18 (#6341)
982b4646a12 Update annotations to 26.1.0 (#6340)
3aad8505cf2 Update log4j-api to 2.26.0 (#6339)
ca1d80f1b91 Update context-propagation to 1.2.1 (#6335)
4d55b3f94bb Update jboss-modules to 2.3.0 (#6325)
7a4e0036e9a Update annotations to 26.0.2-1 (#6326)
b2cafc19063 Update netty-buffer to 4.1.133.Final (#6319)
3a0a0ae7e2c Update commons-logging to 1.3.6 (#6316)
a36c4cef832 Update protobuf-javanano to 3.1.0 (#6314)
e53ae5230b7 Update context-propagation to 1.1.4 (#6317)
96825b4b5cf Update zstd-jni to 1.5.7-8 (#6313)
8c7e9220ea4 Update micrometer-core to 1.14.14 (#6318)
719d945474d Update reactor-core to 3.7.18 (#6320)
8a5217bc270 Update npn-api to 8.1.2.v20120308 (#6323)
aad47f47935 Update jboss-marshalling to 2.3.0 (#6324)
cc490c6a475 Update lz4-java to 1.8.1 (#6327)
ccd43068fd9 Update sbt-scalafmt to 2.6.1 (#6328)
397dad54840 Update log4j-api to 2.25.4 (#6322)
0e67014bbbd Update blockhound to 1.0.16.RELEASE (#6321)
c353da3d677 Update compress-lzf to 1.2.0 (#6315)
fd604d1c145 Update brotli4j to 1.23.0 (#6312)
ee94a70e9ef Update scodec-bits to 1.2.5 (#6308)
78aa7532ce4 Update sqlite-jdbc to 3.53.1.0 (#6305)
37cdfe0e121 Update typesafe:config to 1.4.8 (#6304)
e8ee7944776 Update sbt, scripted-plugin to 1.12.11 (#6299)
d0031237ca0 Update pekko-actor, pekko-discovery, ... to 1.6.0 (#6297)
c93e55a2061 Update postgresql to 42.7.11 (#6296)
5691ab19abe Update typesafe:config to 1.4.7 (#6295)
344beff6a91 Update sbt, scripted-plugin to 1.12.10 (#6294)
9116935b682 Update gson to 2.14.0 (#6293)
167c42fab76 Update testcontainers, ... to 2.0.5 (#6291)
5c05a53b2a7 Update guava to 33.6.0-jre (#6284)
8f67726e052 Update sqlite-jdbc to 3.53.0.0 (#6286)
3f599520aa1 Update bcprov-jdk18on to 1.84 (#6285)
85bc3c67d1b Update sbt-scalafmt to 2.6.0 (#6283)
c5eee104343 Update sbt-mdoc to 2.9.0 (#6282)
1dd3bf9a87b Update ant to 1.10.17 (#6281)
51ae081cd93 Update sbt, scripted-plugin to 1.12.9 (#6280)
61148090a29 Update sbt-scalajs, scalajs-compiler, ... to 1.21.0 (#6279)
fb4151c434c Update sbt-native-image to 0.4.0 (#6278)
57432bc9d1b Update pekko-actor, pekko-discovery, ... to 1.5.0 (#6277)
3f6ffbdb577 Update ant to 1.10.16 (#6276)
61f1e2653a6 Update sbt, scripted-plugin to 1.12.8 (#6274)
46630e874d1 Update scalatest to 3.2.20 (#6275)
f9ae5e81ff4 Update sbt, scripted-plugin to 1.12.7 (#6273)
