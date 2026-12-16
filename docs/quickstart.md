---
id: quickstart
title: Quickstart
---

This gets a bitcoin-s server running with a wallet, synced from the Bitcoin network with a
Neutrino light client, and talks to it over its [gRPC API](applications/grpc.md) with
`bitcoin-s-cli-grpc`.

If you want to use bitcoin-s as a library in your own JVM application instead, see
[Installation](getting-started.md#library-jars).

## 1. Download

From the [latest release](https://github.com/bitcoin-s/bitcoin-s/releases/latest), download the
server and the gRPC CLI for your platform, for example `bitcoin-s-server-linux-<version>.zip` and
`bitcoin-s-cli-grpc-linux-<version>.zip`, and unzip them. You can check the downloads against
`SHA256SUMS.asc` from the same release.

## 2. Configure

The server reads `bitcoin-s.conf` from its data directory, `~/.bitcoin-s` by default. Create it
with a password for the API, which the server won't start without:

```bash
mkdir -p ~/.bitcoin-s
cat > ~/.bitcoin-s/bitcoin-s.conf <<'EOF'
bitcoin-s {
  network = mainnet # mainnet, testnet3, signet or regtest
  server.password = "change-me"
}
EOF
```

By default the server finds peers that serve compact filters through DNS seeds. To sync from your
own node instead, set `bitcoin-s.node.peers = ["host:port"]`, or switch to a `bitcoind` backend.
Every setting is described in [Configuration](config/configuration.md).

## 3. Start the server

```bash
./bitcoin-s-server-linux-<version>/bin/bitcoin-s-server
```

The gRPC API listens on `127.0.0.1:10000`, over TLS. On its first start the server generates a
certificate for it at `~/.bitcoin-s/tls.cert`.

The server syncs block headers and compact filters before the wallet is usable, which takes a
while on mainnet the first time.

## 4. Use the wallet

In another terminal, run `bitcoin-s-cli-grpc` with the same password. On the same machine it finds
the server's certificate on its own:

```bash
CLI=./bitcoin-s-cli-grpc-linux-<version>/bin/bitcoin-s-cli-grpc
$CLI getblockcount --password change-me
$CLI getnewaddress --password change-me
$CLI getbalance --password change-me
```

`$CLI --help` lists every command.

## Next steps

- Call the API from your own code: the [gRPC services](applications/grpc.md#services) are plain
  protobuf, so you can generate a client in any language.
- Keep the server running with [systemd](applications/server-systemd.md).
- [Back up](wallet/backups.md) your wallet.
- Enter a [Discreet Log Contract](wallet/dlc.md).
