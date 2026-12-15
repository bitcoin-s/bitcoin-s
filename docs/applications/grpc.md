---
id: grpc
title: gRPC Server and CLI
---

## gRPC server

Alongside its JSON RPC, the [app server](server.md) runs a [gRPC](https://grpc.io/) server.
It serves the same commands as the JSON RPC, defined as typed protobuf services, so you can
generate a client for bitcoin-s in any language gRPC supports.

> **Deprecation notice:** the classic JSON RPC endpoint (`bitcoin-s.server.rpcport`, port `9999`
> by default) and the `bitcoin-s-cli` that talks to it will be removed in the bitcoin-s 2.0
> release. Use the gRPC server and `bitcoin-s-cli-grpc` instead.

The gRPC server starts with the app server, so there is nothing extra to run.
By default it listens on `127.0.0.1:10000`, over TLS, and requires the server's password.

### Services

The services are defined in the `.proto` files in
[`app/server-grpc/src/main/protobuf`](https://github.com/bitcoin-s/bitcoin-s/tree/master/app/server-grpc/src/main/protobuf).
All of them are in the `org.bitcoins.server.grpc` package.

| Service | Proto file | Commands |
|---|---|---|
| `CommonRoutes` | `common_routes.proto` | server version, zipping the datadir |
| `ChainRoutes` | `chain_routes.proto` | `getinfo`, block and filter counts, block headers, median time past |
| `NodeRoutes` | `node_routes.proto` | peer connection count |
| `CoreRoutes` | `core_routes.proto` | PSBT tools, `decoderawtransaction`, decoding DLC messages, `createmultisig` |
| `WalletRoutes` | `wallet_routes.proto` | balances, addresses, labels, UTXOs, sending, fee bumping, rescans, seeds and wallets |
| `DLCRoutes` | `dlc_routes.proto` | contract info, incoming offers, contacts, and sending and accepting DLCs over the DLC node |
| `DLCWalletRoutes` | `dlc_wallet_routes.proto` | creating, accepting, signing, funding, executing and refunding DLCs, and looking them up |

Each RPC accepts the same inputs as its JSON RPC command. Where a result is a large structure,
such as a decoded PSBT, a DLC's status or the DLC wallet's accounting, the response carries it as a
JSON string in the same format the JSON RPC returns.

Errors are returned as gRPC status codes, e.g. `INVALID_ARGUMENT` for input that doesn't parse,
`NOT_FOUND` for an unknown DLC or offer and `FAILED_PRECONDITION` when the wallet refuses a request,
with a description of the problem as the status message.

### Configuration

The gRPC server is configured under `bitcoin-s.server.grpc` in your `bitcoin-s.conf`:

```
bitcoin-s.server {
    # The password clients authenticate with, shared with the JSON RPC
    password = topsecret

    grpc {
        # The port we bind our gRPC server on
        port = 10000
        # The ip address we bind our gRPC server on
        bind = "127.0.0.1"

        tls {
            # Serve gRPC over TLS
            enabled = true
            # Certificate and key to serve gRPC with, as PEM.
            # They default to tls.cert and tls.key in the datadir.
            # cert-file = ""
            # key-file = ""
            # Extra host names and IP addresses to put in a generated certificate
            extra-hosts = []
        }
    }
}
```

See the [configuration](../config/configuration.md) docs for every setting.

#### TLS

If neither `tls.cert` nor `tls.key` exists when the server starts, it generates a self-signed
certificate and key in the datadir (`~/.bitcoin-s` by default). The certificate is valid for
`localhost`, `127.0.0.1`, `::1`, the machine's host name, `bind` and anything in `extra-hosts`.
If clients reach the server through another name or address, such as a docker host or a domain
name, add it to `extra-hosts` and delete the old `tls.cert` and `tls.key` so they are regenerated.

Clients have to trust the server's certificate, so copy `tls.cert` to any machine you connect from.

TLS can only be turned off when `bind` is a loopback address, since the password would otherwise be
sent in plaintext. The server refuses to start if TLS is off and `bind` is anything else.

#### Authentication

Clients authenticate with HTTP basic auth using the server's `bitcoin-s.server.password`, sent in
the `authorization` metadata of each call. The username is not checked; `bitcoin-s-cli-grpc` sends
`bitcoins`. If the password is empty, authentication is disabled and the server logs a warning.

## bitcoin-s-cli-grpc

`bitcoin-s-cli-grpc` is a command line client for the gRPC server. It takes the same commands and
arguments as [`bitcoin-s-cli`](cli.md) and prints the same output, so switching over is a matter
of changing the executable you call.

Build it with

```bash
sbt cliGrpc/universal:stage
```

You will then find the executable here:

```bash
./app/cli-grpc/target/universal/stage/bin/bitcoin-s-cli-grpc
```

and can run commands with it

```bash
./app/cli-grpc/target/universal/stage/bin/bitcoin-s-cli-grpc getblockcount --password topsecret
```

### Options

| Option | Description |
|---|---|
| `--password <password>` | the server's `bitcoin-s.server.password` |
| `--rpcport <port>` | the gRPC server's port, `10000` by default |
| `--tlscert <path>` | the server's TLS certificate to trust, `tls.cert` in the default datadir by default |
| `--notls` | connect without TLS, for a server with gRPC TLS disabled |

The client always connects to `localhost`. When it runs on the same machine as the server and the
server uses the default datadir, `--tlscert` isn't needed.

### Not yet supported

A few commands, such as `stop` and `contact-remove`, aren't available over gRPC yet;
`bitcoin-s-cli-grpc` reports that they are not supported in gRPC mode. The oracle server's
commands aren't served over gRPC either. Server events are still only published on the
[websocket](server.md#websocket-endpoints).

## Other clients

Since the services are plain protobuf, you can generate a client with your language's gRPC
tooling from the `.proto` files. The server doesn't offer server reflection, so tools such as
[grpcurl](https://github.com/fullstorydev/grpcurl) need to be pointed at the `.proto` files:

```bash
grpcurl \
  -cacert ~/.bitcoin-s/tls.cert \
  -import-path app/server-grpc/src/main/protobuf \
  -proto chain_routes.proto \
  -H "authorization: Basic $(printf 'bitcoins:topsecret' | base64)" \
  localhost:10000 org.bitcoins.server.grpc.ChainRoutes/GetBlockCount
```
