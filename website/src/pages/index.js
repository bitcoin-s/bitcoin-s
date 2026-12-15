import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import useBaseUrl from "@docusaurus/useBaseUrl";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import CodeTabs from "../components/CodeTabs";
import {
  ApiIcon,
  ContractIcon,
  KeyIcon,
  LibraryIcon,
  NodeIcon,
  PlugIcon,
  ServerIcon,
  WalletIcon,
} from "../components/Icons";
import users from "../users";
import versions from "../../versions.json";

const latestVersion = versions[0];

const heroTabs = [
  {
    label: "gRPC CLI",
    language: "bash",
    code: `# start the wallet server
bitcoin-s-server

# then drive it over gRPC
alias cli="bitcoin-s-cli-grpc --password $PASSWORD"
cli getblockcount
cli getnewaddress
cli getbalance
cli sendtoaddress <address> 0.001`,
  },
  {
    label: "Any language",
    language: "bash",
    code: `# the API is plain protobuf, so any gRPC client works
AUTH=$(printf "bitcoins:$PASSWORD" | base64)
grpcurl -cacert ~/.bitcoin-s/tls.cert \\
  -import-path app/grpc-api/src/main/protobuf \\
  -proto wallet_routes.proto \\
  -H "authorization: Basic $AUTH" \\
  localhost:10000 \\
  org.bitcoins.server.grpc.WalletRoutes/GetNewAddress`,
  },
  {
    label: "Scala",
    language: "scala",
    code: `// build.sbt
libraryDependencies += "org.bitcoin-s" %% "bitcoin-s-core" % "${latestVersion}"

// a native SegWit address
val privKey = ECPrivateKey.freshPrivateKey
val spk = P2WPKHWitnessSPKV0(privKey.publicKey)
val address = Bech32Address(spk, MainNet)`,
  },
];

function Hero() {
  return (
    <header className="home-hero">
      <div className="container home-hero__inner">
        <div className="home-hero__text">
          <h1 className="home-hero__title">Bitcoin infrastructure for the JVM</h1>
          <p className="home-hero__lead">
            Run a self-hosted wallet server with a Neutrino light client, Discreet Log
            Contracts and a gRPC API, or build your own application on the Scala libraries
            it's made of.
          </p>
          <div className="home-hero__ctas">
            <Link className="button button--lg home-button--accent" to="/docs/quickstart">
              Run the server
            </Link>
            <Link
              className="button button--lg home-button--ghost"
              to="/docs/getting-started#library-jars"
            >
              Use the libraries
            </Link>
          </div>
          <p className="home-hero__meta">
            Latest release <Link to="/download">{latestVersion}</Link> · MIT licensed ·{" "}
            <Link href="https://github.com/bitcoin-s/bitcoin-s">GitHub</Link>
          </p>
        </div>
        <div className="home-hero__code">
          <CodeTabs tabs={heroTabs} />
        </div>
      </div>
    </header>
  );
}

function Path({ icon, title, children, links }) {
  return (
    <div className="col col--6 home-path-col">
      <div className="home-path">
        <div className="home-icon">{icon}</div>
        <h3>{title}</h3>
        <p>{children}</p>
        <ul className="home-path__links">
          {links.map(([label, to]) => (
            <li key={to}>
              <Link to={to}>{label} →</Link>
            </li>
          ))}
        </ul>
      </div>
    </div>
  );
}

function Paths() {
  return (
    <section className="home-section">
      <div className="container">
        <h2 className="home-section__title">Two ways to use bitcoin-s</h2>
        <div className="row">
          <Path
            icon={<ServerIcon />}
            title="Run the wallet server"
            links={[
              ["Quickstart", "/docs/quickstart"],
              ["gRPC API reference", "/docs/applications/grpc"],
              ["Configuration", "/docs/config/configuration"],
            ]}
          >
            One application that syncs the chain, manages an HD wallet and executes DLCs.
            Control it with <code>bitcoin-s-cli-grpc</code>, or generate a gRPC client for
            your own stack in any language.
          </Path>
          <Path
            icon={<LibraryIcon />}
            title="Build with the libraries"
            links={[
              ["Install the libraries", "/docs/getting-started#library-jars"],
              ["Core module", "/docs/core/core-intro"],
              ["Scaladoc", "pathname:///api/org/bitcoins"],
            ]}
          >
            Loosely coupled Scala modules on Maven Central: protocol data structures,
            cryptography, a light client, a wallet, and typed clients for{" "}
            <code>bitcoind</code>, Eclair and LND. Use one, or all of them.
          </Path>
        </div>
      </div>
    </section>
  );
}

const features = [
  {
    icon: <NodeIcon />,
    title: "Neutrino light client",
    to: "/docs/node/node",
    text: "Sync with BIP 157/158 compact block filters from any peer that serves them, or use your own bitcoind as the backend.",
  },
  {
    icon: <WalletIcon />,
    title: "HD wallet",
    to: "/docs/wallet/wallet",
    text: "BIP 32/39/44/49/84 accounts, PSBT signing, RBF and CPFP fee bumping, address and UTXO tagging, rescans and backups.",
  },
  {
    icon: <ContractIcon />,
    title: "Discreet Log Contracts",
    to: "/docs/wallet/dlc",
    text: "Offer, accept, sign and execute DLCs with peers over Tor, and run your own oracle to attest to outcomes.",
  },
  {
    icon: <ApiIcon />,
    title: "Typed gRPC API",
    to: "/docs/applications/grpc",
    text: "Protobuf services for the wallet, chain, node and DLCs, served over TLS with password authentication.",
  },
  {
    icon: <KeyIcon />,
    title: "Modern cryptography",
    to: "/docs/crypto/crypto-intro",
    text: "ECDSA and BIP 340 Schnorr signatures, MuSig, FROST and adaptor signatures, backed by libsecp256k1.",
  },
  {
    icon: <PlugIcon />,
    title: "Typed RPC clients",
    to: "/docs/rpc/rpc-clients-intro",
    text: "Clients for bitcoind, Eclair and LND that return bitcoin-s data structures instead of raw JSON and hex.",
  },
];

function Features() {
  return (
    <section className="home-section home-section--shaded">
      <div className="container">
        <h2 className="home-section__title">What's in the box</h2>
        <div className="home-features">
          {features.map((feature) => (
            <Link className="home-feature" to={feature.to} key={feature.title}>
              <div className="home-icon">{feature.icon}</div>
              <h3>{feature.title}</h3>
              <p>{feature.text}</p>
            </Link>
          ))}
        </div>
      </div>
    </section>
  );
}

function Users() {
  return (
    <section className="home-section home-users">
      <div className="container">
        <p className="home-users__label">Used in production by</p>
        <div className="home-users__logos">
          {users.map((user) => (
            <a href={user.infoLink} key={user.infoLink}>
              <img src={useBaseUrl(user.image)} alt={user.caption} title={user.caption} />
            </a>
          ))}
        </div>
      </div>
    </section>
  );
}

function GetInvolved() {
  return (
    <section className="home-cta">
      <div className="container home-cta__inner">
        <div>
          <h2>Built in the open</h2>
          <p>
            Bitcoin-S is MIT licensed and developed on GitHub. Questions, bug reports and pull
            requests are all welcome.
          </p>
        </div>
        <div className="home-cta__buttons">
          <Link className="button button--lg home-button--accent" to="/community">
            Join the community
          </Link>
          <Link className="button button--lg home-button--ghost" to="/docs/contributing">
            Contribute
          </Link>
        </div>
      </div>
    </section>
  );
}

export default function Home() {
  const { siteConfig } = useDocusaurusContext();
  return (
    <Layout
      title="Bitcoin infrastructure for the JVM"
      description={siteConfig.tagline}
    >
      <Hero />
      <main>
        <Paths />
        <Features />
        <Users />
        <GetInvolved />
      </main>
    </Layout>
  );
}
