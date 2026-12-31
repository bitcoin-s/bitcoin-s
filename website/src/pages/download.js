import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import CodeBlock from "@theme/CodeBlock";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import versions from "../../versions.json";

// releases up to 1.10.0 shipped one mac zip, named "mac"; later releases
// ship one per chip, see getSimpleOSName in project/CommonSettings.scala
const isSingleMacZip = (version) => {
  const [major, minor, patch] = version.split(".").map(Number);
  return major * 1000000 + minor * 1000 + patch <= 1 * 1000000 + 10 * 1000 + 0;
};

const platformsFor = (version) => [
  ["linux", "Linux"],
  ...(isSingleMacZip(version)
    ? [["mac", "macOS"]]
    : [
        ["mac-arm64", "macOS (Apple Silicon)"],
        ["mac-x86_64", "macOS (Intel)"],
      ]),
  ["windows", "Windows"],
];

const packages = [
  {
    name: "bitcoin-s-server",
    title: "Wallet server",
    text: "The wallet server, with its Neutrino node, DLC wallet and gRPC API.",
  },
  {
    name: "bitcoin-s-cli-grpc",
    title: "gRPC CLI",
    text: "The command line client for the server's gRPC API.",
    // first released after 1.9.12; drop this once a release includes it
    unreleased: true,
  },
  {
    name: "bitcoin-s-oracle-server",
    title: "Oracle server",
    text: "A DLC oracle that signs announcements and attestations.",
  },
];

export default function Download() {
  const { siteConfig } = useDocusaurusContext();
  const { repoUrl } = siteConfig.customFields;
  const version = versions[0];
  const platforms = platformsFor(version);
  const releaseUrl = `${repoUrl}/releases/tag/${version}`;
  const asset = (file) => `${repoUrl}/releases/download/${version}/${file}`;

  return (
    <Layout title="Download" description={`Download bitcoin-s ${version}`}>
      <main className="container margin-vert--xl page">
        <h1>Download bitcoin-s</h1>
        <p className="page__lead">
          The latest release is <strong>{version}</strong>. See the{" "}
          <Link href={releaseUrl}>release notes</Link> for what changed, and the{" "}
          <Link to="/docs/quickstart">Quickstart</Link> for getting the server running.
        </p>

        <h2>Packages</h2>
        <p>
          Each package bundles the Java runtime it needs, so you only have to unzip it.
        </p>
        <div className="download-grid">
          {packages.map((pkg) => (
            <div className="download-card" key={pkg.name}>
              <h3>{pkg.title}</h3>
              <p>{pkg.text}</p>
              {pkg.unreleased ? (
                <p className="download-card__note">
                  Ships with the next release. Until then,{" "}
                  <Link to="/docs/applications/grpc#bitcoin-s-cli-grpc">build it from source</Link>.
                </p>
              ) : (
              <div className="download-card__links">
                {platforms.map(([id, label]) => (
                  <Link
                    key={id}
                    className="button button--outline button--primary button--sm"
                    href={asset(`${pkg.name}-${id}-${version}.zip`)}
                  >
                    {label}
                  </Link>
                ))}
              </div>
              )}
            </div>
          ))}
        </div>
        <p>
          Verify your downloads against{" "}
          <Link href={asset("SHA256SUMS.asc")}>SHA256SUMS.asc</Link>, which is signed by the
          release key. Packages built from every commit to master are on the{" "}
          <Link href={`${repoUrl}/actions/workflows/release.yml`}>Release workflow</Link>.
        </p>

        <h2>Docker</h2>
        <p>
          Images of the server and the oracle server are published to Docker Hub for every
          release and every merge to master.
        </p>
        <CodeBlock language="bash">{`docker pull bitcoinscala/bitcoin-s-server:${version}
docker pull bitcoinscala/bitcoin-s-oracle-server:${version}`}</CodeBlock>

        <h2>Libraries</h2>
        <p>
          The libraries are on Maven Central. Add the modules you need to your{" "}
          <code>build.sbt</code>; <Link to="/docs/getting-started#library-jars">Installation</Link>{" "}
          lists them all.
        </p>
        <CodeBlock language="scala">{`libraryDependencies += "org.bitcoin-s" %% "bitcoin-s-core" % "${version}"`}</CodeBlock>

        <h2>Source</h2>
        <p>
          Clone the <Link href={repoUrl}>repository</Link> and follow{" "}
          <Link to="/docs/getting-setup">Development setup</Link> to build bitcoin-s yourself.
          Older releases are on the <Link to="/versions">versions</Link> page.
        </p>
      </main>
    </Layout>
  );
}
