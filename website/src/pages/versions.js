import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import { useVersions, useLatestVersion } from "@docusaurus/plugin-content-docs/client";

export default function Versions() {
  const { siteConfig } = useDocusaurusContext();
  const { repoUrl, scaladocUrl } = siteConfig.customFields;
  const versions = useVersions();
  const latestVersion = useLatestVersion();
  const currentVersion = versions.find((version) => version.name === "current");
  const pastVersions = versions.filter(
    (version) => version !== latestVersion && version.name !== "current"
  );
  const docLink = (version) => `${version.path}/core/core-intro`;
  // releases before 1.0 were tagged v0.x.y
  const tag = (version) =>
    version.name.startsWith("0.") ? `v${version.name}` : version.name;

  return (
    <Layout title="Versions">
      <main className="container margin-vert--lg">
        <h1>{siteConfig.title} Versions</h1>
        <p>New versions of this project are released every so often.</p>

        <h3 id="latest">Current version (Stable)</h3>
        <table>
          <tbody>
            <tr>
              <th>{latestVersion.label}</th>
              <td>
                <Link to={docLink(latestVersion)}>Documentation</Link>
              </td>
              <td>
                <Link href={scaladocUrl}>Scaladoc</Link>
              </td>
              <td>
                <Link href={`${repoUrl}/releases/tag/${tag(latestVersion)}`}>
                  Release Notes
                </Link>
              </td>
            </tr>
          </tbody>
        </table>
        <p>
          This is the version that is downloaded automatically if you don't
          specify a version number.
        </p>

        {currentVersion && (
          <>
            <h3 id="next">Pre-release versions</h3>
            <table>
              <tbody>
                <tr>
                  <th>master</th>
                  <td>
                    <Link to={docLink(currentVersion)}>Documentation</Link>
                  </td>
                  <td>
                    <Link href={repoUrl}>Source Code</Link>
                  </td>
                </tr>
              </tbody>
            </table>
            <p>
              If you want to live dangerously, all merges into master are
              published as snapshots on{" "}
              <Link href="https://oss.sonatype.org/content/repositories/snapshots/org/bitcoin-s/">
                Sonatype
              </Link>
              .
            </p>
          </>
        )}

        <h3 id="archive">Past Versions</h3>
        <p>Here you can find previous versions of the documentation.</p>
        <table>
          <tbody>
            {pastVersions.map((version) => (
              <tr key={version.name}>
                <th>{version.label}</th>
                <td>
                  <Link to={docLink(version)}>Documentation</Link>
                </td>
                <td>
                  <Link href={`${repoUrl}/releases/tag/${tag(version)}`}>
                    Release Notes
                  </Link>
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </main>
    </Layout>
  );
}
