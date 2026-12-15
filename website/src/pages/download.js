import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import versions from "../../versions.json";

export default function Download() {
  const { siteConfig } = useDocusaurusContext();
  const latestVersion = versions[0];
  const releaseUrl = `${siteConfig.customFields.repoUrl}/releases`;
  const downloadUrl = (file) => `${releaseUrl}/download/${latestVersion}/${file}`;

  const files = [
    [`bitcoin-s-${latestVersion}.dmg`, `bitcoin-s-server-${latestVersion}.dmg`],
    [`bitcoin-s-server-${latestVersion}.zip`, `bitcoin-s-server-${latestVersion}.zip`],
    [`bitcoin-s_${latestVersion}-1_amd64.deb`, "bitcoin-s-server-amd64.deb"],
    ["bitcoin-s-bundle.msi", "bitcoin-s-server.msi"],
    ["SHA256SUMS.asc", "SHA256SUMS.asc"],
  ];

  return (
    <Layout title="Download">
      <main className="container margin-vert--lg">
        <h1>{siteConfig.title} downloads</h1>
        <p>New versions of this project are released every so often.</p>
        <h3 id="latest">Current version</h3>
        <table>
          <tbody>
            <tr>
              <th>{latestVersion}</th>
              <td>
                <Link href={`${releaseUrl}/tag/${latestVersion}`}>Release</Link>
              </td>
              <td>
                <Link href={siteConfig.customFields.scaladocUrl}>Scaladoc</Link>
              </td>
            </tr>
          </tbody>
        </table>
        <table>
          <tbody>
            {files.map(([file, label]) => (
              <tr key={file}>
                <td>
                  <Link href={downloadUrl(file)}>{label}</Link>
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </main>
    </Layout>
  );
}
