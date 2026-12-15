import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import useBaseUrl from "@docusaurus/useBaseUrl";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";

export default function Help() {
  const { siteConfig } = useDocusaurusContext();
  const { scaladocUrl, suredbitsSlack, gitterUrl } = siteConfig.customFields;

  return (
    <Layout title="Help">
      <main className="container margin-vert--lg">
        <h1>Need help?</h1>
        <img
          className="help__image"
          src={useBaseUrl("img/undraw_questions_75e0.svg")}
          alt="Questions"
        />
        <div className="row margin-top--lg">
          <div className="col col--4">
            <h3>Browse Docs</h3>
            <p>
              Read the <Link to="/docs/core/core-intro">guides and docs on this site.</Link>
            </p>
          </div>
          <div className="col col--4">
            <h3>Browse API reference</h3>
            <p>
              Explore the <Link href={scaladocUrl}>Scaladocs</Link> for the
              complete guide to how Bitcoin-S work
            </p>
          </div>
          <div className="col col--4">
            <h3>Join the community</h3>
            <p>
              If you have any questions about either the documentation or
              Bitcoin-S itself, the easiest way to get in touch with the
              developers is the <code>#bitcoin-s</code> channel in the{" "}
              <Link href={suredbitsSlack}>Suredbits Slack</Link>. There's also a{" "}
              <Link href={gitterUrl}>Gitter room</Link> you can join, although
              there's less activity there.
            </p>
          </div>
        </div>
      </main>
    </Layout>
  );
}
