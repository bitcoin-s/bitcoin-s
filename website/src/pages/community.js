import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import Heading from "@theme/Heading";
import useBaseUrl from "@docusaurus/useBaseUrl";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import users from "../users";

function Channel({ title, href, to, children }) {
  return (
    <Link className="community-card" href={href} to={to}>
      <h3>{title} →</h3>
      <p>{children}</p>
    </Link>
  );
}

function User({ user }) {
  return (
    <div className="community-user">
      <a href={user.infoLink}>
        <img src={useBaseUrl(user.image)} alt={user.caption} title={user.caption} />
      </a>
      <p>{user.description}</p>
    </div>
  );
}

export default function Community() {
  const { siteConfig } = useDocusaurusContext();
  const { repoUrl, gitterUrl } = siteConfig.customFields;
  const editUrl = `${repoUrl}/edit/master/website/src/users.js`;

  return (
    <Layout title="Community" description="Get help with bitcoin-s and get involved">
      <main className="container margin-vert--xl page">
        <h1>Community</h1>
        <p className="page__lead">
          Bitcoin-S is developed in the open on GitHub. Here's where to ask questions, report
          problems and get involved.
        </p>

        <h2>Get help</h2>
        <div className="community-grid">
          <Channel title="GitHub Discussions" href={`${repoUrl}/discussions`}>
            Ask a question, share what you're building or propose an idea. The best place to
            reach the developers.
          </Channel>
          <Channel title="GitHub issues" href={`${repoUrl}/issues`}>
            Report a bug or request a feature. Search the existing issues first, someone may
            have hit it already.
          </Channel>
          <Channel title="Gitter" href={gitterUrl}>
            A chat room for quick questions. It's quiet, but still read.
          </Channel>
          <Channel title="Documentation" to="/docs/intro">
            Guides for running the server and using the libraries, and the Scaladoc for every
            module.
          </Channel>
        </div>

        <h2>Contribute</h2>
        <p>
          Code, tests, docs and bug reports are all welcome. Start with the{" "}
          <Link to="/docs/contributing">contributing guide</Link> and{" "}
          <Link to="/docs/getting-setup">development setup</Link>, then look through the{" "}
          <Link href={`${repoUrl}/issues?q=is%3Aissue+is%3Aopen+label%3A%22good+first+issue%22`}>
            good first issues
          </Link>
          . To report a vulnerability, follow the <Link to="/docs/security">security policy</Link>{" "}
          rather than opening a public issue.
        </p>

        <Heading as="h2" id="users">
          Who uses bitcoin-s
        </Heading>
        <div className="community-users">
          {users.map((user) => (
            <User user={user} key={user.infoLink} />
          ))}
        </div>
        <p>
          Using bitcoin-s? <Link href={editUrl}>Add your project</Link> with a pull request.
        </p>
      </main>
    </Layout>
  );
}
