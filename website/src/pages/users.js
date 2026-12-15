import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import useBaseUrl from "@docusaurus/useBaseUrl";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import users from "../users";

function User({ user }) {
  return (
    <div className="user">
      <a href={user.infoLink}>
        <img src={useBaseUrl(user.image)} alt={user.caption} title={user.caption} />
      </a>
      {user.description && <p>{user.description}</p>}
    </div>
  );
}

export default function Users() {
  const { siteConfig } = useDocusaurusContext();
  const editUrl = `${siteConfig.customFields.repoUrl}/edit/master/website/src/users.js`;

  return (
    <Layout title="Users">
      <main className="container margin-vert--lg showcaseSection">
        <h1>What is Bitcoin-S good for?</h1>
        <img
          className="help__image"
          src={useBaseUrl("img/undraw_bitcoin2_ave7.svg")}
          alt="Bitcoin"
        />
        <p>
          Bitcoin-S is a versatile and feature-rich Bitcoin framework that can
          power a vast array of Bitcoin and cryptocurrency applications. Some
          examples of what Bitcoin-S is used for in production today:
        </p>
        <ul>
          <li>Construct and sign transactions for withdrawals from a crypto exchange</li>
          <li>
            Spend to and from{" "}
            <a href="https://en.bitcoin.it/wiki/Bech32">Bech32 addresses</a>,
            enabling full SegWit support for your application
          </li>
          <li>
            Parse{" "}
            <a href="https://suredbits.com/lightning-101-what-is-a-lightning-invoice/">
              Lightning Invoices
            </a>{" "}
            and other Lightning Network-native data structures
          </li>
          <li>
            Interact with the <a href="https://github.com/ACINQ/eclair">Eclair</a>{" "}
            Lightning client, fast-tracking your application onto the Lightning
            Network
          </li>
        </ul>
        <h4>Here are some examples of companies using Bitcoin-S:</h4>
        <div className="logos">
          {users.map((user) => (
            <User user={user} key={user.infoLink} />
          ))}
        </div>
        <div className="text--center">
          <p>Are you using this project?</p>
          <Link className="button button--primary" href={editUrl}>
            Add your company
          </Link>
        </div>
      </main>
    </Layout>
  );
}
