import React from "react";
import Layout from "@theme/Layout";
import Link from "@docusaurus/Link";
import useBaseUrl from "@docusaurus/useBaseUrl";
import useDocusaurusContext from "@docusaurus/useDocusaurusContext";
import users from "../users";

function Hero() {
  const { siteConfig } = useDocusaurusContext();
  return (
    <header className="hero hero--bitcoins">
      <div className="container">
        <img
          className="hero__logo"
          src={useBaseUrl("img/bitcoin-s-logo.svg")}
          alt="bitcoin-s logo"
        />
        <h1 className="hero__title">{siteConfig.tagline}</h1>
        <Link className="button button--secondary button--lg" to="/docs/getting-started">
          Get started
        </Link>
      </div>
    </header>
  );
}

function Feature({ image, title, children }) {
  return (
    <div className="col col--4 feature">
      <img className="feature__image" src={useBaseUrl(image)} alt={title} />
      <h3>{title}</h3>
      <p>{children}</p>
    </div>
  );
}

function Features() {
  return (
    <section className="container margin-vert--xl">
      <div className="row">
        <Feature
          image="img/undraw_digital_currency_qpak.svg"
          title="Deep protocol understanding"
        >
          Bitcoin-S allows you to interact with data structures found in the
          Bitcoin and Lightning protocols as first-class citizens of your app.
          Go back and forth between hex, byte and JVM representation trivially,
          letting our abstractions focus on what you want to build
        </Feature>
        <Feature
          image="img/undraw_code_review_l1q9.svg"
          title="Immutable data structures"
        >
          Code with confidence, knowing your data won't change under you. All
          data structures in Bitcoin-S are immutable. This eliminates a big
          range of bugs right away, and enable you to write concurrent code
          much easier
        </Feature>
        <Feature
          image="img/undraw_mathematics_4otb.svg"
          title="Algebraic data types"
        >
          Get the compiler to work for you, ensuring your logic covers all
          cases. Modelling your application with mathematically founded types
          enables greater confidence in the correctness of your code
        </Feature>
      </div>
    </section>
  );
}

function Split({ image, imageLeft, title, children, shaded }) {
  const img = (
    <div className="col col--5 split__image">
      <img src={useBaseUrl(image)} alt={title} />
    </div>
  );
  return (
    <section className={shaded ? "split split--shaded" : "split"}>
      <div className="container">
        <div className="row row--align-center">
          {imageLeft && img}
          <div className="col col--7">
            <h2>{title}</h2>
            <p>{children}</p>
          </div>
          {!imageLeft && img}
        </div>
      </div>
    </section>
  );
}

function Showcase() {
  const pinned = users.filter((user) => user.pinned);
  return (
    <section className="container margin-vert--xl text--center">
      <h2>Who is using Bitcoin-S?</h2>
      <p>
        Bitcoin-S is used in production applications, by both small and large
        companies
      </p>
      <div className="logos">
        {pinned.map((user) => (
          <a href={user.infoLink} key={user.infoLink}>
            <img src={useBaseUrl(user.image)} alt={user.caption} title={user.caption} />
          </a>
        ))}
      </div>
      <Link className="button button--primary button--outline" to="/users">
        Read more
      </Link>
    </section>
  );
}

export default function Home() {
  const { siteConfig } = useDocusaurusContext();
  return (
    <Layout title={siteConfig.tagline} description={siteConfig.tagline}>
      <Hero />
      <main>
        <Features />
        <Split
          shaded
          image="img/undraw_monitor.svg"
          title="Construct and sign bitcoin transactions"
        >
          We provide solid APIs for constructing and signing transactions. From
          small-scale 1-in 2-out transactions, to custom logic powering exchange
          withdrawals, we've got you covered. Check out our{" "}
          <Link to="/docs/core/txbuilder">
            <code>TxBuilder</code> example
          </Link>{" "}
          to see how.
        </Split>
        <Split imageLeft image="img/undraw_target_kriv.svg" title="Super-powered RPC clients">
          Use our RPC clients for <code>bitcoind</code>/Bitcoin Core and Eclair,
          and get powerful static typing baked into your RPC calls. All returned
          values you get from <code>bitcoind</code> and Eclair are converted
          into native Bitcoin/Lightning data structures for you. Is that raw
          hex string you've been passing around a transaction or a Lightning
          invoice? With Bitcoin-S you get both confidence in your code{" "}
          <em>and</em> powerful methods available on your data
        </Split>
        <Split
          shaded
          image="img/undraw_Security_on_s9ym.svg"
          title="Battle tested, high quality code"
        >
          Bitcoin-S is used in production today, facilitating transactions and
          systems handling millions of dollars each day. It has a very high
          degree of code coverage, with unit tests, property based tests and
          integration tests.
        </Split>
        <Showcase />
      </main>
    </Layout>
  );
}
