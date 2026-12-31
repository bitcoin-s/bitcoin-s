---
id: contributing-website
title: Contributing to the website
---

This website is built using [Docusaurus 3](https://docusaurus.io/). The docs in `docs/` are
compiled by [mdoc](https://scalameta.org/mdoc/) into `bitcoin-s-docs/target/mdoc`, which
Docusaurus reads them from.

For simple changes to the documentation, click on the `Edit` button at the top
of each page and submit those changes directly on GitHub.

## Scaladoc

One of the goals of Bitcoin-S is having useful and well-formatted Scaladoc comments on classes,
objects and functions. Here are some useful resources on how to properly format your Scaladoc comments:

- [Scaladoc for library authors](https://docs.scala-lang.org/overviews/scaladoc/for-library-authors.html)
- [Guidelines](https://docs.scala-lang.org/style/scaladoc.html) used by the official Scala language Scaladoc
- [Alvin Alexander guide](https://alvinalexander.com/scala/how-to-generate-scala-documentation-scaladoc-command-examples) on writing Scaladoc

To generate Scaladocs:

```bash
$ sbt
> unidoc
> docs/mdoc
```

This gets placed in `website/static/api`. When viewing the Docusaurus site the generated Scaladocs
appear under the API tab in the header bar,
or in the "API reference" link in the footer.

## Running the site locally

For running the website locally, you'll need:

- Node.js 20 or newer (https://nodejs.org/)
- `yarn` 1.x (https://classic.yarnpkg.com/en/docs/install)
- `sbt` (https://www.scala-sbt.org/1.x/docs/Setup.html)

> In case you want to contribute substantial structural changes to the website,
> we suggest to read
> [Docusaurus' documentation](https://docusaurus.io/docs)
> first.

First compile the docs with mdoc, watching them for changes:

```bash
$ sbt "docs/mdoc --watch"
```

The above command compiles our Mdoc Markdown files every time you change
them, and puts them in the correct directory for Docusaurus to find them.

Then, in a separate shell, launch the website:

```sh
cd website
yarn install # only the first time, to install the dependencies
yarn start
```

Now visit http://localhost:3000/ and you should see a local version of
the website.

## Adding a new page

Whenever you add a new markdown page to the documentation, you'll have to
manually include it in the side menu.

You can do this by editing the `website/sidebars.json` file. The name to use is
the `id` specified in the page metadata (see the existing pages for an example).


## Creating a new version

You can create a new version of the site by running this in the `website/` directory.

```bashrc
yarn run docs:version [MY-VERSION-HERE]
```

This copies the docs compiled by mdoc, so run `sbt docs/mdoc` first.

You also need to manually run 
```bashrc
git add versioned_docs/version-[MY-VERSION-HERE]/ versioned_sidebars/version-[MY-VERSION-HERE]-sidebars.json
```

## Publishing the site

```bash
$ sbt
> docs/publishWebsite
```

This command first generates Scaladocs, then invokes
`docs/docusaurusPublishGhPages`, which in turn compile our mdoc
files, build the site and push them to GH pages.

The site's configuration, such as its URL and the GitHub repository it's
published to, is in `website/docusaurus.config.js`.

To check that the site builds without publishing it, run `yarn build` in
`website/` after `sbt docs/mdoc`. CI does the same on pull requests that change
the docs or the website.

### CI

Bitcoin-S uses Github Actions to run tests and deploy library and website builds. Generally
speaking CI has to pass for a PR to get merged. If you make documentation/website only
changes, you can start your PR title with `Docs:`. This skips running tests on CI.
