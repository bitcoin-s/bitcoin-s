// Projects and companies using bitcoin-s, shown on the home and users pages.
// Add yours with a pull request.
const users = [
  {
    caption: "Suredbits",
    image: "img/suredbits-logo.png",
    infoLink: "https://suredbits.com",
    description: "Suredbits uses Bitcoin-S to power their Lightning APIs.",
    pinned: true,
  },
  {
    caption: "Gemini",
    image: "img/gemini-logo.png",
    infoLink: "https://gemini.com",
    description: (
      <>
        Gemini uses Bitcoin-S to batch transactions and facilitate deposits and
        withdrawals with full SegWit support. Read more at{" "}
        <a href="https://medium.com/gemini/gemini-upgrades-wallet-with-full-support-of-segwit-5bb8e4bc851b">
          their blog
        </a>
        .
      </>
    ),
    pinned: true,
  },
  {
    caption: "The Bitcoin Company",
    image: "img/tbc-logo.png",
    infoLink: "https://thebitcoincompany.com",
    description:
      "The Bitcoin Company uses Bitcoin-S to help power their lightning integrations",
    pinned: true,
  },
];

export default users;
