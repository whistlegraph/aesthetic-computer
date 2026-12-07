// AC's public Tezos addresses, shared by crypto-mcp and the network report.
// Mirrors vault/banking/crypto/wallets.csv. Public addresses only.
export const TEZOS = {
  aesthetic: "tz1gkf8EexComFBJvjtT1zdsisdah791KwBE", // aesthetic.tez — daily token signer, Braincell tez checkouts
  keeps: "tz1Lc2DzTjDPyWFj1iuAVGGZWNjK67Wun2dC", // keeps.tez — Keeps admin + royalty receiver
  kidlisp: "tz1fEjGQrEE2LXNKqcpTYAJV16pbbFpLeNyd", // kidlisp treasury
  staging: "tz1dfoQDuxjwSgxdqJnisyKUxDHweade4Gzt",
  rax: "tz1cgAf93YJoP8U4ErZ7eQVY75g2nV2KLp23", // rax.aesthetic.tez — rax changelog + in-world mints on Teia
};
// Where AC tez is cashed out: a Coinbase deposit address, not spending.
export const CASHOUT = {
  "tz1Y52TBnVHNq6YxiVweAtcWYZWsMW46mw6G": "coinbase (cash-out)",
};
export const KEEPS = "KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB"; // Keeps FA2; mint fees accrue here until withdrawn
export const HEN = "KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton";
