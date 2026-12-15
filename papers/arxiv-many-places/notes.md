# One Program in Many Places

## Reading record

Consulted the December 15 Platter at https://papers.aesthetic.computer/platter.html, the Whistlegraph and Lines platter inventories, the papers score, voice, quality rubric and Sleuth guidance. Read the accounts of storage and identity in KidLisp '26 and Equal Enough to Draw, their bibliographies, the July 3 draft Where Should KidLisp Live? and One Rule for Space with its RAX sources. The prior market draft raised a question about curation. This study uses a fresh set of listings. See also Pip Laurenson's 2006 account of installation and conservation in Tate Papers 6.

## Reproduction

Figure 2 uses the unmodified 239 bytes of `figures/roz.lisp` in the attached ZIP. The print version uses `shared/kidlisp-syntax.mjs` and `papers/ac-paper-kidlisp.sty`. The colors distinguish tokens and have no effect on evaluation.

Use the public Aesthetic.Computer core tree, base c6f8dfce4b, with this paper's local changes to the Keep, Buy and Lab pages. Chain and marketplace observations are snapshots on December 15, 2026. Live requests can return later revisions. Browser checks used local page overrides on production origins at 390 and 1280 CSS pixels. The editor save response was simulated for the already public piece. No transaction was sent.

1. Compare the public source, the Tezos description and the source embedded in the file. The [store](https://aesthetic.computer/api/store-kidlisp?code=roz) dates the program to August 25, 2025 UTC. The [mint](https://api.tzkt.io/v1/tokens/transfers?token.contract=KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB&token.tokenId=2&sort.asc=id&limit=1) was on March 9, 2026 at 18:29:58 UTC, level 12265365. At this observation the [metadata](https://api.tzkt.io/v1/contracts/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/bigmaps/token_metadata/keys/2) still reported that level as its last update. The procedure below reads all three copies without executing the downloaded HTML.
2. The cover and Figure 1 are screenshots of the [HTML file linked from Keep 2](https://ipfs.aesthetic.computer/ipfs/QmagGdT6CDrEn4fMEdEQvgwRJfWaZX1Exg8kePhEgoP1J4), SHA-256 50753c71f504587f85bf3ace770adb613716d616385c7d7dba243169d7854252. Serve the bytes as a single document to a fresh Playwright Chrome page. Block service workers and abort every other request. For the cover I captured a 768 by 768 viewport about 8.5 seconds after DOMContentLoaded. For Figure 1 I used a separate run at 480 by 360, capturing after two and four seconds. Random choices affect the images. The separate preview is ipfs://QmeVbcL4Eggo6Hiaa9uEh62AxmwRiAW9euydBjahC6U41g, SHA-256 aed0182a4dc524037aced6b5d1fec9290f916d9496a3c2bc655c29bd5b64728e.
3. Read the active token_metadata and metadata_locked big-map keys at the same contract. Compare UTF-8 content_hash with the name minus its dollar sign. Join the TzKT positive balances by token ID. Exclude tz1burnburnburnburnburnburnburjAYjjX from holder counts. See tezos/kidlisp_keeps_fa2_v11.py and system/public/aesthetic.computer/lib/keeps/collection.mjs. The technology page samples recent objkt transfers through one exchange contract. It does not reconstruct all venue history.
4. daily.json transcribes public dates, HEN IDs, applied mint and Teia swap times and first observed collect times for the 29 matched studio episodes. The empty string means no observed sale by the cutoff. Query TzKT tokens/transfers on KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton for each ID. Check the mint, transfer to escrow and transfer out. Match the latter by transactionId to an applied transaction and by hash and counter to the Teia collect on KT1PHubm9HtyQEJ4BBpMTVomq6mhbfNZ9z5w. The four sales are 886944, 887042, 887179 and 887372. Count a full week if swap_utc is at or before 2026-12-08T18:53Z. A week of follow-up does not prove uninterrupted availability. See marketing/podcast/bin/daily-token.mjs and daily-teia-swap.mjs. The painting is outside this series. Its mint and settlement were at 19:26:49 and 19:30:01 UTC on November 23.
5. market.json records the aggregate from toolchain/mcp/aesthetez.mjs for the preceding 30 days. Read listing_sale and offer_sale in ID order in batches of 500. Value price_xtz in millionths of tez. Exclude buyer equal to seller and groups where the first listed creator had at least three sales totaling at least 500 tez to a single buyer and no other buyer. The filter is a sensitivity choice. Excluding those 22 trades removed 4,528 tez equivalent. Weeks count backward from the query, lower price bounds inclusive and upper bounds exclusive. The index can be revised. This sample does not cover the whole NFT market.

## The plaza

The [November 19 change](https://tangled.org/aesthetic.computer/core/commit/260c6f954bef5dfb6a34db8ef7a175057ac412d9) puts `roz` on the east wall. In the November 27 revision, [server.mjs, lines 231–237](https://github.com/whistlegraph/aesthetic-computer/blob/9bb3cb18fe6d16cac99ab449b579455043a644f3/rax/server.mjs#L231-L237) records the name, position and orientation. [tower.mjs, line 19](https://github.com/whistlegraph/aesthetic-computer/blob/9bb3cb18fe6d16cac99ab449b579455043a644f3/rax/tower.mjs#L19) identifies the ground floor called `lobby` as the plaza. The entry does not record the bytes fetched during a visit or establish what is visible in RAX today.

## Comparing the three copies

Run this with Node.js 22 or later from the extracted source directory. A later change to any of the three sources will cause the comparison to fail. The unpacking step applies to this specific release of the Oven.

```js
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import { gunzipSync } from "node:zlib";

const sha = bytes => createHash("sha256").update(bytes).digest("hex");
async function get(url) {
  const r = await fetch(url, { signal: AbortSignal.timeout(30000) });
  assert.ok(r.ok, url + " returned " + r.status);
  return r;
}
const store = await (await get("https://aesthetic.computer/api/store-kidlisp?code=roz")).json();
const contract = "KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB";
const key = await (await get("https://api.tzkt.io/v1/contracts/" + contract +
  "/bigmaps/token_metadata/keys/2")).json();
const field = name => Buffer.from(key.value.token_info[name], "hex").toString("utf8");
const cid = "QmagGdT6CDrEn4fMEdEQvgwRJfWaZX1Exg8kePhEgoP1J4";
assert.equal(field("artifactUri"), "ipfs://" + cid);
const file = Buffer.from(await (await get("https://ipfs.aesthetic.computer/ipfs/" + cid)).arrayBuffer());
assert.equal(sha(file), "50753c71f504587f85bf3ace770adb613716d616385c7d7dba243169d7854252");
const packed = file.toString().match(/const b64='([^']+)'/)[1];
const html = gunzipSync(Buffer.from(packed, "base64")).toString();
const encoded = html.match(/window\.acKIDLISP_SOURCE\s*=\s*("(?:[^"\\]|\\.)*");/)[1];
const original = readFileSync("figures/roz.lisp");
assert.equal(sha(original), "7f15157c6fd3351411aecd40801539d5af142e965dfced52618f06649d693709");
for (const source of [store.source, field("description"), JSON.parse(encoded)]) {
  assert.deepEqual(Buffer.from(source), original);
}
console.log("Three matches", original.length, "bytes", sha(original));
```
