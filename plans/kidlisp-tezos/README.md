# xKidLisp, Aesthetic.Computer and Tezos

[Open the feature map](index.html) · [Read One Program in Many Places](https://papers.aesthetic.computer/many-places-26-arxiv.pdf) · Product plan · December 15, 2026

**Give every Keep a public address that still works after the sale.** Start with [`$roz`](https://lab.kidlisp.com/$roz). A visitor should be able to run the collected version, read its eight lines, check the token and open a copy in Lab without signing in.

## Two ways into the collection

| Work | What travels with the token | What the visitor can do |
| --- | --- | --- |
| [#ugv](https://aesthetic.computer/painting~ugv) · [hic et nunc 887064](https://tzkt.io/KT1RJ6PbjHpwc3M5rw5s2Nbmefwbuwbdxton/tokens/887064) | A [128 × 128 PNG](https://ipfs.aesthetic.computer/ipfs/QmeVbcL4Eggo6Hiaa9uEh62AxmwRiAW9euydBjahC6U41g) by @jeffrey. The [5 ꜩ sale](https://tzkt.io/oo253iw3F32dWSuGsduJEbTo5yT7hUkdB4qkuEEeU4sb6ugDRB9) on November 23 has an applied ask settlement and matching transfer. | Look at the pixels. Open the painting in AC and keep painting from it. |
| [$roz](https://aesthetic.computer/$roz) · [Keeps 2](https://tzkt.io/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/tokens/2) | The [token record](https://api.tzkt.io/v1/contracts/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/bigmaps/token_metadata/keys/2) contains the source in its description and points to [runnable HTML](https://ipfs.aesthetic.computer/ipfs/QmagGdT6CDrEn4fMEdEQvgwRJfWaZX1Exg8kePhEgoP1J4) on IPFS. | Run the collected file. Compare two frames. Change the spin in [Lab](https://lab.kidlisp.com/$roz) and run a new variation. |

Put those actions next to the work. A remix gets its own address. Keep the original token and its history visible.

## What each address should do

| Address | First thing a visitor sees | Next action |
| --- | --- | --- |
| [kidlisp.com](https://kidlisp.com/) | A running example beside the few lines that make it | Change a line or explore collected works |
| [lab.kidlisp.com/$roz](https://lab.kidlisp.com/$roz) | Editable source and live output | Open the existing Keep or save a variation |
| [keep.kidlisp.com](https://keep.kidlisp.com/) | The complete collection, including unlisted pieces | Open a work or sign in to keep one |
| [keep.kidlisp.com/$roz](https://keep.kidlisp.com/$roz) | The version that token 2 currently points to, with artist, date and status | Run, save, inspect or open in Lab |
| [buy.kidlisp.com](https://buy.kidlisp.com/) | Available works with prices, or a collection to browse when none are listed | Review a live listing before connecting a wallet |
| [keep.kidlisp.com/technology](https://keep.kidlisp.com/technology) | Contract address, terms and a real token to verify | Compare source, storage, files and operations |

Keep the plural redirect and the existing public URLs. [Production routing](../../lith/Caddyfile) serves [the language page](../../system/public/kidlisp.com/whats.html) at the apex and [the editor](../../system/public/kidlisp.com/index.html) on Lab and code paths.

## One program, several views

The [AC player](https://aesthetic.computer/$roz), [editor](https://kidlisp.com/$roz) and [Lab](https://lab.kidlisp.com/$roz) already have addresses. On December 15 the [program store](https://aesthetic.computer/api/store-kidlisp?code=roz), the description of Keep 2 and the program inside its HTML file matched on all 239 bytes. The DNS provider confirmed the zone has no `tv` record. Decide which player `tv.kidlisp.com/$roz` should open before advertising it.

In November 2026, $roz ran on the [east wall of the RAX plaza](https://tangled.org/aesthetic.computer/core/commit/260c6f954bef5dfb6a34db8ef7a175057ac412d9). The [room entry](https://github.com/whistlegraph/aesthetic-computer/blob/9bb3cb18fe6d16cac99ab449b579455043a644f3/rax/server.mjs#L231-L237) names the piece and locates the screen. Treat this as exhibition history. Check the current room in person before directing visitors there.

The [wallet](https://aesthetic.computer/wallet) already lets a connected visitor inspect their tokens. Add navigation between these views, with the source revision visible when copies diverge. Keep the ability to view another person’s work independent of sign-in.

## December 15 release

[Collector changes](https://tangled.org/aesthetic.computer/core/commit/39f0087813aad82359daa4a1b32ea8d9e716856e) · [Published index](https://tangled.org/aesthetic.computer/core/commit/6b8a4a97359fe0eebbd7ab73df3cf120d64fc87a) · [Editor fix and verified deployment](https://tangled.org/aesthetic.computer/core/commit/80c6858021c26b307355660f1a7a4dfc03d98dee)

A signed-out visitor can reach [Keep 2](https://keep.kidlisp.com/$roz) from either editor, [the public collection](https://keep.kidlisp.com/kept) or [its unlisted Buy link](https://buy.kidlisp.com/$roz). The record names the current holder. The editor names the author. Both show the lock, recorded royalty shares and controls to run or download the token file.

Chrome at 390 and 1280 pixels showed the moving program in both editors, loaded all eight stylesheets and downloaded the same 581,101 bytes from Keep 2. The SHA-256 matched the IPFS file below. At 320 pixels the Keep panel also fit the viewport. All 22 URL checks and 41 automated tests passed. Sign-in and wallet transactions remain untested on production.

[Lab on a phone](live-390-lab.jpg) · [Keep 2](live-390-keep.jpg) · [Contract inspector](live-390-contract.jpg)

- [x] Technology and Buy share paginated, positive balances grouped by the literal TzKT field `account.address`. Token 66 sits at the burn address. **91 Keeps at 31 other addresses**, two first minters. Treat addresses as accounts. The recent objkt sale sample requires an applied settlement and transfer with matching operation hash and counter.
- [x] The public collection, token file, AC player, source and explorer links work independently of a listing. Unlisted Buy permalinks open Keep. Lab and the apex editor show Keep 2. The status endpoint returned HTTP 200 and token 2 after switching to the shared piece reader.
- [x] The wallet handles token zero and separates a past transfer from a burn. The experimental extension link resolves to a ZIP. Both braincell amounts passed the checkout fixture, including recovery after reload.
- [x] [Unit tests](../../system/tests/keeps-collection.test.mjs) cover missing fields, conflicting balances, pagination, unavailable data, non-sales, offers and batches. The [browser check](../../system/tests/keeps-collection.browser.mjs) exercises signed-out mobile and desktop views with fixed balances, active and absent listings, missing codes, an index failure, stylesheet loading and playback on both editor hosts. It uses public scripts, simulates a signed-out session and blocks editor writes.
- [x] [Token tests](../../system/tests/keeps-token-record.test.mjs) exercise failed and malformed metadata, shares and locks. [Status tests](../../system/tests/kidlisp-keep-status.test.mjs) exercise missing pieces, index failures and mint eligibility. Live checks made no purchases, listings, mints or schedule changes.

## Release order

### 1 · Make the work reachable

- [ ] Extend the public list beyond positive balances on the active contract. Key historical records by network, contract and token ID. Label superseded and burned records.
- [x] Both [store-kidlisp](https://aesthetic.computer/api/store-kidlisp?code=roz) and [kidlisp-keep](https://aesthetic.computer/api/kidlisp-keep?piece=roz) return v11 token 2 in production. The [shared reader](../../system/backend/kidlisp-read.mjs) fixed a 404. A simulated index outage returned 503 and prevented validation.
- [x] [Buy](https://buy.kidlisp.com/$roz) opened the unlisted work with its holder. Back returned to the public collection after opening a work there.
- [ ] Check social previews and the history of a listing as it closes.
- [ ] Verify the [editor](../../system/public/kidlisp.com/index.html) on the apex and Lab with a signed-in test account. Test wallet messages, callback URLs and cancellation separately from the public handoff.

**Pass when** a signed-out phone opens the same token from Lab, Keep, Buy and a shared link, including after the listing closes. Exercise a listed fixture, an unlisted work, a missing code, a historical token and a temporarily unavailable indexer. No wallet prompt on a read.

### 2 · Show what a collector keeps

- [ ] Lead [Keep](https://keep.kidlisp.com/) with a running work and **Explore Keeps**. Keep **Make a Keep** beside it. Link a running example from the [landing page](../../system/public/kidlisp.com/whats.html) and [Learn](https://learn.kidlisp.com/).
- [x] Open [Technology](https://keep.kidlisp.com/technology) from Keep, Buy, the work page or the editor’s Keep panel. Copy the v11 address and select a token to check its lock and royalty recipients. Missing fields show as unavailable.
- [ ] Keep v11 addressable when a new contract launches.
- [ ] Compare the [registry](../../tezos/contracts.json), [runtime fallbacks](../../system/public/aesthetic.computer/lib/keeps/constants.mjs), [older v3 guide](../../tezos/KEEPS-SYSTEM.md) and hard-coded addresses in [Buy](../../system/public/kidlisp.com/buy.html) and [Technology](../../system/public/kidlisp.com/keeps-tech.html). Resolve the active deployment consistently. Keep historical reads available and block signing if the network or contract is uncertain.
- [x] Keep regression coverage for the holder board’s dotted `account.address` field. Rename first minters and holder albums accurately. Separate listings, transfers and paid sales. Count a sale only on an applied settlement with the matching token transfer in the same operation. Exclude gifts, burns and escrow moves.
- [x] Open the original file on the IPFS host or download its bytes as HTML.
- [ ] Compare the token description, embedded source and current editor version. Preserve the original link when a gateway fails. Label a fresh Oven preview as such.

**Pass when** a collector can find the contract in one click, distinguish a listing price from the mint fee, and independently retrieve and run the file. A gifted token changes the holder view without incrementing sales.

### 3 · Make baking inspectable

| Step | What happens | What changes on Tezos |
| --- | --- | --- |
| Write | Lab or AC stores the source under a short `$code`. KidLisp’s `(bake)` keeps drawing layers between frames. | Nothing |
| Pack | [Oven](../../oven/bundler.mjs) bundles source, dependencies and runtime as HTML. [pack $roz](https://aesthetic.computer/pack~$roz) is a separate export. | Nothing |
| Preview and pin | [Preparation](../../system/netlify/functions/keep-prepare-background.mjs) renders a WebP preview, pins media and prepares metadata. It can reuse cached media or fall back to an older preview. | Nothing |
| Keep | AC checks the piece and prepares a time-limited permit. The wallet signs `keep`. [Confirmation](../../system/netlify/functions/keep-confirm.mjs) records the result in AC. | One token, owner, metadata and a uniqueness key |
| Rebake | Rebuild and pin candidate files. Compare the current and pending content identifiers (CIDs). A preview can change because the runtime or a random frame changed. | Nothing until an authorized update lands |
| Update or lock | The owner may edit unlocked metadata. The original minting wallet can refresh file and presentation fields. Only the owner can permanently lock a token’s metadata. | An applied `edit_metadata` changes the existing token’s references. A lock prevents future edits. |

- [ ] Use the same stage names in [Keep](../../system/public/kidlisp.com/keeps.html) and [AC](../../system/public/aesthetic.computer/disks/keep.mjs). Expose current and pending HTML, preview, metadata, source digest, runtime revision and date. Flag a reused preview. Keep **Rebake**, **Update on Tezos** and **Lock metadata** distinct.
- [ ] Check that the bytes read back from IPFS match the intended files and that the HTML runs with external requests blocked. Test a nested piece, a sound piece requiring a gesture and an interactive piece. Save a receipt with old and new CIDs, operation and lock state. Verify historical files periodically.
- [ ] Test owner, original minter, unrelated wallet, lock, pause, cancellation, expired permit and interrupted confirmation with fixtures or a test network. A failed update must leave the current artifact in place.

**Pass when** a rebake can be inspected and discarded without changing the token. An applied update keeps the token ID, updates the displayed CIDs and preserves the prior receipt.

[Tezos baking](https://docs.tezos.com/architecture/bakers) creates blocks. I found no evidence in this checkout that AC runs a validator. Oven’s [tape baker](../../oven/baker.mjs) converts recordings. Neither operation is required to preview a Keep.

### 4 · Connect the other collections

- [ ] Add a common work view to [the catalog](https://nft.aesthetic.computer/) with collection-specific actions. Start with **Continue painting** on #ugv and **Open in Lab** on $roz. Link related works by public artist handle. Keep dated catalog snapshots distinct from current chain data.
- [ ] Extend to interactive radio dailies and 3D objects, Whistlegraph editions, rax release films and paper PDFs. Preserve each contract, edition size, MIME type, marketplace and original artifact. Keep contributions and braincell purchases outside the art catalog.
- [ ] Test the story with one collector and one artist. Ask the collector to find, play and verify a work that is off the market. Ask the artist to show the last version a collector can run before approving an update. Record where either person gets stuck.

**Pass when** both people can finish without a walkthrough. Defer contract migration, new wallet distribution and any new mint or listing to separate decisions.

### 5 · Keep the daily archive and test a weekly feature

[Episode and chain dates](../../papers/arxiv-many-places/daily.json) · [Market counts](../../papers/arxiv-many-places/market.json) · [Method](../../papers/arxiv-many-places/notes.md)

The automated radio job produced 29 matched HEN mints and Teia listings for episode dates November 15 through December 14. November 25 is missing from this set. Eleven mints landed December 14 UTC. Of the 17 listings with seven days of follow-up, four sold within seven days for 5 tez each. The other twelve were too recent. Keep #ugv’s separate 5 tez settlement out of this count. The painting poll checks for new work separately. The sale alone cannot identify the process that signed its mint.

Across [objkt’s indexed sales](https://data.objkt.com/v3/graphql), 31,969 trades by 1,856 buyer addresses in 30 days totaled 672,044 tez equivalent after the documented exclusions. The latest week had 12,686 sales versus 4,965 the week before, with volume up only 1.7%. This sample gives little reason to raise prices or accelerate production.

1. Track the episode, audio publication, token ID, listing time and settlement independently. Reconcile missing receipts against the chain before retrying. Group catch-up releases in a single archive notice.
2. For four weeks, select one existing work each week with an action visitors can try. Start with #ugv and $roz as public examples of how to use a collected work. For sale comparisons, pair an available feature with an unfeatured listing of similar age, series and price. Keep the daily ask steady during the test.
3. At seven days record availability, settled sales, gross tez and costs. Separately ask a consenting visitor to open a sold work, verify its token, run the file and change a copy. Record task success without linking the session to a wallet. If the file fails, fix access before featuring more pieces. Treat four pairs as a pilot.

## Contract evidence

[Production config](https://aesthetic.computer/api/keeps-config?network=mainnet) selected **FA2 v11** on Tezos mainnet, [`KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB`](https://tzkt.io/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB). [Storage](https://api.tzkt.io/v1/contracts/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/storage) showed minting enabled, 2.5 ꜩ minimum mint fee and 9% artist / 1% platform royalty settings. Marketplace payment depends on the venue and token metadata.

- [Token metadata](https://api.tzkt.io/v1/contracts/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/bigmaps/token_metadata/keys?limit=200) showed 92 active entries. Every `content_hash` decoded to the short code without its dollar sign. For $roz, `726f7a` is `roz`. This key prevents two active Keeps using that key within v11. It does not authenticate the file bytes. Burning releases the key.
- [Locks](https://api.tzkt.io/v1/contracts/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/bigmaps/metadata_locked/keys?limit=200) showed **0 of 92 locked**. The inspector parsed the royalty fields and artifact URIs for all 91 positive holdings outside the burn address. Each named a different IPFS file and specified shares of 9% and 1%. Only the $roz HTML was downloaded for a byte comparison. v11 preserves the stored key and royalty fields across edits. The description and artifact pointer can change. Only the owner can burn. Pausing blocks keeping and editing while transfers remain available.
- [Contract source](../../tezos/kidlisp_keeps_fa2_v11.py) and [deployed interface](https://api.tzkt.io/v1/contracts/KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB/interface) distinguish wallet rights from the AC author check. The administrator controls the fee, pause, treasury, defaults and collection metadata subject to its own lock. The [v12 proposal](../../tezos/V12-SECURITY-THREAT-MODEL.md) is separate from deployed behavior. Evaluate stronger source and artifact commitments there.

## Before deployment

Initial signed-out observations in desktop Chrome on December 15, 2026.

| Surface | Observation |
| --- | --- |
| [KidLisp](https://kidlisp.com/) · [Learn](https://learn.kidlisp.com/) · [Top](https://top.kidlisp.com/) | Home featured $roz and linked Keeps. Learn linked Keeps. Top showed an August 8 snapshot. |
| [Lab](https://lab.kidlisp.com/$roz) · [apex editor](https://kidlisp.com/$roz) | Lab showed the eight lines. Its Keep panel asked for a piece. The apex editor also failed to populate in one run with a `globalDefine` error. An embedded sign-in check reported a callback mismatch. Reproduce these separately before attributing a cause. |
| [Keep](https://keep.kidlisp.com/) · [plural alias](https://keeps.kidlisp.com/) | The plural host redirected. The landing page showed mint instructions. The public $roz route and /kept showed an empty personal index. |
| [Buy](https://buy.kidlisp.com/) | Objkt returned zero active listings and 91 items. [Mainnet balances](https://api.tzkt.io/v1/tokens/balances?token.contract=KT1Q1irsjSZ7EfUN4qHzAB2t7xLBPsAWYwBB&balance.gt=0&limit=200) showed 92 positive balances at 32 distinct addresses. One balance belongs to token 66 at the burn address. |
| [Technology](https://keep.kidlisp.com/technology) · [wallet](https://keep.kidlisp.com/wallet) | The holder board collapsed 92 holdings into one undefined row. The experimental wallet download resolved to HTML. Keep it out of onboarding pending review. |
| IPFS | Retrieved #ugv and $roz. The HTML ran in a fresh Chromium context with external requests blocked. [Frame A](roz-a.png) and [frame B](roz-b.png) were captured two seconds apart. This tests one work in one browser. |

SHA-256 of the retrieved files for repeat checks

```text
50753c71f504587f85bf3ace770adb613716d616385c7d7dba243169d7854252  $roz.html
aed0182a4dc524037aced6b5d1fec9290f916d9496a3c2bc655c29bd5b64728e  ugv.png
```
