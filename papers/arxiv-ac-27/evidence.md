# Evidence for Aesthetic Computer '27

First freeze 2026-12-06/07 (the sections below, kept as they were written). Second freeze
2026-12-31: see "Freeze of 2026-12-31" at the end, which supersedes any figure it re-derives.

## Platter consulted
- papers/SCORE.md (request contract, arXiv lane, title-page rule of 2026-11-15)
- papers/VOICE.md
- Rendered Platter index: system/public/papers.aesthetic.computer/platter.html (92 papers)
- Prior paper: papers/arxiv-ac/ac.tex (the '26 figures)
- Companions read for title, date, abstract, conclusion: arxiv-os, arxiv-network-audit,
  arxiv-stack-summer-26, arxiv-pieces, arxiv-plork, arxiv-latency, arxiv-ios-so-far,
  arxiv-free-vs-open, arxiv-rax-naming-play, arxiv-magicians-manual, arxiv-sustainability,
  arxiv-kidlisp
- Layout template: papers/arxiv-rax-naming-play/naming-play.tex

## Repository (commit 3e43c5208a, 2026-12-05)
- Total commits: git rev-list --count HEAD
- Per month and per year: git log --format=%ad --date=format:%Y-%m | sort | uniq -c
- Oven commits: git log --author=Oven (5,911 in all; 5,672 since April 1)
- Claude co-author trailers in 2026: git log --since=2026-01-01 -i --grep="Co-Authored-By: Claude"
- Pieces: ls system/public/aesthetic.computer/disks/*.mjs and *.lisp (top level)
- Function files: git ls-files system/netlify/functions/*.mjs *.js
- Core lines: wc -l on boot.mjs, bios.mjs, lib/disk.mjs, lib/kidlisp.mjs, disks/prompt.mjs
- Per part: git log --diff-filter=A (first commit) and git rev-list --count HEAD -- <dir>
- LICENSE added 2026-09-27, commit 2f16e272ed
- Property count: system/public/network.json

## Database
- GET https://aesthetic.computer/api/metrics?fresh=true, 2026-12-07 04:39 UTC
  (system/netlify/functions/metrics.mjs; chat count is the chat-system collection only)

## Network, 2026-11-07 to 2026-12-07, scope studio
- analytics MCP: network_report (visits, referrers, rax, Braincells, No Paint, Tezos,
  social, apps). Its pieces, audience, handles, search and Google Analytics parts
  timed out and were pulled separately: piece_landings (aesthetic.computer),
  network_audience, handle_usage, search_console (aesthetic.computer, 30 days).
- Google Analytics was not re-pulled.

## Not verified
- The exact day of the lith DNS cutover (inferred from lith/DNS.md and the March 28-29 commits).
- Whether oskiewar's web build signs in with an AC handle.

## Added 2026-12-06, second pass
- Server history: lith/PLAN.md (2026-03-28) lists six machines already running before lith
  (session-server, silo, oven, help, judge, pds). First commits: session-server 2022-12-23,
  at 2025-10-06, oven 2025-10-29, judge 2025-11-14, silo 2026-02-11, help 2026-02-17.
- Visits by day: analytics MCP daily_metrics, 2026-09-23 to 2026-12-06 (75 days), studio
  sites only; client sites (danzballet.studio, drvkforlife.com, regarde.io) left out.
- Host dates: first appearance of each hostname in lith/Caddyfile
  (git log --reverse -S"<host>" -- lith/Caddyfile). The Caddyfile begins 2026-03-28, so a
  host on that date was already answering in March.
- Site marks: papers/favicons/, fetched by papers/bin/favicons.mjs on 2026-12-06.
- Search Console for aesthetic.computer has data from 2026-10-19 only (201 clicks to 12-05).
- Chat: system/netlify/functions/metrics.mjs now also counts chat-clock and chat-sotce
  (edited 2026-12-06, not yet deployed). Re-pull at the freeze.
- Boot telemetry (the `boots` collection, toolchain/boots/report.mjs --days 365) reaches
  further back than the visit rollup. Not run: it needs the database environment.
- Cover candidates: figures/gens/cover-{chairs,tower,stone,devices}.png with prompts beside
  them; chairs and tower passed the illy check, stone and devices are unchecked.
- Changes per site: git log --since=2026-01-01 --oneline -- <site's source path>, with the Oven
  author left out (it only touches papers/). Paths: system/public/<host> for static sites;
  disks/laer-klokken.mjs (laklok), disks/notepat.mjs (notepat.com), sotce-net.mjs (sotce.net),
  xbox/live (oskiewar), rax/ (rax.ac), aesel/ + system/public/aesel, slab/menuband +
  system/public/menuband, system/public/choir + apple/choir, system/public/nopaint.art/ai
  (notepaint.art). "How it is made" lines for laklok.com, notepaint.art and mime.ac are from
  the tree layout, not a read of the routing; check before the freeze.

## Handle federation and AT Protocol (added 2026-12-07)
- Sister-tenant handle lookup: system/backend/authorization.mjs, handleFor and findSisterSub
  (verified email matched across the aesthetic and sotce tenants).
- AT Protocol account creation and handle sync: system/backend/at.mjs
  (createAtprotoAccount from auth0-events.mjs; updateAtprotoHandle from handle.mjs).
- Repository count: https://at.aesthetic.computer/xrpc/com.atproto.sync.listRepos,
  paged to the end on 2026-12-07: 4,203.
- Schemas: at/lexicons/computer/aesthetic/*.json (nine files).
- Room crossing: analytics MCP handle_usage, scope all, 2026-11-07 to 2026-12-07:
  27 handles on sotce.net, none with a piece outside it; 87 handles in laer-klokken or
  laklok (mine left out), 48 with at least one piece outside the chat.
- Not verified: that every one of the nine schemas has records; news, paper, space and
  artwork were not counted.

## Rooms and Money additions (2026-12-07, later)
- Chat counts: /api/metrics 2026-12-07 18:43 UTC: chatMessages 19,395, chatClockMessages 40,611,
  chatSotceMessages 305, sotceSubscribers 119.
- Main chat start: first chat commits 2024-04-02..03 ("persist chat messages to mongo").
  laer-klokken piece added 2025-05-09.
- Main chat closed: jeffrey's statement, 2026-12-07; date of closing not recorded here.
- No Paint Discord ~5,000 members: jeffrey's recollection, not re-counted.
- TikToks: system/public/whistlegraph.org/posts.json, ids 6841668990020979973 (2.9M, 2020-06-23)
  and 6839132556609326341 (1.0M, 2020-06-17, names the Discord).
- Whistlegraph Instagram 83 reels / 24.8M views Jun-Aug 2026: API snapshot 2026-09-02
  (memory note whistlegraph-ig-state).

# Freeze of 2026-12-31

Pulled on neo, 2026-12-31 15:40-16:10 UTC. "Old" is the figure printed in the 12-07 draft.
Nothing here was estimated. Where a source could not be reached or a method could not be
reproduced, the old figure stays in the paper with its date and is listed under
"Kept from 12-07" or "Not verified".

## Repository (local main at 9be884d004, committed 2026-12-30 12:23 -0500)

Caveats first.
- 3e43c5208a, the commit the first freeze counted from, is NOT an ancestor of 9be884d004
  (`git merge-base --is-ancestor` fails): neo's history was re-synced in mid-December. Counts
  at the two commits are comparable but not a strict before/after.
- origin/main was at 018c4fe10d on 12-31 (`git ls-remote origin main`), ahead of this
  checkout. Production served that build (the hash shows in the prompt capture). Repository
  counts are at 9be884d004, not at what production served.
- The checkout moved to aa5ac9f813 at 15:56 UTC while this freeze was being pulled (another
  session). Every repository figure below was then re-run with the revision named explicitly
  (`git ... 9be884d004`), so none of them includes the two later commits.
- The first freeze counted pieces and core lines in the working tree. This freeze counts
  tracked files (`git ls-tree 9be884d004` / `git show 9be884d004:<file>`), so untracked work of other sessions is out.

| Figure | Old | New | How |
| --- | --- | --- | --- |
| Commits, all | 26,509 | 28,409 | `git rev-list --count 9be884d004` |
| Oven commits | 5,911 | 5,926 | `git rev-list --count --author=Oven 9be884d004` (all dated 2026: Mar 239, Apr 2,627, May 3,013, Oct 5, Nov 27, Dec 15) |
| Commits, not the oven | 20,598 | 22,483 | 28,409 - 5,926 |
| Commits dated 2026 | 17,598 | 19,513 | `git log --format=%ad --date=format:%Y \| sort \| uniq -c` (2023-25 unchanged: 2,719 / 2,850 / 3,280; 2022: 47) |
| 2026 without the oven | 11,687 | 13,587 | 19,513 - 5,926; 13,587 / 3,280 = 4.14 |
| Per month, all (author date) | Dec 204 | Jan 1,095 Feb 975 Mar 1,819 Apr 3,603 May 3,489 Jun 465 Jul 999 Aug 1,044 Sep 1,297 Oct 1,216 Nov 1,407 Dec 2,104 | `git log --format=%ad --date=format:%Y-%m`; January was 1,080 in the first freeze (history re-sync) |
| December without the oven | 204 (to 12-05) | 2,089 (to 12-30) | 2,104 - 15 |
| December by area (author date, oven out) | n/a | rax 1,305; system 564; aesel 144 | `git log --perl-regexp --author='^(?!Oven)' --format=%ad --date=format:%Y-%m -- <dir> \| grep -c 2026-12` |
| Claude co-author trailers, 2026 | 4,872 (42%) | 5,437 (40.0% of 13,587) | `git log -i --grep="Co-Authored-By: Claude"`, author date 2026, none by the oven; December 569 of 2,089 (27%) |
| Other co-author trailers, 2026 | not counted | 20 lines on 17 commits | two names, neither an agent (not printed) |
| Built-in pieces, JavaScript | 545 | 640 | `git ls-tree --name-only 9be884d004 system/public/aesthetic.computer/disks/ \| grep -c '\.mjs$'`; same method at 3e43c5208a gives 541 (545 was the working tree) |
| Built-in pieces, KidLisp | 27 | 27 | same, `\.lisp$` |
| Other piece formats | n/a | 11 files | same listing: .js 7, .lua 2, .lp 1, .pjs 1 |
| Server function files | 224 | 242 | `git ls-tree --name-only 9be884d004 system/netlify/functions/ \| grep -cE '\.(mjs\|js)$'` |
| Core runtime lines | 73,861 | 75,806 | `git show 9be884d004:<file> \| wc -l` for boot 2,666, bios 27,090, disk 18,824, kidlisp 16,290, prompt 10,936; same method at 3e43c5208a gives 73,827 |
| Network properties | 44 | 45 | `properties` in system/public/network.json |
| AC Native OS commits | 1,089 | 1,101 | `git rev-list --count 9be884d004 -- fedac/native` |
| AC Native OS C lines | 44,721 | 44,992 | .c + .h under fedac/native/src at 9be884d004 (the old figure reproduces with this method) |
| AC Native OS pieces | 60 (55 + 5) | 62 (57 + 5) | `git ls-tree --name-only 9be884d004 fedac/native/pieces/`, .mjs and .lisp |
| lith commits | 408 | 468 | `-- lith` |
| Caddyfile lines | 2,081 | 2,241 | `wc -l lith/Caddyfile` |
| slab commits / bin entries | 1,126 / 111 | 1,188 / 113 | `-- slab`; `git ls-tree --name-only 9be884d004 slab/bin/` |
| Menu Band commits / Swift lines | 552 / 81,247 | 557 / 81,247 | `-- slab/menuband`; tracked .swift under slab/menuband |
| pop commits | 650 | 698 | `-- pop` |
| pop released / submitted | 15 / 4 | 15 / 5 | `## ... RELEASED` and `## ... SUBMITTED` headings in pop/RELEASES.md |
| oskiewar commits / source lines | 649 / 36,627 | 650 / 36,648 | `-- xbox/live`; `wc -l xbox/live/oskiewar.js` in the working tree (the file is on disk but not tracked in the public repository) |
| Aesel commits | 349 | 488 | `git rev-list --count 9be884d004 -- aesel <its earlier directory>` |
| Aesel version | 0.8.67 | 0.8.154 | aesel/package.json at each commit |
| rax commits | 698 | 1,918 | `-- rax duel` |
| rax in November | 348 + 127 | 613, of which duel 162 | author date 2026-11, `-- rax duel` and `-- duel` |
| rax test files | 103 | 434 | tracked `*.test.mjs` under rax/; same method at 3e43c5208a gives 100 (printed as "from 100") |
| JavaScript pieces added since 12-05 | n/a | 100 added, 1 removed | set difference of the two `ls-tree` listings; 43 of the 100 are names on the roll, 37 of them held won-or-lost games |
| Score files, lines | 169, 102, 52, 132 | 169, 102, 52, 132 + GAMES.md 99 | `wc -l`; GAMES.md first commit e03cc3bb35, 2026-12-28 |
| Games roll | n/a | 86 lines: 12 holders, 40 win, 21 score, 13 match; 4 Roblox, 7 rax | import of system/public/aesthetic.computer/lib/games.mjs |
| Papers on the public index | 92 | 96 | platter.html, rendered 2026-12-26 |

Changes per site (Figure 2), `git log --since=2026-01-01 --oneline --perl-regexp
--author='^(?!Oven)' -- <path>`, paths as in the first freeze: aesthetic.computer 2,490 -> 2,815;
sotce.net 93 -> 92; nopaint.art 40 -> 46 (the /ai folder subtracted); whistlegraph.org 185 -> 189;
notepaint.art 8 -> 8; oskiewar 649 -> 650; jas.life 10 -> 11; papers 468 -> 487; aesel.app 248 -> 402;
notepat.com 175 -> 174; justanothersystem.org 54 -> 56; prompt.ac 19 -> 20; kidlisp.com 660 -> 663;
quiltnet.org 6 -> 6; rax.ac 536 -> 1,757; choir 69 -> 69; menuband 587 -> 592.
- sotce.net and notepat.com are one lower than on 12-06 by the same command (history re-sync).
- laklok.com 17 -> 77: the first freeze counted disks/laer-klokken.mjs only. laklok.com is
  served by disks/laklok.mjs (its header: "Backed by the branded domain laklok.com"); 77 is
  both files. The card's "how it is made" line was corrected to match.
- mime.ac 67 -> not printed: system/public/mime.ac has no history at either commit, so the 67
  cannot be reproduced. Its source is treated as outside the public tree.

December work read from `git log --since=2026-12-07` (subjects only):
- 12-06 37bfeb3b50 laklok: the GPU path is the default.
- 12-09 rax: Again!, the first episode (a 29-second scene filmed on the room's clock).
- 12-12 69956a9717 Release Aesel 0.8.120: an install releases its own edits, signed by an
  enrolled device key. 12-12 a496b3fc3e AC OS: aesel-tui piece. 12-12 Aesel 0.8.112: sign in
  with a phone where there is no browser.
- 12-21 Rax: Survive five waves of zombies together in Foundry and Silt; 12-22 Rax Zombies:
  Open a new room each wave.
- 12-24 Roblox titles: rax activities baked into standalone games.
- 12-28 e03cc3bb35 games: a decree for the genre, a roll of every game.
- 12-29 299bc83a5a prompt: a games button stands where the MIMEs tab was.
- 11-29 e4781bcdbc lp: libprocessing is a piece runtime (github.com/processing/libprocessing).
- 12-07 "Stop relying on prompt.ac: it lapsed (in redemption until 2027-01-02)".
- Origin as a floating skate bowl with a trampoline: several December rax subjects
  ("float the bowl deeper on distributed buoyancy", "widen the bowl trampoline") and the
  12-31 capture.

## Database

GET https://aesthetic.computer/api/metrics?fresh=true, 2026-12-31 15:48 UTC. The answer
carried `"cached": true` although `fresh` was asked for.

| Figure | Old (12-07) | New (12-31) |
| --- | --- | --- |
| handles | 3,289 | 3,451 |
| pieces (user-published) | 295 | 296 |
| paintings | 6,011 | 6,148 |
| kidlisp | 19,419 | 19,870 |
| chatMessages (main room) | 19,395 | 19,395 |
| chatClockMessages (laklok) | 40,629 printed (40,611 at 18:43 UTC) | 42,174 |
| chatSotceMessages | 305 | 305 |
| sotceSubscribers | 119 | 113 |

Derived: since March, handles +650, paintings +1,744, KidLisp +3,626, pieces +31.
162 handles between 12-07 and 12-31; 488 between the '26 count and 12-07.

AT Protocol: https://at.aesthetic.computer/xrpc/com.atproto.sync.listRepos paged to the end
(6 pages of up to 1,000): 4,203, the same as on 12-07. Not explained. Nine lexicon files in
at/lexicons/computer/aesthetic/.

## Visits (analytics MCP daily_metrics, days=100, pulled 12-31)

99 UTC days, 2026-09-23 to 2026-12-30. Client sites (danzballet.studio, drvkforlife.com,
regarde.io) left out, as before. 27 studio hosts.
- By month: Sep (8 days) 2,710; Oct 11,211; Nov 17,557; Dec 1-30 15,943; all 47,421
  (old "All", to 12-06: 34,714 across 22 hosts). Automated, same hosts: 44,982.
- By site, all / Dec: aesthetic.computer 29,001 / 10,891; sotce.net 4,992 / 1,215;
  nopaint.art 4,326 / 981; laklok.com 3,842 / 1,656; whistlegraph.org 1,869 / 446;
  notepaint.art 701 / 84; papers 514 / 179; jas.life 446 / 105; oskiewar.com 431 / 57;
  aesel.app 345 / 110; mime.ac 299 / 47; notepat.com 144 / 12; justanothersystem.org 111;
  kidlisp.com 94; prompt.ac 83 (0 in December); quiltnet.org 28; menuband.app 19; choir.ac 10.
  Fifteen smaller hosts: Oct 167, Nov 151, Dec 160.
- Whole weeks, Monday start, UTC (figures/visits-tikz.tex): Sep 28 2,070; Oct 5 1,877;
  Oct 12 3,131; Oct 19 2,929; Oct 26 2,476; Nov 2 3,786; Nov 9 3,351; Nov 16 4,720;
  Nov 23 4,970; Nov 30 3,712; Dec 7 3,781; Dec 14 3,931; Dec 21 3,459. Partial weeks left
  out: Sep 23-27 (1,692) and Dec 28-30 (1,536).

## Network, 2026-12-01 15:45 UTC to 2026-12-31 15:45 UTC, scope studio

analytics MCP network_report (hours 720). Its audience part failed (ssh to lith timed out)
and was pulled a minute later with network_audience; handle_usage (scope all, limit 500),
piece_landings (aesthetic.computer) and search_console were pulled separately too.

| Figure | Old (11-07 to 12-07) | New (12-01 to 12-31) | Source |
| --- | --- | --- | --- |
| Human / automated visits | 17,580 / 21,051 | 15,982 / 15,706 | network_report visits.totals |
| Human page loads | 11,138 | 12,671 | network_audience humans.boots |
| from Denmark / United States | 5,908 / 3,024 | 5,869 / 3,251 | byCountry (also SG 898, CN 666, HK 324) |
| Language | Danish first | da-DK 4,773 + da 155; en-US 4,391; zh-CN 1,838 | byLanguage |
| Signed-in / anonymous loads | 7,624 / 3,514 | 6,266 / 6,405 | humans.signedIn / anonymous |
| Automated loads that ran the runtime | 20,111 (one crawler 13,755) | 6,814 (Headless Chrome 2,333; Baiduspider 1,594; own oven grabber 1,263; own ac-automation 29) | automated.byFamily |
| Disguised loads / Shanghai clocks | 2,965 / 2,592 | 1,834 / 1,386 | disguised.boots / byClock |
| Prompt landings on aesthetic.computer | 4,636 of 9,245 | 4,789 of 10,813 | piece_landings |
| laer-klokken landings / signed in | 2,382 / 2,206 | 2,414 / 2,062 | piece_landings |
| Active handles | 131 | 127 | handle_usage handles |
| rax connections / with input | 1,358 / 876 | 4,294 / 2,300 | network_report rax |
| rax guest profiles / handles with input | 31 / 11 | 198 / 81 | same |
| Google clicks / impressions | 131 / 3,495 | 92 / 4,854 (11-29 to 12-29) | search_console; name 25 + 1 misspelt, one piece 7 |
| iOS active installs / opens | 40 / 1,109 | 50 / 512 (12-02 to 12-31) | network_report apps.iosUsage |
| App review | 1.4 in the queue | Mac 1.4 and iOS 1.4.1 READY_FOR_SALE | apps.review |
| Tezos | 79.15 tez, $15.60, 28 payments | 21.77 tez, $4.17, 8 payments | network_report tezos |
| Braincell purchases | none | none (Stripe, Apple, tez all 0) | braincells.purchases |
| Braincell spend by product | Aesel $159, studio $6, prompt $4 | Aesel $45.07, prompt $5.52, No Paint $0.61 | braincells.spending.byProduct |

rax walk log (analytics MCP rax_walks, summary, 840 hours, house = my handle),
2026-11-26 to 2026-12-31: 76 handles and 75 guest profiles walked; 21 handles on two days,
9 on four; median handle 3.9 moving minutes; top five 53% of minutes; week from 12-17: 63
handles came, 43 walked. Moving minutes summed over the five weeks: other handles 1,468.3
(24.5 h), house 2,999.3 (50.0 h). rax_openings returned no rows (no paid openings counted).

Rooms (handle_usage rows, mine left out): 83 handles with laer-klokken or laklok in their
landing pieces, activity pieces or laklok_* actions. 52 of them have a piece outside the chat
once prompt, profile and housekeeping pieces (delete, message, trash, list, about, x) are set
aside. The 12-07 figure (48 of 87) did not record its exclusions, so the two are not a trend.
26 of the 83 also carry a `rax_entered` action. Both are floors: a row lists at most 6 landing
pieces, 12 activity pieces and 10 actions. sotce.net: handle_usage property=sotce.net gives 86
activity accounts, 66 without a handle; the 20 with one show no piece but `sotce` (old: 27).

Games (analytics MCP games_report, 72 hours to 12-31 15:47 UTC; counted from 12-29):
140 plays, 91 results, 46 games played, 6 accounts (one mine); list opens 34, 29 from the
prompt's button. The live list showed "79 games" in the 12-31 capture; the roll at 9be884d004
has 74 entries with `ends`. The difference is commit 018c4fe10d (railrax, five one-button rooms),
which production served and this freeze does not count.

## Figure 3 captures (figures/screen-*.png)

Taken 2026-12-31 about 15:52-15:55 UTC from production, signed out, 720 x 900, no edits.
- screen-games.png: `node toolchain/macos/chrome-shot.mjs https://aesthetic.computer/games`.
- screen-prompt.png and screen-rax.png: Playwright driving the installed Chrome headless with
  `--enable-unsafe-webgpu` (the flags rax/test/look-browser.mjs uses), because plain headless
  Chrome drew no world under the prompt. rax.ac entered as a guest; one click to take the
  pointer. `window.rax.state()` listed no other person nearby; the visible name is a guest
  name the server generated. The top-right tag on the prompt page is the served build.
- These are automated visits and are counted as such by the trackers.

## References checked 12-31

- All 14 papers.aesthetic.computer URLs in references.bib answer 200 (one checked as
  application/pdf).
- aaron2016sonic corrected: it is a journal article (International Journal of Performance Arts
  and Digital Media 12(2):171-178, doi 10.1080/14794713.2016.1227593), not an ICLC paper.
- Added and checked against publisher pages: bruckman1998community (CSCW 7(1-2):47-86),
  kleppmann2024bluesky (DIN '24, doi 10.1145/3694809.3700740). Added from memory, not
  re-checked online: oldenburg1989great (Paragon House, 1989), kraut2012building (MIT Press,
  2012). libprocessing: the repository URL is the one in commit e4781bcdbc; its `year` is the
  year it was read.
- Removed as uncited: openprocessing2009, nelson1974computerlib, montfort201210print,
  mcluhan1964understanding, kittler1995nosoftware, staunaes2021stiegler, ukeles1969manifesto.

## Kept from 12-07 (not re-pulled)

- 11-07 to 12-07 window figures quoted for contrast (retention is 35 days).
- 56 hostnames in the Caddyfile: the method was not recorded and three attempts gave 17, 90
  and 91. The figure was taken out of Table 2 and of the network diagram.
- 125 handlers in lith/PLAN.md; 76 spells, 65 passing; 118 KidLisp built-ins; evaluator +7%;
  up to 16 people in a rax room; the New Jersey host since 11-25; No Paint Discord, TikTok and
  Instagram figures; lith DNS dates.

## Build and review, 12-31

- Before: 9 pages, 6,221 words by `pdftotext | wc -w` (after running bibtex; the paper tool alone
  does not run it). After: 11 pages, 7,969 words.
- Build: bibtex + xelatex by hand, then the paper MCP's paper_build so the source bundle is
  regenerated. Figure-Table-QA-Check overview and every page read at 100 dpi or more.
- Layout change: a `\balance` issued from the 22nd reference so the last page's two columns
  end level. No style file was edited.

## Not verified

- Why the AT Protocol repository count did not move in 24 days.
- Where December's 162 handles signed up, and whether rax's guest door sent them.
- When the main chat was closed (the count is unchanged since 12-07).
- Whether "human" loads from zh-CN browsers are people.
- That agents without a trailer account for December's lower Claude share (inference).
- The exact day versions 1.4 / 1.4.1 left review (between 12-07 and 12-31).


# Second pass of 2026-12-31: '26's tables carried forward, every network figure

Done the same day, 16:20-17:00 UTC, after review. Nothing was cut; the paper grew from 11 to 19 pages.

## '26's three tables (papers/arxiv-ac/ac.tex)
| '26 table | Where it is now | Method |
| --- | --- | --- |
| Piece API categories (tab:api) | Table 2, Section 3 | The 28 names '26 printed, each looked up in the reference the runtime serves (`curl https://aesthetic.computer/docs.json`, read 16:23 UTC) and in `lib/disk.mjs` at 9be884d004. 26 are documented under the same name or a parent. `gamepad` is in disk.mjs (`createGamepadAPI`) and not in the reference. `melody` is `lib/melody-parser.mjs`, a library, not a member of the API object. Reference entries by lane: structure 15, interaction 4, graphics 75, sound 9, network 31, number 72, help 11, system 49 = 266 (lanes mjs, kidlisp, l5, processing left out). '26 gave examples, not counts: not strictly comparable. |
| Development activity by period (tab:history) | Table 3, Section 4 | `git log 9be884d004 --format='%aI\|%an'` bucketed by '26's periods, oven apart. Author and committer dates give the same buckets. Dec 2022 47; 2023 2,719; 2024 2,850; Jan-May 2025 318; Jun-Dec 2025 2,962; Jan-Mar 2026 3,650 + 239 oven; Apr-Jun 1,917 + 5,640; Jul-Sep 3,340 + 0; Oct-Dec 4,680 + 47; total 22,483 + 5,926 = 28,409. |
| Platform metrics (tab:adoption) | Table 1, Section 3 | Every '26 row is present. |

Findings on '26's own numbers:
- '26's history rows sum to 11,940 but its printed total is 11,045. The recount through 2025 (8,896) plus '26's 2,149 is exactly 11,045, so the 2023 row (3,766) and the 2024 row (2,698) were wrong and the total right. Commits dated on or before 2026-03-04 now number 11,061 (the count was taken during that day).
- '26's monthly peaks all recount exactly: 2023-09 542, 2024-04 379, 2024-10 336, 2025-10 700, 2025-11 663, 2025-12 525, 2026-01 1,095.
- "API endpoints 78" cannot be reproduced. At a8768073e6 (last commit of 2026-03-04): 108 function files (`git ls-tree --name-only … system/netlify/functions/ | grep -cE '\.(mjs|js)$'`), 70 `/api/` redirect rules in system/netlify.toml. Kept 78; like-for-like is 108 -> 242.
- Same commit: 337 `.mjs` + 18 `.lisp` in disks/ ('26: 336 + 18); core runtime 63,406 lines ('26: 63,309).
- Authors (name + email pairs, oven apart): @jeffrey under 11 spellings 21,810 of 22,483 (97%); three other machine identities 175; 19 other names 498. '26 said about 98% and 14 collaborators; names are not de-duplicated into people.

## Appendix A (appendix-network.tex, generated, 22 tables)
Generated by a script from the saved pulls so no figure was retyped. Sources, all read 2026-12-31:
| Table | Source |
| --- | --- |
| Every property (45 + 1) | `system/public/network.json` at 9be884d004; `daily_metrics` (days=100) for months, human and automated; host dates `git log --reverse -S<host> -- lith/Caddyfile`; signed-in share `network_audience` per property at 16:22 UTC (aesthetic.computer 5,648 of 10,868; laklok.com 622 of 1,798; notepat.com 0 of 17; nopaint.art 2 loads, no share); framed loads `network_audience` walls.byReferrer |
| What a visit did; actions | `network_report` visits.sites and automatedBySite (720 h, 15:45 UTC) |
| Landings by piece | `piece_landings` (aesthetic.computer, 720 h, limit 500) |
| Referrers | `network_report` referrers.visits (25 rows, truncated by the report) |
| Active handles by band; pieces handles landed on | `handle_usage` (720 h, limit 500, scope all); no handle printed |
| Humans; machines; frames | `network_audience` (720 h, 15:47 UTC) |
| Search; Google Analytics in caption | `network_report` search.sites, googleAnalytics |
| rax by week; who returned | `rax_walks` summary (840 h, house jeffrey); `rax_openings` (empty) |
| rax connections | `network_report` rax; 12-07 column from the first freeze |
| Apps; launches; downloads; iOS | `network_report` apps.review, apps.appStore, apps.iosUsage; `daily_metrics` opens and downloads |
| Braincells by model; ledger; Tezos | `network_report` braincells, tezos |
| Chat by room | `/api/metrics` (this file, above) |
| Social accounts | `network_report` social |
| Games | `games_report` (72 h, limit 40) |

Left out of the appendix on purpose: handles, wallet names and buyers, search queries other than the project's name, the model provider's account balance, sotce.net's price and split, client sites.

## network.json entries with no visit figure (19)
lab, learn, keep, buy, pj, device, top and calm .kidlisp.com; rax.ac; data, api, sitemap, nela, p5, news, feed and pals .aesthetic.computer; rdp.jas.life; tv.whistlegraph.org. Of these rax.ac, lab, top and calm.kidlisp.com have a framed-load count; rax.ac has the walk log; tv.whistlegraph.org is counted with whistlegraph.org. The other 14 have no figure of any kind. Whether that is no tracker or no visits was not checked.

## Not reproduced in this pass
- '26's 78 endpoints (above); '26's 2023 and 2024 commit rows (above).
- Per-property signed-in share was pulled 35 minutes after the network-wide audience report, so aesthetic.computer reads 10,868 human loads there and 10,852 in the earlier pull.
- November's detail (35-day retention) and the Nov 7-Dec 7 rax column stand as read on 12-07.
- Games report stops at 40 rows; six played games are not listed.

## Third pass of 2026-12-31 (revision 2)

No figure changed. The paper is framed as the review of 2026 under the '27
title, and its tables are coloured by group.

- Colour families and marks are in `ac-27-colour.sty`. One family per group:
  '26's tables continued (Tables 1 to 3), parts (4), visits (5 to 8, 10),
  audience (9, 11 to 16), rax (17 to 19), apps (20 to 22), money (23, 24),
  rooms and accounts (25, 26), games (27).
- The up, down and level marks compare two printed readings and add no
  number: December against November (Tables 5 and 6), December 1 to 31
  against November 7 to December 7 (Table 18), December 31 against December 7
  (Table 25). The bar in Table 9 is signed-in loads over loads.
- The five cards under the abstract repeat figures from Table 1 and Table 5.
- Site marks come from `papers/favicons/`, filled on this day with
  `node papers/bin/favicons.mjs --network`. Three directory hosts served none
  (`nft`, `nela` and `feed.aesthetic.computer`) and print the grey square, as
  do sites outside the network. A sign-in host (`hi.`) carries its site's mark.
- `appendix-network.tex` is written by `bin/appendix.mjs` from the day's
  saved pulls. The pulls hold handles and are kept out of the repository, in
  the gitignored `figures/archive/pulls/`.
