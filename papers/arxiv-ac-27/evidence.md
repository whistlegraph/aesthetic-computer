# Evidence for Aesthetic Computer '27

Draft of 2026-12-06. Every figure is to be re-pulled at the December 31 freeze.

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
