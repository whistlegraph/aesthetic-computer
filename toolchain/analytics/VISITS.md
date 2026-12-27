# Public website interaction model

The first-party collector is `POST https://aesthetic.computer/api/visit-track`.
The browser module and reviewed host catalog live in
`system/public/aesthetic.computer/lib/visit-{tracker,model}.mjs`.
This supplements Cloudflare request/byte totals, boots, piece logs and stored
replays. It does not export operational records to PostHog.

## What the next 72-hour report can say

| Measure | Definition |
| --- | --- |
| Visit | One visible top-level page load with a random in-memory ID; returning from a private route starts a fresh visit |
| Interacted visit | Visible-page trusted pointer/touch/keyboard/wheel input outside form fields, or focused gamepad input (button or stick beyond 0.5) |
| Engaged visit | An interacted visit with at least 10 seconds of accumulated visible time |
| Action visit | At least one occurrence of a reviewed action during that visit |
| Known automation | WebDriver, recognizable bot UA, explicit render query, or `window.acAutomation = true` |
| Unknown audience | A non-automated visit without interaction evidence |

“Likely human” means non-automated + interacted; it is not proof of personhood.
An automation framework can generate trusted events. Untagged automation may
remain. IPs are not counted as people. No cross-page retention, unique-user,
cross-domain journey or conversion-attribution claims can be made from these
ephemeral IDs. A returning person loading three pages produces three visits.
In-page SPA navigation and Oskiewar's automatic round-URL changes preserve the
visit ID; the surface dimension describes the broad landing category.

Visible-time lower-bound buckets are 0, 10, 30, 60, 180 and 600 seconds.
This is foreground display time, not proof of attention. Polling gaps are
capped at two seconds so sleep/suspension does not fabricate engagement.
All actions are boolean per visit, not totals of clicks, rounds or downloads.
Download clicks do not prove completed downloads. Canvas interaction does not
prove a saved painting. Media starts count only after interaction.

## Actions

Common pages record `link_followed`, `download_clicked`, `canvas_interacted`
and `media_started`, with no destination URL, canvas content or media name.
A media start also records its kind, `audio_started` or `video_started`, from
the element's tag alone. A media element playing a live `MediaStream` (a
camera, microphone or screen preview, or a call) is capture rather than
playback: it records `live_preview_started` and no media start. Records from
before 2026-11-16 counted such previews as `media_started` and carry no kind;
on sotce.net the only media element is the photo editor's camera preview.
Oskiewar additionally records `round_started`, `round_completed` (successful
replay upload), and `match_completed` (uploaded final score reaches five).
These are interaction-qualified, per-visit milestones; the existing replay
collection remains the authority for round totals. A failed upload will not
produce a completion milestone even if the player finished the round.

Product code can call `window.acVisits?.action(name)` for a reviewed action.
New actions must be added to the shared allowlist with a documented success
condition and a test. Do not infer publish/purchase/account success from clicks.

AC pieces running in the worker can send
`{ type: "visit:action", content: { action: "reviewed_name" } }` through their
existing `api.send`. BIOS forwards only the action name to the same collector;
no piece source, notes, command text, media identifiers or account data are sent.
The collector still requires visible-page interaction and respects private
routes, opt-outs and known automation. These hooks do not use PostHog.

| Action | Success condition |
| --- | --- |
| `media_started` | An `<audio>` or `<video>` element with a file or streamed source emitted `playing` after interaction; muted and looping elements qualify, so this is not proof anything was heard |
| `audio_started` / `video_started` | The same event, by element tag; a visit can carry both |
| `live_preview_started` | A media element whose source is a live `MediaStream` emitted `playing`; no device, label or frame is read |
| `canvas_interacted` | Trusted pointer/touch contact with a canvas, or inside AC's marked pointer-transparent display; overlaid DOM controls and keyboard input alone do not qualify |
| `note_played` | Notepat accepts a manual pad, keyboard or MIDI note and triggers its voice path; wrong song notes and Autopat do not qualify; this is not proof of audible output |
| `painting_edited` | No Paint commits an accepted proposal to the artwork and undo history; generated previews do not qualify |
| `recording_started` | The runtime's MediaRecorder emits `start`; recorder requests or permission prompts alone do not qualify |
| `painting_saved` | PNG upload tracking returns a successful media record with a code |
| `rax_entered` | The homepage world opened: the paper finished dropping and the rax frame took pointer focus; the frame loading beneath the curtain does not qualify |
| `painting_signed` | No Paint burns the owner's `@handle` signature into the painting as an accepted step; a painting already signed as its last step does not fire again |
| `piece_made` | notepaint.art turned a painting into a published piece from the # list (Make piece) |
| `notepaint_opened` | A trusted activation (pointer, keyboard or middle-click) of No Paint's HTTPS link to notepaint.art; opening a tab does not prove arrival |
| `notepaint_ad_shown` | No Paint revealed its notepaint sticker (`#notepaint-ad`) over the title art; recorded at the visit's first interaction, since milestones need one, so it is the click-rate denominator for interacted visits |
| `braincells_sheet_shown` | notepaint opened its Braincells sheet: from the chip, the Brains list, or at the limit (not on the way back from Stripe) |
| `braincells_limit_reached` | The sheet opened because Paint or Make piece could not be afforded: the client saw too few Braincells for the chosen brain, or the server answered 402 |
| `braincells_checkout_opened` | `/api/nopaint-wallet` returned a Stripe Checkout URL and notepaint navigated to it; this is not a payment |
| `braincells_purchased` | Back on notepaint, AC looked the Checkout session up with Stripe for this account, saw it paid and granted the pack (`paid: true`); once per session per browser. A click, a return URL or a canceled checkout never sets it |
| `painting_viewed` | notepaint showed someone else's public painting read-only (notepaint.art/<code> or /#code not held by this browser): the painting's public record loaded and its image was placed; recorded at the visit's first interaction. Not proof the image finished loading or was looked at |
| `ac_ad_shown` | No Paint revealed the aesthetic.computer arm of its sticker split; recorded like `notepaint_ad_shown` |
| `ac_opened` | A trusted activation of No Paint's HTTPS sticker link to aesthetic.computer (the split's other arm) |
| `note_written` | notepaint's note field got non-blank text from a trusted keystroke; the text is never sent. The studio vouches for the keystroke, so this marks the visit interacted by keyboard |
| `paint_pressed` | notepaint's Paint was pressed on a painting that could take a move |
| `paint_signin_asked` | Paint opened sign-in because the visitor had no account and no free trial left |
| `paint_failed` | A move came back with a failure shown to the painter (other than out of Braincells, which is `braincells_limit_reached`) |
| `painting_rejected` | No was pressed to turn down or step back a result |
| `teacher_note_opened` | No Paint's "Teaching with No Paint?" / "¿Enseñas con No Paint?" chip opened the teacher note form |
| `teacher_note_sent` | `/api/nopaint-teacher` accepted the form; the note itself is stored in `nopaint-teacher-notes` and mailed to @jeffrey, never in visits |
| `tape_saved` | ZIP/MP4/WebM upload tracking or tape draft finalization returns a successful record with a code; downstream transcoding may still be pending |

MIDI-only use still needs an independently recorded interaction in the visit.
The new creation hooks cover Notepat, No Paint and the shared media upload
paths, not every piece or every recording implementation. These per-visit
flags describe occurrence, not note/stroke totals or unique people. Historical
zeros before these hooks ship mean unmeasured activity, not absence of use.

## Rax audience

The private network report's `rax` summary and `rax_walks.audience` read
Rax's 35-day walk index on lith. A visible, focused world reports once when
observed and once on its first trusted pointer, touch, key or wheel input,
gamepad control, or deliberate XR control. This covers the open prompt sheet
and standalone Rax. A background scene, room preload, simulated movement,
film camera or connection alone supplies no input evidence. Text fields and
Rax's chat and prompt editors are excluded. The client respects AC automation
flags, DNT, GPC and tracking opt-out. The walk index records foreground and control
milestones and the identity at first input. The first eligible foreground observation also records
the connection country from CF-IPCountry and the referring hostname of the
top-level document, when available. Neither a raw IP nor a full URL is stored
in the walk index. Missing sources are unknown. The same 35-day retention
applies. Neither milestone contains key values or coordinates.

Counts use event time. A connection with both observations counts once.
Distinct signed-in handles and distinct guest profiles collapse repeat
connections within each group using the server's existing identities at first
input. A shared browser, cleared storage or a later login can change how a
person appears. Keep the groups separate. Unidentified input stays in its own
connection count. Historical walks carry no input evidence. A null count
means the window contains no audience observations. The web visit milestone
`rax_entered` counts sheet opens separately.

On Lith, `node rax/walks-cli.mjs --sources --hours 168` groups the last
seven days of foreground connections and first controls by referrer. It
reads the existing index and returns counts only. `noReferrer` means the
first observation recorded no referring host. `unrecorded` means the field
was missing or the first observation predates the available lookback.
`search` covers recognized search hosts and cannot establish a query,
ranking or unique person. The report includes AC and standalone Rax.

`node rax/walks-cli.mjs --summary --house jeffrey` (the analytics tool's
`rax_walks` with `summary`) folds the index and motion by week: walkers,
their moving minutes, who came back, time two or more walkers moved in one
room at once, and the guest funnel. It names public handles in its ranking,
as the visit listing does. Guests are browser profiles and FF1 screens are
counted apart. A walker went further than 100 units in the window.

### Rax opening comparisons

A direct visit to the Rax homepage can carry fixed campaign tags. Only the
two approved creative labels and eight test slots are accepted. A visible,
focused open, the first qualified input and the first predicted takeoff
while jumping count once per page, on its original socket. A reconnect can
lose a later milestone. Tags can be shared, so these counts cannot prove
that an impression caused a visit.

The client checks whether the browser already held its game save at startup.
A fresh browser can belong to a returning player. Blocked storage is unknown.
The game server writes only daily counters for each slot, label and save
category in `entry-counts` under the Rax state directory. They expire after
35 UTC days. No identifier, IP, URL or profile value is written there. Never
join these totals to walk records. Reuse a slot only after its counts expire.
Keep individual totals private. DNT, GPC, disabled tracking and automation
exclusions also apply here.

On Lith, `node rax/entry-counts-cli.mjs --days 35` (the analytics tool's
`rax_openings`) sums those counters by slot, label and save category, and by
day. It reads no other file.

## Storage and privacy

`network-visits` stores one document per property + random visit UUID. A
cumulative snapshot with Mongo `$max` and a unique `_id` preserves milestones
despite retries or out-of-order delivery. Automation can be upgraded to true,
never downgraded. A TTL on `expiresAt` expires rows after 35 days; there is no
permanent raw-event stream. Dates come from the server, not the client clock.
The property comes from the HTTPS Origin allowlist, never a submitted hostname.
An origin header and self-reported events are not cryptographic proof of human
activity. The collector rejects unreviewed values and oversized bodies and
uses a bounded, in-memory rate guard (240 requests/minute/source).

No stored IP, user agent, account/handle, full URL, query string, page text,
form value, key or pointer coordinate. The transient rate-limit digest is
process-salted, expires after one minute and never leaves memory. Requests omit
credentials and referrers. No tracking cookies or browser storage are used.
DNT, GPC, `window.acVisitTrackingDisabled = true`, private routes and embedded
frames suppress collection. The disclosure is `/network-privacy.html`.

New visit records include `referrerHost`: the browser-reported referring
hostname, stripped of credentials, path, query and fragment. Local hosts and
IP literals are excluded. Null means direct or unavailable, not necessarily
direct traffic. Older visit records without this field are unmeasured.

Render/test harnesses should set `window.acAutomation = true` before loading
the module, or append `?ac-automation=1`. Existing `social-preview`,
`offline-render` and `jev-vs-jev` parameters also mark automation. Headless
browser QA must remain automated in production verification.

## Readout

No Paint's current studio also sends content-free cumulative control/model
counters to `/api/nopaint-usage`, in the separate `nopaint-usage` collection.
Its in-memory page ID has no account identity or linkage to network visits.
Fixed control IDs cover buttons, dialog closes, model search (occurrence only),
settings changes and reviewed links, including account controls without form
contents. `picked` is intent; `selected` follows a successful model setting;
`switched` requires a different prior selection. Inference `requested`,
`received` and `failed` describe browser observations; server billing receipts
remain authoritative. A received result may subsequently be discarded with No.
No prompt, search text, artwork, email or account identifier is collected.
DNT, GPC, embedded frames, the visit opt-out and known automation suppress this
collector. Records expire after 35 days. Repeated snapshots merge by maximum,
so retries do not multiply counts. Each counter saturates at 10,000 per page.

Run `node --env-file=../.env nopaint-usage-report.mjs --hours 16` from
`/opt/ac/system/backend` on Lith. Control totals group by page-start cohort;
later activity can update that cohort. An empty collection means unmeasured,
not zero use. The report includes existing inference receipts and confirmed
Stripe/Tezos purchases, with aggregate overlap against No Paint request
accounts. That overlap is not product attribution; Apple purchases are not
covered. The current Braincells link is only click intent, not a completed
checkout. Deploy the private product changes and the public privacy/body-limit
changes together before interpreting these new counters.

On Lith:

```sh
cd /opt/ac/system
node --env-file=.env ../toolchain/analytics/visits-report.mjs --hours 72
```

The default scope is **Studio**. Use `--scope clients` for client properties or
`--scope all` for both. Scope applies to every table, time period and earliest
retained event. Classification is derived from the reviewed canonical domain,
including older records; clients never enter the default studio totals.

Optional `--end 2026-09-26T20:00:00Z` makes a report reproducible. Rows group by
property, automation classification and broad surface. Report automation
separately; subtract interacted from visits for unknown audience. The sum of
visible-time buckets is a lower bound, not exact duration. Compare with edge
requests to describe crawler/polling volume, but never subtract these different
instruments to invent a bot count. A report is grouped by visit start: later
milestones can update an earlier cohort. `lastSeenAt` is available for live use.

The earliest retained event indicates available history, not deployment time.
Check the deployment/coverage record before interpreting a zero. Archived
aggregate reports may be kept without visit IDs. No retrospective backfill is
possible for the period before installation.

Reports include `actionVisits` (visits with any reviewed action) and cumulative
`interacted30`, `interacted60`, `interacted180`, `interacted600` visible-time
thresholds. The analytics MCP exposes thresholds under `depth`, keyed by seconds.
The MCP also folds each site's actions by landing surface under
`actionsBySurface`; the surface is where the visit began, not where the action
happened. Action totals overlap; do not sum them to count visits. Lith's daily rollup
retains these counts and each action flag for newly folded days. Previously
written daily rows are unchanged and may lack these fields; missing means
unavailable, not zero. Raw visit reports can still aggregate retained records.

### AC Human Fishery

The analytics MCP's `human_fishery` tool reads Silo's existing `_firehose`
(`silo/server.mjs`, MongoDB change stream → history + WebSocket dashboard),
filters to `network-visits`, and resolves recent, non-automated visits with
interaction. It adds no separate stream or raw event storage. Firehose
throttling/deduplication means this is a sampled operational feed, not a complete
audit log. Call with `{ "minutes": 5, "scope": "studio" }`, then repeat
after at least 15 seconds. Use `startedAfter` (ISO UTC) to watch only new visits
after a deployment. The maximum lookback is 60 minutes and the maximum result
is 200 visits; `truncated` explicitly marks an incomplete snapshot.

Each fish has a temporary name derived from its random visit ID and the UTC
day. Raw visit IDs stay on Lith. The tool exposes only the public property,
broad landing category, arrival/last-report time, visible-time bucket and
reviewed action flags. A fish is one visit, not a person. Same-page actions can
accumulate, but separate page loads and domains cannot be connected. There is
no stored event sequence: compare successive snapshots to see newly observed
milestones, not the exact order or time in which actions occurred. The last
report is the last changed snapshot, not continuous presence or departure.
The tool reads existing data; it adds no browser identifiers or new retention.

The separate `mime` section reads existing `account-activity` and
`network-visits` directly. `mime.events` includes verified-account opens
(prompt swipe/wheel/key/history versus direct), incremental per-piece
`focusedMs`, and returns/exits. Each has a stable opaque `event` key for
poll deduplication, a public handle or account alias, and an account-session
alias. `mime.directPageArrivals` includes non-automated mime.ac arrivals even
before interaction. These can overlap signed-in events and the ordinary fish;
never add them together or use them to infer anonymous identities.
Anonymous prompt swipe-ins remain uncovered. Each list uses `limit` and its
own truncation flag; a truncated result cannot establish that no arrivals were
missed. `startedAfter` bounds MIME event receipt times and direct-page arrival
times, while `minutes` still bounds the snapshot. No new collector or retention
is introduced. Test with `node --test system/tests/human-fishery.test.mjs`.


## Coverage

### AC session recognition on Sotce

`network_recognition({hours:24})` is an SSH-backed aggregate report of a
separate `network-recognition` collection. It counts eligible top-level Sotce
page visits whose existing AC credential can be verified, plus unknowns and
bridge-completion counts. No distinct-account or person count is available.
Do not add these checks to `network-visits` or join their random IDs to fish.

The existing visit tracker imports `network-recognition.mjs` only on Sotce;
no additional Sotce template hook is needed. The module sends a fresh,
in-memory check UUID, then loads a bounded
AC-origin frame. The frame accepts only the allowlisted Sotce parent window,
uses the handed-off AC session or Auth0's **cache-only** token lookup, then
falls back to a four-second OIDC code + PKCE `prompt=none` check of an existing
SSO session. A prompt/consent/MFA requirement fails to unknown. The fallback
token stays only in memory; no refresh token is requested or used. It sends
the credential only to AC's collector and never navigates, opens a popup or
requests storage access. The parent receives completion only,
never a credential, identity or positive/negative account result. The server
verifies through the aesthetic tenant, persists only booleans, and accepts an
upgrade only within one minute of a recorded start. Retries are idempotent.
The check lasts at most ten seconds and stops on hiding, page exit, opt-out or
a private route. The frame also stops on session-storage changes.

Unknown includes an absent/expired token, partitioned or blocked storage,
network failure, a stopped check or a browser restriction. It is **not** a
logged-out/non-member count. This is best-effort recognition, not exhaustive
SSO detection. A verified session is not proof of a human. Known automation and
DNT/GPC are excluded; no bypass of browser storage restrictions is attempted.

Stored fields are `_id` (property + random check UUID), `property`,
`startedAt`, `expiresAt`, `acRecognized`, and `bridgeCompleted`. No account
subject, handle, email, token, IP, UA, referrer or page path is stored. Records
expire after 35 days. Raw credential verification uses the existing authorization
service; existing operational logs remain separate. No PostHog export.

Coverage starts only when this code is deployed; there is no backfill.
From `/opt/ac/system` on Lith:

```sh
node --env-file=.env ../toolchain/analytics/network-recognition-report.mjs '{"hours":24}'
```

### Whistlegraph public room

Filter the visits report to property `whistlegraph.org` and surface `room` for the chat at `/chat`.
This series starts November 22, 2026, after the room launched. Earlier origin requests include
polls, bots and release checks and cannot be backfilled as observed browser visits.
Report accepted posts separately from the `whistlegraph-chat` collection. Message text,
drafts, handles and selected codes are excluded from visit records.

### Whistlegraph referral route

From October 14, the org bumper links to MIME and records
`whistlegraph_mime_clicked` on trusted pointer, keyboard or middle-click
activation. Whistlegraph.app and its www alias redirect permanently to MIME,
so the redirect itself does not create a page visit. MIME arrivals use the
existing MIME visit tracker and may carry a `whistlegraph.org` referrer.
The Whistlegraph report counts current MIME clicks separately from historical
app clicks; its overall org click-through rate includes both bumper destinations.

The former route remains readable in historical visits:

Whistlegraph.org → whistlegraph.app records `whistlegraph_app_clicked` on a
trusted activation of an HTTPS app link (including keyboard and middle-click).
Whistlegraph.app records `whistlegraph_access_clicked` when its reviewed mailto
access link is activated. This means opening a mail draft, not sending email,
joining a waitlist, installing the app, or paying. Both are boolean per visit.
No destination, subject, message, or email identity is collected.

The app uses the same visit collector, automation classification and privacy
opt-outs as the studio sites. Referral hostnames show app arrivals from the org;
the two sites' ephemeral visit IDs are never joined. `linkVersion: 1` marks
visits whose page contains a reviewed link and loads the new measurement.
Old visits and pages without those links are excluded from the click-rate
denominator. Coverage starts with the October 7 deployment; no backfill.

On Lith, from `/opt/ac/system`:

```sh
node --env-file=.env ../toolchain/analytics/whistlegraph-report.mjs --hours 24
```

The report separates automation, org click-through, app arrivals with an org
referrer, and access-link clicks (including those within referred app visits).
Privacy settings or browser link handling can omit referrers; these counts are
not a cross-domain conversion funnel. All counts are grouped by visit start.

### No Paint → notepaint route

From November 2, No Paint's notepaint link records `notepaint_opened`, and
No Paint visits whose page carries that link get `linkVersion: 1`, the
click-rate denominator. On notepaint, a visit spans in-page navigation and
keeps its `referrerHost`, so the actions of visits arriving from nopaint.art
(editing, signing, saving, Make piece) can be counted without joining the two
sites' visit IDs. Referrers can be omitted, so those arrivals are a floor.

From November 3, No Paint also records `notepaint_ad_shown` when its sticker
appears, and the report's click-through is opened ÷ shown among those visits.
The same report sums notepaint's Braincells funnel (sheet shown, limit
reached, checkout opened, purchased) over human arrivals. Purchases are also
in the wallet book; the visit flag says only that a confirmed purchase came
back through notepaint.

From November 4, the sticker is a split. Each No Paint page load draws one
arm at random: notepaint.art (`notepaint_ad_shown`, `notepaint_opened`) or
aesthetic.computer (`ac_ad_shown`, `ac_opened`), same sticker and words.
`?ad=notepaint` or `?ad=ac` pins an arm for checking. Later on November 4 the split ended: every visit now gets the aesthetic.computer arm, and `?ad=notepaint` still shows the other. Read `stickerSplit` from then on as a single arm. The report's
`stickerSplit` follows each arm from shown to opened to arrivals with
nopaint.art as referrer, engaged, and made (an accepted paint on notepaint, a
canvas touch on AC). Engaged per shown is the cleanest comparison.
`notepaintFunnelFromNopaint` counts, among notepaint arrivals from No Paint,
the visits that reached each step: interacted, note written, Paint pressed,
sign-in asked, out of Braincells, move failed, edited, rejected, signed,
saved, piece made.

On Lith, from `/opt/ac/system`:

```sh
node --env-file=.env ../toolchain/analytics/nopaint-report.mjs --hours 24
```

The same report counts what visits cannot see. `classicSaves` reads
`nopaint-classic-paintings`, where the 2021 Construct game's Done button saves
(via server.nopaint.art): total and per UTC day by `savedAt`, first and last
save, codes reserved in the window, and `reservedUnsaved` (reserved, never
saved; TTL removes these after a day, so older windows undercount them). It
never returns codes or images. `teacherNotes` reads `nopaint-teacher-notes`:
a count with each note's day, school and language, plus the form's
`teacher_note_opened`/`teacher_note_sent` visits. Names, emails and messages
stay out; they arrive by mail. The logic lives in `nopaint.mjs`; the analytics
MCP serves it as `nopaint_report` and folds it (minus raw rows) into
`network_report`.

### Account activity and referrers

`POST /api/account-activity` verifies a bearer token through the existing
authorization service. Identity is taken only from the verified account;
submitted user/handle fields are ignored. AC shell piece loads and reviewed
actions use a separate in-memory session and client sequence. Built-in public
piece names are retained; published/inline programs use `published-or-code`.
Sotce uses its own authentication tenant and the broad `sotce` category, without
diary page IDs or contents. Embedded shells and private routes are excluded.
Only signed-in activity after installation is available. Login does not replay
anonymous actions, and there is no join to anonymous visit IDs.

`account-activity` stores server receipt time, verified account subject, tenant,
property, session, sequence, piece, action and referral hostname. Actions dedupe
per piece load; receipt order can differ from client sequence. The endpoint has
no public read route, bounded requests and a per-account rate limit. Rows expire
after 35 days; each site's account deletion removes its tenant's rows. Separate
Sotce identities remain separate accounts. Existing Silo operational firehose
history has its own retention. These records are not sent to PostHog.

The private analytics MCP exposes:

- `account_activity({hours:24, handle:"@handle"})`: verified account events,
  public handles where available, otherwise an account alias, and temporary
  session aliases. Counts are accounts, not unique people. Omit `handle` for
  all recorded accounts. Results are bounded and report truncation.
- `network_referrers({hours:24})`: referral hosts grouped by property, with
  visits, interacted visits and engaged visits. Existing AC boot logs supply
  a separate historical referral table, stripped to hostnames. Do not add boot
  counts to visit counts; they measure different things. Neither table proves
  human identity or a complete marketing attribution chain.

Both default to studio scope and accept `limit` (up to 500). No campaign tags
are collected. Missing data before deployment cannot be reconstructed.
Use `account_activity({hours:24, property:"sotce.net"})` or
`network_referrers({hours:24, property:"sotce.net"})` to isolate Sotce; add
`handle` to follow a particular account with a resolvable public handle.

Sotce's authenticated feed additionally records `sotce_page_viewed` after two
foreground display seconds and `sotce_page_visible_30s` after thirty. Only the
displayed, loaded card qualifies: prefetched pages, flipped backs, transitions,
editors and hidden tabs do not. Time gaps are capped at one second. Returning
to a page after viewing another can produce another milestone; no page key,
number or content leaves the browser through this feed. These indicate display,
not verified reading or unique pages. Canvas and virtualized DOM views are covered.

`sotce_page_touched` requires a newly inserted touch (`touchCreated: true`),
excluding existing touches, the author's own page and failed writes.
`sotce_question_submitted` requires a successful saved question; it is the sole
allowed milestone within `/ask`, with no form content. `/comment`, `/chat`,
`/write` and `/respond` remain excluded. These four Sotce milestones can repeat
within a session and carry client sequence numbers. They remain best-effort
browser reports with server-verified identity; the existing `sotce-touches`
and `sotce-asks` collections are authoritative for saved operation totals.

### Laer Klokken feature use

`/laer-klokken` aliases to `laklok`, the room's one interface, which sends
repeated authenticated feature events. The standalone HTML sister
(`laklok.com/html/`, recorded as `laklok-vector`) was retired on 2026-12-03;
its rows are left out of reports. `lib/laklok-activity.mjs` is the reviewed
catalog: it marks which controls the room still has and which are retired
(kept so past counts still read). On 2026-12-05 the settings pane, the
media-links filter, the language chips and the typed radio words were removed
after a week with no recorded use. It contains no message,
recipient, link, chosen theme or language values. Boot restores and repeated
clicks on the already-selected theme/filter do not count as changes.

The canvas worker uses `account:action`; BIOS passes only the action name to
the first-party account collector. The server verifies identity and rejects Laklok events attributed to another
piece. These detailed counts require sign-in; anonymous visits keep their
existing broad measurements. Opt-outs, private routes and automation guards
still apply. Radio/send/edit/media/navigation events are named `*_requested`
and must not be reported as successful playback, delivery or completed loading.

Use `feature_usage({hours:168})`, optionally with `handle:"@someone"`, for ranked
features, counts per account and UTC daily opens/action counts. Maximum lookback
is 840 hours (35 days), with at most 50 account rows. Top-feature totals cover
all matching accounts even when account detail is truncated. `property` can
restrict to a reviewed host; omitting it includes Laklok served through AC too.

Reports require `featureVersion:1`, so earlier piece opens do not fabricate
unused-feature rows. `notRecorded` means zero recorded uses of a control
supported by that account's observed interface, not proof the control was
visible or unused. Days without events are unobserved. Counts are best effort:
offline use, opt-outs, unloads and rate limits can leave gaps. Repeated Laklok
events are not deduplicated while a prior request is in flight; the client caps
concurrent sends at 20 and the server's per-account rate limit still applies.

### Website installation

The shared AC shell covers AC, notepat.com, nopaint.art, laklok.com and mime.ac
when those domains serve it. Static entry pages cover Whistlegraph, Jas,
KidLisp, Prompt, Aesel, Just Another System, Quiltnet and the public AC paper,
giving, bills, pop, NFT and language front doors. Oskiewar uses its standalone
shell. Sotce uses its function-generated HTML. choir.ac's app page loads the
tracker directly (counted from 2026-12-07). rax.ac is left out on purpose:
the world counts its walkers through the Rax audience above. Client domains on the same DNS
account (false.work, danzballet.studio, regarde.io, drvkforlife.com) are
collected under **Clients**, following explicit authorization. Public landing
pages only; draft/labs/builds hosts are excluded. Shopify uses
`visit-shopify.mjs` and the existing
[Customer Privacy API](https://shopify.dev/docs/api/customer-privacy)
`analyticsProcessingAllowed()` decision. Denial or revocation stops collection;
regrant begins a fresh visit. Merchant settings and consent are never changed.
www aliases roll up to the same property. Reviewed public subdomains are
explicit; unlisted hosts are denied. Archived RDP painting pages and other
static documents without the script are not automatically covered.

Known deployment boundaries discovered September 23, 2026:

- menuband.app `/` redirects to the App Store: no browser visit can fire on
  the redirect. Its hosted support/advanced pages are instrumented. App usage
  and App Store downloads are separate instruments.
- Client regarde.io is on Cloudflare Pages, outside the Lith deploy; deployed
  and browser/database verified September 23.
- Client drvkforlife.com is on Shopify, outside the Lith deploy; live theme
  and consent-allowed browser/database collection verified September 23.
- Client false.work redirects to www.false.work on Squarespace. The Lith
  source is prepared, but live installation requires Squarespace access.
  Do not count it as covered. Danz is deployed and browser/database verified.
- wipppps.world currently serves an external site despite old Lith routing.
- aesthetic.direct and digitpain.com did not answer the initial HTTPS probe;
  local entry sources are prepared, but live coverage is not assumed.
- sotce.net failed this host's TLS probe, but the collector subsequently
  received a non-automated visit and interaction from Sotce. Do not interpret
  a failed local probe as proof that the property is globally unavailable.

The domain allowlist is not a deployment-completion list. Run the coverage
audit after shipping; external deployments require their own source/control
path. Cloudflare's account inventory and Porkbun's registrar inventory were
both consulted; neither alone is a complete list of public web properties.
`visits-deployment.json` preserves the initial front-door audit and the four
properties verified end-to-end through a browser and MongoDB. Measurement
began September 23 at 18:34 UTC; no pre-installation history is invented.

## Verification

```sh
node --test system/tests/visit-tracking.test.mjs
PLAYWRIGHT_CHANNEL=chrome node --test system/tests/visit-tracking-browser.test.mjs
```

The browser check exercises trusted versus synthetic input, form exclusion,
engagement, duplicate installation, private SPA navigation and GPC. Production
checks should use marked automation and verify database milestones as well as
HTTP responses. Do not label a 204 alone as verified measurement.

`visits-clients-deployment.json` records the separate client rollout.

MIME's explicit media controls add `mime_interact`, `mime_scroll_feed`, and
`mime_original_open`. These count **visits with the action**, not total clicks.
Automatic re-locking when a card leaves the viewport does not count as a click.
They use the existing anonymous visit collector, opt-outs, automation flag,
retention, and Studio scope; no post ID or destination URL is added.

The October 14 MIME audit found incomplete coverage. The website's visits
include people with and without handles, without identifying either group.
Its separate `mime-engagement` records measure card visibility and
comment/original opens. Neither collector is a complete interaction stream:
embedded-frame input does not automatically reach the parent visit tracker,
and MIME does not install Laklok's authenticated feature-event collector.
The native MIME reel has no session or feed-interaction collector. Its shared
editor has local diagnostics; inherited account login/logout reporting still
uses the `whistlegraph` device-registry name, which is not evidence of a MIME
feed session. Do not interpret zero MIME account events or absent native
usage as zero users. Laklok's detailed feature events require sign-in;
anonymous Laklok activity only has the broad visit measurements.

For bounded media loading probes, run `node toolchain/analytics/media-speed.mjs
--all-types --out report.json`. Set `MIME_CDP_URL` to a dedicated Chrome's
loopback DevTools URL to include video first-frame timing. The public MIME
catalog supplies samples of shared AC media, not an exhaustive crawl of every
studio domain. The probe reads at most a 128 KiB prefix per asset request and
checks declared MIME against MP4/WebM signatures. Video playback stops at the
first presented frame or a 20-second timeout. Source fetch timings for programs
are not runtime/render-ready timings. Do not compare a prefix download to a
full archive download or interpret one run as a stable network percentile.

## Native app launches

`POST /api/app-open` (`system/netlify/functions/app-open.mjs`) takes
`{app, version, platform, install, fresh}` from our native apps on each launch.
`install` is a random UUID minted on first launch and kept in the app's own
defaults (not the Keychain), so deleting the app forgets it; `fresh` is true
on that first launch. A reinstall therefore looks like a new install; the App
Store report (`app_downloads`) is where redownloads and restores are told apart.
`app-opens` stores one row per app + install + UTC day with the open count,
platform, version and `cf-ipcountry`, and expires rows after 35 days.
Debug builds, dev Electron and `acLaunchPingDisabled` skip the ping.

Readout: `node --env-file=.env ../toolchain/analytics/opens-report.mjs --days 7`
on lith, or the `app_opens` tool in `toolchain/mcp/analytics-mcp.mjs`.

### AC iOS 1.2

The store's 1.1 (4) predates launch telemetry. Version 1.2 (5) uses
`/api/app-session` instead of the older launch endpoint. Its cumulative
snapshots contain only schema/app/version/build/platform, random install and
session UUIDs, session start, foreground seconds and first-observed,
successful-load and canvas-interaction flags. A foreground after background
creates an open; an inactive/active system interruption does not. Background
push delivery never creates an open. Timers pause while inactive. A session
is attributed to its opening UTC day, including time across midnight.

Use `ios_usage` in the analytics MCP or `ios-usage-report.mjs --days 7` on Lith.
Active installs are distinct app-local IDs; returning installs appear on at
least two days in the selected window. Engaged sessions loaded successfully,
received a trusted canvas touch and were active for at least ten seconds.
Foreground time alone does not establish attention. First observed includes
upgrades to this telemetry version, and backup restore may preserve an ID.
Apple's downloads report remains the source for acquisition counts.

Snapshots coalesce locally (128 sessions, seven days), survive process death,
and are acknowledged only after successful delivery. Server `$max` updates
make replay and reordering idempotent. Raw `native-app-sessions` expire after
35 days; `metrics-daily.nativeUsage` retains counts and refreshes the recent
eight days for delayed delivery. No identifiers enter daily rollups or MCP
responses. Settings → Apps → aesthetic → Share app usage disables sending
and discards queued snapshots; Debug builds are silent.

## Signup

On Lith, from `/opt/ac/system`, run:

```sh
node --env-file=.env ../toolchain/analytics/signup-report.mjs --days 35
```

The report compares the last seven days with the previous seven: new Auth0
accounts, current email verification, and those accounts with a handle. Handle
creation by older accounts is counted separately. Deleted or merged accounts
are absent from Auth0's current records. The `users` signup webhook is a
diagnostic, not the account-count source; it was stale at the October 3 baseline.

Web signup attempts record entry source, referrer hostname and cumulative
milestones through authentication, verification and handle completion in
`signup-attempts`. Login and handle-only attempts stay separate. Each attempt
has a random ID, expires after 35 days, and carries no account ID, email, handle,
prompt, full URL or token. DNT, GPC and marked automation are excluded. The
existing `ac_handle_created` product event remains in place.

Use weekly account counts and account-to-handle completion to assess signup
changes; use attempt milestones to locate friction. Attempts are not unique
people, and page visits are not unique visitors. Do not infer a pre-deployment
funnel or divide counts from different coverage windows. The October 3 baseline
is in `reports/2026-10-03-signup-baseline.json`. No scheduled report or growth
target is configured by this change.

## Aesel web measurement

Aesel visits include `aeselVersion: 1`, reviewed landing `route`
(home, support, privacy, app, other), and a nullable `campaign`. Only
`?ac_campaign=instagram-reel`, `?ac_campaign=tiat-qr` and
`?ac_campaign=menu-band` are retained; other query values and paths are discarded.
These describe one page arrival, not a journey or causal conversion attribution.
The report keeps predeployment records under `unmeasured`, never as measured zeros.

The existing visits CLI and `network_referrers` MCP report include an `aesel`
table grouped by route, campaign, referrer and automation. The version indicates
measurement coverage. Automation remains a separate group. New reviewed actions:

| Action | Condition |
| --- | --- |
| `aesel_mac_download_clicked` | Trusted activation of the reviewed AC Aesel DMG endpoint |
| `aesel_windows_download_clicked` | Trusted activation of the reviewed AC Aesel Windows installer endpoint |
| `aesel_signin_completed` | Auth0 redirect completed and authenticated browser session adopted |
| `aesel_creation_published` | A request changed source and the session confirms current source published |
| `aesel_source_export_requested` | Nonempty source was offered as a browser download; save completion is unknown |

The browser's `/try/` actions also use the existing separate account-activity
collector with server-verified credentials and private handle reports. Anonymous
actions still require interaction in that page, so redirect sign-ins may appear
only in account activity. Each action occurs at most once per page visit or
authenticated activity session; creation is not a lifetime-first claim.
Opening a saved piece or auto-publishing the starter does not count as creation.
Existing privacy controls and 35-day retention apply. Native/terminal telemetry
is unchanged; no prompts, source, filenames, accounts or session IDs enter visits.

Ship shared collector/modules with `ac-deploy`, then rebuild the browser client
from the pushed revision with `bash aesel/web/deploy.sh`. Regular monolith
deployment does not rebuild that client.

### MIME prompt journeys and account viewing time

The November 2, 2026 rollout adds `mime_opened`, `mime_closed` and
`mime_piece_viewed` to authenticated `account-activity`, with `activityVersion: 1`.
The parent AC shell records a committed prompt entry as `prompt_swipe`,
`prompt_wheel`, `prompt_key` or `prompt_history`. Canceled pulls do not count.
Standalone MIME records `direct`; signing in while a feed is already open is
`already_open`, never a retroactive attributed swipe. Closing to the prompt,
page exit and navigation have distinct exit reasons.

Each viewing record contains a public `piece_<id>` or `kidlisp_<id>` content ID
and incremental `focusedMs`. This is the dominant card's foreground exposure,
not proof of attention or successful playback. Samples run about once per
second, cap timer gaps at two seconds, and flush on card changes, loss of focus,
exit or every 15 seconds. Reloads, crashes, offline use and failed requests can
lose the final interval. Hidden, covered and parked feeds add no viewing time.
Signed-out and previous-account time is discarded. DNT, GPC, the existing
tracking opt-out and automation exclusion apply. Tokens stay in the parent;
the embedded feed sends only the current public content ID and focus state.

These events use the existing verified-account endpoint, 35-day retention and
account-deletion cleanup. They have no anonymous visit IDs, source code, input,
messages or full URLs. No account activity read API is public.

`mime_journeys({hours:24, handle:"@handle"})` compares prompt MIME entries,
including the swipe subset, against Lær Klokken opens and visible minutes.
It returns account overlap and per-account, per-content MIME foreground time;
direct MIME visits and sign-in while already open remain separate. Account
overlap is within the requested window, not necessarily one session. Choose a
window after rollout for comparisons: older Lær Klokken coverage cannot imply
older MIME non-use. Use `account_activity` for ordered session events.

On Lith, from `/opt/ac/system`:

```sh
node --env-file=.env ../toolchain/analytics/journey-report.mjs mime '{"hours":24}'
```

Validate with `node --test system/tests/account-activity.test.mjs system/tests/feed-activity.test.mjs`.

### No Paint → Notepat (5 November 2026)

The default No Paint title bumper says “Make music on notepat.com!” and links
with the static `ac_campaign=nopaint-music` tag. The `?ad=ac` and
`?ad=notepaint` previews were retired on 8 November 2026; the sticker is
Notepat only, and `ac_ad_shown` / `notepaint_ad_shown` stay in the model for
the rows already recorded. `notepat_ad_shown` follows the existing sticker
measurement: title shown plus subsequent trusted interaction, not all page
impressions. `notepat_opened` records trusted activation of the reviewed host.

Notepat arrivals carry `notepatVersion: 1`, an allowlisted campaign (or null),
and a monotonic `notepatReady` boolean set when instrument boot finishes.
Ready is load coverage and may precede interaction. Manual accepted note starts
set `notepat_note_played` (and the existing `note_played` flag); the eighth
sets `notepat_eight_notes`. A chord may contribute several starts. Autopat is
excluded. No notes, pitch, velocity, phrase, URL, or exact count are transmitted.

Play-duration coverage uses `notepatPlayVersion: 1` and cumulative
`notepatPlaySeconds`: visible time within five seconds of an accepted manual
note start, rounded down to five seconds, capped at 3,600 seconds per visit.
Chords do not multiply the clock. Hidden tabs clear the active window; polling
gaps contribute at most two seconds, and resuming after a pause never fills the
gap retrospectively. Sustained notes beyond five seconds are not counted.
This estimates recent-note activity, not audible duration or attention.
Snapshots merge by maximum and share the existing opt-outs and 35-day TTL.
The pathway report includes measured coverage, player visits, mean and maximum
estimated play seconds, and counts reaching 10/30/60/180/600 seconds by arrival
cohort. Historical rows lacking this version remain unmeasured, not zero.

`notepat_recording_started` marks Rec activation. A nonempty serialized phrase
sets `notepat_recording_completed`; its jump to clock sets
`notepat_playback_requested`. Neither confirms listening or saving a file.
`notepat_amxd_requested` marks the Ableton download control, not completion.
These flags share the document's ephemeral visit ID, including in-page jumps;
no ID crosses sites or survives reload. DNT/GPC/opt-out, hidden-page interaction
exclusion, automated-visit classification and 35-day retention still apply.

`nopaint_report`, `network_report` and `nopaint-report.mjs --hours 24` include
`notepatPathway`: source shown/clicked counts plus destination campaign,
referrer-only, and other cohorts. Older unmeasured arrivals are separate;
no measured arrivals yields null stage counts/rates. Flags indicate milestones
within a visit, not a guaranteed sequence. Source and destination counts are
separate aggregates: shared campaign links, referrer suppression, blocked
tracking, and time boundaries prevent an exact person-by-person conversion.

The temporary Notepat studio footer was removed on 5 November 2026. Its
historical trusted activations retain `notepat_menuband_clicked`, `notepat_os_clicked`, or
`notepat_nopaint_clicked`. These are outbound intent, not confirmed arrivals.
The static `notepat-footer` tag carries no visit ID; destination campaign
coverage must be implemented separately before reporting a joined pathway.
MIDI device names, IDs, messages and musical content stay out of visit analytics.

## Who the traffic is: humans, bots, walls, handles

The visit tracker records only an `automated` flag, so it can count bot
visits but never name them. `toolchain/analytics/boot-audience.mjs` reads
lith's boot telemetry instead (`boots`: user agent, query flags, Cloudflare
country, signed-in handle) and folds each page load into one of three
audiences — **humans** (browser, country, language, signed-in vs anonymous,
pieces, referrer sites), **automated** (bot family such as Googlebot, GPTBot,
Headless Chrome or one of our own render flags, with one example user agent
per family and a one-line explanation of what that bot is and why it loads our
pages, from `EXPLANATIONS` in the same file) and **walls** (embedded iframes,
the kidlisp.com gallery screens).
`handle_usage` folds the same boots per public handle and joins server-verified
account-activity events. Both ship inside `network_report` and as the
`network_audience` / `handle_usage` MCP tools (`journey-report.mjs audience |
handles` over ssh).

A boot exists only when boot.mjs ran. Bots that never execute JavaScript
(curl, python, most scrapers) never boot and are invisible here; Cloudflare's
request totals see those. Do not sum the tracker's automated count with the
boot audience: they are different instruments.
