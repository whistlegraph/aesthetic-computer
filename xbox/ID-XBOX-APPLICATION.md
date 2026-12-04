# ID@Xbox application — Aesthetic Computer + rax

Paste-ready answers for each form, in the order Xbox asks for them. Written
2026-12-03, the day after Xbox removed concept approval ("Making it easier to
build and ship games on XBOX", Xbox Wire, 2026-12-02). Sources at the bottom.

What changed on 12-02, and why it matters here:

- **No concept approval.** The old 10–15 business-day review is gone. A
  shorter "game information" form replaces it. Publishing agreements usually
  arrive in about 20 minutes, or in up to 10 business days if a policy review
  flags the game.
- **Retail console as dev kit (XRAD).** Every ID@Xbox partner can activate the
  Series X they already own. It needs GDKX from Secure Downloads, not the
  public GDK.
- **Playtest.** Private builds go to up to 10,000 players on PC and console,
  with no certification and no Store page. **This is the fastest real way to
  put AC and rax on consoles.** Single-use review codes start 2026-12-04.
- **Xbox CLI** (public preview, GitHub) scripts Partner Center: game setup,
  sandboxes, test accounts. It fits our agent tooling.
- **PlayFab Foundation Mode** is free for all Xbox titles.

Fields marked **DECIDE** need @jeffrey. Never put tax IDs, a DUNS number or
bank details in this file. They belong in the vault.

---

## 0. Before you start (about 10 minutes)

1. **Use the studio Microsoft account mail@aesthetic.computer** (created
   2026-12-03). The older Individual Partner Center account under @jeffrey's
   personal account is refused by the Xbox portal (error 1003). It keeps
   running Developer Mode on the Series X.
2. Have ready: the legal business name with its suffix, a DUNS number if one
   exists (it speeds up verification), and a shipping address for kits.

## 1. Xbox Partner Dashboard → Xbox onboarding

URL: https://developer.microsoft.com/games/partner/dashboard → **Get started**

| Field | Answer |
| --- | --- |
| Partner name | Aesthetic Dot Computer ("Aesthetic Computer" is taken) |
| Who are you developing as | **Sole proprietor**: @jeffrey's full legal name, as on his tax records (decided 2026-12-03) |
| Contact name / title | legal name (as on the business record) · Founder |
| Business address | from the vault |

Then **sign the NDA** from email. It usually comes in 20 minutes and is sent
by the e-signature provider, not by @microsoft.com, so check spam.

## 2. Enroll to Partner Center

Accept the App Developer Agreement → **Enroll**. Then open **Account
settings → Legal info → Verification Summary** and finish every check
(business documents, domain, the primary contact's ID). Xbox will not let you
submit game information until verification is complete.

## 3. Apply to ID@Xbox

| Field | Answer |
| --- | --- |
| Registered business number | from the vault (EIN). Do not paste it here. |
| Role | **Developer and Publisher** (self-published) |
| Studio website | https://aesthetic.computer |
| Other presence | https://rax.ac · https://oskiewar.com · https://aesthetic.computer/pop |
| Public trailers | **DECIDE**: link the best rax capture and an oskiewar reel |
| Shipping address (kits) | same as business, or the studio |

## 4. Game information form (https://aka.ms/xboxgsf)

Submit **rax** as the game. AC is the runtime and the creative layer inside it.
Xbox categorizes the Store as games, so the submission leads with the world
you walk in, not with "a platform".

| Field | Answer |
| --- | --- |
| Title | rax |
| Developer | Aesthetic Computer |
| Publisher | Aesthetic Computer |
| Platforms | Xbox Series X\|S, Xbox on PC (Windows). Xbox One: no. |
| Already released elsewhere | Yes. Web, playable at https://rax.ac since 2026 (**DECIDE** the exact public date) |
| Target Xbox date | **DECIDE**. Suggested: Playtest Q1 2027, Store Q2 2027 |
| Genre | Sandbox / social / creative |
| Players | 1–16 online (**DECIDE** the cap), with spectators |
| Engine | Proprietary: Aesthetic Computer runtime (QuickJS, native D3D renderer) |

### Short description (one paragraph)

> rax is a shared world built out of small playable programs. You walk public
> paths between pods that other players own, step inside, and use what they
> have made: instruments, toys, little games, generative paintings. Every
> object in rax is code that runs live, and you build new ones by asking for
> them in plain language. rax runs on Aesthetic Computer, a creative-computing
> runtime that people have used on the web, iOS and Mac since 2021.

### Key features

- **A world made of programs.** Kiosks run real Aesthetic Computer pieces:
  drawing tools, synths, games. They are things you play, not a menu.
- **Build by asking.** Players describe an object and the in-world builder
  writes it. Owners arrange their own pods. The plaza and roof stay curated.
- **Shared, live and persistent.** Rooms keep what players built. Arrivals
  and departures never interrupt anyone. Extra visitors spectate with a free
  camera.
- **Movement with depth.** First-person traversal with bunny-hopping, and an
  arena match underneath for players who want competition.
- **Music everywhere.** Instruments such as notepat play in the world, and
  rooms carry sound.
- **One account across devices.** The same world and pods on web, Mac,
  iOS and Xbox.

### Safety and content (say it before they ask)

> Player-made content runs inside a sandboxed interpreter. Builds are data
> that the shipped runtime reads, not downloaded native code. Building is
> gated by default: owners arrange only their own spaces, and public areas are
> curated. On Xbox, all player-created content and text chat will respect Xbox
> privilege and permission checks, player reporting and mute, and show
> gamertags where policy requires.

### Supporting materials

**DECIDE**, as links: a 60–90 s rax walkthrough (paths → pod → kiosk piece →
building), an oskiewar reel to show console-native work, and the
Edge-on-Xbox capture once the console is back on (see "Measure" below).

## 5. Agreements → join

Sign the **Title Licensing Agreement** and the **GDK License Agreement**.
Joining enables the Partner Center product for Xbox services and opens
**XRAD** and **GDKX**. Then complete the **SupplierWeb** invite: choose USD,
and sign in every 60 days or the account is deactivated.

---

## What follows, in order

1. **Activate the Series X with XRAD** (the Xbox Dev Mode app → the
   activation steps on Learn behind ID@Xbox sign-in). Install **GDKX**.
2. **Playtest build.** Bring the GDK console target up on GDKX, package rax
   and its kiosk pieces inside the build (retail builds must not fetch code;
   see `PUBLISHING.md`), wire sign-in, privileges and reporting, then open
   Playtest. Review codes give press and friends access.
3. **Xbox CLI** for sandboxes and test accounts, scripted from `xbox/tools/`.
4. **Achievements** come last (at least 10 and 1000 gamerscore, from the
   rax first-build / first-kiosk / visit-rooms hooks). Under the new policy
   they cannot duplicate achievements for the same experience on another
   platform.

**Measure (no account needed):** turn the console on, open rax.ac in Edge,
and run `RAX_DIAGNOSTICS=1` on the serving rax to read frame gaps and long
tasks. `node xbox/tools/live.mjs screenshot` captures it. On 2026-12-03 the
console at 192.168.1.101 refused Device Portal connections (it was off).

## Sources (fetched 2026-12-03)

- Xbox Wire, 2026-12-02 — https://news.xbox.com/en-us/2026/12/02/making-easier-build-and-ship-games-xbox/
- Xbox partner onboarding — https://docs.xbox.com/home/onboarding.md
- Submit game information — https://docs.xbox.com/publishing/game-publishing/publishing-processes/managed-creators/publishing-processes-game-information.md
- Retail consoles as dev kits (XRAD) — https://docs.xbox.com/home/setup-install/retail-console-dev-kits.md
- Doc index — https://docs.xbox.com/llms.txt
