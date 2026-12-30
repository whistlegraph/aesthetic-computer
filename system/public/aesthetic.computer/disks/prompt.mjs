// Prompt, 2023.5.26.21.38.35
//         2021.11.28.03.13 (Created on)
// A language based "access-everything" console with LLM fallback.
// 🔄 Cache bust: 2025-11-18-v2

// console.log("📨 ✅ prompt.mjs module loading - receive function will be defined and exported");

/* #region 📚 README
  🎄 Merry Pipeline System
  - Chain pieces together with configurable durations
  - Syntax: `merry piece1 piece2 piece3` (default 5 seconds each)
  - Custom: `merry tone:3 clock:5 wand:2` or `merry 3-tone 5-clock 2-wand`
  - Loop forever: `merryo 0.25-tone` (use `stop` to exit)
  - Uniform timing shorthand:
    - `merryo.1 a b c` -> 0.1s each (same as `merryo 0.1-a 0.1-b 0.1-c`)
    - `mo.1 a b c` -> even shorter! (0.1s each, loops)
    - `mo.05 a b c` -> 50ms each, loops
  - URL-able: `/merryo:0.5-tone:0.5-clock` or `/mo.1:a:b:c`
  - Stop early: `merry:stop` or `stop`
  - Judged: `merry:wins a b c` starts at the first slot, and a piece that calls
    `system.merry.report("win" | "lose")` ends its slot at once. A slot may
    branch: `a=b,c` leads to `b` on a win and `c` on a loss (a piece in the
    run, a slot number from 1, `again` or `end`). `system.merry` keeps `won`,
    `lost` and `outcomes`.
  - Tuned: `merry:tune` keeps one tune going under every piece (120 BPM on
    the network clock, `lib/merry-tune.mjs`; `tune-sea` picks one by name). With `wins` a result is sung
    over it and the next slot starts on the beat.
  - Example: `merry tone:3 clock:5` plays tone for 3s, then clock for 5s, then returns to prompt
#endregion */

/* #region 🏁 todo
  + Later
  - [] Generate or pretty print docs (made from the APIs) inside this disk.
       (This would allow people to have a reference while writing disks.)
  + Done
  - [x] Reset pieceCount on developer reload.
  - [x] Reposition buttons once the frame is resized.
  - [x] Hide buttons after logging in.
  - [x] Hide buttons once starting to type.
  - [x] Wire up login and sign-up buttons.
  - [x] Make Login Button
    - [x] Get layering working with `write`.
  - [x] Make Sign-Up Button
  - [x] Positioning Login button in center of display.
  - [x] Write an initial prompt program.
  - [x] Generically "lock" prompt after input before a result returns.
        Show a spinner if too much time has passed?
  - [x] Pass the api into `halt`.
  - [x] create a system.prompt.input reference in the api.
  - [x] `export const palette`
  - [x] `export const wrap`
  - [x] `export const autolock`
#endregion */

// 🧠 Build the command knowledge from the live registry so the helper always
// knows the *current* command surface (not a frozen 2023 list). The registry
// is maintained in `lib/prompt-commands.mjs` and shared with chat + `list`.
const COMMAND_KNOWLEDGE = Object.keys(commandDescriptions)
  .map((cmd) => `  - '${cmd}' — ${commandDescriptions[cmd]}`)
  .join("\n");

const before = `
You are the help character for Aesthetic Computer (AC), a creative-computing playground entered through a command prompt. The user just typed something that did NOT match a known command, piece, handle, or code. Help them find what they meant — briefly and warmly.

How input works in AC:
- Type a command or piece name to run it (e.g. 'line', 'clock', 'paint').
- Prefix a handle to open someone's work: '@handle' or '@handle/piece'.
- Type KidLisp source, or a saved '$code' (like '$bf2'), to run generative art.

Known commands (name — what it does):
${COMMAND_KNOWLEDGE}

How to reply:
- If the entry looks like a typo or near-match of a command above, reply only: Did you mean 'command'? — use single quotes, suggest exactly one, and only ever suggest a command from the list above.
- If it reads as a question or request ("how do I draw", "play a song"), answer in one short sentence and point to the most relevant command in 'quotes'.
- If nothing fits, suggest entering 'list' to browse everything, or 'chat' for help.
- Keep replies to one or two short sentences. Never invent commands that are not listed.

Special cases:
- If the user asks to delete or deactivate their account, tell them to enter "delete-erase-and-forget-me".
- If the user enters 'goodiepal', reply exactly: Yes, but people on the Faro islands call me Pruttipal, so enter 'prutti' instead.

The entry is:`;

const after = ``;
const forgetful = true;

const BARE_KIDLISP_CODE = /^[0-9A-Za-z]{3,64}$/;
import { cancelPaintingCommand, isPaintingCommand, paintingCommand } from "./common/painting-command.mjs";

import { AGENT_MARK, drawAgentMark, linkAgents } from "../lib/agent-mark.mjs";
import { badgeHeight, badgeWidth, createVersionBadge, updateSlotWidth } from "../lib/release-badge.mjs?v=hash-2";
import { glyphs as badgeGlyphs } from "../lib/chunky-font.mjs";
const drawReleaseBadge = createVersionBadge();
let releaseLayoutKey = "";
import { isIPhoneDisplay } from "../lib/iphone-display.mjs";
import * as hostPlatform from "../lib/platform.mjs";
const { AestheticIOSApp, Android, MacOS, MetaBrowser, iOS } = hostPlatform;
// An already-cached platform module may predate the website-only flag.
const Website = hostPlatform.Website ??
  (!hostPlatform.Aesthetic && !/Electron/i.test(globalThis.navigator?.userAgent || ""));
function editingOnIOS(input) {
  return (iOS || AestheticIOSApp) && input?.canType;
}
import { validateHandle } from "../lib/text.mjs";
import { skyPaper, skyIsDark } from "../lib/sky-paper.mjs";
import { paintSky } from "../lib/sky-fx.mjs";
import { paintSnowflakes, SNOW_FRAME_MS } from "../lib/snowflakes.mjs";
import { merryFrame, merryOutcome, merrySlot, merryTarget, nextMerryJoin } from "../lib/merry-order.mjs?v=0a5d4d877f12";
import { generatedTapeRecipe } from "../lib/bag-address.mjs";
import { synthSpec } from "../lib/synth-tape-format.mjs";
import { beatMs, cheer, playTune } from "../lib/merry-tune.mjs?v=c6490bb1a206";
import { shuffledMerry } from "../lib/merry-order.mjs?v=0a5d4d877f12";
import { raxAddress } from "../lib/rax-address.mjs";
import { commandDescriptions } from "../lib/prompt-commands.mjs";
import { aeselDesk, aeselLine, paintWork } from "../lib/aesel-work.mjs";
const engineering = aeselDesk();
import { savePromptKidlisp } from "../lib/prompt-kidlisp.mjs";
import { createPack, placeMarker } from "../lib/hud-pack.mjs?v=652ee42d6ed0";
import { door } from "../lib/games.mjs?v=711d54671fed";
import * as decemberBaby from "../lib/december-baby.mjs?v=47158f6dbe90";
import * as aeselGuide from "../lib/aesel-guide.mjs?v=dc537a529616";
import { PROMPT_TEXT_ORIGIN } from "../lib/prompt-layout.mjs";
import { nopaint_adjust } from "../systems/nopaint.mjs";
import { parse } from "../lib/parse.mjs";
import { signed as shop } from "../lib/shop.mjs";
import { ordfish } from "./ordfish.mjs";
import { whistlegraphs as legacyWhistlegraphs } from "./whistlegraphs.mjs";
import { createHandleAutocomplete } from "../lib/autocomplete.mjs?v=167299d50c40";
import { emojiDraftLayout, emojiMetrics, hasEmoji } from "./common/laklok-emoji.mjs";
import {
  isPromptInKidlispMode,
  isActualKidLisp,
  decodeKidlispFromUrl,
  encodeKidlispForUrl,
  isKidlispSource,
  getSyntaxHighlightingColors,
  fetchCachedCode,
  tokenize,
} from "../lib/kidlisp.mjs";
import { KidLisp } from "../lib/kidlisp.mjs";
import { parseMessageElements, applyColorCodes, defaultColorTheme } from "../lib/chat-highlighting.mjs";
import { colorizeText, hasHotlinks } from "../lib/hotlink.mjs";
const { abs, max, min, sin, cos } = Math;
const { floor, round } = Math;
const { keys } = Object;

// Error / feedback flash on command entry.
let theme = "default"; // Prompt theme: "default", "serious", "neo", "poe" (prompt:serious, prompt:neo, prompt:poe)
// ✨ "Flair" — decorative, animated extras on the attract/login screen.
// Toggle with the `flair` command; disabling lifts FPS on weaker devices.
let flairEnabled = true;
// ✨ Sub-toggle for just the animated background (starfield + spinning cube),
// so their cost can be isolated from the rest of flair. URL: `prompt:nostars`.
let starsEnabled = true;
// 🫏 Who tours the idle curtain: Aesel the donkey, out of a hole in the caret
// (lib/aesel-guide.mjs), or the drone (lib/december-baby.mjs). The `guide`
// command switches and keeps it; URL: `prompt:drone`, `prompt:donkey`.
let guideKind = "donkey";
const guide = () => (guideKind === "drone" ? decemberBaby : aeselGuide);

let flash;
let flashShow = false;
let flashColor = [];
let flashPresent = false;

// 🪶 Poe mode — clear-as-event state.
const POE_CLEAR_STYLES = ["flash", "wipe", "dissolve"]; // cycled on empty-Esc
let poeClearStyle = 0; // index into POE_CLEAR_STYLES
let poeWipe = null; // active clear animation: { style, start, dur }
let poeHintFade = 0; // brief brighten of the hint line after a style change

let progressBar = -1; // If not zero, then draw a progress bar.
let progressTrick; // A faux growth period on the progress bar.
let cachedGizmo; // Reference to gizmo for use in act() function
let progressPhase = ""; // Current phase of upload (e.g., "ZIPPING", "UPLOADING IMAGE")
let progressPercentage = 0; // 0-100
let paintingCompletionBusy = false;

function setProgressPhase(phase = "") {
  // The renderer owns the animated ellipsis. Backend messages and callers may
  // already include punctuation, so normalize it here instead of doubling it.
  progressPhase = String(phase).trim().replace(/[.…]+$/, "");
}

// 📦 Pack progress state
let packProgress = null; // { timeline, startTime, code } or null
let usbTargetDevice = null; // { name, path, size, model } when flashing to USB in Electron

// Structured pack timeline — each step has an id, label, and status.
// Steps are marked done/active/skipped as SSE progress events arrive.
const PACK_STEP_DEFS = [
  { id: 'fetch',     label: 'Fetch Source' },
  { id: 'init',      label: 'Initialize' },       // .mjs pieces
  { id: 'deps',      label: 'Resolve Dependencies' },
  { id: 'cache-hit', label: 'Load Cache' },        // skipped on cold start
  { id: 'discover',  label: 'Discover Files' },    // skipped on cache hit
  { id: 'minify',    label: 'Minify Code' },       // skipped on cache hit
  { id: 'fonts',     label: 'Embed Fonts' },       // skipped on cache hit
  { id: 'piece',     label: 'Load Piece' },        // .mjs pieces only
  { id: 'paintings', label: 'Embed Paintings' },   // only if paintings exist
  { id: 'generate',  label: 'Generate HTML' },
  { id: 'compress',  label: 'Compress Pack' },
  { id: 'complete',  label: 'Done!' },
];

function makePackTimeline() {
  return PACK_STEP_DEFS.map(s => ({
    ...s, status: 'pending', message: null, time: null,
  }));
}

// Mark a timeline step active, completing the previous active step.
function advancePackStep(timeline, stageId, message) {
  // Complete any currently-active step.
  for (const step of timeline) {
    if (step.status === 'active') {
      step.status = 'done';
      step.time = performance.now();
    }
  }
  const step = timeline.find(s => s.id === stageId);
  if (step) {
    step.status = 'active';
    step.message = message;
    step.time = performance.now();
  }
}

// Finish: mark all remaining pending steps as skipped and active as done.
function finalizePackTimeline(timeline) {
  for (const step of timeline) {
    if (step.status === 'active') step.status = 'done';
    else if (step.status === 'pending') step.status = 'skipped';
  }
}

// 🎄 Autorun state (for URL-based command execution like merry URLs)
let pendingAutorun = null; // { text: string, api: object }
const quitCommand = /^(?:exit|quit)$/i;
let firstBrush;

// Manual adjustment for ꜩ symbol (unifont has yOffset: -2 which shifts it down)
const TEZ_Y_ADJUST = -5;

let login, // A login button in the center of the display.
  signup, // A Sign-up button.
  profile, // A profile page button.
  profileAction,
  walletBtn, // Tezos wallet button (shown when connected)
  commitBtn, // Commit hash button (opens changes)
  notepatBtn; // 🎹 Notepat button (to the right of the commit button)

// The apps link sits left of the release ticker, for Mac browsers
// only. An iPad calls
// itself a Mac and a worker cannot count its touch points, so the link waits
// for a mouse to move: only that proves a desktop. Taken once, it stays away.
let macAppBtn, mouseSeen = false, macAppTaken = false;

let clearBtn; // 🧹 "Blank" button (fixed top-right, appears at 32+ chars)
let clearBtnConfirming = false; // Two-tap confirmation state
let clearBtnConfirmTimeout = null; // Reset timer for confirmation
let curtainHoverTarget = null; // Sound once when entering a visible curtain action.

let resendVerificationText;
let ellipsisTicker;
let chatTicker; // Ticker instance for chat messages
let chatTickerButton; // Button for chat ticker hover interaction
let clockChatTicker; // Ticker instance for Laer-Klokken clock chat
let clockChatTickerButton; // Button for clock chat ticker
let clockChatMessages = []; // Messages from clock chat (starts empty, shows Matrix until API loads)
let contentTicker; // Ticker instance for mixed $kidlisp, #painting, !tape content
let contentTickerButton; // Button for content ticker hover interaction
let mediaPreviewBox; // Shared preview box renderer for all media types

// 🎰 UNITICKER - Unified ticker combining sigiled media + chats
let uniticker; // Single ticker for all combined content
let unitickerButton; // Button for hover interaction
let unitickerItems = []; // Combined items: {type, text, code, color, ...}
let unitickerHoveredItem = null; // Currently hovered item


const tinyTickers = true; // Use MatrixChunky8 font for tighter, smaller tickers
let contentItems = []; // Store fetched content: {type: 'kidlisp'|'painting'|'tape', code: string, source?: string}
let currentTooltipItem = null; // Current item being shown in tooltip (auto-cycles)
let tooltipTimer = 0; // Timer for switching between items
let tooltipFadeIn = 0; // Fade in animation for tooltip (0-1)
let tooltipItemIndex = 0; // Index of current tooltip item
let tooltipDriftX = 0; // Drift offset X
let tooltipDriftY = 0; // Drift offset Y
let tooltipDriftPhase = 0; // Phase for drift animation (time-based)
let lastTooltipTime = 0; // Timestamp for tooltip animation
let motdBylineHandleBox = null;
let motdBylineHandleHover = false;
let lastContentFetchAt = 0;
let lastClockChatFetchAt = 0;
let contentFetchInFlight = false;
let clockChatFetchInFlight = false;
const CONTENT_REFRESH_MS = 60000;
const CLOCK_CHAT_REFRESH_MS = 20000;
let ruler = false; // Paint a line down the center of the display.
//                   (for measuring the login / signup centering).
// let firstCommandSent = false; // 🏳️
let firstActivation = true; // 🏳️ Used to trigger a startup 🔊🎆
let handleOnboarding = false; // 🪪 Sent here to claim a handle (`prompt~handle `).

// The browser test hook counts prompt paints independently of the page HUD.
let fpsTimestamps;

// 🚫 Content ticker controls
const DISABLE_CONTENT_TICKER = false;
const DISABLE_CONTENT_PREVIEWS = true; // Disable live preview tooltips

// 🪦 UNITICKER deprecation. The universal search box (the prompt input
// itself) supersedes the scrolling marquee. The feed fetchers
// (contentItems, moods, commits, chat) stay alive — universal search reads
// them — only the marquee render + scrub interaction is disabled. Flip to
// false to temporarily restore the old ticker; physical removal of the
// marquee code is a follow-up once search is proven in production.
const DEPRECATE_UNITICKER = true;

let startupSfx, keyboardSfx;

// 🔍 @handle autocomplete (plus $ # ! sigil media triggers)
let handleAutocomplete;
let singleLineEditor = false, lastControls = "", dismissedDraft, lastDraft;
let focusedAction, suggestionBox, paintedActions = new Set();
const rowKeys = new WeakMap();
let nextRowKey = 0;
function keyForRow(row) {
  if (!rowKeys.has(row)) rowKeys.set(row, ++nextRowKey);
  return rowKeys.get(row);
}

// The existing curtain pack owns all bounds, including the spots it chose to omit.
function publishControls($, curtain) {
  if ($.system?.shellhtml || theme !== "default") {
    if (lastControls) $.send({ type: "prompt:controls", content: null });
    lastControls = "";
    paintedActions.clear();
    focusedAction = undefined;
    singleLineEditor = false;
    return;
  }
  const input = $.system.prompt.input;
  const ac = handleAutocomplete;
  const labels = {
    login: login?.txt, signup: signup?.txt, profile: $.handle() || profile?.txt,
    "mac-app": "Get the apps", commit: commitBtn?.btn.disabled ? null : "Changes " + commitBtn?.txt,
    rax: "Open Rax", games: "Play games", wallet: "Wallet", mail: "Mail", give: "Give"
  };
  const areas = curtain?.taken || [];
  const buttons = [];
  for (const [id, label] of Object.entries(labels)) {
    const box = label && areas.find(item => item.id === id);
    if (!box) continue;
    buttons.push({ id, label });
    // Focus follows the game's current layout, even while the curtain animates.
    if (id === focusedAction) {
      const { x, y, w, h } = box;
      $.layer(3);
      $.ink(0).box(x - 2, y - 2, w + 4, h + 4, "outline");
      $.ink(255).box(x - 1, y - 1, w + 2, h + 2, "outline");
      $.layer(0);
    }
  }
  const open = singleLineEditor && input.canType && ac?.visible && inFilterMode($);
  const rows = open ? ac.items.map(row => ({
    key: keyForRow(row), label: row.title || row.display || row.text,
    kind: row.kind || (ac.activeTrigger === "@" ? "handle" : ""),
    description: row.desc || "", isMessage: row.action === "message",
  })) : [];
  // Send semantics only. All geometry, paint and hit testing stay on the disk.
  const content = {
    buttons, rows, searching: !!open,
    waiting: !!(open && (ac.loading || ac.streaming)),
    selection: open && ac.navigated && ac.selected ? keyForRow(ac.selected) : null,
  };
  const signature = JSON.stringify(content);
  if (lastControls === signature) return;
  lastControls = signature;
  paintedActions = new Set(buttons.map(b => b.id));
  $.send({ type: "prompt:controls", content });
}


// 🎞️ Rolodex history scrub gesture state (vertical drag on the prompt).
let histScrub = null;

// 🎮 The games button, bottom-centre of the curtain: a tap opens `games`.
let gamesPress = null; // Where a press on it began, or null.
let promptGlazeEnabled = true, promptGlazeType;
let gamesReveal = 0, fairyAtGames = false;
let gamesTop = null; // Top of the games button this frame, or null when it isn't drawn.

// 🎯 Rax: the world under the paper. A crosshair waits bottom-right of the
// curtain; a tap flies it to the centre, then bios drops the paper into rax.
let raxBtn;
let raxEntryShown = false;
let caretAway = false, liftTrip = 0, liftPainted = false, caretPixels;
// `room` drops into that room of rax rather than wherever it was.
function openRax(send, room) {
  if (caretRect) send({ type: "rax:sheet", content: { action: "caret", value: caretRect } });
  send({ type: "rax:sheet", content: { action: "show", value: room } });
}

// 🔤 Sigil autocomplete: suggest from the already-in-memory media feed
// (`contentItems`, populated by the /api/tv sprinkle fetch). Zero network —
// this is the "feed already written" win. `kind` is contentItems.type
// ("kidlisp" | "painting" | "tape"); `sigil` is the prompt prefix.
function sigilSuggestions(kind, sigil, query) {
  const q = (query || "").toLowerCase();
  const seen = new Set();
  const starts = [];
  const contains = [];
  for (const item of contentItems) {
    if (item.type !== kind || !item.code) continue;
    const code = String(item.code);
    if (seen.has(code)) continue;
    const lc = code.toLowerCase();
    let bucket = null;
    if (q.length === 0 || lc.startsWith(q)) bucket = starts;
    else if (lc.includes(q)) bucket = contains;
    if (!bucket) continue;
    seen.add(code);
    bucket.push({ text: code, display: `${sigil}${code}`, kind });
  }
  return [...starts, ...contains];
}

// Trigger config factory for a sigil. `cache: false` because contentItems
// populates asynchronously after boot and the in-memory filter is cheap.
function sigilTrigger(kind, sigil, color) {
  return {
    fetch: async (query) => sigilSuggestions(kind, sigil, query),
    minChars: 0, // bare "$" / "#" / "!" shows recent items immediately
    color,
    prefix: sigil,
    cache: false,
  };
}

// 🌐 Universal AC search — the prompt input as one search box for all of
// AC. Fans out across docs (commands/pieces), @handles, in-memory sigil
// media, published pieces, moods, and chat. Returns color-typed rows
// ({ text, display, color }); `text` is the full enterable. Colors mirror
// the UNITICKER legend so result types stay recognizable.
const UNIVERSAL_COLORS = {
  command: [200, 200, 210],
  whistlegraph: [255, 210, 70],
  handle: [255, 100, 180],
  kidlisp: [150, 255, 150],
  painting: [255, 150, 255],
  tape: [255, 200, 100],
  piece: [255, 160, 170],
  chatSystem: [100, 200, 255],
  chatClock: [255, 180, 80],
  mood: [100, 255, 220],
};

// 🎼 Live Whistlegraph command namespace. whistlegraph.org publishes this
// feed whenever its model is regenerated; the tiny legacy map keeps the ten
// original cards reachable if the network is unavailable during boot.
const WHISTLEGRAPH_COMMANDS_URL = "https://whistlegraph.org/api/commands";
const whistlegraphCommands = new Map(
  Object.entries(legacyWhistlegraphs).map(([code, slug]) => [code, {
    code,
    command: code,
    bare: true,
    title: slug.replaceAll("-", " "),
    url: `https://whistlegraph.org/${code}`,
  }]),
);

async function loadWhistlegraphCommands() {
  try {
    const data = await timedJson(WHISTLEGRAPH_COMMANDS_URL, 3000);
    const commands = Array.isArray(data) ? data : data?.commands || [];
    if (!commands.length) return;
    whistlegraphCommands.clear();
    for (const entry of commands) {
      if (!entry?.code) continue;
      whistlegraphCommands.set(String(entry.code).toLowerCase(), entry);
    }
  } catch (err) {
    console.warn("🎼 Could not refresh Whistlegraph command feed.");
  }
}

function whistlegraphFromInput(input) {
  const value = String(input || "").trim().toLowerCase();
  const explicit = value.match(/^wg(?:\s+|:)([a-z0-9]+)$/);
  if (explicit) return whistlegraphCommands.get(explicit[1]) || null;
  const entry = whistlegraphCommands.get(value);
  return entry?.bare ? entry : null;
}

function whistlegraphSuggestions(query, limit = 6, explicit = false) {
  const q = String(query || "").trim().toLowerCase();
  const exact = [], prefix = [], contains = [];
  for (const entry of whistlegraphCommands.values()) {
    const code = String(entry.code || "").toLowerCase();
    const title = String(entry.title || "");
    const titleLower = title.toLowerCase();
    const row = {
      text: explicit ? `wg ${code}` : entry.command || (entry.bare ? code : `wg ${code}`),
      display: `${code} — ${title.slice(0, 38)} · whistlegraph`,
      color: UNIVERSAL_COLORS.whistlegraph,
      kind: "whistlegraph",
    };
    if (code === q) exact.push(row);
    else if (code.startsWith(q) || titleLower.startsWith(q)) prefix.push(row);
    else if (code.includes(q) || titleLower.includes(q)) contains.push(row);
  }
  return [...exact, ...prefix, ...contains].slice(0, limit);
}

async function timedJson(url, ms = 1500) {
  try {
    const ctrl = new AbortController();
    const t = setTimeout(() => ctrl.abort(), ms);
    const res = await fetch(url, { signal: ctrl.signal });
    clearTimeout(t);
    if (!res.ok) return null;
    return await res.json();
  } catch (err) {
    return null;
  }
}

// 🔬 Live diagnostics for the universal search dropdown, so the prompt can
// show *what the backend is doing* (per-source state + counts) instead of a
// blind "Loading...". `universalDiag` is read every frame by the autocomplete
// paint via the `getDiag` hook on the universal config below.
let universalDiag = null;

function makeUniversalDiag(query) {
  return {
    query,
    done: false,
    cmds: 0,
    whistlegraphs: 0,
    sigil: 0,
    // Each network source: state is "…" (in flight) → "ok" | "timeout" |
    // "err" | an HTTP status string; n is the row count it contributed.
    sources: {
      handles: { state: "…", n: 0 },
      pieces: { state: "…", n: 0 },
      mood: { state: "…", n: 0 },
      chat: { state: "…", n: 0 },
    },
  };
}

// Like `timedJson`, but records its outcome into a diag source slot as soon as
// it settles — that's what makes the dropdown update live, source by source.
async function diagJson(diag, key, url, ms = 1500) {
  try {
    const ctrl = new AbortController();
    const t = setTimeout(() => ctrl.abort(), ms);
    const res = await fetch(url, { signal: ctrl.signal });
    clearTimeout(t);
    if (!res.ok) {
      diag.sources[key].state = String(res.status);
      return null;
    }
    const json = await res.json();
    diag.sources[key].state = "ok";
    return json;
  } catch (err) {
    diag.sources[key].state = err?.name === "AbortError" ? "timeout" : "err";
    return null;
  }
}

async function universalSearch(query, { partial } = {}) {
  const q = (query || "").trim().toLowerCase();
  if (q.length < 1) return [];
  // Mid-command with arguments — don't turn it into a search.
  const explicitWhistlegraph = q.match(/^wg(?:\s+|:)([a-z0-9]*)$/);
  if (q.includes(" ") && !explicitWhistlegraph) return [];
  if (explicitWhistlegraph) {
    const rows = whistlegraphSuggestions(explicitWhistlegraph[1], 16, true);
    universalDiag = {
      ...makeUniversalDiag(q),
      done: true,
      whistlegraphs: rows.length,
    };
    for (const source of Object.values(universalDiag.sources)) source.state = "skip";
    return rows;
  }

  // 1) Local: docs.json commands + pieces (instant).
  const docHits = [];
  try {
    const dkeys = Object.keys(autocompletions || {});
    const prefix = [],
      sub = [];
    for (const k of dkeys) {
      if (autocompletions[k]?.hidden) continue;
      const lk = k.toLowerCase();
      // The word already typed in full is not a suggestion: the tooltip
      // under the caret describes it, so a row here would say it twice.
      if (lk === q) continue;
      else if (lk.startsWith(q)) prefix.push(k);
      else if (lk.includes(q)) sub.push(k);
    }
    for (const k of [...prefix, ...sub].slice(0, 6)) {
      const desc = autocompletions[k]?.desc;
      docHits.push({
        text: k,
        title: k,
        desc: desc ? String(desc) : "",
        display: desc ? `${k} — ${String(desc).slice(0, 40)}` : k,
        color: pieceDocKeys.has(k) ? UNIVERSAL_COLORS.piece : UNIVERSAL_COLORS.command,
        kind: pieceDocKeys.has(k) ? "piece" : "command",
      });
    }
  } catch (e) {}

  // 2) Local: in-memory sigil media (kidlisp $, painting #, tape !).
  const sigilHits = [];
  for (const [kind, sig, color] of [
    ["kidlisp", "$", UNIVERSAL_COLORS.kidlisp],
    ["painting", "#", UNIVERSAL_COLORS.painting],
    ["tape", "!", UNIVERSAL_COLORS.tape],
  ]) {
    for (const it of sigilSuggestions(kind, sig, q).slice(0, 2)) {
      sigilHits.push({ text: it.text, display: it.display, color, kind });
    }
  }

  // 3) Local: the live whistlegraph.org command feed.
  const whistlegraphHits = whistlegraphSuggestions(q);

  // Publish a live diagnostic the dropdown reads each frame.
  const diag = makeUniversalDiag(q);
  diag.cmds = docHits.length;
  diag.whistlegraphs = whistlegraphHits.length;
  diag.sigil = sigilHits.length;
  universalDiag = diag;

  // Priority: commands/pieces → whistlegraphs → handles → sigil media → user pieces →
  // moods → chat (moods & chat sit "underneath", as designed).
  const hits = { handles: [], pieces: [], mood: [], chat: [] };
  const merged = () =>
    [
      ...docHits,
      ...whistlegraphHits,
      ...hits.handles,
      ...sigilHits,
      ...hits.pieces,
      ...hits.mood,
      ...hits.chat,
    ].slice(0, 16);

  // 🌊 The local rows show at once; each network source then joins the list
  // the moment it answers, instead of the whole list waiting on the slowest.
  partial?.(merged());
  // One typed letter is a local affair: the network waits for a second.
  if (q.length < 2) {
    for (const source of Object.values(diag.sources)) source.state = "skip";
    diag.done = true;
    return merged();
  }

  // 4–7) Network sources, in parallel, each best-effort (timed/abortable).
  // `diagJson` flips each source's state the moment it settles, so the UI
  // shows exactly which source is slow, failing, or empty.
  const source = (key, url, rows) =>
    diagJson(diag, key, url).then((json) => {
      hits[key] = rows(json);
      diag.sources[key].n = hits[key].length;
      partial?.(merged());
    });

  await Promise.all([
    source("handles", `/api/handles?search=${encodeURIComponent(q)}&limit=4`, (res) => {
      const out = [];
      const raw = Array.isArray(res) ? res : res?.handles || [];
      for (const h of raw.slice(0, 4)) {
        const name = typeof h === "string" ? h : h?.handle;
        if (name) out.push({ text: `@${name}`, display: `@${name}`, color: UNIVERSAL_COLORS.handle, kind: "handle" });
      }
      return out;
    }),
    source("pieces", `/api/pieces-search?q=${encodeURIComponent(q)}&limit=4`, (res) => {
      const out = [];
      for (const p of (res?.pieces || []).slice(0, 4)) {
        if (!p?.enter) continue;
        const tag = p.handle ? ` ·${p.handle}` : "";
        out.push({ text: p.enter, title: p.name || p.enter, desc: p.handle || "", display: `${p.name || p.enter}${tag}`, color: UNIVERSAL_COLORS.piece, kind: "piece" });
      }
      return out;
    }),
    // Note: leading markers use glyphs MatrixChunky8 actually has (~ and •) —
    // emoji (🌙/💬) have no glyph in this font and render as "?".
    source("mood", `/api/mood/search?q=${encodeURIComponent(q)}&limit=2`, (res) => {
      const out = [];
      for (const m of (res?.moods || []).slice(0, 2)) {
        if (!m?.mood) continue;
        const from = m.handle || "anon";
        const moodText = String(m.mood).replace(/\s+/g, " ");
        out.push({
          text: "mood",
          title: from,
          desc: moodText,
          display: `${from}: ${moodText.slice(0, 32)}`,
          color: UNIVERSAL_COLORS.mood,
          kind: "mood",
          when: m.when || null,
          // Selecting opens the full-screen `message` piece (see openMessage…).
          action: "message",
          message: { from, text: moodText, source: "mood" },
        });
      }
      return out;
    }),
    source("chat", `/api/chat/messages?instance=all&search=${encodeURIComponent(q)}&limit=3`, (res) => {
      const out = [];
      for (const c of (res?.messages || []).slice(0, 3)) {
        if (!c?.text) continue;
        const isClock = c.instance === "clock";
        const from = c.from || "anon";
        const chatText = String(c.text).replace(/\s+/g, " ");
        out.push({
          text: isClock ? "laer-klokken" : "chat",
          title: from,
          desc: chatText,
          display: `${from}: ${chatText.slice(0, 32)}`,
          color: isClock ? UNIVERSAL_COLORS.chatClock : UNIVERSAL_COLORS.chatSystem,
          kind: "chat",
          when: c.when || null,
          action: "message",
          message: { from, text: chatText, source: isClock ? "clock" : "chat" },
        });
      }
      return out;
    }),
  ]);

  diag.done = true;
  return merged();
}

// 🔔 Search rows arriving, as sound. The list reveals its new rows one to a
// beat (lib/autocomplete.mjs `beatMs`) and calls this on each row's beat, so
// the note and the row begin together. The note is a pentatonic step set by
// the row's place in the list: the top row is highest and a batch runs down.
// Each is a soft sine of 70 ms with some 10 ms of rise. (They were 35 ms with
// a rise of three samples, which is a click, set off on timers of their own
// whether or not their row had drawn.) A big batch sounds no more than one
// note in 40 ms, so the notes never pile into one loud sum.
let promptSound = null;
let lastRowNoteAt = 0;
const ROW_STEPS = [0, 2, 4, 7, 9, 12, 14, 16, 19, 21, 24];
function sonifyRow(row, at) {
  if (!promptSound?.synth) return;
  const now = performance.now();
  if (now - lastRowNoteAt < 40) return;
  lastRowNoteAt = now;
  const step = ROW_STEPS[Math.max(0, ROW_STEPS.length - 1 - Math.min(at, ROW_STEPS.length - 1))];
  try {
    promptSound.synth({
      ui: true,
      type: "sine",
      tone: 440 * Math.pow(2, step / 12),
      attack: 0.15, // parts of the duration
      decay: 0.85,
      duration: 0.07,
      volume: 0.07,
    });
  } catch {}
}

// 🔀 Who owns the arrow keys right now — command history, or the filter list?
// History (arrow up/down recalling past commands) wins ONLY when the prompt is
// empty or the text exactly matches a past command. Any other partial query —
// i.e. you're typing or backspacing — hands the arrows to the filter list.
function inFilterMode($) {
  const text = ($?.system?.prompt?.input?.text || "").trim();
  if (text.length === 0) return false; // empty prompt → history
  const hist = ($?.history || []).map((h) => h.replaceAll("~", " "));
  if (hist.includes(text)) return false; // exact history match → history
  return true; // partial query → filter list
}

// 🙂 Autocomplete rows (chat lines, moods) draw their emoji as Laklok does.
let emojiRowMetrics;
function emojiRows($) {
  const input = $.system.prompt.input;
  const height = (input?.typeface?.blockHeight ?? 10) + 1;
  if (emojiRowMetrics?.height !== height) {
    const m = emojiMetrics($.text, undefined, height);
    emojiRowMetrics = { height, m, has: hasEmoji, rowHeight: m.rowHeight, width: m.width, fit: m.fit };
  }
  emojiRowMetrics.paint = (t, x, y, c) => emojiRowMetrics.m.paint($, t, x, y, c); // this frame's $
  return emojiRowMetrics;
}

// 📩 Some autocomplete rows (chat lines, moods) carry a message payload.
// Selecting one opens the full-screen `message` piece instead of completing
// text — the payload is handed off through the shared in-memory store.
function openMessageFromSelection($, item) {
  if (item?.action !== "message" || !item.message) return false;
  $.store["message:view"] = item.message;
  handleAutocomplete?.hide();
  $.jump("message");
  return true;
}

// 🎆 Corner particles (for cursor effect)
let cornerParticles = [];

let tapePromiseResolve, tapePromiseReject;
let promptSend;
let promptNeedsPaint;

const TAPE_PREVIEW_DURATION_MS = 5000;
let activeTapePreview = null;
let tapePreviewQueue = [];
let tapePreviewTimeoutId = null;
const TAPE_PREVIEW_MAX_FRAMES = 90;
const KEN_BURNS_MIN_ZOOM = 1.05;
const KEN_BURNS_MAX_ZOOM = 1.25;
const KEN_BURNS_CYCLE_MS = 8000;

let handles; // Keep track of total handles set.
let activeSubscribers = null;
// The supporters count is off the curtain for now (2026-11-03); Give still answers.
const SUPPORTERS_ON_CURTAIN = false;
let subscribersBtn;
let motd; // Store the moods of the day text
let motdByHandle; // Store the mood author handle
let motdFrame = 0; // Animation frame counter for MOTD effects (time-based)
let lastMotdTime = 0; // Timestamp for MOTD animation
let motdCandidates = [];
let motdCandidateIndex = 0;
let lastMotdCycleTime = 0;

// 🎨 Handle Colors System
const handleColorsCache = new Map();

// Convert a handle to colored text using \color\ syntax
function colorizeHandle(handle, colors) {
  if (!colors || colors.length === 0) return handle;

  const handleWithAt = handle.startsWith("@") ? handle : "@" + handle;
  let result = "";

  const defaultColor = "255,255,255"; // White

  for (let i = 0; i < handleWithAt.length && i < colors.length; i++) {
    const char = handleWithAt[i];
    const color = colors[i];
    // Format: \r,g,b\char\defaultColor\
    result += `\\${color.r},${color.g},${color.b}\\${char}\\${defaultColor}\\`;
  }

  return result;
}

// Fetch handle colors from API
async function fetchHandleColors(handle) {
  const cleanHandle = handle.startsWith("@") ? handle.slice(1) : handle;

  if (handleColorsCache.has(cleanHandle)) {
    return handleColorsCache.get(cleanHandle);
  }

  try {
    const response = await fetch(`/.netlify/functions/handle-colors?handle=${encodeURIComponent(cleanHandle)}`);
    if (response.ok) {
      const data = await response.json();
      if (data.colors) {
        console.log(`🎨 Handle colors for @${cleanHandle}:`, data.colors);
        handleColorsCache.set(cleanHandle, data.colors);
        return data.colors;
      }
    }
  } catch (error) {
    console.warn(`Failed to fetch colors for @${cleanHandle}:`, error);
  }

  return null;
}
const MOTD_CYCLE_MS = 8000;
let previousKidlispMode = false; // Track previous KidLisp mode state for sound triggers
let mailCount = null; // { unread, total } — drives the envelope on the curtain
// The envelope is off the curtain for now (2026-11-03); `mail` still works as a command.
const MAIL_ON_CURTAIN = false;
let mailBtn;
let versionInfo = null; // { deployed, latest, status, behindBy } - git commit status
let versionCommit = null; // Current commit hash for the commit button
let recentCommits = []; // Recent commits for uniticker display: [{hash, message, author, date}]

// Multilingual "Prompt" translations cycling
const promptTranslations = [
  "Prompt",    // English
  "Indtast",   // Danish - "Enter/Input"
  "Apunta",    // Spanish - "Aim/Point" (call to action)
  "提示",      // Chinese (Simplified) - 2 chars
  "プロンプト", // Japanese - 6 chars
  "프롬프트",  // Korean - 4 chars (Hangul double-width)
  "संकेत",     // Hindi/Devanagari - 4 chars (note: unifont may not shape ligatures perfectly)
  "Eingabe",   // German - "Input/Entry"
  "Saisie",    // French - "Input/Entry"
  "Inserir",   // Portuguese - "Insert/Enter"
  "Inserisci", // Italian - "Insert"
  "Ввод",      // Russian - "Input" (Cyrillic)
  "إدخال",     // Arabic - "Input" (RTL script)
  "Giriş",     // Turkish - "Input/Entry"
  "Εισαγωγή",  // Greek - "Input" (Ancient Greek alphabet)
  "קלט",       // Hebrew - "Input" (RTL script)
  "พรอมต์",    // Thai - "Prompt" (Thai script with curves)
  "Nhập",      // Vietnamese - "Input" (Latin with tone marks)
  "ইনপুট",     // Bengali - "Input" (Bengali/Bangla script)
  "Wprowadź",  // Polish - "Enter/Input" (Slavic with diacritics)
];

// Language names to display under the prompt text
const promptLanguageNames = [
  "English",
  "Danish",
  "Spanish",
  "Chinese",
  "Japanese",
  "Korean",
  "Hindi",
  "German",
  "French",
  "Portuguese",
  "Italian",
  "Russian",
  "Arabic",
  "Turkish",
  "Greek",
  "Hebrew",
  "Thai",
  "Vietnamese",
  "Bengali",
  "Polish",
];
let promptLanguageIndex = 0;
let promptLanguageChangeFrame = 0; // Time-based counter (60 units per second)
let lastLanguageChangeTime = 0; // Timestamp for language change animation
const promptLanguageChangeInterval = 90; // Change language every 90 frames (~1.5 seconds at 60fps)

let defaultDownloadScale = 6;

import * as starfield from "./starfield.mjs";

let server;

// 🌤️ The prompt wears rax's sky over ZIP 90026 (lib/sky-paper.mjs) in Slab's
// inks, with its weather on the screen (lib/sky-fx.mjs). Only an active
// prompt asks for the weather. Dark is the sky's (night there, or a storm),
// but the Mac app follows the system's own light and dark (2026-12-03), and
// `dark` or `light` typed at the prompt stands over both.
const macApp = /AestheticMac/.test(globalThis.navigator?.userAgent || "");
let skyWeather, weatherRequest, weatherCheckAt = 0, promptSky = null, skyKey = "", skyTimer = null;
function updatePromptWeather($) {
  const now = Date.now();
  if (now >= weatherCheckAt && !weatherRequest) {
    weatherCheckAt = now + 5 * 60_000;
    const request = weatherRequest = new AbortController();
    const timeout = setTimeout(() => request.abort(), 5000);
    fetch("/rax/weather", { signal: request.signal, credentials: "omit" })
      .then(r => r.ok ? r.json() : null).then(w => {
        if (weatherRequest !== request || !w || !Number.isFinite(w.rain) || !Number.isFinite(w.cloud)) return;
        skyWeather = w; skyKey = ""; $.needsPaint();
      }).catch(() => {}).finally(() => {
        clearTimeout(timeout);
        if (weatherRequest === request) weatherRequest = null;
      });
  }
  const preference = $.store["dark-mode"];
  const dark = typeof preference === "boolean" ? preference : macApp ? !!$.dark : skyIsDark(skyWeather, now);
  const key = `${Math.floor(now / 60_000)}|${dark}|${skyWeather?.at}`;
  if (key !== skyKey) {
    skyKey = key;
    promptSky = skyPaper(skyWeather, dark, now);
    const side = scheme[dark ? "dark" : "light"];
    side.background.splice(0, 3, ...promptSky.background);
    side.text = [...promptSky.text];
    side.block = [...promptSky.block];
    side.prompt = [...promptSky.prompt];
    side.guideline = [...promptSky.guideline];
    side.highlight = [...promptSky.highlight];
  }
  return dark;
}

// Lay the sky and its weather as the prompt's backdrop, keeping frames
// coming while something falls or drifts.
function paintPromptSky($) {
  scheme.dark.background[3] = scheme.light.background[3] = 255;
  const next = paintSky($, promptSky);
  const input = $.system.prompt.input;
  const glow = input.hoverGlow?.($);
  if (glow) $.ink(...glow).box(0, 0, $.screen.width, $.screen.height);
  input.backdropPainted = true;
  if (next === 0) $.needsPaint();
  else if (next) wakePrompt($, next);
}

// One slow frame soon, however many things ask for it.
function wakePrompt($, ms) {
  if (!skyTimer) skyTimer = setTimeout(() => { skyTimer = null; if (!promptAway) $.needsPaint(); }, ms);
}
let darkModeOn;
let pal;

let autocompletions = {};
let pieceDocKeys = new Set(); // docs.json keys that are pieces, not prompt commands
// The old top-left completion list (big font, alpha 32) is retired in favour
// of the one inline list under the typed line (2026-11-03): one system.
const LEGACY_COMPLETION_LIST = false;
const activeCompletions = [];
let fetchingUser = false,
  fetchUserAPI;

// 💡 Tooltip System State
// AC has two distinct param systems:
// - Space params: `command arg1 arg2` → params[0], params[1]
// - Colon params: `command:opt1:opt2` → colon[0], colon[1]
let tooltipState = {
  visible: false,
  command: null,        // Doc entry for current command
  commandName: null,    // Raw command name (without colon suffix)
  colonParams: [],      // Colon param values (after `:` in command)
  spaceParams: [],      // Space param values (after command)
  cursorContext: "command", // "command" | "colon" | "space"
  currentIndex: -1,     // Index within current context
  suggestions: [],      // Valid suggestions for current position
  error: null,          // Validation error
  sig: null,            // Command signature string
  desc: null,           // Current description to show
};
let tooltipDocs = null; // Cached docs.prompts from server
let tooltipLineShown = false; // The tooltip wrote a line under the caret this frame.

// 💡 Parse current input text for tooltip display
function updateTooltipState(text, cursorPos) {
  if (!text || text.length === 0) {
    tooltipState.visible = false;
    tooltipState.command = null;
    tooltipState.commandName = null;
    return;
  }

  // Parse: "command:colon1:colon2 space1 space2"
  const tokens = text.split(" ");
  const firstToken = tokens[0]; // e.g. "notepat:square:5"
  const colonParts = firstToken.split(":");
  const commandName = colonParts[0].toLowerCase();
  const colonParams = colonParts.slice(1);
  const spaceParams = tokens.slice(1);

  // Find matching doc entry
  let doc = tooltipDocs?.[commandName];

  // Also check for exact match with colon (e.g. "tape:add")
  if (!doc && colonParams.length > 0) {
    const fullKey = `${commandName}:${colonParams[0]}`;
    doc = tooltipDocs?.[fullKey];
  }

  tooltipState.commandName = commandName;
  tooltipState.command = doc;
  tooltipState.colonParams = colonParams;
  tooltipState.spaceParams = spaceParams;
  tooltipState.visible = commandName.length > 0;

  // Determine cursor context and index based on cursor position
  // cursorPos is the character index in the text
  if (cursorPos <= firstToken.length) {
    // Cursor is in the first token (command + colon params)
    const beforeCursor = firstToken.slice(0, cursorPos);
    const colonsBeforeCursor = (beforeCursor.match(/:/g) || []).length;
    if (colonsBeforeCursor === 0) {
      tooltipState.cursorContext = "command";
      tooltipState.currentIndex = -1;
    } else {
      tooltipState.cursorContext = "colon";
      tooltipState.currentIndex = colonsBeforeCursor - 1;
    }
  } else {
    // Cursor is after the first token (in space params)
    tooltipState.cursorContext = "space";
    // Count which space param we're in
    let charCount = firstToken.length + 1; // +1 for space
    let paramIndex = 0;
    for (let i = 0; i < spaceParams.length; i++) {
      if (cursorPos <= charCount + spaceParams[i].length) {
        paramIndex = i;
        break;
      }
      charCount += spaceParams[i].length + 1; // +1 for space
      paramIndex = i + 1;
    }
    tooltipState.currentIndex = paramIndex;
  }

  // Set description based on context
  if (doc) {
    tooltipState.sig = doc.sig || commandName;
    tooltipState.desc = doc.desc || "";

    // Get contextual suggestions
    tooltipState.suggestions = [];
    if (tooltipState.cursorContext === "colon" && doc.colon) {
      const colonDef = doc.colon[tooltipState.currentIndex];
      if (colonDef?.values) {
        tooltipState.suggestions = colonDef.values;
      }
    } else if (tooltipState.cursorContext === "space" && doc.params) {
      const paramDef = doc.params[tooltipState.currentIndex];
      if (paramDef?.values) {
        tooltipState.suggestions = paramDef.values;
      }
    }
  } else {
    tooltipState.sig = null;
    tooltipState.desc = null;
    tooltipState.suggestions = [];
  }
}

// 💡 Paint the tooltip overlay
function paintTooltip($, inputText) {
  const { ink, screen } = $;
  const doc = tooltipState.command;
  if (!doc) return;

  // Get cursor position to draw ghost text inline
  const cursorPos = $.system.prompt.input.prompt?.pos?.(undefined, true);
  if (!cursorPos) return;

  const cursorX = cursorPos.x ?? 6;
  const cursorY = cursorPos.y ?? 10;
  const charW = 4; // MatrixChunky8 char width

  // Parse what's already typed to show remaining hint
  const typed = inputText.trim();
  const typedParts = typed.split(/[\s]+/);
  const firstToken = typedParts[0] || "";
  const colonParts = firstToken.split(":");
  const numColonParams = colonParts.length - 1; // -1 for command itself
  const numSpaceParams = typedParts.length - 1; // -1 for first token

  const descText = doc.desc || "";

  // Color palette for tooltip segments
  const colonColor = $.dark ? [80, 220, 240, 100] : [0, 140, 160, 100]; // Cyan for colon params
  const requiredColor = $.dark ? [255, 180, 80, 100] : [200, 100, 0, 100]; // Orange for required
  const optionalColor = $.dark ? [140, 160, 255, 100] : [60, 80, 200, 90]; // Blue for optional
  const valuesColor = $.dark ? [180, 140, 255, 100] : [120, 60, 180, 100]; // Purple for value lists
  const descColor = $.dark ? [120, 120, 140, 120] : [80, 80, 100, 120]; // Gray for description
  const suggestColor = $.dark ? [100, 255, 150, 150] : [0, 150, 50, 150]; // Green for suggestions

  // Draw ghost text segments with individual colors
  let offsetX = cursorX + 2;

  // Remaining colon params
  if (doc.colon && doc.colon.length > 0) {
    const remainingColon = doc.colon.slice(numColonParams);
    for (const p of remainingColon) {
      const seg = `:${p.name || "?"}`;
      ink(...colonColor).write(seg, { x: offsetX, y: cursorY },
        undefined, undefined, false, "MatrixChunky8");
      offsetX += seg.length * charW;
    }
  }

  // Remaining space params
  if (doc.params && doc.params.length > 0) {
    const remainingParams = doc.params.slice(numSpaceParams);
    for (const p of remainingParams) {
      if (offsetX > cursorX + 2) offsetX += charW; // space separator
      let seg, color;
      if (p.values) {
        seg = p.values.slice(0, 3).join("|");
        color = valuesColor;
      } else if (p.required) {
        seg = `<${p.name}>`;
        color = requiredColor;
      } else {
        seg = `[${p.name}]`;
        color = optionalColor;
      }
      ink(...color).write(seg, { x: offsetX, y: cursorY },
        undefined, undefined, false, "MatrixChunky8");
      offsetX += seg.length * charW;
    }
  }

  // Draw description below
  if (descText) {
    ink(...descColor).write(descText, { x: 6, y: cursorY + 10 },
      undefined, undefined, false, "MatrixChunky8");
  }

  // Show current param suggestions inline (highlighted options)
  if (tooltipState.suggestions.length > 0 && tooltipState.currentIndex >= 0) {
    const suggestionsText = tooltipState.suggestions.slice(0, 6).join(" · ");
    ink(...suggestColor).write(suggestionsText, { x: cursorX + 2, y: cursorY + 10 },
      undefined, undefined, false, "MatrixChunky8");
    return true;
  }
  return !!descText;
}

// Tezos wallet connection state
let tezosWalletAddress = null;
let tezosWalletBalance = null; // Balance in tez
let tezosNetwork = "mainnet"; // "ghostnet" or "mainnet"
let tezosBalanceLastFetch = 0; // Timestamp of last balance fetch
let tezosDomainName = null; // Resolved .tez domain (if any)

// Fetch Tezos wallet balance from RPC
async function fetchTezosBalance(address, network = "mainnet") {
  try {
    const rpcUrl = network === "mainnet"
      ? "https://mainnet.api.tez.ie"
      : "https://ghostnet.ecadinfra.com";
    const res = await fetch(`${rpcUrl}/chains/main/blocks/head/context/contracts/${address}/balance`);
    if (res.ok) {
      const balanceMutez = await res.json();
      return parseInt(balanceMutez) / 1_000_000; // Convert mutez to tez
    }
  } catch (e) {
    console.warn("Failed to fetch Tezos balance:", e);
  }
  return null;
}

// Resolve .tez domain for an address using TzKT API (more reliable)
// NOTE: Always use mainnet API since .tez domains are only registered on mainnet
async function fetchTezosDomain(address, _network = "mainnet") {
  try {
    // Always use mainnet TzKT API - .tez domains only exist on mainnet
    const apiBase = "https://api.tzkt.io";

    const controller = new AbortController();
    const timeout = setTimeout(() => controller.abort(), 5000); // 5s timeout

    // Look for domains where this address is set AND has reverse=true (primary domain)
    const res = await fetch(
      `${apiBase}/v1/domains?address=${address}&reverse=true&select=name`,
      { signal: controller.signal }
    );

    clearTimeout(timeout);

    if (res.ok) {
      const data = await res.json();
      // Returns array of domains, take the first one with reverse=true
      if (data && data.length > 0 && data[0].name) {
        const domain = data[0].name;
        console.log(`🔷 Resolved .tez domain: ${domain}`);
        return domain;
      }
    }
  } catch (e) {
    // Silently fail - .tez domain resolution is optional
    if (e.name !== 'AbortError') {
      console.log("🔷 .tez domain lookup skipped (API unavailable)");
    }
  }
  return null;
}

// 🎹 QWERTY keyboard musical mapping (notepat-style two octaves)
// Maps keyboard keys to semitone offsets (0-23 for two octaves) and pan positions
// Left octave (lower): c, c#, d, d#, e, f, f#, g, g#, a, a#, b
// Right octave (upper): +c, +c#, +d, +d#, +e, +f, +f#, +g, +g#, +a, +a#, +b
const QWERTY_MUSIC_MAP = {
  // Lower octave (left side - pan left)
  c: { semitone: 0, pan: -0.7 },    // C
  v: { semitone: 1, pan: -0.5 },    // C#
  d: { semitone: 2, pan: -0.6 },    // D
  s: { semitone: 3, pan: -0.4 },    // D#
  e: { semitone: 4, pan: -0.5 },    // E
  f: { semitone: 5, pan: -0.4 },    // F
  w: { semitone: 6, pan: -0.3 },    // F#
  g: { semitone: 7, pan: -0.3 },    // G
  r: { semitone: 8, pan: -0.2 },    // G#
  a: { semitone: 9, pan: -0.2 },    // A
  q: { semitone: 10, pan: -0.1 },   // A#
  b: { semitone: 11, pan: -0.1 },   // B
  // Upper octave (right side - pan right)
  h: { semitone: 12, pan: 0.1 },    // +C
  t: { semitone: 13, pan: 0.1 },    // +C#
  i: { semitone: 14, pan: 0.2 },    // +D
  y: { semitone: 15, pan: 0.2 },    // +D#
  j: { semitone: 16, pan: 0.3 },    // +E
  k: { semitone: 17, pan: 0.4 },    // +F
  u: { semitone: 18, pan: 0.3 },    // +F#
  l: { semitone: 19, pan: 0.5 },    // +G
  o: { semitone: 20, pan: 0.4 },    // +G#
  m: { semitone: 21, pan: 0.6 },    // +A
  p: { semitone: 22, pan: 0.5 },    // +A#
  n: { semitone: 23, pan: 0.7 },    // +B
  // Extra keys (z, x for lower notes, ;' for higher)
  z: { semitone: -2, pan: -0.9 },   // A# (below)
  x: { semitone: -1, pan: -0.8 },   // B (below)
};

// Convert semitone offset to pitch ratio (for sample playback)
// Base pitch is 1.0, each semitone is 2^(1/12) ratio
function semitoneToPlaybackRate(semitone) {
  // Center around middle of keyboard (semitone 11-12)
  const centerSemitone = 11;
  const offset = semitone - centerSemitone;
  return Math.pow(2, offset / 12);
}

// Track last pressed key for musical keyboard sounds
let lastPressedKey = null;

// 🥾 Boot
async function boot({
  glaze,
  api,
  cursor,
  resolution,
  gizmo,
  net,
  system,
  pieceCount,
  send,
  needsPaint,
  ui,
  screen,
  user,
  handle,
  params,
  colon,
  notice,
  dark,
  store,
  debug,
  query,
  // code,
  net: { socket },
  vscode,
}) {
  paintingCompletionBusy = false;
  engineering.enter();
  system.prompt.input.keepHistory = text => !aeselLine(text);
  firstBrush = params[0] === "new" ? system.nopaint.pendingBrush : undefined;
  delete system.nopaint.pendingBrush;
  // Prompt owns the standard SVG pointer. Reassert it on every entry because
  // pieces that hide or replace the cursor leave their choice in the DOM.
  cursor("precise");
  // Pieces may restore resolution()'s default 8px gap. The macOS browser
  // prompt is full-bleed, so reassert gap 0 whenever it takes over.
  if (MacOS) resolution(undefined, undefined, 0);
  promptSend = send;
  promptNeedsPaint = needsPaint;
  promptVisit += 1;
  lastControls = "";
  singleLineEditor = false;
  suggestionBox = focusedAction = dismissedDraft = lastDraft = undefined;
  paintedActions.clear();
  promptAway = false;
  making = null;
  makingFace = null; // a new input, with its own face
  // A word still being drawn when the prompt was left, or the page was
  // refreshed, is rejoined: the server replays the drawing so far.
  Promise.resolve(store[MAKING_KEY] ?? store.retrieve?.(MAKING_KEY)).then((pending) => {
    if (!pending?.word) return;
    if (Date.now() - pending.at > MAKING_FRESH_MS) return forgetMaking(store);
    if (!promptAway && !making) sketch(api, pending.word, { rejoin: true });
  }).catch(() => {});
  cachedGizmo = gizmo; // Cache gizmo for use in act() function
  ellipsisTicker = new gizmo.EllipsisTicker();
  if (store["prompt:theme"]) theme = store["prompt:theme"];
  if (store["prompt:flair"] === "off") flairEnabled = false; // default on
  if (store["prompt:guide"] === "drone") guideKind = "drone";
  if (MacOS && Website) store.retrieve?.("prompt:mac-app").then((taken) => { macAppTaken = !!taken; });
  if (colon?.includes("drone")) guideKind = "drone";
  if (colon?.includes("donkey")) guideKind = "donkey";
  if (store["prompt:lang"]) lang = store["prompt:lang"];
  if (store["prompt:poeClear"] != null) {
    const i = POE_CLEAR_STYLES.indexOf(store["prompt:poeClear"]);
    if (i >= 0) poeClearStyle = i;
  }
  if (colon?.includes("serious")) theme = "serious";
  if (colon?.includes("neo")) theme = "neo";
  if (colon?.includes("poe")) theme = "poe";
  // 🎯 And the rax world, so the paper drops onto a room already built.
  if (theme === "default") send({ type: "rax:sheet", content: { action: "warm" } });
  // `?rax` (a minted object's doorway) arrives with the room already up: the
  // paper drops as soon as the guest says hello, no crosshair flight.
  if (theme === "default" && (query?.rax || query?.dool)) send({ type: "rax:sheet", content: { action: "show" } });
  // ✨ URL override for flair (e.g. `prompt:noflair` / `prompt:flair`). Non-
  // persisting — the `flair` command still owns the saved preference. Handy for
  // a clean attract screen and for the FPS regression test.
  if (colon?.includes("noflair")) flairEnabled = false;
  if (colon?.includes("flair")) flairEnabled = true;
  if (colon?.includes("nostars")) starsEnabled = false; // disable starfield + cube only
  // `prompt:noglaze` skips the glaze post-effect — a quick way to isolate the
  // glaze's (GPU) cost from everything else when diagnosing frame rate.
  promptGlazeEnabled = !colon?.includes("noglaze");
  const ua = globalThis.navigator?.userAgent || "";
  let useWebGPU = colon?.includes("webgpu");
  if (promptGlazeEnabled && !useWebGPU && ua.includes("Linux") && ua.includes("Electron/")) {
    // SwiftShader takes hundreds of milliseconds per frame for the paper effect.
    const adapter = await globalThis.navigator.gpu?.requestAdapter().catch(() => null);
    useWebGPU = adapter?.info?.isFallbackAdapter === false;
  }
  promptGlazeType = useWebGPU ? "prompt-webgpu" : "prompt";
  glaze({ on: promptGlazeEnabled, day: !dark, type: promptGlazeType });
  // if (vscode) console.log("🟣 Running `prompt` in the VSCode extension.");

  net.requestDocs().then((d) => {
    if (!d) return;
    autocompletions = { ...d.pieces, ...d.prompts };
    pieceDocKeys = new Set(Object.keys(d.pieces || {}));
    tooltipDocs = { ...d.pieces, ...d.prompts }; // Include both pieces and prompts for tooltips
    // Remove hidden autocompleteions.
    keys(autocompletions).forEach((key) => {
      if (autocompletions[key].hidden) delete autocompletions[key];
    });
  });

  loadWhistlegraphCommands().then(() => needsPaint());

  server = socket((id, type, content) => {
    // console.log("🧦 Got message:", id, type, content);
  });

  // Fetch the small, cached subscriber summary without donation history.
  activeSubscribers = null;
  if (SUPPORTERS_ON_CURTAIN) fetch("/api/gives?summary=subscribers", { signal: AbortSignal.timeout(8000) })
    .then((res) => {
      if (!res.ok) throw new Error("Subscriber count unavailable");
      return res.json();
    })
    .then((data) => {
      if (Number.isSafeInteger(data.activeSubscribers) && data.activeSubscribers >= 0) {
        activeSubscribers = data.activeSubscribers;
        needsPaint();
      }
    })
    .catch(() => {}); // Keep the prompt usable when the count is unavailable.

  // Fetch handle count.
  fetch("/handle?count=true")
    .then((res) => res.json())
    .then((data) => {
      handles = data.handles;
    })
    .catch((err) => {
      console.warn("💁 Could not get handle count.");
    });

  // 📦 Version state now lives globally in disk.mjs (`$commonApi.system.update`)
  // so the corner ↑ badge appears in any piece. We sync into our local vars in
  // sim() so the existing commit-button + uniticker code keeps working.

  // Clear handle colors cache on each boot so edits are picked up immediately.
  handleColorsCache.clear();

  // Boot starfield with a clear backdrop.
  starfield.boot(api, { stars: 128, speed: 4.2 });
  starfield.wipe(false);

  // TODO: How could I not keep reloading these sounds?
  //       Are they already cached?
  net
    .preload("startup")
    .then((sfx) => (startupSfx = sfx))
    .catch((err) => console.warn(err)); // Load startup
  net
    .preload("compkey")
    .then((sfx) => (keyboardSfx = sfx))
    .catch((err) => console.warn(err)); // and key sounds.

  // � Initialize @handle autocomplete + $ # ! sigil media triggers.
  // Colors mirror the UNITICKER legend (kidlisp green / painting magenta /
  // tape amber) so result rows stay type-consistent across AC.
  handleAutocomplete = createHandleAutocomplete({
    maxResults: 16, // room for the merged universal result set
    debounceMs: 250, // universal search fans out to the network — ease off
    pieces: true, // "@handle/" lists what that handle has published
    extraTriggers: {
      $: sigilTrigger("kidlisp", "$", [150, 255, 150]),
      "#": sigilTrigger("painting", "#", [255, 150, 255]),
      "!": sigilTrigger("tape", "!", [255, 200, 100]),
    },
    // 🌐 Bare words (no @ / $ / # / !) search all of AC.
    // `getDiag` lets the dropdown surface live per-source fetch state.
    universal: {
      fetch: universalSearch,
      minChars: 1,
      cache: false,
      getDiag: () => universalDiag,
    },
    beatMs: 45, // new rows come in one to a beat, each with its note
    onReveal: sonifyRow,
  });

  // 🧪 Read-only test hook for the browser harness (tests/browser/).
  // Gated on window.acDEBUG so it never attaches for normal users; the
  // harness sets acDEBUG via evaluateOnNewDocument before navigation.
  if (typeof window !== "undefined" && window.acDEBUG) {
    // Toggle flair programmatically (used by the FPS regression test so it can
    // measure the attract screen with flair on vs off without driving the
    // keyboard). Mirrors the `flair` command's persistence.
    window.__acPromptSetFlair = (on) => {
      flairEnabled = !!on;
      if (store) {
        store["prompt:flair"] = flairEnabled ? "on" : "off";
        store.persist?.("prompt:flair");
      }
      needsPaint();
      return flairEnabled;
    };
    fpsTimestamps = [];
    window.__acPromptTest = () => {
      const input = system?.prompt?.input;
      const ac = handleAutocomplete;
      return {
        input: input?.text ?? null,
        flair: flairEnabled,
        fps: fpsTimestamps.length,
        curtainHoverTarget,
        kidlispMode: !!system?.prompt?.kidlispMode,
        deprecateUniticker: DEPRECATE_UNITICKER,
        ac: ac
          ? {
              visible: !!ac.visible,
              loading: !!ac.loading,
              activeTrigger: ac.activeTrigger,
              navigated: !!ac.navigated,
              selectedIndex: ac.selectedIndex,
              items: (ac.items || []).map((i) => ({
                text: i.text,
                display: i.display || null,
                color: i.color || null,
              })),
            }
          : null,
        histScrub: histScrub
          ? { engaged: !!histScrub.engaged }
          : null,
      };
    };
  }

  // Create login & signup buttons (skip when not in default theme).
  if (!user && theme === "default") {
    login = new ui.TextButton(currentLang().login, { center: "xy", screen });
    login.stickyScrubbing = true; // Prevent drag-between-button behavior
    signup = new ui.TextButton(currentLang().signup, { center: "xy", screen });
    signup.stickyScrubbing = true; // Prevent drag-between-button behavior
    positionWelcomeButtons(screen, net.iframe);
  }

  if (user && theme === "default") {
    // console.log("User:", user);
    const hand = handle();
    const btnPos = welcomePos(screen);
    if (hand) {
      profileAction = "profile";
      profile = new ui.TextButton(hand, btnPos);
      profile.stickyScrubbing = true;

      // Apply colored handle asynchronously (update in-place to avoid flicker)
      fetchHandleColors(hand).then(colors => {
        if (colors) {
          profile.replaceLabel(colorizeHandle(hand, colors));
          needsPaint();
        }
      });
    } else if (!user.email_verified && !user.sub?.startsWith("oauth2|bluesky|")) {
      // Unverified, or not yet known: a session handed in (the Mac app's
      // shared login) says who, not whether the address is verified, and a
      // verified @jeffrey was shown "Awaiting email verification" at every
      // fresh load until /user answered (2026-11-29). Only an address known
      // to be unverified is offered the resend; /user is asked either way.
      if (user.email_verified === false) {
        profile = new ui.TextButton(currentLang().resendEmail, btnPos);
        profile.stickyScrubbing = true; // Prevent drag-between-button behavior
        profileAction = "resend-verification";
      }
      ellipsisTicker = new gizmo.EllipsisTicker();
      fetchUserAPI = api;
      fetchUser();
    } else {
      profileAction = "set-handle";
      profile = new ui.TextButton("Create handle", btnPos);
      profile.stickyScrubbing = true; // Prevent drag-between-button behavior
    }
  }

  // Only if prompt is set to recall conversations.
  if (
    !system.prompt.convo.messages ||
    system.prompt.convo.messages?.length === 0
  ) {
    // Check if we'll be activating the prompt later to avoid showing MOTD when focused
    const willActivate =
      (pieceCount > 0 && !store["prompt:splash"] && !net.devReload) ||
      (vscode && pieceCount === 0);

    if (theme === "default") {
      // Fetch the MOTD to display above login/signup buttons
      if (!params[0]) makeMotd({ ...api, notice });

      // Fetch all content (kidlisp, painting, tape) for content ticker
      // Always fetch content items, even when params exist (prefilled text)
      fetchContentItems(api);
      fetchClockChatMessages(); // Fetch Laer-Klokken clock chat messages
    }

    if (pieceCount === 0 || store["prompt:splash"] === true) {
      // Initial boot setup
    } else {
      firstActivation = false; // Assume we've activated if returning from
      //                          elsewhere.
    }
    system.prompt.input.showButton(api, {
      nopaste: false, // Always show paste button
    });
  }
  // Handle params - content is already decoded by parse.mjs
  if (params[0]) {
    // Check for !autorun flag (last param) - auto-execute the command
    // Also handles single-param case from prompt~ routing where ~!autorun is a suffix
    let hasAutorun = params[params.length - 1] === "!autorun";
    let effectiveParams = hasAutorun ? params.slice(0, -1) : params;
    let text = effectiveParams.join(" "); // Already decoded, just join if multiple params

    // Handle single-param with ~!autorun suffix (e.g. from mo.mjs / merry.mjs jump)
    if (!hasAutorun && text.endsWith("~!autorun")) {
      hasAutorun = true;
      text = text.slice(0, -"~!autorun".length);
    }

    // A quit link fills the prompt. Only a submitted command can end the session.
    if (quitCommand.test(text.trim())) hasAutorun = false;
    if (isPaintingCommand(text)) hasAutorun = false;
    if (aeselLine(text)) hasAutorun = false;

    // Only show text visually if not autorunning — prevents command text flash
    // when routing through prompt via mo.mjs / merry.mjs / merryo.mjs
    if (!hasAutorun) {
      system.prompt.input.text = text;
      system.prompt.input.runnable = true;
      system.prompt.input.addUserText(text);
      system.prompt.input.snap();
      send({ type: "keyboard:text:replace", content: { text } });
    }

    activated({ ...api, params: effectiveParams }, true);
    // Onboarding lands here as `prompt~handle `: remember it so a tap can
    // blank the prefill and a bare word still counts as the handle.
    handleOnboarding = !hasAutorun && text.trim() === "handle" && !handle();
    system.prompt.input.canType = true;
    send({ type: "keyboard:unlock" });
    send({ type: "keyboard:open" }); // Necessary for desktop.

    // If !autorun was specified, schedule execution via sim function
    if (hasAutorun) {
      pendingAutorun = { text };
    }
  } else {
    system.prompt.input.text = "";
  }

  // Activate and reset input text if returning to the prompt from elsewhere.
  if (
    (pieceCount > 0 && !store["prompt:splash"] && !net.devReload) ||
    (vscode && pieceCount === 0)
  ) {
    // Check if we're coming from chat via labelBack - if so, don't activate
    const labelBackSource =
      typeof window !== "undefined" && window.safeSessionStorageGet
        ? window.safeSessionStorageGet("aesthetic-labelBack-source")
        : null;
    const isFromChatLabelBack = labelBackSource === "chat";

    // Clear the labelBack source since we've checked it
    if (labelBackSource && typeof window !== "undefined" && window.safeSessionStorageRemove) {
      window.safeSessionStorageRemove("aesthetic-labelBack-source");
    }

    if (vscode && pieceCount === 0) firstActivation = false;

    // Only activate if NOT coming from chat via labelBack
    if (!isFromChatLabelBack) {
      // system.prompt.input.enter.btn.disabled = true; // Disable button.
      // system.prompt.input.inputStarted = true;
      // 🍫 Create a pleasurable blinking cursor delay.
      // system.prompt.input.showBlink = false;
      // setTimeout(() => (system.prompt.input.showBlink = true), 100);

      // Clear any latent text before activating to prevent MOTD showing when focused
      // but only if we don't have params (which means we're not coming from backspace navigation)
      if (!params[0]) {
        system.prompt.input.text = "";
      }

      activated({ ...api, params }, true);
      system.prompt.input.canType = true;
      send({ type: "keyboard:unlock" });
      send({ type: "keyboard:open" }); // Necessary for desktop.

      // Force a repaint when returning from another piece (fixes blank screen on backspace from kidlisp)
      needsPaint();
    }
  }

  delete store["prompt:splash"];
}

// 🛑 Halt: (Intercept input and route it to commands.)
async function halt($, text) {
  if (quitCommand.test(text?.trim())) {
    $.send({ type: "window:quit" });
    return true;
  }
  if (!/^new(?:\s|~|$)/i.test(text?.trim())) firstBrush = undefined;
  if (isPaintingCommand(text)) {
    if (await paintingCommand($, text)) $.system.prompt.input.blank();
    $.needsPaint();
    return true;
  }
  cancelPaintingCommand();

  // A private request must never reach search, the helper or prompt-log.
  const ask = aeselLine(text);
  if (ask) {
    await engineering.submit($,ask);
    return true;
  }

  // Onboarding: a bare word typed over the blanked `handle ` prefill is the
  // handle itself. `handle ...` or anything with spaces routes as usual.
  if (handleOnboarding && !$.handle?.()) {
    const word = text?.trim().replace(/^@/, "") || "";
    if (
      word &&
      !/\s/.test(word) &&
      !/^handle\b/i.test(word) &&
      validateHandle(word) === "valid"
    ) {
      text = "handle " + word;
    }
  }

  // 'gni (or '$gni) runs a KidLisp $code with just its name in the corner.
  const quiet = text?.trim().match(/^'\$?([0-9A-Za-z]{3,64})'?$/);
  let result = quiet
    ? (await $.load(parse(`$${quiet[1]}?nosource`))) && { left: true }
    : await route($, text);

  // Phones capitalize the first letter, and commands and piece files are
  // lowercase. Retry a plain first word lowered, only after the exact text
  // missed, because $codes can carry capitals.
  const head = text?.trim().split(/[\s:~]/)[0] || "";
  if (!result && /[A-Z]/.test(head) && /^[A-Za-z0-9-]+$/.test(head))
    result = await route($, text.trim().replace(head, head.toLowerCase()));

  // 🤖 Still nothing: the agent runs the line that was meant, draws the thing
  // named, or answers. Only when it has nothing (offline, or the house's day
  // is spent) does the entry fall to the help character.
  const sketched = !result && (await sketch($, text));
  if (sketched?.go) result = await route($, sketched.go);
  else if (sketched?.left || sketched?.replied || sketched?.offered) result = sketched;

  // 🛰️ Prompt corpus: record what was entered and whether anything answered
  // (anonymous, fire-and-forget). A word the server drew, or declined to,
  // it logged itself, so a closed tab still counts.
  if (text?.trim().length > 0 && !sketched) {
    fetch("/api/prompt-log", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ text: text.trim().slice(0, 256), handled: !!result, sketched: !!sketched }),
    }).catch(() => {});
  }

  return result;
}

// 🪄 A word being drawn: its name and the code as it arrives. The server owns
// the drawing (one job per word, replayed from its first letter to whoever
// asks), so the word alone is enough to rejoin it: it is kept in the store
// until the drawing is on screen, and a prompt that comes back to it, from
// another piece or after a refresh, picks the same drawing up where it is.
let making = null; // { word, body }
let makingVeil = null; // the palette whose background was thinned, and its alpha before
let promptVisit = 0, promptAway = false;
const MAKING_KEY = "prompt:making", MAKING_FRESH_MS = 180000;

function forgetMaking(store) {
  try { store[MAKING_KEY] = undefined; } catch {}
  try { store.delete?.(MAKING_KEY)?.catch?.(() => {}); } catch {}
}

// The forms of a drawing that have arrived whole, without its tune: what can
// be painted behind the code while the rest is written. A form may span lines;
// it runs as soon as its last paren lands.
function makingPreview(body) {
  let text = body.split("\u0000")[0];
  const again = text.lastIndexOf("; once more\n");
  if (again !== -1) text = text.slice(again + 12);
  // A timed cycle is held on its first value, and a form still on a timer or
  // moving the whole picture is left out: either one makes the embedded run
  // put its drawing off to a later pass, and nothing reaches this picture.
  text = text.replace(/\(\d*\.?\d+s\.\.\.\s+([^\s()]+)[^()]*\)/g, "$1")
    .split("\n").filter((line) => !/^\s*(;|`)/.test(line)).join("\n");
  const forms = [];
  let depth = 0, start = -1, quoted = false;
  for (let i = 0; i < text.length; i++) {
    const ch = text[i];
    if (ch === '"') quoted = !quoted;
    if (quoted) continue;
    if (ch === "(") { if (depth++ === 0) start = i; }
    else if (ch === ")" && depth > 0 && --depth === 0) forms.push(text.slice(start, i + 1));
  }
  return forms.filter((form) => {
    if (/\d+\.?\d*s(\.\.\.|!)?(?![\w])/.test(form) || /\(\s*(scroll|zoom|flip|spin)\s/.test(form)) return false;
    if (/^\(\s*(melody|clock)\b/.test(form)) return false;
    return !/[\w.)][-+*/]\(/.test(form); // would blank the frame
  }).join("\n");
}

// 🔤 Code being written uses the whole screen width, and steps down from
// font_1 to MatrixChunky8 when font_1 would run it off the bottom, so the
// whole drawing stays in view as it arrives. Put back when the writing ends.
let makingFace = null; // { name, columns } the input had before
function fitMaking($, input, text) {
  if (!input?.typeface) return;
  const w = $.screen.width, h = $.screen.height;
  const height = (cell, line) => {
    const cols = Math.max(8, Math.floor(w / cell) - 2);
    return text.split("\n").reduce((n, l) => n + Math.max(1, Math.ceil(l.length / cols)), 0) * line;
  };
  if (!makingFace) {
    makingFace = { name: input.typeface.name || "font_1", columns: input.columns };
    input.gutter = Math.max(8, Math.floor(w / input.typeface.blockWidth) - 2);
    input.flow?.();
  }
  if (makingFace.small || input.typeface.name === "MatrixChunky8") return;
  if (height(6, 11) <= h - 32) return;
  makingFace.small = true;
  input.setFont("MatrixChunky8").then(() => {
    if (!makingFace) return;
    input.gutter = Math.max(8, Math.floor(w / 4) - 2);
    input.flow?.();
    $.needsPaint();
  }).catch(() => {});
}
function unfitMaking(input) {
  const was = makingFace;
  makingFace = null;
  if (!was || !input) return;
  const back = () => { input.gutter = was.columns; input.flow?.(); };
  if (was.small) input.setFont(was.name).then(back).catch(() => {});
  else back();
}

// 🤖 An entry that named nothing goes to the server (`/api/aesel-sketch`), where
// the prompt's agent decides what it meant by calling a tool: run a line at
// the prompt ("go to laklok" → `laklok`), draw the thing named as a small
// KidLisp program with a tune on the synced UTC clock, or answer in a
// sentence. Nothing is announced until it has chosen: the thinking character
// waits, and only a drawing that has begun says so.
// Returns `{ left: true }` once a drawing runs, `{ go: line }` for a line to
// run, `{ replied: true }` when an answer is on the page, `{ offered: true }`
// when a line was typed for the visitor to enter, `{ logged: true }`
// when the server answered with none of those (it wrote the corpus row either
// way), or false when it never reached the server.
// `rejoin` picks up a drawing already begun, by its word, and asks no agent.
async function sketch($, text, { rejoin = false } = {}) {
  const entry = text?.trim().toLowerCase().replace(/\s+/g, " ");
  // `curious number 8` is a glyph word; the server decides which moods count.
  const glyph = /^\w+ (letter [a-z]|number \d)$/.test(entry);
  if (!glyph && !(/^[a-z]/.test(entry) && entry.length > 1 && entry.length <= 200 && !entry.includes("://"))) return false;
  const input = $.system.prompt.input;
  const typed = input?.text;
  // This visit to the prompt: a drawing that finishes after the prompt was
  // left must not pull the visitor out of wherever they went.
  // (`leave` also runs when the word was first tried as a piece and that load
  // missed, a moment before this: the prompt is still here, so say so.)
  promptAway = false;
  const visit = promptVisit;
  const here = () => !promptAway && visit === promptVisit;
  const think = (on) => {
    if ($.system.prompt) $.system.prompt.thinking = on;
    $.needsPaint();
  };
  let word = entry, drawing = false;
  // The drawing has begun, maybe under another word than the one entered
  // ("draw me a snake" → snake).
  const begin = (name) => {
    word = name;
    drawing = true;
    think(false);
    making = { word, body: "" };
    // The glaze is the page's own light: it throws a shadow from everything on
    // the paper, and a picture under it is lost in its own shadows. Off while
    // the picture is put together.
    try { $.glaze?.({ on: false }); } catch {}
    $.store[MAKING_KEY] = { word, at: Date.now() };
    try { $.store.persist?.(MAKING_KEY); } catch {}
    $.notice(`drawing ${word}...`, ["white", "blue"]);
    // The code arriving is KidLisp, so colour it. The prompt only re-reads this
    // flag while the input can type, and it is locked for the whole wait.
    $.system.prompt.kidlispMode = true;
  };
  if (rejoin) begin(entry);
  else think(true);
  let answered = false, result;
  try {
    // Signed in with a handle: a fresh drawing is stored as the maker's own.
    let headers = {};
    if ($.handle?.()) try { const token = await $.authorize(); if (token) headers = { Authorization: `Bearer ${token}` }; } catch {}
    const res = await fetch(`/api/aesel-sketch?word=${encodeURIComponent(entry)}&stream=1${rejoin ? "" : "&agent=1"}`, { headers });
    answered = res.ok;
    if (res.headers.get("content-type")?.includes("json")) result = await res.json();
    else {
      // A fresh drawing streams: show its code arriving under the word. The
      // last line is \u0000 + the JSON result.
      if (here() && !drawing) begin(res.headers.get("x-sketch-word") || entry);
      const reader = res.body.getReader();
      const decoder = new TextDecoder();
      let body = "";
      for (;;) {
        const { done, value } = await reader.read();
        if (done) break;
        body += decoder.decode(value, { stream: true });
        if (!here()) continue; // read on, so the stream ends cleanly, and touch nothing
        if (making?.word === word) making.body = body;
        if (input) {
          input.text = `; ${word}\n${body.split("\u0000")[0]}`; // the stored source's own first line
          fitMaking($, input, input.text);
          input.snap();
        }
        $.needsPaint();
      }
      result = JSON.parse(body.split("\u0000")[1] || "{}");
    }
    think(false);
    if (!here()) return { left: true }; // the word waits in the store; coming back rejoins it
    unfitMaking(input);
    forgetMaking($.store);
    if (result.code) {
      const saved = result.source ? await savePromptKidlisp($, result.source, { code: result.code }) : { code: result.code };
      if (await $.load(parse(`$${saved.code}?nosource`))) {
        if (making?.word === word) making = null;
        return { left: true };
      }
    }
  } catch {} // offline or the server said no
  think(false);
  if (!here()) return { left: true };
  unfitMaking(input);
  forgetMaking($.store);
  if (making?.word === word) making = null;
  if (drawing) try { $.glaze?.({ on: promptGlazeEnabled, day: !$.dark, type: promptGlazeType }); } catch {}
  $.system.prompt.kidlispMode = false;
  if (input) input.text = typed; // an answer is written under the entry
  if (rejoin) return answered ? { logged: true } : false;
  if (result?.go) return { go: result.go };
  // A line the visitor must enter themselves (it changes or removes
  // something, or asks Aesel for work) is typed for them, ready for Enter.
  if (result?.offer && input) {
    const line = result.offer;
    input.text = line;
    input.snap();
    $.send({ type: "keyboard:text:replace", content: { text: line } });
    $.notice("ENTER?", ["yellow", "blue"]);
    // The prompt settles a handled entry as not runnable; this comes after.
    setTimeout(() => {
      if (!here() || input.text !== line) return;
      input.addUserText?.(line);
      input.runnable = input.canType = true;
      $.send({ type: "keyboard:unlock" });
      $.needsPaint();
    }, 0);
    return { offered: true };
  }
  // A reply, or a typo of a real piece, is answered here and now.
  const say = result?.say || (result?.near && `Did you mean '${result.near}'?`);
  if (say && input) {
    input.submittedText = typed;
    input.text = `${typed}\n\n${say}`;
    input.snap();
    input.clearUserText?.();
    $.send({ type: "keyboard:text:replace", content: { text: "" } });
    $.sound?.synth?.({ type: "sine", tone: 500, attack: 0.1, decay: 0.96, volume: 0.65, duration: 0.05 });
    return { replied: true };
  }
  return answered ? { logged: true } : false;
}

async function route($, text) {
  const {
    api,
    broadcast,
    notice,
    handle,
    load,
    download,
    darkMode,
    text: { capitalize },
    num,
    store,
    connect,
    bgm,
    needsPaint,
    leaving,
    system,
    gizmo,
    screen,
    painting,
    net,
    ui,
    jump,
    beep,
    user,
    upload,
    code,
    send,
    help,
    zip,
    print,
    mug,
    mint,
    rec,
    sound,
    canShare,
    debug,
    clock,
    preloadPieces,
  } = $;

  const stopMerryPipeline = ({
    reason = "manual",
    jumpAfter = true,
    jumpTarget = "prompt",
    cutTape = true,
  } = {}) => {
    try {
      send({ type: "url-freeze", content: { freeze: false } });
    } catch (e) {
      /* ignore */
    }

    const merryState = system.merry;
    if (!merryState) {
      return { stopped: false, wasTaping: false };
    }

    console.log(`🎄 Merry stop requested (${reason})`);
    merryState.running = false;
    merryState.splitChannel?.close();
    clearTimeout(merryState.joinTimer);
    clearInterval(merryState.tempoGlideTimer);

    clearTimeout(merryState.advanceTimer);
    merryState.stopTune?.();
    if (merryState.paintInterval != null) {
      clearInterval(merryState.paintInterval);
      merryState.paintInterval = null;
    }
    const wasTaping = merryState.isTaping;

  delete system.merry;

    if (wasTaping && cutTape) {
      rec.cut(() => {
        try {
          rec.present();
        } catch (err) {
          console.warn("🎄📼 Unable to present recording after merry stop", err);
        }

        if (jumpAfter && jumpTarget) {
          rec.videoOnLeave = false;
          jump(jumpTarget);
        }
      });
    } else if (jumpAfter && jumpTarget) {
      jump(jumpTarget);
    }

    return { stopped: true, wasTaping };
  };

  system.stopMerryPipeline = stopMerryPipeline;

  // 🎒 Expand a ^bag token — optionally wrapped with a duration like `5-^pads`
  // or `^pads:5` — into that bag's piece codes, re-applying the duration wrapper
  // to each. Lets `merryo ^pads` / `mo5 ^pads` tour every piece in a bag using
  // the existing merry logic. (Bags live in /aesthetic.computer/bags.json.)
  const expandMerryBags = async (params) => {
    const out = [];
    let bags = {};
    const aliases = new Map();
    try {
      const response = await fetch("/aesthetic.computer/bags.json", {cache:"no-cache", signal: AbortSignal.timeout(4000)});
      if (!response.ok) throw Error(response.statusText);
      bags = (await response.json()).bags || {};
      for (const bag of Object.values(bags)) {
        for (const {name, code} of bag.items || []) {
          if (!name || !/^video~(?:scrub|synth)~/.test(code)) continue;
          const label = name.trim().toLowerCase().replace(/\s+/g, "-");
          aliases.set(label, aliases.has(label) && aliases.get(label) !== code ? null : code);
        }
      }
    } catch (error) {
      console.warn("Could not load merry bags:", error);
    }
    for (const raw of params) {
      const param = (raw || "").trim();
      if (!param) continue;
      // Peel a duration wrapper off the token so it can re-wrap each piece.
      const {piece:core, duration} = merrySlot(param);
      const wrap = code => duration === undefined ? code : duration + "-" + code;
      if (core.startsWith("^") && core.length > 1) {
        const name = core.slice(1).toLowerCase();
        const bag = Object.hasOwn(bags, name) && bags[name];
        if (bag && Array.isArray(bag.items) && bag.items.length) {
          console.log(`🎒 merry: expanding ^${name} → ${bag.items.length} pieces`);
          for (const it of bag.items) {
            const code = it.code || it.name;
            if (!code) continue;
            const sigil = {tape:"!", painting:"#", kidlisp:"$"}[it.type] || "";
            const address = sigil && !code.startsWith(sigil) ? sigil + code : code;
            // Posted media keep their shareable address. Recipes have catalog names.
            const label = sigil ? address : it.name?.trim().replace(/\s+/g, "-");
            out.push({token:wrap(generatedTapeRecipe(address) || address), label});
          }
          continue;
        }
        console.warn(`🎒 merry: no bag named ^${name} (or empty) — skipping`);
        continue;
      }
      const code = generatedTapeRecipe(core) || aliases.get(core.toLowerCase());
      out.push(code ? {token: wrap(code), label: core} : {token: param});
    }
    return out;
  };

  const activateMerry = async (
    pieceParams,
    { markAsTaping = false, flashOnSuccess = true, loop = false, naturalTiming = false, originalCommand = "", fadeDuration = 0, shuffle = false, bpm = null, judged = false, tune = false } = {}
  ) => {
    if (!pieceParams || pieceParams.length === 0) {
      flashColor = [255, 0, 0];
      makeFlash($);
      notice("MERRY NEEDS PIECES", ["yellow", "red"]);
      return false;
    }

    // 🎄⏳ Show a loading spinner while we resolve the bag + preload every piece.
    // halt() is awaited by the TextInput's run(), so the prompt stays "busy"
    // (input held, not deactivated) until the tour is actually ready — giving
    // Enter the same interstitial feedback a normal piece load has, instead of a
    // dead pause. The bar/label are drawn in paint(); progressTrick ticks in sim().
    const clearMerryLoader = () => {
      progressBar = -1;
      progressTrick = null;
      setProgressPhase();
    };
    setProgressPhase("LOADING");
    progressBar = 0.04; // a visible sliver right away
    progressTrick = new gizmo.Hourglass(24, {
      completed: () => (progressBar = Math.min(0.9, progressBar + 0.04)),
      autoFlip: true,
    });
    needsPaint();

    // 🎒 Expand any ^bag tokens (e.g. `merryo ^pads`, `mo5 ^pads`) into their pieces.
    pieceParams = await expandMerryBags(pieceParams);

    stopMerryPipeline({ reason: "restart", jumpAfter: false, cutTape: false });

    const defaultDuration = 5;
    const pipeline = [];

    pieceParams.forEach(({token, label}) => {
      const param = token.trim();
      if (!param) return;

      const fork = merryOutcome(param);
      if (fork.win || fork.lose) judged = true;
      const slot = merrySlot(fork.token);
      const piece = slot.piece;
      const explicitDuration = slot.duration !== undefined;
      let duration = slot.duration ?? defaultDuration;

      if (piece && !isNaN(duration) && duration > 0) {
        const [disk, mode, ...rest] = piece.split("~");
        const automatic = naturalTiming && !explicitDuration;
        if (automatic && disk === "video" && (mode === "scrub" || mode === "synth")) duration = synthSpec(rest).duration;
        const postedCode = automatic && (piece.match(/^!(.+)$/) || piece.match(/^video~!(.+)$/))?.[1];
        pipeline.push({piece, duration, label, explicitDuration, postedCode, win: fork.win, lose: fork.lose});
      }
    });

    if (pipeline.length === 0) {
      clearMerryLoader();
      flashColor = [255, 0, 0];
      makeFlash($);
      notice("MERRY NEEDS PIECES", ["yellow", "red"]);
      return false;
    }

    if (shuffle) {
      const candidate = shuffledMerry(pipeline);
      if (!candidate) {
        clearMerryLoader();
        notice("SHUFFLE NEEDS DISTINCT NEIGHBOURS AND ENDS", ["yellow", "red"]);
        return false;
      }
      if (pipeline.some((entry,i) => i > 0 && entry.piece === pipeline[i-1].piece)) {
        pipeline.splice(0, pipeline.length, ...candidate);
      }
    }

    // 🎄⏰ Resync clock with UTC server before starting pipeline
    if (clock?.resync) {
      clock.resync();
      console.log("🎄⏰ Clock resynced with UTC server");
    }

    // 🎄📦 Preload all piece modules before starting (prevents network latency during transitions)
    // Recipes share one disk module; their PCM and waveforms are separate assets.
    const pieceNames = [...new Set(pipeline.map(({piece}) => /^(?:video~|!)/.test(piece) ? "video" : piece.split(/[~:]/, 1)[0]))];
    let openingIndex = 0;
    if (!shuffle && !bpm && !judged && !pipeline.some(entry => entry.postedCode)) {
      const total = pipeline.reduce((sum, entry) => sum + entry.duration, 0);
      let position = ((clock?.time?.()?.getTime?.() ?? Date.now()) / 1000) % total;
      while (openingIndex < pipeline.length - 1 && position >= pipeline[openingIndex].duration) {
        position -= pipeline[openingIndex++].duration;
      }
    }
    const opening = [pipeline[openingIndex], pipeline[openingIndex + 1] || (loop && pipeline[0])];
    const specs = opening.flatMap(entry => {
      if (!entry) return [];
      const [disk, mode, ...rest] = entry.piece.split("~");
      return disk === "video" && (mode === "scrub" || mode === "synth") ? [synthSpec(rest)] : [];
    });
    const tapesPrepared = $.preloadSynthTapes?.(specs);
    if (preloadPieces) {
      console.log("🎄📦 Preloading pieces:", pieceNames);
      // Drive the loading bar with real per-piece progress (0.05 → 1.0).
      await preloadPieces(pieceNames, (p) => {
        progressBar = 0.05 + p * 0.95;
        needsPaint();
      });
    }
    await tapesPrepared;
    // Loaded — fill the bar, drop the spinner, and sound a "go" chime so the
    // tour's start is audible (a quick ascending C5→G5 over the Enter beep).
    progressBar = 1.0;
    needsPaint();
    clearMerryLoader();
    try {
      sound.synth({ ui: true, type: "sine", tone: 523.25, duration: 0.08, volume: 0.4, attack: 0.01, decay: 0.05 });
      setTimeout(() => {
        try { sound.synth({ ui: true, type: "sine", tone: 783.99, duration: 0.11, volume: 0.4, attack: 0.01, decay: 0.06 }); } catch (e) {}
      }, 85);
    } catch (e) { /* audio not ready — non-fatal */ }

    // Helper function to get UTC-synced time
    const utc = () => clock?.time?.()?.getTime?.() || Date.now();
    // Natural tape lengths are seconds at their authored 120 BPM. Explicit moN
    // slots retain their existing beat-count notation when a BPM is supplied.
    const laneQuery = new URLSearchParams(location.search);
    const splitId = laneQuery.get("splitmix");
    let splitChannel, splitStart = null;
    if (bpm && splitId && /^[a-f0-9-]{36}$/i.test(splitId)) {
      splitChannel = new BroadcastChannel("ac-merry-" + splitId);
      splitStart = await new Promise(resolve => {
        const timeout = setTimeout(() => resolve(null), 6000);
        splitChannel.onmessage = ({data}) => {
          if (data?.type !== "start" || !Number.isFinite(data.at)) return;
          clearTimeout(timeout);
          resolve(data.at);
          send({type:"split:authority", content:data.authority});
        };
        splitChannel.postMessage({type:"ready", pane:Number(laneQuery.get("player"))});
      });
    }
    const baseTempo = naturalTiming ? 120 : 60;
    let clockAt = performance.now(), scoreAt = utc(), rate = bpm ? bpm / baseTempo : 1;
    let previousRate = rate;
    const getUTCTime = () => {
      const elapsed = performance.now() - clockAt;
      return bpm ? scoreAt + elapsed * (elapsed < 0 ? previousRate : rate) : utc();
    };

    const totalDuration = pipeline.reduce((sum, p) => sum + p.duration, 0);
    
    // 🎄⏰ Calculate UTC-aligned start for synced playback across devices
    // This allows multiple merryo instances to stay in sync by aligning to
    // the same cycle boundary in UTC time
    const now = getUTCTime();
    const totalDurationMs = totalDuration * 1000;
    
    // Calculate how far into the current cycle we are (based on UTC epoch)
    // This means all devices will calculate the same position in the cycle
    const splitElapsed = splitStart === null ? null : (Date.now() - splitStart) * rate;
    const cyclePosition = splitElapsed !== null ? Math.max(0, splitElapsed) % totalDurationMs :
      shuffle || bpm || judged || pipeline.some(entry => entry.postedCode) ? 0 : now % totalDurationMs;
    
    // Calculate the start of the current cycle (when it began in UTC)
    // Give a shuffled split score its full opening phrase, then cut on the
    // two-second UTC bars used by the 120 BPM clocks and tape instruments.
    const barAligned = shuffle && splitElapsed === null && !bpm &&
      pipeline.every(({piece, duration}) => /^split[:~]/.test(piece) && duration % 2 === 0);
    const cycleStartTime = barAligned ? Math.ceil(now / 2000) * 2000 :
      judged && tune ? Math.ceil(now / (2 * beatMs)) * 2 * beatMs : // A tuned run opens on the beat.
      now - cyclePosition - Math.min(0, splitElapsed ?? 0);
    
    // Calculate which piece we should be on and how far into it
    let accumulatedDuration = 0;
    let startIndex = 0;
    let pieceElapsed = 0;
    
    for (let i = 0; i < pipeline.length; i++) {
      const pieceDurationMs = pipeline[i].duration * 1000;
      if (cyclePosition < accumulatedDuration + pieceDurationMs) {
        startIndex = i;
        pieceElapsed = cyclePosition - accumulatedDuration;
        break;
      }
      accumulatedDuration += pieceDurationMs;
    }
    
    console.log(`🎄⏰ UTC sync: cycle position ${(cyclePosition/1000).toFixed(2)}s, starting at piece ${startIndex} (${pipeline[startIndex]?.piece})`);

    system.merry = {
      pipeline,
      currentIndex: startIndex,
      running: true,
      totalDuration,
      elapsedTime: cyclePosition / 1000, // Start with elapsed time from cycle position
      progress: cyclePosition / totalDurationMs,
      pieceProgress: pieceElapsed / (pipeline[startIndex]?.duration * 1000 || 1),
      startTime: cycleStartTime, // Use calculated cycle start for consistent timing
      currentPieceStart: cycleStartTime + accumulatedDuration, // When current piece started
      isTaping: markAsTaping,
      paintInterval: null,
      loop,
      cycleCount: 0,
      shuffle, bpm, naturalTiming, timeRate: rate,
      nextOrder: shuffle ? shuffledMerry(pipeline) : null,
      originalCommand, // Store for backspace editing
      getUTCTime, // Store the helper for use in setTimeout calculations
      fadeDuration, // Crossfade duration in seconds (0 = no fade)
      judged, won: 0, lost: 0, outcomes: [], // 🏁 What the pieces reported.
      marks: [], // The result of each slot this lap: "win", "lose", or none yet.
      tune, stopTune: tune ? playTune(sound, utc, tune, net) : null, // 🎶 One tune under every piece.
    };

    console.log("🎄 Merry pipeline:", pipeline, `total: ${totalDuration}s`);

    const merryToneSequence = [392, 494, 523, 587, 659, 784, 880];

    const startMerryPaintTicker = () => {
      const merryState = system.merry;
      if (!merryState || !merryState.running) {
        return;
      }

      // Clear any existing ticker to avoid duplicates
      if (merryState.paintInterval != null) {
        clearInterval(merryState.paintInterval);
        merryState.paintInterval = null;
      }

      const tick = () => {
        const active = system.merry;
        if (!active || !active.running) {
          if (merryState.paintInterval != null) {
            clearInterval(merryState.paintInterval);
            merryState.paintInterval = null;
          }
          return;
        }
        needsPaint();
      };

      // Trigger an immediate paint so progress appears without delay
      needsPaint();

      const intervalHandle = setInterval(tick, 1000 / 30); // ~33ms cadence
      merryState.paintInterval = intervalHandle;
    };

    const playing = system.merry;
    playing.splitChannel = splitChannel;
    playing.lockState = !splitChannel ? null :
      (splitStart === null || originalCommand.split(/\s+/)[0].split(":").includes("free")) ? "free" : "locked";
    playing.frameParams = merryFrame(originalCommand.split(/\s+/)[0]).params;
    let wallAnchor = splitStart, scoreAnchor = cycleStartTime;
    if (splitStart !== null) {
      if (splitElapsed >= totalDurationMs) wallAnchor += Math.floor(splitElapsed / totalDurationMs) * totalDurationMs / rate;
      playing.wallTimeForScore = score => wallAnchor + (score - scoreAnchor) / rate;
    }
    let previousWasTape = false;
    if (bpm) send({type:"merry:address",content:{command:originalCommand}});
    let deadline = null, advance;
    function scheduleAdvance() {
      clearTimeout(playing.advanceTimer);
      if (deadline !== null && playing.running)
        playing.advanceTimer = setTimeout(advance, Math.max(0, (deadline - getUTCTime()) / rate));
    }
    function applyTempo(value, at) {
      if (!Number.isFinite(value) || value < 20 || value > 400 || value === playing.bpm) return;
      const now = performance.now();
      const target = now + (at ? Math.max(0, at - Date.now()) : 0);
      const oldRate = now < clockAt ? previousRate : rate;
      scoreAt = getUTCTime() + (target - now) * oldRate;
      if (playing.wallTimeForScore) {
        const editAt = at ?? Date.now();
        scoreAnchor += (editAt - wallAnchor) * rate;
        wallAnchor = editAt;
        scoreAt = scoreAnchor;
      }
      previousRate = oldRate;
      clockAt = target;
      rate = value / baseTempo;
      playing.timeRate = rate;
      playing.bpm = value;
      playing.originalCommand = playing.originalCommand.replace(/^\S+/, token =>
        token.replace(/:bpm\d+(?:\.\d+)?/, ":bpm"+value));
      playing.retimeSynth?.(at);
      scheduleAdvance(); needsPaint();
    }
    function updatePaneAddress() {
      send({type:"merry:tempo-applied", content:{bpm:playing.bpm, command:playing.originalCommand}});
    }
    function publishLaneState() {
      const free = playing.lockState === "free";
      playing.originalCommand = playing.originalCommand.replace(/^\S+/, token =>
        token.replace(/:free(?=:|$)/g, "") + (free ? ":free" : ""));
      splitChannel.postMessage({type:"lane-state", pane:Number(laneQuery.get("player")), free, bpm:playing.bpm});
      updatePaneAddress();
    }
    function glideTempo(from, to, duration, update) {
      clearInterval(playing.tempoGlideTimer);
      const start = performance.now();
      const tick = () => {
        if (!playing.running) { clearInterval(playing.tempoGlideTimer); return; }
        const u = Math.min(1, (performance.now() - start) / Math.max(1, duration));
        update(Math.round(from + (to - from) * u * u * (3 - 2 * u)), u === 1);
        if (u === 1) clearInterval(playing.tempoGlideTimer);
      };
      playing.tempoGlideTimer = setInterval(tick, 16);
      tick();
    }
    if (bpm) playing.setBpm = value => {
      if (playing.lockState === "joining") return;
      if (playing.lockState === "locked") splitChannel.postMessage({type:"set-tempo", bpm:value});
      else if (playing.lockState === "free") {
        glideTempo(playing.bpm, value, 160, (bpm, settled) => {
          applyTempo(bpm);
          if (settled) publishLaneState();
        });
      } else applyTempo(value);
    };
    if (splitChannel) {
      const pane = Number(laneQuery.get("player"));
      playing.toggleLock = () => {
        if (playing.lockState === "locked") {
          playing.lockState = "free";
          publishLaneState();
        }
        else if (playing.lockState === "free") {
          clearInterval(playing.tempoGlideTimer);
          playing.lockState = "joining";
          splitChannel.postMessage({type:"join", pane});
        }
        needsPaint();
      };
      splitChannel.onmessage = ({data}) => {
        if (!playing.running || !Number.isFinite(data?.at)) return;
        if (data.type === "tempo" && playing.lockState === "locked") {
          applyTempo(data.bpm, data.at);
          updatePaneAddress();
        } else if (playing.lockState === "joining" &&
                   (data.type === "tempo" || (data.type === "grid" && data.pane === pane))) {
          clearTimeout(playing.advanceTimer);
          clearTimeout(playing.joinTimer);
          const now = Date.now();
          const join = nextMerryJoin(pipeline, baseTempo, data, now + Math.max(480, 120000 / data.bpm));
          glideTempo(playing.displayBpm ?? playing.bpm, join.bpm, join.at - now, value => {
            playing.displayBpm = value;
            needsPaint();
          });
          const [disk, mode, ...rest] = pipeline[join.index].piece.split("~");
          if (disk === "video" && ["scrub", "synth"].includes(mode)) {
            send({type:"tape:arm-join", content:{...synthSpec(rest), at:join.at, rate:join.bpm/120}});
          }
          playing.joinTimer = setTimeout(() => {
            if (system.merry !== playing || !playing.running) return;
            clearInterval(playing.tempoGlideTimer);
            delete playing.displayBpm;
            playing.lockState = "locked";
            playing.bpm = join.bpm;
            playing.originalCommand = playing.originalCommand.replace(/:bpm[\d.]+/, ":bpm"+join.bpm);
            rate = previousRate = playing.timeRate = join.bpm / baseTempo;
            wallAnchor = join.at;
            clockAt = performance.now() + join.at - Date.now();
            scoreAnchor = scoreAt = cycleStartTime + join.beat * 60000 / baseTempo;
            playing.currentPieceStart = scoreAt;
            startMerryPiece(join.index);
            publishLaneState();
            needsPaint();
          }, Math.max(0, join.at - Date.now()));
        }
      };
    }
    const startMerryPiece = (index) => {
      if (system.merry !== playing || !playing.running) {
        return;
      }

      if (index >= pipeline.length) {
        const merryState = system.merry;
        if (merryState?.loop && merryState.running && index !== Infinity) {
          if (merryState.shuffle) {
            merryState.previousOrder = pipeline.slice();
            pipeline.splice(0, pipeline.length, ...merryState.nextOrder);
            merryState.nextOrder = shuffledMerry(pipeline);
            merryState.reshuffledAt = performance.now();
          }
          merryState.cycleCount = (merryState.cycleCount || 0) + 1;
          if (merryState.marks) merryState.marks = [];
          merryState.elapsedTime = 0;
          merryState.progress = 0;
          merryState.pieceProgress = 0;
          merryState.startTime = merryState.currentPieceStart ?? getUTCTime();
          needsPaint();
          startMerryPiece(0);
          return;
        }

        console.log("🎄 Merry pipeline complete!");
        const wasTaping = merryState?.isTaping;
        stopMerryPipeline({
          reason: "complete",
          jumpAfter: true,
          jumpTarget: wasTaping ? "video" : "prompt",
          cutTape: Boolean(wasTaping),
        });
        return;
      }

      const { piece, duration } = pipeline[index];
      
      // Calculate remaining time for this piece based on UTC-synced timing
      // On first call, we may be starting mid-piece due to UTC sync
      const now = getUTCTime();
      let remainingDuration = duration * 1000;
      
      if (system.merry && system.merry.currentPieceStart) {
        // Calculate how much time has already passed in this piece
        const pieceElapsed = now - system.merry.currentPieceStart;
        remainingDuration = Math.max(0, (duration * 1000) - pieceElapsed);
      }
      
      if (!pipeline[index].postedCode) console.log(`🎄 Merry: Playing ${piece} for ${duration}s (${index + 1}/${pipeline.length}), remaining: ${(remainingDuration/1000).toFixed(2)}s`);

      if (system.merry) {
        // Only reset piece start if we're not continuing from UTC sync
        if (index !== system.merry.currentIndex) {
          system.merry.pieceProgress = 0;
        }
        system.merry.currentIndex = index;
        if (index === 0 && !system.merry.startTime) {
          system.merry.startTime = getUTCTime();
        }
      }

      startMerryPaintTicker();

      deadline = (playing.currentPieceStart ?? now) + duration * 1000;
      advance = () => {
        if (system.merry !== playing || !playing.running) return;
        playing.elapsedTime += pipeline[index].duration;
        playing.currentPieceStart = deadline;
        startMerryPiece(index + 1);
      };
      playing.tapeReady = null;
      const entry = pipeline[index];
      if (judged) {
        // 🏁 The piece may call its slot: a win or a loss ends it now and
        // leads where the slot says. A slot that runs out is not judged.
        let open = true;
        const settle = (result, at) => {
          if (!open || system.merry !== playing || !playing.running) return;
          open = false;
          clearTimeout(playing.advanceTimer);
          const won = result === "win" || result === true;
          const lost = result === "lose" || result === false;
          if (won) playing.won += 1;
          if (lost) playing.lost += 1;
          if (won || lost) playing.outcomes.push({piece: entry.piece, won});
          playing.marks[index] = won ? "win" : lost ? "lose" : "through";
          if (playing.outcomes.length > 64) playing.outcomes.shift();
          console.log(`🎄🏁 ${entry.piece} ${won ? "won" : lost ? "lost" : "moved on"}, ${playing.won} won ${playing.lost} lost`);
          const go = () => {
            if (system.merry !== playing || !playing.running) return;
            playing.elapsedTime += entry.duration;
            playing.currentPieceStart = at;
            startMerryPiece(merryTarget(pipeline, index, won ? entry.win : lost ? entry.lose : undefined));
          };
          if (!tune || at <= getUTCTime()) return go();
          // 🎶 The result is sung, and the next slot waits for its beat.
          if (won || lost) cheer(sound, won, tune);
          playing.advanceTimer = setTimeout(go, at - getUTCTime());
        };
        // Each slot has its own `report`: one kept from an earlier slot is spent.
        // In a tuned run the slot after starts on an even beat, once a result has had its moment.
        const onBeat = (after) => Math.ceil((getUTCTime() + after) / (2 * beatMs)) * 2 * beatMs;
        playing.report = (result, hold = 0) => settle(result, !tune ? getUTCTime() : onBeat(result === undefined ? 0 : Math.max(1.4 * beatMs, hold))); // `hold`: ms the piece asks for, to finish what it is saying.
        advance = () => settle(undefined, deadline);
      }
      if (entry.postedCode) {
        // A posted tape's media reports its true duration once presentation starts.
        // Loading time is outside its slot. An unavailable tape keeps the legacy timeout.
        deadline = null;
        playing.tapeReady = (code, seconds, progress) => {
          if (code !== entry.postedCode || !playing.running) return;
          playing.tapeReady = null;
          if (Number.isFinite(seconds) && seconds > 0) {
            entry.duration = seconds;
            console.log(`🎄 Merry: Playing ${piece} for ${seconds}s (media duration)`);
          }
          playing.totalDuration = pipeline.reduce((sum, item) => sum + item.duration, 0);
          playing.currentPieceStart = getUTCTime() - Math.max(0, Math.min(1, progress)) * entry.duration * 1000;
          deadline = playing.currentPieceStart + entry.duration * 1000;
          scheduleAdvance();
        };
      }
      scheduleAdvance();
      const isTape = /^(?:!|video~(?:scrub|synth)(?:~|$))/.test(piece);
      if (!playing.fadeDuration && !playing.cutSplit?.(piece) && !playing.cutSynth?.(piece)) {
        if (previousWasTape && isTape) send({type: "tape:hold-frame"});
        jump(piece);
      }
      previousWasTape = isTape;
    };

    // Start at the calculated index (may be > 0 due to UTC sync)
    if (fadeDuration > 0) {
      // In fade mode, jump to the merry-fade host piece once.
      // It reads system.merry state each frame and renders $code pieces.
      jump("merry-fade");
      startMerryPaintTicker();
    } else {
      startMerryPiece(startIndex);
    }

    if (flashOnSuccess) {
      flashColor = [0, 255, 0];
      makeFlash($);
    }

    return true;
  };
  activeCompletions.length = 0; // Reset activeCompletions on every halt.
  motdController?.abort(); // Abort any motd update.

  // Default to unfreezing URL updates when a new command is entered.
  // (Merry commands will re-freeze below.)
  try {
    send({ type: "url-freeze", content: { freeze: false } });
  } catch (e) {
    /* ignore */
  }

  // `laer-klokken` is hard to type: take it hyphenless, with æ, or clipped.
  if (/^l(?:ae|æ)r(?:[- ]?klok(?:k(?:e[nm]?)?)?)?$/i.test(text.trim()))
    text = "laer-klokken";

  // Roughly parse out the text (could also do a full `parse` here.)
  const tokens = text.split(" ");
  let slug = tokens[0]; // Note: Includes colon params.
  let slugWithoutColon = slug.split(":")[0];
  const params = tokens.slice(1);
  const input = $.system.prompt.input; // Reference to the TextInput.

  // 📎 Command aliases, plus the names people reach for (from the prompt log).
  const aliases = { ls: "list", notepad: "notepat", radio: "r8dio" };
  if (aliases[slugWithoutColon]) {
    text = text.replace(slugWithoutColon, aliases[slugWithoutColon]);
    tokens[0] = slug.replace(slugWithoutColon, aliases[slugWithoutColon]);
    slug = tokens[0];
    slugWithoutColon = slug.split(":")[0];
  }

  const openExternalFromIframe = (url) => {
    if (!net.iframe) return false;
    send({ type: "post-to-parent", content: { type: "openExternal", url } });
    return true;
  };

  const siteBase = debug && typeof self !== "undefined" && self.location
    ? self.location.origin
    : "https://aesthetic.computer";

  const toAbsoluteSiteUrl = (pathOrUrl) => {
    if (/^https?:\/\//.test(pathOrUrl)) return pathOrUrl;
    const normalized = pathOrUrl.startsWith("/") ? pathOrUrl : `/${pathOrUrl}`;
    return `${siteBase}${normalized}`;
  };

  // 🖥️ Open Electron DevTools (docked at bottom, JS console).
  if (text.trim() === "~") {
    send({ type: "open-devtools" });
    return true;
  }

  // 🕸️ Custom URL routing.
  function enterRax(room) {
    // The sheet covers this editor and returns to the same input.
    input.clearUserText();
    input.blank();
    input.runnable = false;
    openRax(send, room);
    return true;
  }

  const destination = raxAddress(text);
  if (destination) return enterRax(destination);
  if (slug.startsWith("/")) {
    jump(`${siteBase}${slug}`);
    return true;
  } else if (slug === "shop") {
    console.log(slug);

    const openShopPath = (path) => {
      if (openExternalFromIframe(toAbsoluteSiteUrl(path))) return;
      jump(path);
    };

    if (params.length > 0) {
      if (shop.indexOf(params[0]) > -1) {
        // Use /shop~code pattern for signed product codes
        openShopPath("/shop~" + params[0]);
      } else {
        openShopPath("/shop/" + params.join("/"));
      }
    } else {
      openShopPath("/shop");
    }
    return true;
  } else if (slug.startsWith("shop")) {
    const target = params[0] ? "/" + params[0] : "/shop";
    if (openExternalFromIframe(toAbsoluteSiteUrl(target))) return true;
    jump(target);
    return true;
  } else if (shop.indexOf(slug) > -1) {
    // Use /shop~code pattern for signed product codes
    if (openExternalFromIframe(toAbsoluteSiteUrl("/shop~" + slug))) return true;
    jump("/shop~" + slug);
    return true;
  } else if (slug === "pod" || slug === "podcast") {
    // 🎙️ Jump to the podcast (Aesthetic Dot Computer on Buzzsprout)
    jump(`https://www.buzzsprout.com/2628235`);
    return true;
  } else if (slug === "at") {
    // Jump to ATProto user pages landing
    jump(`https://at.aesthetic.computer`);
    return true;
  } else if (slug === "data") {
    // 🔗 Jump to the Linked Open Data / CIDOC CRM portal
    jump(`https://data.aesthetic.computer`);
    return true;
  } else if (slug === "oven") {
    // 🔥 Jump to Oven dashboard
    jump(`https://oven.aesthetic.computer`);
    return true;
  } else if (slug === "jasellite") {
    // 🛰️ Jump to jasellite
    jump(`https://jasellite.aesthetic.computer`);
    return true;
  } else if (slug === "mime") {
    jump("https://aesthetic.computer/mime/");
    return true;
  } else if (slug === "rax" || slug === "dool") { // (dool: its name until 2026-11-18)
    // `rax <room>` (aesthetic.computer/rax~room) drops into that room.
    const target = params.join(" ").trim().toLowerCase();
    const tramp = /^tramp(?:\s+|:)\$?(roz|berz|bop)$/.exec(target);
    if (tramp) return enterRax(`tramp:${tramp[1]}`);
    const room = /^[a-z0-9-]{1,32}$/.test(params[0] || "") ? params[0] : undefined;
    return enterRax(raxAddress(target) || room);
  } else if (slug === "botbop") {
    // 🤖 rax's side-on arena (rax/bop.mjs); `botbop <name>`
    // (aesthetic.computer/botbop~name) is a room of its own.
    const name = /^[a-z0-9-]{1,24}$/.test(params[0] || "") ? params[0] : "";
    return enterRax(name ? `botbop-${name}` : "botbop");
  } else if (slug === "bills") {
    // 💸 Jump to billing dashboard
    jump(`https://bills.aesthetic.computer`);
    return true;
  } else if (slug === "oskie" && !params[0]) {
    // (`oskie <game>` is the piece, disks/oskie.mjs: the game at an AC address.)
    const oskieUrl = `${siteBase}/oskie/`;
    if (openExternalFromIframe(oskieUrl)) return true;
    jump(oskieUrl);
    return true;
  } else if (slug === "raxradio" || slug === "rax-radio") {
    // 📻 RAX RADIO: the station, its rotation and what just played
    jump(`${siteBase}/rax-radio/`);
    return true;
  } else if (slug === "papers") {
    // 📄 Jump to Papers site
    jump(`https://papers.aesthetic.computer`);
    return true;
  } else if (slug === "deadlines") {
    // 📅 Jump to papers deadlines page
    jump(`https://papers.aesthetic.computer/deadlines`);
    return true;
  } else if (slug === "news" || slug === "nws") {
    // 📰 Jump to News site
    jump(`https://news.aesthetic.computer`);
    return true;
  } else if (slug === "nela") {
    // 🏙️ Jump to NELA Computer Club
    const nelaUrl = "https://nela.computer";
    if (openExternalFromIframe(nelaUrl)) return true;
    jump(`out:${nelaUrl}`);
    return true;
  } else if (/^aesel(?:[:~]|$)/i.test(slug) || slug === "cli" || slug === "terminal") {
    const aeselUrl = "https://aesel.app";
    if (openExternalFromIframe(aeselUrl)) return true;
    jump(`out:${aeselUrl}`);
    return true;
  } else if (slug === "menuband") {
    // 🎹 Jump to Menu Band
    const menuBandUrl = "https://menuband.app";
    if (openExternalFromIframe(menuBandUrl)) return true;
    jump(`out:${menuBandUrl}`);
    return true;
  } else if (slug === "desktop" || slug === "app" || slug === "electron") {
    // 💻 Jump to Desktop app download page
    jump("desktop");
    return true;
  } else if (slug === "r8dio:web" || slug === "r8Dio:web" || slug === "radio:web") {
    // 📻 Jump to R8dio.dk website (supports both r8dio and r8Dio)
    jump(`https://r8dio.dk/lyt-live/`);
    return true;
  } else if (
    slugWithoutColon === "merry" ||
    slugWithoutColon === "merryo" || slugWithoutColon === "merryo*" ||
    slugWithoutColon.startsWith("merryo.") ||
    slugWithoutColon.startsWith("mo.") ||
    (slugWithoutColon === "mo" || slugWithoutColon === "mo*") ||
    /^mo\d+\*?$/.test(slugWithoutColon)
  ) {
    // Freeze URL updates while merry runs so piece swaps don't rewrite the address bar.
    try {
      const loc = typeof self !== "undefined" && self.location ? self.location : null;
      const freezePath = loc
        ? loc.pathname + loc.search + loc.hash
        : "";
      send({ type: "url-freeze", content: { freeze: true, path: freezePath } });
    } catch (e) {
      /* ignore */
    }

    // 🎄 Merry / Merryo with optional uniform timing shorthand
    // Examples:
    //   merry tone clock        -> 5s each
    //   merryo tone clock       -> 5s each, loops
    //   merryo.1 a b c          -> 0.1s each, loops (shorthand for merryo 0.1-a 0.1-b 0.1-c)
    //   mo.1 a b c              -> same as merryo.1
    //   mo.05 a b c             -> 0.05s (50ms) each, loops
    //   mo1 a b c               -> 1s each, loops
    //   mo10 a b c              -> 10s each, loops
    const isMoIntegerSeconds = /^mo\d+\*?$/.test(slugWithoutColon);
    let loop =
      slugWithoutColon === "merryo" || slugWithoutColon === "merryo*" ||
      slugWithoutColon.startsWith("merryo.") ||
      slugWithoutColon.startsWith("mo.") ||
      (slugWithoutColon === "mo" || slugWithoutColon === "mo*") ||
      isMoIntegerSeconds;
    let uniformDuration = null;
    
    // Parse uniform duration from slug like "merryo.1" or "mo.05"
    if (slugWithoutColon.startsWith("merryo.")) {
      const timingPart = slugWithoutColon.slice(6); // ".1" or ".05"
      const parsed = parseFloat("0" + timingPart);
      if (!isNaN(parsed) && parsed > 0) {
        uniformDuration = parsed;
      }
    } else if (slugWithoutColon.startsWith("mo.")) {
      const timingPart = slugWithoutColon.slice(2); // ".1" or ".05"
      const parsed = parseFloat("0" + timingPart);
      if (!isNaN(parsed) && parsed > 0) {
        uniformDuration = parsed;
      }
    } else if (isMoIntegerSeconds) {
      const seconds = parseInt(slugWithoutColon.slice(2), 10);
      if (Number.isFinite(seconds) && seconds > 0) {
        uniformDuration = seconds;
      }
    }
    
    // 🎄✨ Parse :fade option from colon params (e.g., merryo:fade, mo1:fade.5)
    const slugColonParts = slug.split(":").slice(1); // Everything after the first colon segment
    let fadeDuration = 0, bpm = null, judged = false, tune = false;
    const nonFadeColonParts = [];
    for (const part of slugColonParts) {
      if (part === "wins") { judged = true; continue; }
      const tuned = /^tune(?:-(\w+))?$/.exec(part);
      if (tuned) { tune = tuned[1] || "meadow"; continue; }
      if (/^bpm\d+(?:\.\d+)?$/.test(part)) {
        bpm = Number(part.slice(3));
        if (bpm < 20 || bpm > 400) { notice("BPM 20–400", ["yellow","red"]); return true; }
        continue;
      }
      const fadeMatch = part.match(/^fade(\.\d+)?$/);
      if (fadeMatch) {
        fadeDuration = fadeMatch[1] ? parseFloat("0" + fadeMatch[1]) : 0.3;
      } else {
        nonFadeColonParts.push(part);
      }
    }

    // Apply uniform duration to all params if specified
    let processedParams = params;
    if (uniformDuration !== null && params.length > 0) {
      processedParams = params.map(piece => `${uniformDuration}-${piece}`);
    }

    console.log(
      `🎄 ${slugWithoutColon.toUpperCase()} command received with params:`,
      processedParams,
      uniformDuration ? `(uniform: ${uniformDuration}s)` : "",
      fadeDuration ? `(fade: ${fadeDuration}s)` : "",
    );
    await activateMerry(processedParams, {
      markAsTaping: false,
      flashOnSuccess: true,
      loop,
      naturalTiming: slugWithoutColon === "mo" || slugWithoutColon === "mo*",
      bpm, judged, tune,
      shuffle: slugWithoutColon === "merryo*" || slugWithoutColon === "mo*" || /^mo(?:\d+|\.\d+)\*$/.test(slugWithoutColon),
      originalCommand: text, // Store the full original text (already has proper format)
      fadeDuration,
    });
    return true;
  } else if (slug.startsWith("!") && slug.length > 1) {
    console.log("📼 Tape code detected:", slug, "params:", params);
    // The address parser opens the player and preserves the tape code.
    jump(text);
    return true;
  } else if (
    slug === "tape" ||
    slug === "tape:add" ||
    slug === "tape:tt" ||
    slug === "tape:nomic" ||
    slug === "tape:mic" ||
    slug === "tape:neat" ||
    slug === "tapem"
  ) {
    const playbackParam = params[0];

    // 📼 Check if this is a playback command (e.g., "tape !JyK")
    if (playbackParam && playbackParam.startsWith('!')) {
      console.log("📼 Tape playback mode detected, routing to video piece");
      // Use ~ separator for params instead of space
      jump("video~" + params.join('~'));
      return true;
    }

    // 📼 Start taping (recording mode).
    // Note: Right now, tapes get saved on refresh but can't be concatenated to,
    // and they start over when using `tape`.
    // This could eventually be replaced by a system that makes a new
    // video for every clip and then renders or stitches them together
    // in the end, where `video` can evolve into more of a clip editor.
    // Each of these clips can be stored in indexedDB more easily and played
    // back or be rearranged.
    // 23.09.16.18.01
    if (slug !== "tape:add") rec.slate(); // Start a recording over.
    const defaultDuration = 7;
    const tapePromise = new Promise((resolve, reject) => {
      tapePromiseResolve = resolve;
      tapePromiseReject = reject;
    });

    let nomic;
    if (slug === "tape" || slug === "tape:tt") {
      nomic = iOS || Android ? false : true;
      if (params[0] === "baktok" || params[1] == "baktok") {
        nomic = false;
      } else {
        nomic = true;
      }
    } else if (slug === "tape:nomic" || slug === "tape:neat") {
      nomic = true;
    } else if (slug === "tape:mic" || slug === "tapem") {
      nomic = false;
    }

    if (!nomic) sound.microphone.connect(); // Connect the mic.
    try {
      if (nomic) {
        console.log("📼 Taping...");
        tapePromiseResolve?.();
      }
      await tapePromise;
      let duration = parseFloat(params[0]);
      let frameMode = false;
  let isTapingMerry = false; // Flag to track if we're recording a merry pipeline
  let jumpTo;
  let merryPieceParams = null;

      // Check if the first parameter ends with 'f' for frame-based recording
      if (params[0] && typeof params[0] === 'string' && params[0].toLowerCase().endsWith('f')) {
        frameMode = true;
        duration = parseFloat(params[0].slice(0, -1)); // Remove the 'f' suffix
        console.log(`🎬 Frame-based recording requested: ${duration} frames`);
      }

      // 🎄 Check if we're taping a merry pipeline anywhere in the params: "tape merry tone:3 clock:5"
      const merryTokenIndex = params.findIndex(
        (param) => param === "merry" || param === "merryo"
      );
      if (merryTokenIndex !== -1) {
        isTapingMerry = true;
        console.log("🎄📼 Taping a merry pipeline detected!");

        const merryToken = params[merryTokenIndex];
        const loopRequested = merryToken === "merryo";

        if (loopRequested) {
          params[merryTokenIndex] = "merry";
          flashColor = [255, 165, 0];
          makeFlash($);
          notice("MERRYO DISABLED WHILE TAPING", ["yellow", "red"]);
        }

        merryPieceParams = params.slice(merryTokenIndex + 1);
        if (!merryPieceParams.length) {
          flashColor = [255, 0, 0];
          makeFlash($);
          notice("MERRY NEEDS PIECES", ["yellow", "red"]);
          return true;
        }

        const defaultMerryDuration = 5;
        let totalMerryDuration = 0;
        merryPieceParams.forEach((param) => {
          const parts = param.split(":");
          const pieceDuration = parts[1] ? parseFloat(parts[1]) : defaultMerryDuration;
          if (!isNaN(pieceDuration) && pieceDuration > 0) {
            totalMerryDuration += pieceDuration;
          }
        });

        if (totalMerryDuration <= 0) {
          totalMerryDuration = defaultMerryDuration * merryPieceParams.length;
        }

        console.log(`🎄📼 Calculated merry total duration: ${totalMerryDuration}s`);
        duration = totalMerryDuration; // Set tape duration to match merry duration

  jumpTo = "merry";
      }

      // Gets picked up on next piece load automatically.
      rec.loadCallback = () => {
        // Capture the KidLisp FPS if available (set by fps function)
        const kidlispFps = (typeof window !== 'undefined' && window.currentKidlispFps) || null;
        console.log(`🎬 Captured KidLisp FPS for recording: ${kidlispFps}`);

        // 🎄 If we're taping a merry, mark it in the merry system
        if (isTapingMerry && system.merry) {
          system.merry.isTaping = true;
          console.log("🎄📼 Marked merry pipeline as being taped");
        }

        // 😶‍🌫️ Running after the `jump` prevents any flicker and starts
        // the recording at the appropriate time.
        rec.rolling(
          {
            type: "video" + (slug === "tape:tt" || jumpTo === "baktok" ? ":tiktok" : ""),
            pieceName: (jumpTo && jumpTo.startsWith("$")) ? "$code" : (jumpTo || "tape"),
            pieceParams: (() => {
              if (jumpTo === "merry") {
                return (merryPieceParams || []).join("~");
              }

              // Exclude the piece name from params to avoid duplication in filename
              const startIndex = isNaN(duration) ? 0 : 1;
              const relevantParams = params.slice(startIndex);
              if (relevantParams.length > 0 && relevantParams[0] === jumpTo) {
                return relevantParams.slice(1).join("~");
              }
              return relevantParams.join("~");
            })(),
            originalCommand: text,
            intendedDuration: isNaN(duration) ? null : duration,
            frameMode: frameMode,
            frameCount: frameMode ? (isNaN(duration) ? 8 : duration) : null,
            kidlispFps: kidlispFps, // Pass the KidLisp framerate
            cleanMode: slug === "tape:neat", // Enable clean mode (no overlays, no progress bar)
            // showTezosStamp: true, // Enable Tezos stamp by default for GIF recordings (DISABLED)
            showTezosStamp: false, // Tezos stamp disabled - set to true to re-enable
            mystery: false
          },
          (time) => {
            if (frameMode) {
              rec.tapeTimerSet(duration || 8, time, true); // Default to 8 frames if no duration specified
            } else {
              rec.tapeTimerSet(duration || defaultDuration, time, false);
            }
          },
        ); // Start recording immediately.
      };

      if (isTapingMerry && merryPieceParams) {
        const merryStarted = await activateMerry(merryPieceParams, {
          markAsTaping: true,
          flashOnSuccess: false,
          loop: false,
        });
        if (!merryStarted) {
          return true;
        }
        rec.videoOnLeave = true;
      } else if ((isNaN(duration) || duration === 0) && params[0]?.length > 0) {
        // Handle cases like "tape $code" or "tape f" or "tape 0f"
        if (frameMode && (isNaN(duration) || duration === 0)) {
          duration = 8; // Default to 8 frames for "tape f" or "tape 0f"
        } else if (!frameMode) {
          duration = defaultDuration; // Default to 7 seconds for "tape $code"
        }

        if (!frameMode || !params[0].toLowerCase().endsWith('f')) {
          // Only jump to piece if it's not just a frame count
          // Reconstruct the original kidlisp content without adding tildes
          const originalContent = text.slice(text.indexOf(params[0])); // Get everything after "tape "
          jumpTo = params[0];
          jump(originalContent);
          rec.videoOnLeave = true;
        } else {
          // For "tape f" or "tape 0f", just record the prompt
          jump("prompt");
        }
      } else if (!isTapingMerry) {
        // Find the first non-empty param after duration (params[0])
        const pieceParam = params.slice(1).find(p => p && p.length > 0);
        if (pieceParam) {
          jumpTo = pieceParam;
          // Reconstruct the original content for kidlisp preservation
          const originalContent = text.slice(text.indexOf(pieceParam)); // Get everything after duration
          jump(originalContent);
        } else {
          jump("prompt");
        }
      } else {
        jump("prompt");
      }
      flashColor = [0, 255, 0];
    } catch (err) {
      console.log(err);
      flashColor = [255, 0, 0];
    }
    makeFlash($);
    return true;
    // 📼 Cut a tape early.
  } else if (slug === "tape:cut" || slug === "cut") {
    let cutRes, cutRej;
    const cutPromise = new Promise((res, rej) => {
      cutRes = res;
      cutRej = rej;
    });
    setTimeout(cutRej, 250);
    rec.cut(() => {
      cutRes();
    });
    try {
      await cutPromise;
      jump("video");
      flashColor = [0, 255, 0];
    } catch (err) {
      flashColor = [255, 0, 0];
    }
    makeFlash($);
    // TODO: How can I hold the cursor here...
    return true;
  } else if (slug === "merry:stop" || slug === "stop") {
    // 🎄 Stop the merry pipeline early
    if (system.merry && system.merry.running) {
      console.log("🎄 Merry pipeline stopped!");
      const wasTaping = system.merry.isTaping;
      stopMerryPipeline({
        reason: "manual",
        jumpAfter: true,
        jumpTarget: wasTaping ? "video" : "prompt",
        cutTape: wasTaping,
      });
      flashColor = [0, 255, 0];
    } else {
      flashColor = [255, 0, 0];
      notice("NO MERRY RUNNING", ["yellow", "red"]);
    }
    makeFlash($);
    return true;
  } else if (slug === "me" || slug === "profile") {
    console.log("Logged in?", user);
    if (user) {
      jump("profile");
      return true;
    } else {
      notice("LOG IN OR SIGN UP", ["yellow", "red"]);
      $.system.prompt.input.blank(); // Clear the prompt.
      send({ type: "keyboard:close" });
      return true; //"dont-unlock";
    }
  } else if (slugWithoutColon === "scream") {
    // A handle screams in jeffrey's voice: /api/scream makes the take (or
    // finds it), and its id, sent after the words, lets every screen play it.
    // `scream:2` asks for another delivery of the same words. Anyone else
    // screams in text.
    const words = params.join(" ");
    let vox;
    if (handle()) {
      notice("SCREAMING", ["yellow", "red"]);
      vox = await net.userRequest("POST", "/api/scream", {
        text: words,
        take: parseInt(slug.split(":")[1]) || 0,
      });
    }
    server?.send("scream", vox?.text || words || "Ahh!");
    if (vox?.id) server?.send("scream:voice", vox.id);
    flashColor = [255, 0, 0];
    makeFlash($);
    return true;
  } else if (slug === "nonotifs") {
    send({
      type: "ios:send",
      content: { type: "notifications", body: false },
    });
    send({ type: "notifications:web", content: { enable: false } });
    flashColor = [0, 0, 255];
    makeFlash($);
    return true;
  } else if (slug === "notifs") {
    send({
      type: "ios:send",
      content: { type: "notifications", body: true },
    });
    send({ type: "notifications:web", content: { enable: true } });
    flashColor = [0, 0, 255];
    makeFlash($);
    return true;
  } else if (slug === "pop") {
    // 🎵 Every /pop track. The iPhone app plays them natively (lock screen,
    // AirPlay, background); elsewhere `pop <slug>` opens that track's piece.
    if (AestheticIOSApp) {
      send({ type: "ios:send", content: { type: "pop:open", body: params[0] || "" } });
      flashColor = [255, 200, 0];
      makeFlash($);
      return true;
    }
    if (params[0]) {
      jump(params[0]);
      return true;
    }
    const popUrl = "https://pop.aesthetic.computer";
    if (openExternalFromIframe(popUrl)) return true;
    jump(`out:${popUrl}`);
    return true;
  } else if (slug === "selfie") {
    jump("camera~me");
    return true;
  } else if (
    slug === "cam" ||
    text.startsWith === "cam " ||
    text.startsWith("cam:")
  ) {
    jump(text.replace("cam", "camera"));
    return true;
  } else if (slug === "camu") {
    jump("camera:under");
    return true;
  } else if (slug === "@maya" + "/sparkle") {
    jump("sparkle");
    return true;
  } else if (slug === "painting:start") {
    system.nopaint.startRecord();
    console.log("🖌️🔴 Now recording:", system.nopaint.record);
    flashColor = [200, 0, 200];
    makeFlash($);
    return true;
  } else if (slug === "print" || slug === "mint" || slug === "mug") {
    progressBar = 0;

    progressTrick = new gizmo.Hourglass(24, {
      completed: () => (progressBar += min(0.5, progressBar + 0.1)),
      autoFlip: true,
    });

    try {
      if (slug === "print") {
        // 🏚️ Print a sticker.
        await print(system.painting, params[0], (p) => (progressBar = p));
      } else if (slug === "mug") {
        // ☕ Preview mug and purchase
        // Usage: mug [code] [color]
        // Examples: mug, mug blue, mug abc, mug abc blue, mug +productcode
        let code = system.painting?.code || store["painting:code"] || "";
        let color = "";
        let paramIndex = 0;

        // Check if first param is a code (with or without # or +)
        if (params[0] && !/^(white|black|blue|pink|orange)$/i.test(params[0])) {
          // Pass through + prefixed product codes as-is
          // For painting codes, use as-is (no # prefix needed)
          code = params[0];
          paramIndex = 1;
        }

        // Parse color (only for painting codes, not product codes)
        if (params[paramIndex] && !code.startsWith("+")) {
          color = params[paramIndex];
        } else if (!code.startsWith("+")) {
          color = "white"; // Default color only for painting codes
        }

        // Jump to mug piece for preview
        // Use ~ separator for params instead of space
        const mugJump = ["mug", code, color].filter(Boolean).join("~");
        $.jump(mugJump);
        return true;
      } else if (slug === "mint") {
        // 🪙 Mint on Zora.
        await mint(
          {
            ...system.painting,
            record: system.nopaint.recording
              ? system.nopaint.record
              : undefined,
          },
          (p) => (progressBar = p),
          params,
        );
      }
      flashColor = [0, 200, 0];
    } catch (err) {
      console.warn(err);
      flashColor = [200, 0, 0];
    }
    progressTrick = null;
    progressBar = 1;
    makeFlash($);
    return true;
  } else if (slug === "painting:done" || slug === "yes!" || slug === "done") {
    paintingCompletionBusy = true;
    send({ type: "keyboard:lock" });
    let destination = params[0] || "upload"; // or "upload"
    if (destination === "u" || slug === "yes!") destination = "upload";
    //                                  ^ "yes!" is always an upload.
    let filename; // Used in painting upload.
    let recordingSlug;
    let paintingWip;
    try {
    if (destination === "upload") {
      setProgressPhase("SAVING WIP");
      paintingWip = await system.nopaint.syncWip($);
      if (paintingWip?.editor.status === "done") {
        paintingCompletionBusy = false;
        send({ type: "keyboard:unlock" });
        jump(`painting~${paintingWip.editor.code}`);
        return true;
      }
      await paintingWip?.flush(system.nopaint.piece);
    }

    if (system.nopaint.recording) {
      console.log("🖌️ Saving recording:", destination);
      const record = system.nopaint.record;
      filename = `painting-${record[record.length - 1].timestamp}.png`;
      // ^ For below, because the record will be cleared.

      if (destination === "upload") {
        progressBar = 0;
        setProgressPhase("PREPARING");
        progressPercentage = 0;
        progressTrick = new gizmo.Hourglass(24, {
          completed: () => (progressBar += min(0.5, progressBar + 0.1)),
          autoFlip: true,
        });
      }

      setProgressPhase("ZIPPING RECORDING");
      const zipped = await zip({ destination, painting: { record } }, (p) => {
        console.log("🤐 Zip progress:", p);
        progressBar = p * 0.3; // Zip is 0-30% of total progress
        progressPercentage = Math.floor(p * 30);
      });

      progressTrick = null;

      console.log("🤐 Zipped:", zipped);
      recordingSlug = zipped.slug;

      // TODO: Don't delete painting record unless `new` is entered. 23.10.03.01.51
      // system.nopaint.recording = false;
      // system.nopaint.record = [];
      // await store.delete("painting:record", "local:db");

      flashColor = [0, 255, 0];
    } else {
      filename = `painting-${num.timestamp()}.png`;
      flashColor = [255, 0, 0];
      console.warn("🖌️ No recording to save!");
    }

    } catch (err) {
      console.error("Painting preparation failed:", err);
      notice(err.message || "Could not save the painting. Try Done again.", ["red"]);
      progressTrick = null;
      progressBar = -1;
      setProgressPhase();
      progressPercentage = 0;
      paintingCompletionBusy = false;
      send({ type: "keyboard:unlock" });
      return true;
    }

    // Always upload a PNG.
    if (destination === "upload") {
      console.log("🖼️ Uploading painting...");

      try {
        setProgressPhase("FINISHING");
        console.log(`📞 Calling upload with recordingSlug: ${recordingSlug}`);
        const uploadData = store["painting:tags"]
          ? { ...store["painting"], tags: store["painting:tags"] }
          : store["painting"];
        const data = await upload(filename, uploadData, (p) => {
          console.log("🖌️ Painting progress:", p);
          if (p < 1.0) {
            // During S3 upload: 30-80%
            progressBar = 0.3 + (p * 0.5);
            progressPercentage = Math.floor(30 + (p * 50));
          } else {
            // S3 complete, database processing: show indeterminate state
            setProgressPhase("PROCESSING");
            progressBar = -2; // Special value for pulsing animation
            progressPercentage = -1; // Hide percentage
          }
          needsPaint(); // Update display during upload
        }, undefined, recordingSlug, paintingWip ? { paintingWip: paintingWip.reference() } : undefined);
        paintingWip?.sealed();
        console.log("🪄 Painting uploaded:", filename, data);
        if (store["painting:tags"]) {
          delete store["painting:tags"];
          store.persist?.("painting:tags", "local:db");
        }

        // The upload function includes the database call, so this happens after everything
        setProgressPhase("COMPLETE");
        progressBar = 1.0; // 100%
        progressPercentage = 100;
        needsPaint(); // Force paint to show completion

        // Brief delay to show completed state
        await new Promise(resolve => setTimeout(resolve, 300));

        progressBar = -1; // Hide progress bar
        setProgressPhase();
        progressPercentage = 0;

        // For anonymous paintings with recordings, the slug is already combined in MongoDB
        // No need to update it separately

        // Jump to the painting using its code
        if (data.code) {
          console.log(`🎨 Your painting code: #${data.code}`);
          jump(`painting#${data.code}`);
        } else {
          // Fallback if no code (shouldn't happen but be safe)
          notice(`Saved!`, ["lime"]);
        }

        flashColor = [0, 255, 0];
        makeFlash($);
        return true; // Prevent default - we handled the upload
      } catch (err) {
        console.error("🪄 Painting upload failed:", err);
        send({ type: "keyboard:unlock" });
        notice(err.message || "Upload failed. Try Done again.", ["red"]);
        flashColor = [255, 0, 0];
        progressBar = -1;
        setProgressPhase();
        progressPercentage = 0;
        paintingCompletionBusy = false;
        makeFlash($);
        return true;
      }
    } else {
      makeFlash($);
      return true;
    }

    /*
    // 🧪 DEBUG: Simple spinner test with dummy await
    console.log("🧪 Testing spinner for 'done' command");

    progressBar = 0; // Show spinner
    progressTrick = new gizmo.Hourglass(24, {
      completed: () => (progressBar += min(0.5, progressBar + 0.1)),
      autoFlip: true,
    });
    needsPaint(); // Request paint

    // Dummy async work to test spinner visibility
    await new Promise(resolve => setTimeout(resolve, 2000)); // 2 second delay

    progressBar = 1.0; // Complete
    needsPaint();
    await new Promise(resolve => setTimeout(resolve, 300)); // Show completion

    progressBar = -1; // Hide
    progressTrick = null;

    console.log("🧪 Spinner test complete");
    makeFlash($, false);
    return true;

    /*
    let destination = params[0] || "upload"; // or "upload"
    if (destination === "u" || slug === "yes!") destination = "upload";
    //                                  ^ "yes!" is always an upload.
    let filename; // Used in painting upload.
    let recordingSlug;

    if (system.nopaint.recording) {
      console.log("🖌️ Saving recording:", destination);
      const record = system.nopaint.record;
      filename = `painting-${record[record.length - 1].timestamp}.png`;
      // ^ For below, because the record will be cleared.

      if (destination === "upload") {
        progressBar = 0;
        progressTrick = new gizmo.Hourglass(24, {
          completed: () => (progressBar += min(0.5, progressBar + 0.1)),
          autoFlip: true,
        });
      }

      const zipped = await zip({ destination, painting: { record } }, (p) => {
        console.log("🤐 Zip progress:", p);
        progressBar = p;
      });

      progressTrick = null;

      console.log("🤐 Zipped:", zipped);
      recordingSlug = zipped.slug;

      // TODO: Don't delete painting record unless `new` is entered. 23.10.03.01.51
      // system.nopaint.recording = false;
      // system.nopaint.record = [];
      // await store.delete("painting:record", "local:db");

      flashColor = [0, 255, 0];
    } else {
      filename = `painting-${num.timestamp()}.png`;
      flashColor = [255, 0, 0];
      console.warn("🖌️ No recording to save!");
    }

    // Always upload a PNG.
    if (destination === "upload") {
      console.log("🖼️ Uploading painting...");

      // Only initialize progress bar if not already started (by act() pre-emptively)
      if (progressBar < 0) {
        progressBar = 0; // Trigger progress bar rendering.
        progressTrick = new gizmo.Hourglass(24, {
          completed: () => (progressBar += min(0.5, progressBar + 0.1)),
          autoFlip: true,
        });
        needsPaint(); // Force a repaint to show the progress bar

        // Yield to the event loop so the progress bar can render
        await new Promise(resolve => setTimeout(resolve, 0));
      }

      try {
        console.log(`📞 Calling upload with recordingSlug: ${recordingSlug}`);
        const uploadData = store["painting:tags"]
          ? { ...store["painting"], tags: store["painting:tags"] }
          : store["painting"];
        const data = await upload(filename, uploadData, (p) => {
          console.log("🖌️ Painting progress:", p);
          progressBar = p;
        }, undefined, recordingSlug); // Pass bucket as undefined (use auth), recordingSlug as 5th param
        console.log("🪄 Painting uploaded:", filename, data);
        if (store["painting:tags"]) {
          delete store["painting:tags"];
          store.persist?.("painting:tags", "local:db");
        }

        // Show completed progress bar briefly before jumping
        progressBar = 1.0; // Full bar
        needsPaint(); // Force paint
        progressTrick?.stop?.(); // Stop the hourglass animation
        progressTrick = null;

        // Brief delay to show completed state
        await new Promise(resolve => setTimeout(resolve, 300));

        progressBar = -1; // Hide progress bar

        // For anonymous paintings with recordings, the slug is already combined in MongoDB
        // No need to update it separately

        // Jump to the painting using its code
        if (data.code) {
          console.log(`🎨 Your painting code: #${data.code}`);
          jump(`painting#${data.code}`);
        } else {
          // Fallback if no code (shouldn't happen but be safe)
          notice(`Saved!`, ["lime"]);
        }

        flashColor = [0, 255, 0];
        makeFlash($);
        return true; // Prevent default - we handled the upload
      } catch (err) {
        console.error("🪄 Painting upload failed:", err);
        flashColor = [255, 0, 0];
        progressBar = -1;
        makeFlash($);
        return true;
      }
    } else {
      makeFlash($);
      return true;
    }
    */

  } else if (slug === "flower") {
    jump("lmn-flower");
    return true;
  } else if (slug === "petal") {
    jump("lmn-petal");
    return true;
  } else if (slug === "bro") {
    jump("brother");
    return true;
  } else if (slug === "sis") {
    jump("sister");
    return true;
  } else if (slug === "gf") {
    jump("girlfriend");
    return true;
  } else if (slug === "bf") {
    jump("boyfriend");
    return true;
  } else if (slug === "bb") {
    jump("booted-by");
    return true;
  } else if (slug === "p" || slug === "pain") {
    jump("painting");
    return true;
  } else if (slug === "stample") {
    const arg = params[0];
    if (arg) {
      const safeArg = arg.startsWith("#") ? `%23${arg.slice(1)}` : arg;
      jump(["stample", safeArg].join("~"));
    } else {
      jump("stample");
    }
    return true;
  } else if (slug === "load") {
    // Load a file via URL.
    // Images:
    if (params[0].startsWith("http")) {
      // Replace painting with loaded image, adding it to the undo stack.
      try {
        const image = await net.preload(params[0]);
        system.nopaint.replace({ system, store, needsPaint }, image);
        flashColor = [0, 0, 255];
        makeFlash($);
        return true;
      } catch (err) {
        console.error("🚫 Could not load:", err);
        flashColor = [255, 0, 0];
        makeFlash($);
        return true;
      }
    } else {
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }
  } else if (slug === "mood:nuke" || slug === "mood:denuke") {
    const nuke = slug === "mood:nuke";
    const label = slug === "mood:nuke" ? "NUKE" : "DENUKE";
    const res = await net.userRequest("POST", "/api/mood", { nuke });
    flashColor = res?.deleted ? [0, 255, 0] : [255, 0, 0];
    if (res?.altered >= 0) {
      notice(`${label}D MOODS`);
    } else {
      notice(`${label} FAILED`, ["yellow", "red"]);
    }
    makeFlash($, true);
    return true;
  } else if (slug === "mood") {
    let res;
    const moodInput = params.join(" ").trim();
    if (moodInput.length > 0) {
      res = await net.userRequest("POST", "/api/mood", {
        mood: moodInput,
      });
    }

    if (moodInput.length === 0) {
      flashColor = [0, 255, 255]; // Cyan color for flash
      notice("EMPTY", ["cyan", "blue"]);
    } else {
      flashColor = res?.mood ? [0, 255, 0] : [255, 0, 0];

      if (res?.mood) {
        console.log("‍🍼 mood:", res.mood);
        notice(help.choose(":)", ":|", ":(", ":O", ":\\", ":/"));
      } else {
        const message = res?.message;
        let note = "ERROR";
        if (message === "unauthorized") note = "UNAUTHORIZED";
        makeFlash($, true);
        notice(note, ["yellow", "red"]);
        console.error("🍼🚫 Could not set mood.");
      }
    }
    makeFlash($);
    return true;
  } else if (slug === "tell") {
    // tell @handle your one-way message
    const to = params[0] || "";
    const body = params.slice(1).join(" ").trim();
    if (!to.startsWith("@")) {
      flashColor = [255, 255, 0];
      notice("TELL WHO?", ["yellow", "red"]);
      makeFlash($, true);
      return true;
    }
    if (!body) {
      flashColor = [255, 255, 0];
      notice("TELL WHAT?", ["yellow", "red"]);
      makeFlash($, true);
      return true;
    }
    const res = await net.userRequest("POST", "/api/tell", { to, text: body });
    if (res?.status === 200) {
      flashColor = [0, 255, 0];
      notice(`TOLD ${to.toUpperCase()}`);
    } else if (res?.status === 404) {
      flashColor = [255, 0, 0];
      notice("NO HANDLE", ["yellow", "red"]);
      makeFlash($, true);
    } else if (res?.status === 401 || res?.message === "unauthorized") {
      flashColor = [255, 0, 0];
      notice("LOG IN TO TELL", ["yellow", "red"]);
      makeFlash($, true);
    } else {
      flashColor = [255, 0, 0];
      notice("TELL FAILED", ["yellow", "red"]);
      makeFlash($, true);
    }
    makeFlash($);
    return true;
  } else if ((slug === "amail" || slug === "mail") && params.length > 0) {
    // mail @handle (or ac25namuc) your message — bare `mail` falls through
    // below and loads the piece instead. `amail` still answers too.
    const to = params[0];
    const body = params.slice(1).join(" ").trim();
    // `mail @handle` with nothing to say opens the conversation with them.
    if (!body) {
      jump(`mail~${to}`);
      return true;
    }
    const res = await net.userRequest("POST", "/api/mail", { to, text: body });
    if (res?.status === 200) {
      flashColor = [0, 255, 0];
      notice(`MAILED ${(res.to || to).toUpperCase()}`);
    } else if (res?.status === 404) {
      flashColor = [255, 0, 0];
      notice("NO SUCH USER", ["yellow", "red"]);
      makeFlash($, true);
    } else if (res?.status === 401 || res?.message === "unauthorized") {
      flashColor = [255, 0, 0];
      notice("LOG IN TO MAIL", ["yellow", "red"]);
      makeFlash($, true);
    } else {
      flashColor = [255, 0, 0];
      notice("MAIL FAILED", ["yellow", "red"]);
      makeFlash($, true);
    }
    makeFlash($);
    return true;
  } else if (text.startsWith("publish")) {
    const publishablePiece = store["publishable-piece"];
    if (!publishablePiece) {
      flashColor = [255, 0, 0];
      makeFlash($);
      notice("No piece found!", ["yellow", "red"]);
      console.error("🪄 No publishable piece found!");
      return true;
    }

    // 🐍
    // TODO: May need to detect (...) here and give the piece
    //       a random name if one is not specified.
    let publishSlug = params[0] || publishablePiece.slug;
    if (publishSlug === "(...)") {
      publishSlug = "sketch";
    }

    // Check if publishSlug contains only valid filename characters.
    if (!/^[a-zA-Z0-9_-]+$/.test(publishSlug)) {
      notice("BAD NAME", ["yellow", "red"]);
      // throw new Error("publishSlug contains invalid characters.");
    } else {
      await publishPiece(
        { api, send, jump, handle, upload },
        publishSlug,
        publishablePiece.source,
        publishablePiece.ext,
      );
    }

    return true;
  } else if (text.startsWith("channel") || text.startsWith("code-channel")) {
    // Set a `code-channel` for piece writing.
    let newChannel = params.join(" ") || "";
    let isNone = false;
    console.log("new channel:", newChannel);
    if (newChannel === "") {
      const currentChannel = await store.retrieve("code-channel");
      isNone = true;
      const text = currentChannel || "no channel";
      notice(
        text,
        text === "no channel" ? ["yellow", "red"] : ["white", "blue"],
        { wrap: "char" },
      );
    } else if (newChannel === "none") {
      newChannel = "";
      isNone = true;
      notice("no channel", ["yellow", "red"]);
      code.channel(newChannel);
    } else {
      notice(newChannel, ["white", "blue"]);
      code.channel(newChannel);
    }

    if (isNone) {
      flashColor = [255, 0, 0];
    } else {
      flashColor = [0, 0, 255];
    }
    makeFlash($);
    return true;
  } else if (text === "run") {
    send({ type: "post-to-parent", content: { type: "runPiece" } });
    makeFlash($);
    return true;
  } else if (text === "l5docs") {
    jump("out:/docs/l5:overview");
    makeFlash($);
    return true;
  } else if (text === "processingdocs") {
    jump("out:/docs/processing:overview");
    makeFlash($);
    return true;
  } else if (text === "l5" || text === "l5learn") {
    jump("out:/l5");
    makeFlash($);
    return true;
  } else if (text === "processing" || text === "processinglearn") {
    jump("out:/processing");
    makeFlash($);
    return true;
  } else if (text === "docs") {
    if (net.iframe) {
      send({ type: "post-to-parent", content: { type: "openDocs" } });
    } else {
      jump("out:/docs");
    }
    makeFlash($);
    return true;
  } else if (text.startsWith("edit")) {
    jump(
      "out:https://marketplace.visualstudio.com/items?itemName=aesthetic-computer.aesthetic-computer-code",
    );
    makeFlash($);
    return true;
  } else if (/^\++$/.test(text)) {
    // New window(s). '+' opens 1, '++' opens 2, '+++' opens 3, etc.
    // In Electron, the host webview wrapper intercepts and opens new BrowserWindows.
    const count = text.length;
    const isElectron = /Electron/i.test(navigator.userAgent || "");
    console.log(`[prompt] '${text}' command - opening ${count} new window(s)`, { 
      isElectron, 
      userAgent: navigator.userAgent,
      href: location.href 
    });
    // Send one request per window, with index for positioning
    for (let i = 0; i < count; i++) {
      send({ type: "window:open", content: { url: location.href, index: i, total: count } });
    }
    makeFlash($);
    return true;
  } else if (text === "-") {
    const isElectron = /Electron/i.test(navigator.userAgent || "");
    console.log("[prompt] '-' command - closing window", { 
      isElectron, 
      userAgent: navigator.userAgent 
    });
    try {
      send({ type: "window:close" });
    } catch (err) {
      console.error("[prompt] window:close send failed:", err);
      if (isElectron) {
        // Ask the Electron host to close this BrowserWindow (intercepted as a popup).
        console.log("[prompt] Attempting ac://close popup...");
        try {
          const result = window.open("ac://close", "_blank");
          console.log("[prompt] ac://close result:", result);
          if (!result) {
            console.log("[prompt] ac://close popup blocked, falling back to navigation");
            location.href = "ac://close";
          }
        } catch (innerErr) {
          console.error("[prompt] ac://close failed:", innerErr);
          console.log("[prompt] ac://close error, falling back to navigation");
          location.href = "ac://close";
        }
      } else {
        // Browsers will only allow this for script-opened tabs/windows.
        console.log("[prompt] Attempting window.close()...");
        window.close();
      }
    }
    makeFlash($);
    return true;
  } else if (text.startsWith("google")) {
    const query = text.substring(7).trim(); // Extract the search query
    jump(`https://www.google.com/search?q=${encodeURIComponent(query)}`);
    makeFlash($);
    return true;
  } else if (text.startsWith("source")) {
    // Try to grab the piece requested in param[0] or just load blank.
    const piece = params[0] || "blank";
    const { host, path } = parse(piece);

    // Replacement tokens for blank piece.
    const tokens = {
      name: "$NAME",
      timestamp: "$TIMESTAMP",
      desc: "$THIS_IS_A_TEMPLATE_FOR_MAKING_NEW_PIECES",
    };

    // Inject the Blank template with some starting data.
    function inject(body, desc) {
      return body
        .replaceAll(tokens.name, capitalize(piece))
        .replaceAll(tokens.timestamp, num.timestamp())
        .replaceAll(tokens.desc, desc);
    }

    try {
      const fullUrl = `https://${host}/${path}.mjs`;
      console.log("📥 Attempting to load source from url:", fullUrl);
      let result = await fetch(fullUrl);

      if (result.status === 404) {
        const anonUrl =
          "https://art.aesthetic.computer/" + path.split("/").pop() + ".mjs";
        console.log("🧑‍🤝‍🧑 Attempting to load piece from anon url:", anonUrl);
        result = await fetch(anonUrl);
        if (result.status === 404) {
          throw new Error("📄🚫 Piece not found.");
        }
      }

      let body = await result.text();
      if (piece === "blank") body = inject(body, `A blank piece.`);

      if (!net.iframe) {
        download(`${piece}.mjs`, body);
      } else {
        send({
          type: "post-to-parent",
          content: { type: "openSource", title: `${piece}.mjs`, source: body },
        });
      }

      flashColor = [0, 0, 255];
    } catch (err) {
      console.error("📄🤯", err);
      // Download the blank piece if the piece was not found,
      // and replace it.
      console.log("📄📥 Downloading the blank piece.");
      const { host, path } = parse("blank");
      const result = await fetch(`https://${host}/${path}.mjs`);
      let body = await result.text();
      let desc = params.slice(1).join(" ");
      if (desc.length === 0) desc = `A piece called \`${piece}\`.`;
      body = inject(body, desc);
      download(`${piece}.mjs`, body);
      flashColor = [0, 0, 255];
    }

    makeFlash($);
    return true;
  } else if (text.startsWith("html ") || text.startsWith("pack ") || text.startsWith("bundle ")) {
    // Generate a self-contained HTML pack for a piece (KidLisp $code or .mjs piece)
    const pieceCode = params[0];
    if (!pieceCode) {
      notice("Usage: pack $code or pack piece", ["red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }

    // Detect KidLisp ($code) vs normal .mjs piece
    const isKidlisp = pieceCode.startsWith("$");
    const code = isKidlisp ? pieceCode.slice(1) : pieceCode;
    const displayName = isKidlisp ? `$${code}` : code;

    // Initialize pack progress UI with structured timeline
    const timeline = makePackTimeline();
    advancePackStep(timeline, 'fetch', `Fetching ${displayName}...`);
    packProgress = { timeline, startTime: performance.now(), code: displayName };
    needsPaint();

    try {
      // Use streaming endpoint for progress updates
      // Hit the oven directly to avoid Netlify proxy timeout (26s limit + SSE buffering)
      const bundleParam = isKidlisp ? `code=$${code}` : `piece=${code}`;
      const response = await fetch(`https://oven.aesthetic.computer/pack-html?${bundleParam}&format=stream`);
      if (!response.ok) {
        throw new Error(`Pack API returned ${response.status}`);
      }
      const reader = response.body.getReader();
      const decoder = new TextDecoder();
      let buffer = '';
      let result = null;
      let currentEventType = null; // Persist across chunk boundaries
      let serverError = null; // Track server-side errors from SSE

      // Helper to parse SSE lines
      const parseSSELines = (lines) => {
        for (const line of lines) {
          if (line.startsWith('event: ')) {
            currentEventType = line.slice(7);
          } else if (line.startsWith('data: ') && currentEventType) {
            if (currentEventType === 'error') {
              try {
                const data = JSON.parse(line.slice(6));
                serverError = data.error || "Unknown server error";
              } catch (e) {
                serverError = line.slice(6);
              }
              currentEventType = null;
              continue;
            }
            try {
              const data = JSON.parse(line.slice(6));

              if (currentEventType === 'progress') {
                // Advance the structured timeline
                if (data.stage) {
                  advancePackStep(packProgress.timeline, data.stage, data.message);
                }
                needsPaint();
              } else if (currentEventType === 'complete') {
                result = data;
                advancePackStep(packProgress.timeline, 'complete', 'Done!');
                finalizePackTimeline(packProgress.timeline);
                needsPaint();
              }
            } catch (parseErr) {
              console.warn("SSE parse error:", parseErr, "line:", line.slice(0, 100));
            }
            currentEventType = null;
          }
        }
      };

      // Timeout: abort the stream if it takes longer than 2 minutes
      const PACK_TIMEOUT = 120_000;
      const timeoutId = setTimeout(() => {
        reader.cancel();
      }, PACK_TIMEOUT);

      try {
        while (true) {
          const { done, value } = await reader.read();
          if (done) {
            // Flush the decoder to get any remaining bytes
            buffer += decoder.decode();
            break;
          }

          buffer += decoder.decode(value, { stream: true });

          // Parse SSE events from buffer
          const lines = buffer.split('\n');
          buffer = lines.pop() || ''; // Keep incomplete line in buffer

          parseSSELines(lines);

          // Stop reading if server sent an error event
          if (serverError) break;
        }
      } finally {
        clearTimeout(timeoutId);
      }

      // Process any remaining data in buffer after stream ends
      if (buffer.trim()) {
        const finalLines = buffer.split('\n');
        parseSSELines(finalLines);
      }

      if (serverError) {
        throw new Error(serverError);
      }

      if (!result) {
        throw new Error("No result received from pack API");
      }

      // Decode base64 content and download
      const htmlContent = atob(result.content);
      download(result.filename, htmlContent, { type: "text/html" });

      notice("Downloaded " + result.filename + " (" + result.sizeKB + "KB)", ["lime"]);
      flashColor = [0, 255, 0];
    } catch (err) {
      console.error("Pack error:", err);
      notice("Pack failed: " + err.message, ["red"]);
      flashColor = [255, 0, 0];
    }

    // Clear pack progress
    packProgress = null;

    makeFlash($);
    return true;
  } else if (text.startsWith("packjs ")) {
    // Generate aesthetic.computer.js — a frozen single-file JS *library*
    // version of the AC runtime (mirrors `pack`, but emits a .js library
    // instead of a self-contained HTML document).
    const pieceCode = params[0];
    if (!pieceCode) {
      notice("Usage: packjs $code or packjs piece", ["red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }

    const isKidlisp = pieceCode.startsWith("$");
    const code = isKidlisp ? pieceCode.slice(1) : pieceCode;
    const displayName = isKidlisp ? `$${code}` : code;

    const timeline = makePackTimeline();
    advancePackStep(timeline, "fetch", `Fetching ${displayName}...`);
    packProgress = { timeline, startTime: performance.now(), code: displayName };
    needsPaint();

    try {
      // Hit the oven directly (same as `pack`) to avoid proxy timeouts/SSE buffering.
      const bundleParam = isKidlisp ? `code=$${code}` : `piece=${code}`;
      const response = await fetch(`https://oven.aesthetic.computer/packjs?${bundleParam}&format=stream`);
      if (!response.ok) throw new Error(`PackJS API returned ${response.status}`);

      const reader = response.body.getReader();
      const decoder = new TextDecoder();
      let buffer = "";
      let result = null;
      let currentEventType = null;
      let serverError = null;

      const parseSSELines = (lines) => {
        for (const line of lines) {
          if (line.startsWith("event: ")) {
            currentEventType = line.slice(7);
          } else if (line.startsWith("data: ") && currentEventType) {
            if (currentEventType === "error") {
              try { serverError = JSON.parse(line.slice(6)).error || "Unknown server error"; }
              catch (e) { serverError = line.slice(6); }
              currentEventType = null;
              continue;
            }
            try {
              const data = JSON.parse(line.slice(6));
              if (currentEventType === "progress") {
                if (data.stage) advancePackStep(packProgress.timeline, data.stage, data.message);
                needsPaint();
              } else if (currentEventType === "complete") {
                result = data;
                advancePackStep(packProgress.timeline, "complete", "Done!");
                finalizePackTimeline(packProgress.timeline);
                needsPaint();
              }
            } catch (parseErr) {
              console.warn("SSE parse error:", parseErr, "line:", line.slice(0, 100));
            }
            currentEventType = null;
          }
        }
      };

      const PACK_TIMEOUT = 120_000;
      const timeoutId = setTimeout(() => reader.cancel(), PACK_TIMEOUT);

      try {
        while (true) {
          const { done, value } = await reader.read();
          if (done) { buffer += decoder.decode(); break; }
          buffer += decoder.decode(value, { stream: true });
          const lines = buffer.split("\n");
          buffer = lines.pop() || "";
          parseSSELines(lines);
          if (serverError) break;
        }
      } finally {
        clearTimeout(timeoutId);
      }

      if (buffer.trim()) parseSSELines(buffer.split("\n"));

      if (serverError) throw new Error(serverError);
      if (!result) throw new Error("No result received from packjs API");

      const jsContent = atob(result.content);
      download(result.filename, jsContent, { type: "application/javascript" });

      notice("Downloaded " + result.filename + " (" + result.sizeKB + "KB)", ["lime"]);
      flashColor = [0, 255, 0];
    } catch (err) {
      console.error("PackJS error:", err);
      notice("PackJS failed: " + err.message, ["red"]);
      flashColor = [255, 0, 0];
    }

    packProgress = null;
    makeFlash($);
    return true;
  } else if (text.startsWith("m4d ") || text.startsWith("4d ")) {
    // Generate an offline Max for Live device (.amxd) for any piece
    const pieceRef = params[0];
    if (!pieceRef) {
      notice("Usage: m4d piece or m4d $code", ["red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }

    const isKidlisp = pieceRef.startsWith("$");
    const code = isKidlisp ? pieceRef.slice(1) : pieceRef;
    const displayName = isKidlisp ? `$${code}` : code;

    // Show indeterminate progress overlay
    const m4dTimeline = makePackTimeline();
    advancePackStep(m4dTimeline, 'fetch', `Building M4L device for ${displayName}...`);
    packProgress = { timeline: m4dTimeline, startTime: performance.now(), code: displayName };
    needsPaint();

    try {
      const bundleParam = isKidlisp ? `code=$${code}` : `piece=${code}`;
      const response = await fetch(`/api/pack-html?${bundleParam}&format=m4d`);

      if (!response.ok) {
        const err = await response.json().catch(() => ({ error: `HTTP ${response.status}` }));
        throw new Error(err.error || `M4D API returned ${response.status}`);
      }

      advancePackStep(packProgress.timeline, 'complete', 'Downloading .amxd...');
      finalizePackTimeline(packProgress.timeline);
      needsPaint();

      // Convert binary to latin1 string for reliable worker→main postMessage transfer
      const buffer = await response.arrayBuffer();
      const bytes = new Uint8Array(buffer);
      let binaryStr = '';
      const chunk = 8192;
      for (let i = 0; i < bytes.length; i += chunk) {
        binaryStr += String.fromCharCode.apply(null, bytes.subarray(i, i + chunk));
      }
      download(`AC ${displayName} (offline).amxd`, binaryStr, { encoding: "binary" });

      notice(`Downloaded AC ${displayName} (offline).amxd`, ["lime"]);
      flashColor = [0, 255, 0];
    } catch (err) {
      console.error("M4D error:", err);
      notice("M4D failed: " + err.message, ["red"]);
      flashColor = [255, 0, 0];
    }

    packProgress = null;
    makeFlash($);
    return true;
  } else if (text.startsWith("m4do ") || text.startsWith("4do ")) {
    // Generate an online Max for Live device (.amxd) that loads the live URL
    const pieceRef = params[0];
    if (!pieceRef) {
      notice("Usage: m4do piece", ["red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }

    const displayName = pieceRef;
    const liveUrl = `https://aesthetic.computer/${pieceRef}?nogap=true&daw=true&nolabel=true`;
    const width = 400, height = 200;

    // Build a minimal M4L patcher with jweb~ pointing to the live URL
    const patcher = {
      patcher: {
        fileversion: 1,
        appversion: { major: 9, minor: 0, revision: 7, architecture: "x64", modernui: 1 },
        classnamespace: "box",
        rect: [134, 174, 800, 600],
        openrect: [0, 0, width, height],
        openinpresentation: 1,
        gridsize: [15, 15],
        enablehscroll: 0, enablevscroll: 0,
        devicewidth: width,
        description: `Aesthetic Computer ${displayName} (online)`,
        boxes: [
          { box: { disablefind: 0, id: "obj-jweb", latency: 0, maxclass: "jweb~", numinlets: 1, numoutlets: 3, outlettype: ["signal","signal",""], patching_rect: [10,50,width,height], presentation: 1, presentation_rect: [0,0,width+1,height+1], rendermode: 1, url: liveUrl } },
          { box: { id: "obj-plugout", maxclass: "newobj", numinlets: 2, numoutlets: 0, patching_rect: [10,280,75,22], text: "plugout~ 1 2" } },
          { box: { id: "obj-thisdevice", maxclass: "newobj", numinlets: 1, numoutlets: 3, outlettype: ["bang","int","int"], patching_rect: [350,50,85,22], text: "live.thisdevice" } },
          { box: { id: "obj-print", maxclass: "newobj", numinlets: 1, numoutlets: 0, patching_rect: [350,80,150,22], text: `print [AC-${displayName.toUpperCase()}]` } },
          { box: { id: "obj-route", maxclass: "newobj", numinlets: 1, numoutlets: 2, outlettype: ["",""], patching_rect: [350,140,60,22], text: "route ready" } },
          { box: { id: "obj-activate", maxclass: "message", numinlets: 2, numoutlets: 1, outlettype: [""], patching_rect: [350,170,60,22], text: "activate 1" } },
        ],
        lines: [
          { patchline: { destination: ["obj-plugout",0], source: ["obj-jweb",0] } },
          { patchline: { destination: ["obj-plugout",1], source: ["obj-jweb",1] } },
          { patchline: { destination: ["obj-print",0], source: ["obj-thisdevice",0] } },
          { patchline: { destination: ["obj-route",0], source: ["obj-jweb",2] } },
          { patchline: { destination: ["obj-activate",0], source: ["obj-route",0] } },
          { patchline: { destination: ["obj-jweb",0], source: ["obj-activate",0] } },
        ],
        dependency_cache: [], latency: 0, is_mpe: 0,
        external_mpe_tuning_enabled: 0, minimum_live_version: "",
        minimum_max_version: "", platform_compatibility: 0, autosave: 0,
      },
    };

    // Pack into .amxd binary (header + length + JSON)
    const M4L_HEADER = "ampf\x04\x00\x00\x00iiiimeta\x04\x00\x00\x00\x00\x00\x00\x00ptch";
    const jsonStr = JSON.stringify(patcher);
    const jsonBytes = new TextEncoder().encode(jsonStr);
    const headerBytes = new Uint8Array([...M4L_HEADER].map(c => c.charCodeAt(0)));
    const lenBuf = new Uint8Array(4);
    new DataView(lenBuf.buffer).setUint32(0, jsonBytes.length, true); // little-endian
    const binary = new Uint8Array(headerBytes.length + 4 + jsonBytes.length);
    binary.set(headerBytes, 0);
    binary.set(lenBuf, headerBytes.length);
    binary.set(jsonBytes, headerBytes.length + 4);

    // Convert binary to latin1 string for reliable worker→main postMessage transfer
    let binaryStr = '';
    const chunk = 8192;
    for (let i = 0; i < binary.length; i += chunk) {
      binaryStr += String.fromCharCode.apply(null, binary.subarray(i, i + chunk));
    }
    download(`AC ${displayName} (online).amxd`, binaryStr, { encoding: "binary" });

    notice(`Downloaded AC ${displayName} (online).amxd`, ["lime"]);
    flashColor = [0, 255, 0];
    makeFlash($);
    return true;
  } else if (slugWithoutColon === "os") {
    // Build a bootable OS ISO for any piece (Alpine default, or os:fedora).
    // In Electron on Linux: scan USB → build → download → flash → eject.
    // In browser: build → trigger ISO download.
    const colonParts = slug.split(":");
    // os:flavor or os:nocache or os:flavor:nocache
    let flavor = "alpine";
    let nocache = false;
    for (let i = 1; i < colonParts.length; i++) {
      const part = colonParts[i].toLowerCase();
      if (part === "nocache") { nocache = true; }
      else if (["alpine", "fedora", "native"].includes(part)) { flavor = part; }
      else {
        notice(`Unknown OS option: ${part}. Use alpine, fedora, native, or nocache.`, ["red"]);
        flashColor = [255, 0, 0];
        makeFlash($);
        return true;
      }
    }
    const pieceRef = (params[0] || "").trim();
    if (!pieceRef || pieceRef === "?" || pieceRef.toLowerCase() === "help") {
      // No args: jump to the os piece (build browser + download)
      jump("os");
      return true;
    }

    const isKidlisp = pieceRef.startsWith("$");
    const code = isKidlisp ? pieceRef.slice(1) : pieceRef;
    if (!code) {
      notice("Usage: os piece or os $code", ["red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }
    const displayName = isKidlisp ? `$${code}` : code;
    const bundleParam = isKidlisp
      ? `code=${encodeURIComponent(`$${code}`)}`
      : `piece=${encodeURIComponent(code)}`;

    // Detect Electron for direct USB flash support.
    const isElectron = /Electron/i.test(navigator.userAgent || "");
    usbTargetDevice = null;

    // In Electron: scan for USB devices before starting the build.
    if (isElectron) {
      notice("Scanning for USB devices...", ["cyan"]);
      needsPaint();
      try {
        const devResult = await api.usb.listDevices();
        if (!devResult.success || !devResult.devices?.length) {
          notice("No USB devices found — falling back to download", ["yellow"]);
        } else {
          const devices = devResult.devices;
          if (devices.length === 1) {
            usbTargetDevice = devices[0];
            notice(`USB: ${usbTargetDevice.model || usbTargetDevice.name} (${usbTargetDevice.size})`, ["cyan"]);
          } else {
            // Show all devices — auto-select first one.
            for (let i = 0; i < devices.length; i++) {
              notice(`  ${i + 1}. ${devices[i].model || devices[i].name} (${devices[i].size}) ${devices[i].path}`, ["cyan"]);
            }
            usbTargetDevice = devices[0];
            notice(`Using: ${usbTargetDevice.path}`, ["cyan"]);
          }
          notice(`Will flash to ${usbTargetDevice.path} after build`, ["lime"]);
        }
      } catch (err) {
        notice("USB scan failed: " + err.message, ["yellow"]);
      }
      needsPaint();
    }

    // OS-specific timeline steps (match stage names from os-builder.mjs)
    const osTimelineSteps = flavor === 'native' ? [
      { id: 'native', label: 'Fetch Image', status: 'pending', message: null, time: null },
    ] : [
      { id: 'manifest', label: 'Fetch Manifest', status: 'pending', message: null, time: null },
      { id: 'base', label: 'Verify Base Image', status: 'pending', message: null, time: null },
      { id: 'bundle', label: 'Bundle Piece', status: 'pending', message: null, time: null },
      { id: 'cache-check', label: 'Check CDN Cache', status: 'pending', message: null, time: null },
      { id: 'copy', label: 'Copy Base Image', status: 'pending', message: null, time: null },
      { id: 'extract', label: 'Extract Partition', status: 'pending', message: null, time: null },
      { id: 'inject', label: 'Inject Piece', status: 'pending', message: null, time: null },
      { id: 'write-back', label: 'Write Partition', status: 'pending', message: null, time: null },
      { id: 'upload', label: 'Upload to CDN', status: 'pending', message: null, time: null },
    ];
    // Add USB flash steps when flashing to USB.
    if (usbTargetDevice) {
      osTimelineSteps.push(
        { id: 'download', label: 'Download Image', status: 'pending', message: null, time: null },
        { id: 'write-usb', label: 'Write to USB', status: 'pending', message: null, time: null },
        { id: 'eject', label: 'Eject USB', status: 'pending', message: null, time: null },
      );
    }
    osTimelineSteps.push({ id: 'done', label: 'Done!', status: 'pending', message: null, time: null });

    advancePackStep(osTimelineSteps, 'manifest', `Building ${flavor} OS for ${displayName}...`);
    packProgress = { timeline: osTimelineSteps, startTime: performance.now(), code: `OS ${displayName} (${flavor})` };
    notice(`Flavor: ${flavor}`, ["cyan"]);
    needsPaint();

    try {
      const response = await fetch(`https://oven.aesthetic.computer/os?${bundleParam}&format=stream&density=8&flavor=${flavor}${nocache ? "&nocache=1" : ""}`);
      if (!response.ok) {
        const err = await response.json().catch(() => ({ error: `HTTP ${response.status}` }));
        throw new Error(err.error || `OS API returned ${response.status}`);
      }

      const reader = response.body.getReader();
      const decoder = new TextDecoder();
      let buffer = '';
      let result = null;
      let currentEventType = null;
      let serverError = null;

      const parseSSELines = (lines) => {
        for (const line of lines) {
          if (line.startsWith('event: ')) {
            currentEventType = line.slice(7);
          } else if (line.startsWith('data: ') && currentEventType) {
            if (currentEventType === 'error') {
              try { serverError = JSON.parse(line.slice(6)).error || "Unknown error"; }
              catch { serverError = line.slice(6); }
              currentEventType = null;
              continue;
            }
            try {
              const data = JSON.parse(line.slice(6));
              if (currentEventType === 'progress' && data.stage) {
                advancePackStep(packProgress.timeline, data.stage, data.message);
                needsPaint();
              } else if (currentEventType === 'complete') {
                result = data;
                if (!usbTargetDevice) {
                  advancePackStep(packProgress.timeline, 'done', 'Done!');
                  finalizePackTimeline(packProgress.timeline);
                }
                needsPaint();
              }
            } catch {}
            currentEventType = null;
          }
        }
      };

      const timeoutId = setTimeout(() => reader.cancel(), 300_000);
      try {
        while (true) {
          const { done: streamDone, value } = await reader.read();
          if (streamDone) { buffer += decoder.decode(); break; }
          buffer += decoder.decode(value, { stream: true });
          const lines = buffer.split('\n');
          buffer = lines.pop() || '';
          parseSSELines(lines);
          if (serverError) break;
        }
      } finally { clearTimeout(timeoutId); }

      if (buffer.trim()) parseSSELines(buffer.split('\n'));
      if (serverError) throw new Error(serverError);
      if (!result) throw new Error("No result received from OS build API");

      const downloadUrl = result.downloadUrl || `https://oven.aesthetic.computer/os?${bundleParam}`;
      const isoFilename = result.filename || `${displayName}-${flavor}-os.${flavor === 'native' ? 'img.gz' : 'iso'}`;

      if (usbTargetDevice) {
        // Electron USB flash: download image → write to USB → eject.
        advancePackStep(packProgress.timeline, 'download', 'Downloading image...');
        needsPaint();
        const flashResult = await api.usb.flashImage({
          url: downloadUrl,
          devicePath: usbTargetDevice.path,
          filename: isoFilename,
        });
        if (flashResult.success) {
          advancePackStep(packProgress.timeline, 'done', 'Done!');
          finalizePackTimeline(packProgress.timeline);
          needsPaint();
          notice(`Flashed ${displayName} to ${usbTargetDevice.path}!`, ["lime"]);
          notice("Remove USB safely.", ["lime"]);
          flashColor = [0, 255, 0];
        } else {
          throw new Error(flashResult.error || "USB flash failed");
        }
      } else {
        // Browser fallback: trigger ISO download.
        send({ type: "download-url", content: { url: downloadUrl, filename: isoFilename } });
        const sizeHint = flavor === "native" ? "27MB" : flavor === "alpine" ? "~1GB" : "~3GB";
        notice(`OS ${flavor === "native" ? "image" : "ISO"} ready for ${displayName} — downloading ${sizeHint}`, ["lime"]);
        flashColor = [0, 255, 0];
      }
    } catch (err) {
      console.error("OS build error:", err);
      notice("OS build failed: " + err.message, ["red"]);
      flashColor = [255, 0, 0];
    }

    usbTargetDevice = null;
    packProgress = null;
    makeFlash($);
    return true;
  } else if (text === "wallet" || text.startsWith("wallet ")) {
    // Tezos wallet: connect, view, disconnect
    const subcommand = params[0]?.toLowerCase();

    try {
      // Check if already connected (from localStorage session)
      const existingAddress = tezosWalletAddress || await api.tezos.address();

      if (subcommand === "disconnect") {
        // Disconnect wallet
        await api.tezos.disconnect();
        tezosWalletAddress = null;
        tezosWalletBalance = null;
        tezosDomainName = null;
        notice("ꜩ Wallet disconnected", ["yellow"]);
        flashColor = [255, 200, 0];
      } else if (subcommand === "status") {
        // Show status without connecting
        if (existingAddress) {
          tezosWalletAddress = existingAddress;
          const [balance, domain] = await Promise.all([
            fetchTezosBalance(existingAddress, tezosNetwork),
            fetchTezosDomain(existingAddress, tezosNetwork)
          ]);
          tezosWalletBalance = balance;
          tezosDomainName = domain;
          tezosBalanceLastFetch = Date.now();
          const balanceStr = balance !== null ? `${balance.toFixed(2)}ꜩ` : "?ꜩ";
          const displayName = domain || `${existingAddress.slice(0, 8)}...${existingAddress.slice(-4)}`;
          notice(`ꜩ ${displayName}`, ["cyan"]);
          notice(`${balanceStr} • ${tezosNetwork}`, ["gray"]);
          flashColor = [0, 200, 255];
        } else {
          notice("ꜩ No wallet connected", ["gray"]);
          notice("Type 'wallet' to connect", ["gray"]);
          flashColor = [100, 100, 100];
        }
      } else if (!subcommand || subcommand === "connect") {
        // Jump to wallet piece for connection UI
        // The /wallet piece will handle address entry and connection
        makeFlash($);
        jump("wallet");
        return true;
      } else {
        notice("Usage: wallet [disconnect|status]", ["yellow"]);
        notice("  wallet - connect & view", ["gray"]);
        notice("  wallet mainnet - use mainnet", ["gray"]);
        flashColor = [255, 200, 0];
      }
    } catch (err) {
      console.error("Wallet error:", err);
      // Handle user cancellation gracefully (various error messages from Beacon)
      const errMsg = (err.message || err || "").toLowerCase();
      if (errMsg.includes("aborted") ||
          errMsg.includes("cancel") ||
          errMsg.includes("reject") ||
          errMsg.includes("denied") ||
          errMsg.includes("closed") ||
          errMsg.includes("dismissed") ||
          errMsg.includes("user")) {
        notice("ꜩ Connection cancelled", ["gray"]);
        flashColor = [100, 100, 100];
      } else {
        notice("Wallet error: " + (err.message || err), ["red"]);
        flashColor = [255, 0, 0];
      }
    }

    makeFlash($);
    return true;
  } else if (text === "tezos" || text.startsWith("tezos ")) {
    // Legacy alias - redirect to wallet
    notice("Use 'wallet' command instead", ["yellow"]);
    flashColor = [255, 200, 0];
    makeFlash($);
    return true;
  } else if (text.startsWith("keep ")) {
    // Mint a KidLisp piece as an NFT on Tezos (user pays with their wallet)
    const pieceCode = params[0];
    if (!pieceCode) {
      notice("Usage: keep $code", ["red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }

    // Normalize piece code (ensure it starts with $)
    const code = pieceCode.startsWith("$") ? pieceCode.slice(1) : pieceCode;

    // For new mints, require AC login
    // For existing tokens, allow access (token owner can resync without AC account)
    // The keep piece will handle authorization based on wallet ownership
    if (!user) {
      // Let them through - keep.mjs will show appropriate UI
      // If token exists, they can view/resync with just wallet
      // If token doesn't exist, keep.mjs will show login prompt
      console.log("🪙 KEEP: User not logged in, allowing access to keep piece (will check wallet ownership)");
    }

    // Jump to the dedicated keep piece for multi-step minting flow
    store["keep:piece"] = code;
    jump(`keep~$${code}`);
    return true;
  } else if (text.startsWith("email")) {
    // Set user email.
    const email = text.split(" ")[1];
    let clear = true;
    if (email) {
      const res = await net.userRequest("POST", "/api/email", {
        email,
        name: email,
      });
      console.log("Request:", res);
      if (res.email) {
        flashColor = [0, 255, 0];
        notice("Check " + res.email);
        send({ type: "keyboard:close" });
        profile = new ui.TextButton(currentLang().resendEmail, welcomePos(screen));
        profile.stickyScrubbing = true; // Prevent drag-between-button behavior
        profileAction = "resend-verification";
        ellipsisTicker = new gizmo.EllipsisTicker();
        user.email = res.email; // Update the global `user` object for this session.
        user.name = res.email;
        // store["aesthetic:refresh-user"] = true;
        // store.persist("aesthetic:refresh-user");
        fetchUserAPI = api;
        fetchUser();
      } else {
        flashColor = [255, 0, 0];
        console.warn(res.message);
        notice("NETWORK ERROR", ["yellow", "red"]);
        clear = false;
      }
    } else {
      flashColor = [255, 0, 0];
    }
    makeFlash($, clear);
    return true;
  } else if (slug === "admin:shop") {
    jump("https://admin.shopify.com");
    makeFlash($);
    return true;
  } else if (slug === "admin:shop-editor") {
    jump("https://admin.shopify.com/store/aesthetic-computer/themes/141869547701");
    makeFlash($);
    return true;
  } else if (slug.startsWith("admin:migrate-")) {
    // Usage: `admin:migrate-painting`
    //        `admin:migrate-piece`
    const res = await net.userRequest(
      "GET",
      `/api/admin?migrate=${slug.split("-")[1]}`,
    );
    flashColor = res && res.status === 202 ? [0, 255, 0] : [255, 0, 0];
    if (res && res.status === 202) {
      notice("MIGRATION STARTED ;)");

      // Optionally, you could automatically jump to the new location if desired
      // For example, if migrating to a new piece, you might want to jump there directly
      // const newSlug = "new-piece-slug"; // Replace with actual logic to determine new slug
      // jump(newSlug);
    }
    makeFlash($);
    return true;
  } else if (text.startsWith("handle") && !text.startsWith("handles")) {
    // Set user handle or jump to handle color customization piece.

    // Make sure there is a parameter.
    const handleWords = text.trim().split(/\s+/).slice(1);
    let newHandle = handleWords[0];
    if (!newHandle) {
      // No parameter - jump to handle customization piece
      if (user && handle()) {
        makeFlash($);
        jump("handle");
        return true;
      } else {
        // User doesn't have a handle yet - show empty notice
        flashColor = [0, 0, 128];
        makeFlash($);
        notice("EMPTY", ["cyan", "blue"]);
        return true;
      }
    }

    if (handleWords.length > 1) {
      notice("NO SPACES", ["yellow", "red"]);
      return true;
    }

    if (newHandle[0] === "@") newHandle = newHandle.slice(1); // Strip off any leading "@" sign to help with validation.

    // And a handle has been specified.
    const validated = validateHandle(newHandle);
    if (newHandle?.length > 0 && validated === "valid") {
      const res = await net.userRequest("POST", "/handle", {
        handle: newHandle,
      });
      const handleChanged = res?.handle;
      flashColor = handleChanged ? [0, 255, 0] : [255, 0, 0];
      if (handleChanged) {
        const previousHandle = handle();
        broadcast("handle:updated:" + res.handle);
        console.log("🧖 Handle changed:", res.handle);
        makeFlash($, true);
        if (previousHandle) notice("@" + res.handle);
        profileAction = "profile";
        store["handle"] = res.handle;
        if (!previousHandle) {
          send({ type: "analytics", content: { action: "handle_created" } });
          if (net.iframe) jump("chat");
          else send({ type: "onboarding:complete" });
          beep();
        }
        // store.persist("handle");
      } else {
        const note = res?.message || "error";
        console.log("Response:", res);
        makeFlash($, true);
        notice(note.toUpperCase(), ["yellow", "red"]);
      }
      needsPaint();
    } else {
      console.warn("🧖 No @handle specified / bad handle design:", validated);
      notice(handleProblem(newHandle, validated), ["yellow", "red"]);
    }
    return true;
  } else if (text.startsWith("admin:handle:strip")) {
    const handleToStrip = text.split(" ")[1];
    //  🩹️ Strip the handle from a user.

    if (handleToStrip) {
      console.log("🩹 Stripping handle:", handleToStrip);
      const res = await net.userRequest("POST", "/handle", {
        handle: handleToStrip,
        action: "strip",
      });

      console.log("🩹 Strip result:", res);
      notice(
        res.message.toUpperCase(),
        res.status === 200 ? undefined : ["yellow", "red"],
      );
      flashColor = res.status === 200 ? "lime" : "red";
      makeFlash($, true);
      // If the handle was stripped then somehow broadcast it
      // and update the chat.
    }

    return true;
  } else if (text.startsWith("admin:chat-system:mute")) {
    const userToMute = text.split(" ")[1];
    const res = await net.userRequest("POST", "/handle", {
      handle: userToMute, // could be a handle, sub, or email
      action: "chat-system:mute",
    });
    // console.log("🦻 Mute result:", res);
    notice(
      res.message.toUpperCase(),
      res.status === 200 ? undefined : ["yellow", "red"],
    );
    flashColor = res.status === 200 ? "lime" : "red";
    makeFlash($, true);
    return true;
  } else if (text.startsWith("admin:chat-system:unmute")) {
    const userToMute = text.split(" ")[1];
    const res = await net.userRequest("POST", "/handle", {
      handle: userToMute, // could be a handle, sub, or email
      action: "chat-system:unmute",
    });
    // console.log("🦻 Unmute result:", res);
    notice(
      res.message.toUpperCase(),
      res.status === 200 ? undefined : ["yellow", "red"],
    );
    flashColor = res.status === 200 ? "lime" : "red";
    makeFlash($, true);
    return true;
  } else if (text.startsWith("patch ") || text === "patch") {
    // 🤖 Admin-only command to spawn a GitHub Copilot coding agent
    // Usage: `patch <prompt/instruction for the agent>`
    const prompt = text.replace(/^patch\s*/, "").trim();
    
    if (!prompt) {
      notice("ENTER A PROMPT", ["yellow", "red"]);
      flashColor = [255, 128, 0];
      makeFlash($);
      return true;
    }

    if (!user) {
      notice("LOGIN REQUIRED", ["yellow", "red"]);
      flashColor = [255, 0, 0];
      makeFlash($);
      return true;
    }

    notice("SPAWNING AGENT...", ["cyan", "blue"]);
    progressBar = 0.1; // Show some initial progress

    try {
      const res = await net.userRequest("POST", "/patch", { prompt });
      
      if (res && res.success) {
        progressBar = 1;
        flashColor = [0, 255, 0];
        notice("AGENT SPAWNED", ["lime", "green"]);
        
        // If we got a URL, offer to open it
        if (res.data?.url) {
          console.log("🤖 PR Agent issue:", res.data.url);
          setTimeout(() => {
            notice(`#${res.data.jobId?.replace("issue-", "")}`, ["cyan", "blue"]);
          }, 1500);
        }
      } else {
        progressBar = -1;
        flashColor = [255, 0, 0];
        const msg = res?.message || "ERROR";
        notice(msg.toUpperCase().substring(0, 20), ["yellow", "red"]);
      }
    } catch (err) {
      progressBar = -1;
      flashColor = [255, 0, 0];
      console.error("🔴 Patch error:", err);
      notice("FAILED", ["yellow", "red"]);
    }
    
    makeFlash($, true);
    return true;
  } else if ((text === "ul" || text === "upload") && store["painting"]) {
    if (!navigator.onLine) {
      flashColor = [255, 0, 0];
      notice("OFFLINE", ["yellow", "red"]);
    } else {
      const filename = `painting-${num.timestamp()}.png`;
      // The first dashed string will get replaced with a slash / media directory filter on the server.
      progressBar = 0; // Trigger progress bar rendering.
      try {
        const data = await upload(
          filename,
          store["painting"],
          (p) => (progressBar = p),
        );
        console.log("🪄 Painting uploaded:", filename, data);
        flashColor = [0, 255, 0, 128];
        makeFlash($);
        const slug = user
          ? `${handle() || user.email}/painting/${data.slug}`
          : data.slug;
        jump(`download:painting ${slug}`);
      } catch (err) {
        console.error("🪄 Painting upload failed:", err);
        flashColor = [255, 0, 0, 127];
        makeFlash($);
      }
    }
    return true;
  } else if (slug === "flip" || slug === "flop") {
    if (!system.painting) {
      jump("prompt~new"); // No painting to turn yet: offer `new` first.
      return true;
    }
    // Direct pixel remapping — paste() with negative scale is broken in grid().
    const w = system.painting.width,
      h = system.painting.height;
    const src = system.painting.pixels;
    const dst = new Uint8ClampedArray(w * h * 4);

    if (slug === "flip") {
      // Vertical mirror: reverse row order.
      for (let y = 0; y < h; y++) {
        const srcOff = y * w * 4;
        const dstOff = (h - 1 - y) * w * 4;
        dst.set(src.subarray(srcOff, srcOff + w * 4), dstOff);
      }
    } else {
      // Horizontal mirror: reverse each row left-to-right.
      for (let y = 0; y < h; y++) {
        for (let x = 0; x < w; x++) {
          const si = (y * w + x) * 4;
          const di = (y * w + (w - 1 - x)) * 4;
          dst[di] = src[si];
          dst[di + 1] = src[si + 1];
          dst[di + 2] = src[si + 2];
          dst[di + 3] = src[si + 3];
        }
      }
    }

    system.painting = { width: w, height: h, pixels: dst };

    // Also mirror the nopaint overlay buffer.
    if (system.nopaint.buffer?.pixels) {
      const bs = system.nopaint.buffer.pixels;
      const bd = new Uint8ClampedArray(w * h * 4);
      if (slug === "flip") {
        for (let y = 0; y < h; y++) {
          const off = y * w * 4;
          bd.set(bs.subarray(off, off + w * 4), (h - 1 - y) * w * 4);
        }
      } else {
        for (let y = 0; y < h; y++) {
          for (let x = 0; x < w; x++) {
            const si = (y * w + x) * 4;
            const di = (y * w + (w - 1 - x)) * 4;
            bd[di] = bs[si]; bd[di+1] = bs[si+1];
            bd[di+2] = bs[si+2]; bd[di+3] = bs[si+3];
          }
        }
      }
      system.nopaint.buffer = { width: w, height: h, pixels: bd };
    }

    // Persist the painting.
    store["painting"] = {
      width: system.painting.width,
      height: system.painting.height,
      pixels: system.painting.pixels,
    };
    store.persist("painting", "local:db");

    // 🎨 Broadcast painting flip/flop to other tabs
    if (typeof $commonApi !== 'undefined' && $commonApi.broadcastPaintingUpdate) {
      $commonApi.broadcastPaintingUpdate("updated", {
        source: "transform",
        operation: slug,
        vertical: slug === "flip"
      });
    }

    system.nopaint.addUndoPainting(system.painting, slug);
    flashColor = [0, 0, 255];
    makeFlash($);
    return true;
  } else if (slug === "right" || slug === "left") {
    if (!system.painting) {
      jump("prompt~new"); // No painting to turn yet: offer `new` first.
      return true;
    }
    // Direct pixel remapping — grid() rotation draws overlapping boxes.
    const w = system.painting.width, h = system.painting.height;
    const nw = h, nh = w; // Swapped dimensions for 90° rotation.
    const src = system.painting.pixels;
    const dst = new Uint8ClampedArray(nw * nh * 4);

    for (let sy = 0; sy < h; sy++) {
      for (let sx = 0; sx < w; sx++) {
        const si = (sy * w + sx) * 4;
        let dx, dy;
        if (slug === "right") {
          // 90° CW: src(x,y) → dst(h-1-y, x)
          dx = h - 1 - sy;
          dy = sx;
        } else {
          // 90° CCW: src(x,y) → dst(y, w-1-x)
          dx = sy;
          dy = w - 1 - sx;
        }
        const di = (dy * nw + dx) * 4;
        dst[di] = src[si];
        dst[di + 1] = src[si + 1];
        dst[di + 2] = src[si + 2];
        dst[di + 3] = src[si + 3];
      }
    }

    system.painting = { width: nw, height: nh, pixels: dst };

    // Rotate the nopaint overlay buffer with same transform.
    if (system.nopaint.buffer?.pixels) {
      const bs = system.nopaint.buffer.pixels;
      const bd = new Uint8ClampedArray(nw * nh * 4);
      for (let sy = 0; sy < h; sy++) {
        for (let sx = 0; sx < w; sx++) {
          const si = (sy * w + sx) * 4;
          let dx, dy;
          if (slug === "right") { dx = h-1-sy; dy = sx; }
          else { dx = sy; dy = w-1-sx; }
          const di = (dy * nw + dx) * 4;
          bd[di] = bs[si]; bd[di+1] = bs[si+1];
          bd[di+2] = bs[si+2]; bd[di+3] = bs[si+3];
        }
      }
      system.nopaint.buffer = { width: nw, height: nh, pixels: bd };
    }

    // Move the painting to the center of the screen.
    system.nopaint.resetTransform({ system, screen });
    system.nopaint.storeTransform(store, system);

    // Persist the painting and lock the resolution.
    store["painting"] = {
      width: system.painting.width,
      height: system.painting.height,
      pixels: system.painting.pixels,
    };
    store.persist("painting", "local:db");

    // 🎨 Broadcast painting rotation to other tabs
    if (typeof $commonApi !== 'undefined' && $commonApi.broadcastPaintingUpdate) {
      $commonApi.broadcastPaintingUpdate("updated", {
        source: "rotate",
        direction: slug,
        angle: slug === "right" ? 90 : -90
      });
    }

    system.nopaint.addUndoPainting(system.painting, slug);
    store["painting:resolution-lock"] = true;
    store.persist("painting:resolution-lock", "local:db");

    flashColor = [0, 0, 255];
    makeFlash($);
    return true;
  } else if (slug === "resize" || slug === "res") {
    // Resize the active painting if one exists, or make one at this
    // size if it doesn't.
    const w = params[0],
      h = params[1] || w;

    let fullText = slug;
    if (params.length > 0) fullText += "~" + params.join("~");

    if (w === undefined) {
      flashColor = [255, 0, 0];
    } else {
      const result = nopaint_adjust(
        api,
        { w, h, scale: true },
        fullText,
      );
      flashColor = result ? "lime" : "red";
    }
    makeFlash($);
    return true;
  } else if (text.startsWith("dl") || text.startsWith("download")) {
    if (store["painting"]) {
      if (!canShare) {
        downloadPainting(
          api,
          abs(parseInt(text.split(" ")[1])) || defaultDownloadScale,
        );
      }
      // Show a green flash if we succesfully download the file.
      flashColor = [0, 255, 0];
    } else {
      flashColor = [255, 0, 0]; // Show a red flash otherwise.
    }
    makeFlash($);
    return true;
  } else if (slug === "gutter") {
    // Change the `TextInput` gutter to a minimum of 5 or a default of 16.
    input.gutter = max(5, parseInt(params[0])) || 16;
    store["gutter:lock"] = input.columns;
    // This will reflow on resize.
    flashColor = [100, 0, 100, 100]; // Dark Magenta
    makeFlash($);
    return true;
  } else if (slug === "login") {
    net.login();
    flashColor = [255, 255, 0, 100]; // Yellow
    makeFlash($);
    // if (net.iframe) jump("login-wait");
    return true;
  } else if (slug === "hi") {
    net.login();
    flashColor = [255, 255, 0, 100]; // Yellow
    makeFlash($);
    // if (net.iframe) jump("login-wait");
    return true;
  } else if (slug === "signup" || slug === "imnew") {
    net.signup();
    flashColor = [255, 255, 0, 100]; // Yellow
    makeFlash($);
    return true;
  } else if (text === "logout" || text === "bye") {
    net.logout();
    flashColor = [255, 255, 0, 100]; // Yellow
    makeFlash($);
    return true;
  } else if (text === "no" || text === "yes") {
    const changed = system.nopaint.no({ system, store, needsPaint }, text === "yes");
    flashColor = changed ? [0, 0, 255, 100] : [255, 0, 0, 100];
    makeFlash($);
    return true;
  } else if (text === "nopan") {
    system.nopaint.resetTransform(api);
    system.nopaint.storeTransform(store, system); // Store the translation after completion.
    flashColor = [0, 0, 255];
    makeFlash($);
    return true;
  } else if (slug === "new") {
    // Combines "no!" and "painting:start" in a graphics context;
    // Or jumps to the creation of a new piece of code given a textual parameter.

    // ❓ How could this UX be improved for a better in-editor experience? 24.02.23.19.12

    if (
      ["piece", "bot", "brush", "fps", "space", "stamp"].includes(params[0])
    ) {
      try {
        const response = await fetch(
          `https://raw.githubusercontent.com/digitpain/aesthetic.computer-code/main/${params[0]}.mjs`,
        );
        let body = await response.text();

        const lines = body.split("\n"); // Split the body into lines.
        if (
          params[1] &&
          lines.length >= 2 && // Check if the first two lines are comments...
          lines[0].startsWith("//") &&
          lines[1].startsWith("//")
        ) {
          lines[0] = `// ${capitalize(params[1]) || ""}, ${num.timestamp()}`;
          const desc = params.slice(2).join(" ");
          if (desc) lines[1] = `// ${desc}`;
          body = lines.join("\n");
        }

        const name = params[1] || params[0];
        if (!net.iframe) {
          download(`${name}.mjs`, body);
        } else {
          send({
            type: "post-to-parent",
            content: {
              type: "openSource",
              title: `${name}.mjs`,
              source: body,
            },
          });
          flashColor = [0, 0, 255];
          makeFlash($);
          return true;
        }
      } catch (error) {
        console.error("Error fetching source:", error);
        flashColor = [255, 0, 0];
        makeFlash($);
        return true;
      }
    }

    const w = parseInt(params[0]),
      h = parseInt(params[1]) || w;

    let size;
    if (!isNaN(w) && !isNaN(h)) {
      size = { w, h };
    } else {
      // If no params or invalid params, use full screen dimensions
      size = { w: screen.width, h: screen.height };
    }

    // Clear storage and reset state (without creating a painting yet)
    await store.delete("painting", "local:db");
    await store.delete("painting:piece", "local:db");
    await store.delete("painting:resolution-lock", "local:db");
    await store.delete("painting:transform", "local:db");
    await store.delete("painting:record", "local:db");
    await store.delete("nopaint:origin", "local:db");

    // Also clear from memory to ensure nopaint_adjust doesn't see stale values
    delete store["painting"];
    delete store["painting:piece"];
    delete store["painting:resolution-lock"];
    delete store["painting:transform"];
    delete store["painting:record"];
    delete store["nopaint:origin"];

    system.nopaint.undo.paintings.length = 0; // Reset undo stack.
    system.painting = null;
    system.nopaint.piece = null;
    system.nopaint.buffer = null;
    system.nopaint.resetTransform({ system, screen }); // Reset transform.

    if (system.nopaint.recording) {
      system.nopaint.recording = false;
      system.nopaint.record.length = 0;
    }

    let fullText = slug;
    if (params.length > 0) fullText += "~" + params.join("~");

    // Now create the new painting at the specified size
    nopaint_adjust(api, size, fullText);

    // A brush overlay is separate from the stored painting. Recreate it too,
    // otherwise unfinished pixels from the previous painting remain visible.
    system.nopaint.buffer = painting(size.w, size.h, (p) =>
      p.wipe(255, 255, 255, 0)
    );
    // Lift already clears the brush. Starting over must also work after a stroke.
    system.nopaint.brush = null;
    system.nopaint.gestureRecord.length = 0;

    system.nopaint.startRecord(fullText); // Start recording paintings.

    if (firstBrush) {
      const brush = firstBrush;
      firstBrush = undefined;
      jump(brush);
      return { left: true };
    }

    needsPaint();

    flashColor = [200, 0, 200];
    makeFlash($);
    return true;
  } else if (text === "painting:reset" || text === "no!") {
    const deleted = await system.nopaint.noBang(api); //{
    //   system,
    //   store,
    //   screen,
    //   needsPaint,
    //   painting,
    // });

    system.nopaint.startRecord("new"); // Start recording paintings.

    if (deleted) {
      flashColor = [0, 0, 255]; // Blue for succesful deletion.
    } else {
      flashColor = [255, 0, 0]; // Red if delete failed.
    }

    makeFlash($);
    needsPaint();
    return true;
  } else if (text === "3dline:reset") {
    const deleted = await store.delete("3dline:drawing", "local:db");

    if (deleted) {
      flashColor = [0, 0, 255]; // Blue for succesful deletion.
    } else {
      flashColor = [255, 0, 0]; // Red if delete failed.
    }

    makeFlash($);
    needsPaint();
    return true;
  } else if (slug === "volume" || slug === "vol") {
    // 🔊 `volume 40`: how loud everything is, 0 to 100, kept across loads
    // (bios applyUserVolume). `volume mute` and `volume full` are 0 and 100.
    const said = (params[0] || "").toLowerCase();
    const level = said === "mute" || said === "off" ? 0
      : said === "full" || said === "max" || said === "on" ? 100
      : /^\d{1,3}%?$/.test(said) ? Math.min(100, parseInt(said)) : null;
    if (level === null) {
      flashColor = [255, 0, 0];
      notice("VOLUME 0-100", ["yellow", "red"]);
    } else {
      send({ type: "volume", content: level / 100 });
      flashColor = [0, 0, 255];
      notice(`VOLUME ${level}`, ["white", "blue"]);
    }
    makeFlash($);
    return true;
  } else if (text === "dark" || text === "light") {
    if (text === "light") {
      store.delete("dark-mode");
      darkMode(false);
      flashColor = [255, 255, 255];
    } else {
      flashColor = [0, 0, 0];
      darkMode(true);
    }
    makeFlash($);
    return true;
  } else if (text === "serious" || text === "neo" || text === "poe" || text === "theme:default" || text === "theme:serious" || text === "theme:neo" || text === "theme:poe") {
    const newTheme = text === "theme:default" ? "default" :
                     text === "theme:serious" || text === "serious" ? (theme === "serious" ? "default" : "serious") :
                     text === "theme:neo" || text === "neo" ? (theme === "neo" ? "default" : "neo") :
                     text === "theme:poe" || text === "poe" ? (theme === "poe" ? "default" : "poe") : "default";
    setTheme(newTheme, $);
    flashColor = theme === "serious" ? [0, 0, 0] :
                 theme === "neo" ? ($.dark ? [0, 255, 0] : [0, 80, 0]) :
                 theme === "poe" ? ($.dark ? [11, 11, 14] : [244, 240, 232]) :
                 scheme.dark.block;
    makeFlash($);
    needsPaint();
    return true;
  } else if (text === "flair" || text === "theme:flair") {
    // ✨ Toggle decorative attract-screen extras; persist across reloads.
    flairEnabled = !flairEnabled;
    if ($.store) {
      $.store["prompt:flair"] = flairEnabled ? "on" : "off";
      $.store.persist?.("prompt:flair");
    }
    flashColor = flairEnabled ? [0, 255, 0] : [255, 0, 0];
    makeFlash($);
    needsPaint();
    return true;
  } else if (text === "guide" || text === "guide drone" || text === "guide donkey") {
    // 🫏 Swap the curtain's guide (or name one); persist across reloads.
    const want = text.split(" ")[1] || (guideKind === "drone" ? "donkey" : "drone");
    guide().rest($);
    guideKind = want;
    if ($.store) {
      $.store["prompt:guide"] = guideKind;
      $.store.persist?.("prompt:guide");
    }
    flashColor = guideKind === "drone" ? [120, 220, 255] : [178, 156, 187];
    makeFlash($);
    needsPaint();
    return true;
  } else if (text === "theme") {
    load(parse("theme"));
    return true;
  } else if (text === "lang") {
    load(parse("lang"));
    return true;
  } else if (text.startsWith("2022")) {
    load(parse("wand~" + text)); // Execute the current command.
    return true;
  } else if (text === "connect") {
    let identity;
    input.text = "";
    try {
      identity = await connect(); // Web3 connect.
      store["identity"] = identity; // Store the identity.
      store.persist("identity"); // ... and persist it!
      makeFlash($, false);
      flashColor = [0, 255, 0];
    } catch (e) {
      makeFlash($, false);
      flashColor = [255, 0, 0];
    }
    return true;
  } else if (text === "bgm stop") {
    bgm.stop();
    makeFlash($, false);
    flashColor = [255, 0, 0];
    return true;
  } else if (text.toLowerCase() === "sotce-net") {
    let url = debug
      ? "https://" + location.host + "/sotce-net"
      : "https://sotce.net";
    if (net.iframe) url += "?session-sotce=retrieve";
    jump(url);
    flashColor = "pink";
    makeFlash($);
    return true;
  } else if (
    slug === "device-key" ||
    slug === "devicekey" ||
    slug === "device-code" ||
    slug === "devicecode"
  ) {
    // 🔗 Aliases for the `link` piece — keep the code on screen.
    jump("link");
    makeFlash($);
    return true;
  } else if (slugWithoutColon === "claude" && params[0]?.startsWith("sk-ant-")) {
    // 🤖 Store Claude API token for device OS builds.
    const res = await net.userRequest("POST", "/.netlify/functions/claude-token", {
      token: params[0],
    });
    if (res?.saved?.length) {
      flashColor = [0, 255, 0];
      notice("CLAUDE TOKEN SAVED");
    } else {
      flashColor = [255, 0, 0];
      notice(res?.message || "FAILED", ["yellow", "red"]);
    }
    makeFlash($);
    return true;
  } else if (slugWithoutColon === "git" && params[0]?.startsWith("ghp_")) {
    // 🐙 Store GitHub PAT for device OS builds.
    const res = await net.userRequest("POST", "/.netlify/functions/claude-token", {
      githubPat: params[0],
    });
    if (res?.saved?.length) {
      flashColor = [0, 255, 0];
      notice("GITHUB TOKEN SAVED");
    } else {
      flashColor = [255, 0, 0];
      notice(res?.message || "FAILED", ["yellow", "red"]);
    }
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "github" || text === "gh") {
    const repoUrl = "https://tangled.org/aesthetic.computer/core";
    if (!openExternalFromIframe(repoUrl)) jump(repoUrl);
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "score") {
    const scoreUrl = "https://tangled.org/aesthetic.computer/core/tree/main/SCORE.md";
    if (!openExternalFromIframe(scoreUrl)) jump(scoreUrl);
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "agc") {
    const agcUrl = "https://acg.media.mit.edu/";
    if (!openExternalFromIframe(agcUrl)) jump(agcUrl);
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "gmail") {
    jump("https://gmail.com");
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "ucla-syllabus") {
    jump(
      "out:https://docs.google.com/document/d/1foiOLdvJeTdPHQKMIWzKBoGcszGPJS5bRcY-Rg3ou6A/edit?usp=sharing",
    );
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "app" || text === "ios") {
    jump("https://apps.apple.com/app/aesthetic-computer/id6450940883");
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "pp") {
    const prefix = !net.iframe ? "out:" : "";
    jump(prefix + "/privacy-policy");
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "direct") {
    const prefix = !net.iframe ? "out:" : "";
    jump(
      debug
        ? prefix + "/aesthetic-direct"
        : prefix + "https://aesthetic.direct",
    );
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "kidlisp") {
    // Store labelBack source so kidlisp.com can offer back navigation
    if (typeof window !== "undefined" && window.safeSessionStorageSet) {
      window.safeSessionStorageSet("aesthetic-labelBack-source", "prompt");
    }
    jump(debug ? "/kidlisp.com" : "https://kidlisp.com");
    makeFlash($);
    return true;
  } else if (text.toLowerCase() === "support") {
    jump("https://aesthetic.computer/support");
    makeFlash($);
    return true;
  } else if (text === "browserstack" || text === "bs") {
    jump("https://live.browserstack.com");
    makeFlash($);
    return true;
  } else if (text === "gpt" || text === "chatgpt") {
    jump("https://chat.openai.com");
    makeFlash($);
    return true;
  } else if (text === "help") {
    // Ask @jeffrey for help in the human chat.
    makeFlash($);
    jump("chat");
    return true;
  } else if (text === "shillball" || text === "sb") {
    // Shortcuts for Yeche's Shillball game.
    jump("https://galerie-yechelange.baby/ball");
    makeFlash($);
    return true;
  } else if (text === "ssl") {
    jump("/aesthetic.crt"); // Download the local CRT file.
    // TODO: Is there a way to detect this? 24.07.27.02.48
    makeFlash($);
    return true;
  } else if (text === "prod") {
    jump("https://aesthetic.computer"); // Visit the live site.
    makeFlash($);
    return true;
  } else if (text === "local" || text.startsWith("local")) {
    const param = text.replace("local", "").trim().replaceAll(" ", "~");
    const slug = param.length > 0 ? `/${param}` : "";
    jump("https://local.aesthetic.computer" + slug); // Go to the ngrok dev server, passing any params as a piece.
    // jump("https://localhost:8888" + slug); // Go to the local dev server, passing any params as a piece.
    makeFlash($);
    return true;
  } else if (text.split(" ")[0] === "of") {
    // Ordfish shortcuts.
    jump(`ordfish~${text.split(" ").slice(1).join("~")}`);
    return true;
  } else if (ordfish[text] || text.split(" ") === "of") {
    jump(`ordfish~${text}`);
    return true;
  } else if (whistlegraphFromInput(text)) {
    // Every work is explicit as `wg <code>`; non-conflicting codes are also
    // bare commands. The feed's `bare` flag protects AC pieces like `line` and
    // `mood`. This must sit above the bare KidLisp-code fallback.
    jump(whistlegraphFromInput(text).url);
    return true;
  } else if (text.startsWith("hiccup")) {
    // Disconnect from socket server, chat, and udp in 5 seconds...
    net.hiccup();
    return true;
  } else if (/^#~[a-f0-9]{12}$/i.test(text.trim())) {
    jump(`https://aesthetic.computer/watch/?code=${text.trim().slice(2).toLowerCase()}`);
    return true;
  } else if (text.startsWith("#")) {
    // Handle painting short codes like #k3d, #WDv
    const code = text.slice(1).trim();
    if (code.length > 0) {
      console.log(`🎨 Looking up painting by code: #${code}`);

      if (progressTrick) progressTrick = null;
      const promptInput = system?.prompt?.input;
      let spinnerActive = true;
      const spinnerStart = Date.now();

      const enforceSpinnerDelay = (fn, minimum = 160) => {
        const elapsed = Date.now() - spinnerStart;
        const wait = Math.max(0, minimum - elapsed);
        if (wait > 0) {
          setTimeout(fn, wait);
        } else {
          fn();
        }
      };

      if (promptInput) {
        promptInput.lock = true;
        needsPaint();
        setTimeout(() => {
          if (spinnerActive && promptInput && !promptInput.lock) {
            promptInput.lock = true;
            needsPaint();
          }
        }, 0);
      }

      const clearLookupSpinner = (delay = 0) => {
        progressTrick = null;
        progressBar = -1;
        if (promptInput) {
          const unlock = () => {
            spinnerActive = false;
            promptInput.lock = false;
            needsPaint();
          };
          if (delay > 0) {
            setTimeout(unlock, delay);
          } else {
            unlock();
          }
        }
      };

      const cacheKey = `painting-code:${code}`;
      const setLocationHash = (displayCode) => {
        if (typeof window === "undefined") return;
        const normalizedHash = displayCode.startsWith("#")
          ? displayCode
          : `#${displayCode}`;
        try {
          if (window.location.hash !== normalizedHash) {
            window.location.hash = normalizedHash;
          }
          window.acSTARTING_HASH = normalizedHash.slice(1);
        } catch (err) {
          console.warn("⚠️ Unable to update window hash for painting code", normalizedHash, err);
        }
      };

      const routeToPainting = (metadata) => {
        if (!metadata || !metadata.slug || !metadata.handle) {
          console.error(`❌ Incomplete metadata for painting code: #${code}`, metadata);
          notice(`Painting #${code} not found`, ["red"]);
          clearLookupSpinner();
          return;
        }

        const canonicalCode = (metadata.code || code || "").replace(/^#/, "");
        const normalizedHandle = (metadata.handle || "").replace(/^@+/, "");
        const record = {
          slug: metadata.slug,
          handle: normalizedHandle,
          code: canonicalCode,
        };

        // Cache under both the canonical code and the raw code that was requested
        store[cacheKey] = record;
        store[`painting-code:${canonicalCode}`] = record;
        if (normalizedHandle) {
          store[`painting-slug:${normalizedHandle}/${metadata.slug}`] = canonicalCode;
        }
        if (metadata.handle && metadata.handle !== normalizedHandle) {
          store[`painting-slug:${metadata.handle}/${metadata.slug}`] = canonicalCode;
        }

        enforceSpinnerDelay(() => {
          clearLookupSpinner();
          setLocationHash(canonicalCode);
          jump(`painting#${canonicalCode}`);
        });
      };

      const cached = store[cacheKey];

      if (cached) {
        console.log(`✅ Found cached painting: ${cached.handle}/painting/${cached.slug}`);
        routeToPainting(cached);
        return true;
      }

      fetch(`/api/painting-code?code=${code}`)
        .then((response) => {
          if (!response.ok) {
            throw new Error(`HTTP ${response.status}`);
          }
          return response.json();
        })
        .then((data) => {
          if (data?.slug && data?.handle) {
            console.log(`✅ Found painting: ${data.handle}/painting/${data.slug}`);
            routeToPainting({ ...data, code: data.code || code });
          } else {
            console.error(`❌ Painting not found for code: #${code}`);
            notice(`Painting #${code} not found`, ["red"]);
            clearLookupSpinner(0);
          }
        })
        .catch((err) => {
          console.error(`❌ Error looking up painting code #${code}:`, err);
          notice(`Error loading #${code}`, ["red"]);
          clearLookupSpinner(0);
        });

      return true;
    }
  } else if (/^ac[0-9]{2}[a-z]{5}$/.test(slug)) {
    // Handle permahandle codes like ac25namuc → @jeffrey's profile
    console.log(`🔑 Looking up permahandle: ${slug}`);

    const promptInput = system?.prompt?.input;
    if (promptInput) promptInput.lock = true;

    fetch(`/api/permahandle/${slug}`)
      .then((response) => {
        if (!response.ok) throw new Error(`HTTP ${response.status}`);
        return response.json();
      })
      .then((data) => {
        if (data?.handle) {
          console.log(`✅ Found user: ${slug} → @${data.handle}`);
          if (promptInput) promptInput.lock = false;
          jump(`@${data.handle}`);
        } else {
          throw new Error("No handle found");
        }
      })
      .catch((err) => {
        console.error(`❌ Permahandle not found: ${slug}`, err);
        notice(`Unknown code: ${slug}`, ["red"]);
        if (promptInput) promptInput.lock = false;
        needsPaint();
      });

    return true;
  } else {
    // console.log("🟢 Attempting a load!");    // 🟠 Local and remote pieces...

    // Theory: Is `load` actually similar to eval?
    //         (Whereas this is eval/apply at the program level.)
    let body, loaded;
    const trimmed = text.trim();
    // 🍏 Detect if we are in kidlisp mode and pass that flag through to 'load'
    const isKidlisp =
      trimmed.startsWith("(") ||
      trimmed.startsWith(";") ||
      isKidlispSource(trimmed);
    if (isKidlisp) {
      const saved = await savePromptKidlisp($, trimmed);
      body = saved.code ? parse(`$${saved.code}`) : { name: trimmed, source: trimmed };
      loaded = saved.code ? await load(body) : await load(body, false, false, true, undefined, true); // Force inline KidLisp
      //                                        ^^^^ devReload  ^^^^^ forceKidlisp
    } else {
      body = parse(trimmed);
      loaded = await load(body); // Execute the current command.

      // Bare code fallback: let `duv` resolve to `$duv` when no disk named `duv` exists.
      if (!loaded && BARE_KIDLISP_CODE.test(trimmed) && !trimmed.startsWith("$")) {
        loaded = await load(parse(`$${trimmed}`));
      }
    }

    // console.log("Loaded:", loaded);

    if (!loaded) {
      // No piece/command matched — fall through with a falsy return so the
      // prompt:character system invokes the LLM (`before` program) for a
      // helpful "did you mean…?" reply instead of a canned static message.
      leaving(false);
    } else {
      loaded = { left: true };
    }
    return loaded;
  }
}

// 📦 Media Preview Box - renders kidlisp/painting/tape previews with consistent sizing
class MediaPreviewBox {
  constructor() {
    this.width = 150;  // Fixed width for all media types
    this.height = 120; // Fixed height for all media types
    this.padding = 4;
  }

  // Get box dimensions for tooltip sizing
  getBoxDimensions() {
    return {
      width: this.width + this.padding * 2,
      height: this.height + this.padding * 2
    };
  }

  // Render a media item in the preview box with proper clipping
  render($, item, x, y, fadeIn) {
    const contentX = x + this.padding;
    const contentY = y + this.padding;

    // Set up clipping mask for the content area
    $.mask({ x: contentX, y: contentY, width: this.width, height: this.height });

    if (item.type === 'kidlisp' && item.source) {
      this.renderKidlisp($, item, contentX, contentY, fadeIn);
    } else if (item.type === 'painting' && item.image) {
      this.renderPainting($, item, contentX, contentY, fadeIn);
    } else if (item.type === 'tape' && item.frames && item.frames.length > 0) {
      this.renderTape($, item, contentX, contentY, fadeIn);
    } else if (item.type === 'tape' && item.isLoading) {
      this.renderTapeLoading($, item, contentX, contentY, fadeIn);
    }

    // Remove clipping mask
    $.unmask();
  }

  renderKidlisp($, item, x, y, fadeIn) {
    const charWidth = 4;
    const lineHeight = 10;
    const lines = item.source.split('\n').slice(0, Math.floor(this.height / lineHeight));

    const textAlpha = Math.floor(255 * fadeIn);

    lines.forEach((line, i) => {
      const lineY = y + i * lineHeight;
      // Simple monochrome rendering for now - could add syntax highlighting
      $.ink(100, 255, 150, textAlpha).write(
        line.substring(0, Math.floor(this.width / charWidth)),
        { x, y: lineY },
        undefined,
        undefined,
        false,
        "MatrixChunky8"
      );
    });
  }

  renderPainting($, item, x, y, fadeIn) {
    const img = item.image;

    // Ken Burns effect: pan a crop window that fills the preview box
    const nowTime = performance.now();
    const burnSeed = item.kenBurnsSeed ?? Math.random();
    item.kenBurnsSeed = burnSeed;
    const KEN_BURNS_CYCLE_MS = 8000;
    const burnProgress = ((nowTime / KEN_BURNS_CYCLE_MS) + burnSeed) % 1;

    // Calculate how much to scale the image to cover the box (cover, not contain)
    const scaleX = this.width / img.width;
    const scaleY = this.height / img.height;
    const scale = Math.max(scaleX, scaleY); // Cover - may crop

    // Scaled dimensions
    const scaledW = img.width * scale;
    const scaledH = img.height * scale;

    // Maximum pan range in scaled space
    const maxPanX = Math.max(0, scaledW - this.width);
    const maxPanY = Math.max(0, scaledH - this.height);

    // Ken Burns pan position (0-1)
    const panX = (Math.cos((burnProgress + 0.25) * Math.PI * 2) + 1) / 2;
    const panY = (Math.sin((burnProgress + 0.65) * Math.PI * 2) + 1) / 2;

    // Offset in scaled space
    const offsetX = maxPanX * panX;
    const offsetY = maxPanY * panY;

    // Draw scaled image at negative offset to create crop effect
    const drawX = x - offsetX;
    const drawY = y - offsetY;

    const imageAlpha = Math.floor(255 * fadeIn);
    $.ink(255, 255, 255, imageAlpha);
    $.paste(img, drawX, drawY, {
      width: Math.ceil(scaledW),
      height: Math.ceil(scaledH)
    });

    $.needsPaint(); // Keep animating
  }

  renderTape($, item, x, y, fadeIn) {
    // Cycle through frames at ~12 fps
    const nowTime = performance.now();
    const frameIndex = Math.floor((nowTime / 83)) % item.frames.length;
    const frame = item.frames[frameIndex];

    if (frame) {
      // Ken Burns effect
      const burnSeed = item.kenBurnsSeed ?? Math.random();
      item.kenBurnsSeed = burnSeed;
      const KEN_BURNS_CYCLE_MS = 8000;
      const burnProgress = ((nowTime / KEN_BURNS_CYCLE_MS) + burnSeed) % 1;

      // Calculate how much to scale the frame to cover the box
      const scaleX = this.width / frame.width;
      const scaleY = this.height / frame.height;
      const scale = Math.max(scaleX, scaleY); // Cover - may crop

      // Scaled dimensions
      const scaledW = frame.width * scale;
      const scaledH = frame.height * scale;

      // Maximum pan range in scaled space
      const maxPanX = Math.max(0, scaledW - this.width);
      const maxPanY = Math.max(0, scaledH - this.height);

      // Ken Burns pan position (0-1)
      const panX = (Math.cos((burnProgress + 0.25) * Math.PI * 2) + 1) / 2;
      const panY = (Math.sin((burnProgress + 0.65) * Math.PI * 2) + 1) / 2;

      // Offset in scaled space
      const offsetX = maxPanX * panX;
      const offsetY = maxPanY * panY;

      // Draw scaled frame at negative offset to create crop effect
      const drawX = x - offsetX;
      const drawY = y - offsetY;

      $.paste(frame, drawX, drawY, {
        width: Math.ceil(scaledW),
        height: Math.ceil(scaledH)
      });
    }

    $.needsPaint(); // Keep animating
  }

  renderTapeLoading($, item, x, y, fadeIn) {
    const animPhase = (performance.now() / 100) % (Math.PI * 2);
    const loadingAlpha = Math.floor(255 * fadeIn);

    // Draw cassette body outline
    $.ink(80, 80, 80, loadingAlpha).box(x, y, this.width, this.height, "outline");

    // Draw two reels
    const reelRadius = 15;
    const reelY = y + this.height / 2;
    const reel1X = x + this.width * 0.3;
    const reel2X = x + this.width * 0.7;

    // Left reel
    $.ink(150, 100, 150, loadingAlpha).circle(reel1X, reelY, reelRadius, false);
    const spoke1Angle = animPhase;
    const spokeLength = reelRadius - 3;
    for (let i = 0; i < 6; i++) {
      const angle = spoke1Angle + (i * Math.PI / 3);
      const endX = reel1X + Math.cos(angle) * spokeLength;
      const endY = reelY + Math.sin(angle) * spokeLength;
      $.ink(150, 100, 150, loadingAlpha).line(reel1X, reelY, endX, endY);
    }

    // Right reel
    $.ink(150, 100, 150, loadingAlpha).circle(reel2X, reelY, reelRadius, false);
    const spoke2Angle = -animPhase;
    for (let i = 0; i < 6; i++) {
      const angle = spoke2Angle + (i * Math.PI / 3);
      const endX = reel2X + Math.cos(angle) * spokeLength;
      const endY = reelY + Math.sin(angle) * spokeLength;
      $.ink(150, 100, 150, loadingAlpha).line(reel2X, reelY, endX, endY);
    }

    // Tape connecting reels
    const tapeY1 = reelY - reelRadius;
    const tapeY2 = reelY + reelRadius;
    $.ink(100, 70, 50, loadingAlpha).line(reel1X, tapeY1, reel2X, tapeY1);
    $.ink(100, 70, 50, loadingAlpha).line(reel1X, tapeY2, reel2X, tapeY2);

    $.needsPaint(); // Keep animating
  }

  // Render tape progress bar and time (outside the box)
  renderTapeMetrics($, item, x, y, boxWidth, fadeIn) {
    if (!item.frames || item.frames.length === 0) return;

    const nowTime = performance.now();
    const frameIndex = Math.floor((nowTime / 83)) % item.frames.length;

    // Progress bar (2px below box)
    const progressBarY = y + 2;
    const totalFrames = item.frames.length;
    const progress = frameIndex / totalFrames;
    const progressWidth = Math.floor(boxWidth * progress);

    $.ink(0, 0, 0, 255).line(x, progressBarY, x + boxWidth - 1, progressBarY);
    if (progressWidth > 0) {
      $.ink(255, 0, 0, 255).line(x, progressBarY, x + progressWidth - 1, progressBarY);
    }

    // Time display (2px below progress bar)
    const timeY = progressBarY + 4;
    const fps = 12;
    const currentSeconds = frameIndex / fps;
    const totalSeconds = totalFrames / fps;

    const formatTime = (seconds) => {
      const mins = Math.floor(seconds / 60);
      const secs = Math.floor(seconds % 60);
      return `${mins.toString().padStart(2, '0')}:${secs.toString().padStart(2, '0')}`;
    };

    const timeText = `${formatTime(currentSeconds)} / ${formatTime(totalSeconds)}`;
    const timeAlpha = Math.floor(180 * fadeIn);
    $.ink(100, 180, 120, timeAlpha).write(
      timeText,
      { x: x + this.padding, y: timeY },
      undefined,
      undefined,
      false,
      "MatrixChunky8"
    );
  }
}

// 🎨 Paint
function paint($) {
  const onIPhone = isIPhoneDisplay(globalThis.navigator?.userAgent, $.display?.width, $.display?.height);
  const safeTop = $.display?.safeTop || 0;
  const safeBottom = $.display?.safeBottom || 0;
  const prompt = $.system.prompt.input?.prompt;
  if (prompt) prompt.top = PROMPT_TEXT_ORIGIN.y + safeTop;
  const darkPaper = theme === "default" ? updatePromptWeather($) : $.dark;
  // Time-based animation counter (used by both MOTD and ghost hint)
  const now = performance.now();

  if (fpsTimestamps) {
    fpsTimestamps.push(now);
    while (fpsTimestamps[0] < now - 1000) fpsTimestamps.shift();
  }

  if (!lastMotdTime) lastMotdTime = now;
  const deltaTime = (now - lastMotdTime) / 1000; // Convert to seconds
  lastMotdTime = now;
  motdFrame += deltaTime * 60; // 60 units per second (equivalent to 60fps @ 1 per frame)

  if (motdCandidates.length > 1) {
    if (!lastMotdCycleTime) lastMotdCycleTime = now;
    if (now - lastMotdCycleTime >= MOTD_CYCLE_MS) {
      motdCandidateIndex = (motdCandidateIndex + 1) % motdCandidates.length;
      setMotdCandidate(motdCandidates[motdCandidateIndex]);
      $.net.motd = motd;
      lastMotdCycleTime = now;
    }
  }

  if (fetchingUser) fetchUserAPI = $.api;

  // Ensure pal is always defined with a fallback
  const langButtons = currentLang().buttons;
  if (theme === "serious") {
    pal = darkPaper ? scheme.serious.dark : scheme.serious.light;
    if ($.system.prompt?.input) {
      $.system.prompt.input.scheme = { dark: scheme.serious.dark, light: scheme.serious.light, buttons: langButtons };
    }
  } else if (theme === "neo") {
    pal = darkPaper ? scheme.neo.dark : scheme.neo.light;
    if ($.system.prompt?.input) {
      $.system.prompt.input.scheme = { dark: scheme.neo.dark, light: scheme.neo.light, buttons: langButtons };
    }
  } else if (theme === "poe") {
    pal = darkPaper ? scheme.poe.dark : scheme.poe.light;
    if ($.system.prompt?.input) {
      $.system.prompt.input.scheme = { dark: scheme.poe.dark, light: scheme.poe.light, buttons: langButtons };
    }
  } else {
    pal = darkPaper ? scheme.dark : scheme.light;
    if ($.system.prompt?.input) {
      $.system.prompt.input.scheme = { ...scheme, dark: pal, light: pal, buttons: langButtons };
    }
  }

  // 🪶 Toggle the TextInput's presentational poe rendering with the theme.
  if ($.system.prompt?.input) $.system.prompt.input.poe = theme === "poe";

  // Sync Enter button label with current language.
  if ($.system.prompt?.input?.enter) {
    $.system.prompt.input.enter.txt = langButtons.enter;
  }

  // 🎯 The curtain is clear: the rax world (bios's underlay, lib/rax-sheet.mjs)
  // shows through, with the buttons and the wordmark over it. The prompt's
  // text input paints the palette background over its whole frame after
  // this, so the palette goes clear with the curtain. In dark mode the glaze
  // carries the canvas's alpha, so the world shows through it too.
  if (theme === "default" && raxDarkSent !== !!darkPaper) {
    raxDarkSent = !!darkPaper;
    $.glaze?.({ on: promptGlazeEnabled, day: !darkPaper, type: promptGlazeType });
    $.send({ type: "rax:sheet", content: { action: "theme", value: raxDarkSent } });
  }
  const curtainClear = !making && theme === "default" && !$.system.prompt.input.canType &&
    !$.system.prompt.input.text &&
    ((!login?.btn.disabled && !profile) || (!login && !profile?.btn.disabled));

  // On the bare curtain the bottom corners belong to the handle and the
  // world's crosshair: no Paste or Enter there, on phones too (2026-11-03).
  // Typing brings them back (the input re-enables them on activation).
  if (theme === "default" && !$.system.prompt.input.canType) {
    const inp = $.system.prompt.input;
    if (inp.enter?.btn) inp.enter.btn.disabled = true;
    if (inp.paste?.btn) inp.paste.btn.disabled = true;
  }

  // 🅰️ Paint below the prompt || scheme.
  if (!making && makingVeil) {
    if (makingVeil.alpha === undefined) makingVeil.pal.background.length = 3;
    else makingVeil.pal.background[3] = makingVeil.alpha;
    makingVeil = null;
  }
  if (making) {
    // 🪄 A word being drawn: the lines that have arrived are run full screen
    // under a thin veil of the page, so the picture puts itself together
    // shape by shape beneath the code that draws it.
    if (!makingVeil) makingVeil = { pal, alpha: pal.background[3] };
    pal.background[3] = 88;
    $.wipe(pal.background[0], pal.background[1], pal.background[2]);
    try {
      // A piece's paint calls are queued and run later, and a program
      // embedded among them pastes itself after everything else, over the
      // code. So it is run now, into a picture of its own, and that picture
      // is laid on the page's layer where the code is then written over it.
      const source = makingPreview(making.body);
      const pw = $.screen.width, ph = $.screen.height;
      const picture = source ? $.painting(pw, ph, (p) => { p.kidlisp(0, 0, pw, ph, source); }) : null;
      if (picture) $.paste(picture, 0, 0);
    } catch {}
    $.needsPaint();
  } else if (curtainClear) {
    // A veil of the curtain's own colour: the world reads through it, faded.
    scheme.dark.background[3] = scheme.light.background[3] = 0;
    $.wipe(pal.background[0], pal.background[1], pal.background[2], 44);
    paintPromptSnow($, true); // Pale flakes: the world behind is deep blue.
  } else if ($.store["painting"]) {
    scheme.dark.background[3] = 176; // Half semi-opaque palette background.
    scheme.light.background[3] = 190;
    scheme.serious.dark.background[3] = 176;
    scheme.serious.light.background[3] = 190;
    scheme.neo.dark.background[3] = 176;
    scheme.neo.light.background[3] = 190;
    scheme.poe.dark.background[3] = 176;
    scheme.poe.light.background[3] = 190;
    // A painting that fills the screen arrives already veiled, as one bitmap
    // copied in; otherwise the frame is built as before and the input veils it.
    if (!paintVeiledBackdrop($, pal)) {
      $.wipe(pal.background);
      $.system.nopaint.present($); // Render the painting.
    } else paintPromptSnow($, darkPaper);
    // Override pal if available from nopaint
    if ($.system.prompt.input.pal) {
      pal = $.system.prompt.input.pal;
    }
  } else if (theme === "default" && promptSky) {
    paintPromptSky($);
    if (!(promptSky.weather.snow > 0)) paintPromptSnow($, darkPaper); // Real snow is enough.
  } else {
    scheme.dark.background[3] = scheme.light.background[3] = 255;
    $.wipe(pal.background);
  }

  $.layer(1); // 🅱️ And above it...

  const { screen, ink, history, net, help } = $;
  $.system.prompt.input.enterBottom = theme === "default" && !making && $.system.prompt.input.canType
    ? 4 + ($.display?.raxCornerSize ?? Math.min(32, Math.floor(screen.width * .3), Math.floor(screen.height * .36))) : 6 + safeBottom;
  const curtain = curtainClear ? createPack(screen.width, screen.height) : null;
  if (safeTop) curtain?.claim("status-bar", { x: 0, y: 0, w: screen.width, h: safeTop });
  if (safeBottom) curtain?.claim("home-indicator", { x: 0, y: screen.height - safeBottom, w: screen.width, h: safeBottom });
  let releaseSlot;
  const updating = !!(versionInfo?.deploying || $.system.update.ready);
  const debugChart = $.hud?.frameChartBounds?.();
  curtain?.claim("performance", debugChart, "how fast this window draws");

  const editingMargins = theme === "default" && !making && $.system.prompt.input.canType;
  const showLoginCurtain = !editingMargins && theme === "default" && ((!login?.btn.disabled && !profile) || (!login && !profile?.btn.disabled));

  if ($.system.prompt.input.canType) {
    const currentInputText = $.system.prompt.input.text;

    // 💡 Update tooltip state for current text
    // Get cursor position as text index using prompt.textPos()
    const prompt = $.system.prompt.input.prompt;
    const cursorCharPos = prompt?.textPos?.() ?? currentInputText.length;
    updateTooltipState(currentInputText, cursorCharPos);

    // 🔍 Update @handle autocomplete
    if (handleAutocomplete) {
      if (lastDraft !== currentInputText) {
        lastDraft = currentInputText;
        dismissedDraft = undefined;
        if (singleLineEditor) handleAutocomplete.hide();
      }
      if (aeselLine(currentInputText)) handleAutocomplete.hide();
      else if (dismissedDraft !== currentInputText)
        handleAutocomplete.update(currentInputText, cursorCharPos);
    }

    // 🤖 Check if we're in kidlisp mode (for syntax highlighting)
    const inKidlispMode = isPromptInKidlispMode(currentInputText);

    // 🟢 Check if this is ACTUAL KidLisp code (for cursor color, not just nopaint)
    const isActualKidLispCode = isActualKidLisp(currentInputText);

    // Store kidlisp mode state for other parts of the prompt to use
    $.system.prompt.kidlispMode = inKidlispMode;
    $.system.prompt.actualKidlisp = isActualKidLispCode;

    // 🔊 Play sound when entering or leaving KidLisp mode
    if (isActualKidLispCode !== previousKidlispMode) {
      if (isActualKidLispCode) {
        // Entering KidLisp mode - ascending synth sound
        $.sound.synth({
          ui: true,
          type: "sine",
          tone: 440, // A4
          duration: 0.08,
          volume: 0.15,
          attack: 0.02,
          decay: 0.03,
          release: 0.03,
        });
        // Add a second harmonic for richness
        setTimeout(() => {
          $.sound.synth({
            ui: true,
            type: "sine",
            tone: 660, // E5 (perfect fifth above)
            duration: 0.06,
            volume: 0.1,
            attack: 0.01,
            decay: 0.02,
            release: 0.03,
          });
        }, 40);
      } else {
        // Leaving KidLisp mode - descending synth sound
        $.sound.synth({
          ui: true,
          type: "sine",
          tone: 440, // A4
          duration: 0.08,
          volume: 0.15,
          attack: 0.02,
          decay: 0.03,
          release: 0.03,
        });
        // Add a lower harmonic for contrast
        setTimeout(() => {
          $.sound.synth({
            ui: true,
            type: "sine",
            tone: 293.66, // D4 (perfect fifth below)
            duration: 0.06,
            volume: 0.1,
            attack: 0.01,
            decay: 0.02,
            release: 0.03,
          });
        }, 40);
      }
      previousKidlispMode = isActualKidLispCode;
    }

    tooltipLineShown = false;
    // If activeCompletions is currently empty, but the input text itself
    // is a valid, non-hidden command, it's likely due to a Tab completion
    // that cleared the active suggestions. In this case, we want to treat
    // the current input text as the single active completion to show its description.
    if (
      activeCompletions.length === 0 &&
      currentInputText && // Ensure text is not empty
      autocompletions[currentInputText] &&
      !autocompletions[currentInputText].hidden
    ) {
      activeCompletions.push(currentInputText);
      // This modification allows the description rendering logic below to pick up
      // the tab-completed command. activeCompletions will be naturally reset
      // by other parts of the system (e.g., in halt() or by TextInput updates).
    }

    // Hide history and autocomplete when in KidLisp mode
    if (!inKidlispMode) {
      if (activeCompletions.length === 0) {
        // History
        let historyTexts =
          history.length === 0 ? [] : history.map((h) => h.replaceAll("~", " "));

        historyTexts.reverse().forEach((t, i) => {
          const ii = i + 1;
          ink(140, 90, 235, 80 / ii).write(t, {
            x: 6,
            y: safeTop + 6 + $.system.prompt.input.typeface.blockHeight * ii,
          });
        });
      }

      // 💡 Paint tooltip when we have a recognized command
      const hasSpace = currentInputText.includes(" ") || currentInputText.includes(":");
      const isExactMatch = activeCompletions.length === 1 && activeCompletions[0] === currentInputText.split(/[: ]/)[0];
      const showTooltip = tooltipState.visible && tooltipState.command && (activeCompletions.length === 0 || hasSpace || isExactMatch);

      // Autocompletions (hidden when tooltip is showing)
      if (LEGACY_COMPLETION_LIST && !showTooltip) {
        if (activeCompletions.length > 0) {
          activeCompletions.forEach((completion, i) => {
            $.system.prompt.input.text;
            const diff =
              completion.length -
              (completion.length - $.system.prompt.input.text.length);
            let text = completion;
            if (i === 0) {
              text = completion.replace(
                $.system.prompt.input.text,
                " ".repeat(diff),
              );
            }
            ink(darkPaper ? "white" : "red", 32).write(text, {
              x: 6,
              y: safeTop + 6 + i * $.system.prompt.input.typeface.blockHeight,
            });
          });
        }

        if (activeCompletions.length === 1) {
          ink(
            darkPaper ? "white" : "red",
            $.system.prompt.input.text !== activeCompletions[0] ? 64 : 255,
          ).write(
            autocompletions[activeCompletions[0]].desc,
            { center: "xy" },
            null,
            screen.width - 8,
          );
        }
      }

      if (showTooltip) {
        tooltipLineShown = !!paintTooltip($, currentInputText);
      }
    }

    // 📊 Character limit counter (per-character chaos with fast color cycling)
    const PROMPT_CHAR_LIMIT = 256;
    const charLen = currentInputText.length;
    const charCountText = `${charLen}/${PROMPT_CHAR_LIMIT}`;

    // Calculate fill percentage
    const fillPercent = charLen / PROMPT_CHAR_LIMIT; // 0 to 1+

    // Color zones with power-of-2 thresholds
    const grayColor = darkPaper ? [120, 120, 130] : [100, 100, 110];
    const yellowColor = [255, 200, 60];
    const orangeColor = [255, 140, 40];
    const redColor = [255, 50, 50];

    let meterColor;
    let blinkSpeed = 0;

    if (charLen < 64) {
      // 0-63: Simple gray, no cycling
      meterColor = grayColor;
    } else if (charLen < 128) {
      // 64-127: Gray → Yellow with gentle blinking
      const progress = (charLen - 64) / 64; // 0 to 1
      blinkSpeed = progress * 3;
      const blink = Math.sin($.store.t * blinkSpeed) * 0.5 + 0.5;
      const r = Math.floor(grayColor[0] + (yellowColor[0] - grayColor[0]) * progress * blink);
      const g = Math.floor(grayColor[1] + (yellowColor[1] - grayColor[1]) * progress * blink);
      const b = Math.floor(grayColor[2] + (yellowColor[2] - grayColor[2]) * progress * blink);
      meterColor = [r, g, b];
    } else if (charLen < 192) {
      // 128-191: Yellow → Orange with faster blinking
      const progress = (charLen - 128) / 64; // 0 to 1
      blinkSpeed = 3 + progress * 8;
      const blink = Math.sin($.store.t * blinkSpeed) * 0.5 + 0.5;
      const r = Math.floor(yellowColor[0] + (orangeColor[0] - yellowColor[0]) * progress * blink);
      const g = Math.floor(yellowColor[1] + (orangeColor[1] - yellowColor[1]) * progress * blink);
      const b = Math.floor(yellowColor[2] + (orangeColor[2] - yellowColor[2]) * progress * blink);
      meterColor = [r, g, b];
    } else {
      // 192-256+: Orange → Red with rapid blinking
      const progress = Math.min(1, (charLen - 192) / 64); // 0 to 1
      blinkSpeed = 11 + progress * 20;
      const blink = Math.sin($.store.t * blinkSpeed) * 0.5 + 0.5;
      const r = Math.floor(orangeColor[0] + (redColor[0] - orangeColor[0]) * progress * blink);
      const g = Math.floor(orangeColor[1] + (redColor[1] - orangeColor[1]) * progress * blink);
      const b = Math.floor(orangeColor[2] + (redColor[2] - orangeColor[2]) * progress * blink);
      meterColor = [r, g, b];
    }

    // Only show counter when we hit 32 characters
    if (charLen >= 32) {
      // Switch to larger font when approaching limit (at 70% = 179 chars)
      const useLargeFont = fillPercent > 0.7;
      const charFont = useLargeFont ? undefined : "MatrixChunky8"; // undefined = default 6x8 font
      const charWidth = useLargeFont ? 6 : 4;

      // Position in top right corner with small margin
      const charMargin = 6;
      const baseCharCountX = screen.width - (charCountText.length * charWidth) - charMargin;
      const baseCharCountY = 6 + safeTop;

      // Gentle per-character chaos (slower, subtler movement)
      const chaosThreshold = 0.5;
      const chaosAmount = Math.max(0, (fillPercent - chaosThreshold) * 3); // Reduced from 8 to 3

      // Draw each character individually with its own gentle chaos offset
      const shadowOffset = 1;
      const shadowColor = darkPaper ? [0, 0, 0, 180] : [255, 255, 255, 180];

      for (let i = 0; i < charCountText.length; i++) {
        const char = charCountText[i];
        const charX = baseCharCountX + (i * charWidth);
        const charY = baseCharCountY;

        // Each character gets gentle random jitter
        const jitterX = (Math.random() - 0.5) * chaosAmount;
        const jitterY = (Math.random() - 0.5) * chaosAmount;

        // Draw shadow
        ink(...shadowColor).write(char, {
          x: charX + shadowOffset + jitterX,
          y: charY + shadowOffset + jitterY
        }, undefined, undefined, false, charFont);

        // Draw character
        ink(...meterColor).write(char, {
          x: charX + jitterX,
          y: charY + jitterY
        }, undefined, undefined, false, charFont);
      }
    }

    // 📍 Cursor position indicator (below char count, shown at 32+ chars)
    if (charLen >= 32) {
      const sel = $.system.prompt.input.selection;
      const cursorText = sel
        ? `${sel[0]}-${sel[1]}`
        : `${cursorCharPos}`;
      const cpFont = "MatrixChunky8";
      const cpWidth = 4;
      const cpMargin = 6;
      const cpX = screen.width - (cursorText.length * cpWidth) - cpMargin;
      const cpY = safeTop + (fillPercent > 0.7 ? 16 : 14);
      const cpColor = darkPaper ? [80, 80, 90] : [140, 140, 150];
      const cpShadow = darkPaper ? [0, 0, 0, 120] : [255, 255, 255, 120];
      for (let i = 0; i < cursorText.length; i++) {
        const cx = cpX + (i * cpWidth);
        ink(...cpShadow).write(cursorText[i], { x: cx + 1, y: cpY + 1 }, undefined, undefined, false, cpFont);
        ink(...cpColor).write(cursorText[i], { x: cx, y: cpY }, undefined, undefined, false, cpFont);
      }
    }
  }

  if (progressBar >= 0 || progressBar === -2) {
    // Draw orange semi-transparent overlay
    ink(255, 180, 0, 120).box(0, 0, screen.width, screen.height, "inline");

    // Draw progress bar line at the top
    if (progressBar > 0 && progressBar <= 1) {
      // Normal progress bar (0-100%)
      const barWidth = Math.floor((screen.width - 2) * progressBar);
      ink(255, 180, 0).box(1, 1, barWidth, 1);
    } else if (progressBar === -2) {
      // Pulsing indeterminate progress (for backend processing)
      const pulse = (Math.sin(Date.now() / 200) + 1) / 2; // 0-1 sine wave
      const barWidth = Math.floor((screen.width - 2) * (0.3 + pulse * 0.4)); // 30-70% width
      const alpha = Math.floor(150 + pulse * 105); // 150-255 alpha
      ink(255, 180, 0, alpha).box(1, 1, barWidth, 1);
      $.system.nopaint.needsRender = true; // Keep animating
    }

    // Show progress text in center
    if (progressPhase) {
      const text = progressPhase + ellipsisTicker.text(help.repeat);

      // Background for text
      const textWidth = text.length * 6 + 16;
      const textHeight = 20;
      const x = (screen.width - textWidth) / 2;
      const y = screen.height / 2 - 10;

      ink(0, 200).box(x, y, textWidth, textHeight);
      ink(255, 180, 0).box(x, y, textWidth, textHeight, "outline");

      // Progress text
      ink(255, 255, 255).write(text, { center: "x", y: y + 6 });

      // Percentage below (only show if not in indeterminate state)
      if (progressPercentage > 0) {
        ink(255, 255, 255).write(`${progressPercentage}%`, {
          center: "x",
          y: y + textHeight + 8
        });
      }
    }
  }

  // 📦 Pack progress overlay — structured step list
  if (packProgress) {
    const { timeline, startTime, code } = packProgress;
    const elapsed = performance.now() - startTime;

    // Count completed steps for progress bar
    const done = timeline.filter(s => s.status === 'done').length;
    const progress = done / timeline.length;

    // Accent color (pink)
    const accent = [255, 100, 200];

    // Semi-transparent overlay
    ink(0, 0, 0, 140).box(0, 0, screen.width, screen.height);

    // 🎯 Progress bar at top — only moves forward
    const barY = 1 + safeTop;
    const barHeight = 2;
    const fullWidth = screen.width - 2;
    const filledWidth = Math.floor(fullWidth * progress);
    ink(40, 40, 40).box(1, barY, fullWidth, barHeight);
    if (filledWidth > 0) ink(...accent).box(1, barY, filledWidth, barHeight);

    // 📋 Title
    const titleText = `PACK ${code}`;
    const titleY = 6 + safeTop;
    ink(...accent).write(titleText, { center: "x", y: titleY });

    // Step list — show done + active + first pending, skip others
    const rowH = 10;
    const margin = 6;
    let y = titleY + 12;
    let shownPending = false;

    for (const step of timeline) {
      const isDone = step.status === 'done';
      const isActive = step.status === 'active';
      const isSkipped = step.status === 'skipped';
      const isPending = step.status === 'pending';

      // Skip steps that were never reached
      if (isSkipped) continue;

      // Only show the first pending step (as "...")
      if (isPending) {
        if (shownPending) continue;
        shownPending = true;
      }

      // Don't render past screen bottom
      if (y + rowH > screen.height - 2) break;

      // Background stripe for active step
      if (isActive) {
        ink(accent[0], accent[1], accent[2], 30).box(0, y, screen.width, rowH);
      }

      // Status indicator
      let indicator, indicatorColor;
      if (isDone) {
        indicator = '+';
        indicatorColor = [100, 255, 100];
      } else if (isActive) {
        // Animated spinner: - \ | /
        const spinChars = ['-', '\\', '|', '/'];
        indicator = spinChars[Math.floor(elapsed / 150) % 4];
        indicatorColor = accent;
      } else {
        indicator = '-';
        indicatorColor = [100, 100, 100];
      }

      ink(...indicatorColor).write(indicator, { x: margin, y });

      // Label
      const labelColor = isDone ? [150, 150, 150] : isActive ? [255, 255, 255] : [80, 80, 80];
      ink(...labelColor).write(step.label, { x: margin + 8, y });

      // Detail message (right side, for active step)
      if (isActive && step.message) {
        const maxMsgLen = Math.floor((screen.width - margin * 2 - step.label.length * 6 - 16) / 6);
        const msg = step.message.length > maxMsgLen
          ? step.message.slice(0, maxMsgLen - 2) + '..'
          : step.message;
        ink(accent[0], accent[1], accent[2], 180).write(msg, {
          x: screen.width - margin - msg.length * 6, y
        });
      }

      y += rowH;
    }

    // Keep animating (for the spinner)
    $.needsPaint();
  }

  // Shared horizontal offset for the MOTD layouts below.
  let motdXOffset = 0;

  // 🎹 Notepat button — shown only while the prompt is active (typing), centered
  // at the bottom between the paste and enter buttons. Hidden on the attract screen and in
  // KidLisp mode. Tapping it jumps to the `notepat` piece.
  // 🎹 Notepat button temporarily disabled per request — flip `false` back to
  // `$.system.prompt.input?.canType` to restore the short notepat link/badge.
  if (false && !isKidlispMode) {
    const notepatLabel = "        notepat"; // leading spaces reserve the piano icon
    const notepatTextWidth = $.text.box(
      notepatLabel, undefined, undefined, undefined, undefined, "MatrixChunky8",
    ).box.width;
    const notepatWidth = notepatTextWidth + 4; // padL + padR
    const pasteBox = $.system.prompt.input?.paste?.btn?.box;
    const enterBox = $.system.prompt.input?.enter?.btn?.box;
    let npX, npY;
    if (pasteBox && enterBox) {
      const gapCenter = (pasteBox.x + pasteBox.w + enterBox.x) / 2;
      npX = Math.floor(gapCenter - notepatWidth / 2);
      npY = pasteBox.y;
    } else {
      npX = Math.floor(screen.width / 2 - notepatWidth / 2);
      npY = screen.height - 18;
    }
    if (!notepatBtn) {
      notepatBtn = new $.ui.TextButtonSmall(notepatLabel, { x: npX, y: npY });
      notepatBtn.stickyScrubbing = true;
    } else {
      notepatBtn.reposition({ x: npX, y: npY }, notepatLabel);
      notepatBtn.btn.disabled = false;
    }
    notepatBtn.btn.box.w = notepatWidth; // tighten to the real proportional width
    const nBox = notepatBtn.btn.box;
    const nHover = notepatBtn.btn.over && !notepatBtn.btn.down;
    // Borderless: outline color matches the fill so no edge is drawn.
    const notepatColors = nHover
      ? [[50, 30, 55, 180], [50, 30, 55, 180], 235, [50, 30, 55, 180]]
      : [[28, 20, 34, 150], [28, 20, 34, 150], 220, [28, 20, 34, 150]];
    curtain?.claim("notepat", nBox, ["tap out a little tune", "your keys can sing\ntry notepat"], "notepat");
    notepatBtn.paint($, notepatColors);
    // 11×7 piano icon (3 white keys, 2 black keys), frameless.
    const ix = nBox.x + 3;
    const iy = nBox.y + 2;
    ink(225, 225, 232).box(ix, iy, 11, 7, "fill");
    ink(40, 30, 50).line(ix + 3, iy + 3, ix + 3, iy + 6);
    ink(40, 30, 50).line(ix + 7, iy + 3, ix + 7, iy + 6);
    ink(30, 20, 40).box(ix + 2, iy, 3, 4, "fill");
    ink(30, 20, 40).box(ix + 6, iy, 3, 4, "fill");
  } else if (notepatBtn) {
    notepatBtn.btn.disabled = true;
  }

  // Monthly supporters link to Give.
  if (SUPPORTERS_ON_CURTAIN && showLoginCurtain && !$.system.prompt.input.canType &&
      !$.system.prompt.input.text && activeSubscribers !== null && screen.height >= 280) {
    const label = `${activeSubscribers.toLocaleString()} monthly supporter${activeSubscribers === 1 ? "" : "s"}`;
    const position = { screen, center: "x", y: Math.floor(screen.height / 2 + 65) };
    if (!subscribersBtn) subscribersBtn = new $.ui.TextButtonSmall(label, position);
    else subscribersBtn.reposition(position, label);
    subscribersBtn.btn.disabled = false;
    curtain?.claim("give", subscribersBtn.btn.box, ["help keep this thing flying", "a little fuel\nfor the computer"], "give");
    subscribersBtn.paint($,
      [[50, 25, 45], [160, 80, 130], 255, [50, 25, 45]],
      [[90, 35, 70], [255, 145, 200], 255, [90, 35, 70]],
    );
  } else if (subscribersBtn) {
    subscribersBtn.btn.disabled = true;
  }

  // 🎮 The games button stands on the curtain's bottom margin while the
  // curtain is up and nothing is typed: the default theme, logged in or not,
  // whatever the screen's shape. (The MIMEs tab stood here, with the mime feed
  // loaded under the curtain, until 2026-12-29.)
  const curtainIdle = theme === "default" && !$.system.prompt.input.canType &&
    !$.system.prompt.input.text;
  const nowCurtain = performance.now();
  if (!curtainIdle || !showLoginCurtain) fairyIdleSince = null;
  else fairyIdleSince ??= nowCurtain;
  const month = new Date().getMonth();
  const fairyEnabled = !caretAway && theme === "default" && flairEnabled &&
    (month === 11 || month < 2) && screen.height >= 120;
  const guideFlying = fairyEnabled && curtainIdle && curtain && nowCurtain - fairyIdleSince >= 12000;
  const fairyAway = guide().isAway();
  const fairyHome = (guideFlying || fairyAway) && $.system.prompt.input?.prompt?.pos?.(undefined, true);
  const hideFooter = editingOnIOS($.system.prompt.input);
  const showMargins = curtainIdle || (editingMargins && !hideFooter);

  gamesBox = null;
  gamesTop = null;
  if (showMargins) {
    const t = nowCurtain / 1000;
    const w = 56, h = 16, cx = Math.floor(screen.width / 2);
    // Clear of the home gesture on a phone; low in the margin anywhere else.
    const bottom = screen.height - (onIPhone ? safeBottom : Math.ceil(safeBottom / 4)) - 3;
    const x = cx - (w >> 1), rest = bottom - h;
    // The touch target is larger than the cap, and does not move with it.
    gamesBox = { x: x - 4, y: rest - 5, w: w + 8, h: h + 8 };
    const pen = $.pen;
    const hover = pen && pen.x >= gamesBox.x && pen.x < gamesBox.x + gamesBox.w &&
      pen.y >= gamesBox.y && pen.y < gamesBox.y + gamesBox.h;
    const target = hover || (guideFlying && fairyAtGames) ? 1 : 0;
    const step = Math.min(1, Math.max(0, deltaTime) / 0.2);
    gamesReveal += Math.sign(target - gamesReveal) * Math.min(step, Math.abs(target - gamesReveal));
    const rise = gamesReveal * gamesReveal * (3 - 2 * gamesReveal);
    // It hops every four seconds to be seen, lifts under a pointer, and sinks under a finger.
    const beat = (t % 4) / 0.36, hop = beat < 1 ? Math.round(3 * sin(Math.PI * beat)) : 0;
    const y = gamesPress ? rest + 1 : rest - Math.round(2 * rise) - hop;
    const lit = rise > 0.5 || !!gamesPress;
    const edge = darkPaper ? [16, 10, 36] : [44, 24, 96];
    const fill = lit ? [150, 108, 255] : [122, 82, 232];
    const shine = lit ? [206, 184, 255] : [174, 144, 255], under = [84, 52, 170];
    const cream = [255, 244, 214], gold = [255, 214, 90];
    const sparks = [[255, 145, 197], [125, 227, 215], gold, [175, 220, 182]];
    // Sparks rise off the cap.
    for (let k = 0; k < 10; k++) {
      const life = (t * (0.30 + (k % 4) * 0.05) + k * 0.38197) % 1;
      const sx = x + 4 + ((k * 13) % (w - 8)) + Math.round((((k * 7) % 5) - 2) * life);
      const sy = y - 1 - Math.round(life * (9 + 3 * rise));
      ink(...sparks[k % 4], Math.round(190 * sin(Math.PI * life))).box(sx, sy, 1, 1);
    }
    // Its foot stays on the paper as the cap leaves it.
    if (!gamesPress) ink(...edge, 70).box(x + 3, bottom + 1, w - 6, 1);
    // The cap: rounded, lit from above.
    ink(...edge).box(x + 1, y, w - 2, h).box(x, y + 1, w, h - 2);
    ink(...fill).box(x + 1, y + 1, w - 2, h - 2);
    ink(...shine).box(x + 2, y + 1, w - 4, 1);
    ink(...under).box(x + 2, y + h - 3, w - 4, 2);
    // A game pad: cross on the left, two buttons on the right.
    const gx = x + 6, gy = y + 5;
    ink(...cream).box(gx + 1, gy, 9, 6).box(gx, gy + 1, 11, 4);
    ink(...edge).box(gx + 2, gy + 2, 3, 1).box(gx + 3, gy + 1, 1, 3);
    ink(236, 68, 82).box(gx + 7, gy + 3, 1, 1);
    ink(40, 170, 96).box(gx + 8, gy + 2, 1, 1);
    // The word, a light running through its letters.
    const word = "GAMES", glint = Math.floor(t * 7) % 14;
    for (let i = 0; i < word.length; i++) {
      const lx = x + 21 + i * 6;
      ink(...edge, 150).write(word[i], { x: lx + 1, y: y + 4 });
      ink(...(i === glint ? gold : cream)).write(word[i], { x: lx, y: y + 3 });
    }
    gamesTop = rest - 5;
    // The press is the button's, not the curtain's: bios leaves the keyboard down.
    if (!gamesDom || ["x", "y", "w", "h"].some(k => gamesDom[k] !== gamesBox[k])) {
      gamesDom = { ...gamesBox };
      $.send({ type: "button:hitbox:add", content: { label: "games-entry", box: gamesDom } });
    }
    curtain?.claim("games", { x, y: rest - 4, w, h: h + 5 }, ["want to play?\nthe games are in here", "every game we have\nis down here"], "games");
    curtainAnimating = true;
  } else {
    gamesReveal = 0;
    fairyAtGames = false;
    gamesPress = null;
    if (gamesDom) {
      gamesDom = null;
      $.send({ type: "button:hitbox:remove", content: "games-entry" });
    }
  }

  // ✍️ A line left unfinished waits on the curtain, faded, where it was
  // typed: the input keeps it out of its own text while it rests, so the
  // curtain can clear, and the caret below already stands at its end.
  if (showLoginCurtain) {
    $.layer(3);
    const text = $.system.prompt.input.pal?.text;
    const draftBox = $.system.prompt.input.paintDraft?.($,
      curtainClear || !Array.isArray(text) ? [255, 255, 255, 150] : [...text.slice(0, 3), 150]);
    $.layer(1);
    if (draftBox) curtain?.claim("draft", draftBox);
  }

  if (showLoginCurtain && flairEnabled) {
    const input = $.system.prompt.input;

    // 💡 Draw semi-transparent ghost cursor when curtain is up
    if (input?.prompt) {
      const cursorPos = input.prompt.pos(undefined, true);

      if (cursorPos && cursorPos.x !== undefined && cursorPos.y !== undefined) {
        caretRect = { x: cursorPos.x, y: cursorPos.y, w: cursorPos.w, h: cursorPos.h, at: nowCurtain };
        // Both the waiting caret and its flying fairy need the next sim to repaint.
        curtainAnimating = !caretAway;
        if (!caretAway) curtain?.claim("prompt", caretRect, ["try typing 'notepat'\nthen hit enter", "type 'laklok' here\nif you feel like a chat"], "laklok");
      }
      if (cursorPos && !guideFlying && !fairyAway && !caretAway) {
        const isDark = darkPaper;
        // Match the actual cursor color but with reduced opacity
        const isKidlisp = $.system?.prompt?.actualKidlisp;
        let fillColor;

        if (isKidlisp) {
          // Green for kidlisp (matching the actual cursor)
          fillColor = isDark ? [100, 255, 100, 100] : [0, 150, 0, 100];
        } else {
          // Use the palette block color (default cursor color)
          const blockColor = input.pal?.block || (isDark ? [255, 255, 255] : [0, 0, 0]);
          fillColor = [...blockColor, 100]; // Add alpha 100 for subtle transparency
        }

        // Draw on layer 3 to ensure it's above everything else on the curtain
        $.layer(3);


        // Attract mode (2026-11-03): a steady empty rect, polychrome, its hue
        // drifting around the edge with a white glint running along it.
        const now = performance.now();
        {
          const { x, y, w, h } = cursorPos;
          if (caretPixels?.length !== w * h * 4) caretPixels = new Uint8ClampedArray(w * h * 4);
          else caretPixels.fill(0);
          const dot = (px, py, r, g, b, alpha) => {
            caretPixels.set([r, g, b, alpha], 4 * ((py - y) * w + px - x));
            ink(r, g, b, alpha).plot(px, py);
          };
          const ring = [];
          for (let i = 0; i < w; i++) ring.push([x + i, y]);
          for (let j = 1; j < h; j++) ring.push([x + w - 1, y + j]);
          for (let i = w - 2; i >= 0; i--) ring.push([x + i, y + h - 1]);
          for (let j = h - 2; j > 0; j--) ring.push([x, y + j]);
          const glint = Math.floor((now / 40) % ring.length);
          // The pointer near the caret wakes it: brightness grows, the block
          // fills in pixel by pixel, the drips quicken (2026-11-03).
          const pen = $.pen;
          const dPen = pen && pen.x !== undefined ? Math.hypot(pen.x - (x + w / 2), pen.y - (y + h / 2)) : Infinity;
          const want = Math.max(0, Math.min(1, 1 - (dPen - 6) / 54));
          const stepT = Math.min(0.1, caretFillAt ? (now - caretFillAt) / 1000 : 0);
          caretFillAt = now;
          const pressing = curtainPressAt && now - curtainPressAt < 1500;
          const wantFill = pressing ? 1 : want;
          caretFill += (wantFill - caretFill) * Math.min(1, stepT * (wantFill > caretFill ? (pressing ? 9 : 3) : 5));
          // Nearer, it pulses faster and brighter.
          const pulse = 0.5 + 0.5 * Math.sin(now / (260 - 170 * caretFill));
          caretPulse = caretFill * pulse;
          // The whole top-left edge radiates pink as the pointer comes near
          // (or the press charges), fading along the edges from the corner.
          if (false) { // The pink edge radiance is gone (2026-11-03).
            const reachX = Math.floor(screen.width * 0.45), reachY = Math.floor(screen.height * 0.45);
            for (let i = 0; i < 9; i++) {
              const a = Math.round((60 + 80 * pulse) * caretFill * (1 - i / 9));
              if (a < 2) continue;
              for (let seg = 0; seg < 6; seg++) {
                const fade = 1 - seg / 6;
                ink(255, 50, 150, Math.round(a * fade)).box(Math.floor((reachX * seg) / 6), i, Math.ceil(reachX / 6), 1);
                ink(255, 50, 150, Math.round(a * fade)).box(i, Math.floor((reachY * seg) / 6), 1, Math.ceil(reachY / 6));
              }
            }
          }
          // A candle's flicker, never out: the whole rect dips a little at
          // random, now and then a deeper dip.
          const flick = 0.78 + 0.22 * Math.random() * (Math.random() < 0.06 ? 0.3 : 1);
          ring.forEach(([px, py], k) => {
            const hue = (k / ring.length + now / 2400) % 1;
            const a = hue * 6, f = a - Math.floor(a), q = 1 - f, seg = Math.floor(a) % 6;
            const [r, g, b] = [[1, f, 0], [q, 1, 0], [0, 1, f], [0, q, 1], [f, 0, 1], [1, 0, q]][seg];
            const d = Math.min((k - glint + ring.length) % ring.length, (glint - k + ring.length) % ring.length);
            const lift = Math.min(1, (d === 0 ? 1 : d === 1 ? 0.55 : 0) + caretFill * 0.5);
            const c = (v) => Math.round(40 + 215 * v + (255 - (40 + 215 * v)) * lift * 0.6); // saturated
            dot(px, py, c(r), c(g), c(b), Math.round(240 * flick * (0.65 + 0.35 * (1 - caretPulse)) + 15 * caretPulse));
          });
          // The interior, filling in a fixed scattered order with the fill.
          const iw = Math.max(0, w - 2), ih = Math.max(0, h - 2), cells = iw * ih;
          if (cells && caretFill > 0.01) {
            if (!caretOrder || caretOrder.length !== cells) {
              caretOrder = Array.from({ length: cells }, (_, i) => i);
              for (let i = cells - 1; i > 0; i--) {
                const j = Math.floor(((Math.sin(i * 12.9898) * 43758.5453) % 1 + 1) % 1 * (i + 1));
                [caretOrder[i], caretOrder[j]] = [caretOrder[j], caretOrder[i]];
              }
            }
            const shown = Math.floor(caretFill * cells);
            for (let n = 0; n < shown; n++) {
              const cell = caretOrder[n], ix = cell % iw, iy = Math.floor(cell / iw);
              const hue = ((ix + iy) / (iw + ih) + now / 2400) % 1;
              const a6 = hue * 6, f6 = a6 - Math.floor(a6), q6 = 1 - f6, sg = Math.floor(a6) % 6;
              const [r, g, b] = [[1, f6, 0], [q6, 1, 0], [0, 1, f6], [0, q6, 1], [f6, 0, 1], [1, 0, q6]][sg];
              dot(x + 1 + ix, y + 1 + iy, Math.round(60 + 195 * r), Math.round(60 + 195 * g), Math.round(60 + 195 * b), Math.round(200 * flick));
            }
          }
          // Drips: now and then a bead leaves the bottom edge in that spot's
          // colour, falls, and fades.
          const dt = Math.min(0.1, caretDripAt ? (now - caretDripAt) / 1000 : 0);
          caretDripAt = now;
          if (Math.random() < dt * (2.2 + 22 * caretFill) && caretDrips.length < 12 + Math.round(30 * caretFill)) {
            const i = Math.floor(Math.random() * w);
            const hue = ((w + (h - 1) + (w - 1 - i)) / ring.length + now / 2400) % 1;
            caretDrips.push({ x: x + i, y: y + h, vy: 4 + Math.random() * 6, hue, born: now });
          }
          for (let k = caretDrips.length - 1; k >= 0; k--) {
            const d = caretDrips[k], age = (now - d.born) / 1000;
            if (age > 1.4) { caretDrips.splice(k, 1); continue; }
            d.vy += 26 * dt;
            d.y += d.vy * dt;
            const a = d.hue * 6, f = a - Math.floor(a), q = 1 - f, seg = Math.floor(a) % 6;
            const [r, g, b] = [[1, f, 0], [q, 1, 0], [0, 1, f], [0, q, 1], [f, 0, 1], [1, 0, q]][seg];
            ink(Math.round(150 + 105 * r), Math.round(150 + 105 * g), Math.round(150 + 105 * b), Math.round(220 * (1 - age / 1.4))).plot(Math.floor(d.x), Math.floor(d.y));
          }
        }
        // Reset to default layer
        $.layer(1);
      }
    }
  }

  // ✨ The caret's burst: when the curtain gives way to typing, the block
  // explodes outward in its own colours and the real cursor takes its place.
  {
    const now = performance.now();
    const typing = $.system.prompt.input?.canType;
    if (typing && fairyAway) caretRect = null;
    if (typing && caretRect && now - caretRect.at < 250) {
      const { x, y, w, h } = caretRect;
      for (let i = 0; i < 46; i++) {
        const a = Math.random() * Math.PI * 2, v = 30 + Math.random() * 90;
        caretBurst.push({ x: x + Math.random() * w, y: y + Math.random() * h, vx: Math.cos(a) * v, vy: Math.sin(a) * v - 20, hue: Math.random(), born: now });
      }
      caretRect = null;
      caretFill = 0;
    }
    if (!typing && !showLoginCurtain) caretRect = null;
    // Leaving the prompt for the curtain: a falling two notes and motes
    // folding back into the caret.
    if (wasTyping && !typing && showLoginCurtain) {
      try {
        $.sound.synth({ ui: true, type: "sine", tone: 587.33, attack: 0.005, decay: 0.8, duration: 0.09, volume: 0.22 });
        setTimeout(() => { try { $.sound.synth({ ui: true, type: "sine", tone: 392, attack: 0.005, decay: 0.85, duration: 0.14, volume: 0.22 }); } catch {} }, 80);
      } catch {}
      const cp = $.system.prompt.input?.prompt?.pos?.(undefined, true);
      if (cp) for (let i = 0; i < 30; i++) {
        const a = Math.random() * Math.PI * 2, r = 30 + Math.random() * 50;
        caretFold.push({ x: cp.x + cp.w / 2 + Math.cos(a) * r, y: cp.y + cp.h / 2 + Math.sin(a) * r, tx: cp.x + Math.random() * cp.w, ty: cp.y + Math.random() * cp.h, hue: Math.random(), born: now });
      }
    }
    // Entering: a bright chime with the burst.
    if (!wasTyping && typing) {
      try {
        $.sound.synth({ ui: true, type: "sine", tone: 783.99, attack: 0.005, decay: 0.8, duration: 0.08, volume: 0.22 });
        setTimeout(() => { try { $.sound.synth({ ui: true, type: "sine", tone: 1174.66, attack: 0.005, decay: 0.85, duration: 0.12, volume: 0.18 }); } catch {} }, 60);
      } catch {}
      curtainPressAt = 0;
    }
    wasTyping = !!typing;
    if (caretFold.length) {
      $.layer(3);
      for (let k = caretFold.length - 1; k >= 0; k--) {
        const p = caretFold[k], t = (now - p.born) / 450;
        if (t >= 1) { caretFold.splice(k, 1); continue; }
        const e = t * t;
        const a6 = p.hue * 6, f6 = a6 - Math.floor(a6), q6 = 1 - f6, sg = Math.floor(a6) % 6;
        const [r, g, b] = [[1, f6, 0], [q6, 1, 0], [0, 1, f6], [0, q6, 1], [f6, 0, 1], [1, 0, q6]][sg];
        ink(Math.round(170 + 85 * r), Math.round(170 + 85 * g), Math.round(170 + 85 * b), Math.round(255 * (0.4 + 0.6 * t))).plot(Math.floor(p.x + (p.tx - p.x) * e), Math.floor(p.y + (p.ty - p.y) * e));
      }
      $.layer(1);
      $.needsPaint?.();
    }
    // A halo on the curtain's controls as the pointer nears them.
    if (showLoginCurtain && !typing) {
      const pen = $.pen;
      const halo = (box, color) => {
        if (!box || !pen || pen.x === undefined) return;
        const dx = Math.max(box.x - pen.x, 0, pen.x - (box.x + box.w)), dy = Math.max(box.y - pen.y, 0, pen.y - (box.y + box.h));
        const near = Math.max(0, 1 - Math.hypot(dx, dy) / 48);
        if (near <= 0) return;
        softGlow($, box, color, near * (0.8 + 0.2 * Math.sin(now / 240)));
        $.needsPaint?.();
      };
      // Log in and I'm new light up from inside: a wash of light over their
      // face, brighter at the middle, as the pointer comes near.
      const inner = (box, color) => {
        if (!box || !pen || pen.x === undefined) return;
        const dx = Math.max(box.x - pen.x, 0, pen.x - (box.x + box.w)), dy = Math.max(box.y - pen.y, 0, pen.y - (box.y + box.h));
        const near = Math.max(0, 1 - Math.hypot(dx, dy) / 48);
        if (near <= 0) return;
        const k = near * (0.85 + 0.15 * Math.sin(now / 240));
        $.layer(3);
        const cxm = box.x + box.w / 2, cym = box.y + box.h / 2;
        for (let y = box.y + 1; y < box.y + box.h - 1; y++)
          for (let x = box.x + 1; x < box.x + box.w - 1; x++) {
            const r = Math.hypot((x - cxm) / (box.w / 2), (y - cym) / (box.h / 2));
            const a = Math.round(70 * k * Math.max(0, 1 - r * 0.8));
            if (a > 1) ink(...color, a).plot(x, y);
          }
        $.layer(1);
        $.needsPaint?.();
      };
      if (login && !login.btn.disabled) inner(login.btn.box, [150, 170, 255]);
      if (signup && !signup.btn.disabled) inner(signup.btn.box, [150, 255, 170]);
      // (The version badge shines from its letters; no outer glow.)
    }
    if (caretBurst.length) {
      const dt = Math.min(0.05, caretBurstAt ? (now - caretBurstAt) / 1000 : 0.016);
      caretBurstAt = now;
      $.layer(3);
      for (let k = caretBurst.length - 1; k >= 0; k--) {
        const p = caretBurst[k], age = (now - p.born) / 1000;
        if (age > 0.75) { caretBurst.splice(k, 1); continue; }
        p.vx *= 1 - 3 * dt;
        p.vy = p.vy * (1 - 3 * dt) + 60 * dt;
        p.x += p.vx * dt;
        p.y += p.vy * dt;
        const a6 = p.hue * 6, f6 = a6 - Math.floor(a6), q6 = 1 - f6, sg = Math.floor(a6) % 6;
        const [r, g, b] = [[1, f6, 0], [q6, 1, 0], [0, 1, f6], [0, q6, 1], [f6, 0, 1], [1, 0, q6]][sg];
        ink(Math.round(170 + 85 * r), Math.round(170 + 85 * g), Math.round(170 + 85 * b), Math.round(255 * (1 - age / 0.75))).plot(Math.floor(p.x), Math.floor(p.y));
      }
      $.layer(1);
      $.needsPaint?.();
    } else caretBurstAt = 0;
  }

  if (caretAway && liftTrip) liftPainted = true;
  const showEntry = (showLoginCurtain && curtainIdle) || editingMargins;
  if (showEntry !== raxEntryShown) {
    raxEntryShown = showEntry;
    $.send({ type: "rax:sheet", content: { action: "entry", value: showEntry } });
  }
  if (raxBtn && !showEntry) {
    raxBtn.removeFromDom($, "rax-entry");
    raxBtn = undefined;
  }
  if (showLoginCurtain) {
    // Spinning wireframe cube — hidden.
    if (false) {
      const cx = screen.width / 2;
      const cy = screen.height / 2;
      const size = min(screen.width, screen.height) * 0.08;
      const fov = 260;
      const ay = motdFrame * 0.02; // Y-axis spin
      const ax = motdFrame * 0.013; // X-axis tilt

      const verts = [
        [-1,-1,-1],[1,-1,-1],[1,1,-1],[-1,1,-1],
        [-1,-1, 1],[1,-1, 1],[1,1, 1],[-1,1, 1],
      ];
      const edges = [
        [0,1],[1,2],[2,3],[3,0],
        [4,5],[5,6],[6,7],[7,4],
        [0,4],[1,5],[2,6],[3,7],
      ];

      const project = ([x, y, z]) => {
        let rx = x * cos(ay) - z * sin(ay);
        let rz = x * sin(ay) + z * cos(ay);
        let ry = y * cos(ax) - rz * sin(ax);
        rz = y * sin(ax) + rz * cos(ax);
        const scale = fov / (fov + rz * size);
        return [cx + rx * size * scale, cy + ry * size * scale];
      };

      const proj = verts.map(project);
      const alpha = darkPaper ? 100 : 150;
      edges.forEach(([a, b]) => {
        ink(150, 150, 150, alpha).line(proj[a][0], proj[a][1], proj[b][0], proj[b][1]);
      });
    }

    // 🎰 UNITICKER - unified ticker combining chat, laer-klokken chat, sigiled media, commits, handles, moods
    $.layer(2); // Render ticker on top of tooltips

    // Retired (DEPRECATE_UNITICKER): its item lists were still rebuilt on
    // every paint — strings, sanitising regexes, arrays — and never drawn.
    if (DEPRECATE_UNITICKER) {
      uniticker = null;
      unitickerButton = null;
      unitickerHoveredItem = null;
      unitickerItems = [];
    } else {

    const loginY = screen.height / 2;
    const tickerHeight = 8; // MatrixChunky8 glyph height
    const tickerPadding = 5;
    const tickerFont = "MatrixChunky8";
    const unitickerY = loginY + 44; // Position below login/signup buttons

    // Build item buckets from all sources
    const hasChatMessages = $.chat?.messages && $.chat.messages.length > 0;
    const hasClockMessages = clockChatMessages && clockChatMessages.length > 0;
    const hasMediaItems = contentItems.length > 0;

    const chatItems = [];
    const clockItems = [];
    const mediaItems = [];
    const commitItems = [];
    const statsItems = [];
    const moodItems = [];

    // Chat messages (blue) - jump to 'chat'
    if (hasChatMessages) {
      const numMessages = Math.min(6, $.chat.messages.length);
      $.chat.messages.slice(-numMessages).forEach((msg) => {
        const sanitizedText = msg.text.replace(/[\r\n]+/g, " ");
        const displayText = msg.from + ": " + sanitizedText.slice(0, 50) + (sanitizedText.length > 50 ? "..." : "");
        chatItems.push({ type: "chat", text: displayText, code: "chat", color: [100, 200, 255] });
      });
    }

    // Laer-Klokken chat (orange) - jump to 'laer-klokken'
    if (hasClockMessages) {
      const numClockMessages = Math.min(4, clockChatMessages.length);
      clockChatMessages.slice(-numClockMessages).forEach((msg) => {
        const sanitizedText = (msg.text || msg.message || "").replace(/[\r\n]+/g, " ");
        const from = msg.from || msg.handle || msg.author || "anon";
        const displayText = from + ": " + sanitizedText.slice(0, 50) + (sanitizedText.length > 50 ? "..." : "");
        clockItems.push({ type: "clock", text: displayText, code: "laer-klokken", color: [255, 180, 80] });
      });
    }

    // Sigiled media (kidlisp $, painting #, tape !, sigil-clock *) - jump to its own code
    if (hasMediaItems) {
      contentItems.forEach((item) => {
        let prefix, color, code, itemType;
        if (item.type === "kidlisp") {
          itemType = "kidlisp";
          prefix = "$";
          color = [150, 255, 150];
          code = `$${item.code}`;
        } else if (item.type === "painting") {
          itemType = "painting";
          prefix = "#";
          color = [255, 150, 255];
          code =
            !item.handle || item.handle === "undefined" || item.handle === "null"
              ? `painting#${item.code}`
              : `#${item.code}`;
        } else if (item.type === "tape") {
          itemType = "tape";
          prefix = "!";
          color = [255, 200, 100];
          code = `!${item.code}`;
        } else if (item.type === "clock") {
          // Sigiled kidlisp clock: served at /*code
          itemType = "sigil-clock";
          prefix = "*";
          color = [200, 220, 255];
          code = `*${item.code}`;
        } else {
          return; // Unknown media type — skip
        }
        mediaItems.push({ type: itemType, text: `${prefix}${item.code}`, code, color, mediaItem: item });
      });
    }

    // Commits (lime) - jump to 'changes'
    if (recentCommits.length > 0) {
      const numCommits = Math.min(5, recentCommits.length);
      recentCommits.slice(0, numCommits).forEach((commit) => {
        let author = commit.author;
        if (author === "Jeffrey Alan Scudder") author = "@jeffrey";
        commitItems.push({
          type: "commit",
          text: `[${commit.hash}] ${commit.message} ~${author}`,
          code: "changes",
          color: [100, 255, 100],
        });
      });
    }

    // Handles stat (pink) - jump to 'handles'
    if (handles) {
      statsItems.push({
        type: "stats",
        text: `${handles.toLocaleString()} handles`,
        code: "handles",
        color: [255, 100, 255],
      });
    }

    // Moods (cyan) - jump to 'mood'
    if (motdCandidates.length > 0) {
      motdCandidates.forEach((candidate) => {
        if (!candidate?.mood) return;
        const moodText = candidate.mood.replace(/[\r\n]+/g, " ").slice(0, 60);
        const handle = candidate.handle || candidate.handleInfo?.handle || candidate.owner?.handle || candidate.user?.handle || null;
        const from = handle ? (handle.startsWith("@") ? handle : `@${handle}`) : "anon";
        moodItems.push({ type: "mood", text: `${from}: ${moodText}`, code: "mood", color: [100, 255, 220] });
      });
    }

    // 🎲 Round-robin interleave across sigiled media + chats only
    unitickerItems = [];
    const allBuckets = [chatItems, clockItems, mediaItems].filter(
      (b) => b.length > 0,
    );
    const bucketIndices = allBuckets.map(() => 0);
    const totalItems = allBuckets.reduce((sum, b) => sum + b.length, 0);

    let placed = 0;
    let bucketCursor = 0;
    while (placed < totalItems) {
      let attempts = 0;
      while (
        bucketIndices[bucketCursor] >= allBuckets[bucketCursor].length &&
        attempts < allBuckets.length
      ) {
        bucketCursor = (bucketCursor + 1) % allBuckets.length;
        attempts++;
      }
      if (attempts >= allBuckets.length) break;
      const bucket = allBuckets[bucketCursor];
      const idx = bucketIndices[bucketCursor];
      if (idx < bucket.length) {
        unitickerItems.push(bucket[idx]);
        bucketIndices[bucketCursor]++;
        placed++;
      }
      bucketCursor = (bucketCursor + 1) % allBuckets.length;
    }

    const showUniticker =
      !DEPRECATE_UNITICKER &&
      screen.height >= 180 &&
      unitickerItems.length > 0;

    if (showUniticker) {
      const fullText = unitickerItems.map((item) => item.text).join(" · ");

      if (!uniticker) {
        uniticker = new $.gizmo.Ticker(fullText, { speed: 1, separator: " · " });
        uniticker.paused = false;
        uniticker.offset = 0;
      } else {
        uniticker.setText(fullText);
      }

      if (uniticker && !uniticker.paused) uniticker.update($);

      const boxHeight = tickerHeight + tickerPadding * 2;
      const boxY = unitickerY - tickerPadding;

      if (!unitickerButton) {
        unitickerButton = new $.ui.Button({ x: 0, y: boxY, w: screen.width, h: boxHeight });
        unitickerButton.noEdgeDetection = true;
        unitickerButton.noRolloverActivation = true;
        unitickerButton.stickyScrubbing = true;
      } else {
        unitickerButton.box.x = 0;
        unitickerButton.box.y = boxY;
        unitickerButton.box.w = screen.width;
        unitickerButton.box.h = boxHeight;
      }

      if (!unitickerButton.disabled) {
        const isTickerHover = unitickerButton.over && !unitickerButton.down;
        const bgAlpha = unitickerButton.down ? 100 : isTickerHover ? 80 : 60;
        ink([20, 20, 30, bgAlpha]).box(0, boxY, screen.width, boxHeight - 1);

        const borderAlpha = isTickerHover ? 230 : 180;
        const borderColor = isTickerHover ? [180, 120, 230, borderAlpha] : [150, 100, 200, borderAlpha];
        ink(borderColor).line(0, boxY, screen.width, boxY);
        ink(borderColor).line(0, boxY + boxHeight - 1, screen.width, boxY + boxHeight - 1);

        const textY = unitickerY;
        const tickerAlpha = unitickerButton.down ? 255 : 220;

        const separator = " · ";
        const separatorWidth = $.text.box(separator, undefined, undefined, undefined, undefined, tickerFont).box.width;
        const itemWidths = [];
        let totalCycleWidth = 0;
        unitickerItems.forEach((item, idx) => {
          const w = $.text.box(item.text, undefined, undefined, undefined, undefined, tickerFont).box.width;
          itemWidths.push(w);
          totalCycleWidth += w;
          if (idx < unitickerItems.length - 1) totalCycleWidth += separatorWidth;
        });
        totalCycleWidth += separatorWidth; // trailing separator for seamless loop

        const rawOffset = uniticker.getOffset();
        const loopedOffset = totalCycleWidth > 0 ? rawOffset % totalCycleWidth : 0;

        let hoveredItem = null;

        const startMargin = 6;
        const baseX = startMargin - loopedOffset;
        const numCycles = Math.ceil((screen.width + totalCycleWidth) / totalCycleWidth) + 1;

        for (let cycle = 0; cycle < numCycles; cycle++) {
          let currentX = baseX + cycle * totalCycleWidth;
          unitickerItems.forEach((item, idx) => {
            const text = item.text;
            const color = item.color;
            const textWidth = itemWidths[idx];

            const mouseX = $.pen?.x ?? -1;
            const mouseY = $.pen?.y ?? -1;
            const isHovered =
              mouseX >= currentX &&
              mouseX < currentX + textWidth &&
              mouseY >= boxY &&
              mouseY < boxY + boxHeight;

            if (isHovered && currentX >= 0 && currentX < screen.width) {
              hoveredItem = item;
            }

            const isVisible = currentX + textWidth > -10 && currentX < screen.width + 10;
            if (isVisible) {
              if (isHovered && !unitickerButton.down) {
                $.ink([...color, 50]).box(currentX - 1, boxY + 1, textWidth + 2, boxHeight - 3);
                $.ink(color, 255).write(text, { x: currentX, y: textY }, undefined, undefined, false, tickerFont);
              } else {
                $.ink(color, tickerAlpha).write(text, { x: currentX, y: textY }, undefined, undefined, false, tickerFont);
              }
            }

            currentX += textWidth;

            const sepVisible = currentX + separatorWidth > -10 && currentX < screen.width + 10;
            if (sepVisible) {
              const blinkAlpha = 120 + Math.sin(motdFrame * 0.2) * 60;
              ink([180, 180, 200], blinkAlpha).write(separator, { x: currentX, y: textY }, undefined, undefined, false, tickerFont);
            }
            currentX += separatorWidth;
          });
        }

        unitickerHoveredItem = hoveredItem;
        unitickerButton.hoveredItem = hoveredItem;
      }
    } else {
      uniticker = null;
      unitickerButton = null;
      unitickerHoveredItem = null;
    }
    } // DEPRECATE_UNITICKER

    $.layer(1);

    // 📬 Mail. Sits above the media tab: an envelope if there's anything
    // in the box at all, with a red badge counting what's unread.
    if (MAIL_ON_CURTAIN && flairEnabled && mailCount?.total > 0) {
      const unread = mailCount.unread || 0;
      const w = 15;
      const h = 10;
      const label = unread > 0 ? `${unread}` : null;
      const badgeW = label ? label.length * 4 + 5 : 0;

      // Centre the whole cluster — envelope plus badge — not just the
      // envelope, or the badge's overhang drags it off the middle.
      const cluster = w + (label ? badgeW - 3 : 0);
      const ex = Math.floor((screen.width - cluster) / 2);
      const ey = gamesTop === null ? screen.height - 24 : gamesTop - 5 - h; // a clear row above the games button

      // A Button hit-tests through its Box, so hand it a real one — a plain
      // {x,y,w,h} has no `contains` and the tap falls through.
      const hit = { x: ex - 6, y: ey - 6, w: cluster + 12, h: h + 12 };
      mailBtn = mailBtn || new $.ui.Button(hit.x, hit.y, hit.w, hit.h);
      mailBtn.box = $.geo.Box.from(hit);
      curtain?.claim("mail", { x: ex, y: ey, w: cluster, h }, ["let's peek in the inbox", "you've got a mailbox\nin here"], "mail");

      const lit = unread > 0;
      const hot = mailBtn.over && !mailBtn.down;
      const pressed = mailBtn.down;

      const fill = pressed
        ? [0, 80, 100, 235]
        : lit
          ? hot
            ? [0, 150, 175, 230]
            : [0, 120, 140, 210]
          : hot
            ? [40, 46, 58, 205]
            : [26, 30, 38, 170];

      const edge = pressed
        ? [210, 255, 255]
        : lit
          ? hot
            ? [200, 255, 255]
            : [120, 255, 255]
          : hot
            ? [150, 162, 186]
            : [80, 88, 104];

      $.ink(fill).box(ex, ey, w, h);
      $.ink(edge).box(ex, ey, w, h, "outline");
      $.ink(lit || hot ? [190, 255, 255] : [60, 66, 80]);
      $.line(ex, ey, ex + (w >> 1), ey + (h >> 1));
      $.line(ex + w - 1, ey, ex + (w >> 1), ey + (h >> 1));

      if (label) {
        // MatrixChunky8 digits are 3×7 and sit at rows 0–6 of the cell, so
        // a 9-tall badge with the glyph at +2 left no room underneath.
        // 11 tall gives the number two clear pixels above and below.
        const bx = ex + w - 3;
        const by = ey - 5;
        const badgeH = 11;
        $.ink(hot ? [255, 60, 70] : [220, 30, 40]).box(bx, by, badgeW, badgeH);
        $.ink(hot ? [255, 180, 185] : [255, 120, 130]).box(bx, by, badgeW, badgeH, "outline");
        $.ink(255, 240, 240).write(
          label,
          { x: bx + 3, y: by + 2 },
          undefined,
          undefined,
          false,
          "MatrixChunky8",
        );
      }
    } else {
      mailBtn = undefined;
    }

  }
  if (showLoginCurtain || editingMargins) {
    if (showEntry) {
      const side = $.display?.raxCornerSize ?? Math.min(32, Math.floor(screen.width * .3), Math.floor(screen.height * .36));
      const x = screen.width - side, y = screen.height - side;
      if (!raxBtn || raxBtn.box.x !== x || raxBtn.box.y !== y || raxBtn.box.w !== side) {
        raxBtn ||= new $.ui.Button(x, y, side, side);
        raxBtn.box = $.geo.Box.from({ x, y, w: side, h: side });
        raxBtn.publishToDom($, "rax-entry");
      }
      curtain?.claim("rax", raxBtn.box, ["there's a world\nunder this paper", "meet me downstairs\nin rax"], "rax");
      const hot = !!raxBtn.over;
      if (hot !== !!raxHover) {
        if (hot) {
          try { $.sound.synth({ ui: true, type: "sine", tone: 1046.5, attack: 0.005, decay: 0.85, duration: 0.05, volume: 0.12 }); } catch {}
        }
        raxHover = hot;
        $.send({ type: "rax:sheet", content: { action: "near", value: hot ? 8 / 7 : 1 } });
      }
    }

    // 📦 Commit hash button - shows version status / update availability
    // Hide commits button when KidLisp button is active (they share the same screen area)
    // Also part of flair — hidden (along with the notepat button) when flair is off.
    if (flairEnabled && versionInfo?.deployed) {
      const commitText = versionInfo.running || versionInfo.deployed;
      const commit = versionInfo.commit?.hash === commitText ? versionInfo.commit : recentCommits.find(c => c.hash === commitText && c.date);
      // Create button using TextButtonSmall (MatrixChunky8 font) in the top-right
      const buttonY = 6 + safeTop;
      if (!commitBtn) {
        commitBtn = new $.ui.TextButtonSmall(commitText, { center: "x", y: buttonY, screen });
      } else {
        commitBtn.reposition({ center: "x", y: buttonY, screen }, commitText);
        commitBtn.btn.disabled = false;
      }
      const cBox = commitBtn.btn.box;
      cBox.w = updating ? updateSlotWidth : badgeWidth(commitText);
      cBox.h = badgeHeight;
      cBox.x = screen.width - cBox.w - 6;
      const slot = curtain ? placeMarker(screen.width, screen.height, cBox, curtain.taken) : cBox;
      commitBtn.btn.disabled = !slot || updating;
      if (slot) {
        cBox.x = slot.x;
        cBox.y = slot.y;
        curtain?.claim("commit", cBox, ["want to see what changed?", "peek under the hood\nat the latest edits"], "changes");
        if (updating) {
          releaseSlot = { x: cBox.x, y: cBox.y, w: cBox.w, h: cBox.h };
        } else {
          drawReleaseBadge({ text: commitText, commit, time: performance.now(), dark: darkPaper,
            behind: versionInfo.status === "behind", hover: commitBtn.btn.over && !commitBtn.btn.down },
            (x, y, w, h, color) => $.ink(color >> 16, color >> 8 & 255, color & 255).box(cBox.x + x, cBox.y + y, w, h, "fill"));
          $.needsPaint?.();
        }
      }
      versionCommit = versionInfo.deployed;
    } else {
      if (commitBtn) commitBtn.btn.disabled = true;
      commitBtn = null;
      if (notepatBtn) notepatBtn.btn.disabled = true;
      notepatBtn = null;
      versionCommit = null;
    }

    if (MacOS && Website && mouseSeen && !macAppTaken && showLoginCurtain && flairEnabled && !net.iframe) {
      macAppBtn ||= new $.ui.TextButtonSmall("get apps");
      const mBox = macAppBtn.btn.box;
      const badge = commitBtn?.btn.box;
      mBox.w = badgeWidth(macAppBtn.txt) + 10;
      mBox.x = (badge ? badge.x - 3 : screen.width - 6) - mBox.w;
      mBox.y = badge ? badge.y : 6 + safeTop;
      // The ticker has priority. Never float the link into another row.
      const slot = placeMarker(screen.width, screen.height, mBox, curtain?.taken || []);
      macAppBtn.btn.disabled = !slot || slot.x !== mBox.x || slot.y !== mBox.y;
      if (!macAppBtn.btn.disabled) {
        curtain?.claim("mac-app", mBox, ["get the apps", "want me in your dock?"], "apps");
        const { x, y, w, h } = mBox;
        const hot = macAppBtn.btn.over || macAppBtn.btn.down;
        const paper = hot ? [255, 170, 215] : darkPaper ? [66, 32, 67] : [255, 219, 238];
        const light = darkPaper && !hot;
        const pill = (inset, color) => {
          $.ink(...color).box(x + 3, y + inset, w - 6, h - 2 * inset, "fill")
            .box(x + 1 + inset, y + 1 + inset, w - 2 - 2 * inset, h - 2 - 2 * inset, "fill")
            .box(x + inset, y + 3, w - 2 * inset, h - 6, "fill");
        };
        pill(0, light ? [191, 109, 168] : [145, 37, 94]);
        pill(1, paper);
        const top = y + (macAppBtn.btn.down ? 1 : 0);
        // Keep a pixel of pink between the apple and the border on every side.
        $.ink(...(light ? [255, 230, 247] : [71, 16, 57]));
        const apple = [
          0b000010,
          0b000100,
          0b011011,
          0b111110,
          0b111100,
          0b111111,
          0b011010,
        ];
        for (let row = 0; row < apple.length; row++) {
          for (let col = 0; col < 6; col++) {
            if (apple[row] & (32 >> col)) $.box(x + 3 + col, y + 2 + row, 1, 1, "fill");
          }
        }
        let left = x + 11;
        for (const ch of macAppBtn.txt) {
          const [width, height, dx, dy, advance, rows] = badgeGlyphs[ch];
          for (let row = 0; row < height; row++) {
            for (let col = 0; col < width; col++) {
              if (rows[row] & (128 >> col)) $.box(left + dx + col, top + 9 - height - dy + row, 1, 1, "fill");
            }
          }
          left += advance;
        }
      }
    } else if (macAppBtn) {
      macAppBtn.btn.disabled = true;
    }

  }
  if (showLoginCurtain) {
    // MOTD (Mood of the Day) - show above login/signup buttons with animation
    // Disabled in critical funding mode (marquee replaces it in uniticker area)
    /*
    if (motd && !isCriticalFunding && screen.height >= 180) {
      motdBylineHandleBox = null;
      // Subtle sway (up and down)
      const swayY = Math.sin(motdFrame * 0.05) * 2; // 2 pixel sway range

      // Parse MOTD for interactive elements (handles, URLs, prompts, etc.)
      // In CRITICAL funding mode, toggle languages every 1.5 seconds
      let displayMotd = motd;
      const langPhase = Math.floor(Date.now() / 1500) % 2; // Toggle every 1.5s

      // Color schemes: EN = red/orange, DA = cyan/blue
      const enColors = ["red", "255,100,50", "yellow", "orange"];
      const daColors = ["cyan", "0,150,255", "white", "lime"];

      // Small screen mode: 3 lines, moved up
      const isSmallScreen = screen.width < 160;
      const lineSpacing = 10;

      if (isCriticalFunding && isSmallScreen) {
        // 3-line layout for small screens
        const line1EN = "SERVERS SUSPENDED";
        const line1DA = "SERVERE SUSPENDERET";
        const line2EN = "BY DIGITALOCEAN";
        const line2DA = "AF DIGITALOCEAN";
        const line3EN = "ENTER 'give' TO HELP";
        const line3DA = "SKRIV 'give' FOR HJAELP";

        const lines = langPhase === 0
          ? [line1EN, line2EN, line3EN]
          : [line1DA, line2DA, line3DA];

        const colors = langPhase === 0 ? enColors : daColors;

        // Move up more for 3 lines
        const baseY = screen.height / 2 - 58 + swayY;

        for (let lineIdx = 0; lineIdx < lines.length; lineIdx++) {
          const line = lines[lineIdx];
          let coloredLine = "";
          for (let i = 0; i < line.length; i++) {
            const colorIndex = Math.floor((i + motdFrame * 0.15 + lineIdx * 3) % colors.length);
            const color = colors[colorIndex];
            coloredLine += `\\${color}\\${line[i]}`;
          }

          ink(pal.handleColor).write(
            coloredLine,
            { center: "x", y: Math.floor(baseY + lineIdx * lineSpacing) },
            [255, 50, 200, 24],
            screen.width - 8,
          );
        }

        $.needsPaint();
      } else if (isCriticalFunding) {
        // CRITICAL funding mode: Normal 2-line layout for larger screens
        const motdY = screen.height / 2 - 48 + swayY;

        displayMotd = langPhase === 0
          ? "SERVERS SUSPENDED BY DIGITALOCEAN"
          : "SERVERE SUSPENDERET AF DIGITALOCEAN";

      const motdElements = parseMessageElements(displayMotd);
      const hasLinks = motdElements.length > 0;

      let coloredText = "";
      const rainbowColors = ["pink", "cyan", "yellow", "lime", "orange", "magenta"];

      if (hasLinks) {
        // Use syntax highlighting for interactive elements
        coloredText = colorizeText(displayMotd, "white");
      } else {
        // Use color scheme matching the current language
        const line1Colors = langPhase === 0 ? enColors : daColors;
        for (let i = 0; i < displayMotd.length; i++) {
          const colorIndex = Math.floor((i + motdFrame * 0.15) % line1Colors.length);
          const color = line1Colors[colorIndex];
          coloredText += `\\${color}\\${displayMotd[i]}`;
        }
      }

      // Use wider text wrapping to prevent overlap
      const motdMaxWidth = Math.min(screen.width - 18, 200);

      // Determine alignment: left-align when book needs room on narrow screens
      let writePos;
      const leftMargin = 9;

      if (motdXOffset < 0 && screen.width < 400) {
        // Left-align on narrow screens when overlapping with book
        writePos = { x: leftMargin, y: Math.floor(motdY) };
      } else {
        // Center by default
        writePos = { center: "x", y: Math.floor(motdY) };
      }

      // Harsh shadow for MOTD (tight offset)
      const shadowOffset = 1;
      const shadowWritePos = writePos.x !== undefined
        ? { x: writePos.x + shadowOffset, y: (writePos.y || Math.floor(motdY)) + shadowOffset }
        : { center: "x", y: (writePos.y || Math.floor(motdY)) + shadowOffset };
      ink([0, 0, 0, 220]).write(
        displayMotd,
        shadowWritePos,
        undefined,
        motdMaxWidth,
      );

      ink(pal.handleColor).write(
        coloredText,
        writePos,
        [255, 50, 200, 24],
        motdMaxWidth,
      );

      // Add help line below MOTD (opposite language from line 1)
        const helpTextEN = "ENTER 'give' TO HELP";
        const helpTextDA = "SKRIV 'give' FOR HJAELP";
        const helpText = langPhase === 0 ? helpTextDA : helpTextEN;

        // Use opposite color scheme from line 1
        const line2Colors = langPhase === 0 ? daColors : enColors;

        // Build text with consistent language colors
        let coloredHelpText = "";
        for (let i = 0; i < helpText.length; i++) {
          const colorIndex = Math.floor((i + motdFrame * 0.15 + 5) % line2Colors.length);
          const color = line2Colors[colorIndex];
          coloredHelpText += `\\${color}\\${helpText[i]}`;
        }
        // Use same positioning logic as MOTD, but directly below (10px spacing)
        const helpWritePos = writePos.x !== undefined
          ? { x: writePos.x, y: (writePos.y || Math.floor(motdY)) + 10 }
          : { center: "x", y: (writePos.y || Math.floor(motdY)) + 10 };
        ink(pal.handleColor).write(
          coloredHelpText,
          helpWritePos,
          [255, 50, 200, 24],
          motdMaxWidth,
        );

      $.needsPaint();
      } else if (motd) {
        // Non-funding mode: normal MOTD display
        const motdY = screen.height / 2 - 48 + swayY;
        const motdElements = parseMessageElements(motd);
        const hasLinks = motdElements.length > 0;

        let coloredText = "";
        const rainbowColors = ["pink", "cyan", "yellow", "lime", "orange", "magenta"];

        if (hasLinks) {
          coloredText = colorizeText(motd, "white");
        } else {
          for (let i = 0; i < motd.length; i++) {
            const colorIndex = Math.floor((i + motdFrame * 0.1) % rainbowColors.length);
            const color = rainbowColors[colorIndex];
            coloredText += `\\${color}\\${motd[i]}`;
          }
        }

        const motdMaxWidth = Math.min(screen.width - 18, 200);
        let writePos;
        const leftMargin = 9;

        if (motdXOffset < 0 && screen.width < 400) {
          writePos = { x: leftMargin, y: Math.floor(motdY) };
        } else {
          writePos = { center: "x", y: Math.floor(motdY) };
        }

        // Harsh shadow for MOTD (tight offset)
        const shadowOffset = 1;
        const shadowWritePos = writePos.x !== undefined
          ? { x: writePos.x + shadowOffset, y: (writePos.y || Math.floor(motdY)) + shadowOffset }
          : { center: "x", y: (writePos.y || Math.floor(motdY)) + shadowOffset };
        ink([0, 0, 0, 220]).write(
          motd,
          shadowWritePos,
          undefined,
          motdMaxWidth,
        );

        ink(pal.handleColor).write(
          coloredText,
          writePos,
          [255, 50, 200, 24],
          motdMaxWidth,
        );

        if (motdByHandle) {
          const motdCharWidth = 6;
          const motdLineHeight = 10;
          const motdLines = Math.ceil((motd.length * motdCharWidth) / motdMaxWidth);
          const bylineY = (writePos.y || Math.floor(motdY)) + (motdLines * motdLineHeight) + 4;
          const bylinePrefix = "mood of the day from ";
          const bylineText = `${bylinePrefix}${motdByHandle}`;
          const bylineTextWidth = $.text.box(bylineText, undefined, undefined, undefined, undefined, "MatrixChunky8").box.width;
          const bylineBaseX = writePos.x !== undefined
            ? writePos.x
            : Math.floor((screen.width - Math.min(bylineTextWidth, motdMaxWidth)) / 2);

          // Harsh shadow for byline
          ink([0, 0, 0, 220]).write(
            bylineText,
            { x: bylineBaseX + 1, y: bylineY + 1, noFunding: true },
            undefined,
            undefined,
            false,
            "MatrixChunky8"
          );

          const prefixWidth = $.text.box(bylinePrefix, undefined, undefined, undefined, undefined, "MatrixChunky8").box.width;
          const handleWidth = $.text.box(motdByHandle, undefined, undefined, undefined, undefined, "MatrixChunky8").box.width;
          motdBylineHandleBox = {
            x: bylineBaseX + prefixWidth,
            y: bylineY,
            w: handleWidth,
            h: 8,
          };

          const handleColor = motdBylineHandleHover ? [150, 190, 255, 230] : [120, 160, 255, 200];
          ink([220, 220, 220, 170]).write(
            bylinePrefix,
            { x: bylineBaseX, y: bylineY, noFunding: true },
            undefined,
            undefined,
            false,
            "MatrixChunky8"
          );
          ink(handleColor).write(
            motdByHandle,
            { x: bylineBaseX + prefixWidth, y: bylineY, noFunding: true },
            undefined,
            undefined,
            false,
            "MatrixChunky8"
          );
        } else {
          motdBylineHandleBox = null;
          motdBylineHandleHover = false;
        }

        $.needsPaint();
      }
    }
    */
    motdBylineHandleBox = null;
    motdBylineHandleHover = false;


  }

  // 🎹 Non-default theme unfocused visual cues (serious / neo)
  if (theme !== "default" && !$.system.prompt.input.canType) {
    const input = $.system.prompt.input;
    const isDark = darkPaper;
    const fg = isDark ? [255, 255, 255] : [0, 0, 0];

    if (input?.prompt) {
      const cursorPos = input.prompt.pos(undefined, true);

      if (cursorPos && cursorPos.x !== undefined && cursorPos.y !== undefined) {
        $.layer(3);

        // Dim blinking cursor
        const blinkAlpha = Math.floor(Math.sin(motdFrame * 0.08) * 40 + 50); // 10-90
        ink(...fg, blinkAlpha).box(cursorPos.x, cursorPos.y, cursorPos.w, cursorPos.h, "inline");

        // Subtle border around cursor
        const borderAlpha = Math.floor(Math.sin(motdFrame * 0.06) * 20 + 30); // 10-50
        ink(...fg, borderAlpha)
          .box(cursorPos.x - 1, cursorPos.y - 1, cursorPos.w + 2, 1) // top
          .box(cursorPos.x - 1, cursorPos.y + cursorPos.h, cursorPos.w + 2, 1) // bottom
          .box(cursorPos.x - 1, cursorPos.y, 1, cursorPos.h) // left
          .box(cursorPos.x + cursorPos.w, cursorPos.y, 1, cursorPos.h); // right

        $.layer(1);
      }

      // Faded last-typed text
      if (input.text && input.text.length > 0) {
        const fadedAlpha = Math.floor(Math.sin(motdFrame * 0.04) * 15 + 25); // 10-40
        ink(...fg, fadedAlpha).write(input.text, {
          x: input.prompt.left,
          y: input.prompt.top,
          size: input.prompt.scale,
        });
      }
    }
  }

  // Paint UI Buttons
  //if (!net.iframe) {

  // what we actually want for login and signup is pal.signup / pal.login
  // currently gives an error, I think because of paint (works fine with ink)
  if (!net.sandboxed) {
    if (login && !login.btn.disabled) {
      curtain?.claim("login", login.btn.box, "log in to your handle", "login");
      login.paint(
        $,
        darkPaper ? scheme.dark.login : scheme.light.login,
        darkPaper ? scheme.dark.loginDown : scheme.light.loginDown, // downScheme (pressed)
        undefined, // disabledScheme (use default)
        darkPaper ? scheme.dark.loginRollover : scheme.light.loginRollover  // rolloverScheme (hover)
      );
    }
  }

  if (!net.iframe) {
    if (signup && !signup.btn.disabled) {
      curtain?.claim("signup", signup.btn.box, ["what should I call you?\npick a handle here", "save a spot\nfor your @handle"], "signup");
      signup.paint(
        $,
        darkPaper ? scheme.dark.signup : scheme.light.signup,
        undefined, // hoverScheme (use default)
        undefined, // disabledScheme (use default)
        darkPaper ? scheme.dark.signupRollover : scheme.light.signupRollover
      );
    }
  }
  if (!hideFooter && profile && !profile.btn.disabled) {
    const pos = welcomePos(screen);
    // Set the handle slightly lower while keeping its left edge above the glass corner.
    pos.bottom += onIPhone && profileAction === "profile" ? Math.max(0, safeBottom - 4) : safeBottom;
    // While typing, the handle rises only over a Copy or Paste button that is drawn there; with neither (a
    // desktop keyboard, nothing to copy yet) it stays put in the corner (2026-12-10, @jeffrey: "when tapping
    // prompt.mjs curtain to unlock it the handle moves up … can it stay on bottom left … and not add margin?").
    const input = $.system.prompt.input;
    const drawn = (b) => (b && !b.btn.disabled && !input.poe ? b.btn.box.h : 0);
    const under = editingMargins ? Math.max(drawn(input.paste), drawn(input.copy)) : 0;
    if (under) pos.bottom += under + 4;
    profile.reposition(pos);
    if (
      profileAction === "resend-verification" ||
      profileAction === "set-handle"
    ) {
      const verified = profileAction === "set-handle";
      const message = verified
        ? "Email verified!"
        : "Awaiting email verification" + ellipsisTicker.text(help.repeat);

      if (curtain) {
        const size = $.text.box(message, undefined, screen.width - 16).box;
        curtain.claim("verification", { x: Math.floor((screen.width - size.width) / 2), y: Math.floor(screen.height / 2 - 48), w: size.width + 1, h: size.height + 1 });
      }
      ink("black", 128).write(
        message,
        {
          center: "x",
          x: screen.width / 2 + 1,
          y: screen.height / 2 - 48 + 1,
        },
        undefined,
        screen.width - 16,
      );

      ink(verified ? "lime" : "yellow").write(
        message,
        { center: "x", y: screen.height / 2 - 48 },
        undefined,
        screen.width - 16,
      );
    }
    // The handle stands bare in the corner (2026-11-03): no box, the text
    // alone, brighter under the pointer. A zero-alpha fill and outline draw
    // nothing. Create handle / resend keep their box as a call to action.
    const profileScheme = darkPaper ? scheme.dark.profile : scheme.light.profile;
    const profileRollover = darkPaper ? scheme.dark.profileRollover : scheme.light.profileRollover;
    const bareHandle = (base) => [[0, 0, 0, 0], [0, 0, 0, 0], base[2]];
    // Held down, the outline alone comes back around the letters.
    const heldHandle = (base) => [[0, 0, 0, 0], base[1], base[2]];
    if (profileAction === "profile") {
      // A shadow under every letter for contrast against the curtain: the
      // label's own colour codes, each darkened to a quarter, drawn a pixel
      // down and right (the button's text sits 4 px in from its box).
      // By day (2026-11-10) a dark shadow fills the counters of small
      // letters (an "e" went solid), and the handle's pale colours sink into
      // light paper: there each letter is inked down to a dark tone of its
      // own hue, over a pale emboss a pixel down and right.
      const day = !darkPaper;
      const retone = (txt, f) => txt.replace(/\\(\d+),(\d+),(\d+)\\/g, (m, r, g, b) => `\\${f([+r, +g, +b]).join(",")}\\`);
      const inked = (c) => {
        const l = 0.299 * c[0] + 0.587 * c[1] + 0.114 * c[2];
        const k = l > 84 ? 84 / l : 1;
        return c.map((v, i) => (i < 3 ? Math.round(v * k) : v));
      };
      const under = day ? (c) => c.map((v, i) => (i < 3 ? 255 - ((255 - v) >> 3) : v)) : (c) => c.map((v, i) => (i < 3 ? v >> 2 : v));
      const dayBase = (base) => (day ? [base[0], base[1], inked(base[2]), base[3]] : base);
      if (profile) {
        $.ink(under(profileScheme[2])).write(retone(profile.txt, under), { x: profile.btn.box.x + 5, y: profile.btn.box.y + 5 });
      }
      const label = profile?.txt;
      if (profile && day) profile.txt = retone(label, inked);
      profile?.paint($, bareHandle(dayBase(profileScheme)), heldHandle(dayBase(profileRollover)), undefined, bareHandle(dayBase(profileRollover)));
      if (profile && day) profile.txt = label;
      if (profile.btn.over && !profile.btn.down) {
        const { x, y, w, h } = profile.btn.box;
        $.ink(dayBase(profileRollover)[2]).box(x + 4, y + h - 3, w - 8, 1);
      }
    } else {
      profile?.paint(
        $,
        profileScheme,
        undefined, // hoverScheme (use default)
        undefined, // disabledScheme (use default)
        profileRollover
      );
    }

    const profileGuide = profileAction === "profile" ? ["your @handle is an address", "this one's your corner\nof the computer"]
      : profileAction === "set-handle" ? "pick your handle" : "check your email";
    curtain?.claim("profile", profile.btn.box, profileGuide, profileAction === "profile" ? "me" : profileAction === "set-handle" ? "handle" : undefined);
    // 🤖 An agent linked to this handle stands after it, in the prompt's own pixels (lib/agent-mark.mjs).
    agentsLinked = linkAgents(profile && profileAction === "profile" ? $.handle?.() : null);
    if (profile && agentsLinked) {
      const at = profile.btn.box;
      const x = at.x + at.w + 2, y = at.y + Math.max(0, Math.floor((at.h - AGENT_MARK.h) / 2));
      drawAgentMark($, x, y);
      curtain?.claim("agents", { x, y, ...AGENT_MARK }, "an agent is linked to your handle");
    }

    // ꜩ Tezos wallet button (positioned to the right of handle button)
    if (tezosWalletAddress && profile) {
      // Format balance
      const balanceText = tezosWalletBalance !== null
        ? `${tezosWalletBalance.toFixed(2)}`
        : "...";

      // Build button text (space for ꜩ symbol drawn separately)
      const btnTextWithSymbol = "  " + balanceText; // 2 spaces for the ꜩ symbol

      // Position to the right of profile button with a gap
      const gap = 6 + (agentsLinked ? AGENT_MARK.w + 3 : 0); // Gap between handle and wallet buttons (and room for the linked-agent mark)
      const profileBox = profile.btn.box;
      const walletBtnY = profileBox.y; // Same Y as profile button

      // Create or update wallet button (positioned temporarily, will adjust X after)
      if (!walletBtn) {
        walletBtn = new $.ui.TextButton(btnTextWithSymbol, {
          x: 0, y: walletBtnY, screen
        });
      } else {
        walletBtn.reposition({ x: 0, y: walletBtnY, screen }, btnTextWithSymbol);
      }

      // Calculate combined width and center both buttons together
      const walletWidth = walletBtn.btn.box.w;
      const profileWidth = profileBox.w;
      const preferred = { x: profileBox.x + profileWidth + gap, y: walletBtnY, w: walletWidth, h: walletBtn.height };
      const slot = curtain ? placeMarker(screen.width, screen.height, preferred, curtain.taken) : preferred;
      walletBtn.btn.disabled = !slot;
      if (slot) {
        walletBtn.btn.box.x = slot.x;
        walletBtn.btn.box.y = slot.y;

        // Color schemes: [fill, outline, text, textBackground]
        const normalFill = [20, 50, 70];
        const hoverFill = [30, 80, 100];

        // Paint the wallet button with cyan theme
        curtain?.claim("wallet", walletBtn.btn.box, ["how much tez is aboard?", "your wallet's tucked in here"], "wallet");
        walletBtn?.paint($,
          [normalFill, [0, 150, 200], [0, 200, 255], normalFill],  // normal: textBg matches fill
          [hoverFill, [0, 200, 255], [255, 255, 255], hoverFill]   // hover: textBg matches fill
        );

        // Draw ꜩ symbol using unifont on top of button (aligned with button text)
        const tezSymbolX = walletBtn.btn.box.x + 3; // Inside button padding (left 1px)
        const tezSymbolY = walletBtn.btn.box.y + 3; // Align with button text (down 1px)
        const tezColor = walletBtn.btn.down ? [255, 255, 255] : [0, 200, 255];
        const tezBg = walletBtn.btn.down ? hoverFill : normalFill;
        ink(...tezColor).write("ꜩ", { x: tezSymbolX, y: tezSymbolY + TEZ_Y_ADJUST, bg: tezBg }, undefined, undefined, false, "unifont");
      }
    } else if (!tezosWalletAddress) {
      walletBtn = null; // Clear button when disconnected
    }
  }
  //}

  if (!making && !handleAutocomplete?.visible) paintWork($,engineering.current($),curtain);

  // The host can keep painting while a sheet has paused the prompt.
  // Give its badge the same reserved place as the commit button.
  if (updating || releaseLayoutKey) {
    const layout = updating ? { slot: releaseSlot, dark: darkPaper,
      regions: curtain?.taken.filter(r => r.id !== "commit").map(({x, y, w, h}) => ({x, y, w, h})) || [] } : null;
    const key = layout ? JSON.stringify(layout) : "";
    if (key !== releaseLayoutKey) {
      releaseLayoutKey = key;
      $.send({ type: "update:layout", content: layout });
    }
  }
  if (curtain && debugChart) {
    for (const { x, y, w, h } of curtain.taken) {
      $.ink(85, 195, 205, 100).box(x, y, w, h, "outline");
    }
  }
  if (!guideFlying) fairyAtGames = false;
  if (fairyEnabled && fairyHome) {
    $.layer(3);
    if (guideFlying) {
      guide().socket($, fairyHome);
      fairyAtGames = guide().paint($, curtain.taken, fairyHome) === "games";
    } else {
      // Leave an existing character legible if the cursor is moved back mid-flight.
      const input = $.system.prompt.input;
      const occupied = !!input.text?.[input.prompt.textPos()];
      if (!guide().recall($, fairyHome, occupied)) curtainAnimating = true; // Reveal the docked caret.
    }
    $.layer(1);
  } else if (fairyAway) guide().rest($);

  // 📏 Paint a measurement line in the center of the display.
  if (ruler) {
    $.ink(255, 0, 255, 127).line(
      screen.width / 2,
      0,
      screen.width / 2,
      screen.height,
    );
    if (screen.width % 2 === 0) {
      $.ink(255, 0, 255, 127).line(
        screen.width / 2 - 1,
        0,
        screen.width / 2 - 1,
        screen.height,
      );
    }
  }

  // 🏷️ Dev Mode indicator - TEMPORARILY DISABLED for debugging
  // TODO: Re-enable once black box source is identified

  let nextSuggestionBox;
  // 🔍 Paint the inline suggestion list directly under what's typed — only in
  // filter mode (a partial query). In history mode the arrows scrub history and
  // no list is shown.
  if (
    handleAutocomplete?.visible &&
    $.system.prompt.input?.canType &&
    inFilterMode($)
  ) {
    const prompt = $.system.prompt.input?.prompt;
    const caret = prompt?.pos?.(undefined, true); // current caret (for y/line)
    const lineStart = prompt?.pos?.({ x: 0, y: 0 }); // left edge of the text
    nextSuggestionBox = handleAutocomplete.paint(
      {
        ink,
        write: (t, opts, ...rest) => ink().write(t, opts, ...rest),
        box: (x, y, w, h, style) => ink().box(x, y, w, h, style),
        screen,
      },
      {
        x: lineStart?.x ?? caret?.x ?? 10,
        // The tooltip's line sits right under the caret; the list goes below it.
        y: (caret?.y ?? 10) + (tooltipLineShown ? 22 : 14),
        inline: true,
        rich: emojiRows($),
        paintSelectedIcon: fairyEnabled && !guide().isAway() ? guide().paintSelection : undefined,
      },
    );
  }

  // Keep the browser keyboard up when pressing a game row. Publish only the
  // game's bounds through the same nonvisual hitbox channel as the Rax button.
  if (nextSuggestionBox && singleLineEditor) {
    if (!suggestionBox || ["x", "y", "w", "h"].some(k => suggestionBox[k] !== nextSuggestionBox[k])) {
      suggestionBox = nextSuggestionBox;
      $.send({ type: "button:hitbox:add", content: { label: "prompt-suggestions", box: suggestionBox } });
    }
  } else if (suggestionBox) {
    suggestionBox = undefined;
    $.send({ type: "button:hitbox:remove", content: "prompt-suggestions" });
  }

  // 🧹 "Blank" button (fixed top-right, below char count, at 32+ chars)
  {
    const inp = $.system.prompt.input;
    if (inp?.canType && inp?.prompt && inp.text?.length >= 32) {
      const label = clearBtnConfirming ? "Blank?" : "Blank";
      const cw = 4; // MatrixChunky8 char width
      const ch = 7; // MatrixChunky8 char height
      const pad = 2;
      const bw = label.length * cw + pad * 2;
      const bh = ch + pad * 2;
      const bx = screen.width - bw - 2;
      const by = (inp.text.length / 256) > 0.7 ? 26 : 23;
      if (!clearBtn) {
        clearBtn = new $.ui.Button(bx, by, bw, bh);
      } else {
        clearBtn.box.x = bx;
        clearBtn.box.y = by;
        clearBtn.box.w = bw;
        clearBtn.box.h = bh;
        clearBtn.disabled = false;
      }
      $.layer(3);
      const down = clearBtn.down;
      const alpha = clearBtnConfirming ? 255 : down ? 255 : clearBtn.over ? 220 : 180;
      const bg = clearBtnConfirming
        ? [200, 30, 30, alpha]
        : down ? [180, 20, 20, alpha] : [160, 40, 40, alpha];
      const fg = [255, 255, 255, alpha];
      ink(...bg).box(bx, by, bw, bh, "fill");
      ink(...fg).write(label, { x: bx + pad, y: by + pad }, undefined, undefined, false, "MatrixChunky8");
      $.layer(1);
    } else if (clearBtn) {
      clearBtn.disabled = true;
    }
  }

  // Trigger a red or green screen flash with a timer.
  if (flashShow) {
    let color = firstActivation ? scheme.dark.block : flashColor;
    ink(color).box(0, 0, screen.width, screen.height);
    if (firstActivation) return true;
  }

  // 🪶 Poe — clear-as-event overlay + faint shortcut hints, drawn on top of
  // the text (this is the topmost draw in prompt's paint).
  if (theme === "poe") {
    const pp = darkPaper ? scheme.poe.dark : scheme.poe.light;
    const ac = pp.cursor || pp.text; // accent

    if (poeWipe) {
      const t = (performance.now() - poeWipe.start) / poeWipe.dur;
      if (t >= 1) {
        poeWipe = null;
        $.needsPaint();
      } else {
        if (poeWipe.style === "flash") {
          ink(ac[0], ac[1], ac[2], round(180 * (1 - t))).box(
            0, 0, screen.width, screen.height,
          );
        } else if (poeWipe.style === "wipe") {
          const y = round(t * screen.height); // paper sweeps top→bottom
          ink(...pp.background).box(0, 0, screen.width, y);
          ink(ac[0], ac[1], ac[2], 200).box(0, y - 2, screen.width, 2);
        } else {
          // dissolve — scattered accent flecks fading out
          const a = round(160 * (1 - t));
          const phase = floor(t * 40);
          for (let i = 0; i < 90; i += 1) {
            const x = (i * 73 + phase * 17) % screen.width;
            const yy = (i * 131 + phase * 29) % screen.height;
            ink(ac[0], ac[1], ac[2], a).box(x, yy, 2, 2);
          }
        }
        $.needsPaint(); // keep the animation advancing
      }
    }

    // Faint shortcut hints along the bottom edge.
    if ($.system.prompt?.input?.canType) {
      const style = POE_CLEAR_STYLES[poeClearStyle];
      const tx = pp.text;
      const alpha = poeHintFade > 0 ? 160 : 64;
      if (poeHintFade > 0) {
        poeHintFade = max(0, poeHintFade - 0.04);
        $.needsPaint();
      }
      ink(tx[0], tx[1], tx[2], alpha).write(
        `esc clear  ·  esc esc style: ${style}`,
        { center: "x", y: screen.height - 12 },
        undefined,
        undefined,
        false,
        "MatrixChunky8",
      );
    }
  }

  // 💭 The little thinker — shown while the helper composes a reply.
  if ($.system.prompt?.thinking) paintThinkingGuy($);

  $.layer(0); // Return to the bottom layer.
  publishControls($, curtain);
  return false;
}

// 💭 A small character drawn entirely from primitives who ponders while the
// prompt's LLM helper is composing a reply. Eyes glance up, a brow raises, and
// a trail of thought-bubbles rises with cycling "…" dots.
function paintThinkingGuy($) {
  const { ink, screen, dark } = $;
  const paintCount = Number($.paintCount || 0n); // paintCount is a BigInt.
  const cx = floor(screen.width / 2);
  const cy = floor(screen.height / 2);
  const r = 13; // Head radius.

  const bob = round(sin(paintCount / 18) * 2); // Gentle vertical bob.
  const hy = cy + bob;

  const stroke = dark ? [150, 200, 255] : [40, 90, 180];
  const fill = dark ? [20, 30, 60] : [220, 230, 255];

  // Head.
  ink(fill).circle(cx, hy, r, true);
  ink(stroke).circle(cx, hy, r, false);

  // Eyes — glancing up while pondering.
  ink(stroke).circle(cx - 5, hy - 3, 1, true);
  ink(stroke).circle(cx + 3, hy - 3, 1, true);

  // Quizzical brows.
  ink(stroke).line(cx - 8, hy - 7, cx - 2, hy - 8);
  ink(stroke).line(cx + 1, hy - 8, cx + 7, hy - 6);

  // Small pursed mouth, off to one side.
  ink(stroke).line(cx - 2, hy + 5, cx + 4, hy + 6);

  // Thought-bubbles rising up to the right, revealed in sequence.
  const step = floor(paintCount / 16) % 4; // 0..3
  const bubbles = [
    [cx + r + 1, hy - r + 4, 1],
    [cx + r + 6, hy - r - 2, 2],
    [cx + r + 14, hy - r - 11, 4],
  ];
  bubbles.forEach(([bx, by, br], i) => {
    if (step > i) {
      ink(fill).circle(bx, by, br, true);
      ink(stroke).circle(bx, by, br, false);
    }
  });

  // Cycling "…" inside the big cloud once it appears.
  if (step > 2) {
    const [bx, by] = bubbles[2];
    const lit = floor(paintCount / 10) % 4; // 0..3 dots lit
    for (let d = 0; d < 3; d++) {
      if (d < lit) ink(stroke).box(bx - 2 + d * 2, by, 1, 1);
    }
  }

  $.needsPaint(); // Keep the animation ticking while thinking.
}

const caretDrips = []; // Beads dripping from the curtain caret's bottom edge.
let caretDripAt = 0;
let caretFill = 0, caretFillAt = 0, caretOrder = null; // Hover fill of the curtain caret.
let caretRect = null; // Where the curtain caret was last drawn, for the focus burst.
const caretBurst = [];
let caretBurstAt = 0;
let curtainPressAt = 0; // A press on the bare curtain, charging the caret.
let fairyIdleSince = null;
let curtainAnimating = false; // The curtain caret drew this paint: keep frames coming.
// 🖼️ The painting under the prompt, already veiled, kept between frames.
// While you type nothing under the text moves, yet every frame used to wipe
// the screen, paste the painting and blend the input's half-opaque background
// over all of it — that blend was the worker's hottest loop (2026-11-08).
// For a painting that fills the screen the three passes are made once, into
// one bitmap, and each frame copies it in; the input then skips its own box.
let veilCache = null; // { key, of, ofPixels, buf, bufPixels, bitmap }
function paintVeiledBackdrop($, pal) {
  if (promptAway) return false; // A frame after `leave` must not build the cache again.
  const np = $.system.nopaint;
  const under = $.system.painting;
  const { screen } = $;
  if (!np || !under?.pixels) return false;
  const tx = np.translation?.x || 0, ty = np.translation?.y || 0;
  if (tx !== 0 || ty !== 0 || screen.width > under.width || screen.height > under.height) return false;
  const [r, g, b, a] = pal.background;
  const input = $.system.prompt.input;
  const glow = input.hoverGlow?.($); // The input's wash while the pointer is on it.
  const key = `${screen.width}x${screen.height}|${r},${g},${b},${a}|${glow ? glow.join(",") : ""}`;
  const c = veilCache;
  if (!c || c.key !== key || c.of !== under || c.ofPixels !== under.pixels || c.buf !== np.buffer || c.bufPixels !== np.buffer?.pixels || np.needsPresent) {
    np.needsPresent = false; // As present() would have.
    const bitmap = $.painting(screen.width, screen.height, (p) => {
      p.wipe(r, g, b, a);
      p.paste(under);
      if (np.buffer) p.paste(np.buffer);
      p.ink(r, g, b, a).box(0, 0, screen.width, screen.height);
      if (glow) p.ink(...glow).box(0, 0, screen.width, screen.height);
    });
    if (!bitmap?.pixels) return false;
    veilCache = { key, of: under, ofPixels: under.pixels, buf: np.buffer, bufPixels: np.buffer?.pixels, bitmap };
  }
  $.paste(veilCache.bitmap, 0, 0, 1, true); // One copy, no blending.
  input.backdropPainted = true;
  return true;
}
let caretPulse = 0;
let wasTyping = false;
const caretFold = []; // Motes folding back into the caret when the curtain returns.
let gamesBox = null; // The games button's touch target this frame.
let gamesDom = null; // That target as bios last heard it ("games-entry"), or null.
let raxHover = false; // The pointer is over the corner crosshair.
 // The last nearness told to the world.
let raxDarkSent; // The last theme told to the world: its room is dark or light with the prompt.

// ❄️ A few snowflakes on the prompt's backdrop, under the words. They ask for
// a slow frame rate of their own, so an idle prompt does not run at 60.
function paintPromptSnow($, dark) {
  if (theme !== "default" || !flairEnabled || !starsEnabled) return;
  paintSnowflakes($, dark ? [220, 232, 255] : [105, 135, 185]);
  wakePrompt($, SNOW_FRAME_MS);
}

// A soft glow around a box: every pixel within R of it, alpha falling off
// smoothly with its distance to the box, so corners come out round
// (2026-11-03: rectangular rings read as a boxy bevel).
function softGlow($, box, color, strength = 1, R = 9) {
  if (strength <= 0) return;
  $.layer(3);
  const x0 = Math.floor(box.x - R), y0 = Math.floor(box.y - R);
  const x1 = Math.ceil(box.x + box.w + R), y1 = Math.ceil(box.y + box.h + R);
  for (let y = y0; y < y1; y++)
    for (let x = x0; x < x1; x++) {
      const dx = Math.max(box.x - x - 0.5, 0, x + 0.5 - (box.x + box.w)), dy = Math.max(box.y - y - 0.5, 0, y + 0.5 - (box.y + box.h));
      if (!dx && !dy) continue; // never over the control itself
      const d = Math.hypot(dx, dy);
      if (d >= R) continue;
      const k = 1 - d / R;
      const a = Math.round(90 * strength * k * k);
      if (a > 1) $.ink(...color, a).plot(x, y);
    }
  $.layer(1);
}

// 🧮 Sim
function sim($) {
  engineering.tick($);
  if (liftTrip && liftPainted) {
    $.send({ type: "rax:sheet", content: { action: "caret-lifted", value: { trip: liftTrip, rect: caretRect, pixels: caretPixels } } });
    liftTrip = 0;
  }
  guide().sim($);
  // The curtain caret animates every frame while it is on screen.
  if (curtainAnimating) {
    curtainAnimating = false; // Set again by the next paint that draws it.
    $.needsPaint();
  }
  // 📬 Ask once whether there's mail waiting. `?count` is two counts, not the
  // whole inbox — the curtain only needs to know whether to draw the envelope.
  if (MAIL_ON_CURTAIN && mailCount === null && $.user) {
    mailCount = "asking";
    $.net
      .userRequest("GET", "/api/mail?count=1")
      .then((res) => {
        mailCount = res?.status === 200 ? res : { unread: 0, total: 0 };
        $.needsPaint();
      })
      .catch(() => (mailCount = { unread: 0, total: 0 }));
  }

  // 📦 Mirror the worker-global update poll into our local refs so the
  // existing commit-button + uniticker code keeps working unchanged.
  const u = $.system?.update;
  if (u) {
    if (u.versionInfo && versionInfo !== u.versionInfo) {
      versionInfo = u.versionInfo;
      $.needsPaint();
    }
    if (u.recentCommits && recentCommits !== u.recentCommits) {
      recentCommits = u.recentCommits;
      $.needsPaint();
    }
  }

  // 🎄 Handle pending autorun commands (from URL-based merry, etc.)
  if (pendingAutorun) {
    const { text } = pendingAutorun;
    pendingAutorun = null; // Clear immediately to prevent re-execution
    // Set text right before halt (may have been skipped in boot to avoid flash)
    $.system.prompt.input.text = text;
    halt($, text);
  }

  ellipsisTicker?.update($.clock?.time());
  progressTrick?.step();

  // 🔍 Sync autocomplete skipHistory and skipEnter flags with TextInput.
  // Arrows always drive the dropdown when it's open. Enter is only hijacked
  // once the user has arrowed into a row — typing + Enter still RUNS it.
  promptSound = $.sound;
  // Keep the dropdown's dots moving while results are still on their way.
  // Rows on their way in are told their beat here and painted as they draw.
  const acRevealing = handleAutocomplete?.tick();
  if (handleAutocomplete?.visible && (acRevealing || handleAutocomplete.loading || handleAutocomplete.streaming))
    $.needsPaint?.();
  if ($.system.prompt.input) {
    const ac = handleAutocomplete;
    const filter = inFilterMode($); // partial query → filter list owns arrows
    const acVisible = !!(ac?.visible && ac.items.length > 0);
    const acActive = filter && acVisible; // list is shown + captures arrows
    // Enter runs what's typed; only an arrowed-into row takes it over.
    const lockEnter = acActive && ac.navigated;
    // In filter mode the arrows drive the list, never history; when empty or on
    // an exact history match, history takes them back.
    $.system.prompt.input.skipHistory = filter;
    $.system.prompt.input.skipEnter = lockEnter;
  }

  // �🔷 Sync Tezos wallet state from bios (for restored sessions)
  const biosWallet = $.wallet?.get();
  if (biosWallet?.connected && !tezosWalletAddress) {
    // Wallet connected in bios but prompt doesn't know about it yet
    tezosWalletAddress = biosWallet.address;
    tezosWalletBalance = biosWallet.balance;
    tezosDomainName = biosWallet.domain;
    tezosNetwork = biosWallet.network || "mainnet";
    $.needsPaint();
  } else if (!biosWallet?.connected && tezosWalletAddress) {
    // Wallet disconnected in bios
    tezosWalletAddress = null;
    tezosWalletBalance = null;
    tezosDomainName = null;
    $.needsPaint();
  } else if (biosWallet?.connected && tezosWalletAddress) {
    // Both connected - sync balance/domain if updated
    if (biosWallet.balance !== tezosWalletBalance) {
      tezosWalletBalance = biosWallet.balance;
      $.needsPaint();
    }
    if (biosWallet.domain !== tezosDomainName) {
      tezosDomainName = biosWallet.domain;
      $.needsPaint();
    }
  }


  // Drive blinking animation for non-default theme unfocused cues
  if (theme !== "default" && !$.system.prompt.input.canType) {
    $.needsPaint();
  }

  const now = Date.now();
  if (theme === "default") {
    if (now - lastClockChatFetchAt > CLOCK_CHAT_REFRESH_MS) {
      fetchClockChatMessages();
    }
    if (now - lastContentFetchAt > CONTENT_REFRESH_MS) {
      fetchContentItems($);
    }
  }

  // A session that lands after boot with no fresh handle (the /handle fetch
  // failed, or the handle was already known, so `handle:received` never
  // comes) still clears the signed-out buttons: a signed-in user is never
  // offered Log in. 2026-12-03, the Mac app's handed login showed Log in
  // beside window.acUSER after the 120-frame boot safety net let the prompt
  // boot first.
  if ($.user && (login || signup) && !$.store["handle:received"]) {
    login = undefined;
    signup = undefined;
    // The profile is built just below once a handle is known (now, or when
    // a later `handle:received` lands). Not fetchUser here: on finding a
    // handle it jumps to chat to announce it, which is for a new handle.
    if ($.handle()) $.store["handle:received"] = true;
    $.needsPaint();
  }

  if ($.store["handle:received"]) {
    const hand = $.handle();
    profile = new $.ui.TextButton(hand, welcomePos($.screen));
    profile.stickyScrubbing = true; // Prevent drag-between-button behavior

    // Apply colored handle asynchronously (update in-place to avoid flicker)
    fetchHandleColors(hand, $).then((colors) => {
      if (colors) {
        profile.replaceLabel(colorizeHandle(hand, colors));
        $.needsPaint();
      }
    });

    // The session landed after boot: the logged-out buttons were built for a
    // user we did not know yet. Drop them (not just disable them) so nothing
    // in `activated` or `setTheme` can revive them beside the handle.
    login = undefined;
    signup = undefined;
    delete $.store["handle:received"];
    profileAction = "profile";
    // Match whatever curtain state the prompt is in right now.
    profile.btn.disabled = theme !== "default";
    $.needsPaint();
  }

  if ($.store["handle:failed"]) {
    delete $.store["handle:failed"];
    // A session from Rax can arrive after the welcome buttons were drawn.
    // Offer the same choice as a verified user who was present at boot.
    if (!profile && !$.handle() && $.user?.email_verified === true) {
      profileAction = "set-handle";
      profile = new $.ui.TextButton("Create handle", welcomePos($.screen));
      profile.stickyScrubbing = true;
      profile.btn.disabled = theme !== "default";
    }
    $.needsPaint();
  }

  if (flashPresent) flash.step();
}

// 🎪 Act
function act({
  event: e,
  api,
  needsPaint,
  net,
  screen,
  num,
  jump,
  system,
  painting,
  user,
  store,
  sound: { play, synth },
  send,
  handle,
  glaze,
  canShare,
  notice,
  ui,
}) {
  if (e.is("rax:caret:lift") || e.is("rax:caret:home")) {
    caretAway = e.is("rax:caret:lift");
    liftTrip = caretAway ? e.trip : 0;
    liftPainted = false;
    fairyIdleSince = performance.now();
    guide().rest({ send });
    needsPaint();
    return;
  }
  // ⌫ Backspaced out of rax: where you stood is typed here, ready to change.
  if (e.is("rax:words")) {
    const input = system.prompt.input, text = e.text;
    activated({ ...api, params: [text] }, true);
    input.text = text;
    input.addUserText(text);
    input.snap();
    input.runnable = input.canType = true;
    firstActivation = false;
    send({ type: "keyboard:text:replace", content: { text } });
    send({ type: "keyboard:unlock" });
    send({ type: "keyboard:open" });
    needsPaint();
    return;
  }
  if (e.is("focus") || e.is("aesthetic-parent:focused") || e.is("move") || e.is("touch") || e.is("draw") || e.is("lift") || e.is("scroll") || e.is("keyboard:down") || e.is("gamepad:down")) {
    fairyIdleSince = performance.now();
    if (guide().isAway()) needsPaint();
  }
  if (e.device === "mouse" && !mouseSeen) {
    mouseSeen = true;
    needsPaint();
  }
  if (e.is("dark-mode") || e.is("light-mode"))
    glaze({ on: promptGlazeEnabled, day: !api.dark, type: promptGlazeType });

  // 🎚️ A press on the bare curtain charges the caret before the release
  // opens the prompt: a soft rising tone now, the chime on the release.
  {
    const inp = system.prompt.input;
    const onButton = [login, signup, profile, commitBtn, macAppBtn, raxBtn].some((b) => {
      const box = b?.btn?.box || b?.box;
      return box && !b?.btn?.disabled && box.contains?.(e);
    });
    if (e.is("touch") && inp && !inp.canType && theme === "default" && !onButton) {
      curtainPressAt = performance.now();
      try {
        synth({ ui: true, type: "sine", tone: 392, attack: 0.02, decay: 0.9, duration: 0.22, volume: 0.22 });
        synth({ ui: true, type: "sine", tone: 587.33, attack: 0.12, decay: 0.9, duration: 0.24, volume: 0.12 });
      } catch {}
    }
    if (e.is("lift") || e.is("draw:cancel")) curtainPressAt = 0;
  }
  // Done is a transaction, not a background task. Prompt remains visible as
  // its progress surface but cannot accept edits or commands until upload
  // yields painting#CODE or reports a recoverable failure.
  if (paintingCompletionBusy) {
    send({ type: "keyboard:lock" });
    return;
  }
  // 🎞️ Rolodex: a predominantly-vertical drag on the focused prompt
  // scrubs command history pixel-by-pixel and stays where you let go
  // (the snap). Only engages past a threshold so taps / horizontal
  // gestures / text-selection are untouched, and never while a
  // completion dropdown is open. Mirrors the proven ticker-scrub idiom.
  {
    const inp = system.prompt.input;
    const canScrub =
      inp?.canType &&
      !handleAutocomplete?.visible &&
      !system.prompt.kidlispMode;

    if (canScrub && e.is("touch")) {
      histScrub = { startY: e.y, engaged: false };
    } else if (histScrub && e.is("draw")) {
      const dy = histScrub.startY - e.y;
      const dx = Math.abs((e.delta && e.delta.x) || 0);
      if (!histScrub.engaged && Math.abs(dy) > 14 && Math.abs(dy) > dx) {
        histScrub.engaged = true;
        histScrub.baseY = e.y;
        histScrub.startDepth = inp.historyDepth ?? -1;
        inp.beginHistoryScrub(); // async; scrub no-ops until snapshot ready
      }
      if (histScrub.engaged) {
        const depth =
          histScrub.startDepth + (histScrub.baseY - e.y) / 18; // px→entry
        inp.scrubHistoryTo(depth);
        needsPaint();
        return; // consume so drag doesn't also select text
      }
    } else if (histScrub && (e.is("lift") || e.is("up"))) {
      const wasEngaged = histScrub.engaged;
      if (wasEngaged) inp.endHistoryScrub();
      histScrub = null;
      if (wasEngaged) {
        needsPaint();
        return; // consume the release that ended a scrub
      }
    }
  }

  // Checks to clear prefilled 'email user@email.com' message
  // on signup.
  if (
    e.is("keyboard:close") &&
    resendVerificationText &&
    system.prompt.input.text === resendVerificationText
  ) {
    system.prompt.input.blank(); // Clear the prompt.
    resendVerificationText = undefined;
  }

  const isOverMotdHandle = motdBylineHandleBox &&
    e.x >= motdBylineHandleBox.x &&
    e.x <= motdBylineHandleBox.x + motdBylineHandleBox.w &&
    e.y >= motdBylineHandleBox.y &&
    e.y <= motdBylineHandleBox.y + motdBylineHandleBox.h;

  if (e.is("move") && motdBylineHandleBox) {
    if (isOverMotdHandle !== motdBylineHandleHover) {
      motdBylineHandleHover = isOverMotdHandle;
      needsPaint();
    }
  }

  if (e.is("lift") && motdByHandle && isOverMotdHandle) {
    pushSound();
    jump(motdByHandle);
    return;
  }

  // USB flash progress (Electron only) — update the OS timeline.
  if (e.is("usb:flash-progress") && packProgress) {
    const { stage, percent, message } = e;
    if (stage === "download") {
      advancePackStep(packProgress.timeline, 'download', message || `Downloading... ${percent || 0}%`);
    } else if (stage === "write") {
      advancePackStep(packProgress.timeline, 'write-usb', message || `Writing to USB... ${percent || 0}%`);
    } else if (stage === "eject") {
      advancePackStep(packProgress.timeline, 'eject', message || 'Ejecting...');
    }
    needsPaint();
  }

  // Via vscode extension.
  if (e.is("aesthetic-parent:focused")) {
    // Only clear text and reopen keyboard if the prompt isn't already active.
    // This prevents wiping user-typed text and canceling curtain toggles
    // when the VS Code panel regains focus from within.
    if (!system.prompt.input.canType) {
      system.prompt.input.text = "";
      send({ type: "keyboard:unlock" });
      send({ type: "keyboard:open" }); // Necessary for desktop.
    } else {
      // Keep mobile keyboard routing enabled when prompt already has focus.
      send({ type: "keyboard:unlock" });
    }
  }

  // 👱 Handle Callback
  if (e.is("handle:request:completed")) {
    console.log("Handle request completed:", profile);
    profile.btn.disabled = false;
  }

  // 📼 Taping
  if (e.is("microphone:connect:success")) {
    console.log("📼 Taping...");
    tapePromiseResolve?.();
  }

  if (e.is("microphone:connect:failure")) {
    console.warn("📼 🟡 Microphone failed to connect. Not taping.");
    // TODO: How to re-approve permission here in a cross-browser way?
    tapePromiseReject?.();
  }

  // 🔘 Buttons
  const downSound = () => {
    synth({
      ui: true,
      type: "sine",
      tone: 600,
      attack: 0.1,
      decay: 0.99,
      volume: 0.35, // Level with the rest of the prompt's sounds (2026-11-03).
      duration: 0.001,
    });
  };

  const pushSound = () => {
    synth({
      ui: true,
      type: "sine",
      tone: 800,
      attack: 0.1,
      decay: 0.99,
      volume: 0.35, // Level with the rest of the prompt's sounds (2026-11-03).
      duration: 0.005,
    });
  };

  const cancelSound = () => {
    synth({
      ui: true,
      tone: 200,
      beats: 0.1,
      attack: 0.01,
      decay: 0.5,
      volume: 0.15,
    });
  };

  const hoverSound = () => {
    synth({
      ui: true,
      type: "sine",
      tone: 1000,
      attack: 0.005,
      decay: 0.8,
      volume: 0.12,
      duration: 0.015,
    });
  };

  // 🎯 Rax's crosshair, bottom-right of the curtain: a tap sends it flying
  // to the centre, and bios drops the paper into the world once it lands.
  if (raxBtn) {
    raxBtn.act(e, {
      down: () => {
        system.prompt.input.backdropTouchOff = true; // So the lift won't lift the curtain.
        send({ type: "keyboard:lock" });
        downSound();
      },
      push: () => {
        pushSound();
        openRax(send);
      },
      cancel: () => cancelSound(),
    });
  }

  const hideFooter = editingOnIOS(system.prompt.input);
  const profileInteractive = !hideFooter && profile?.btn.disabled === false;
  const walletInteractive = !hideFooter && walletBtn?.btn.disabled === false;

  // 🎮 The games button: a press sinks it, and a lift on it opens `games`.
  // The door is told to the genre's telemetry (lib/games.mjs), so the play
  // that follows says it came from the prompt.
  const openGames = () => {
    try {
      synth({ ui: true, type: "sine", tone: 523.25, attack: 0.005, decay: 0.8, duration: 0.06, volume: 0.2 });
      setTimeout(() => { try { synth({ ui: true, type: "sine", tone: 659.25, attack: 0.005, decay: 0.85, duration: 0.06, volume: 0.2 }); } catch {} }, 55);
      setTimeout(() => { try { synth({ ui: true, type: "sine", tone: 783.99, attack: 0.005, decay: 0.9, duration: 0.14, volume: 0.2 }); } catch {} }, 110);
    } catch {}
    door("games", "prompt");
    jump("games");
  };
  {
    const inp = system.prompt.input;
    const onCurtain = theme === "default" && !inp?.canType && !inp?.text;
    // Tab drops straight into rax, as a tap on its crosshair does; Escape
    // in the world comes back (jeffrey, 2026-11-08).
    if (onCurtain && e.is("keyboard:down:tab") && raxBtn) {
      pushSound();
      openRax(send);
      return;
    }
    if (hideFooter) gamesPress = null;
    const onGames = !hideFooter && gamesBox && e.x >= gamesBox.x && e.x < gamesBox.x + gamesBox.w && e.y >= gamesBox.y && e.y < gamesBox.y + gamesBox.h;
    if (e.is("touch") && onGames && !raxBtn?.box?.contains(e)) {
      gamesPress = { x: e.x, y: e.y };
      inp.backdropTouchOff = true; // A press on the button is not one on the curtain.
      downSound();
      needsPaint();
      return;
    } else if (gamesPress && e.is("draw")) {
      if (Math.hypot(e.x - gamesPress.x, e.y - gamesPress.y) >= 10) gamesPress = null; // Dragged off: let go.
      needsPaint();
      return;
    } else if (gamesPress && e.is("lift")) {
      gamesPress = null;
      needsPaint();
      if (onGames) openGames();
      return;
    }
  }

  // The curtain contains several independently-rendered button types. Track
  // their visible hitboxes here so rollover audio fires once per entry instead
  // of once per draw event. Invisible ticker scrub regions stay silent.
  const curtainVisible =
    theme === "default" &&
    !system.prompt.input.canType &&
    !system.prompt.input.text &&
    ((!login?.btn.disabled && !profile) ||
      (!login && !profile?.btn.disabled));
  if (!curtainVisible) curtainHoverTarget = null;

  if (e.is("move")) {
    const curtainActions = curtainVisible
      ? [
          ["login", login?.btn],
          ["signup", signup?.btn],
          ["profile", profile?.btn],
          ["wallet", walletBtn?.btn],
          ["subscribers", subscribersBtn?.btn],
        ]
      : [];
    const nextHover =
      curtainActions.find(([, btn]) =>
        btn?.disabled === false && btn.box?.contains(e)
      )?.[0] || null;

    if (nextHover && nextHover !== curtainHoverTarget) hoverSound();
    curtainHoverTarget = nextHover;
  }

  // 🎮 Process button interactions (must be called early so state is ready for paint)
  if (!net.sandboxed) {
    if (login && !login.btn.disabled) {
      login.btn.act(e, {
        down: () => downSound(),
        push: () => {
          // The hosted sign-in page takes seconds to answer, and a web view
          // keeps showing this page until it does: say the tap was taken.
          const asked = login;
          if (asked.opening) return; // One tap is enough.
          pushSound();
          asked.opening = true;
          asked.replaceLabel("Opening...");
          positionWelcomeButtons(screen, net.iframe);
          needsPaint();
          setTimeout(() => {
            if (login !== asked) return;
            asked.opening = false;
            asked.replaceLabel(currentLang().login);
            positionWelcomeButtons(screen, net.iframe);
            needsPaint();
          }, 15000);
          net.login();
          // if (net.iframe) jump("login-wait");
        },
        cancel: () => cancelSound(),
      });
    }
  }

  if (!net.iframe) {
    if (signup && !signup.btn.disabled) {
      signup.btn.act(e, {
        down: () => downSound(),
        push: () => {
          pushSound();
          net.signup();
          // if (net.iframe) jump("signup-wait");
        },
        cancel: () => cancelSound(),
      });
    }
  }

  // End of button processing

  // 🎰 UNITICKER button handler (unified ticker)
  if (unitickerButton && !unitickerButton.disabled) {
    unitickerButton.act(e, {
      down: () => {
        downSound();
        if (uniticker) {
          uniticker.paused = true;
          unitickerButton.scrubStartX = e.x;
          unitickerButton.scrubInitialOffset = uniticker.getOffset();
          unitickerButton.hasScrubbed = false;
        }
        needsPaint();
      },
      scrub: () => {
        if (uniticker && e.x !== undefined && e.y !== undefined) {
          const scrubDelta = e.x - unitickerButton.scrubStartX;
          let newOffset = unitickerButton.scrubInitialOffset - scrubDelta;
          if (newOffset < 0) newOffset = newOffset * 0.3; // Elastic bounds

          uniticker.setOffset(newOffset);
          unitickerButton.hasScrubbed = Math.abs(scrubDelta) > 5;

          synth({
            ui: true,
            type: "sine",
            tone: 1200 + Math.abs(scrubDelta) * 2,
            attack: 0.005,
            decay: 0.9,
            volume: 0.08,
            duration: 0.01,
          });

          needsPaint();
        }
      },
      push: () => {
        if (!unitickerButton.hasScrubbed) pushSound();

        if (!unitickerButton.hasScrubbed && unitickerButton.hoveredItem) {
          const destination = unitickerButton.hoveredItem.code;
          system.prompt.input.text = destination;
          system.prompt.input.snap();
          jump(destination);
        } else if (uniticker) {
          uniticker.paused = false;
        }
        unitickerButton.hasScrubbed = false;
      },
      cancel: () => {
        cancelSound();
        if (uniticker) uniticker.paused = false;
        unitickerButton.hasScrubbed = false;
      },
    });
  }

  // (DEPRECATED) Chat ticker button
  if (chatTickerButton && !chatTickerButton.disabled) {
    chatTickerButton.act(e, {
      down: () => {
        downSound();
        if (chatTicker) {
          chatTicker.paused = true;
          chatTickerButton.scrubStartX = e.x;
          chatTickerButton.scrubInitialOffset = chatTicker.getOffset();
          chatTickerButton.hasScrubbed = false;
        }
        needsPaint();
      },
      scrub: (btn) => {
        if (chatTicker && e.x !== undefined && e.y !== undefined) {
          const scrubDelta = e.x - chatTickerButton.scrubStartX;
          let newOffset = chatTickerButton.scrubInitialOffset - scrubDelta;
          if (newOffset < 0) {
            newOffset = newOffset * 0.3;
          }
          chatTicker.setOffset(newOffset);
          chatTickerButton.hasScrubbed = Math.abs(scrubDelta) > 5;
          synth({
            ui: true,
            type: "sine",
            tone: 1200 + Math.abs(scrubDelta) * 2,
            attack: 0.005,
            decay: 0.9,
            volume: 0.08,
            duration: 0.01,
          });
          needsPaint();
        }
      },
      push: () => {
        if (!chatTickerButton.hasScrubbed) {
          pushSound();
        }
        if (!chatTickerButton.hasScrubbed) {
          jump("chat");
        } else {
          if (chatTicker) {
            chatTicker.paused = false;
          }
        }
        chatTickerButton.hasScrubbed = false;
      },
      cancel: () => {
        cancelSound();
        if (chatTicker) {
          chatTicker.paused = false;
        }
        chatTickerButton.hasScrubbed = false;
      },
    });
  }

  // (DEPRECATED - Now using uniticker) Clock chat ticker button
  if (clockChatTickerButton && !clockChatTickerButton.disabled) {
    clockChatTickerButton.act(e, {
      down: () => {
        downSound();
        if (clockChatTicker) {
          clockChatTicker.paused = true;
          clockChatTickerButton.scrubStartX = e.x;
          clockChatTickerButton.scrubInitialOffset = clockChatTicker.getOffset();
          clockChatTickerButton.hasScrubbed = false;
        }
        needsPaint();
      },
      scrub: (btn) => {
        if (clockChatTicker && e.x !== undefined && e.y !== undefined) {
          const scrubDelta = e.x - clockChatTickerButton.scrubStartX;
          let newOffset = clockChatTickerButton.scrubInitialOffset - scrubDelta;
          if (newOffset < 0) {
            newOffset = newOffset * 0.3;
          }
          clockChatTicker.setOffset(newOffset);
          clockChatTickerButton.hasScrubbed = Math.abs(scrubDelta) > 5;
          synth({
            ui: true,
            type: "sine",
            tone: 1200 + Math.abs(scrubDelta) * 2,
            attack: 0.005,
            decay: 0.9,
            volume: 0.08,
            duration: 0.01,
          });
          needsPaint();
        }
      },
      push: () => {
        if (!clockChatTickerButton.hasScrubbed) {
          pushSound();
        }
        if (!clockChatTickerButton.hasScrubbed) {
          jump("laer-klokken");
        } else {
          if (clockChatTicker) {
            clockChatTicker.paused = false;
          }
        }
        clockChatTickerButton.hasScrubbed = false;
      },
      cancel: () => {
        cancelSound();
        if (clockChatTicker) {
          clockChatTicker.paused = false;
        }
        clockChatTickerButton.hasScrubbed = false;
      },
    });
  }

  // Content ticker button (invisible, just for click interaction)
  if (contentTickerButton && !contentTickerButton.disabled) {
    contentTickerButton.act(e, {
      down: () => {
        downSound();
        if (contentTicker) {
          contentTicker.paused = true;
          contentTickerButton.scrubStartX = e.x;
          contentTickerButton.scrubInitialOffset = contentTicker.getOffset();
          contentTickerButton.hasScrubbed = false;
        }
        needsPaint();
      },
      scrub: (btn) => {
        if (contentTicker && e.x !== undefined && e.y !== undefined) {
          const scrubDelta = e.x - contentTickerButton.scrubStartX;
          let newOffset = contentTickerButton.scrubInitialOffset - scrubDelta;

          if (newOffset < 0) {
            newOffset = newOffset * 0.3; // Elastic effect
          }

          contentTicker.setOffset(newOffset);
          contentTickerButton.hasScrubbed = Math.abs(scrubDelta) > 5;

          synth({
            ui: true,
            type: "sine",
            tone: 1200 + Math.abs(scrubDelta) * 2,
            attack: 0.005,
            decay: 0.9,
            volume: 0.08,
            duration: 0.01,
          });

          needsPaint();
        }
      },
      push: () => {
        if (!contentTickerButton.hasScrubbed) {
          pushSound();
        }

        if (!contentTickerButton.hasScrubbed && contentItems.length > 0) {
          // Jump to hovered item if one was hovered, otherwise first item
          const targetIndex = contentTickerButton.hoveredItemIndex >= 0 ?
                              contentTickerButton.hoveredItemIndex : 0;
          const item = contentItems[targetIndex];
          
          let destination;
          if (item.type === 'painting') {
            // For paintings, check if it's an anon painting (no handle) or has a handle
            // Anon paintings: jump directly to painting#CODE
            // User paintings: use #CODE to trigger the lookup
            if (!item.handle || item.handle === 'undefined' || item.handle === 'null') {
              // Anon painting - jump directly to painting piece with code
              destination = `painting#${item.code}`;
            } else {
              // User painting with handle - use # prefix to trigger lookup
              destination = `#${item.code}`;
            }
          } else {
            const prefix = item.type === 'kidlisp' ? '$' : item.type === 'tape' ? '!' : '*';
            destination = `${prefix}${item.code}`;
          }

          // Set prompt input text to show what's loading (like typing and pressing enter)
          system.prompt.input.text = destination;

          // Move cursor to end of input (like after typing)
          system.prompt.input.snap();

          // Jump to the destination
          jump(destination);
        } else {
          if (contentTicker) {
            contentTicker.paused = false;
          }
        }
        contentTickerButton.hasScrubbed = false;
      },
      cancel: () => {
        cancelSound();
        if (contentTicker) {
          contentTicker.paused = false;
        }
        contentTickerButton.hasScrubbed = false;
      },
    });
  }

  // Rollover keyboard locking.
  // TODO: ^ Move the below events, above to rollover events.
  if (
    !system.prompt.input.canType &&
    e.is("draw") &&
    ((login?.btn.disabled === false && login?.btn.box.contains(e)) ||
      (signup?.btn.disabled === false && signup?.btn.box.contains(e)) ||
      (profileInteractive && profile.btn.box.contains(e)) ||
      (commitBtn?.btn.disabled === false && commitBtn?.btn.box.contains(e)) ||
      (macAppBtn?.btn.disabled === false && macAppBtn?.btn.box.contains(e)) ||
      (subscribersBtn?.btn.disabled === false && subscribersBtn?.btn.box.contains(e)) ||
      (notepatBtn?.btn.disabled === false && notepatBtn?.btn.box.contains(e)) ||
      (clearBtn?.disabled === false && clearBtn?.box.contains(e)) ||
      isOverMotdHandle)
  ) {
    send({ type: "keyboard:lock" });
  }

  if (
    //system.prompt.input.backdropTouchOff === false &&
    (e.is("touch") || e.is("lift")) &&
    ((login?.btn.disabled === false && login?.btn.box.contains(e)) ||
      (signup?.btn.disabled === false && signup?.btn.box.contains(e)) ||
      (commitBtn?.btn.disabled === false && commitBtn?.btn.box.contains(e)) ||
      (macAppBtn?.btn.disabled === false && macAppBtn?.btn.box.contains(e)) ||
      (notepatBtn?.btn.disabled === false && notepatBtn?.btn.box.contains(e)) ||
      (clearBtn?.disabled === false && clearBtn?.box.contains(e)) ||
      (subscribersBtn?.btn.disabled === false && subscribersBtn?.btn.box.contains(e)) ||
      (unitickerButton?.disabled === false && unitickerButton?.box.contains(e)) ||
      (chatTickerButton?.disabled === false && chatTickerButton?.box.contains(e)) ||
      (contentTickerButton?.disabled === false && contentTickerButton?.box.contains(e)) ||
      isOverMotdHandle ||
      (walletInteractive && walletBtn.btn.box.contains(e)) ||
      (profileInteractive &&
        profile.btn.box.contains(e) &&
        profileAction === "profile"))
  ) {
    send({ type: "keyboard:lock" });
    system.prompt.input.backdropTouchOff = true;
  }

  if (e.is("lift") || e.is("touch")) needsPaint(); // Get button changes to
  //                                           ^      paint on-demand.
  // 🚨 Idea: It would be nice to pass     ----^
  //          what needs to be painted
  //          so the knowledge can be
  //          used in the `paint` function
  //          to allow for manual optimizations. 23.06.20.00.30

  if (profileInteractive) {
    profile.btn.act(e, {
    hover: () => needsPaint(),
    leave: () => needsPaint(),
    down: () => {
      downSound();
      if (profileAction !== "profile") {
        //send({ type: "keyboard:enabled" }); // Enable keyboard flag.
        // send({ type: "keyboard:unlock" });
      }
    },
    push: () => {
      pushSound();
      if (profileAction === "resend-verification") {
        // notice("RESEND EMAIL?", ["yellow", "blue"]);
        const text = "email " + user.email;
        resendVerificationText = text;
        system.prompt.input.text = text;
        system.prompt.input.snap();
        system.prompt.input.runnable = true;
        firstActivation = false;
        send({ type: "keyboard:text:replace", content: { text } });
        // send({ type: "keyboard:unlock" });
        // send({ type: "keyboard:open" });
      } else if (profileAction === "profile") {
        jump(handle() || "profile");
      } else if (profileAction === "set-handle") {
        // The prompt is the one place a handle gets set: type it in here.
        notice("ENTER HANDLE", ["yellow", "blue"]);
        const text = "handle ";
        system.prompt.input.text = text;
        system.prompt.input.addUserText(text);
        system.prompt.input.snap();
        system.prompt.input.runnable = true;
        firstActivation = false;
        handleOnboarding = true;
        send({ type: "keyboard:text:replace", content: { text } });
      }
    },
    cancel: () => {
      cancelSound();

      if (profileAction !== "profile") {
        // send({ type: "keyboard:disabled" }); // Disable keyboard flag.
        send({ type: "keyboard:lock" });
        system.prompt.input.backdropTouchOff = true;
      }
    },
  });
  }


  // Homepage support invitation opens Give.
  if (subscribersBtn && !subscribersBtn.btn.disabled) {
    subscribersBtn.btn.act(e, {
      down: () => downSound(),
      push: () => {
        pushSound();
        jump("give?source=homepage");
      },
      cancel: () => cancelSound(),
    });
  }

  // 📬 Mail button — straight to the inbox.
  if (mailBtn) {
    mailBtn.act(e, {
      down: () => downSound(),
      push: () => {
        pushSound();
        jump("mail");
      },
      cancel: () => cancelSound(),
    });
  }

  // 📦 Commit button - flips to changes, whose matching badge flips back
  if (commitBtn && !commitBtn.btn.disabled) {
    commitBtn.btn.act(e, {
      down: () => downSound(),
      push: () => {
        pushSound();
        jump("changes");
      },
      cancel: () => cancelSound(),
    });
  }

  // 🖥️ Apps directory.
  if (macAppBtn && !macAppBtn.btn.disabled) {
    macAppBtn.btn.act(e, {
      down: () => downSound(),
      push: () => {
        pushSound();
        macAppTaken = true;
        store["prompt:mac-app"] = true;
        store.persist("prompt:mac-app");
        jump("apps");
      },
      cancel: () => cancelSound(),
    });
  }

  // 🎹 Notepat button - quick jump to notepat
  if (notepatBtn && !notepatBtn.btn.disabled) {
    notepatBtn.btn.act(e, {
      down: () => downSound(),
      push: () => {
        pushSound();
        jump("notepat");
      },
      cancel: () => cancelSound(),
    });
  }

  // 🔷 Tezos wallet button - navigate to wallet piece
  if (walletInteractive) {
    walletBtn.btn.act(e, {
      down: () => downSound(),
      push: () => {
        pushSound();
        jump("wallet");
      },
      cancel: () => cancelSound(),
    });
  }

  // 🖥️ Screen
  if (e.is("reframed")) {
    positionWelcomeButtons(screen, net.iframe);
    if (system.painting) {
      nopaint_adjust(api);
      system.nopaint.present(api);
    }
  }

  // ⌨️ Keyboard (Skip startup sound if a key is pressed or text is pasted.)
  if (e.is("keyboard:open")) {
    // Defensive unlock: avoid stale lock state that can block mobile key entry.
    send({ type: "keyboard:unlock" });
  }
  if (e.is("keyboard:open") && firstActivation && e.method !== "pointer") {
    firstActivation = false;
    // console.log("⌨️ First keyboard activation completed!");
  }

  // 🎹 Track keyboard key presses for musical sound pitch/pan
  if (system.prompt.input.canType && e.name?.indexOf("keyboard:down:") === 0) {
    send({ type: "keyboard:unlock" });
  }
  if (e.name?.indexOf("keyboard:down:") === 0 && e.key?.length === 1) {
    lastPressedKey = e.key.toLowerCase();
  }

  // if (e.is("pasted:text")) firstActivation = false;

  // Whenever the text input is edited.
  if (
    e.is("prompt:text:replace") &&
    !firstActivation &&
    system.prompt.input.canType
  ) {
    if (!e.mute) {
      // 🎹 Apply notepat-style pitch and pan based on QWERTY layout
      const musicData = lastPressedKey ? QWERTY_MUSIC_MAP[lastPressedKey] : null;
      const baseVolume = 0.2 + (num.randInt(100) / 100) * 0.4;

      if (musicData) {
        const speed = semitoneToPlaybackRate(musicData.semitone);
        play(keyboardSfx, {
          ui: true,
          volume: baseVolume,
          speed: speed,
          pan: musicData.pan
        });
      } else {
        // Fallback for unmapped keys (numbers, punctuation, etc.)
        play(keyboardSfx, { ui: true, volume: baseVolume });
      }
    }

    // Compute autocompletions...
    activeCompletions.length = 0;
    if (e.text.length > 0) {
      keys(autocompletions).forEach((key) => {
        if (key.startsWith(e.text)) activeCompletions.push(key);
      });
      //  if (activeCompletions.length > 0)
      //  console.log("✍️ Completions:", activeCompletions);
    }

    if (
      (e.text === "dl" || e.text === "download") &&
      canShare &&
      store["painting"]
    ) {
      downloadPainting(api, defaultDownloadScale, true); // Trigger early download response, before the user enters.
    }
  }

  // A native action carries the identity of the painted control, never a command string.
  if (e.is("signal")) {
    for (const msg of e.signal) {
      if (msg.type === "prompt:editor") {
        singleLineEditor = msg.single === true;
        lastControls = "";
        needsPaint();
      } else if (msg.type === "prompt:focus") {
        focusedAction = paintedActions.has(msg.key) ? msg.key : undefined;
        needsPaint();
      }
    }
  }
  const native = e.is("signal") && e.signal.find(message => message.type === "prompt:action");
  if (native?.action === "press" && paintedActions.has(native.key)) {
    if (native.key === "games") { door("games", "prompt"); jump("games"); }
    else {
      const button = { login, signup, profile, wallet: walletBtn, mail: mailBtn, give: subscribersBtn,
        commit: commitBtn, "mac-app": macAppBtn, rax: raxBtn }[native.key];
      const target = button?.btn || button;
      if (target && !target.disabled) target.actions?.push?.();
    }
    needsPaint();
    return;
  }
  if (native?.action === "dismiss") {
    dismissedDraft = system.prompt.input.text;
    handleAutocomplete?.hide();
    needsPaint();
    return;
  }
  if (dismissedDraft === system.prompt.input.text &&
      (e.is("keyboard:down:arrowup") || e.is("keyboard:down:arrowdown"))) {
    dismissedDraft = undefined;
    needsPaint();
    return;
  }

  // 🔍 @handle autocomplete keyboard handling — only when the filter list owns
  // the arrows (partial query). In history mode the arrows fall through to the
  // TextInput's history scrub instead.
  if (
    inFilterMode(api) &&
    handleAutocomplete?.visible &&
    handleAutocomplete.items.length > 0
  ) {
    // Arrow up/down to navigate. Mark `navigated` so Enter completes/opens the
    // highlighted row (universal results otherwise let Enter run the command).
    if (e.is("keyboard:down:arrowup")) {
      handleAutocomplete.selectedIndex = handleAutocomplete.selectedIndex > 0
        ? handleAutocomplete.selectedIndex - 1
        : handleAutocomplete.items.length - 1;
      handleAutocomplete.navigated = true;
      needsPaint();
      return; // Consume event
    }
    if (e.is("keyboard:down:arrowdown")) {
      handleAutocomplete.selectedIndex = !singleLineEditor || handleAutocomplete.navigated
        ? (handleAutocomplete.selectedIndex + 1) % handleAutocomplete.items.length : 0;
      handleAutocomplete.navigated = true;
      needsPaint();
      return; // Consume event
    }
    if (native?.action === "choose" || (native?.action === "complete" && native.key)) {
      const at = handleAutocomplete.items.findIndex(row => keyForRow(row) === native.key);
      if (at < 0) return;
      handleAutocomplete.selectedIndex = at;
      handleAutocomplete.navigated = true;
    }
    // Enter runs the selected row after arrow navigation, or the typed command,
    // so short commands and prefixes ($co, @je, pai) never get autofilled.
    const completeKey =
      native?.action === "choose" || native?.action === "complete" ||
      e.is("keyboard:down:tab") ||
      (e.is("keyboard:down:enter") && handleAutocomplete.navigated);
    if (completeKey && handleAutocomplete.selected) {
      // Message rows (chat/mood) open full screen instead of completing text.
      if (openMessageFromSelection(api, handleAutocomplete.selected)) {
        needsPaint();
        return;
      }
      const cursorPos = system.prompt.input.prompt?.textPos?.() ?? system.prompt.input.text.length;
      const newText = handleAutocomplete.getCompletedText(system.prompt.input.text, cursorPos);
      // ⏎ Return always goes: it completes the highlighted row and runs it in
      // one stroke. Tab completes in place, with
      // a trailing space after @handles so a piece can follow.
      const going = native?.action === "choose" || e.is("keyboard:down:enter");
      const trail = !going && handleAutocomplete.activeTrigger === "@" &&
        handleAutocomplete.selected.kind !== "piece" ? " " : "";
      system.prompt.input.text = newText + trail;
      if (singleLineEditor) {
        system.prompt.input.addUserText(system.prompt.input.text);
        // A second Tab can leave the field after completion.
        if (!going) lastDraft = dismissedDraft = system.prompt.input.text;
      }
      system.prompt.input.snap();
      send({ type: "keyboard:text:replace", content: { text: system.prompt.input.text } });
      handleAutocomplete.hide();
      needsPaint();
      if (going && system.prompt.input.text.trim()) system.prompt.input.run(store);
      return; // Consume event
    }
    // Escape to dismiss
    if (e.is("keyboard:down:escape")) {
      handleAutocomplete.hide();
      needsPaint();
      return; // Consume event
    }
  }

  // 🔍 @handle autocomplete pointer/mouse handling (filter mode only)
  if (
    inFilterMode(api) &&
    handleAutocomplete?.visible &&
    handleAutocomplete.items.length > 0
  ) {
    const result = handleAutocomplete.handlePointer(e);
    if (result.clicked) {
      if (singleLineEditor && e.is("touch")) system.prompt.input.backdropTouchOff = true;
      // Message rows (chat/mood) open full screen instead of completing text.
      if (openMessageFromSelection(api, result.clicked)) {
        needsPaint();
        return;
      }
      // Item was clicked - complete with the clicked item
      const cursorPos = system.prompt.input.prompt?.textPos?.() ?? system.prompt.input.text.length;
      const newText = handleAutocomplete.getCompletedText(system.prompt.input.text, cursorPos);
      // Trailing space only after @handles (so you can keep typing a piece);
      // sigil codes ($cow / #pic / !tape) stay bare so Enter runs them.
      const trail = handleAutocomplete.activeTrigger === "@" && result.clicked.kind !== "piece" ? " " : "";
      system.prompt.input.text = newText + trail;
      if (singleLineEditor) {
        system.prompt.input.addUserText(system.prompt.input.text);
        lastDraft = dismissedDraft = system.prompt.input.text;
      }
      system.prompt.input.snap();
      send({ type: "keyboard:text:replace", content: { text: system.prompt.input.text } });
      handleAutocomplete.hide();
      needsPaint();
      return; // Consume event
    }
    if (result.consumed) {
      needsPaint(); // Update hover state
      return; // Consume event to prevent other interactions
    }
  }

  // 🪶 Poe mode — Escape clears the page as an event (sound + visual wipe).
  // On an already-empty page, Escape cycles the clear style instead, so the
  // whole gesture lives on one discoverable key.
  if (theme === "poe" && e.is("keyboard:down:escape")) {
    const inp = system.prompt.input;
    const hasText = (inp?.text || "").length > 0;
    if (hasText) {
      inp.blank?.("blink"); // clear text, keep the blinking caret alive
      const style = POE_CLEAR_STYLES[poeClearStyle];
      poeWipe = { style, start: performance.now(), dur: 420 };
      poePlayClear(synth, style);
    } else {
      poeClearStyle = (poeClearStyle + 1) % POE_CLEAR_STYLES.length;
      const style = POE_CLEAR_STYLES[poeClearStyle];
      store["prompt:poeClear"] = style;
      store.persist?.("prompt:poeClear");
      poeWipe = { style, start: performance.now(), dur: 300 }; // preview
      poeHintFade = 1; // brighten the hint so the new style name pops
      poePlayClear(synth, style);
    }
    needsPaint();
    return; // consume
  }

  if (LEGACY_COMPLETION_LIST && e.is("keyboard:down:tab") && e.key === "Tab" && activeCompletions[0]) {
    // console.log("Tab completing:", activeCompletions[0]);
    // TODO: The text input object needs to be updated here also...
    system.prompt.input.text = activeCompletions[0];
    system.prompt.input.snap();
    send({
      type: "keyboard:text:replace",
      content: { text: system.prompt.input.text },
    });
  }

  function autocompleteChar() {
    const text = system.prompt.input.text;
    const completion = activeCompletions[0];
    if (completion && text !== completion) {
      const cursorX = system.prompt.input.prompt.cursor.x;
      system.prompt.input.text = completion.slice(0, cursorX + 1);
      system.prompt.input.snap();
      send({
        type: "keyboard:text:replace",
        content: { text: system.prompt.input.text },
      });
    }
  }

  if (e.is("keyboard:down:arrowright")) {
    if (system.prompt.input.prompt.textPos() === undefined) autocompleteChar();
  }

  if (e.is("textinput:shift-right:empty")) autocompleteChar();

  // if (e.is("keyboard:down") && e.key !== "Enter") {
  // console.log("down key...");
  // play(keyboardSfx, { volume: 0.2 + (num.randInt(100) / 100) * 0.4 });
  // }

  // 💾 Piece / disk loading
  if (e.is("load-error")) {
    // A "not found" (404/403) entry isn't an error — it falls through to the
    // LLM helper for a "did you mean…?" reply, so skip the red error blink.
    // Genuine load/compile failures in an existing piece still flash red.
    const msg = e.error?.message;
    const notFound = msg === "404" || msg === "403";
    if (!notFound) {
      makeFlash(api, false);
      flashColor = [255, 0, 0];
      if (MetaBrowser) api.system.prompt.input.canType = false;
    }
    needsPaint();
  }

  // 🧹 Blank button
  if (clearBtn && !clearBtn.disabled) {
    clearBtn.act(e, {
      down: () => {
        downSound();
        system.prompt.input.backdropTouchOff = true;
      },
      push: () => {
        if (clearBtnConfirming) {
          clearTimeout(clearBtnConfirmTimeout);
          clearBtnConfirming = false;
          pushSound();
          system.prompt.input.blank();
          send({ type: "keyboard:text:replace", content: { text: "" } });
          needsPaint();
        } else {
          clearBtnConfirming = true;
          notice("TAP BLANK TO CLEAR", ["red"]);
          clearBtnConfirmTimeout = setTimeout(() => {
            clearBtnConfirming = false;
            needsPaint();
          }, 2000);
          needsPaint();
        }
      },
      cancel: () => {
        cancelSound();
        system.prompt.input.backdropTouchOff = true;
      },
    });
  }
}

// 🥁 Beat
// function beat() {
//   // Runs once per metronomic BPM.
// }

// 👋 Leave
// function leave() {
//  // Runs once before the piece is unloaded.
// }

// 🖥️ Run When the Prompt is activated.
// Why a handle was refused, short enough for a notice.
function handleProblem(candidate, validated) {
  if (validated === "too long") return "MAX 16 CHARS";
  if (validated === "reserved") return "RESERVED";
  if (/[^a-z0-9._]/i.test(candidate)) return "A-Z 0-9 . _ ONLY";
  if (/^[._]|[._]$/.test(candidate)) return "NO . OR _ AT ENDS";
  return "NO DOUBLE . OR _";
}

function activated($, state) {
  $.system.prompt.input.hideDraftWhenInactive = theme === "default";
  // Clear any latent text when activating to prevent MOTD showing when focused
  // but only if we don't have params (which means we're not coming from backspace navigation)
  if (state === true && !$.params[0]) {
    $.system.prompt.input.text = "";
  }

  // Tapping the untouched `handle ` prefill blanks it; the word typed next
  // is taken as the handle (see halt).
  if (state === true && handleOnboarding) {
    const input = $.system.prompt.input;
    if (input.text.trim() === "handle") {
      input.clearUserText();
      input.text = "";
      input.runnable = false;
      $.send({ type: "keyboard:text:replace", content: { text: "" } });
    }
  }

  if (firstActivation) {
    $.sound.play(startupSfx, { ui: true }); // Play startup sound...
    flashColor = theme === "serious" ? ($.dark ? [255] : [0]) :
                 theme === "neo" ? ($.dark ? [0, 255, 0] : [0, 80, 0]) :
                 theme === "poe" ? ($.dark ? [11, 11, 14] : [244, 240, 232]) :
                 scheme.dark.block; // Trigger startup animation...
    makeFlash($, !$.params[0]);
  }
  // console.log(state, firstCommandSent)
  // if (state === false && firstCommandSent) return;
  setCurtainButtons(state || theme !== "default");
  if (chatTickerButton) chatTickerButton.disabled = state;
}

// Enable or disable the curtain's buttons. The profile button (a logged-in
// user) always wins over the login / signup pair, so a session that lands
// after boot can never show both sets at once.
function setCurtainButtons(disabled) {
  if (profile) {
    profile.btn.disabled = theme !== "default" || (disabled && profileAction !== "profile");
    if (login) login.btn.disabled = true;
    if (signup) signup.btn.disabled = true;
    return;
  }
  if (login) login.btn.disabled = disabled;
  if (signup) signup.btn.disabled = disabled;
}

// 💬 Receive each response in full.
function reply(text) {
  // firstCommandSent = true;
  // console.log("😀 Replied with:", text || "Halted?");
}

// 📰 Meta
function meta() {
  return {
    title: "Prompt",
    desc: "Enter anything to get started.",
  };
}

// 👋 Leave
function leave(api) {
  engineering.leave();
  cancelPaintingCommand();
  if (releaseLayoutKey) api?.send?.({ type: "update:layout", content: null });
  releaseLayoutKey = "";
  weatherRequest?.abort();
  weatherRequest = null;
  guide().rest(api);
  if (api?.send) raxBtn?.removeFromDom(api, "rax-entry");
  raxBtn = undefined;
  if (gamesDom) api?.send?.({ type: "button:hitbox:remove", content: "games-entry" });
  gamesDom = null;
  promptAway = true; // a word being drawn stays in the store for the way back
  making = null;
  motdController?.abort(); // Abort any motd update.
  agentsLinked = linkAgents(null);
  fairyAtGames = false;
  gamesReveal = 0;
  gamesPress = null;
  veilCache = null; // A loaded module is never freed: do not leave it holding three screens.
  motdCandidates = []; // Nor every mood it fetched.
}

export const nohud = true;

export {
  before,
  after,
  forgetful,
  halt,
  boot,
  paint,
  sim,
  act,
  activated,
  reply,
  receive,
  meta,
  leave,
};

// `prompt:character:<model>` — the suffix routes the not-found fallback reply
// through a specific model (see `ask.js`). gpt-4o gives smarter, current
// "did you mean…?" help than the old gpt-4o-mini default.
export const system = "prompt:character:gpt-4o"; // or "prompt:code"

// Prompt configuration overrides.
export const wrap = "word"; // or "char"
// Emoji draw as pixel glyphs and edit as one caret cell, as in Laklok.
export const layoutText = emojiDraftLayout;
export const scheme = {
  dark: {
    text: [255, 100],
    background: [34, 50, 112], // Blue night under the glaze.
    prompt: [255, 50, 150, 220],
    block: [255, 50, 150],
    highlight: [255, 100, 0],
    guideline: [0, 0, 255, 64],
    login: [[0, 0, 64], 255, 255, [0, 0, 64]], // Opaque over the world (2026-11-03).
    loginRollover: [[0, 100, 160], [120, 220, 255], [120, 220, 255], [0, 100, 160]], // Brighter blue glow on hover
    loginDown: [[0, 40, 120], [80, 160, 200], [255, 255, 255], [0, 40, 120]], // Pressed (darker blue, white text)
    signup: [[0, 64, 0], 255, 255, [0, 64, 0]],
    signupRollover: [[40, 100, 40], [100, 255, 100], [100, 255, 100], [40, 100, 40]], // Bright green glow
    profile: [[64, 0, 64], [255, 100, 255], [255, 100, 255], [64, 0, 64]], // Magenta base
    profileRollover: [[100, 40, 120], [255, 150, 255], [255, 150, 255], [100, 40, 120]], // Brighter magenta
    // Paste/Enter button rollover (used by TextInput)
    btnRollover: [80, 50, 120], // Purple tint fill
    btnRolloverTxt: [220, 180, 255], // Light purple text
    handleColor: [255, 0, 255, 128],
    auto: "white",
    statusColor: "lime",
    focusOutline: "brown",
  },
  light: {
    text: [40, 30, 90], // Dark purple-blue (readable on legal pad yellow)
    background: [252, 247, 197], // Slightly deeper legal pad yellow for better contrast
    prompt: [60, 40, 120], // Dark purple for prompt text
    block: [56, 122, 223],
    highlight: [246, 253, 195],
    guideline: [255, 207, 105],
    // login: [255, [0, 0, 64], [0, 0, 64], 255],
    login: [[0, 0, 128], 255, 255, [0, 0, 128]], // Opaque over the world (2026-11-03).
    loginRollover: [[60, 120, 220], [180, 230, 255], [180, 230, 255], [60, 120, 220]], // Brighter blue glow on hover
    loginDown: [[40, 90, 200], [150, 200, 255], [255, 255, 255], [40, 90, 200]], // Pressed (darker blue, white text)
    // signup: [255, [0, 64, 0], [0, 64, 0], 255],
    signup: [[0, 128, 0], 255, 255, [0, 128, 0]],
    signupRollover: [[50, 160, 50], [150, 255, 150], [150, 255, 150], [50, 160, 50]], // Lighter green glow
    profile: [[128, 0, 128], [255, 100, 255], [255, 100, 255], [128, 0, 128]], // Magenta base
    profileRollover: [[160, 50, 160], [255, 170, 255], [255, 170, 255], [160, 50, 160]], // Brighter magenta
    // Paste/Enter button rollover (used by TextInput)
    btnRollover: [200, 180, 240], // Light purple tint fill
    btnRolloverTxt: [80, 40, 140], // Dark purple text
    handleColor: [0, 0, 255, 128],
    auto: "red",
    statusColor: "darkgreen",
    focusOutline: "aqua",
  },
  // 🌐 Neo mode — matrix lime / black with blue & pink accents
  neo: {
    dark: {
      text: [0, 255, 0],          // lime text
      background: [0, 0, 0],      // black background
      prompt: [0, 255, 0],
      block: [0, 200, 0],
      highlight: [0, 255, 128],
      guideline: [0, 80, 0, 64],
      login: [[0, 20, 60], [0, 100, 255], [0, 100, 255], [0, 20, 60]],
      loginRollover: [[0, 40, 100], [80, 160, 255], [80, 160, 255], [0, 40, 100]],
      loginDown: [[0, 10, 50], [0, 60, 200], [255, 255, 255], [0, 10, 50]],
      signup: [[40, 0, 40], [255, 0, 200], [255, 0, 200], [40, 0, 40]],
      signupRollover: [[80, 0, 80], [255, 80, 230], [255, 80, 230], [80, 0, 80]],
      profile: [[40, 0, 40], [255, 0, 200], [255, 0, 200], [40, 0, 40]],
      profileRollover: [[80, 0, 80], [255, 80, 230], [255, 80, 230], [80, 0, 80]],
      btnRollover: [0, 30, 0],
      btnRolloverTxt: [0, 255, 0],
      handleColor: [0, 255, 0, 128],
      auto: "lime",
      statusColor: "lime",
      focusOutline: "#00cc00",
    },
    light: {
      text: [0, 0, 0],            // black text
      background: [0, 255, 0],    // lime background
      prompt: [0, 0, 0],
      block: [0, 30, 0],
      highlight: [0, 200, 0],
      guideline: [0, 60, 0, 64],
      login: [[0, 0, 80], [0, 0, 180], [0, 0, 180], [0, 0, 80]],
      loginRollover: [[0, 20, 120], [40, 40, 220], [40, 40, 220], [0, 20, 120]],
      loginDown: [[0, 0, 60], [0, 0, 140], [255, 255, 255], [0, 0, 60]],
      signup: [[60, 0, 60], [180, 0, 150], [180, 0, 150], [60, 0, 60]],
      signupRollover: [[100, 0, 100], [220, 0, 200], [220, 0, 200], [100, 0, 100]],
      profile: [[60, 0, 60], [180, 0, 150], [180, 0, 150], [60, 0, 60]],
      profileRollover: [[100, 0, 100], [220, 0, 200], [220, 0, 200], [100, 0, 100]],
      btnRollover: [0, 210, 0],
      btnRolloverTxt: [0, 0, 0],
      handleColor: [0, 0, 0, 128],
      auto: "black",
      statusColor: "darkgreen",
      focusOutline: "#005500",
    },
  },
  // 🎹 Serious mode — piano black & white
  serious: {
    dark: {
      text: [255],
      background: [0, 0, 0],
      prompt: [255],
      block: [255],
      highlight: [128],
      guideline: [60, 60, 60, 64],
      login: [[40, 40, 40], 200, 200, [40, 40, 40]],
      loginRollover: [[60, 60, 60], 220, 220, [60, 60, 60]],
      loginDown: [[30, 30, 30], 180, 255, [30, 30, 30]],
      signup: [[40, 40, 40], 200, 200, [40, 40, 40]],
      signupRollover: [[60, 60, 60], 220, 220, [60, 60, 60]],
      profile: [[40, 40, 40], 200, 200, [40, 40, 40]],
      profileRollover: [[60, 60, 60], 220, 220, [60, 60, 60]],
      btnRollover: [40, 40, 40],
      btnRolloverTxt: [220, 220, 220],
      handleColor: [255, 255, 255, 128],
      auto: "white",
      statusColor: "gray",
      focusOutline: "gray",
    },
    light: {
      text: [0],
      background: [255, 255, 255],
      prompt: [0],
      block: [0],
      highlight: [128],
      guideline: [200, 200, 200, 64],
      login: [[220, 220, 220], 60, 60, [220, 220, 220]],
      loginRollover: [[200, 200, 200], 40, 40, [200, 200, 200]],
      loginDown: [[230, 230, 230], 80, 0, [230, 230, 230]],
      signup: [[220, 220, 220], 60, 60, [220, 220, 220]],
      signupRollover: [[200, 200, 200], 40, 40, [200, 200, 200]],
      profile: [[220, 220, 220], 60, 60, [220, 220, 220]],
      profileRollover: [[200, 200, 200], 40, 40, [200, 200, 200]],
      btnRollover: [220, 220, 220],
      btnRolloverTxt: [40, 40, 40],
      handleColor: [0, 0, 0, 128],
      auto: "black",
      statusColor: "gray",
      focusOutline: "gray",
    },
  },
  // 🪶 Poe mode — a calm presentational writing surface. White on near-black
  // (dark) / ink on warm paper (light), with a soft accent caret. The
  // TextInput's `poe` flag strips the gutter, focus border, and buttons so
  // only the words and caret remain.
  poe: {
    dark: {
      text: [236, 236, 236],       // soft white
      background: [11, 11, 14],     // near-black
      prompt: [236, 236, 236],
      block: [236, 236, 236],
      highlight: [11, 11, 14],
      cursor: [111, 224, 194],      // soft mint caret
      guideline: [40, 40, 48, 64],
      handleColor: [236, 236, 236, 128],
      auto: "white",
      statusColor: "gray",
      focusOutline: "#2a2a30",
    },
    light: {
      text: [28, 24, 20],           // warm ink
      background: [244, 240, 232],   // warm paper
      prompt: [28, 24, 20],
      block: [28, 24, 20],
      highlight: [244, 240, 232],
      cursor: [200, 120, 60],       // warm amber caret
      guideline: [200, 190, 175, 64],
      handleColor: [28, 24, 20, 128],
      auto: "black",
      statusColor: "gray",
      focusOutline: "#d8d0c4",
    },
  },
};

// 🌍 Interface language strings
export const languages = {
  en: {
    label: "English",
    buttons: {
      enter: "Enter",
      copy: { label: "Copy", copied: "Copied", failed: "Failed" },
      paste: { label: "Paste", pasted: "Pasted", empty: "Empty", failed: "Failed" },
    },
    login: "Log in",
    signup: "I'm new",
    resendEmail: "Resend email",
  },
  da: {
    label: "Dansk",
    buttons: {
      enter: "Kør",
      copy: { label: "Kopiér", copied: "Kopieret", failed: "Fejl" },
      paste: { label: "Indsæt", pasted: "Indsat", empty: "Tom", failed: "Fejl" },
    },
    login: "Log ind",
    signup: "Jeg er ny",
    resendEmail: "Send igen",
  },
  es: {
    label: "Español",
    buttons: {
      enter: "Entrar",
      copy: { label: "Copiar", copied: "Copiado", failed: "Error" },
      paste: { label: "Pegar", pasted: "Pegado", empty: "Vacío", failed: "Error" },
    },
    login: "Entrar",
    signup: "Soy nuevo",
    resendEmail: "Reenviar",
  },
  ru: {
    label: "Русский",
    buttons: {
      enter: "Ввод",
      copy: { label: "Копия", copied: "Скопировано", failed: "Ошибка" },
      paste: { label: "Вставка", pasted: "Вставлено", empty: "Пусто", failed: "Ошибка" },
    },
    login: "Войти",
    signup: "Я новый",
    resendEmail: "Повторить",
  },
};

let lang = "en"; // Current interface language

function currentLang() {
  return languages[lang] || languages.en;
}

// 📚 Library
//   (Useful functions used throughout the piece)

let motdController;

function setMotdCandidate(candidate) {
  if (!candidate?.mood) return;
  motd = candidate.mood;
  const apiHandle = candidate.handle || candidate.handleInfo?.handle || candidate.owner?.handle || candidate.user?.handle || null;
  motdByHandle = apiHandle
    ? (apiHandle.startsWith("@") ? apiHandle : `@${apiHandle}`)
    : null;
}

function setTheme(newTheme, $) {
  theme = newTheme;
  if ($?.store) {
    $["store"]["prompt:theme"] = theme;
    $["store"].persist?.("prompt:theme");
  }
  setCurtainButtons(theme !== "default");
}

async function makeMotd({ system, needsPaint, handle, user, net, api, notice }) {
  motdByHandle = null;
  motdCandidates = [];
  motdCandidateIndex = 0;
  lastMotdCycleTime = 0;
  motd = "aesthetic.computer";
  net.motd = motd;
  motdController = new AbortController();

  try {
    const res = await fetch("/api/mood/all?limit=20", {
      signal: motdController.signal,
    });
    if (res.status === 200) {
      const data = await res.json();
      if (Array.isArray(data.moods) && data.moods.length > 0) {
        motdCandidates = data.moods;
        motdCandidateIndex = 0;
        setMotdCandidate(motdCandidates[0]);
        net.motd = motd;
        lastMotdCycleTime = performance.now();
      } else if (data.mood) {
        setMotdCandidate(data);
        net.motd = motd;
      }
      needsPaint();
    } else {
      console.warn("😢 No mood found.");
    }
  } catch (err) {
    // console.warn("🙁 System `mood` fetch aborted.");
  }
}

// Fetch all content (kidlisp, painting, tape) and combine into a single shuffled array
async function fetchContentItems(api) {
  if (contentFetchInFlight) return;
  contentFetchInFlight = true;
  lastContentFetchAt = Date.now();
  try {
    // Fetch all types mixed with frecency using the "sprinkle" filter
    // This creates a diverse feed mixing tapes, paintings, and kidlisp based on
    // recency and popularity (hits)
    const apiUrl = (typeof window !== 'undefined' ? window.location.origin : '') + "/api/tv?filter=sprinkle&limit=60";
    const res = await fetch(apiUrl);
    if (res.status === 200) {
      const data = await res.json();
      const items = [];

      // Use mixed feed if available (interwoven by timestamp)
      if (data.mixed && Array.isArray(data.mixed)) {
        data.mixed.forEach(item => {
          if (!item.code) return; // Skip items without code

          const baseItem = {
            type: item.type,
            code: item.code,
            timestamp: item.timestamp || item.created_at || item.when,
            author: item.owner?.handle || null
          };

          // Sanitize handle to prevent string "undefined" or "null"
          const sanitizedHandle = (item.owner?.handle &&
                                  typeof item.owner.handle === 'string' &&
                                  item.owner.handle !== 'undefined' &&
                                  item.owner.handle !== 'null' &&
                                  item.owner.handle.length > 0)
            ? item.owner.handle
            : null;

          if (item.type === 'kidlisp') {
            items.push({ ...baseItem, source: item.source });
          } else if (item.type === 'painting') {
            items.push({
              ...baseItem,
              slug: item.slug,
              handle: sanitizedHandle,
              mediaPath: item.media?.path || null,
              mediaUrl: item.media?.url || null
            });
          } else if (item.type === 'tape') {
            items.push({
              ...baseItem,
              slug: item.slug,
              handle: sanitizedHandle,
              mediaPath: item.media?.path || null,
              mediaUrl: item.media?.url || null,
              title: item.title || null
            });
          } else if (item.type === 'clock') {
            // Sigiled kidlisp clock pieces served at /*code
            items.push({ ...baseItem, source: item.source, isSigilClock: true });
          }
        });
      } else {
        // Fallback: collect and manually interweave (for backwards compatibility)
        const allItems = [];

        // Collect kidlisp items
        if (data.media?.kidlisp && Array.isArray(data.media.kidlisp)) {
          data.media.kidlisp.forEach(item => {
            if (item.code) allItems.push({
              type: 'kidlisp',
              code: item.code,
              source: item.source,
              timestamp: item.timestamp || item.created_at || item.when,
              author: item.owner?.handle || null
            });
          });
        }

        // Collect painting items
        if (data.media?.paintings && Array.isArray(data.media.paintings)) {
          data.media.paintings.forEach(item => {
            const sanitizedHandle = (item.owner?.handle &&
                                    typeof item.owner.handle === 'string' &&
                                    item.owner.handle !== 'undefined' &&
                                    item.owner.handle !== 'null' &&
                                    item.owner.handle.length > 0)
              ? item.owner.handle
              : null;

            if (item.code) allItems.push({
              type: 'painting',
              code: item.code,
              slug: item.slug,
              handle: sanitizedHandle,
              mediaPath: item.media?.path || null,
              mediaUrl: item.media?.url || null,
              timestamp: item.timestamp || item.created_at || item.when,
              author: item.owner?.handle || null
            });
          });
        }

        // Collect tape items
        if (data.media?.tapes && Array.isArray(data.media.tapes)) {
          data.media.tapes.forEach(item => {
            if (item.code) allItems.push({
              type: 'tape',
              code: item.code,
              timestamp: item.timestamp || item.created_at || item.when,
              author: item.owner?.handle || null
            });
          });
        }

        // Sort by timestamp (newest first)
        allItems.sort((a, b) => {
          const timeA = new Date(a.timestamp || 0).getTime();
          const timeB = new Date(b.timestamp || 0).getTime();
          return timeB - timeA;
        });

        items.push(...allItems);
      }

      contentItems = items;

      console.log("✅ Content items loaded with sprinkle filter:", contentItems.length,
                  `(${items.filter(i => i.type === 'kidlisp').length} kidlisp, ` +
                  `${items.filter(i => i.type === 'painting').length} paintings, ` +
                  `${items.filter(i => i.type === 'tape').length} tapes)`);
      api.needsPaint();
    } else {
      console.warn("⚠️ Could not fetch content items. Status:", res.status);
      try {
        const errorText = await res.text();
        console.warn("⚠️ Error response:", errorText);
      } catch (e) {
        // Body may be unavailable
      }
    }
  } catch (err) {
    console.warn("⚠️ Content fetch error:", err);
  } finally {
    contentFetchInFlight = false;
  }
}

// Fetch recent messages from Laer-Klokken clock chat
async function fetchClockChatMessages() {
  if (clockChatFetchInFlight) return;
  clockChatFetchInFlight = true;
  lastClockChatFetchAt = Date.now();
  try {
    // Use the same chat API endpoint but for the "clock" chat instance
    const apiUrl = (typeof window !== 'undefined' ? window.location.origin : '') + "/api/chat/messages?instance=clock&limit=12";
    const res = await fetch(apiUrl);

    if (res.status === 200) {
      const data = await res.json();
      if (data.messages && Array.isArray(data.messages)) {
        clockChatMessages = data.messages;
        console.log(`🕰️ Loaded ${clockChatMessages.length} clock chat messages`);
        if (typeof promptNeedsPaint === "function") {
          promptNeedsPaint();
        }
      }
    } else {
      console.warn("⚠️ Clock chat fetch failed:", res.status);
    }
  } catch (err) {
    console.warn("⚠️ Clock chat fetch error:", err);
  } finally {
    clockChatFetchInFlight = false;
  }
}

// Fetch KidLisp source code for a given item
async function fetchKidlispSource(item, $) {
  if (!item || item.type !== 'kidlisp' || !item.code) return;

  // Prevent duplicate fetches - check and set atomically
  if (item.fetchAttempted) return;
  item.fetchAttempted = true; // Set IMMEDIATELY to block other calls

  try {
    const source = await fetchCachedCode(item.code);
    if (source) {
      item.source = source;
      item.fetchFailed = false;
      console.log(`✅ Fetched source for $${item.code} (${source.length} chars)`);
      $.needsPaint();
    } else {
      console.warn(`⚠️ No source returned for $${item.code}`);
      item.fetchFailed = true;
    }
  } catch (err) {
    console.warn(`⚠️ Could not fetch source for $${item.code}:`, err);
    item.fetchFailed = true;
  }
}

// Fetch painting image for a given item
async function fetchPaintingImage(item, $) {
  if (!item || item.type !== 'painting' || !item.code) {
    console.warn(`⚠️ fetchPaintingImage called with invalid item:`, item);
    return;
  }

  // Prevent duplicate fetches - check and set atomically
  if (item.fetchAttempted) {
    console.log(`🖼️ Already attempted fetch for #${item.code}, skipping`);
    return;
  }
  item.fetchAttempted = true; // Set IMMEDIATELY to block other calls

  let imageUrl; // Declare outside try block so it's accessible in catch
  try {
    // Prefer mediaPath from API, fall back to constructing path
    if (item.mediaPath && !item.mediaPath.includes('/undefined/')) {
      // mediaPath is a relative path like /media/@user/painting/file.png
      // Convert to absolute URL using current origin
      imageUrl = `${location.origin}${item.mediaPath}`;
    } else if (item.handle &&
               typeof item.handle === 'string' &&
               item.handle !== 'undefined' &&
               item.handle !== 'null' &&
               item.handle.length > 0) {
      // User painting with valid handle (check both string and actual null/undefined)
      imageUrl = `${location.origin}/media/@${item.handle}/painting/${item.slug}.png`;
    } else {
      // Anonymous painting - use /media/paintings/CODE route
      console.log(`🖼️ Using anonymous painting route for #${item.code} (handle: ${JSON.stringify(item.handle)})`);
      imageUrl = `${location.origin}/media/paintings/${item.code}.png`;
    }

    // Load the image
    console.log(`🖼️ Attempting to load image for #${item.code} from: ${imageUrl}`);
    const result = await $.net.preload(imageUrl);
    if (result && result.img) {
      // Extract the actual image bitmap from the result
      item.image = result.img;
      item.fetchFailed = false;
      console.log(`✅ Fetched image for #${item.code} (${result.img.width}x${result.img.height})`);
      $.needsPaint();
    } else {
      console.warn(`⚠️ No image returned for #${item.code} (tried: ${imageUrl})`, result);
      item.fetchFailed = true;
    }
  } catch (err) {
    console.warn(`⚠️ Could not fetch image for #${item.code}:`, imageUrl, err);
    item.fetchFailed = true;
  }
}

// Fetch tape audio and frames for preview playback
async function fetchTapeAudio(item, $) {
  if (!item || item.type !== 'tape' || !item.code) {
    console.warn(`⚠️ fetchTapeAudio called with invalid item:`, item);
    return;
  }

  // Prevent duplicate fetches
  if (item.fetchAttempted) {
    console.log(`🎵 Already attempted fetch for !${item.code}, skipping`);
    return;
  }
  item.fetchAttempted = true;

  try {
    console.log(`🎵 Loading tape !${item.code}`);

    // Fetch tape metadata first
    const metadataResponse = await fetch(`/api/get-tape?code=${item.code}`);
    if (!metadataResponse.ok) {
      throw new Error(`Failed to load tape metadata: ${metadataResponse.status}`);
    }

    const metadata = await metadataResponse.json();

    if (metadata.nuked) {
      throw new Error(`Tape !${item.code} has been deleted`);
    }

    // Construct ZIP URL
    const zipUrl = `${location.origin}/media/tapes/${item.code}`;
    const tapeId = `prompt-tape-${item.code}`;

    // Store metadata and URLs
    item.metadata = metadata;
    item.zipUrl = zipUrl;
    item.tapeId = tapeId;
    item.isLoading = true;
    item.loadProgress = 0;
    item.loadPhase = 'downloading';

    // Check if tape is already loaded in bios TapeManager
    // (We can't access globalThis.tapeManager directly since it's in the worker,
    // but we can send a message to check and get frames back)
    item.isLoading = true;
    item.loadProgress = 0;
    item.loadPhase = 'checking';

    // Send preload request to bios to load frames (or get existing frames)
    console.log(`📼 Sending tape:preload with zipUrl: ${zipUrl}`);
    $.send({
      type: "tape:preload",
      content: {
        tapeId: tapeId,
        code: item.code,
        zipUrl: zipUrl,
        metadata: metadata,
        requestFrames: true // Tell bios to send frames back to disk
      }
    });

    console.log(`✅ Initiated tape load for !${item.code}`);
    item.fetchFailed = false;
    $.needsPaint();
  } catch (err) {
    console.warn(`⚠️ Could not prepare tape for !${item.code}:`, err);
    item.fetchFailed = true;
    item.fetchAttempted = false;
    throw err;
  }
}

// console.log("📨 ✅ receive function defined! typeof receive =", typeof receive);

// Render syntax-highlighted KidLisp source code
function renderKidlispSource($, source, x, y, maxWidth, maxLines, fadeAlpha) {
  const lines = source.split('\n').slice(0, maxLines);
  const charWidth = 4;
  const lineHeight = 10;
  const isLightMode = !$.dark;

  // Create temporary KidLisp instance for color mapping
  const tempKidlisp = new KidLisp();
  tempKidlisp.syntaxHighlightSource = source;
  tempKidlisp.isEditMode = true; // Enable edit mode to prevent transparent text

  // Helper to check if color is too bright for light mode background
  const needsShadow = (rgb) => {
    if (!isLightMode) return false;
    // Calculate luminance - bright colors need shadow on light bg
    const luminance = (0.299 * rgb.r + 0.587 * rgb.g + 0.114 * rgb.b);
    return luminance > 120; // Lower threshold to catch more bright colors like cyan
  };

  // Helper to render a character with optional shadow
  const writeCharWithShadow = (char, charX, charY, rgb) => {
    if (needsShadow(rgb)) {
      // Draw dark purple-blue shadow offset by 1 pixel (matches HUD shadow)
      $.ink([30, 20, 50, Math.floor(fadeAlpha * 0.7)]).write(char, { x: charX + 1, y: charY + 1 }, undefined, undefined, false, "MatrixChunky8");
    }
    $.ink([rgb.r, rgb.g, rgb.b, fadeAlpha]).write(char, { x: charX, y: charY }, undefined, undefined, false, "MatrixChunky8");
  };

  lines.forEach((line, lineIdx) => {
    const lineY = y + lineIdx * lineHeight;
    let currentX = x;

    // Tokenize this line
    const tokens = tokenize(line);
    let sourceIndex = 0;

    tokens.forEach((token, tokenIdx) => {
      // Get color for this token
      const colorName = tempKidlisp.getTokenColor(token, tokens, tokenIdx);

      // Handle fade: expressions specially
      if (token.startsWith('fade:')) {
        const coloredFadeString = tempKidlisp.colorFadeExpression(token);
        // Parse the colored fade string format: \color1\text1\color2\text2...
        const segments = coloredFadeString.split('\\').filter(s => s);

        for (let i = 0; i < segments.length; i += 2) {
          const segmentColor = segments[i];
          const segmentText = segments[i + 1] || '';

          const rgb = parseColorName(segmentColor);
          for (let charIdx = 0; charIdx < segmentText.length; charIdx++) {
            const char = segmentText[charIdx];
            writeCharWithShadow(char, currentX, lineY, rgb);
            currentX += charWidth;
          }
        }
      } else {
        // Normal token - render each character
        const rgb = parseColorName(colorName);
        for (let charIdx = 0; charIdx < token.length; charIdx++) {
          const char = token[charIdx];
          writeCharWithShadow(char, currentX, lineY, rgb);
          currentX += charWidth;
        }
      }

      // Add space between tokens (if there was one in original)
      const tokenEnd = line.indexOf(token, sourceIndex) + token.length;
      if (tokenEnd < line.length && line[tokenEnd] === ' ') {
        currentX += charWidth;
        sourceIndex = tokenEnd + 1;
      } else {
        sourceIndex = tokenEnd;
      }
    });
  });
}

// Helper to parse color names to RGB
function parseColorName(colorName) {
  // Handle RGB format colors (like "192,192,192")
  if (colorName && colorName.includes(',')) {
    const parts = colorName.split(',').map(p => parseInt(p.trim()));
    return { r: parts[0] || 200, g: parts[1] || 200, b: parts[2] || 200 };
  }

  // Handle named colors
  const colorMap = {
    'cyan': { r: 64, g: 224, b: 208 },
    'teal': { r: 64, g: 224, b: 208 },
    'lime': { r: 50, g: 205, b: 50 },
    'green': { r: 0, g: 255, b: 0 },
    'yellow': { r: 255, g: 255, b: 0 },
    'orange': { r: 255, g: 165, b: 0 },
    'red': { r: 255, g: 0, b: 0 },
    'magenta': { r: 255, g: 0, b: 255 },
    'pink': { r: 255, g: 192, b: 203 },
    'purple': { r: 128, g: 0, b: 128 },
    'blue': { r: 0, g: 0, b: 255 },
    'white': { r: 255, g: 255, b: 255 },
    'gray': { r: 128, g: 128, b: 128 },
    'grey': { r: 128, g: 128, b: 128 },
    'silver': { r: 192, g: 192, b: 192 },
  };

  return colorMap[colorName] || { r: 200, g: 200, b: 200 };
}

function makeFlash($, clear = true, beep = false) {
  flash = new $.gizmo.Hourglass($.seconds(0.1), {
    flipped: () => {
      progressBar = -1;
      flashShow = false;
      flashPresent = false;
      flash = undefined;
      firstActivation = false;
      $.needsPaint();
    },
    autoFlip: true,
  });

  flashPresent = true;
  flashShow = true;
  if (clear === true) {
    $.system.prompt.input.blank(); // Clear the prompt.
  } else if (typeof clear === "string") {
    $.system.prompt.input.text = clear;
    $.system.prompt.input.snap();
    $.send({
      type: "keyboard:text:replace",
      content: { text: $.system.prompt.input.text },
    });
  }

  if (beep) $.beep();
}

// 🪶 Poe — play the clear cue, voiced per clear style.
function poePlayClear(synth, style) {
  if (style === "flash") {
    // A bright single chime.
    synth({ ui: true, type: "sine", tone: 880, duration: 0.12, volume: 0.2, attack: 0.005, decay: 0.05, release: 0.06 });
  } else if (style === "wipe") {
    // A descending two-tone sweep that tracks the bar falling down-screen.
    synth({ ui: true, type: "sine", tone: 620, duration: 0.1, volume: 0.18, attack: 0.005, decay: 0.04, release: 0.05 });
    setTimeout(() => synth({ ui: true, type: "sine", tone: 310, duration: 0.12, volume: 0.16, attack: 0.005, decay: 0.05, release: 0.06 }), 70);
  } else {
    // dissolve — an airy high triangle that scatters away.
    synth({ ui: true, type: "triangle", tone: 1040, duration: 0.16, volume: 0.14, attack: 0.005, decay: 0.09, release: 0.08 });
  }
}

// The welcome buttons (Log in / I'm new, or the handle) sit in the curtain's
// bottom-left corner (2026-11-03), clear of the media tab at the bottom
// centre and rax's crosshair at the bottom right.
const WELCOME_MARGIN = 6;
let agentsLinked = 0; // 🤖 how many agents are linked to the handle shown (lib/agent-mark.mjs)
function welcomePos(screen) {
  return { left: WELCOME_MARGIN, bottom: WELCOME_MARGIN, screen };
}

function positionWelcomeButtons(screen, iframe) {
  // Log in and I'm new sit at the centre of the curtain, side by side; only
  // the handle (once logged in) lives bare in the bottom-left corner.
  if (login && signup) {
    login.reposition({ center: "xy", screen });
    signup.reposition({ center: "xy", screen });
    if (!iframe) {
      const offset = 5;
      signup.btn.box.x += signup.btn.box.w / 2 + offset;
      login.btn.box.x -= login.btn.box.w / 2 + offset;
      if (screen.width % 2 !== 0) login.btn.box.x += 1; // Nudge odd display width.
    }
  }

  if (profile) profile.reposition(welcomePos(screen));
}

function downloadPainting({ download, num, store }, scale, sharing = false) {
  download(`painting-${num.timestamp()}.png`, store["painting"], {
    scale,
    // Read an integer parameter for scale.
    cropToScreen: !(store["painting:resolution-lock"] === true),
    // Only cut the download off at screen-size if user never
    // set a resolution.
    sharing,
  });
}

async function publishPiece(
  { api, send, jump, handle, upload },
  slug,
  source,
  ext = "mjs",
) {
  progressBar = 0; // Trigger progress bar rendering.
  try {
    const data = await upload("piece-" + slug + "." + ext, source, (p) => {
      console.log("🎁️ Publishing progress:", p);
      progressBar = p;
    });
    console.log("🪄 Code uploaded:", data);
    flashColor = [0, 255, 0];
    const route = handle() ? `${handle()}/${data.slug}` : data.slug;
    makeFlash(api, route);
    console.log(`\`${route}\` was published!`);
    jump(route);
  } catch (err) {
    console.error("🪄 Code upload failed:", err);
    send({
      type: "alert",
      content: `😥 Piece: \`${slug}\` failed to publish.`,
    });
    flashColor = [255, 0, 0];
    makeFlash(api);
  }
}

function fetchUser() {
  const { api, ui, user, handle, screen, store, jump, beep, broadcast } =
    fetchUserAPI;
  fetchingUser = true;
  // 🔒 /user answers an email only for its signed-in owner.
  api
    .authorize()
    .then((token) =>
      fetch(`/user?from=${encodeURIComponent(user.email)}&withHandle=true`, {
        headers: { Authorization: `Bearer ${token}` },
      }),
    )
    .then((res) => res.json())
    .then((u) => {
      if (u.email_verified) {
        const previousHandle = handle();
        // console.log("🟪 User:", u, "Previous Handle:", previousHandle);
        if (previousHandle) {
          profileAction = "profile";
          profile = new ui.TextButton(previousHandle, welcomePos(screen));
          profile.stickyScrubbing = true; // Prevent drag-between-button behavior

          // Apply colored handle asynchronously (update in-place to avoid flicker)
          fetchHandleColors(previousHandle, api).then((colors) => {
            if (colors) {
              profile.replaceLabel(colorizeHandle(previousHandle, colors));
            }
          });
        } else if (u.handle) {
          broadcast("handle:updated:" + u.handle);
          store["handle"] = u.handle;
          // Announce the handle change...
          jump("chat");
          beep();
        } else {
          profileAction = "set-handle";
          profile = new ui.TextButton("Create handle", welcomePos(screen));
          profile.stickyScrubbing = true; // Prevent drag-between-button behavior
          user.email_verified = true; // Set verified on global 'user' object.
          // store["aesthetic:refresh-user"] = true;
          // store.persist("aesthetic:refresh-user");
        }
        fetchingUser = false;
        flashColor = "lime";
        makeFlash(api, true, true);
      } else {
        // /user says unverified where the session could not: offer the resend now.
        if (u.email_verified === false && !profileAction) {
          profile = new ui.TextButton(currentLang().resendEmail, welcomePos(screen));
          profile.stickyScrubbing = true;
          profileAction = "resend-verification";
        }
        setTimeout(() => fetchUser(), 1000);
      }
    })
    .catch((err) => setTimeout(() => fetchUser(), 1000));
}

// 📨 Receive messages from bios (for tape loading progress)
function receive(e) {
  // console.log(`📨 ✅✅✅ PROMPT.MJS RECEIVE called with type: ${e.type}, is() available: ${typeof e.is === 'function'}`);

  if (e.is("upload:status")) {
    const { stage, message } = e.content || {};
    const stageText = {
      init: "PREPARING",
      auth: "AUTHORIZING",
      database: "CONNECTING DATABASE",
      indexes: "PREPARING INDEXES",
      code: "GENERATING CODE",
      insert: "SAVING RECORD",
      sync: "SYNCING FEED",
      acl: "SETTING ACL",
      oven: "SENDING TO OVEN",
      fallback: "TRACKING (FALLBACK)",
      complete: "FINALIZING",
    };
    setProgressPhase(
      String(message || stageText[stage] || "PROCESSING").toUpperCase(),
    );

    // Keep "done" in indeterminate mode while backend stages are running.
    if (progressBar < 0) {
      progressBar = -2;
      progressPercentage = -1;
    }
    promptNeedsPaint?.();
  }

  if (e.is("tape:load-progress")) {
    const { code, phase, progress, loadedFrames, totalFrames } = e.content || {};

    // Find the tape item in contentItems
    const tapeItem = contentItems.find(item => item.type === 'tape' && item.code === code);
    if (tapeItem) {
      tapeItem.loadPhase = phase;
      tapeItem.loadProgress = progress;

      if (phase === 'frames') {
        tapeItem.loadMessage = `${loadedFrames}/${totalFrames} FRAMES`;
      } else if (phase === 'downloading') {
        tapeItem.loadMessage = 'DOWNLOADING';
      } else if (phase === 'audio') {
        tapeItem.loadMessage = 'LOADING AUDIO';
      }
    }
  }

  if (e.is("tape:preloaded")) {
    const { tapeId, frameCount } = e.content || {};

    // Find tape by tapeId
    const tapeItem = contentItems.find(item => item.tapeId === tapeId);
    if (tapeItem) {
      tapeItem.isLoading = false;
      tapeItem.framesLoaded = true;
      tapeItem.frameCount = frameCount;
      tapeItem.frames = []; // Array to hold frames sent from bios
      console.log(`✅ Tape !${tapeItem.code} loaded: ${frameCount} frames - requesting frames for preview`);

      // Request frames from bios for preview (send all frames at once)
      if (typeof promptSend === "function") {
        promptSend({
          type: "tape:request-frames",
          content: { tapeId },
        });
      } else {
        console.warn("⚠️ promptSend unavailable; cannot request frames for", tapeId);
      }
    }
  }

  if (e.is("tape:frames")) {
    // console.log(`📼 Received tape:frames message:`, e.content);
  const { tapeId, frames } = e.content || {};
    // console.log(`📼 Looking for tapeId: ${tapeId}, frames array length: ${frames?.length || 0}`);
    // console.log(`📼 Content items with tapeIds:`, contentItems.filter(i => i.tapeId).map(i => ({code: i.code, tapeId: i.tapeId})));

    // Find tape by tapeId
    const tapeItem = contentItems.find(item => item.tapeId === tapeId);
    if (tapeItem) {
      const limitedFrames = Array.isArray(frames)
        ? frames.slice(0, TAPE_PREVIEW_MAX_FRAMES)
        : frames;
      tapeItem.frames = limitedFrames; // Array of ImageBitmap objects
      tapeItem.framesLoaded = true;
      // console.log(`✅ Received ${frames?.length || 0} frames for !${tapeItem.code}`);
      if (activeTapePreview === tapeItem) {
        scheduleTapePreviewRelease(tapeItem);
      }
      if (typeof promptNeedsPaint === "function") {
        promptNeedsPaint();
      } else {
        console.warn("⚠️ promptNeedsPaint unavailable; cannot trigger repaint for", tapeId);
      }
    } else {
      // Only warn if this is actually a prompt tape (ignore frames for other contexts)
      if (tapeId && tapeId.startsWith("prompt-tape-")) {
        // Silently ignore - likely cached frames arriving before content items are loaded
        // This is normal behavior and not an error condition
      }
    }
  }

  if (e.is("tape:preload-error")) {
    const { tapeId, error } = e.content || {};

    const tapeItem = contentItems.find(item => item.tapeId === tapeId);
    if (tapeItem) {
      tapeItem.isLoading = false;
      tapeItem.fetchFailed = true;
      tapeItem.fetchAttempted = false;
      console.error(`❌ Failed to load tape !${tapeItem.code}:`, error);
      tapePreviewQueue = tapePreviewQueue.filter((entry) => entry.item !== tapeItem);
      tapeItem.previewQueued = false;
      tapeItem.previewActive = false;
      if (activeTapePreview === tapeItem) {
        releaseActiveTapePreview("error");
      }
    }
  }
}
function releaseActiveTapePreview(reason = "complete") {
  if (tapePreviewTimeoutId) {
    clearTimeout(tapePreviewTimeoutId);
    tapePreviewTimeoutId = null;
  }
  if (activeTapePreview) {
    console.log(`📼 Tape preview ${reason}: !${activeTapePreview.code}`);
    activeTapePreview.previewActive = false;
    activeTapePreview.previewQueued = false;
    if (!activeTapePreview.framesLoaded) {
      activeTapePreview.isLoading = false;
      activeTapePreview.loadPhase = undefined;
      activeTapePreview.loadMessage = undefined;
      activeTapePreview.loadProgress = 0;
    }
  }
  activeTapePreview = null;
  processTapePreviewQueue();
}

function processTapePreviewQueue() {
  if (activeTapePreview || tapePreviewQueue.length === 0) return;
  const next = tapePreviewQueue.shift();
  if (next?.item && next.api) {
    activeTapePreview = next.item;
    activeTapePreview.previewQueued = false;
    activeTapePreview.previewActive = true;
    console.log(`📼 ▶️ Starting queued tape preview for !${next.item.code}`);
    fetchTapeAudio(next.item, next.api).catch((err) => {
      console.warn(`📼 Tape preview load failed for !${next.item.code}:`, err);
      releaseActiveTapePreview("load-error");
    });
  }
}

function enqueueTapePreview(item, api) {
  if (!item || item.type !== "tape" || !api) return;
  if (item.fetchAttempted) return;
  if (activeTapePreview === item) return;
  const isAlreadyQueued = tapePreviewQueue.some((entry) => entry.item === item);
  if (isAlreadyQueued) return;
  item.previewQueued = true;
  tapePreviewQueue.push({ item, api });
  processTapePreviewQueue();
}

function scheduleTapePreviewRelease(tapeItem) {
  if (activeTapePreview !== tapeItem) return;
  if (tapePreviewTimeoutId) clearTimeout(tapePreviewTimeoutId);
  tapePreviewTimeoutId = setTimeout(() => {
    if (activeTapePreview === tapeItem) {
      releaseActiveTapePreview("duration-complete");
    }
  }, TAPE_PREVIEW_DURATION_MS);
}

// Shared Matrix-style loading animation for tickers
function paintMatrixLoading($, x, y, width, tickerFont, colorTheme = "default") {
  const chars = "!@#$%^&*()_+-=[]{}|;:,.<>?~/`'0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz";
  const charWidth = tickerFont === "MatrixChunky8" ? 4 : 5;
  const numChars = floor(width / charWidth);
  const framePhase = motdFrame;

  for (let i = 0; i < numChars; i++) {
    const baseCharIndex = (i * 7919) % chars.length;
    const shiftOffset = (framePhase + i * 13) % chars.length;
    const charIndex = (baseCharIndex + shiftOffset) % chars.length;
    const char = chars[charIndex];
    const charX = x + (i * charWidth);

    // Color themes: default (green/red), cyan, orange
    const colorSeed = (i * 17 + framePhase) % 10;
    let r, g, b;

    if (colorTheme === "cyan") {
      // Cyan theme for chat ticker
      if (colorSeed < 6) {
        r = 0 + (colorSeed * 20);
        g = 200 + (colorSeed * 9);
        b = 200 + (colorSeed * 9);
      } else {
        r = 100 + (colorSeed * 10);
        g = 220 + (colorSeed * 5);
        b = 255;
      }
    } else if (colorTheme === "orange") {
      // Orange theme for clock ticker
      if (colorSeed < 6) {
        r = 200 + (colorSeed * 9);
        g = 120 + (colorSeed * 13);
        b = 0 + (colorSeed * 10);
      } else {
        r = 255;
        g = 180 + (colorSeed * 10);
        b = 80 + (colorSeed * 10);
      }
    } else {
      // Default green/red theme
      if (colorSeed < 4) {
        r = 50 + (colorSeed * 30);
        g = 200 + (colorSeed * 13);
        b = 50 + (colorSeed * 20);
      } else if (colorSeed < 8) {
        r = 200 + ((colorSeed - 4) * 13);
        g = 50 + ((colorSeed - 4) * 30);
        b = 50 + ((colorSeed - 4) * 20);
      } else {
        r = 220 + (colorSeed * 5);
        g = 200 + (colorSeed * 5);
        b = 50;
      }
    }

    const pulse = Math.sin(motdFrame * 0.05 + i * 0.3) * 20;
    const alpha = 180 + pulse;

    $.ink([r, g, b, alpha]).write(char, { x: charX, y }, undefined, undefined, false, tickerFont);
  }
}

// Helper to parse message elements for syntax highlighting (ported from chat.mjs)
// parseMessageElements is imported from chat-highlighting.mjs
