// Chat, 2024.3.23.16.35.00.043
// Ask @jeffrey for help in public.

/* #region 📚 README
#endregion */

/* #region 🏁 TODO
  - [] Add custom sound to iOS notifications.
  + Future
  + Done
  - [x] Make a 'renderableMessages' object model with action support. 
  - [x] Search this file for `ChatToDisk` references and do them.
  - [x] Add custom message received sound.
  - [x] Include this file as an interface module inside of disk, so it can 
       conditionally be run inside of any piece so chat can be everywhere!
  - [x] Play a sound when chats come in by others.
  - [x] Move connection so that updates appear in every piece.
  - [x] Words longer than the width should be character-wrapped in word wrap
         mode of `write`.
  - [x] Don't push messages to the database on local / have an option for that.
  - [x] Add scrolling.
    - [x] Only calculate the height of each existing message one time.
    - [x] Add a better reframing on scroll.
    - [x] Add colored overlays for hiding the fold.
    - [x] Prevent scrolling past top.
    - [x] Don't render lines that are under the bottomMargin.
    - [x] Can't scroll past newest message.
  - [x] Line breaks.
  - [x] Live chatter updates.
  - [x] Show better connectivity.
#endregion */

const { max, floor, ceil } = Math;

import { getCommandDescription, isPromptOnlyCommand } from "../lib/prompt-commands.mjs";
import { parseFightCommand } from "../lib/fight/challenge.mjs";
import { FIGHT_MANIFEST } from "../lib/fight/protocol.mjs";
import { createHandleAutocomplete } from "../lib/autocomplete.mjs";
import { roomRoster } from "../lib/mention-roster.mjs";
import {
  escapeColorCodes,
  escapeInvalidColorCodes,
  mapColorCodes,
  stripColorCodes,
} from "../lib/color-codes.mjs";
import { emojiDraftLayout, emojiMetrics, hasEmoji } from "./common/laklok-emoji.mjs";
import { cssColors } from "../lib/num.mjs";
import { iOS } from "../lib/platform.mjs";
import { VOX_ICON_W, VOX_INKS, voxIconBoxes, voxTokenize, voxWordAt } from "../lib/vox.mjs";
import { createTranslator } from "../lib/chat-translate.mjs";
import { AGENT_MARK, drawAgentMark, linkAgents } from "../lib/agent-mark.mjs";

// 🎨 A chatter may dye their own words with `\red\…\reset\` — that's a feature
// (see chat-clock, 2026-08-14). Only codes the renderer actually understands
// pass through; anything else stays literal typing.
const CHAT_COLOR_KEYWORDS = ["reset", "default", "base", "transparent", "clear"];
function isChatColorCode(code) {
  const c = code.trim().toLowerCase();
  if (!c) return false;
  if (CHAT_COLOR_KEYWORDS.includes(c)) return true;
  if (/^\d{1,3}(,\d{1,3}){2,3}$/.test(c)) return true; // r,g,b or r,g,b,a
  return c in cssColors;
}

// 🎨 Handle Colors System
// Cache for handle colors: Map<handle, Array<{r, g, b}> | null>. A `null`
// entry means "asked, none set" — cached too, so a plain handle doesn't get
// re-asked every frame from the presence strip.
const handleColorsCache = new Map();
const handleColorsInFlight = new Map(); // handle → Promise, one ask per handle
let handleColorsFetches = 0; // count of asks made (the e2e test reads this)

// 🧪 Test hook — a BroadcastChannel the browser e2e listens on
// (tests/browser/laklok-handle-colors.test.mjs). Installed only when the
// piece booted with `?test=1` or in debug; silent otherwise.
let chatTestChannel = null;
let testChatClient = null; // the room being painted, while the test hook is on
let chatTestFrame = 0;
let chatClient = null; // the room this piece is showing (set in boot)
let helpRoom = false, communityButton = null;

// The closed room (2026.11.18) wears a big CLOSED band above and below its
// scrollback. The size fits the screen width; the bands set the margins.
const CLOSED = "CLOSED", CLOSED_RED = [255, 96, 96];
let closedSize = 2, closedBottom = 6;
const closedScale = (text, screen) =>
  Math.max(1, Math.min(4, Math.floor((screen.width - 24) / text.width(CLOSED))));
const hiddenBottom = () => (helpRoom ? closedBottom : 6);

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

// Fetch handle colors from the API — once per handle. A miss (no colors set)
// is remembered as `null`; a network failure is not, so it can be retried.
// When colors do arrive the author's lines are relaid so they recolor.
async function fetchHandleColors(handle) {
  const cleanHandle = (handle || "").startsWith("@") ? handle.slice(1) : handle;
  if (!cleanHandle || cleanHandle === "log") return null;

  if (handleColorsCache.has(cleanHandle)) return handleColorsCache.get(cleanHandle);
  if (handleColorsInFlight.has(cleanHandle)) return handleColorsInFlight.get(cleanHandle);

  const ask = (async () => {
    try {
      handleColorsFetches += 1;
      // The functions path, not /api/ — `netlify dev` only serves the former.
      const response = await fetch(`/.netlify/functions/handle-colors?handle=${encodeURIComponent(cleanHandle)}`);
      if (response.ok) {
        const data = await response.json();
        const colors = Array.isArray(data.colors) && data.colors.length > 0 ? data.colors : null;
        handleColorsCache.set(cleanHandle, colors);
        if (colors) recolorHandle(cleanHandle);
        return colors;
      }
      handleColorsCache.set(cleanHandle, null); // a refusal is an answer too: don't re-ask every frame
    } catch (error) {
      console.warn(`Failed to fetch colors for @${cleanHandle}:`, error);
      handleColorsCache.set(cleanHandle, null); // don't re-ask every frame; boot clears
    } finally {
      handleColorsInFlight.delete(cleanHandle);
    }
    return null;
  })();
  handleColorsInFlight.set(cleanHandle, ask);
  return ask;
}

// Drop the cached color lines of every message this handle wrote or is
// mentioned in and ask for a relayout, so the next paint draws the handle in
// its colors.
function recolorHandle(cleanHandle) {
  const target = cleanHandle.toLowerCase();
  (chatClient?.messages || []).forEach((m) => {
    const from = m.from?.startsWith("@") ? m.from.slice(1) : m.from;
    if (from?.toLowerCase() === target || (m.text || "").toLowerCase().includes("@" + target)) {
      delete m._colorLineCache;
      delete m._colorLineHoverKey;
    }
  });
  messagesNeedLayout = true;
}

// 🧪 Snapshot for the e2e: which authors are cached (and with how many
// colors), where each visible author handle was painted and whether it went
// out in custom colors, plus the presence strip.
function chatTestSnapshot() {
  const messages = chatClient?.messages || [];
  const authors = {};
  messages.forEach((m) => {
    if (!m.from || m.from === "log") return;
    const h = m.from.startsWith("@") ? m.from.slice(1) : m.from;
    if (authors[h]) return;
    authors[h] = {
      cached: handleColorsCache.has(h),
      colors: handleColorsCache.has(h) ? (handleColorsCache.get(h)?.length ?? null) : undefined,
    };
  });
  return {
    ready: true,
    connecting: !!chatClient?.connecting,
    messageCount: messages.length,
    fetches: handleColorsFetches,
    authors,
    presence: chatClient?.onlineHandles || [],
    visible: messages
      .filter((m) => m._handleBox)
      .map((m) => ({ from: m.from, ...m._handleBox })),
  };
}

function installChatTestHook({ debug, query }) {
  chatTestChannel?.close();
  chatTestChannel = null;
  if (!debug && !query?.test) return;
  if (typeof BroadcastChannel === "undefined") return;
  chatTestChannel = new BroadcastChannel("ac-chat-test");
  chatTestChannel.onmessage = ({ data }) => {
    // The test seeds colors for an author it saw in the room, so the paint
    // path is proven without touching anyone's real colors.
    if (data?.type === "seed-colors" && data.handle && Array.isArray(data.colors)) {
      const h = data.handle.startsWith("@") ? data.handle.slice(1) : data.handle;
      handleColorsCache.set(h, data.colors);
      recolorHandle(h);
    }
    if (data?.type === "snapshot") chatTestChannel?.postMessage(chatTestSnapshot());
    // A message shown only in this browser, to look at how one renders (a
    // $code's live box, say). Never sent; gone on reload.
    if (data?.type === "local-message" && typeof data.text === "string" && testChatClient) {
      testChatClient.messages.push({ from: data.from || "@test", text: data.text.slice(0, 256), when: new Date().toISOString(), local: true });
      messagesNeedLayout = true;
      kidlispRepaint?.();
    }
  };
}

// 🔤 Chat Font System
// Available fonts for chat messages - each user can pick their preferred font
export const CHAT_FONTS = {
  "font_1": { 
    name: "Default",
    typeface: null, // null means use the default typeface
    rowHeight: null, // null means use typeface.blockHeight + 1
    timestampGap: 3,
    sample: "Aa Bb Cc",
  },
  "matrix": {
    name: "Matrix",
    typeface: "MatrixChunky8",
    rowHeight: 9, // 8px font + 1px spacing
    timestampGap: 2,
    sample: "▄▀ ██ ░▒",
  },
  "unifont": {
    name: "Unifont",
    typeface: "unifont", 
    rowHeight: 17, // 16px font + 1px spacing
    timestampGap: 6,
    sample: "你好 Привет",
  },
};

// Get row height for a specific font
function getFontRowHeight(fontId, defaultRowHeight) {
  const fontConfig = CHAT_FONTS[fontId];
  if (!fontConfig) return defaultRowHeight;
  return fontConfig.rowHeight ?? defaultRowHeight;
}

// Get typeface name for a specific font
function getFontTypeface(fontId) {
  const fontConfig = CHAT_FONTS[fontId];
  if (!fontConfig) return null;
  return fontConfig.typeface;
}



function getFontTimestampGap(fontId) {
  const fontConfig = CHAT_FONTS[fontId];
  if (!fontConfig) return 4;
  return fontConfig.timestampGap ?? 4;
}

// What the text looks like once the `\color\` markup is gone — the string to
// measure, so a measured width matches a drawn width. Shares one scanner with
// the renderer; measuring with a different notion of escaping than `write` uses
// is how a line ends up wider than the box it was fitted to.
function stripInlineColorCodes(s) {
  if (!s || typeof s !== "string") return "";
  return stripColorCodes(s);
}

let input, inputBtn, handleBtn, token, currentUserSub;
let chatMaxChars = 128; // Default chat char limit; overridable via options.maxChars
let showEmoji = false;
let inputHidden = false; // 📺 options.hideInput — TV/kiosk mode drops the whole footer
let messagesNeedLayout = true;
let reframePending = false;
let tapState = null;
let inputTypefaceName; // Store the typeface name for text input
let userSelectedFont = "font_1"; // Current user's selected chat font
let fontPickerOpen = false; // Is the font picker UI open?
let fontPickerBtnBounds = null; // Bounds for font button click detection
let fontPickerPanelBounds = null; // Bounds for font picker panel
let fontPickerItemBounds = []; // Bounds for each font option

// 📜 Scroll/drag tracking to prevent link taps after scrolling
let isDragging = false; // True when user is actively dragging/scrolling
let dragStartPos = null; // Position where drag started
let dragDistanceThreshold = 5; // Pixels moved before considered a scroll
let hoveredMessageIndex = null; // Index of message currently being hovered

// 📜 Inertial / bouncy scroll physics
let scrollVelocity = 0; // Current scroll velocity (pixels/frame)
let isFlinging = false; // True when inertial scroll is active
const SCROLL_FRICTION = 0.92; // Velocity multiplier per frame (lower = more friction)
const SCROLL_MIN_VELOCITY = 0.5; // Stop threshold
const BOUNCE_STIFFNESS = 0.15; // Spring constant for bounce-back
const BOUNCE_DAMPING = 0.7; // Damping for bounce oscillation
const MAX_OVERSCROLL = 60; // Max pixels past edge

let rowHeight;
const lineGap = 1,
  leftMargin = 6;
// Top chrome height. Defaults to 42; pieces can shrink it via options.topMargin
// (reset from options at the top of every paint, so it's per-piece, not sticky).
let topMargin = 42;

// Dynamic bottom margin based on selected font
function getBottomMargin(fontConfig, defaultBlockHeight) {
  const rowHeight = fontConfig?.rowHeight ?? (defaultBlockHeight + 1);
  return Math.max(33, rowHeight + 20); // At least 33px, or font height + padding
}

// Get the preview frame height when typing (fixed height regardless of font)
function getPreviewFrameHeight() {
  // Fixed height so preview doesn't grow past screen for larger fonts
  return 90; // Enough for ~6 lines at standard font + buttons
}

let messageSfx;
let ellipsisTicker;

let scroll = 0,
  totalScrollHeight,
  chatHeight;

// 🎨 Painting preview system
let paintingPreviewCache = new Map(); // Store loaded painting previews
let paintingLoadQueue = new Set(); // Track which paintings are being loaded
let paintingLoadProgress = new Map(); // Track loading progress (0-1) for each painting
// Hashtag-shaped text is only a painting after /api/painting-code confirms it.
// Keep confirmed 404s separate from broken image loads so ordinary hashtags
// collapse back to plain chat text instead of showing a broken preview.
let nonPaintingCodeCache = new Set();
// 🛑 Codes whose image load failed (bad slug, CORS, network). Without this the
// paint loop re-fires loadPaintingPreview every frame for a broken code,
// flooding the network + console and locking up the whole chat. Failures stick
// for the session; a reload clears them (so a fixed code can retry).
let paintingFailedCache = new Set();
const PAINTING_LOAD_MAX_ATTEMPTS = 1; // bad slug/404/CORS won't recover — one try
let paintingAttemptCounts = new Map();
let paintingAnimations = new Map(); // Track Ken Burns animation state for each painting
let modalPainting = null; // Track fullscreen modal painting { painting, code, metadata }
let modalJustOpened = false; // Prevent closing modal on the same click that opened it
let draftMessage = ""; // Store draft message text persistently

// 📎 Attach (+) menu — post a photo (#painting) now; video (!tape) is Phase 2.
// The button lives in the bottom bar between the handle button and the message
// field, the spot every chat app trains people to look for "add".
let attachMenuOpen = false;
let attachBtnBounds = null; // + button hit box
let attachMenuPanelBounds = null; // open-menu panel hit box
let attachMenuItemBounds = []; // per-item hit boxes
let attachUploading = false; // guard against overlapping uploads

// 🖱️ Hover cursor — open the precise crosshair outward with active.svg while
// the pen is over any interactive control. Tracks the
// current state so we only call cursor() on a change, not every frame.
let hoverCursorOn = false;
const CURSOR_ACTIVE = "url('/aesthetic.computer/cursors/active.svg') 12 12, pointer";
const CURSOR_PRECISE = "url('/aesthetic.computer/cursors/precise.svg') 12 12, auto";

// 🧬 Live KidLisp previews — a `$code` in a message runs, live, in a box
// under it (the stored piece itself, not a picture of it). The disk's
// kidlisp() region API does the work: it fetches and caches the source and
// carries a piece's animation across scrolls. Chat only confirms that the
// code is a stored piece first (so "$20" stays text and a typo never
// retries every frame), reserves the room, and caps how many run at once.
const KIDLISP_PREVIEW = 64; // the live box
const KIDLISP_PREVIEW_BAND = 74; // 4px gap + 64px + 6px, like the other previews
const KIDLISP_PER_MESSAGE = 3;
const KIDLISP_LIVE_MAX = 4; // running at once across the visible chat
const kidlispVerified = new Map(); // "$code" → "ok" | "missing" | "checking"
let kidlispPreviewHits = []; // { x, y, w, h, code } painted this frame
let kidlispRepaint = null;

// Off (2026-11-24): a laer-klokken window running one $air box grew its
// web process to 5.8 GB in ~10 minutes. Back on once the embedded kidlisp()
// path is proven not to leak.
const KIDLISP_PREVIEWS_ON = false;

function kidlispPreviewCodes(elements) {
  if (!KIDLISP_PREVIEWS_ON) return [];
  const codes = [];
  for (const el of elements || []) {
    if (el.type !== "kidlisp" || !/^\$[a-z0-9]*[a-z][a-z0-9]*$/i.test(el.text)) continue;
    const code = el.text.toLowerCase();
    if (codes.includes(code)) continue;
    const state = kidlispVerified.get(code);
    if (state === "ok") codes.push(code);
    else if (!state) verifyKidlispCode(code);
    if (codes.length === KIDLISP_PER_MESSAGE) break;
  }
  return codes;
}

function verifyKidlispCode(code) {
  kidlispVerified.set(code, "checking");
  fetch(`/api/store-kidlisp?code=${encodeURIComponent(code.slice(1))}`)
    .then((res) => {
      kidlispVerified.set(code, res.ok ? "ok" : "missing");
      if (res.ok) {
        messagesNeedLayout = true; // make room for the box
        kidlispRepaint?.();
      }
    })
    .catch(() => kidlispVerified.delete(code)); // offline: ask again later
}

// 📺 YouTube preview system
let youtubePreviewCache = new Map(); // Store loaded YouTube thumbnails
let youtubeLoadQueue = new Set(); // Track which videos are being loaded
let youtubeModalOpen = false; // Track if YouTube modal is open
let youtubeModalVideoId = null; // Current video in modal

// 🗣️ Pruttivox — a "vox" chip on @prutti's messages speaks them in his
// consented voice clone (server: /api/pruttivox, gates in
// marketing/klokkentales/SCORE.md). One message plays at a time; the word
// being spoken lights up. Word i in the server's timing table is displayed
// token i, so the highlight is an index lookup, not a text match.
const VOX_HANDLES = new Set(["prutti", "jeffrey"]);
const VOX_CHIP_GAP = 4;
const VOX_HIT_PAD = 2; // Grab room around the glyph — it is a touch target.

// The speaker glyph, its word tokens and its word clock live in lib/vox.mjs:
// rax's room chat draws and times a spoken line with the same code.
function voxIcon(ink, color, x, y) {
  for (const [bx, by, w, h] of voxIconBoxes()) ink(...color).box(x + bx, y + by, w, h);
}
let vox = null; // { messageId, phase: "loading"|"playing", words, tokens,
//                  prefix, playing, wordIndex, duration, awaitingProgress }

function voxable(message) {
  return (
    !message.deleted &&
    message.id &&
    VOX_HANDLES.has((message.from || "").replace(/^@/, "").toLowerCase())
  );
}

// 🔊 A linked sound gets the same chip — the difference is only what it plays,
// prutti's rendered voice or the file someone posted. The extensions are the
// ones `net.preload` decodes; flac is deliberately absent, it would load a
// chip that can only fail.
const VOX_LINK = /https?:\/\/[^\s]+\.(?:mp3|wav|ogg|m4a|webm)(?:\?[^\s]*)?/i;

function voxLink(message) {
  if (message.deleted || !message.id) return null;
  return message.text?.match(VOX_LINK)?.[0] || null;
}

// A posted file plays through lith's sound proxy. BIOS loads a sound with an
// <audio crossOrigin="anonymous"> and a fetch-and-decode, and a personal
// server that sends no Access-Control-Allow-Origin fails both: the chip went
// pale and nothing played. AC's own hosts already answer with CORS, so they
// play direct. `net.preload` reads the kind off `extension`; a query string
// would otherwise hide it.
function voxAudioSource(link) {
  const extension = link.split(/[?#]/)[0].split(".").pop().toLowerCase();
  let host = "";
  try { host = new URL(link).hostname; } catch { return link; }
  if (host === "aesthetic.computer" || host.endsWith(".aesthetic.computer")) return link;
  return { path: `/api/og-audio?url=${encodeURIComponent(link)}`, extension };
}

// A message's tappable width. `layout.width` measures the text box alone, but
// the vox and translate chips ride past the timestamp beyond that edge —
// without this the tap and hover gates never reach a chip on a message whose
// last line is shorter than its widest one.
function messageHitWidth(layout) {
  const voxRight = layout.vox ? layout.vox.x + layout.vox.width : 0;
  const trRight = layout.tr ? layout.tr.x + layout.tr.width : 0;
  return Math.max(layout.width, voxRight, trRight, layout.comments ? layout.comments.x + layout.comments.width : 0);
}

// 🌐 The translate chip, last in the tail: the language a tap shows, on a
// small plate. Blue while the original shows, amber while a translation does.
let translator = null; // (made in boot; lib/chat-translate.mjs)
const TR_PAD = 2;
const TR_INKS = {
  rest: { plate: [30, 60, 90], label: [130, 200, 240] },
  over: { plate: [45, 90, 130], label: [200, 240, 255] },
  translated: { plate: [90, 60, 20], label: [255, 200, 110] },
  translatedOver: { plate: [130, 90, 30], label: [255, 230, 170] },
};

function overChip(box, layout, e, pad = 0) {
  const x = layout.x + box.x;
  return e.x > x - pad && e.x < x + box.width + pad && e.y > box.y - pad && e.y < box.y + box.height + pad;
}

function voxStop() {
  if (!vox) return;
  vox?.playing?.kill?.(0.05);
  vox = null;
}

async function voxToggle(message, api) {
  if (vox && vox.messageId === message.id) {
    voxStop();
    return;
  }
  voxStop();
  const link = voxLink(message);
  const my = (vox = {
    messageId: message.id,
    phase: "loading",
    wordIndex: -1,
    linked: !!link, // A linked file plays as itself — no words to follow.
    prefix: (message.from || "").length + 1, // fullMessage = from + " " + text
  });
  try {
    let audio = link && voxAudioSource(link);
    if (!audio) {
      const res = await fetch(`/api/pruttivox?id=${encodeURIComponent(message.id)}`);
      if (!res.ok) throw new Error(`pruttivox ${res.status}`);
      const data = await res.json();
      if (vox !== my) return; // Superseded while loading.
      my.words = data.words || [];
      my.tokens = voxTokenize(message.text);
      my.duration = data.duration || 0;
      audio = data.audio;
    }
    const sfx = await api.net.preload(audio);
    if (vox !== my) return;
    my.playing = api.sound.play(sfx, undefined, {
      kill: () => {
        if (vox === my) vox = null;
      },
    });
    // A linked file carries no timing table, so its length comes from the
    // decoded buffer. `sim` reads it off the key each frame until it appears —
    // BIOS reports it when the background decode lands, which can be after the
    // sound is already audible.
    my.key = sfx;
    my.startedAt = performance.now();
    my.phase = "playing";
    console.log("🗣️ Vox playing:", message.id, link || `${my.words.length} words`);
  } catch (err) {
    console.warn("🗣️ Vox failed:", err);
    if (vox === my) vox = null;
  }
}

// The word being spoken, as synthetic paint elements — one per wrapped line
// it touches. The offsets come back in the space the paint loop counts in
// (accumulated line lengths), which drifts from source offsets as soon as a
// message carries a hard newline: `text.box` consumes those without emitting
// a character. `tb.charMap` is the honest map from column back to source.
function voxWordElementsFor(message) {
  if (
    !vox ||
    vox.phase !== "playing" ||
    vox.messageId !== message.id ||
    vox.wordIndex < 0
  ) {
    return [];
  }
  const token = vox.tokens?.[vox.wordIndex];
  const tb = message.tb;
  if (!token || !tb?.charMap) return [];
  // The voice speaks the original; a translation on screen has other words.
  if (translator && translator.text(message) !== message.text) return [];
  const from = token.start + vox.prefix;
  const to = token.end + vox.prefix;
  // A word living inside a parsed element (a spoken URL, say) keeps that
  // element's color — two color splices over one range corrupt the line.
  const parsed = message._parsedElements || [];
  if (parsed.some((el) => el.start < to && el.end > from)) return [];

  const spans = [];
  let acc = 0;
  for (let line = 0; line < tb.lines.length; line += 1) {
    const map = tb.charMap[line] || [];
    let first = -1;
    let last = -1;
    for (let col = 0; col < map.length; col += 1) {
      if (map[col] >= from && map[col] < to) {
        if (first < 0) first = col;
        last = col + 1;
      }
    }
    if (first >= 0) {
      spans.push({ type: "voxword", start: acc + first, end: acc + last });
    }
    acc += tb.lines[line].length;
  }
  return spans;
}
// 🔗 The url is its own progress bar: the characters already heard take the
// spoken colour and the rest stay url-blue, so a long clip reads its position
// off the text it came from. The parsed url element is *split* rather than
// overlaid — two colour splices across one range corrupt the line, which is
// the same reason voxWordElementsFor bows out inside a parsed element.
function voxLinkElementsFor(message) {
  if (!vox || vox.phase !== "playing" || !vox.linked) return [];
  if (vox.messageId !== message.id || !vox.played) return [];
  const parsed = message._parsedElements || [];
  const url = parsed.find((el) => el.type === "url");
  if (!url) return [];
  const cut = url.start + Math.round(vox.played * (url.end - url.start));
  if (cut <= url.start || cut >= url.end) return [];
  return parsed.flatMap((el) =>
    el === url
      ? [{ ...el, end: cut, type: "voxplayed" }, { ...el, start: cut }]
      : [el],
  );
}

let commentsModalOpen = false;
let domApi = null; // Store dom API reference for modal
let jumpApi = null; // Store jump reference for iOS external-link fallback
let sendApi = null; // Store send reference (used by receive() for tape callbacks)
let noticeApi = null; // Store notice reference (used by receive() for tape callbacks)
let netPreload = null; // Store net.preload reference for YouTube loading
let globalYoutubeThumbCache = null;

if (typeof globalThis !== "undefined") {
  if (!globalThis.__acYoutubeThumbCache) {
    globalThis.__acYoutubeThumbCache = new Map();
  }
  globalYoutubeThumbCache = globalThis.__acYoutubeThumbCache;
}

// 🔗 Open Graph link preview system
let ogPreviewCache = new Map(); // Store loaded OG metadata { url, title, image, imageData }
let ogLoadQueue = new Set(); // Track which URLs are being loaded
let globalOgPreviewCache = null;

const LINK_PREVIEW_WIDTH = 120;
let preferredLinkPreviewWidth = LINK_PREVIEW_WIDTH;

function linkPreviewSize(screen) {
  const width = Math.max(1, Math.min(preferredLinkPreviewWidth, screen.width - 12));
  const height = Math.round(width * 9 / 16);
  return { width, height, youtubeBand: height + 6, ogBand: height + 16 };
}

function ogPreviewBand(urls, screen) {
  let favicon = false;
  for (const url of urls) {
    const cached = ogPreviewCache.get(url) || globalOgPreviewCache?.get(url);
    if (!cached || cached.failed) continue;
    if (cached.imageData) return linkPreviewSize(screen).ogBand;
    favicon ||= Boolean(cached.faviconData);
  }
  return favicon ? 48 : 0;
}

if (typeof globalThis !== "undefined") {
  if (!globalThis.__acOgPreviewCache) {
    globalThis.__acOgPreviewCache = new Map();
  }
  globalOgPreviewCache = globalThis.__acOgPreviewCache;
}

//  Link confirmation modal system
// { type: "prompt"|"url"|"handle"|"kidlisp"|"painting", text: string, action: function }
let linkConfirmModal = null;

// 📋 Message copy modal system
// { message: string, from: string, copied: boolean, error: boolean }
let messageCopyModal = null;
// ✏️ While re-editing one of your own messages: { id, opened } — `opened`
// flips true once the keyboard is up, so closing it cancels the edit.
let editingMessage = null;
let deleteAllowed = true; // Delete is allowed by default in all chat contexts
let fightChallengeSocket = null;
// A piece can only hold one session-socket receiver, and chat.boot claims it
// (for fight challenges) after an await. A host piece that also needs the
// socket passes `onSocket` to boot and hears every message here instead,
// with the socket itself as the fourth argument. (lairk does.)
let socketListener = null;
let fightChallengeReady = false;
let fightPendingInvite = null;

// 📰 News ticker system
let newsHeadlines = []; // Array of { title, code, user } from news.aesthetic.computer
let newsTickerText = "Report a story"; // Default/fallback text for headlines row
let newsActivityText = ""; // Second row: recent activity/comments
let newsTickerBounds = null; // { x, y, w, h } for click detection
let newsTickerHovered = false; // Hover state for visual feedback
let newsFetchPromise = null; // Track fetch to avoid duplicate requests

// 📻 Mini-player system — station presets (selected per chat via options.radio)
const RADIO_STATIONS = {
  r8dio: {
    label: "r8Dio",
    streamUrl: "https://s3.radio.co/s7cd1ffe2f/listen",
    streamId: "chat-r8dio-stream",
    // radio.co sends Access-Control-Allow-Origin, so we can use crossOrigin
    // and get a real frequency analyser for the visualizer bars.
    cors: true,
    metadataUrl: "https://public.radio.co/stations/s7cd1ffe2f/status",
    parseTrack: (data) => data?.current_track?.title || "",
    labelBg: [35, 25, 18],
    labelBgHover: [50, 35, 25],
    labelFg: [255, 150, 50],
    labelFgHover: [255, 180, 80],
    contentBg: [28, 22, 18],
    contentBgHover: [40, 30, 25],
    separator: [80, 60, 50, 150],
    underline: [255, 150, 50, 180],
    buttonBg: [55, 40, 25],
    buttonBgHover: [80, 55, 35],
    buttonOutline: [100, 70, 45],
    buttonOutlineHover: [140, 100, 60],
    iconColor: [255, 160, 80],
    iconColorHover: [255, 200, 120],
    loadingColor: [255, 200, 100],
    barGradient: (t) => [
      Math.floor(200 + t * 55),
      Math.floor(100 + t * 80),
      Math.floor(30 + t * 40),
    ],
    barIdle: [80, 50, 30],
    statusColor: [255, 180, 80],
    statusDim: [180, 140, 100],
    statusIdleOn: [255, 180, 80],
    statusIdleOff: [120, 90, 60],
  },
  bj: {
    label: "KPBJ",
    streamUrl: "https://stream.kpbj.fm/",
    streamId: "chat-kpbj-stream",
    // KPBJ runs vanilla Icecast 2.4.4 without CORS headers — skip crossOrigin
    // so we connect in one round-trip. Visualizer uses the synthetic waveform
    // fallback since we can't hook up createMediaElementSource.
    cors: false,
    metadataUrl: "https://www.kpbj.fm/api/stream/metadata",
    parseTrack: (data) => {
      const source = data?.icestats?.source;
      if (!source) return "";
      if (source.artist && source.title) return `${source.artist} - ${source.title}`;
      return source.title || source.server_name || "";
    },
    labelBg: [20, 30, 45],
    labelBgHover: [35, 50, 70],
    labelFg: [255, 200, 140],
    labelFgHover: [255, 230, 180],
    contentBg: [18, 26, 38],
    contentBgHover: [30, 40, 55],
    separator: [60, 80, 110, 150],
    underline: [255, 200, 140, 180],
    buttonBg: [40, 55, 75],
    buttonBgHover: [60, 80, 105],
    buttonOutline: [90, 120, 150],
    buttonOutlineHover: [130, 165, 200],
    iconColor: [255, 210, 150],
    iconColorHover: [255, 230, 190],
    loadingColor: [255, 220, 150],
    barGradient: (t) => [
      Math.floor(200 + t * 55),
      Math.floor(150 + t * 80),
      Math.floor(100 + t * 100),
    ],
    barIdle: [60, 80, 100],
    statusColor: [255, 210, 150],
    statusDim: [180, 180, 180],
    statusIdleOn: [255, 210, 150],
    statusIdleOff: [100, 120, 145],
  },
};
let activeRadioStation = "bj"; // default; overridden by options.radio
const radioConfig = () => RADIO_STATIONS[activeRadioStation] || RADIO_STATIONS.bj;
let r8dioEnabled = false; // Whether radio mini-player is shown
let r8dioPlaying = false;
let r8dioLoading = false;
let r8dioError = null;
let r8dioState = "idle"; // idle | connecting | loading | buffering | ready | playing | stalled | error
let r8dioVolume = 0.5;
let r8dioTrack = ""; // Current track/program title
let r8dioLastMetadataFetch = 0;
let r8dioFrequencyData = [];
let r8dioWaveformData = [];
let r8dioBars = []; // Visualization bars
let r8dioNoAnalyserCount = 0;
let r8dioAnimPhase = 0;
let r8dioPlayerBounds = null; // { x, y, w, h } for click detection
let r8dioPlayBtnBounds = null; // Play/pause button bounds
let r8dioVolSliderBounds = null; // Volume slider bounds
let r8dioHovered = false; // Hover over player area
let r8dioPlayHovered = false; // Hover over play button
let r8dioVolDragging = false; // Dragging volume
const R8DIO_BAR_COUNT = 16; // Fewer bars for compact display
const R8DIO_METADATA_INTERVAL = 15000;

//  @handle autocomplete
let handleAutocomplete = null;

function buildScaledPreview(imageData, targetW, targetH, api) {
  if (!imageData || !api?.painting) return null;
  const imgWidth = imageData.width || imageData.w || 0;
  const imgHeight = imageData.height || imageData.h || 0;
  if (!imgWidth || !imgHeight) return null;
  const scaleX = targetW / imgWidth;
  const scaleY = targetH / imgHeight;
  const scaleFactor = Math.min(scaleX, scaleY);
  if (!Number.isFinite(scaleFactor) || scaleFactor <= 0) return null;
  const scaledW = imgWidth * scaleFactor;
  const scaledH = imgHeight * scaleFactor;
  const offsetX = (targetW - scaledW) / 2;
  const offsetY = (targetH - scaledH) / 2;
  return api.painting(targetW, targetH, (p) => {
    p.paste(imageData, floor(offsetX), floor(offsetY), scaleFactor);
  });
}

// 📎 Downscale a bitmap so its longest side is <= maxDim. Keeps the upload and
// the inline chat preview small (phone photos are huge). Returns the original
// when it already fits.
function scaleBitmapDown(api, bmp, maxDim) {
  const w = bmp.width || bmp.w || 0;
  const h = bmp.height || bmp.h || 0;
  if (!w || !h || (w <= maxDim && h <= maxDim)) return bmp;
  const scale = Math.min(maxDim / w, maxDim / h);
  const nw = max(1, floor(w * scale));
  const nh = max(1, floor(h * scale));
  return api.painting(nw, nh, (p) => p.paste(bmp, 0, 0, scale)) || bmp;
}

// 📎 Append text (e.g. a "#code") to the chat input as a pending draft so the
// user can add a caption before sending. Mirrors the @handle autocomplete
// insert path (set text → snap → keyboard:text:replace) and updates the draft
// the bottom "Enter message" button shows.
function insertIntoInput(str, send) {
  if (!input) return;
  let cur = input.text || "";
  if (cur === "...") cur = ""; // ignore the empty call-to-action placeholder
  const sep = cur.length > 0 && !/\s$/.test(cur) ? " " : "";
  input.text = cur + sep + str;
  draftMessage = input.text;
  input.addUserText?.(input.text);
  input.snap?.();
  send?.({ type: "keyboard:text:replace", content: { text: input.text } });
}

// 📎 Upload a picked/dropped bitmap as a painting and drop its #code into the
// input. Reuses the same pipeline as print/mug (api.upload → track-media short
// code), which the chat already renders inline as a 64px preview.
async function attachImage(bitmap, api, send, handle) {
  if (!bitmap || !bitmap.pixels || attachUploading) return;
  if (!handle?.()) {
    api.notice?.("NO HANDLE", ["red", "yellow"]);
    return;
  }
  attachUploading = true;
  try {
    api.notice?.("UPLOADING…", ["yellow", 0]);
    const img = scaleBitmapDown(api, bitmap, 1024);
    // Must match the painting convention `painting-<dotted-timestamp>.png`
    // (same as uploadPainting). The "painting-" prefix routes it into the
    // /painting/ folder and the dotted timestamp becomes the stored slug, so
    // the inline preview loader (get.painting(slug).by(handle)) can resolve it.
    const filename = `painting-${api.num.timestamp()}.png`;
    const data = await api.upload(filename, {
      pixels: img.pixels,
      width: img.width || img.w,
      height: img.height || img.h,
    });
    if (data?.code) {
      insertIntoInput(`#${data.code}`, send);
      api.notice?.("ATTACHED");
    } else {
      api.notice?.("UPLOAD ERROR", ["red", "yellow"]);
    }
  } catch (err) {
    console.error("📎 attachImage failed:", err);
    api.notice?.("UPLOAD ERROR", ["red", "yellow"]);
  } finally {
    attachUploading = false;
  }
}

const MAX_TAPE_DURATION = 30; // seconds — must match the server cap.

// 📎 Upload a picked camera-roll clip as an MP4-backed !tape and drop its
// !code into the input. Mirrors attachImage, but the clip bytes are posted
// straight through the tape pipeline (no frame/zip step). The track-tape
// mint happens in bios; we await its `chat:video-tape:posted` /
// `tape:post-error` callbacks in receive() to finish (insert code / show error).
async function attachVideo(file, api, send, handle) {
  if (!file || file.kind !== "video" || !file.data || attachUploading) return;
  if (!handle?.()) {
    api.notice?.("NO HANDLE", ["red", "yellow"]);
    return;
  }
  if ((file.duration || 0) > MAX_TAPE_DURATION) {
    api.notice?.(`VIDEO TOO LONG (MAX ${MAX_TAPE_DURATION}s)`, ["red", "yellow"]);
    return;
  }
  attachUploading = true;
  try {
    api.notice?.("UPLOADING…", ["yellow", 0]);
    send({
      type: "upload-video-tape",
      content: {
        data: file.data,
        mime: file.mime,
        duration: file.duration,
        callback: "chat:video-tape:posted",
      },
    });
    // attachUploading clears in receive() when the callback arrives.
  } catch (err) {
    console.error("📎 attachVideo failed:", err);
    api.notice?.("UPLOAD ERROR", ["red", "yellow"]);
    attachUploading = false;
  }
}

// An embedded room can paint while an older worker loads the fallback.
let parseMessageElementsShared = () => [];

async function boot(
  {
    api,
    ui,
    send,
    handle,
    gizmo,
    notice,
    authorize,
    user,
    screen,
    chat,
    sound,
    net,
    store,
    typeface,
    params,
    hud,
    dom,
    debug,
    query,
  },
  otherChat,
  options,
) {
  commentsModalOpen = false;
  helpRoom = !otherChat;
  communityButton = helpRoom ? new ui.Button() : null;
  // Clear handle colors cache on each boot so edits are picked up.
  handleColorsCache.clear();
  handleColorsInFlight.clear();
  handleColorsFetches = 0;
  editingMessage = null; // A pending re-edit never survives a piece switch.
  showEmoji = options?.emoji === true;
  chatMaxChars = options?.maxChars || 128;
  send({ type: "keyboard:set-max-chars", content: chatMaxChars });

  // Capture send/notice for receive() (tape upload callbacks land there).
  sendApi = send;
  noticeApi = notice;

  // Store dom API reference for YouTube modal
  domApi = dom;

  // Store net.preload reference for YouTube thumbnail loading in paint()
  netPreload = net.preload;
  
  // Set clean label without params
  if (helpRoom) {
    hud.label("help");
  } else if (params && params.length > 0) {
    hud.label("chat");
  }

  // 📱 QR code in the top-left corner, to the left of the HUD label.
  hud.qr(helpRoom ? null : "https://aesthetic.computer/chat");

  rowHeight = typeface.blockHeight + 1;

  const client = otherChat || chat;
  chatClient = client;
  // An older worker can still open this piece during a release.
  parseMessageElementsShared = chat?.parseMessageElements ??
    (await import("../lib/chat-highlighting.mjs")).parseMessageElements;
  installChatTestHook({ debug, query });

  // 🌐 `options.translate`: `{ auto: ["da"] }` shows those languages already
  // translated; `false` leaves the room without chips.
  translator = options?.translate === false
    ? null
    : createTranslator({ auto: options?.translate?.auto || [], onChange: () => refresh(client) });

  // Store typeface name from options if provided
  if (options?.typeface) {
    inputTypefaceName = options.typeface;
  }

  // console.log("💬 Chat booting...");
  scroll = store["chat:scroll"] || 0; // Memoize scroll.
  reframePending = false;
  
  // 🔤 Load saved font preference
  userSelectedFont = store["chat:font"] || "font_1";
  if (!CHAT_FONTS[userSelectedFont]) {
    userSelectedFont = "font_1"; // Fallback to default if invalid
  }
  
  // 📝 Prefill message from URL params (e.g., chat~hey~@jeffrey~message)
  if (params && params.length > 0) {
    draftMessage = params.join(" ");
  }
  
  // Calculate dynamic bottom margin based on selected font
  const selectedFontConfig = CHAT_FONTS[userSelectedFont];
  const bottomMargin = inputHidden ? hiddenBottom() : getBottomMargin(selectedFontConfig, typeface.blockHeight);

  // TODO: Now make it so that you see the last chat message
  //       as a button under the piece name.

  // 🥅 Preload messageReceived sound.
  net
    .preload("chat_1")
    .then((sfx) => (messageSfx = sfx))
    .catch((err) => console.warn("Could not preload:", err)); // and key sounds.

  // � Load MatrixChunky8 font for timestamps
  if (api.Typeface) {
    const matrixFont = new api.Typeface("MatrixChunky8");
    await matrixFont.load(net.preload);
  }

  // Prefetch handle colors for existing messages
  const uniqueHandles = new Set();
  client.messages.forEach(msg => {
    if (msg.from && msg.from !== "log") {
      const cleanHandle = msg.from.startsWith("@") ? msg.from.slice(1) : msg.from;
      uniqueHandles.add(cleanHandle);
    }
  });

  // Fetch colors for all unique handles (async, non-blocking). The room's
  // history usually lands after boot, so the paint loop asks again for any
  // author it meets later — this only warms what is already here.
  uniqueHandles.forEach(handle => {
    fetchHandleColors(handle).catch(err => {
      console.warn(`Failed to prefetch colors for @${handle}:`, err);
    });
  });

  // �🗨️ Chat Networking

  // Get the user token for sending authorized messages.
  currentUserSub = user?.sub;
  try {
    token = await authorize();
    // console.log("🔐 Authorized token:", token);
  } catch (err) {
    // console.error("🟥 Unauthorized.");
  }

  // `fight @handle` works in both chat and laklok because laklok inherits this
  // module. Authentication is independently verified by the fight coordinator;
  // neither chat text nor a client-supplied handle can authorize a challenge.
  socketListener = options?.onSocket || null;
  fightChallengeSocket = net.socket((_id, type, content) => {
    socketListener?.(_id, type, content, fightChallengeSocket);
    if (type.startsWith("connected") && token) {
      fightChallengeSocket.send("fight:auth", { token });
    } else if (type === "fight:auth:ok") {
      fightChallengeReady = true;
    } else if (type === "fight:challenge:incoming") {
      const data = typeof content === "string" ? JSON.parse(content) : content;
      fightPendingInvite = data.inviteId;
      notice(`FIGHT FROM ${data.from} — TYPE FIGHT ACCEPT`, ["orange", 0]);
    } else if (type === "fight:challenge:closed") {
      fightPendingInvite = null;
      notice("FIGHT DECLINED", ["orange", 0]);
    } else if (type === "fight:error") {
      const data = typeof content === "string" ? JSON.parse(content) : content;
      notice(data.message || "FIGHT UNAVAILABLE", ["red", "yellow"]);
    }
  });

  // 🟢 Connected...
  // chat.connected(() => {
  //   console.log("💬 Connected... computing layout!");
  // });

  // 🤖 Runs on every message...
  client.receiver = (id, type, content, extra) => {
    if (type === "connected") {
      // The server states its own limit in the handshake — see
      // shared/chat-capabilities.mjs. Older servers omit it, so the
      // hardcoded default above stays as the fallback.
      const advertised = content?.capabilities?.maxChars;
      if (advertised && advertised !== chatMaxChars) {
        console.log(
          "💬 Chat limit from server:",
          advertised,
          `(${content.capabilities.countedAs})`,
        );
        chatMaxChars = advertised;
        send({ type: "keyboard:set-max-chars", content: chatMaxChars });
      }
      // 🎨 The room's history is here now — ask once per author, on- or
      // off-screen, so no handle is met before its colors are known.
      client.messages.forEach((m) => fetchHandleColors(m.from).catch(() => {}));
      messagesNeedLayout = true;
      return;
    }

    if (type === "muted") {
      notice("MUTED", ["red", "yellow"]);
      return;
    }

    if (type === "too-long") {
      notice("TOO LONG", ["red", "yellow"]);
      return;
    }

    if (type === "unauthorized") {
      notice("Unauthorized", ["red", "yellow"]);
      return;
    }

    if (type === "message") {
      const msg = content; // Pre-transformed and stored.
      if (messageSfx) sound.play(messageSfx, sound.chatHit(msg?.text));
      fetchHandleColors(msg?.from).catch(() => {}); // a new voice: ask once
      // delete store["chat:scroll"]; // Reset scroll on new message?
      // return;
    }

    // 🎨 Someone re-dyed their handle — the lib parsed it; the cache lives here.
    if (type === "handle:colors" && content?.handle) {
      const h = content.handle.startsWith("@") ? content.handle.slice(1) : content.handle;
      const colors = Array.isArray(content.colors) && content.colors.length > 0 ? content.colors : null;
      handleColorsCache.set(h, colors);
      recolorHandle(h);
    }

    if (extra?.layoutChanged) messagesNeedLayout = true;
    // console.log("🌠 Message received:", id, type, content);
  };

  // chat.disconnect = () => {}; // This is also part of the API.

  // ✍️️️ Text Input
  input = new ui.TextInput(
    api,
    "...", // This empty call-to-action prompt will not be shown.
    async (text) => {
      text = text.replace(/\s+$/, ""); // Trim trailing whitespace.

      // Clear text, hide cursor block, and close keyboard immediately so the
      // panel hides on Enter even when the submit handler is async (e.g.
      // aa.mjs awaits a streaming SSE reply — without this the panel would
      // stay open for the entire response).
      input.text = "";
      draftMessage = ""; // Clear draft
      input.showBlink = false;
      input.mute = true;
      if (handleAutocomplete) handleAutocomplete.hide(); // 🔍 Clear autocomplete state
      // Also clear the DOM textarea — without this the native keyboard
      // keeps the submitted text when it re-opens, and TextInput's sync
      // brings it right back into `input.text`.
      send({ type: "keyboard:text:replace", content: { text: "" } });
      console.log("⌨️🔴 [chat.mjs] sending keyboard:close - reason: message sent");
      send({ type: "keyboard:close" });

      // ✏️ Re-edit in flight — this submit rewrites an existing message
      // instead of posting a new one (and never triggers command words).
      if (editingMessage) {
        const editing = editingMessage;
        editingMessage = null;
        if (text.length) {
          client.server.send("chat:edit", {
            id: editing.id,
            text,
            token,
            sub: user.sub,
          });
          options?.onAction?.("message_edit_requested");
          notice("EDITED");
        }
        return;
      }

      // 📻 Radio command words — type `bj`, `r8dio`, `radio`, or `radio off`
      // to start/stop the mini-player without reaching for the button.
      // A room can turn them off (`radioCommands: false`): laklok has no player.
      const radioCmd = options?.radioCommands === false ? null : parseRadioCommand(text);
      if (radioCmd) {
        applyRadioCommand(radioCmd, message => {
          send(message);
          if (message.type === "stream:play") options?.onAction?.("radio_play_requested");
          if (message.type === "stream:pause") options?.onAction?.("radio_pause_requested");
        });
        notice(radioCmd.toast || "", ["orange", 0]);
        return;
      }

      const fightCommand = parseFightCommand(text);
      if (fightCommand) {
        if (!handle() || !token || !fightChallengeReady) notice("FIGHT LOGIN REQUIRED", ["red", "yellow"]);
        else if (fightCommand.action === "challenge") {
          jumpApi?.(`menu-fighter:challenge:${fightCommand.target.replace(/^@/, "")}`);
        } else if (!fightPendingInvite) {
          notice("NO FIGHT REQUEST", ["red", "yellow"]);
        } else if (fightCommand.action === "accept") {
          jumpApi?.(`menu-fighter:invite:${fightPendingInvite}`);
        } else {
          fightChallengeSocket?.send("fight:challenge:reply", {
            inviteId: fightPendingInvite, accept: false, manifest: FIGHT_MANIFEST,
          });
          fightPendingInvite = null;
        }
        return;
      }

      // Pieces inheriting chat.mjs (e.g. aa.mjs) may pass a custom submit
      // handler so they can route the typed text somewhere other than the
      // chat-system server. If provided, it owns the send. Fire-and-forget
      // so that awaiting the submit callback (and thus TextInput.run →
      // deactivate) doesn't block on async handlers like aa.mjs's SSE
      // stream — otherwise the input panel stays "live" the whole reply.
      if (options?.submitHandler) {
        Promise.resolve(
          options.submitHandler(text, {
            token,
            sub: user?.sub,
            font: userSelectedFont,
          }),
        ).catch((err) => console.error("submitHandler failed:", err));
      } else {
        const currentHandle = handle();
        if (!currentHandle) {
          notice("NO HANDLE", ["red", "yellow"]);
        } else {
          // Send the chat message with user's selected font
          client.server.send(`chat:message`, {
            text,
            token,
            sub: user.sub,
            font: userSelectedFont, // 🔤 Include selected font
          });
          options?.onAction?.("message_send_requested");
          notice("SENT");
        }
      }
    },
    {
      layoutText: showEmoji ? emojiDraftLayout : undefined,
      // autolock: false,
      // wrap,
      // 🔤 Use saved font preference (or fallback to inputTypefaceName or font_1)
      font: CHAT_FONTS[userSelectedFont]?.typeface || inputTypefaceName || "font_1",
      scheme: {
        text: 255,
        background: [0, 180],
        block: 255,
        highlight: 0,
        guideline: [255, 128],
      },
      // copied,
      // activated,
      // didReset: () => {
      // messageComplete = true;
      // },
      // gutterMax,
      // lineSpacing,
      hideGutter: false,
      closeOnEmptyEnter: true,
    },
  );

  // Set prefilled text if draftMessage was set from params
  if (draftMessage) {
    input.text = draftMessage;
    input.addUserText(draftMessage); // Also set lastUserText so it persists on activation
    input.snap(); // Move cursor to end of prefilled text
  }

  const currentHandle = handle();
  const handleText = currentHandle || "Log in";
  handleBtn = new ui.TextButton(handleText, { 
    left: 0, 
    bottom: 0,
    screen 
  });
  
  // Simple button for "Enter message"
  inputBtn = new ui.Button(
    0,
    screen.height - bottomMargin + 2,
    screen.width / 2,
    bottomMargin - 2,
  );

  ellipsisTicker = new gizmo.EllipsisTicker();

  // 🔍 Initialize @handle autocomplete
  // A bare "@" lists the room: newest speaker first, then whoever is present.
  handleAutocomplete = createHandleAutocomplete({
    room: () => roomRoster(
      chatClient?.messages,
      [...(chatClient?.onlineHandles || []), ...(chatClient?.hereHandles || [])],
      handle(),
    ),
  });

  // 📰 News ticker deprecated — skip fetch unless explicitly enabled
  fetchNewsHeadlines();

  send({ type: "keyboard:soft-lock" });
}

// 📰 Fetch news headlines from the API
async function fetchNewsHeadlines() {
  if (newsFetchPromise) return newsFetchPromise; // Avoid duplicate fetches
  
  newsFetchPromise = (async () => {
    try {
      // Fetch all posts with recent comments
      const response = await fetch("https://news.aesthetic.computer/api/news/posts?limit=10&sort=new&includeRecentComments=2");
      if (!response.ok) throw new Error(`HTTP ${response.status}`);
      const data = await response.json();
      
      if (data.posts && data.posts.length > 0) {
        // Store all headlines with comments
        newsHeadlines = data.posts.map(post => ({
          title: post.title,
          code: post.code,
          user: post.user,
          commentCount: post.commentCount ?? 0,
          score: post.score ?? 0,
          recentComments: post.recentComments || [],
        }));
        
        // Row 1: ALL Headlines with dash separator (MatrixChunky8 compatible)
        newsTickerText = newsHeadlines.map(h => h.title).join(" - ");
        
        // Row 2: Recent comment snippets from all stories
        const commentSnippets = newsHeadlines.flatMap(h => 
          (h.recentComments || []).map(c => {
            const handle = c.handle || 'anon';
            const text = (c.text || '').slice(0, 40);
            return `${handle}: "${text}${c.text?.length > 40 ? '…' : ''}"`;
          })
        );
        
        if (commentSnippets.length > 0) {
          newsActivityText = commentSnippets.slice(0, 6).join(" · ");
        } else {
          newsActivityText = `${newsHeadlines.length} stories · Submit yours!`;
        }
      } else {
        newsHeadlines = [];
        newsTickerText = "No stories yet — be the first to report!";
        newsActivityText = "Submit a story at news.aesthetic.computer";
      }
    } catch (err) {
      console.warn("📰 Failed to fetch news:", err.message);
      newsHeadlines = [];
      newsTickerText = "Report a story";
      newsActivityText = "news.aesthetic.computer";
    }
    newsFetchPromise = null;
  })();
  
  return newsFetchPromise;
}

// 🕰️ The "last here" presence line: [{ handle, label }] → each handle in its
// own colors (or the theme's handle pink) followed by its label ("now", "12m").
// Stops with "…" before anything would cross `right`.
function paintPresenceRecent(entries, { ink, text, theme, x, y, right, fg }) {
  const font = "MatrixChunky8";
  const put = (str, at, col) => {
    ink(0, 0, 0, 180).write(str, { x: at + 1, top: y + 1 }, false, undefined, false, font);
    (Array.isArray(col) ? ink(...col) : ink(col)).write(str, { x: at, top: y }, false, undefined, false, font);
    return at + text.width(str, font);
  };
  const pink = theme?.handle || [255, 192, 203];
  for (let i = 0; i < entries.length; i++) {
    const name = String(entries[i].handle || "").replace(/^@/, "");
    if (!name) continue;
    const h = "@" + name;
    const sep = i > 0 ? " · " : "";
    const tail = " " + entries[i].label;
    if (x + text.width(sep + h + tail, font) > right) {
      if (i > 0 && x + text.width(" …", font) <= right) put(" …", x, fg);
      break;
    }
    if (sep) x = put(sep, x, fg);
    const colors = handleColorsCache.get(name);
    if (colors === undefined) fetchHandleColors(name).catch(() => {});
    for (let c = 0; c < h.length; c++) {
      const col = colors?.[c];
      x = put(h[c], x, col ? [col.r, col.g, col.b] : pink);
    }
    x = put(tail, x, fg);
  }
}

function paint(
  {
    api,
    ink,
    wipe,
    text,
    screen,
    leaving,
    chat,
    mask,
    unmask,
    geo: { Box },
    handle,
    help,
    hud,
    typeface,
    pen,
    num,
    piece,
    store,
    paste,
    needsPaint,
  },
  options,
) {
  const client = options?.otherChat || chat;
  if (chatTestChannel) testChatClient = client;
  // Closed to new messages on 2026.11.18: the scrollback stays readable, a big
  // CLOSED band sits above and below it, and the one way forward is the
  // Laklok button. The top band holds CLOSED, the date line and the button.
  if (helpRoom) {
    closedSize = closedScale(text, screen);
    const capH = closedSize * typeface.blockHeight;
    const closedTop = 20 + capH + 4 + 12 + 16 + 6;
    closedBottom = capH + 12;
    options = {
      hideChrome: true,
      topMargin: closedTop,
      hideInput: true,
      presenceOverride: "", // no live counter in a closed room
      ...options,
    };
  }

  // Per-piece top chrome height (laklok shrinks it). Reset every frame so the
  // override never leaks to other chat pieces in the same session.
  topMargin = options?.topMargin ?? 42;
  const nextPreviewWidth = options?.linkPreviewWidth ?? LINK_PREVIEW_WIDTH;
  if (preferredLinkPreviewWidth !== nextPreviewWidth) messagesNeedLayout = true;
  preferredLinkPreviewWidth = nextPreviewWidth;

  // Pick radio station per chat (default "bj"/KPBJ; laer-klokken sets "r8dio")
  inputHidden = options?.hideInput === true;
  if (options?.radio && RADIO_STATIONS[options.radio]) {
    activeRadioStation = options.radio;
  }

  // Calculate dynamic bottom margin based on selected font
  const selectedFontConfig = CHAT_FONTS[userSelectedFont] || CHAT_FONTS["font_1"];
  const bottomMargin = inputHidden ? hiddenBottom() : getBottomMargin(selectedFontConfig, typeface.blockHeight);
  
  // User-selected font is only for NEW messages being typed, not for rendering existing messages
  const typefaceName = selectedFontConfig.typeface;
  const currentRowHeight = selectedFontConfig.rowHeight ?? (typeface.blockHeight + 1);
  
  // Default theme
  const defaultTheme = {
    background: [100, 100, 145],
    chromeBg: [100, 100, 145], // Match background — no banners above/below fold (like laer-klokken)
    lines: [90, 200, 150, 48],
    scrollbar: [255, 192, 203],
    messageText: [255, 255, 255],
    messageBox: [255, 32], // white with alpha for hover
    log: [0, 255, 255], // System log messages (hi @newuser, etc)
    logHover: [255, 255, 0],
    handle: [255, 192, 203],
    handleHover: [255, 255, 0],
    url: [0, 255, 255],
    urlHover: [255, 255, 0],
    email: [0, 255, 255],
    emailHover: [255, 255, 0],
    prompt: [0, 255, 0],
    promptContent: [0, 255, 255],
    promptHover: [255, 255, 0],
    promptContentHover: [255, 255, 0],
    painting: [255, 165, 0],
    paintingHover: [255, 255, 0],
    kidlisp: [255, 0, 255],
    kidlispHover: [255, 255, 0],
    clock: [255, 200, 50], // Gold/yellow for *clock links
    clockHover: [255, 255, 0],
    r8dio: [255, 0, 255], // Magenta for r8dio radio links
    r8dioHover: [255, 255, 0],
    youtube: [255, 80, 80], // Red for YouTube links
    youtubeHover: [255, 50, 50],
    timestamp: [100 / 1.3, 100 / 1.3, 145 / 1.3],
    timestampHover: [255, 255, 0],
    deleted: [180, 140, 140], // Foreground-visible color for [deleted] text
    deletedName: [255, 192, 203], // Username color on deleted messages
    heart: [255, 80, 130], // Vivid pink on dark blue/purple background
  };
  
  // Merge custom theme with defaults
  const theme = { ...defaultTheme, ...options?.theme };
  
  if (!options?.embedded) {
    if (Array.isArray(theme.background)) {
      wipe(...theme.background);
    } else {
      wipe(theme.background);
    }
  }

  // 🖼️ A room may hang the newest painting posted in it behind the chat,
  // faded under a veil of its own background (laklok, 2026-12-03).
  if (options?.paintingWallpaper && !options?.embedded) {
    paintWallpaper(api, client, theme, options.paintingWallpaper, store);
  }

  // Anything a room drifts behind its messages (laklok's snowflakes).
  options?.paintBackdrop?.(api, topMargin);

  // Top chrome panel — distinct bg behind online counter + News/r8dio banner.
  // Matches the bottom panel so the scroll region is visually framed.
  {
    const topChrome = Array.isArray(theme.chromeBg) ? theme.chromeBg : [theme.chromeBg];
    ink(...topChrome, 255).box(0, 0, screen.width, topMargin);
  }

  // Optional custom header backdrop (e.g. laklok's circus marquee). Painted
  // over the chrome panel but UNDER the online counter + ticker, so it can
  // fill the whole header without hiding them. Receives (api, topMargin).
  options?.paintHeader?.(api, topMargin);

  if (helpRoom && communityButton) {
    const capW = text.width(CLOSED) * closedSize, capH = closedSize * typeface.blockHeight;
    const capX = Math.floor((screen.width - capW) / 2);
    const big = (y) => {
      ink(0, 0, 0, 180).write(CLOSED, { x: capX + closedSize, y: y + closedSize, size: closedSize });
      ink(...CLOSED_RED).write(CLOSED, { x: capX, y, size: closedSize });
    };
    big(20);
    big(screen.height - closedBottom + 6);
    const since = "since 2026.11.18 - we chat on laklok";
    const subY = 20 + capH + 4;
    ink(150).write(since, {
      x: Math.floor((screen.width - text.width(since, "MatrixChunky8")) / 2), top: subY,
    }, false, undefined, false, "MatrixChunky8");
    const label = "laklok", w = text.width(label) + 16;
    communityButton.box = new Box(Math.floor((screen.width - w) / 2), subY + 12, w, 16);
    const hot = communityButton.over || communityButton.down;
    ink(hot ? "yellow" : "white").box(communityButton.box);
    ink("black").write(label, { x: communityButton.box.x + 8, y: communityButton.box.y + 3 });
  }

  // Interface
  {
    // Back to prompt arrow removed
  }

  // Use theme line color
  if (Array.isArray(theme.lines)) {
    ink(...theme.lines)
      .line(0, topMargin, screen.width, topMargin)
      .line(
        0,
        screen.height - bottomMargin + 2,
        screen.width,
        screen.height - bottomMargin + 2,
      );
  } else {
    ink(theme.lines)
      .line(0, topMargin, screen.width, topMargin)
      .line(
        0,
        screen.height - bottomMargin + 2,
        screen.width,
        screen.height - bottomMargin + 2,
      );
  }

  if (client.connecting) {
    ink("pink").write("Connecting" + (ellipsisTicker?.text(help.repeat) ?? ""), {
      center: "xy",
    }, undefined, undefined, false, typefaceName);
    return;
  }

  // Messages
  // Start from the bottom of the screen
  // if (!client.connecting) {
  // Calculate effective margins based on whether input preview is showing
  // The preview appears at the TOP (starting at topMargin), so we adjust the top edge of the mask
  // Only adjust when NOT leaving — otherwise the preview won't paint but the mask gap remains blank
  let effectiveTopMargin = topMargin;
  if (input.canType && !leaving()) {
    // When typing, the preview frame covers the top area
    const previewFrameHeight = getPreviewFrameHeight();
    effectiveTopMargin = topMargin + previewFrameHeight;
  }

  if (messagesNeedLayout) {
    const previousHeight = totalScrollHeight;
    totalScrollHeight = computeMessagesHeight(api, client, typefaceName, currentRowHeight);
    chatHeight = computeScrollbarHeight(api, bottomMargin);
    if (reframePending) {
      if (previousHeight > 0) scroll *= totalScrollHeight / previousHeight;
      boundScroll();
      store["chat:scroll"] = scroll;
      reframePending = false;
    }
    // Always layout with regular bottomMargin so messages don't jump
    computeMessagesLayout(api, client, typefaceName, currentRowHeight, bottomMargin);
    messagesNeedLayout = false;
  }
  
  // Mask off the area of renderable messages
  // When preview is open, start mask below the preview frame (effectiveTopMargin)
  mask({
    x: 0,
    y: effectiveTopMargin,
    width: screen.width,
    height: screen.height - effectiveTopMargin - bottomMargin,
  });

  let lastAgo; // Keep track of last rendered timestamp.

  // Iterate through the messages array backwards, calculating their
  // height and painting them if they are within the boundaries.

  // console.log(client.messages.length);

  // 🧪 Boxes are re-noted each frame; anything the loop skips is off-screen.
  if (chatTestChannel) client.messages.forEach((m) => (m._handleBox = null));

  for (let i = client.messages.length - 1; i >= 0; i--) {
    const message = client.messages[i];

    if (!message.tb || !message.layout) {
      continue; // If `tb` is not defined then kill this. 👾
      // console.log("No message layout found for:", message);
    }

    // 🔤 Use per-message font (as sender chose) for rendering
    // computedTypefaceName of null/undefined means "system default typeface" (not user's selection)
    const msgTypefaceName = message.computedTypefaceName; // null = system default
    const msgRowHeight = message.computedRowHeight || (typeface.blockHeight + 1);
    const msgFontId = message.computedFontId || "font_1";

    const x = leftMargin;
    const tb = message.tb; // Precomputed in `computeScrollbar` for each message.

    const layout = message.layout;
    const y = layout.y;

    // 🎨 Ask once for this author's colors (cached, including "none"), and
    // note where the handle lands this frame so the e2e can read the pixels.
    if (message.from && message.from !== "log") {
      if (!handleColorsCache.has(message.from.replace(/^@/, ""))) {
        fetchHandleColors(message.from).catch(() => {});
      }
      if (chatTestChannel) {
        const inView =
          y >= effectiveTopMargin && y + msgRowHeight <= screen.height - bottomMargin;
        message._handleBox = inView
          ? {
              x,
              y,
              w: text.width(message.from, msgTypefaceName),
              h: msgRowHeight,
              colored: !!message._handleColored,
            }
          : null;
      }
    }

    // 🪧 Paint the message
    
    // 🎯 Draw hover background if this message is being hovered
    if (hoveredMessageIndex === i) {
      ink(255, 255, 255, 15).box(
        layout.x - 2,
        layout.y - 1,
        layout.width + 4,
        layout.height + 2
      );
    }

    // 📺 Televised guests — messages relayed in from the YouTube live-chat
    // bridge (via: "youtube") get a red banner behind the whole block so
    // visitors read as broadcast, not residents. Mirrored in the vector
    // sister (system/public/html/index.html, `.msg.tv`).
    if (message.via === "youtube") {
      ink(205, 30, 30, 45).box(
        layout.x - 2,
        layout.y - 1,
        layout.width + 4,
        layout.height + 2
      );
    }
    
    // Render deleted messages with theme-aware styling and skip element parsing
    if (message.deleted) {
      const lineY = y;
      // Show who sent the message
      const nameText = message.from + " ";
      if (Array.isArray(theme.deletedName)) {
        ink(...theme.deletedName).write(nameText, { x, y: lineY }, false, undefined, false, msgTypefaceName);
      } else {
        ink(theme.deletedName).write(nameText, { x, y: lineY }, false, undefined, false, msgTypefaceName);
      }
      const nameW = text.width(nameText, msgTypefaceName);
      // Render [deleted] with visible foreground color
      if (Array.isArray(theme.deleted)) {
        ink(...theme.deleted).write("[deleted]", { x: x + nameW, y: lineY }, false, undefined, false, msgTypefaceName);
      } else {
        ink(theme.deleted).write("[deleted]", { x: x + nameW, y: lineY }, false, undefined, false, msgTypefaceName);
      }
      // Still render timestamp after the deleted text
      const ago = timeAgo(message.when);
      if (ago) {
        const tsX = x + nameW + text.width("[deleted]", msgTypefaceName) + 4;
        const tsColor = theme.timestamp;
        if (Array.isArray(tsColor)) {
          ink(...tsColor).write(ago, { x: tsX, y: lineY }, undefined, undefined, false, "MatrixChunky8");
        } else {
          ink(tsColor).write(ago, { x: tsX, y: lineY }, undefined, undefined, false, "MatrixChunky8");
        }
      }
      continue;
    }

    // Render each line of the message separately for proper multi-line display
    // Use cached parsed elements (computed during layout)
    const parsedElements = message._parsedElements || parseMessageElements(message.fullMessage);
    const hoveredElements = layout.hoveredElements || new Set();

    // Build hover key for color line caching (changes when hover state changes)
    let hoverKey = "";
    for (const h of hoveredElements) hoverKey += h.start + ":" + h.end + ",";

    // 🗣️ Vox playback recolors this message (karaoke word), so its phase and
    // word index join the cache key — the cache rebuilds as the spoken word
    // advances and again when playback ends.
    const voxWordEls = voxWordElementsFor(message);
    const voxLinkEls = voxLinkElementsFor(message);
    if (vox && vox.messageId === message.id) {
      hoverKey += "vox:" + vox.phase + ":" + vox.wordIndex + ",";
      // Keyed on the character the url has reached, not the raw fraction, so
      // the colour lines rebuild once per character rather than once per frame.
      if (vox.linked) hoverKey += "p:" + Math.round((vox.played || 0) * 200) + ",";
    }

    let charPos = 0; // Track position in the full message
    let lastLineRenderedWidthForThisMessage = 0; // Track actual rendered width of last line for THIS message

    // First pass: draw background box for entire kidlisp code block
    const hasKidlisp = parsedElements.some(el => el.type === "kidlisp-token");
    if (hasKidlisp) {
      // Find the full range of kidlisp content (from first to last token)
      const kidlispTokens = parsedElements.filter(el => el.type === "kidlisp-token");
      const firstToken = kidlispTokens[0];
      const lastToken = kidlispTokens[kidlispTokens.length - 1];
      
      // Draw background for each line that contains kidlisp
      let tempCharPos = 0;
      for (let lineIdx = 0; lineIdx < tb.lines.length; lineIdx++) {
        const line = tb.lines[lineIdx];
        const lineY = y + lineIdx * msgRowHeight;
        const lineStart = message._emojiText ? tb.charMap[lineIdx]?.[0] ?? tempCharPos : tempCharPos;
        const lineEnd = tempCharPos + line.length;
        
        // Check if this line contains any kidlisp content
        if (lineEnd > firstToken.start && lineStart < lastToken.end) {
          // Calculate the start and end of kidlisp content in this line
          const kidlispStartInLine = Math.max(0, firstToken.start - lineStart);
          const kidlispEndInLine = Math.min(line.length, lastToken.end - lineStart);
          
          const startX = (message._emojiText || text).width(line.substring(0, kidlispStartInLine), msgTypefaceName);
          const kidlispText = line.substring(kidlispStartInLine, kidlispEndInLine);
          const kidlispWidth = (message._emojiText || text).width(kidlispText, msgTypefaceName);
          
          // Draw dark background for entire kidlisp section (including spaces)
          ink(0, 0, 0, 80).box(x + startX, lineY, kidlispWidth, msgRowHeight);
        }
        
        tempCharPos += line.length;
      }
    }
    
    // Second pass: render text with syntax colors
    charPos = 0;
    // Cache color-coded + shadow lines per message (invalidated by hover state)
    const needsRebuild = !message._colorLineCache || message._colorLineHoverKey !== hoverKey;
    if (needsRebuild) {
      const paintElements = voxLinkEls.length
        ? voxLinkEls // Already the full list, with the url split in two.
        : voxWordEls.length
          ? parsedElements.concat(voxWordEls)
          : parsedElements;
      const cachedLines = [];
      let tempCharPos = charPos;
      const mt = Array.isArray(theme.messageText) ? theme.messageText : [200, 200, 200];
      const shadowInk = [Math.floor(mt[0] * 0.25), Math.floor(mt[1] * 0.25), Math.floor(mt[2] * 0.25)];

      for (let lineIdx = 0; lineIdx < tb.lines.length; lineIdx++) {
        const line = tb.lines[lineIdx];
        const lineStart = message._emojiText ? tb.charMap[lineIdx]?.[0] ?? tempCharPos : tempCharPos;
        const lineEnd = tempCharPos + line.length;

        // Build color-coded version of this line. The line is chat text, so it
        // gets escaped before any of our own `\…\` codes go near it — except
        // codes the chatter typed on purpose, which render; `at` moves
        // element offsets onto the escaped copy.
        const { escaped: lineEscaped, map: at } = escapeInvalidColorCodes(
          line,
          isChatColorCode,
        );
        let colorCodedLine = lineEscaped;

        // Find elements that overlap with this line and apply colors (in reverse order)
        const lineElements = paintElements
          .filter(el => el.start < lineEnd && el.end > lineStart)
          .sort((a, b) => b.start - a.start);

        for (const element of lineElements) {
          const elemStartInLine = Math.max(0, element.start - lineStart);
          const elemEndInLine = Math.min(line.length, element.end - lineStart);

          if (elemStartInLine < elemEndInLine) {
            const elementText = line.substring(elemStartInLine, elemEndInLine);

            // Check if hovered
            const isHovered = Array.from(hoveredElements).some(hoveredEl =>
              hoveredEl.start === element.start &&
              hoveredEl.end === element.end &&
              hoveredEl.type === element.type
            );

            // Get color based on type and hover state
            let color;
            let customColorCodedText = null;

            if (element.type === "kidlisp-token") {
              color = isHovered ? theme.kidlispHover : element.color;
            } else if (element.type === "handle") {
              if (isHovered) {
                color = theme.handleHover;
              } else {
                const cleanHandle = elementText.startsWith("@") ? elementText.slice(1) : elementText;
                const customColors = handleColorsCache.get(cleanHandle);
                // A handle named in a message is asked for like an author's
                // is: once, and the line recolors when the answer comes. (A
                // handle broken across two lines is left in the theme color.)
                if (customColors === undefined && elementText === element.text) fetchHandleColors(cleanHandle).catch(() => {});
                if (customColors && customColors.length === elementText.length) {
                  const textColorStr = Array.isArray(theme.messageText) ? theme.messageText.join(',') : theme.messageText;
                  let perCharText = "";
                  for (let ci = 0; ci < elementText.length; ci++) {
                    const char = elementText[ci];
                    const col = customColors[ci];
                    perCharText += `\\${col.r},${col.g},${col.b}\\${escapeColorCodes(char)}\\${textColorStr}\\`;
                  }
                  customColorCodedText = perCharText;
                  message._handleColored = true;
                } else {
                  color = theme.handle;
                  message._handleColored = false;
                }
              }
            } else if (element.type === "ytlink") {
              color = isHovered ? [255, 130, 130] : [255, 70, 70]; // YouTube red chip
            } else if (element.type === "voxword") {
              color = [190, 255, 80]; // The word being spoken right now.
            } else if (element.type === "voxplayed") {
              color = [190, 255, 80]; // The stretch of url already heard.
            } else if (element.type === "email") {
              color = isHovered ? theme.emailHover : theme.email;
            } else if (element.type === "url") {
              color = isHovered ? theme.urlHover : theme.url;
            } else if (element.type === "prompt") {
              color = isHovered ? theme.promptHover : theme.prompt;
            } else if (element.type === "prompt-content") {
              color = isHovered ? theme.promptContentHover : theme.promptContent;
            } else if (element.type === "painting") {
              color = isHovered ? theme.paintingHover : theme.painting;
            } else if (element.type === "kidlisp") {
              color = isHovered ? theme.kidlispHover : theme.kidlisp;
            } else if (element.type === "clock") {
              color = isHovered ? theme.clockHover : theme.clock;
            } else if (element.type === "r8dio") {
              color = isHovered ? theme.r8dioHover : theme.r8dio;
            } else if (element.type === "log") {
              color = isHovered ? theme.logHover : theme.log;
            } else if (element.type === "youtube") {
              color = isHovered ? theme.youtubeHover : theme.youtube;
            }

            // Splice against the escaped line, so the offsets have to move too.
            const spliceStart = at[elemStartInLine];
            const spliceEnd = at[elemEndInLine];

            if (customColorCodedText) {
              colorCodedLine =
                colorCodedLine.substring(0, spliceStart) +
                customColorCodedText +
                colorCodedLine.substring(spliceEnd);
            } else if (color) {
              const colorStr = Array.isArray(color) ? color.join(',') : color;
              const textColorStr = Array.isArray(theme.messageText) ? theme.messageText.join(',') : theme.messageText;
              const colorCodedText = `\\${colorStr}\\${escapeColorCodes(elementText)}\\${textColorStr}\\`;
              colorCodedLine =
                colorCodedLine.substring(0, spliceStart) +
                colorCodedText +
                colorCodedLine.substring(spliceEnd);
            }
          }
        }

        // Pre-compute shadow line. Walked code-by-code rather than by regex:
        // a regex would read the two halves of an escaped `\\` in the message
        // text as a code delimiter and corrupt it.
        const shadowLine = mapColorCodes(colorCodedLine, (code) => {
          const rgb = code.match(/^(\d+),(\d+),(\d+)(?:,\d+)?$/);
          if (rgb) {
            return `${floor(rgb[1] * 0.25)},${floor(rgb[2] * 0.25)},${floor(rgb[3] * 0.25)}`;
          }
          // Chatter-typed named colors dim like everything else — a bright
          // shadow under \red\ text would glow instead of shading.
          const named = cssColors[code.trim().toLowerCase()];
          if (named) {
            return `${floor(named[0] * 0.25)},${floor(named[1] * 0.25)},${floor(named[2] * 0.25)}`;
          }
          return code;
        });

        cachedLines.push({ colorCodedLine, shadowLine, hasEmoji: message._emojiText && hasEmoji(line) });
        tempCharPos += line.length;
      }

      // Cache last line width
      const lastCoded = cachedLines[cachedLines.length - 1]?.colorCodedLine || "";
      const lastLineWidth = (message._emojiText || text).width(stripInlineColorCodes(lastCoded), msgTypefaceName);

      message._colorLineCache = cachedLines;
      message._colorLineHoverKey = hoverKey;
      message._cachedLastLineWidth = lastLineWidth;
      message._colorLineShadowInk = shadowInk;
    }

    // Render from cache
    const mt = message._colorLineShadowInk;
    for (let lineIdx = 0; lineIdx < tb.lines.length; lineIdx++) {
      const lineY = y + lineIdx * msgRowHeight;
      const cached = message._colorLineCache[lineIdx];

      if (message._emojiText && cached.hasEmoji) {
        message._emojiText.paint(api, cached.shadowLine, x + 1, lineY + 1, mt, true);
        message._emojiText.paint(api, cached.colorCodedLine, x, lineY, theme.messageText);
        charPos += tb.lines[lineIdx].length;
        continue;
      }

      // Shadow pass
      ink(mt[0], mt[1], mt[2]).write(
        cached.shadowLine,
        { x: x + 1, y: lineY + 1 },
        false,
        undefined,
        false,
        msgTypefaceName
      );

      // Main text pass
      ink(theme.messageText).write(
        cached.colorCodedLine,
        { x, y: lineY },
        false,
        undefined,
        false,
        msgTypefaceName
      );

      charPos += tb.lines[lineIdx].length;
    }
    lastLineRenderedWidthForThisMessage = message._cachedLastLineWidth;

    // Throttle timeAgo to 1s intervals per message
    const now = Date.now();
    if (!message._agoCache || now - message._agoCacheTime > 1000) {
      // A starred timestamp marks a re-edited message.
      message._agoCache = timeAgo(message.when) + (message.edited ? "*" : "");
      message._agoCacheTime = now;
    }
    const ago = message._agoCache;
    let overTimestamp = false;

    // Every timestamp renders at full opacity — age is legible from the text
    // itself, so fading older ones only cost readability.
    const tsColor = layout.timestamp.over ? theme.timestampHover : theme.timestamp;
    
    // Use MatrixChunky8 for compact timestamps tacked onto the end of messages
    // Cache timestamp width (only changes when ago text changes, throttled to 1s)
    if (message._cachedAgoText !== ago) {
      message._cachedTimestampWidth = text.width(ago, "MatrixChunky8");
      message._cachedAgoText = ago;
    }
    const timestampWidth = message._cachedTimestampWidth;
    const timestampGap = getFontTimestampGap(msgFontId);
    
    // Position timestamp right after the last *visually rendered* line of the message
    layout.timestamp.x = lastLineRenderedWidthForThisMessage + timestampGap;
    let timestampX = x + layout.timestamp.x;
    
    // Centre the tail (hearts, timestamp, chips) on the message's last row:
    // pinned to the row's foot it hung below the text's baseline, and far
    // below it on tall emoji rows (2026-12-03, @jeffrey: "too bottom aligned").
    const timestampHeight = 8; // MatrixChunky8 glyph height
    // (The sum below was still the foot's until 2026-12-05: on the default
    // 11px row the tail sat two pixels under the words.)
    const timestampY = layout.timestamp.y + floor((msgRowHeight - timestampHeight) / 2);
    
    layout.comments = null;
    const commentCount = !message.deleted && client.commentCounts?.get(message.id);
    if (commentCount > 0) {
      const label = commentCount > 99 ? "99+" : String(commentCount);
      const width = text.width(label, "MatrixChunky8") + 6;
      layout.comments = { x: layout.timestamp.x, y: timestampY, width, height: 8 };
      ink(theme.timestampHover).write(label, { x: timestampX + 2, y: timestampY }, undefined, undefined, false, "MatrixChunky8");
      ink(theme.timestampHover).line(timestampX + 2, timestampY + 8, timestampX + width - 4, timestampY + 8);
      timestampX += width + 4;
      layout.timestamp.x += width + 4;
    }

    // ♥ Hearts first — repeated symbols for 1-9, heart+number for 10+, always opaque
    let heartOffsetX = 0;
    if (message.id) {
      const heartData = client.hearts?.get(message.id);
      const heartCount = heartData?.count || 0;
      if (heartCount > 0) {
        const heartStr = heartCount >= 10 ? `♥${heartCount}` : "♥".repeat(heartCount);
        const heartColor = theme.heart;
        // The ♥ glyph is shorter than the digits beside it: a pixel up centres it.
        const heartY = timestampY - 1;
        if (Array.isArray(heartColor)) {
          ink(...heartColor).write(heartStr, { x: timestampX, y: heartY }, undefined, undefined, false, "MatrixChunky8");
        } else {
          ink(heartColor).write(heartStr, { x: timestampX, y: heartY }, undefined, undefined, false, "MatrixChunky8");
        }
        // Cache heart width (only changes when heart count changes)
        if (message._cachedHeartStr !== heartStr) {
          message._cachedHeartWidth = text.width(heartStr, "MatrixChunky8") + 4;
          message._cachedHeartStr = heartStr;
        }
        heartOffsetX = message._cachedHeartWidth;
      }
    }

    // Timestamp after hearts
    const tsX = timestampX + heartOffsetX;
    if (Array.isArray(tsColor)) {
      ink(...tsColor).write(ago, { x: tsX, y: timestampY }, undefined, undefined, false, "MatrixChunky8");
    } else {
      ink(tsColor).write(ago, { x: tsX, y: timestampY }, undefined, undefined, false, "MatrixChunky8");
    }

    // 🗣️ Vox chip after the timestamp — a drawn speaker, and a trailing chip
    // like the timestamp rather than characters inside the message, so
    // wrapping (and the offset drift a hard newline causes) can never move it
    // out from under the tap. Amber at rest, pale while the render loads,
    // lime while speaking. `layout.vox.x` is the padded hit box; the glyph
    // itself sits inset by VOX_HIT_PAD.
    if (layout.vox) {
      const voxX = tsX + timestampWidth + VOX_CHIP_GAP;
      layout.vox.x = voxX - x; // Stored relative, like `timestamp.x`.
      layout.vox.y = timestampY; // Absolute, matching what we draw.
      const active = vox && vox.messageId === message.id;
      let voxColor;
      if (active && vox.phase === "loading") voxColor = VOX_INKS.loading;
      else if (active) voxColor = VOX_INKS.speaking;
      else if (layout.vox.linked) voxColor = layout.vox.over ? [150, 240, 255] : [80, 185, 220];
      else voxColor = layout.vox.over ? VOX_INKS.over : VOX_INKS.rest;
      voxIcon(ink, voxColor, voxX + VOX_HIT_PAD, timestampY);
    }

    // 🌐 Translate chip, after the timestamp (and the vox chip): a plate with
    // its corners cut, the language code on it.
    if (layout.tr) {
      const tr = layout.tr;
      const trX = layout.vox ? x + layout.vox.x + layout.vox.width + VOX_CHIP_GAP : tsX + timestampWidth + VOX_CHIP_GAP;
      tr.x = trX - x; // Stored relative, like `timestamp.x`.
      tr.y = timestampY;
      const c = tr.translated
        ? (tr.over ? TR_INKS.translatedOver : TR_INKS.translated)
        : (tr.over ? TR_INKS.over : TR_INKS.rest);
      ink(...c.plate).box(trX + 1, timestampY - 1, tr.width - 2, 10).box(trX, timestampY, tr.width, 8);
      ink(...c.label).write(tr.label, { x: trX + TR_PAD, y: timestampY }, undefined, undefined, false, "MatrixChunky8");
    }

    lastAgo = ago;

    let nameColor = message.from === "log" ? "cyan" : "pink";

    // 🖋️ Check if the pen is inside the user of this message.
    /*
    if (pen && !input.canType) {
      if (
        pen.x > x &&
        pen.x < x + text.width(message.from) &&
        pen.y > y &&
        pen.y < y + rowHeight
      ) {
        nameColor = pen.drawing ? "yellow" : [200, 255, 200];
      }
    }
    */

    // Message byline.
    /*
    ink(nameColor).write(message.from, {
      x,
      y,
    });
    */

    /*
    y -= rowHeight; // Move up one line for the next message.
    if (y < topMargin - rowHeight) break; // Break if y is below top line.
    */
  }

  // 🎨 Render painting previews and trigger loading
  let hasAnimatingPaintings = false;
  
  for (let i = client.messages.length - 1; i >= 0; i--) {
    const message = client.messages[i];
    if (!message.layout?.paintingCodes) continue;
    
    // Preview position: 4px gap below message text, then 64px image, then 6px padding = 74px total
    const previewY = message.layout.y + message.layout.height + 4; // 4px gap above image
    const previewHeight = 64; // Actual image size
    const previewTotalHeight = 74; // Total reserved space (4px gap + 64px + 6px bottom padding)
    
    // Only process if the PREVIEW is visible (not just the message)
    if (previewY + previewTotalHeight < effectiveTopMargin) continue; // Preview is above visible area
    if (previewY > screen.height - bottomMargin) continue; // Preview is below visible area
    
    let previewX = message.layout.x; // Start from left margin
    
    for (let codeIdx = 0; codeIdx < message.layout.paintingCodes.length; codeIdx++) {
      const code = message.layout.paintingCodes[codeIdx];
      const cached = paintingPreviewCache.get(code);
      
      if (!cached && !paintingLoadQueue.has(code) && !paintingFailedCache.has(code) && !nonPaintingCodeCache.has(code)) {
        // Trigger async loading
        loadPaintingPreview(code, api.get, store).then(() => {
          // Recompute layout both when a preview loads and when a 404 proves
          // that hashtag-shaped text is not a painting.
          help.repeat();
        });
      }
      
      if (cached) {
        hasAnimatingPaintings = true; // Mark that we have animations
        const { painting } = cached;
        
        // Fixed preview size (Ken Burns style)
        const previewSize = 64;
        
        // Initialize animation state for this painting if it doesn't exist
        // Use message index + code to create stable key that doesn't change on scroll
        const animKey = `${i}-${code}`;
        if (!paintingAnimations.has(animKey)) {
          // Random starting position for Ken Burns effect
          paintingAnimations.set(animKey, {
            seed: Math.random(),
            startTime: performance.now(),
          });
        }
        
        const anim = paintingAnimations.get(animKey);
        
        // Ken Burns effect: pan a crop window that fills the preview box
        const KEN_BURNS_CYCLE_MS = 8000;
        const nowTime = performance.now();
        const burnProgress = ((nowTime / KEN_BURNS_CYCLE_MS) + anim.seed) % 1;
        
        // Get actual image dimensions
        const imgWidth = painting.width || painting.w;
        const imgHeight = painting.height || painting.h;
        
        // NO SCALING - Use 1:1 pixel ratio
        // Calculate maximum pan range (how much we can move within the source image)
        const maxPanX = Math.max(0, imgWidth - previewSize);
        const maxPanY = Math.max(0, imgHeight - previewSize);
        
        // Ken Burns pan position (0-1) - smooth circular motion
        const panX = (Math.cos((burnProgress + 0.25) * Math.PI * 2) + 1) / 2;
        const panY = (Math.sin((burnProgress + 0.65) * Math.PI * 2) + 1) / 2;
        
        // Calculate crop position in source pixels (for Ken Burns animation)
        const kenBurnsCropX = floor(Math.max(0, Math.min(maxPanX * panX, imgWidth - previewSize)));
        const kenBurnsCropY = floor(Math.max(0, Math.min(maxPanY * panY, imgHeight - previewSize)));
        const kenBurnsCropW = Math.min(previewSize, imgWidth - kenBurnsCropX);
        const kenBurnsCropH = Math.min(previewSize, imgHeight - kenBurnsCropY);
        
        // Check if this preview is being hovered
        const isHovered = message.layout.hoveredPainting === code && 
                          message.layout.hoveredPaintingIndex === codeIdx;
        
        // Calculate visible bounds (what portion of the preview is within the mask area)
        const maskTop = effectiveTopMargin;
        const maskBottom = screen.height - bottomMargin;
        
        // Check if preview is at least partially visible
        const isPartiallyVisible = previewY + previewSize > maskTop && 
                                   previewY < maskBottom &&
                                   previewX + previewSize > 0 &&
                                   previewX < screen.width;
        
        if (isPartiallyVisible) {
          // Render at natural position with Ken Burns crop - force output to previewSize
          if (kenBurnsCropW > 0 && kenBurnsCropH > 0) {
            paste(
              painting,
              floor(previewX),
              floor(previewY),
              { 
                crop: {
                  x: kenBurnsCropX,
                  y: kenBurnsCropY,
                  w: kenBurnsCropW,
                  h: kenBurnsCropH
                },
                // Force output dimensions to match previewSize regardless of crop size
                width: previewSize,
                height: previewSize
              }
            );
          }
        }
        
        // Draw border only for the visible portion
        const borderAlpha = isHovered ? 255 : 150;
        const borderTop = Math.max(previewY, effectiveTopMargin);
        const borderBottom = Math.min(previewY + previewSize, screen.height - bottomMargin);
        const borderLeft = Math.max(previewX, 0);
        const borderRight = Math.min(previewX + previewSize, screen.width);
        if (borderBottom > borderTop && borderRight > borderLeft) {
          ink(100, 100, 120, borderAlpha).box(borderLeft, borderTop, borderRight - borderLeft, borderBottom - borderTop, "outline");
        }
        
        // Reserve space for the painting preview
        previewX += previewSize + 4;
      } else if (paintingFailedCache.has(code)) {
        // 🚫 Broken/unavailable painting — a static placeholder instead of an
        // endless spinner (the code failed to load: bad slug, 404, etc).
        const bSize = 64;
        ink(60, 40, 45, 200).box(previewX, previewY, bSize, bSize);
        ink(120, 80, 85, 220).box(previewX, previewY, bSize, bSize, "outline");
        // A small "broken image" mark: diagonal slash through a frame.
        ink(150, 90, 95, 220)
          .line(previewX + 8, previewY + 8, previewX + bSize - 8, previewY + bSize - 8);
        ink(170, 110, 115).write("broken", { x: previewX + 14, y: previewY + bSize / 2 - 4 }, false, undefined, false, "MatrixChunky8");
        previewX += bSize + 4;
      } else {
        // Show loading indicator only when NOT cached
        // Get loading progress (0-1)
        const progress = paintingLoadProgress.get(code) || 0;
        
        // Loading indicator dimensions
        const loadingW = 64;
        const loadingH = 64;
        
        // Pulsing animation based on time
        const pulse = (Math.sin(help.repeat * 0.1) + 1) / 2; // 0 to 1
        const bgAlpha = Math.floor(140 + pulse * 60); // 140-200
        
        // Draw background box with pulsing alpha
        ink(50, 50, 80, bgAlpha).box(
          previewX, 
          previewY, 
          loadingW, 
          loadingH
        );
        
        // Draw progress bar
        const progressBarH = 4;
        const progressBarY = previewY + loadingH - 10;
        const progressBarW = loadingW - 8;
        const progressBarX = previewX + 4;
        
        // Progress bar background
        ink(40, 40, 60, 200).box(progressBarX, progressBarY, progressBarW, progressBarH);
        
        // Progress bar fill
        const fillW = Math.floor(progressBarW * progress);
        if (fillW > 0) {
          ink(100, 150, 200, 255).box(progressBarX, progressBarY, fillW, progressBarH);
        }
        
        // Draw border with pulsing color
        const borderBrightness = Math.floor(80 + pulse * 60);
        ink(borderBrightness, borderBrightness, borderBrightness + 40, 200).box(
          previewX, 
          previewY, 
          loadingW, 
          loadingH, 
          "outline"
        );
        
        // Spinning dots in center
        const centerX = previewX + loadingW / 2;
        const centerY = previewY + loadingH / 2 - 4;
        const dotRadius = 12;
        const numDots = 8;
        
        for (let di = 0; di < numDots; di++) {
          const angle = (help.repeat * 0.05 + (di / numDots) * Math.PI * 2);
          const dotX = Math.floor(centerX + Math.cos(angle) * dotRadius);
          const dotY = Math.floor(centerY + Math.sin(angle) * dotRadius);
          
          // Fade dots based on position in circle
          const dotAlpha = Math.floor(100 + ((di / numDots) * 155));
          ink(150, 150, 180, dotAlpha).box(dotX - 1, dotY - 1, 2, 2);
        }
        
        // Reserve space for loading preview
        previewX += loadingW + 4;
      }
    }
  }
  
  // 📺 Render YouTube previews and trigger loading
  let hasAnimatingYoutube = false;
  
  for (let i = client.messages.length - 1; i >= 0; i--) {
    const message = client.messages[i];
    if (!message.layout?.youtubeVideoIds) continue;
    
    // YouTube previews appear after painting previews (if any)
    const paintingOffset = message.layout.paintingCodes ? 74 : 0;
    const previewY = message.layout.y + message.layout.height + 4 + paintingOffset;
    const { width: previewW, height: previewH, youtubeBand: previewTotalHeight } = linkPreviewSize(screen);
    
    // Only process if visible
    if (previewY + previewTotalHeight < effectiveTopMargin) continue;
    if (previewY > screen.height - bottomMargin) continue;
    
    let previewX = message.layout.x;
    
    for (let vidIdx = 0; vidIdx < message.layout.youtubeVideoIds.length; vidIdx++) {
      const videoId = message.layout.youtubeVideoIds[vidIdx];
      const cached = youtubePreviewCache.get(videoId);
      
      if (!cached && !youtubeLoadQueue.has(videoId)) {
        // Trigger async loading
        loadYoutubePreview(videoId, netPreload).then(result => {
          if (result) {
            help.repeat(); // Trigger repaint when preview loads
          }
        });
      }
      
      if (cached) {
        hasAnimatingYoutube = true;
        const { thumbnail } = cached;
        
        // YouTube is 16:9 - use standard preview size
        
        const imgWidth = thumbnail.width || thumbnail.w || 320;
        const imgHeight = thumbnail.height || thumbnail.h || 180;
        
        const isHovered = message.layout.hoveredYoutube === videoId;
        
        // Check if preview is at least partially visible
        const visibleTop = Math.max(previewY, effectiveTopMargin);
        const visibleBottom = Math.min(previewY + previewH, screen.height - bottomMargin);
        const visibleHeight = visibleBottom - visibleTop;
        
        if (visibleHeight > 0 && imgWidth > 0 && imgHeight > 0) {
          if (cached.previewWidth !== previewW) {
            cached.previewWidth = previewW;
            cached.previewPainting = buildScaledPreview(
              thumbnail,
              previewW,
              previewH,
              api,
            );
          }
          if (cached.previewPainting) {
            // Render at natural position - mask will clip what's outside visible area
            paste(cached.previewPainting, floor(previewX), floor(previewY));
          } else {
            // Fallback if preview cache fails
            const scaleX = previewW / imgWidth;
            const scaleY = previewH / imgHeight;
            const scaleFactor = Math.min(scaleX, scaleY);
            
            if (Number.isFinite(scaleFactor) && scaleFactor > 0) {
              paste(thumbnail, floor(previewX), floor(previewY), scaleFactor);
            }
          }
          
          // Red YouTube-style border - only draw when visible
          if (isHovered) {
            ink(255, 50, 50).box(previewX, floor(previewY), previewW, previewH, "outline");
          } else {
            ink(255, 80, 80, 150).box(previewX, floor(previewY), previewW, previewH, "outline");
          }
        }
        
        previewX += previewW + 4;
      } else {
        // Loading indicator for YouTube (same 16:9 size)
        const loadingW = previewW;
        const loadingH = previewH;
        const pulse = (Math.sin(help.repeat * 0.1) + 1) / 2;
        const bgAlpha = Math.floor(60 + pulse * 30);
        
        ink(40, 15, 15, bgAlpha).box(previewX, previewY, loadingW, loadingH);
        ink(255, 80, 80, 100).box(previewX, previewY, loadingW, loadingH, "outline");
        
        // YouTube play icon loading pulse
        const centerX = previewX + loadingW / 2;
        const centerY = previewY + loadingH / 2;
        const pulseSize = 10 + pulse * 4;
        ink(255, 0, 0, 150 + pulse * 50).box(floor(centerX - pulseSize/2), floor(centerY - pulseSize/2), floor(pulseSize), floor(pulseSize * 0.75));
        
        previewX += loadingW + 4;
      }
    }
  }
  
  // 🔗 Render OG link previews and trigger loading
  
  for (let i = client.messages.length - 1; i >= 0; i--) {
    const message = client.messages[i];
    if (!message.layout?.ogUrls) continue;
    
    // OG previews appear after painting and YouTube previews
    const paintingOffset = message.layout.paintingCodes ? 74 : 0;
    const youtubeOffset = message.layout.youtubeVideoIds ? linkPreviewSize(screen).youtubeBand : 0;
    const previewY = message.layout.y + message.layout.height + 4 + paintingOffset + youtubeOffset;
    const { width, height } = linkPreviewSize(screen);
    const previewTotalHeight = message.layout.ogBand;
    
    // Only process if visible
    if (previewY + previewTotalHeight < effectiveTopMargin) continue;
    if (previewY > screen.height - bottomMargin) {
      // Space for a card is only reserved once it loads, so the newest
      // message's card starts below the fold; load it anyway, or it never
      // appears until someone posts after it.
      for (const url of message.layout.ogUrls) {
        if (ogPreviewCache.has(url) || ogLoadQueue.has(url)) continue;
        loadOgPreview(url, netPreload).then((result) => {
          if (result && (result.imageData || result.faviconData)) {
            messagesNeedLayout = true;
            help.repeat();
          }
        });
      }
      continue;
    }
    
    let previewX = message.layout.x;
    
    for (let urlIdx = 0; urlIdx < message.layout.ogUrls.length; urlIdx++) {
      const url = message.layout.ogUrls[urlIdx];
      const cached = ogPreviewCache.get(url);
      
      if (!cached && !ogLoadQueue.has(url)) {
        // Trigger async loading
        loadOgPreview(url, netPreload).then(result => {
          if (result && (result.imageData || result.faviconData)) {
            messagesNeedLayout = true; // Relayout to add space for preview
            help.repeat(); // Trigger repaint when preview loads
          }
        });
      }
      
      if (cached && !cached.failed) {
        const { imageData, faviconData, title, siteName } = cached;
        const hasImage = imageData || faviconData;
        
        if (hasImage) {
          // Use OG image if available, otherwise use favicon
          const displayImage = imageData || faviconData;
          const isFavicon = !imageData && faviconData;
          
          // OG previews use standard preview size, favicons are smaller
          const previewW = isFavicon ? 32 : width;
          const previewH = isFavicon ? 32 : height;
        
          const imgWidth = displayImage.width || displayImage.w || (isFavicon ? 32 : 320);
          const imgHeight = displayImage.height || displayImage.h || (isFavicon ? 32 : 180);
        
          const isHovered = message.layout.hoveredOgUrl === url;
        
          const visibleLeft = Math.max(previewX, 0);
          const visibleRight = Math.min(previewX + previewW, screen.width);
          const visibleTop = Math.max(previewY, effectiveTopMargin);
          const visibleBottom = Math.min(previewY + previewH, screen.height - bottomMargin);
          const visibleWidth = visibleRight - visibleLeft;
          const visibleHeight = visibleBottom - visibleTop;
        
          if (visibleHeight > 0 && visibleWidth > 0 && imgWidth > 0 && imgHeight > 0) {
            // For favicons, just paste directly (they're small)
            if (isFavicon) {
              // Draw a background box for favicon
              ink(40, 40, 50, 200).box(previewX - 2, previewY - 2, previewW + 4, previewH + 4);
              // Favicons come in any size (Reddit's is 192px); fit the box.
              const fit = Math.min(1, previewW / imgWidth, previewH / imgHeight);
              paste(displayImage, floor(previewX + (previewW - imgWidth * fit) / 2),
                floor(previewY + (previewH - imgHeight * fit) / 2), fit);
            } else {
              if (cached.previewWidth !== previewW) {
                cached.previewWidth = previewW;
                cached.previewPainting = buildScaledPreview(
                  displayImage,
                  previewW,
                  previewH,
                  api,
                );
              }
              if (cached.previewPainting) {
                // Render at natural position - mask will clip outside visible area
                paste(cached.previewPainting, floor(previewX), floor(previewY));
              } else {
                // Fallback if preview cache fails
                const scaleX = previewW / imgWidth;
                const scaleY = previewH / imgHeight;
                const scaleFactor = Math.min(scaleX, scaleY);
            
                if (Number.isFinite(scaleFactor) && scaleFactor > 0) {
                  // Center the image if it doesn't fill the space
                  const scaledW = imgWidth * scaleFactor;
                  const scaledH = imgHeight * scaleFactor;
                  const offsetX = (previewW - scaledW) / 2;
                  const offsetY = (previewH - scaledH) / 2;
              
                  paste(displayImage, floor(previewX + offsetX), floor(previewY + offsetY), scaleFactor);
                }
              }
            }
          }
        
          // Border color - cyan for OG links, slightly different for favicons
          const borderColor = isFavicon ? [100, 200, 200] : [0, 200, 200];
          const hoverBorderColor = isFavicon ? [150, 255, 255] : [0, 255, 255];

          // Draw border at natural position - mask will clip outside visible area
          if (isHovered) {
            ink(...hoverBorderColor).box(previewX, floor(previewY), previewW, previewH, "outline");
          } else {
            ink(...borderColor, 150).box(previewX, floor(previewY), previewW, previewH, "outline");
          }
        
          // Draw title/site name below the preview
          const captionY = previewY + previewH + 2;
          if (captionY < screen.height - bottomMargin - 8) {
            const captionText = title || siteName || new URL(url).hostname;
            const maxLen = isFavicon ? 15 : 20;
            const truncatedCaption = captionText.length > maxLen ? captionText.slice(0, maxLen - 1) + "…" : captionText;
            ink(150, 150, 180).write(truncatedCaption, { x: previewX, y: captionY }, undefined, undefined, false, "MatrixChunky8");
          }
        
          previewX += previewW + 4;
        }
      }
    }
  }
  
  // 🧬 Live KidLisp previews: each verified $code runs in its box. Paint
  // calls are deferred, so kidlisp() pastes the piece itself at the box, in
  // order, inside the message area's mask — it clips like the text does.
  kidlispRepaint = needsPaint;
  kidlispPreviewHits = [];
  {
    const maskTop = effectiveTopMargin;
    const maskBottom = screen.height - bottomMargin;
    let live = 0;
    for (let i = client.messages.length - 1; i >= 0 && live < KIDLISP_LIVE_MAX; i--) {
      const message = client.messages[i];
      const codes = message.layout?.kidlispCodes;
      if (!codes) continue;
      const previewY = floor(message.layout.y + message.layout.height + 4 + message.layout.kidlispOffset);
      if (previewY + KIDLISP_PREVIEW <= maskTop || previewY >= maskBottom) continue;
      let previewX = floor(message.layout.x);
      for (const code of codes) {
        if (live >= KIDLISP_LIVE_MAX) break;
        live += 1;
        hasAnimatingPaintings = true;
        ink(40, 20, 50, 200).box(previewX, previewY, KIDLISP_PREVIEW, KIDLISP_PREVIEW); // until it loads
        api.kidlisp?.(previewX, previewY, KIDLISP_PREVIEW, KIDLISP_PREVIEW, code);
        ink(255, 0, 255, 150).box(previewX, previewY, KIDLISP_PREVIEW, KIDLISP_PREVIEW, "outline");
        ink(255, 0, 255).write(code, { x: previewX + 2, y: previewY + KIDLISP_PREVIEW - 9 }, [0, 0, 0, 160], undefined, false, "MatrixChunky8");
        const top = Math.max(previewY, maskTop);
        const bottom = Math.min(previewY + KIDLISP_PREVIEW, maskBottom);
        kidlispPreviewHits.push({ x: previewX, y: top, w: KIDLISP_PREVIEW, h: bottom - top, code });
        previewX += KIDLISP_PREVIEW + 4;
      }
    }
  }

  // Request continuous painting only if we have animating paintings (Ken Burns effect)
  if (hasAnimatingPaintings) {
    needsPaint();
  }

  // 🧪 Tell the e2e what got painted (every few frames, only when hooked).
  if (chatTestChannel && ++chatTestFrame % 6 === 0) {
    chatTestChannel.postMessage({
      ...chatTestSnapshot(),
      screen: { w: screen.width, h: screen.height },
    });
  }

  unmask();

  // 📜 Scroll bar — only render when content actually exceeds the viewport.
  // With few/short messages, totalScrollHeight <= chatHeight makes the
  // thumb math degenerate (segHeight overshoots, boxY lands off-screen).
  if (totalScrollHeight > chatHeight) {
    ink("gray").box(0, topMargin + 1, 3, chatHeight - 1); // Backdrop.

    const segHeight = max(
      1,
      floor((chatHeight / totalScrollHeight) * chatHeight) - 1,
    );

    const boxY =
      ceil(
        chatHeight +
          topMargin -
          segHeight -
          (scroll / totalScrollHeight) * chatHeight,
      ) || 0;

    // Use theme scrollbar color
    if (Array.isArray(theme.scrollbar)) {
      ink(...theme.scrollbar).box(0, boxY, 3, segHeight);
    } else {
      ink(theme.scrollbar).box(0, boxY, 3, segHeight);
    }
  }

  const currentHandle = handle();
  
  // Update button text if handle changed
  if (currentHandle && handleBtn.text !== currentHandle) {
    handleBtn.text = currentHandle;
  } else if (!currentHandle && handleBtn.text !== "Log in") {
    handleBtn.text = "Log in";
  }
  
  // Calculate panel height based on selected font (use already-declared selectedFontConfig)
  const selectedRowHeight = selectedFontConfig.rowHeight ?? (typeface.blockHeight + 1);
  const panelHeight = Math.max(32, selectedRowHeight + 20); // At least 32px, or font height + padding

  // 📺 hideInput (TV mode): no footer, no login, no message field — the room
  // is the whole picture, so the entire bottom-panel chrome stays unpainted.
  if (inputHidden) attachBtnBounds = null;
  if (!inputHidden) {
  
  // Get font-specific dimensions for handle button
  const selectedTypeface = selectedFontConfig.typeface || typefaceName;
  const btnGap = 4;
  const btnTextWidth = text.width(handleBtn.text, selectedTypeface);
  // 🤖 An agent linked to this handle stands after it, inside the button (lib/agent-mark.mjs): the button is that much wider, and the row after it moves along.
  const agentsLinked = linkAgents(currentHandle || null);
  const markW = agentsLinked ? AGENT_MARK.w + 3 : 0;
  const btnW = btnTextWidth + btnGap * 2 + markW;
  const btnH = selectedRowHeight + btnGap * 2;
  
  // Position handle button at bottom
  const handleBtnX = leftMargin + 1;
  const handleBtnY = screen.height - 7 - btnH;
  
  // Update handleBtn box for click detection
  handleBtn.btn.box = new Box(handleBtnX, handleBtnY, btnW, btnH);
  
  // 🎨 Bottom footer background — a slightly different shade than the chrome,
  // with subtle animated diagonal stripes. Colors derive from chromeBg so it
  // adapts to any theme (blue chat, terracotta laer-klokken, etc).
  const panelTop = screen.height - panelHeight;
  const chromeArr = Array.isArray(theme.chromeBg)
    ? theme.chromeBg
    : [theme.chromeBg, theme.chromeBg, theme.chromeBg];
  const footerBg =
    theme.footerBg || chromeArr.slice(0, 3).map((c) => Math.max(0, Math.round(c * 0.82)));
  const stripeColor =
    theme.footerStripe ||
    chromeArr.slice(0, 3).map((c) => Math.min(255, Math.round(c * 1.3)));

  // Base fill (slightly different from the body/chrome).
  ink(...footerBg, 255).box(0, panelTop, screen.width, panelHeight);

  // Animated diagonal stripes scrolling across the footer over time. Each line
  // spans exactly the panel height, so it stays within the footer band.
  const stripeSpacing = 12;
  const stripeOffset = (performance.now() * 0.02) % stripeSpacing;
  for (let x = -panelHeight; x < screen.width + stripeSpacing; x += stripeSpacing) {
    ink(...stripeColor, 36).line(
      x + stripeOffset,
      panelTop,
      x + stripeOffset + panelHeight,
      panelTop + panelHeight,
    );
  }

  // Full-width horizontal break above the handle + enter-message buttons.
  // Solid (alpha stripped) so it reads clearly over the footer texture.
  const breakColor = (Array.isArray(theme.lines) ? theme.lines : [theme.lines]).slice(0, 3);
  ink(...breakColor).line(0, panelTop, screen.width, panelTop);

  // Keep the footer stripes animating even when chrome (news ticker) is hidden,
  // e.g. in laer-klokken which passes hideChrome.
  needsPaint();

  // Use blue color scheme for Log in, pink/magenta for handle (like prompt.mjs)
  const loginBgColor = currentHandle ? [128, 0, 128] : [0, 0, 128];
  const loginBorderColor = 255;
  const loginTextColor = 255;
  
  // Draw handle button manually with selected font
  const btnScheme = handleBtn.btn.down 
    ? [255, 0, 0, 255]  // Hover/pressed
    : [loginBgColor, loginBorderColor, loginTextColor, loginBgColor];
  
  ink(btnScheme[0]).box(handleBtn.btn.box, "fill");
  ink(btnScheme[1]).box(handleBtn.btn.box, "outline");
  ink(btnScheme[2]).write(handleBtn.text, {
    x: handleBtnX + btnGap,
    y: handleBtnY + btnGap
  }, btnScheme[3], undefined, false, selectedTypeface);
  if (agentsLinked) drawAgentMark({ ink }, handleBtnX + btnGap + btnTextWidth + 3, handleBtnY + Math.floor((btnH - AGENT_MARK.h) / 2));

  // 📎 Attach (+) button — opens a little menu to post a photo or video.
  // Pieces can place it at the far-right edge after the message field;
  // there it matches the field's height and outline exactly.
  const plusGap = 0; // flush against the handle button (shares its right border)
  // A room can leave it out altogether (`attach: false`): the field then runs
  // the full width and nothing here is drawn or tappable.
  const attachHidden = options?.attach === false;
  const attachAfterInput = options?.attachAfterInput === true;
  const plusBtnW = attachHidden ? 0 : attachAfterInput ? btnH + 2 : btnH;
  const plusBtnX = attachAfterInput
    ? screen.width - 5 - plusBtnW
    : handleBtn.btn.box.x + handleBtn.btn.box.w + plusGap;
  const plusBtnY = attachAfterInput ? handleBtn.btn.box.y - 1 : handleBtn.btn.box.y;
  const plusBtnH = attachAfterInput ? btnH + 2 : btnH;
  attachBtnBounds = attachHidden ? null : { x: plusBtnX, y: plusBtnY, w: plusBtnW, h: plusBtnH };
  if (attachHidden) {
    attachMenuOpen = false;
    attachMenuPanelBounds = null;
    attachMenuItemBounds = [];
  } else {
  const plusOver =
    pen && pen.x >= plusBtnX && pen.x < plusBtnX + plusBtnW &&
    pen.y >= plusBtnY && pen.y < plusBtnY + plusBtnH;
  const plusActive = attachMenuOpen || plusOver;
  ink(...footerBg, 255).box(plusBtnX, plusBtnY, plusBtnW, plusBtnH);
  // Borders: top, right, bottom only — no left edge (it would double the
  // handle button's right border, like the send button to the right of it).
  const plusBorderColor = attachMenuOpen ? "yellow" : (plusOver ? "white" : "gray");
  const plusBorderInk = attachAfterInput ? [plusBorderColor] : breakColor;
  ink(...plusBorderInk)
    .line(plusBtnX, plusBtnY, plusBtnX + plusBtnW - 1, plusBtnY) // top
    .line(plusBtnX + plusBtnW - 1, plusBtnY, plusBtnX + plusBtnW - 1, plusBtnY + plusBtnH - 1) // right
    .line(plusBtnX, plusBtnY + plusBtnH - 1, plusBtnX + plusBtnW - 1, plusBtnY + plusBtnH - 1); // bottom
  {
    const plusInk = attachUploading
      ? [255, 200, 80]
      : plusActive
        ? "yellow"
        : (Array.isArray(theme.prompt) ? theme.prompt : [255, 255, 255]);
    const glyph = attachUploading ? "…" : "+";
    const gw = text.width(glyph, selectedTypeface);
    ink(plusInk).write(glyph, {
      x: plusBtnX + max(0, floor((plusBtnW - gw) / 2)),
      y: plusBtnY + max(0, floor((plusBtnH - selectedRowHeight) / 2)),
    }, false, undefined, false, selectedTypeface);
  }

  // 📎 Attach menu panel (drops UP from the + button) when open.
  if (attachMenuOpen) {
    const items = [
      { key: "photo", label: "photo", enabled: true },
      { key: "video", label: "video", enabled: true },
    ];
    const itemH = 16;
    const panelW = 96;
    const panelH = items.length * itemH + 8;
    const panelX = max(4, Math.min(plusBtnX, screen.width - panelW - 4));
    const panelY = max(topMargin, plusBtnY - panelH - 3);
    attachMenuPanelBounds = { x: panelX, y: panelY, w: panelW, h: panelH };
    attachMenuItemBounds = [];
    ink(20, 16, 28, 240).box(panelX, panelY, panelW, panelH);
    ink(...breakColor).box(panelX, panelY, panelW, panelH, "outline");
    items.forEach((it, i) => {
      const itemX = panelX + 4;
      const itemY = panelY + 4 + i * itemH;
      const itemW = panelW - 8;
      const itemHH = itemH - 2;
      attachMenuItemBounds.push({ x: itemX, y: itemY, w: itemW, h: itemHH, key: it.key, enabled: it.enabled });
      const over = pen && pen.x >= itemX && pen.x < itemX + itemW && pen.y >= itemY && pen.y < itemY + itemHH;
      if (over && it.enabled) ink(50, 45, 70).box(itemX, itemY, itemW, itemHH);
      const labelInk = !it.enabled ? [120, 120, 130] : (over ? "yellow" : [210, 210, 220]);
      ink(labelInk).write(it.label, { x: itemX + 3, y: itemY + 4 }, false, undefined, false, "MatrixChunky8");
    });
  } else {
    attachMenuPanelBounds = null;
    attachMenuItemBounds = [];
  }
  } // !attachHidden

  // Draw "Enter message" button with visible border - 3px taller than handle button
  const gapWidth = 1; // 1px gap between buttons

  const inputBtnX = attachAfterInput
    ? handleBtn.btn.box.x + handleBtn.btn.box.w + gapWidth
    : plusBtnX + plusBtnW + gapWidth;
  const inputBtnWidth = attachAfterInput
    ? plusBtnX - inputBtnX
    : screen.width - inputBtnX - 5; // 1px less width on right side
  const inputBtnHeight = handleBtn.btn.box.h + 2; // 2px taller than handle button (was +3)
  
  inputBtn.box = new Box(
    inputBtnX,
    handleBtn.btn.box.y - 1, // Position matches handle button
    inputBtnWidth,
    inputBtnHeight,
  );

  // Draw border for Enter message button (no left border)
  const borderColor = inputBtn.down ? "yellow" : (inputBtn.over ? "white" : "gray");
  // Top border
  ink(borderColor).line(
    inputBtn.box.x,
    inputBtn.box.y,
    inputBtn.box.x + inputBtn.box.w - 1,
    inputBtn.box.y
  );
  // Bottom border
  ink(borderColor).line(
    inputBtn.box.x,
    inputBtn.box.y + inputBtn.box.h - 1,
    inputBtn.box.x + inputBtn.box.w - 1,
    inputBtn.box.y + inputBtn.box.h - 1
  );
  // Right border
  ink(borderColor).line(
    inputBtn.box.x + inputBtn.box.w - 1,
    inputBtn.box.y,
    inputBtn.box.x + inputBtn.box.w - 1,
    inputBtn.box.y + inputBtn.box.h - 1
  );

  // Draw background for Enter message button (always visible, darker when hovering)
  const draftText = draftMessage;
  const hasDraft = draftText.length > 0;
  
  if (inputBtn.down) {
    ink("yellow", 200).box(
      inputBtn.box.x,
      inputBtn.box.y + 1,
      inputBtn.box.w - 1,
      inputBtn.box.h - 2
    );
  } else if (inputBtn.over) {
    ink(220, 100).box(
      inputBtn.box.x,
      inputBtn.box.y + 1,
      inputBtn.box.w - 1,
      inputBtn.box.h - 2
    );
  } else if (hasDraft) {
    // Highlight background when there's a draft
    ink(80, 100, 80, 100).box(
      inputBtn.box.x,
      inputBtn.box.y + 1,
      inputBtn.box.w - 1,
      inputBtn.box.h - 2
    );
  } else {
    // Default subtle background
    ink(60, 60, 80, 80).box(
      inputBtn.box.x,
      inputBtn.box.y + 1,
      inputBtn.box.w - 1,
      inputBtn.box.h - 2
    );
  }

  // Show draft text if there is any, otherwise show "Enter message..."
  const enterMsg = hasDraft
    ? draftText
    : (options?.inputPlaceholder ?? ("Enter message" + ellipsisTicker.text(help.repeat)));
  const textColor = inputBtn.down ? "black" : (hasDraft ? "lime" : (inputBtn.over ? "white" : 200));
  
  // Use the selected font for the bottom bar text (selectedTypeface already defined above)
  if (showEmoji && hasDraft && hasEmoji(enterMsg)) {
    const metrics = emojiMetrics(text, selectedTypeface, selectedRowHeight);
    const pos = { x: inputBtnX + 6, y: inputBtn.box.y + Math.floor((inputBtnHeight - metrics.rowHeight) / 2) };
    const preview = metrics.box(enterMsg, pos, Math.max(1, inputBtnWidth - 10)).lines[0];
    metrics.paint(api, escapeColorCodes(preview), pos.x, pos.y, textColor);
  } else {
    ink(textColor).write(enterMsg, { left: inputBtnX + 6, bottom: 9 },
      false, undefined, false, selectedTypeface);
  }

  } // end !inputHidden — footer chrome

  // Presence display - shows "here" (actively present) and "online"
  // (connected anywhere). Pieces that don't have real chat presence (e.g.
  // aa.mjs, which is a solo bridge to @jeffrey's macbook) can pass
  // options.presenceOverride to replace the counter with a custom line
  // like "@jeffrey · ADMIN".
  if (!client.connecting && options?.presenceOverride != null) {
    const line = options.presenceOverride;
    const hudLabel = hud?.currentLabel?.();
    const hudLabelBox = hudLabel?.btn?.box;
    const hudLabelBottom = hudLabelBox
      ? (hudLabelBox.y ?? 0) + (hudLabelBox.h ?? 0)
      : 12;
    const presenceX = 6;
    // Clamp Y so the counter + its 1px shadow stay inside the top chrome panel,
    // even when the HUD label box is tall (e.g. when a QR stamp is attached).
    const matrixChunky8Height = 8;
    const maxPresenceY = topMargin - matrixChunky8Height - 2;
    const presenceY = options?.presenceTop ?? Math.min(hudLabelBottom + 3, maxPresenceY);
    const onlineFgColor = options?.presenceColor || theme?.timestamp || 160;
    ink(0, 0, 0, 180).write(line, {
      x: presenceX + 1,
      top: presenceY + 1,
    }, false, undefined, false, "MatrixChunky8");
    if (Array.isArray(onlineFgColor)) {
      ink(...onlineFgColor).write(line, {
        x: presenceX,
        top: presenceY,
      }, false, undefined, false, "MatrixChunky8");
    } else {
      ink(onlineFgColor).write(line, {
        x: presenceX,
        top: presenceY,
      }, false, undefined, false, "MatrixChunky8");
    }
  } else if (!client.connecting) {
    const chatterCount = client?.chatterCount ?? 0;
    const onlineHandles = [...new Set(client?.onlineHandles || [])];
    const hereHandles = [...new Set(client?.hereHandles || [])];

    const hereCount = hereHandles.length;
    const onlineCount = onlineHandles.length;

    // Get HUD label dimensions to position below it
    const hudLabel = hud?.currentLabel?.();
    const hudLabelBox = hudLabel?.btn?.box;

    // QR code size from HUD label (if present, e.g., in laer-klokken)
    const rawQrSize = hudLabel?.qrSize ?? 0;
    const qrSize = rawQrSize > 0 && rawQrSize < 50 ? rawQrSize : 0;
    const qrTotalWidth = qrSize > 0 ? qrSize + 6 : 0;

    // A room may set the line's left edge itself (laklok runs it beside its
    // badge, on the top row).
    const presenceX = options?.presenceLeft ?? (6 + qrTotalWidth);
    // Sit just below the HUD corner label so the counter doesn't have to
    // dodge it horizontally. Falls back to a sensible default when the HUD
    // label hasn't reported a box yet. Clamp so the counter + its 1px shadow
    // stay inside the top chrome panel even when the HUD label is tall (QR).
    const matrixChunky8Height = 8;
    const hudLabelBottom = hudLabelBox
      ? (hudLabelBox.y ?? 0) + (hudLabelBox.h ?? 0)
      : 12;
    const maxPresenceY = topMargin - matrixChunky8Height - 2;
    const presenceY = options?.presenceTop ?? Math.min(hudLabelBottom + 3, maxPresenceY);

    const onlineFgColor = theme?.timestamp || 160;
    const presenceRightInset = options?.presenceRightInset
      ?? (options?.hideChrome ? 6 : 230);
    const tickerLeftEdge = screen.width - presenceRightInset;

    if (Array.isArray(options?.presenceRecent)) {
      // 🕰️ Who was last here instead of a head count (laklok): "@prutti now ·
      // @Hallo 12m · @snakes 3h", newest first, cut with "…" at the ticker.
      paintPresenceRecent(options.presenceRecent, {
        ink, text, theme, x: presenceX, y: presenceY, right: tickerLeftEdge, fg: onlineFgColor,
      });
    } else {
    // Build count label
    let countLabel;
    if (options?.presenceOnlineOnly) {
      countLabel = `${onlineCount || chatterCount} online`;
    } else if (hereCount > 0) {
      countLabel = `${hereCount} here`;
      if (onlineCount > hereCount) {
        countLabel += ` · ${onlineCount} online`;
      }
    } else if (onlineCount > 0) {
      countLabel = `${onlineCount} online`;
    } else {
      countLabel = chatterCount + " online";
    }

    // Render count label (with 1px shadow for contrast)
    ink(0, 0, 0, 180).write(countLabel, {
      x: presenceX + 1,
      top: presenceY + 1,
    }, false, undefined, false, "MatrixChunky8");
    ink(onlineFgColor).write(countLabel, {
      x: presenceX,
      top: presenceY,
    }, false, undefined, false, "MatrixChunky8");

    // Render active handles to the right of the count
    // The count may distinguish people viewing this piece (`here`) from the
    // wider service, but the names beside "online" should be that wider list.
    const activeHandles = onlineHandles.length > 0 ? onlineHandles : hereHandles;
    if (activeHandles.length > 0) {
      const countWidth = text.width(countLabel, "MatrixChunky8");
      let handleX = presenceX + countWidth + 4;
      const handleColor = theme?.handle || [255, 192, 203];

      for (let i = 0; i < activeHandles.length; i++) {
        const h = activeHandles[i].startsWith("@") ? activeHandles[i] : "@" + activeHandles[i];
        const hWidth = text.width(h, "MatrixChunky8");

        // Stop if we'd overlap the ticker area
        if (handleX + hWidth > tickerLeftEdge) {
          ink(0, 0, 0, 180).write("…", {
            x: handleX + 1,
            top: presenceY + 1,
          }, false, undefined, false, "MatrixChunky8");
          ink(onlineFgColor).write("…", {
            x: handleX,
            top: presenceY,
          }, false, undefined, false, "MatrixChunky8");
          break;
        }

        // Use handle's custom colors if cached, otherwise default pink
        const cleanHandle = activeHandles[i];
        const customColors = handleColorsCache.get(cleanHandle);
        if (customColors && customColors.length > 0) {
          let charX = handleX;
          for (let c = 0; c < h.length && c < customColors.length; c++) {
            const col = customColors[c];
            ink(0, 0, 0, 180).write(h[c], {
              x: charX + 1,
              top: presenceY + 1,
            }, false, undefined, false, "MatrixChunky8");
            ink(col.r, col.g, col.b).write(h[c], {
              x: charX,
              top: presenceY,
            }, false, undefined, false, "MatrixChunky8");
            charX += text.width(h[c], "MatrixChunky8");
          }
          if (h.length > customColors.length) {
            const remaining = h.slice(customColors.length);
            ink(0, 0, 0, 180).write(remaining, {
              x: charX + 1,
              top: presenceY + 1,
            }, false, undefined, false, "MatrixChunky8");
            if (Array.isArray(handleColor)) {
              ink(...handleColor).write(remaining, {
                x: charX,
                top: presenceY,
              }, false, undefined, false, "MatrixChunky8");
            } else {
              ink(handleColor).write(remaining, {
                x: charX,
                top: presenceY,
              }, false, undefined, false, "MatrixChunky8");
            }
          }
        } else {
          fetchHandleColors(cleanHandle).catch(() => {});
          ink(0, 0, 0, 180).write(h, {
            x: handleX + 1,
            top: presenceY + 1,
          }, false, undefined, false, "MatrixChunky8");
          if (Array.isArray(handleColor)) {
            ink(...handleColor).write(h, {
              x: handleX,
              top: presenceY,
            }, false, undefined, false, "MatrixChunky8");
          } else {
            ink(handleColor).write(h, {
              x: handleX,
              top: presenceY,
            }, false, undefined, false, "MatrixChunky8");
          }
        }

        handleX += hWidth + 3;
      }
    }
    } // end presenceRecent else
  }

  if (input.canType && !leaving()) {
    // Update draft message while typing
    if (input.text !== "...") {
      draftMessage = input.text;
    }
    
    // 🔍 Update @handle autocomplete
    if (handleAutocomplete && input.text !== "...") {
      const cursorPos = input.prompt?.textPos?.() ?? input.text.length;
      handleAutocomplete.update(input.text, cursorPos);
    }
    
    // Fixed preview frame height (doesn't change with font)
    const previewFrameHeight = getPreviewFrameHeight();
    
    const previewFrame = {
      x: 0,
      y: topMargin,
      width: screen.width,
      height: previewFrameHeight,
    };
    
    input.paint(api, false, previewFrame);

    // Character limit and font picker - centered at bottom of preview frame
    const len = chatMaxChars;
    const charCountText = `${input.text.length}/${len}`;
    const charCountWidth = text.width(charCountText); // Normal font
    
    // Font button dimensions (normal size)
    const fontBtnW = 22;
    const fontBtnH = 12;
    const fontBtnLabel = "Aa";
    const fontBtnLabelWidth = text.width(fontBtnLabel);
    
    // Total width of "Aa  0/N" centered
    const gap = 8; // Gap between Aa and count
    const totalWidth = fontBtnW + gap + charCountWidth;
    const centerX = Math.floor(screen.width / 2);
    const startX = centerX - Math.floor(totalWidth / 2);
    
    // Position at bottom of preview frame (same line as paste/enter)
    const bottomY = topMargin + previewFrame.height - 18;
    
    // Draw font button "Aa"
    const fontBtnX = startX;
    const fontBtnY = bottomY;
    const fontBtnOver = pen && pen.x >= fontBtnX && pen.x < fontBtnX + fontBtnW &&
                        pen.y >= fontBtnY && pen.y < fontBtnY + fontBtnH;
    
    ink(fontPickerOpen ? [80, 60, 120] : (fontBtnOver ? [60, 60, 80] : [40, 40, 60])).box(fontBtnX, fontBtnY, fontBtnW, fontBtnH);
    ink(fontPickerOpen ? [100, 80, 140] : [70, 70, 90]).box(fontBtnX, fontBtnY, fontBtnW, fontBtnH, "outline");
    ink(fontBtnOver || fontPickerOpen ? "yellow" : "white").write(fontBtnLabel, { 
      x: fontBtnX + Math.floor((fontBtnW - fontBtnLabelWidth) / 2), 
      y: fontBtnY + 2 
    });
    
    // Store button bounds for click detection
    fontPickerBtnBounds = { x: fontBtnX, y: fontBtnY, w: fontBtnW, h: fontBtnH };
    
    // Draw character count (normal font, to the right of Aa)
    const charCountX = fontBtnX + fontBtnW + gap;
    const charCountY = bottomY + 2; // Vertically align with button text
    ink(input.text.length > len ? "red" : "gray").write(charCountText, { x: charCountX, y: charCountY });

    // ✏️ Editing indicator — this submit will rewrite, not post.
    if (editingMessage) {
      ink(255, 210, 110).write("editing", {
        x: charCountX + charCountWidth + gap,
        y: charCountY,
      });
    }
    
    // 🔤 Font picker panel (when open) - drops UP from button
    if (fontPickerOpen) {
      const fontIds = Object.keys(CHAT_FONTS);
      const itemHeight = 20;
      const panelW = 100;
      const panelH = fontIds.length * itemHeight + 8;
      const panelX = fontBtnX;
      const panelY = fontBtnY - panelH - 2; // ABOVE the button (drop-up)
      
      // Panel background
      ink(30, 25, 45, 240).box(panelX, panelY, panelW, panelH);
      ink(80, 70, 110).box(panelX, panelY, panelW, panelH, "outline");
      
      // Store panel bounds for click detection
      fontPickerPanelBounds = { x: panelX, y: panelY, w: panelW, h: panelH };
      fontPickerItemBounds = [];
      
      fontIds.forEach((fontId, i) => {
        const fontConfig = CHAT_FONTS[fontId];
        const itemX = panelX + 4;
        const itemY = panelY + 4 + i * itemHeight;
        const itemW = panelW - 8;
        const itemH = itemHeight - 2;
        
        // Store bounds for this item
        fontPickerItemBounds.push({ x: itemX, y: itemY, w: itemW, h: itemH, fontId });
        
        // Check hover
        const isHovered = pen && pen.x >= itemX && pen.x < itemX + itemW &&
                          pen.y >= itemY && pen.y < itemY + itemH;
        const isSelected = fontId === userSelectedFont;
        
        // Item background
        if (isSelected) {
          ink(80, 60, 120).box(itemX, itemY, itemW, itemH);
        } else if (isHovered) {
          ink(50, 45, 70).box(itemX, itemY, itemW, itemH);
        }
        
        // Font sample text - render in that font
        const sampleTypeface = fontConfig.typeface;
        const sampleText = fontConfig.sample;
        const textColor = isSelected ? "yellow" : (isHovered ? "white" : [180, 180, 200]);
        ink(textColor).write(sampleText, { x: itemX + 2, y: itemY + 3 }, false, undefined, false, sampleTypeface);
        
        // Checkmark for selected
        if (isSelected) {
          ink("lime").write("✓", { x: itemX + itemW - 10, y: itemY + 3 }, false, undefined, false, "MatrixChunky8");
        }
      });
    } else {
      fontPickerPanelBounds = null;
      fontPickerItemBounds = [];
    }
  }
  
  // 🖼️ Render fullscreen painting modal (overlay over everything)
  if (modalPainting) {
    const { painting, code, metadata } = modalPainting;
    
    // Safety check - close modal if painting data is missing
    if (!painting) {
      modalPainting = null;
      return;
    }
    
    // Semi-transparent black backdrop
    ink(0, 0, 0, 220).box(0, 0, screen.width, screen.height);
    
    // Get actual dimensions (some paintings use .w/.h instead of .width/.height)
    const paintingW = painting.width || painting.w || 64;
    const paintingH = painting.height || painting.h || 64;
    
    // Scale painting to fit screen while maintaining aspect ratio
    const maxW = screen.width - 20;
    const maxH = screen.height - 40; // Leave room for title
    
    const scaleW = maxW / paintingW;
    const scaleH = maxH / paintingH;
    const scale = Math.min(scaleW, scaleH, 1); // Don't scale up past 1:1
    
    const displayW = Math.floor(paintingW * scale);
    const displayH = Math.floor(paintingH * scale);
    const x = Math.floor((screen.width - displayW) / 2);
    const y = Math.floor((screen.height - displayH) / 2) - 8;
    
    // Draw painting (scaled or 1:1)
    if (scale >= 1) {
      paste(painting, x, y);
    } else {
      paste(painting, x, y, { width: displayW, height: displayH });
    }
    
    // Draw border
    ink(255, 255, 255).box(x - 1, y - 1, displayW + 2, displayH + 2, "outline");
    
    // Draw title/code below painting
    const titleText = metadata?.handle ? `#${code} · @${metadata.handle}` : `#${code}`;
    ink(180, 180, 180).write(titleText, { center: "x", y: y + displayH + 6 }, undefined, undefined, false, "MatrixChunky8");
    
    // Store bounds for click detection (tap anywhere to close)
    modalPainting.bounds = { x, y, w: displayW, h: displayH };
    
    needsPaint(); // Keep modal visible
  }
  
  // 🔗 Render link confirmation modal (overlay over everything)
  if (linkConfirmModal) {
    const { type, text: linkText, displayText, description } = linkConfirmModal;
    
    // Semi-transparent black backdrop with slight purple tint
    ink(20, 15, 30, 230).box(0, 0, screen.width, screen.height);
    
    // Calculate modal dimensions based on content
    const hasDescription = description && description.length > 0;
    const modalW = Math.min(screen.width - 24, 180);
    const modalH = hasDescription ? 72 : 58;
    const modalX = Math.floor((screen.width - modalW) / 2);
    const modalY = Math.floor((screen.height - modalH) / 2);
    
    // Draw modal background with gradient-like effect
    ink(35, 30, 50).box(modalX, modalY, modalW, modalH); // Dark base
    ink(45, 40, 65).box(modalX + 1, modalY + 1, modalW - 2, modalH - 2); // Slightly lighter inner
    ink(80, 70, 110).box(modalX, modalY, modalW, modalH, "outline"); // Border
    ink(100, 90, 140).box(modalX + 1, modalY, modalW - 2, 1); // Top highlight
    
    // Draw action text based on type (using default font for header)
    let actionLabel;
    let actionColor;
    if (type === "url") {
      actionLabel = "Open URL?";
      actionColor = [120, 200, 255]; // Cyan for URLs
    } else if (type === "tape") {
      actionLabel = "Play tape?";
      actionColor = [255, 120, 200]; // Pink for tapes
    } else if (type === "handle") {
      actionLabel = "Visit or write?";
      actionColor = [255, 150, 200]; // Pink for handles
    } else if (type === "painting") {
      actionLabel = "View painting?";
      actionColor = [255, 180, 100]; // Orange for paintings
    } else if (type === "kidlisp") {
      actionLabel = "Run code?";
      actionColor = [200, 150, 255]; // Purple for kidlisp
    } else {
      actionLabel = "Run?";
      actionColor = [150, 255, 150]; // Green for commands
    }
    
    ink(...actionColor).write(actionLabel, { x: modalX + 6, y: modalY + 4 }, undefined, undefined, false, "MatrixChunky8");
    
    // Show the link/command text (truncated if needed)
    const maxDisplayLen = 22;
    const showText = displayText || linkText;
    const truncatedText = showText.length > maxDisplayLen 
      ? showText.slice(0, maxDisplayLen - 1) + "…" 
      : showText;
    ink(255, 255, 255).write(truncatedText, { x: modalX + 6, y: modalY + 16 });
    
    // Show command description if available (using MatrixChunky8 for compact look)
    if (hasDescription) {
      const maxDescLen = 28;
      const truncatedDesc = description.length > maxDescLen
        ? description.slice(0, maxDescLen - 1) + "…"
        : description;
      ink(140, 180, 140).write(truncatedDesc, { x: modalX + 6, y: modalY + 32 }, undefined, undefined, false, "MatrixChunky8");
    }
    
    // Draw the buttons (compact): yes / no, with an optional third `alt`
    // action between them — a handle offers the profile *or* mail.
    const { alt, yesLabel = "yes" } = linkConfirmModal;
    const btnW = alt ? 40 : 36;
    const btnH = 14;
    const btnY = modalY + modalH - btnH - 6;
    const btnGap = alt ? 6 : 12;
    const btnCount = alt ? 3 : 2;
    const totalBtnW = btnW * btnCount + btnGap * (btnCount - 1);
    const btnStartX = modalX + Math.floor((modalW - totalBtnW) / 2);
    const label = (t, bx, color) => {
      const w = text?.width?.(t, "MatrixChunky8") ?? t.length * 4;
      ink(...color).write(t, { x: bx + Math.floor((btnW - w) / 2), y: btnY + 3 }, undefined, undefined, false, "MatrixChunky8");
    };

    // Store button positions for hit detection
    linkConfirmModal.yesBtn = { x: btnStartX, y: btnY, w: btnW, h: btnH };
    linkConfirmModal.altBtn = alt ? { x: btnStartX + btnW + btnGap, y: btnY, w: btnW, h: btnH } : null;
    linkConfirmModal.noBtn = { x: btnStartX + (btnW + btnGap) * (btnCount - 1), y: btnY, w: btnW, h: btnH };

    // Yes button - green theme
    const yesHover = linkConfirmModal.hoverYes;
    const yb = linkConfirmModal.yesBtn;
    ink(yesHover ? [60, 140, 60] : [40, 90, 40]).box(yb.x, yb.y, yb.w, yb.h);
    ink(yesHover ? [100, 200, 100] : [70, 130, 70]).box(yb.x, yb.y, yb.w, yb.h, "outline");
    label(yesLabel, yb.x, yesHover ? [180, 255, 180] : [150, 220, 150]);

    // Alt button - teal, the envelope's colour
    if (alt) {
      const altHover = linkConfirmModal.hoverAlt;
      const ab = linkConfirmModal.altBtn;
      ink(altHover ? [0, 150, 175] : [0, 90, 105]).box(ab.x, ab.y, ab.w, ab.h);
      ink(altHover ? [200, 255, 255] : [120, 255, 255]).box(ab.x, ab.y, ab.w, ab.h, "outline");
      label(alt.label, ab.x, altHover ? [220, 255, 255] : [170, 240, 240]);
    }

    // No button - red theme
    const noHover = linkConfirmModal.hoverNo;
    const nb = linkConfirmModal.noBtn;
    ink(noHover ? [140, 50, 50] : [90, 35, 35]).box(nb.x, nb.y, nb.w, nb.h);
    ink(noHover ? [200, 90, 90] : [130, 60, 60]).box(nb.x, nb.y, nb.w, nb.h, "outline");
    label("no", nb.x, noHover ? [255, 180, 180] : [220, 150, 150]);
    
    needsPaint(); // Keep modal animating
  }
  
  // � Message copy modal (for copying plain message text)
  if (messageCopyModal) {
    const { message: msgText, from, copied, error } = messageCopyModal;
    
    // Semi-transparent black backdrop
    ink(20, 15, 30, 230).box(0, 0, screen.width, screen.height);
    
    // Calculate modal dimensions based on content
    const modalW = Math.min(screen.width - 24, 200);
    const modalH = 90;
    const modalX = Math.floor((screen.width - modalW) / 2);
    const modalY = Math.floor((screen.height - modalH) / 2);
    
    // Draw modal background
    ink(35, 30, 50).box(modalX, modalY, modalW, modalH);
    ink(45, 40, 65).box(modalX + 1, modalY + 1, modalW - 2, modalH - 2);
    ink(80, 70, 110).box(modalX, modalY, modalW, modalH, "outline");
    ink(100, 90, 140).box(modalX + 1, modalY, modalW - 2, 1);
    
    // Header: "Message from @handle"
    const truncatedFrom = from.length > 15 ? from.slice(0, 14) + "…" : from;
    ink(180, 180, 200).write("from " + truncatedFrom, { x: modalX + 6, y: modalY + 4 }, undefined, undefined, false, "MatrixChunky8");
    
    // Message preview (truncated)
    const maxMsgLen = 28;
    const truncatedMsg = msgText.length > maxMsgLen
      ? msgText.slice(0, maxMsgLen - 1) + "…"
      : msgText;
    ink(255, 255, 255).write(truncatedMsg, { x: modalX + 6, y: modalY + 18 });
    
    // Status text
    if (copied) {
      ink(150, 255, 150).write("Copied!", { x: modalX + 6, y: modalY + 36 }, undefined, undefined, false, "MatrixChunky8");
    } else if (error) {
      ink(255, 150, 150).write("Failed to copy", { x: modalX + 6, y: modalY + 36 }, undefined, undefined, false, "MatrixChunky8");
    }
    
    // Buttons
    const showDelete = deleteAllowed && messageCopyModal.isOwn && messageCopyModal.id;
    const showEdit = messageCopyModal.isOwn && messageCopyModal.id;
    const btnH = 14;
    const btnY = modalY + modalH - btnH - 8;
    const btnCount = 3 + (showEdit ? 1 : 0) + (showDelete ? 1 : 0);
    // Five buttons only fit the 200px modal if they slim down a little.
    const btnW = btnCount >= 5 ? 34 : 44;
    const btnGap = btnCount >= 5 ? 4 : 6;
    const totalBtnW = btnW * btnCount + btnGap * (btnCount - 1);
    const btnStartX = modalX + Math.floor((modalW - totalBtnW) / 2);
    const labelX = (bx, label) =>
      bx + Math.max(1, Math.floor((btnW - label.length * 6) / 2));

    // Heart button state
    const heartData = client.hearts?.get(messageCopyModal.id) || { count: 0, heartedByMe: false };
    const alreadyHearted = heartData.heartedByMe;

    // Store button positions for hit detection
    let nextX = btnStartX;
    messageCopyModal.heartBtn = { x: nextX, y: btnY, w: btnW, h: btnH };
    nextX += btnW + btnGap;
    messageCopyModal.copyBtn = { x: nextX, y: btnY, w: btnW, h: btnH };
    nextX += btnW + btnGap;
    if (showEdit) {
      messageCopyModal.editBtn = { x: nextX, y: btnY, w: btnW, h: btnH };
      nextX += btnW + btnGap;
    } else {
      messageCopyModal.editBtn = null;
    }
    if (showDelete) {
      messageCopyModal.deleteBtn = { x: nextX, y: btnY, w: btnW, h: btnH };
      nextX += btnW + btnGap;
    } else {
      messageCopyModal.deleteBtn = null;
    }
    messageCopyModal.closeBtn = { x: nextX, y: btnY, w: btnW, h: btnH };

    // Heart button - pink theme (all messages)
    const heartHover = messageCopyModal.hoverHeart;
    const heartBtnX = messageCopyModal.heartBtn.x;
    const heartLabel = alreadyHearted ? "♥" : "<3";
    ink(heartHover || alreadyHearted ? [130, 40, 70] : [90, 30, 50]).box(heartBtnX, btnY, btnW, btnH);
    ink(heartHover || alreadyHearted ? [220, 80, 120] : [160, 60, 90]).box(heartBtnX, btnY, btnW, btnH, "outline");
    ink(heartHover || alreadyHearted ? [255, 180, 210] : [230, 130, 160]).write(heartLabel, { x: labelX(heartBtnX, heartLabel), y: btnY + 3 }, undefined, undefined, false, "MatrixChunky8");

    // Copy button - cyan theme
    const copyHover = messageCopyModal.hoverCopy;
    const copyX = messageCopyModal.copyBtn.x;
    ink(copyHover ? [40, 100, 130] : [30, 70, 90]).box(copyX, btnY, btnW, btnH);
    ink(copyHover ? [80, 180, 220] : [60, 130, 160]).box(copyX, btnY, btnW, btnH, "outline");
    ink(copyHover ? [180, 240, 255] : [150, 210, 230]).write("copy", { x: labelX(copyX, "copy"), y: btnY + 3 }, undefined, undefined, false, "MatrixChunky8");

    // Edit button - amber theme (only for own messages)
    if (showEdit) {
      const editHover = messageCopyModal.hoverEdit;
      const editX = messageCopyModal.editBtn.x;
      ink(editHover ? [130, 100, 30] : [90, 70, 20]).box(editX, btnY, btnW, btnH);
      ink(editHover ? [220, 180, 70] : [160, 130, 50]).box(editX, btnY, btnW, btnH, "outline");
      ink(editHover ? [255, 230, 170] : [230, 200, 130]).write("edit", { x: labelX(editX, "edit"), y: btnY + 3 }, undefined, undefined, false, "MatrixChunky8");
    }

    // Delete button - red theme (only for own messages)
    if (showDelete) {
      const delHover = messageCopyModal.hoverDelete;
      const delX = messageCopyModal.deleteBtn.x;
      ink(delHover ? [130, 40, 40] : [90, 30, 30]).box(delX, btnY, btnW, btnH);
      ink(delHover ? [220, 80, 80] : [160, 60, 60]).box(delX, btnY, btnW, btnH, "outline");
      ink(delHover ? [255, 180, 180] : [230, 150, 150]).write("del", { x: labelX(delX, "del"), y: btnY + 3 }, undefined, undefined, false, "MatrixChunky8");
    }

    // Close button - gray theme
    const closeHover = messageCopyModal.hoverClose;
    const closeX = messageCopyModal.closeBtn.x;
    ink(closeHover ? [80, 75, 90] : [55, 50, 65]).box(closeX, btnY, btnW, btnH);
    ink(closeHover ? [120, 110, 140] : [90, 80, 110]).box(closeX, btnY, btnW, btnH, "outline");
    ink(closeHover ? [200, 200, 210] : [170, 170, 180]).write("close", { x: labelX(closeX, "close"), y: btnY + 3 }, undefined, undefined, false, "MatrixChunky8");
    
    needsPaint();
  }
  
  // 📰 News ticker + 📻 R8dio are suppressed when options.hideChrome is set
  // (e.g. aa.mjs wants a quieter top margin).
  if (options?.hideChrome) {
    r8dioEnabled = false;
  } else {
    if (!client.connecting && !modalPainting && !messageCopyModal) {
      paintNewsTicker({ ink, screen, text, hud }, theme);
      needsPaint();
    }
    if (!client.connecting && !modalPainting && !messageCopyModal) {
      r8dioEnabled = true;
      paintR8dioPlayer({ ink, screen, help, hud }, theme);
      needsPaint();
    } else {
      r8dioEnabled = false;
    }
  }

  // 🔍 Paint @handle autocomplete dropdown (last, so it renders on top of everything)
  if (handleAutocomplete?.visible && input?.canType) {
    const cursorPos = input.prompt?.pos?.(undefined, true);
    // Position below the text input area
    const dropdownX = (cursorPos?.x ?? leftMargin) + leftMargin;
    const dropdownY = (cursorPos?.y ?? topMargin) + topMargin + 14; // Below cursor line
    handleAutocomplete.paint(
      { ink, write: (t, opts) => ink().write(t, opts), box: (x, y, w, h, style) => ink().box(x, y, w, h, style), screen },
      { x: dropdownX, y: dropdownY }
    );
  }

  // 🖱️ Swap to the "active" cursor when the pen is over any interactive
  // control (handle / + / message field / font + attach menus). Desktop
  // nicety via the CSS SVG cursor; only fires on a state change.
  {
    const inBox = (b) => {
      if (!b || !pen) return false;
      const w = b.w ?? b.width, h = b.h ?? b.height;
      return pen.x >= b.x && pen.x < b.x + w && pen.y >= b.y && pen.y < b.y + h;
    };
    const boxes = [
      communityButton?.box,
      handleBtn?.btn?.box,
      attachBtnBounds,
      inputBtn?.box,
      fontPickerBtnBounds,
      ...attachMenuItemBounds,
      ...fontPickerItemBounds,
    ];
    const overUI = !leaving() && !!pen && boxes.some(inBox);
    if (overUI !== hoverCursorOn) {
      hoverCursorOn = overUI;
      api.cursor?.(overUI ? CURSOR_ACTIVE : CURSOR_PRECISE);
    }
  }
}

function act(
  {
    api,
    chat,
    pen,
    event: e,
    hud,
    piece,
    send,
    handle,
    store,
    beep,
    text,
    jump,
    net,
    typeface,
  },
  otherChat,
  options,
) {
  const client = otherChat || chat;
  if (helpRoom && communityButton) {
    communityButton.act(e, { push: () => jump("laklok") });
  }
  if (options?.allowDelete === false) deleteAllowed = false;

  // Calculate dynamic bottom margin based on selected font
  const selectedFontConfig = CHAT_FONTS[userSelectedFont] || CHAT_FONTS["font_1"];
  const bottomMargin = inputHidden ? hiddenBottom() : getBottomMargin(selectedFontConfig, typeface.blockHeight);

  // 📺 Capture `jump` for the iOS YouTube fallback (opens links externally).
  jumpApi = jump;
  sendApi = send;

  // 📺 YouTube modal swallows all chat interaction while it is open.
  // The overlay lives in the DOM on the main thread and reports its own
  // closure (tap-outside / close button / escape) back through the
  // `youtube:modal:closed` act alert — see openYoutubeModal().
  if (e.is("youtube:modal:closed")) {
    youtubeModalOpen = false;
    youtubeModalVideoId = null;
    return;
  }
  if (youtubeModalOpen) return;
  if (e.is("comments:modal:closed")) { commentsModalOpen = false; return; }
  if (commentsModalOpen) return;

  // 📎 Dropped image (desktop drag-drop) → upload + insert its #code.
  if (e.is("dropped:bitmap")) {
    if (e.painting) attachImage(e.painting, api, send, handle);
    return;
  }

  // 📎 Video-tape upload result is delivered to receive() (not act), because
  // the bios→piece routing for these custom types lands on the piece's
  // receive function — see chat's receive() below.

  // 📎 Attach (+) button — toggle the photo/video menu.
  if ((e.is("touch") || e.is("lift")) && attachBtnBounds && e.x !== undefined) {
    const inBtn =
      e.x >= attachBtnBounds.x && e.x < attachBtnBounds.x + attachBtnBounds.w &&
      e.y >= attachBtnBounds.y && e.y < attachBtnBounds.y + attachBtnBounds.h;
    if (inBtn && e.is("lift")) {
      beep();
      attachMenuOpen = !attachMenuOpen;
      return;
    }
  }

  // 📎 Attach menu — item selection + tap-outside-to-close.
  if (attachMenuOpen && (e.is("touch") || e.is("lift")) && e.x !== undefined) {
    for (const item of attachMenuItemBounds) {
      const inItem =
        e.x >= item.x && e.x < item.x + item.w &&
        e.y >= item.y && e.y < item.y + item.h;
      if (inItem && e.is("lift")) {
        beep();
        attachMenuOpen = false;
        if (item.key === "photo" && item.enabled) {
          // api.file() opens the native picker (camera + photo library on
          // mobile) and resolves to a bitmap.
          api.file?.()
            .then((bmp) => attachImage(bmp, api, send, handle))
            .catch((err) => {
              if (err && err !== "No file was selected!")
                console.warn("📎 photo pick cancelled/failed:", err);
            });
        } else if (item.key === "video" && item.enabled) {
          // Camera-roll video → MP4-backed !tape (reuses the tape pipeline).
          // api.file({ mode:"video" }) opens the native picker and resolves
          // with { kind:"video", data, mime, name, duration }.
          api.file?.({ mode: "video" })
            .then((file) => attachVideo(file, api, send, handle))
            .catch((err) => {
              if (err && err !== "No file was selected!")
                console.warn("📎 video pick cancelled/failed:", err);
            });
        }
        return;
      }
    }
    if (e.is("lift")) {
      const inPanel =
        attachMenuPanelBounds &&
        e.x >= attachMenuPanelBounds.x && e.x < attachMenuPanelBounds.x + attachMenuPanelBounds.w &&
        e.y >= attachMenuPanelBounds.y && e.y < attachMenuPanelBounds.y + attachMenuPanelBounds.h;
      const inBtn =
        attachBtnBounds &&
        e.x >= attachBtnBounds.x && e.x < attachBtnBounds.x + attachBtnBounds.w &&
        e.y >= attachBtnBounds.y && e.y < attachBtnBounds.y + attachBtnBounds.h;
      if (!inPanel && !inBtn) {
        attachMenuOpen = false;
        return;
      }
    }
  }

  // 📎 Escape closes the attach menu.
  if (attachMenuOpen && e.is("keyboard:down:escape")) {
    attachMenuOpen = false;
    return;
  }


  // 📰 News ticker interaction (hover + click)
  if (newsTickerBounds && pen && !linkConfirmModal && !messageCopyModal && !modalPainting) {
    const inBounds = pen.x >= newsTickerBounds.x && pen.x < newsTickerBounds.x + newsTickerBounds.w &&
                     pen.y >= newsTickerBounds.y && pen.y < newsTickerBounds.y + newsTickerBounds.h;
    
    // Update hover state
    if (e.is("move") || e.is("draw")) {
      newsTickerHovered = inBounds;
    }
    
    // Click to open the latest headline's comment page (touch only, not lift, to avoid scroll conflicts)
    if (e.is("touch") && inBounds) {
      beep();
      const latest = newsHeadlines[0];
      const target = latest?.code
        ? `out:https://news.aesthetic.computer/${latest.code}`
        : "out:https://news.aesthetic.computer";
      jump(target);
    }
  }
  
  // 📻 R8dio mini-player interaction
  if (r8dioEnabled && pen && !linkConfirmModal && !messageCopyModal && !modalPainting) {
    // Update hover states
    if (e.is("move") || e.is("draw")) {
      // Player area hover
      if (r8dioPlayerBounds) {
        r8dioHovered = pen.x >= r8dioPlayerBounds.x && pen.x < r8dioPlayerBounds.x + r8dioPlayerBounds.w &&
                       pen.y >= r8dioPlayerBounds.y && pen.y < r8dioPlayerBounds.y + r8dioPlayerBounds.h;
      }
      // Play button hover (entire bar is clickable, but button gets special hover)
      if (r8dioPlayBtnBounds) {
        r8dioPlayHovered = pen.x >= r8dioPlayBtnBounds.x && pen.x < r8dioPlayBtnBounds.x + r8dioPlayBtnBounds.w &&
                           pen.y >= r8dioPlayBtnBounds.y && pen.y < r8dioPlayBtnBounds.y + r8dioPlayBtnBounds.h;
      }
    }
    
    // Touch anywhere on bar toggles playback
    if (e.is("touch") && r8dioPlayerBounds) {
      const inBar = pen.x >= r8dioPlayerBounds.x && pen.x < r8dioPlayerBounds.x + r8dioPlayerBounds.w &&
                    pen.y >= r8dioPlayerBounds.y && pen.y < r8dioPlayerBounds.y + r8dioPlayerBounds.h;
      if (inBar) {
        beep();
        toggleR8dioPlayback(message => {
          send(message);
          if (message.type === "stream:play") options?.onAction?.("radio_play_requested");
          if (message.type === "stream:pause") options?.onAction?.("radio_pause_requested");
        });
      }
    }
  }
  
  // 🔗 Link confirmation modal intercepts all events
  if (linkConfirmModal) {
    const { yesBtn, noBtn, altBtn, alt, action } = linkConfirmModal;
    const inside = (b) => !!b && e.x >= b.x && e.x < b.x + b.w &&
                          e.y >= b.y && e.y < b.y + b.h;

    // Handle hover states
    if (e.is("move") || e.is("draw")) {
      if (yesBtn && noBtn) {
        linkConfirmModal.hoverYes = inside(yesBtn);
        linkConfirmModal.hoverAlt = inside(altBtn);
        linkConfirmModal.hoverNo = inside(noBtn);
      }
    }

    // Handle clicks — on lift only. Closing on touch let the same tap's lift
    // fall through to the message underneath and reopen a modal at once.
    if (e.is("lift")) {
      if (yesBtn && noBtn) {
        const clickedYes = inside(yesBtn);
        const clickedAlt = inside(altBtn);
        const clickedNo = inside(noBtn);

        if (clickedYes) {
          beep();
          hud.label(piece); // Set back label to current piece
          if (action) action(); // Execute the stored action
          linkConfirmModal = null;
        } else if (clickedAlt) {
          beep();
          hud.label(piece);
          alt?.action?.();
          linkConfirmModal = null;
        } else if (clickedNo) {
          beep();
          linkConfirmModal = null; // Just close
        }
        // Clicking outside buttons also closes the modal
        else {
          beep();
          linkConfirmModal = null;
        }
      }
    }
    
    // Escape key closes modal
    if (e.is("keyboard:down:escape")) {
      beep();
      linkConfirmModal = null;
    }
    
    return; // Block all other interactions when modal is open
  }
  
  // Message copy modal intercepts all events
  if (messageCopyModal) {
    const { heartBtn, copyBtn, editBtn, deleteBtn, closeBtn, message: msgText } = messageCopyModal;

    // Handle hover states
    if (e.is("move") || e.is("draw")) {
      if (copyBtn && closeBtn) {
        if (heartBtn) {
          messageCopyModal.hoverHeart = e.x >= heartBtn.x && e.x < heartBtn.x + heartBtn.w &&
                                        e.y >= heartBtn.y && e.y < heartBtn.y + heartBtn.h;
        }
        messageCopyModal.hoverCopy = e.x >= copyBtn.x && e.x < copyBtn.x + copyBtn.w &&
                                      e.y >= copyBtn.y && e.y < copyBtn.y + copyBtn.h;
        messageCopyModal.hoverClose = e.x >= closeBtn.x && e.x < closeBtn.x + closeBtn.w &&
                                       e.y >= closeBtn.y && e.y < closeBtn.y + closeBtn.h;
        if (deleteBtn) {
          messageCopyModal.hoverDelete = e.x >= deleteBtn.x && e.x < deleteBtn.x + deleteBtn.w &&
                                          e.y >= deleteBtn.y && e.y < deleteBtn.y + deleteBtn.h;
        }
        if (editBtn) {
          messageCopyModal.hoverEdit = e.x >= editBtn.x && e.x < editBtn.x + editBtn.w &&
                                        e.y >= editBtn.y && e.y < editBtn.y + editBtn.h;
        }
      }
    }

    // Handle clicks — on lift only (see the link modal above): a touch-close
    // let this tap's lift land on the message beneath and reopen the modal.
    if (e.is("lift")) {
      if (copyBtn && closeBtn) {
        const clickedHeart = heartBtn &&
                             e.x >= heartBtn.x && e.x < heartBtn.x + heartBtn.w &&
                             e.y >= heartBtn.y && e.y < heartBtn.y + heartBtn.h;
        const clickedCopy = e.x >= copyBtn.x && e.x < copyBtn.x + copyBtn.w &&
                            e.y >= copyBtn.y && e.y < copyBtn.y + copyBtn.h;
        const clickedClose = e.x >= closeBtn.x && e.x < closeBtn.x + closeBtn.w &&
                             e.y >= closeBtn.y && e.y < closeBtn.y + closeBtn.h;
        const clickedDelete = deleteBtn &&
                              e.x >= deleteBtn.x && e.x < deleteBtn.x + deleteBtn.w &&
                              e.y >= deleteBtn.y && e.y < deleteBtn.y + deleteBtn.h;
        const clickedEdit = editBtn &&
                            e.x >= editBtn.x && e.x < editBtn.x + editBtn.w &&
                            e.y >= editBtn.y && e.y < editBtn.y + editBtn.h;

        if (clickedEdit) {
          beep();
          // ✏️ Load the message into the composer; submit sends `chat:edit`.
          editingMessage = { id: messageCopyModal.id, opened: false };
          input.text = msgText;
          draftMessage = msgText;
          input.addUserText?.(msgText);
          input.snap?.();
          send({ type: "keyboard:text:replace", content: { text: msgText } });
          send({ type: "keyboard:open" });
          messageCopyModal = null;
        } else if (clickedHeart) {
          beep();
          client.sendHeart(messageCopyModal.id, token);
          messageCopyModal = null;
        } else if (clickedCopy) {
          beep();
          // Use the direct clipboard API in bios
          send({ type: "copy", content: msgText });
          messageCopyModal.copied = true;
          messageCopyModal.error = false;
          // Auto-close after showing "Copied!" for a moment
          setTimeout(() => {
            if (messageCopyModal) messageCopyModal = null;
          }, 800);
        } else if (clickedDelete) {
          beep();
          // Send delete request via WebSocket
          client.server.send("chat:delete", {
            token,
            sub: currentUserSub,
            id: messageCopyModal.id,
          });
          messageCopyModal = null;
        } else if (clickedClose) {
          beep();
          messageCopyModal = null;
        }
        // Clicking outside buttons also closes the modal
        else {
          beep();
          messageCopyModal = null;
        }
      }
    }
    
    // Handle clipboard result events
    if (e.is("copy:copied")) {
      messageCopyModal.copied = true;
      messageCopyModal.error = false;
    }
    if (e.is("copy:failed")) {
      messageCopyModal.copied = false;
      messageCopyModal.error = true;
    }
    
    // Escape key closes modal
    if (e.is("keyboard:down:escape")) {
      beep();
      messageCopyModal = null;
    }
    
    return; // Block all other interactions when modal is open
  }
  
  // �🖼️ Modal painting - tap anywhere or press Escape to close
  if (modalPainting) {
    // Skip the lift event from the click that opened the modal
    if (modalJustOpened && e.is("lift")) {
      modalJustOpened = false;
      return;
    }
    
    // Close on new touch or lift (after first lift is consumed)
    if (e.is("touch") || e.is("lift")) {
      beep();
      modalPainting = null;
      return;
    }
    
    if (e.is("keyboard:down:escape")) {
      beep();
      modalPainting = null;
    }
    
    return; // Block all other interactions when modal is open
  }
  
  // 🔤 Font picker interaction
  if (input.canType) {
    // 🔧 FIX: Soft-lock keyboard during content area touch/draw to prevent bios pointerup blur
    // Soft-lock for ALL content area touches, including interactive buttons (Aa, Enter, etc.)
    // so the keyboard stays open while interacting with them.
    const isInContentArea = e.y < api.screen.height - bottomMargin;
    if (isInContentArea) {
      if (e.is("touch") || e.is("draw")) {
        console.log("🔒 [chat act] SOFT-LOCKING keyboard (content area touch/draw)");
        send({ type: "keyboard:soft-lock" });
      }
      if (e.is("lift")) {
        console.log("🔓 [chat act] SOFT-UNLOCKING keyboard (content area lift)");
        send({ type: "keyboard:soft-unlock" });
      }
    }
    
    // Handle font picker button click (use e.x/e.y directly, pen may be undefined)
    if ((e.is("touch") || e.is("lift")) && fontPickerBtnBounds && e.x !== undefined) {
      const inBtn = e.x >= fontPickerBtnBounds.x && e.x < fontPickerBtnBounds.x + fontPickerBtnBounds.w &&
                    e.y >= fontPickerBtnBounds.y && e.y < fontPickerBtnBounds.y + fontPickerBtnBounds.h;
      console.log("🔤📍 [fontPicker btn] event:", e.name, "e:", e.x, e.y, "bounds:", fontPickerBtnBounds, "inBtn:", inBtn);
      if (inBtn && e.is("lift")) {
        console.log("🔤✅ [fontPicker btn] TOGGLING fontPickerOpen");
        beep();
        fontPickerOpen = !fontPickerOpen;
        return;
      }
    }
    
    // Handle font picker panel clicks
    if (fontPickerOpen && (e.is("touch") || e.is("lift")) && e.x !== undefined) {
      // Check if click is in an item
      for (const item of fontPickerItemBounds) {
        const inItem = e.x >= item.x && e.x < item.x + item.w &&
                       e.y >= item.y && e.y < item.y + item.h;
        if (inItem && e.is("lift")) {
          beep();
          userSelectedFont = item.fontId;
          fontPickerOpen = false;
          // Save preference locally
          store["chat:font"] = userSelectedFont;
          // 🔤 Update the text input to use the new font
          const fontConfig = CHAT_FONTS[userSelectedFont];
          if (fontConfig && input) {
            input.setFont(fontConfig.typeface || "font_1");
          }
          // Trigger message re-layout with new font
          messagesNeedLayout = true;
          return;
        }
      }
      
      // Check if click is outside panel (close it)
      if (fontPickerPanelBounds && e.is("lift")) {
        const inPanel = e.x >= fontPickerPanelBounds.x && e.x < fontPickerPanelBounds.x + fontPickerPanelBounds.w &&
                        e.y >= fontPickerPanelBounds.y && e.y < fontPickerPanelBounds.y + fontPickerPanelBounds.h;
        const inBtn = fontPickerBtnBounds && e.x >= fontPickerBtnBounds.x && e.x < fontPickerBtnBounds.x + fontPickerBtnBounds.w &&
                      e.y >= fontPickerBtnBounds.y && e.y < fontPickerBtnBounds.y + fontPickerBtnBounds.h;
        if (!inPanel && !inBtn) {
          fontPickerOpen = false;
          return;
        }
      }
    }
    
    // Escape closes font picker
    if (fontPickerOpen && e.is("keyboard:down:escape")) {
      beep();
      fontPickerOpen = false;
      return;
    }
  }
  
  // if (e.is("viewport-height:changed")) {
  // console.log("✨ New keyboard cutoff would be:", e.y, "?");
  // notice(e.y);
  // }

  if (e.is("reframed")) {
    reframePending = true;
    messagesNeedLayout = true;
  }

  // TODO: ChatToDisk: The chat module will need some kind of "focus" in order
  //                   to enable scroll and such.. maybe.

  if (!input.canType) {
    // 👇 Message Picking
    
    // 🔴 Store isDragging state BEFORE we reset it, so lift handlers can use it
    const wasScrollingOnLift = isDragging;

    if (e.is("lift")) {
      tapState = null;
      // Reset drag tracking on lift (AFTER storing the state above)
      isDragging = false;
      dragStartPos = null;
    }

    // 📜 Track drag start for scroll detection
    if (e.is("touch")) {
      dragStartPos = { x: e.x, y: e.y };
      isDragging = false; // Reset - will become true if we move enough
      isFlinging = false; // Stop inertial scroll on new touch
      scrollVelocity = 0;
    }

    // 👈 Tapping
    if (e.is("touch")) {
      // Skip message interaction if clicking in top UI area (News, r8dio, online count)
      if (e.y < topMargin) {
        // Let the top UI buttons handle this click
        return;
      }
      
      // Detect if we are inside a message or not.
      for (let i = client.messages.length - 1; i >= 0; i--) {
        const message = client.messages[i];
        if (!message.tb || !message.layout) {
          continue; // If `tb` is not defined then kill this. 👾
          // console.log("No message layout found for:", message);
        }
        
        // Calculate the full clickable area including painting previews
        const hasPreview = message.layout.paintingCodes?.length > 0;
        const previewAreaHeight = hasPreview ? 68 : 0; // 64px preview + 4px gap
        const fullHeight = message.layout.height + previewAreaHeight;
        
        if (
          e.x > message.layout.x &&
          e.x < message.layout.x + messageHitWidth(message.layout) &&
          e.y > message.layout.y &&
          e.y < message.layout.y + fullHeight
        ) {
          message.layout.inBox = true;

          // 🗣️ `vox` chip press — checked before the timestamp, since the chip
          // sits just past it on the same row. The press is only armed here;
          // the lift decides, so a scroll that starts on the chip still
          // scrolls. `clicked` has to be set before breaking out — it is what
          // the lift handler looks for.
          const voxBox = message.layout.vox;
          if (voxBox) {
            const voxStartX = message.layout.x + voxBox.x;
            voxBox.over =
              e.x > voxStartX &&
              e.x < voxStartX + voxBox.width &&
              e.y > voxBox.y &&
              e.y < voxBox.y + voxBox.height;
            if (voxBox.over) {
              message.clicked = true;
              break;
            }
          }

          // 🌐 The translate chip arms the same way.
          const trBox = message.layout.tr;
          if (trBox) {
            trBox.over = overChip(trBox, message.layout, e);
            if (trBox.over) {
              message.clicked = true;
              break;
            }
          }

          const commentBox = message.layout.comments;
          if (commentBox && e.x >= message.layout.x + commentBox.x && e.x < message.layout.x + commentBox.x + commentBox.width && e.y >= commentBox.y && e.y < commentBox.y + commentBox.height) {
            message.clicked = true;
            break;
          }

          // 📆 `timestamp` hover and activate.
          const timestamp = message.layout.timestamp;
          const startX = message.layout.x + timestamp.x;
          if (
            e.x > startX &&
            e.x < startX + timestamp.width &&
            e.y > timestamp.y &&
            e.y < timestamp.y + timestamp.height
          ) {
            timestamp.over = true;
            break;
          }

          // Skip element interaction for deleted messages
          if (message.deleted) break;

          // Check for hover on interactive elements
          const parsedElements = message._parsedElements || parseMessageElements(message.fullMessage);
          const relativeX = e.x - message.layout.x;
          const relativeY = e.y - message.layout.y;

          // Reset hover states
          if (!message.layout.hoveredElements) {
            message.layout.hoveredElements = new Set();
          }
          message.layout.hoveredElements.clear();

          // Check each interactive element for hover
          for (const element of parsedElements) {
            // Use per-message font settings
            const msgRowHeight = message.computedRowHeight || (typeface.blockHeight + 1);
            const msgTypefaceName = message.computedTypefaceName;
            const elementPosition = calculateElementPosition(
              element, 
              message.fullMessage, 
              message.tb.lines,
              message._emojiText || text,
              msgRowHeight,
              msgTypefaceName,
              message._emojiText && message.tb.charMap
            );
            
            if (elementPosition && isClickInsideElement(relativeX, relativeY, elementPosition)) {
              message.layout.hoveredElements.add(element);
              break; // Only hover one element at a time
            }
          }
          
          // 🎨 Check for hover on painting previews
          if (message.layout.paintingCodes) {
            const previewY = message.layout.y + message.layout.height + 4;
            let previewX = message.layout.x;
            const previewSize = 64; // Fixed size for Ken Burns previews
            
            message.layout.hoveredPainting = null;
            message.layout.hoveredPaintingIndex = null;
            
            for (let codeIdx = 0; codeIdx < message.layout.paintingCodes.length; codeIdx++) {
              const code = message.layout.paintingCodes[codeIdx];
              const cached = paintingPreviewCache.get(code);
              if (cached) {
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewSize &&
                  e.y >= previewY &&
                  e.y < previewY + previewSize
                ) {
                  message.layout.hoveredPainting = code;
                  message.layout.hoveredPaintingIndex = codeIdx;
                  break;
                }
                
                previewX += previewSize + 2; // Move to next preview with 2px gap
              } else {
                previewX += 64; // Reserve space for loading preview
              }
            }
          }
          
          // 📺 Check for hover on YouTube previews
          if (message.layout.youtubeVideoIds) {
            const paintingOffset = message.layout.paintingCodes ? 74 : 0;
            const previewY = message.layout.y + message.layout.height + 4 + paintingOffset;
            let previewX = message.layout.x;
            const { width: previewW, height: previewH } = linkPreviewSize(api.screen);
            
            message.layout.hoveredYoutube = null;
            
            for (let vidIdx = 0; vidIdx < message.layout.youtubeVideoIds.length; vidIdx++) {
              const videoId = message.layout.youtubeVideoIds[vidIdx];
              const cached = youtubePreviewCache.get(videoId);
              if (cached) {
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewW &&
                  e.y >= previewY &&
                  e.y < previewY + previewH
                ) {
                  message.layout.hoveredYoutube = videoId;
                  break;
                }
                previewX += previewW + 4;
              } else {
                previewX += previewW + 4;
              }
            }
          }
          
          // 🔗 Check for hover on OG link previews
          if (message.layout.ogUrls) {
            const paintingOffset = message.layout.paintingCodes ? 74 : 0;
            const youtubeOffset = message.layout.youtubeVideoIds ? linkPreviewSize(api.screen).youtubeBand : 0;
            const previewY = message.layout.y + message.layout.height + 4 + paintingOffset + youtubeOffset;
            let previewX = message.layout.x;
            const { width, height } = linkPreviewSize(api.screen);
            
            message.layout.hoveredOgUrl = null;
            
            for (let urlIdx = 0; urlIdx < message.layout.ogUrls.length; urlIdx++) {
              const url = message.layout.ogUrls[urlIdx];
              const cached = ogPreviewCache.get(url);
              if (cached && (cached.imageData || cached.faviconData) && !cached.failed) {
                const previewW = cached.imageData ? width : 32;
                const previewH = cached.imageData ? height : 32;
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewW &&
                  e.y >= previewY &&
                  e.y < previewY + previewH
                ) {
                  message.layout.hoveredOgUrl = url;
                  break;
                }
                previewX += previewW + 4;
              }
            }
          }

          // Store the clicked message for potential interaction
          message.clicked = true;

          // TODO: ⏰ Add timestamp hover and activate per message.
          //            - With 'delete' action.
        }
      }
    }

    if (e.is("lift")) {
      for (let i = client.messages.length - 1; i >= 0; i--) {
        const message = client.messages[i];
        if (!message.tb || !message.layout) {
          continue; // If `tb` is not defined then kill this. 👾
        }
        message.layout.inBox = false;
        
        // Handle clicks on interactive elements with proper hit detection
        // 🚫 Skip link activation if user was scrolling/dragging
        if (message.clicked) {
          // Always reset clicked state
          message.clicked = false;
          
          // But only process interaction if not scrolling
          if (wasScrollingOnLift) {
            continue; // User was scrolling, skip link activation
          }

          // Skip interaction for deleted messages
          if (message.deleted) continue;

          const commentBox = message.layout.comments;
          if (commentBox && e.x >= message.layout.x + commentBox.x && e.x < message.layout.x + commentBox.x + commentBox.width && e.y >= commentBox.y && e.y < commentBox.y + commentBox.height && domApi) {
            commentsModalOpen = true;
            domApi.html`<script id="chat-comments-script">
              (() => {
                let left = false, close;
                const closed = () => {
                  document.getElementById("chat-comments-script")?.remove();
                  window.acDISK_SEND?.({ type: "piece:act-alert", content: "comments:modal:closed" });
                };
                (window.acCONTENT_EVENTS ||= []).push(() => { left = true; close?.(); });
                import("/aesthetic.computer/lib/chat-comments.mjs").then(({ openChatComments }) => {
                  if (!left) close = openChatComments("${client.commentInstance}", "${message.id}", closed);
                }).catch(closed);
              })();
            </script>`;
            return;
          }

          // Track if any interactive element was clicked
          let clickedInteractiveElement = false;

          // Use cached parsed elements
          const parsedElements = message._parsedElements || parseMessageElements(message.fullMessage);
          
          // Calculate click position relative to message
          const relativeX = e.x - message.layout.x;
          const relativeY = e.y - message.layout.y;

          // 🗣️ Speak this message in prutti's voice (tap again to stop). The
          // chip owns a box outside the text, so it stays tappable however
          // the message wraps.
          const voxBox = message.layout.vox;
          if (voxBox) {
            const voxStartX = message.layout.x + voxBox.x;
            if (
              e.x > voxStartX - 2 &&
              e.x < voxStartX + voxBox.width + 2 &&
              e.y > voxBox.y - 2 &&
              e.y < voxBox.y + voxBox.height + 2
            ) {
              beep();
              voxToggle(message, api);
              clickedInteractiveElement = true;
              continue; // Next message; this one is handled.
            }
          }

          // 🌐 Flip between the original and the translation.
          if (message.layout.tr && overChip(message.layout.tr, message.layout, e, 2)) {
            beep();
            translator?.flip(message);
            clickedInteractiveElement = true;
            continue;
          }

          // Check each interactive element for hit detection
          for (const element of parsedElements) {
            // Calculate the position of this element in the rendered text
            // Use per-message font settings
            const msgRowHeight = message.computedRowHeight || (typeface.blockHeight + 1);
            const msgTypefaceName = message.computedTypefaceName;
            const elementPosition = calculateElementPosition(
              element, 
              message.fullMessage, 
              message.tb.lines,
              message._emojiText || text,
              msgRowHeight,
              msgTypefaceName,
              message._emojiText && message.tb.charMap
            );
            
            if (elementPosition && isClickInsideElement(relativeX, relativeY, elementPosition)) {
              clickedInteractiveElement = true;
              if (element.type === "handle") {
                beep();
                // A handle opens two doors: their profile, or a letter to
                // them in `mail` with the address already filled in.
                linkConfirmModal = {
                  type: "handle",
                  text: element.text,
                  displayText: element.text,
                  description: "their profile, or mail",
                  yesLabel: "profile",
                  alt: { label: "mail", action: () => jump(`mail~${element.text}`) },
                  action: () => jump(element.text)
                };
                break;
              } else if (element.type === "prompt") {
                // Skip individual quote marks - only handle full prompts
                if (element.text === "'") {
                  clickedInteractiveElement = false;
                  continue;
                }
                
                beep();
                const innerPrompt = element.text.slice(1, -1); // Unquote prompt text.
                let jumpTarget;
                if (innerPrompt.startsWith(">")) {
                  jumpTarget = "prompt~" + innerPrompt.slice(1);
                } else if (innerPrompt.startsWith("#")) {
                  jumpTarget = "painting#" + innerPrompt.slice(1);
                } else {
                  jumpTarget = "prompt~" + innerPrompt;
                }
                if (element.jumpTo) jumpTarget = element.jumpTo; // a shortened piece link
                // Get command description from registry
                const cmdDescription = getCommandDescription(innerPrompt);
                // Show confirmation modal
                linkConfirmModal = {
                  type: "prompt",
                  text: jumpTarget,
                  displayText: innerPrompt,
                  description: cmdDescription,
                  action: () => jump(jumpTarget)
                };
                break;
              } else if (element.type === "prompt-content") {
                // Click on content inside quotes - treat as prompt
                beep();
                const innerPrompt = element.text;
                let jumpTarget;
                if (innerPrompt.startsWith(">")) {
                  jumpTarget = "prompt~" + innerPrompt.slice(1);
                } else if (innerPrompt.startsWith("#")) {
                  jumpTarget = "painting#" + innerPrompt.slice(1);
                } else {
                  jumpTarget = "prompt~" + innerPrompt;
                }
                if (element.jumpTo) jumpTarget = element.jumpTo; // a shortened piece link
                // Get command description from registry
                const cmdDescription = getCommandDescription(innerPrompt);
                // Show confirmation modal
                linkConfirmModal = {
                  type: "prompt",
                  text: jumpTarget,
                  displayText: innerPrompt,
                  description: cmdDescription,
                  action: () => jump(jumpTarget)
                };
                break;
              } else if (element.type === "kidlisp-token") {
                // Find the full kidlisp code block (all tokens between the quotes)
                const kidlispTokens = parsedElements.filter(el => el.type === "kidlisp-token");
                if (kidlispTokens.length > 0) {
                  // Get the full range from first to last token
                  const firstToken = kidlispTokens[0];
                  const lastToken = kidlispTokens[kidlispTokens.length - 1];
                  const fullKidlispCode = message.fullMessage.substring(firstToken.start, lastToken.end);
                  
                  beep();
                  // Show confirmation modal for kidlisp
                  linkConfirmModal = {
                    type: "kidlisp",
                    text: fullKidlispCode,
                    displayText: fullKidlispCode.slice(0, 30),
                    description: "Execute KidLisp code",
                    action: () => jump(fullKidlispCode)
                  };
                }
                break;
              } else if (element.type === "email") {
                beep();
                linkConfirmModal = {
                  type: "email",
                  text: element.text,
                  displayText: element.text,
                  description: "Send email",
                  action: () => jump("out:mailto:" + element.text)
                };
                break;
              } else if (element.type === "url") {
                beep();
                // `!code` tokens are tapes, not external URLs — open them in
                // the video player (matches tapes.mjs: jump(`video~!${id}`)).
                // The chat-highlighting parser tags tapes as "url" so they
                // share link rendering; we branch here on the "!" prefix.
                if (element.text.startsWith("!")) {
                  const tapeCode = element.text.slice(1);
                  linkConfirmModal = {
                    type: "tape",
                    text: element.text,
                    displayText: element.text,
                    description: "Play this tape",
                    action: () => jump(`video~!${tapeCode}`)
                  };
                  break;
                }
                // 🎮 A cartridge link plays in the `gameboy` piece. The URL
                // rides in `store` because `~` params would mangle it.
                const romHref = /^www\./i.test(element.text) ? "https://" + element.text : element.text;
                if (/^https?:\/\/[^\s]+\.gbc?([?#]|$)/i.test(romHref)) {
                  linkConfirmModal = {
                    type: "url",
                    text: element.text,
                    displayText: element.text,
                    description: "Play on Game Boy",
                    yesLabel: "play",
                    action: () => {
                      store["gameboy:rom-url"] = romHref;
                      jump("gameboy");
                    },
                    alt: { label: "open", action: () => jump("out:" + element.text) },
                  };
                  break;
                }
                // Show confirmation modal for external URL
                linkConfirmModal = {
                  type: "url",
                  text: element.text,
                  displayText: element.text,
                  description: "Open in browser",
                  action: () => jump("out:" + element.text)
                };
                break;
              } else if (element.type === "ytlink") {
                beep();
                // 📺 Televised-guest chip → the broadcast's popout live chat.
                linkConfirmModal = {
                  type: "url",
                  text: element.text,
                  displayText: "YouTube live chat",
                  description: "Open in browser",
                  action: () => jump("out:" + element.text)
                };
                break;
              } else if (element.type === "painting") {
                beep();
                // Show confirmation modal for painting
                linkConfirmModal = {
                  type: "painting",
                  text: element.text,
                  displayText: element.text,
                  description: "View this painting",
                  action: () => jump("painting" + element.text)
                };
                break;
              } else if (element.type === "kidlisp") {
                beep();
                // Show confirmation modal for kidlisp reference
                linkConfirmModal = {
                  type: "kidlisp",
                  text: element.text,
                  displayText: element.text,
                  description: "Open KidLisp piece",
                  action: () => jump(element.text)
                };
                break;
              } else if (element.type === "clock") {
                beep();
                // Show confirmation modal for clock reference
                linkConfirmModal = {
                  type: "clock",
                  text: element.text,
                  displayText: element.text,
                  description: "Open clock piece",
                  action: () => jump(element.text)
                };
                break;
              } else if (element.type === "r8dio") {
                beep();
                // Show confirmation modal for r8dio radio
                linkConfirmModal = {
                  type: "r8dio",
                  text: "r8dio",
                  displayText: "r8Dio",
                  description: "Listen to Danish talk radio",
                  action: () => jump("r8dio")
                };
                break;
              } else if (element.type === "youtube") {
                beep();
                // Open YouTube modal directly (no confirmation needed)
                openYoutubeModal(element.videoId);
                clickedInteractiveElement = true;
                break;
              }
            }
          }
          
          // 🎨 Check if click was on a painting preview
          if (message.layout.paintingCodes) {
            const previewY = message.layout.y + message.layout.height + 4;
            let previewX = message.layout.x;
            const previewSize = 64; // Fixed size for Ken Burns previews
            
            for (const code of message.layout.paintingCodes) {
              const cached = paintingPreviewCache.get(code);
              if (cached) {
                // Check if click is inside this preview
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewSize &&
                  e.y >= previewY &&
                  e.y < previewY + previewSize
                ) {
                  clickedInteractiveElement = true;
                  beep();
                  // Open painting in fullscreen modal
                  modalPainting = {
                    painting: cached.painting,
                    code: cached.code,
                    metadata: cached.metadata
                  };
                  modalJustOpened = true; // Prevent closing on same click
                  break;
                }
                
                previewX += previewSize + 2; // Move to next preview with 2px gap
              } else {
                previewX += 64; // Reserve space for loading preview (no gap)
              }
            }
          }
          
          // 🧬 Check if click was on a live KidLisp preview
          if (message.layout.kidlispCodes && !clickedInteractiveElement) {
            const box = kidlispPreviewHits.find((b) => e.x >= b.x && e.x < b.x + b.w && e.y >= b.y && e.y < b.y + b.h);
            if (box && message.layout.kidlispCodes.includes(box.code)) {
              clickedInteractiveElement = true;
              beep();
              linkConfirmModal = {
                type: "kidlisp",
                text: box.code,
                displayText: box.code,
                description: "Open KidLisp piece",
                action: () => jump(box.code),
              };
            }
          }

          // 📺 Check if click was on a YouTube preview
          if (message.layout.youtubeVideoIds && !clickedInteractiveElement) {
            const paintingOffset = message.layout.paintingCodes ? 74 : 0;
            const previewY = message.layout.y + message.layout.height + 4 + paintingOffset;
            let previewX = message.layout.x;
            const { width: previewW, height: previewH } = linkPreviewSize(api.screen);
            
            for (const videoId of message.layout.youtubeVideoIds) {
              const cached = youtubePreviewCache.get(videoId);
              if (cached) {
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewW &&
                  e.y >= previewY &&
                  e.y < previewY + previewH
                ) {
                  clickedInteractiveElement = true;
                  beep();
                  // Open YouTube modal
                  openYoutubeModal(videoId);
                  break;
                }
                previewX += previewW + 4;
              } else {
                previewX += previewW + 4;
              }
            }
          }
          
          // 🔗 Check if click was on an OG link preview
          if (message.layout.ogUrls && !clickedInteractiveElement) {
            const paintingOffset = message.layout.paintingCodes ? 74 : 0;
            const youtubeOffset = message.layout.youtubeVideoIds ? linkPreviewSize(api.screen).youtubeBand : 0;
            const previewY = message.layout.y + message.layout.height + 4 + paintingOffset + youtubeOffset;
            let previewX = message.layout.x;
            const { width, height } = linkPreviewSize(api.screen);
            
            for (const url of message.layout.ogUrls) {
              const cached = ogPreviewCache.get(url);
              if (cached && (cached.imageData || cached.faviconData) && !cached.failed) {
                const previewW = cached.imageData ? width : 32;
                const previewH = cached.imageData ? height : 32;
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewW &&
                  e.y >= previewY &&
                  e.y < previewY + previewH
                ) {
                  clickedInteractiveElement = true;
                  beep();
                  // Show confirmation modal for external URL (same as text link)
                  const ogTitle = cached.title || url;
                  linkConfirmModal = {
                    type: "url",
                    text: url,
                    displayText: ogTitle.length > 40 ? ogTitle.slice(0, 38) + "…" : ogTitle,
                    description: cached.siteName || "Open in browser",
                    action: () => jump("out:" + url)
                  };
                  break;
                }
                previewX += previewW + 4;
              }
            }
          }
          
          // 📋 If click was on plain message text (not interactive elements), show copy modal
          // Only show if this was a tap, not a drag/scroll (scroll already handled above with continue)
          if (!clickedInteractiveElement && !linkConfirmModal && !modalPainting) {
            // Check if click was within the message text bounds
            const messageTextHeight = message.layout.height;
            if (relativeX >= 0 && relativeY >= 0 && relativeY < messageTextHeight && !message.deleted) {
              beep();
              messageCopyModal = {
                message: message.fullMessage,
                from: message.from,
                when: message.when,
                sub: message.sub,
                id: message.id,
                isOwn: !!(currentUserSub && message.sub === currentUserSub),
                copied: false,
                error: false,
              };
            }
          }
        }

        // Timestamps (Moderation Menu)
        const timestamp = message.layout.timestamp;
        if (timestamp.over) {
          timestamp.over = false;
        }
        
        // Clear hover states on lift
        if (message.layout.hoveredElements) {
          message.layout.hoveredElements.clear();
        }
      }
    }

    // 📜 Scrolling
    if (e.is("draw")) {
      // Track if user has scrolled/dragged beyond threshold
      if (dragStartPos && !isDragging) {
        const dx = Math.abs(e.x - dragStartPos.x);
        const dy = Math.abs(e.y - dragStartPos.y);
        if (dx > dragDistanceThreshold || dy > dragDistanceThreshold) {
          isDragging = true; // Mark as dragging - will prevent link activation on lift
        }
      }

      // Stop any active fling when user grabs again
      isFlinging = false;
      // EMA over recent deltas so a brief pause before lift doesn't kill the fling
      scrollVelocity = scrollVelocity * 0.4 + e.delta.y * 0.6;

      scroll += e.delta.y;
      store["chat:scroll"] = scroll;
      boundScrollSoft();
      messagesNeedLayout = true;
    }

    // 📜 Start inertial fling on lift
    // Note: use wasScrollingOnLift because isDragging is reset earlier in this same lift event.
    // An out-of-bounds release ALWAYS flings — otherwise a slow lift while
    // overscrolled had no spring to bring it home and stuck past the edge.
    if (
      e.is("lift") &&
      wasScrollingOnLift &&
      (Math.abs(scrollVelocity) > SCROLL_MIN_VELOCITY ||
        scroll < 0 ||
        scroll > maxScroll())
    ) {
      isFlinging = true;
    }

    if (e.is("keyboard:down:arrowdown")) {
      scroll -= 10;
      store["chat:scroll"] = scroll;
      boundScroll();
      // computeMessagesLayout(api);
      messagesNeedLayout = true;
    }

    if (e.is("keyboard:down:arrowup")) {
      scroll += 10;
      store["chat:scroll"] = scroll;
      boundScroll();
      // computeMessagesLayout(api);
      messagesNeedLayout = true;
    }

    if (e.is("scroll")) {
      isFlinging = false;
      scroll -= e.y;
      store["chat:scroll"] = scroll;
      boundScroll();
      messagesNeedLayout = true;
    }

    // Track hover state for button visual feedback
    if (e.is("move")) {
      handleBtn.over = handleBtn.btn.box.contains(e);
      inputBtn.over = inputBtn.box.contains(e);
      
      let hoveredAnyElement = false;
      hoveredMessageIndex = null; // Reset hovered message tracking
      
      // Skip message hover detection if in top UI area
      if (e.y < topMargin) {
        // Clear any existing hover states
        for (let i = 0; i < client.messages.length; i++) {
          const message = client.messages[i];
          if (message.layout?.hoveredElements) {
            message.layout.hoveredElements.clear();
          }
        }
        return;
      }
      
      // Also track hover on message elements (handles, links, etc.)
      for (let i = client.messages.length - 1; i >= 0; i--) {
        const message = client.messages[i];
        if (!message.tb || !message.layout) {
          continue;
        }
        
        // Check if hovering over this message
        if (
          e.x > message.layout.x &&
          e.x < message.layout.x + messageHitWidth(message.layout) &&
          e.y > message.layout.y &&
          e.y < message.layout.y + message.layout.height
        ) {
          // 🎯 Track which message is hovered for background highlight
          hoveredMessageIndex = i;

          // Skip element interaction for deleted messages
          if (message.deleted) break;

          // Check for hover on interactive elements
          const parsedElements = message._parsedElements || parseMessageElements(message.fullMessage);
          const relativeX = e.x - message.layout.x;
          const relativeY = e.y - message.layout.y;

          // Reset hover states
          if (!message.layout.hoveredElements) {
            message.layout.hoveredElements = new Set();
          }
          message.layout.hoveredElements.clear();

          // Check each interactive element for hover
          for (const element of parsedElements) {
            // Use per-message font settings
            const msgRowHeight = message.computedRowHeight || (typeface.blockHeight + 1);
            const msgTypefaceName = message.computedTypefaceName;
            const elementPosition = calculateElementPosition(
              element, 
              message.fullMessage, 
              message.tb.lines,
              message._emojiText || text,
              msgRowHeight,
              msgTypefaceName,
              message._emojiText && message.tb.charMap
            );
            
            if (elementPosition && isClickInsideElement(relativeX, relativeY, elementPosition, text, msgTypefaceName)) {
              message.layout.hoveredElements.add(element);
              hoveredAnyElement = true;
              break; // Only hover one element at a time
            }
          }
          
          // 🗣️ Check vox chip hover (a button, so it takes the pointer).
          const voxBox = message.layout.vox;
          if (voxBox) {
            const voxStartX = message.layout.x + voxBox.x;
            voxBox.over =
              e.x > voxStartX &&
              e.x < voxStartX + voxBox.width &&
              e.y > voxBox.y &&
              e.y < voxBox.y + voxBox.height;
            if (voxBox.over) hoveredAnyElement = true;
          }
          const trBox = message.layout.tr;
          if (trBox) {
            trBox.over = overChip(trBox, message.layout, e);
            if (trBox.over) hoveredAnyElement = true;
          }

          // Check timestamp hover
          const timestamp = message.layout.timestamp;
          const startX = message.layout.x + timestamp.x;
          if (
            e.x > startX &&
            e.x < startX + timestamp.width &&
            e.y > timestamp.y &&
            e.y < timestamp.y + timestamp.height
          ) {
            timestamp.over = true;
          } else {
            timestamp.over = false;
          }
          
          // 🎨 Check for hover on painting previews
          if (message.layout.paintingCodes) {
            const previewY = message.layout.y + message.layout.height + 4;
            let previewX = message.layout.x;
            message.layout.hoveredPainting = null;
            message.layout.hoveredPaintingIndex = null;
            
            for (let codeIdx = 0; codeIdx < message.layout.paintingCodes.length; codeIdx++) {
              const code = message.layout.paintingCodes[codeIdx];
              const cached = paintingPreviewCache.get(code);
              const previewSize = 64; // Fixed size for Ken Burns previews
              
              if (cached) {
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewSize &&
                  e.y >= previewY &&
                  e.y < previewY + previewSize
                ) {
                  message.layout.hoveredPainting = code;
                  message.layout.hoveredPaintingIndex = codeIdx;
                  hoveredAnyElement = true;
                  break;
                }
                
                previewX += previewSize + 2; // Move to next preview with 2px gap
              } else {
                previewX += 64; // Reserve space for loading preview
              }
            }
          }
          
          // 📺 Check for hover on YouTube previews
          if (message.layout.youtubeVideoIds) {
            const paintingOffset = message.layout.paintingCodes ? 74 : 0;
            const previewY = message.layout.y + message.layout.height + 4 + paintingOffset;
            let previewX = message.layout.x;
            const { width: previewW, height: previewH } = linkPreviewSize(api.screen);
            
            message.layout.hoveredYoutube = null;
            
            for (let vidIdx = 0; vidIdx < message.layout.youtubeVideoIds.length; vidIdx++) {
              const videoId = message.layout.youtubeVideoIds[vidIdx];
              const cached = youtubePreviewCache.get(videoId);
              if (cached) {
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewW &&
                  e.y >= previewY &&
                  e.y < previewY + previewH
                ) {
                  message.layout.hoveredYoutube = videoId;
                  hoveredAnyElement = true;
                  break;
                }
                previewX += previewW + 4;
              } else {
                previewX += previewW + 4;
              }
            }
          }
          
          // 🔗 Check for hover on OG link previews
          if (message.layout.ogUrls) {
            const paintingOffset = message.layout.paintingCodes ? 74 : 0;
            const youtubeOffset = message.layout.youtubeVideoIds ? linkPreviewSize(api.screen).youtubeBand : 0;
            const previewY = message.layout.y + message.layout.height + 4 + paintingOffset + youtubeOffset;
            let previewX = message.layout.x;
            const { width, height } = linkPreviewSize(api.screen);
            
            message.layout.hoveredOgUrl = null;
            
            for (let urlIdx = 0; urlIdx < message.layout.ogUrls.length; urlIdx++) {
              const url = message.layout.ogUrls[urlIdx];
              const cached = ogPreviewCache.get(url);
              if (cached && (cached.imageData || cached.faviconData) && !cached.failed) {
                const previewW = cached.imageData ? width : 32;
                const previewH = cached.imageData ? height : 32;
                if (
                  e.x >= previewX &&
                  e.x < previewX + previewW &&
                  e.y >= previewY &&
                  e.y < previewY + previewH
                ) {
                  message.layout.hoveredOgUrl = url;
                  hoveredAnyElement = true;
                  break;
                }
                previewX += previewW + 4;
              }
            }
          }
        } else {
          // Clear hover states when not over message
          if (message.layout.hoveredElements) {
            message.layout.hoveredElements.clear();
          }
          if (message.layout.timestamp) {
            message.layout.timestamp.over = false;
          }
          if (message.layout.vox) {
            message.layout.vox.over = false;
          }
          if (message.layout.tr) message.layout.tr.over = false;
        }
      }

      // Change cursor to pointer when hovering over interactive elements
      if (hoveredAnyElement || handleBtn.over || inputBtn.over) {
        send({ type: "cursor", cursor: "pointer" });
      } else {
        send({ type: "cursor", cursor: "default" });
      }
    }

    // 🖥️ Keyboard / Text Input (none when the footer is hidden: TV, closed room)
    if (!inputHidden) inputBtn.act(e, {
      down: () => {
        send({ type: "keyboard:enabled" }); // In case corner was pressed,
        //                                     which can disable the keyboard.
        send({ type: "keyboard:soft-unlock" });
      },
      push: () => {
        send({ type: "keyboard:soft-lock" });
      },
      cancel: () => {
        send({ type: "keyboard:soft-lock" });
      },
      rollout: () => {
        send({ type: "keyboard:soft-lock" });
      },
      rollover: () => {
        if (inputBtn.down) send({ type: "keyboard:soft-unlock" });
      },
    });

    if (!inputHidden) handleBtn.act(e, () => {
      const hand = handle();
      if (!hand) {
        net.login();
        return;
      }
      jump(hand);
    });

    if (
      !inputHidden &&
      !input.canType &&
      e.is("keyboard:down:enter") // ||
      // e.is("keyboard:down:escape") ||
      // e.is("keyboard:down:`")
    ) {
      send({ type: "keyboard:open" });
    }

    if (e.is("keyboard:down:escape")) jump("prompt");

    // Backspace back to `prompt`.
    if (e.is("keyboard:down:backspace")) {
      jump(`prompt~${hud.currentLabel().plainText || piece}`)(() => {
        send({ type: "keyboard:open" });
      });
    }
  }

  // 🔍 @handle autocomplete keyboard handling (when typing)
  if (input.canType && handleAutocomplete?.visible && handleAutocomplete.items.length > 0) {
    if (e.is("keyboard:down:arrowup")) {
      handleAutocomplete.selectedIndex = handleAutocomplete.selectedIndex > 0
        ? handleAutocomplete.selectedIndex - 1
        : handleAutocomplete.items.length - 1;
      return; // Consume event
    }
    if (e.is("keyboard:down:arrowdown")) {
      handleAutocomplete.selectedIndex = (handleAutocomplete.selectedIndex + 1) % handleAutocomplete.items.length;
      return; // Consume event
    }
    if ((e.is("keyboard:down:tab") || e.is("keyboard:down:enter")) && handleAutocomplete.selected) {
      const cursorPos = input.prompt?.textPos?.() ?? input.text.length;
      const newText = handleAutocomplete.getCompletedText(input.text, cursorPos);
      input.text = newText + " "; // Add space after handle
      input.snap();
      send({ type: "keyboard:text:replace", content: { text: input.text } });
      handleAutocomplete.hide();
      return; // Consume event
    }
    if (e.is("keyboard:down:escape")) {
      handleAutocomplete.hide();
      return; // Consume event
    }
  }

  // 🔍 @handle autocomplete pointer/mouse handling
  if (input.canType && handleAutocomplete?.visible && handleAutocomplete.items.length > 0) {
    const result = handleAutocomplete.handlePointer(e);
    if (result.clicked) {
      // Item was clicked - complete with the clicked item
      const cursorPos = input.prompt?.textPos?.() ?? input.text.length;
      const newText = handleAutocomplete.getCompletedText(input.text, cursorPos);
      input.text = newText + " "; // Add space after handle
      input.snap();
      send({ type: "keyboard:text:replace", content: { text: input.text } });
      handleAutocomplete.hide();
      return; // Consume event
    }
    if (result.consumed) {
      return; // Consume event to prevent other interactions
    }
  }

  if (
    input.canType &&
    (e.is("keyboard:down:escape") ||
      (input.text.trim().length === 0 &&
        e.is("keyboard:down:enter") &&
        !e.shift))
  ) {
    console.log("⌨️🔴 [chat.mjs] sending keyboard:close - reason: backtick/escape/empty-enter");
    send({ type: "keyboard:close" });
  }

  if (input.canType && e.is("lift") && !input.shifting && !input.paste.down) {
    // Don't close if the Enter button is currently pressed down (user is activating it)
    // Check btn.down instead of box.contains because box position may not be updated until paint()
    const enterButtonIsDown = input.enter && !input.enter.btn.disabled && input.enter.btn.down;
    
    // 🔧 FIX: Don't close keyboard when touching the preview/message area (above bottom panel)
    // This prevents iOS keyboard from getting into a disconnected state
    const isInBottomPanel = e.y >= api.screen.height - bottomMargin;
    
    console.log("⌨️📍 [chat.mjs lift] e.y:", e.y, "screenH:", api.screen.height, "bottomMargin:", bottomMargin, "isInBottomPanel:", isInBottomPanel, "enterBtnDown:", enterButtonIsDown);
    
    if (!enterButtonIsDown && isInBottomPanel) {
      console.log("⌨️🔴 [chat.mjs] sending keyboard:close - reason: lift in bottom panel");
      send({ type: "keyboard:close" });
    }
  }

  // Trigger re-layout when keyboard opens/closes (changes visible message area)
  if (e.is("keyboard:open") || e.is("keyboard:close")) {
    messagesNeedLayout = true;
    // 🔍 Hide autocomplete when keyboard closes to prevent stale state
    if (e.is("keyboard:close") && handleAutocomplete) {
      handleAutocomplete.hide();
    }
  }

  // Debug: Check the condition for calling input.act
  const shouldCallInputAct = (
    e.is("keyboard:open") ||
    e.is("keyboard:close") ||
    (input.canType && !e.is("keyboard:down:escape")) ||
    // Also handle touch/lift events when input is not active but user interacts with the input button area
    (!inputHidden && !input.canType && (e.is("touch") || e.is("lift")) && inputBtn && inputBtn.btn.box.contains(e))
  );
  
  if (shouldCallInputAct) {
    input.act(api);
  }
}

function sim({ api, num, send, net, store }) {
  // 🌐 Ask about the messages on screen (the ones with a layout).
  translator?.want(chatClient?.messages, (m) => m.layout);

  // 🗣️ Advance the vox karaoke while a message is being spoken. Chat's
  // paint loop is already continuous, so changing state here is enough; an
  // extra needsPaint request only schedules work the normal frame pump is
  // already doing.
  // The karaoke clocks on wall time from play start — the sfx progress API
  // never answers (it fails for the stock `sfx` piece too), and for short
  // clips at speed 1.0 the word timestamps need no correction. The kill
  // callback clears at the exact audio end; the wall clock is the backstop.
  // A linked file has no word table, so it advances `played` instead — the
  // fraction of the url that has been heard. Until its duration arrives there
  // is nothing to measure against and it is left to the kill callback; the
  // wall-clock backstop would otherwise cut it at 1.5s.
  if (vox?.phase === "playing" && vox.linked) {
    // Optional-called: a piece hot-loads against whatever disk worker the
    // browser already cached, which can predate `sound.duration`.
    if (!vox.duration) vox.duration = api.sound.duration?.(vox.key) || 0;
    if (vox.duration > 0) {
      const t = (performance.now() - vox.startedAt) / 1000;
      if (t > vox.duration + 1.5) vox = null;
      else vox.played = Math.min(1, t / vox.duration);
    }
  } else if (vox?.phase === "playing") {
    const t = (performance.now() - vox.startedAt) / 1000;
    if (t > (vox.duration || 0) + 1.5) {
      vox = null;
    } else {
      const index = voxWordAt(vox.words, t);
      if (index !== vox.wordIndex) {
        vox.wordIndex = index;
      }
    }
  }

  // ✏️ Closing the composer without submitting cancels a pending re-edit.
  // `opened` waits out the frames between tapping "edit" and the keyboard
  // actually coming up, so the edit doesn't self-cancel on arrival.
  if (editingMessage) {
    if (input?.canType) editingMessage.opened = true;
    else if (editingMessage.opened) editingMessage = null;
  }

  // 📜 Inertial scroll physics
  if (isFlinging) {
    const max = maxScroll();
    const outOfBounds = scroll < 0 || scroll > max;

    if (outOfBounds) {
      // Bounce back with spring physics
      const target = scroll < 0 ? 0 : max;
      const displacement = scroll - target;
      scrollVelocity -= displacement * BOUNCE_STIFFNESS;
      scrollVelocity *= BOUNCE_DAMPING;
      scroll += scrollVelocity;

      // The spring's momentum must die AT the edge. If this frame carried
      // scroll across the boundary, landing on the far side, the old code
      // handed that velocity to the coast branch below — which cruised the
      // view right past the newest message (it settled ~70px into history,
      // hiding the last message behind the input bar). Land exactly on the
      // edge instead; the visible elastic dip still happens on the way in.
      const crossed = Math.sign(scroll - target) !== Math.sign(displacement);
      if (crossed || (Math.abs(displacement) < 0.5 && Math.abs(scrollVelocity) < SCROLL_MIN_VELOCITY)) {
        scroll = target;
        scrollVelocity = 0;
        isFlinging = false;
      }
    } else {
      // Normal inertial coast
      scrollVelocity *= SCROLL_FRICTION;
      scroll += scrollVelocity;

      // If we've coasted past an edge, keep flinging (spring will catch it)
      if (scroll < 0 || scroll > max) {
        scrollVelocity *= 0.5; // Dampen when hitting edge
      }

      if (Math.abs(scrollVelocity) < SCROLL_MIN_VELOCITY) {
        scrollVelocity = 0;
        isFlinging = false;
      }
    }

    store["chat:scroll"] = scroll;
    messagesNeedLayout = true;
  }

  if (input) {
    // 🔍 Sync autocomplete skipHistory and skipEnter flags with TextInput
    // Only skip Enter when autocomplete is truly visible with selectable items AND keyboard is open
    const autocompleteActive = !!(
      input.canType && 
      handleAutocomplete?.visible && 
      handleAutocomplete.items.length > 0 && 
      handleAutocomplete.selected
    );
    input.skipHistory = autocompleteActive;
    input.skipEnter = autocompleteActive;
    input.sim(api); // 💬 Chat
  }
  ellipsisTicker?.update(api.clock?.time());
  
  // 📻 R8dio player simulation
  if (r8dioEnabled) {
    r8dioAnimPhase += 0.05;
    
    // Request frequency/waveform data when playing
    if (r8dioPlaying && send) {
      const streamId = radioConfig().streamId;
      send({ type: "stream:frequencies", content: { id: streamId } });
      if (r8dioNoAnalyserCount >= 10) {
        send({ type: "stream:waveform", content: { id: streamId } });
      }
    }
    
    // Fetch metadata periodically
    const now = Date.now();
    if (r8dioPlaying && now - r8dioLastMetadataFetch > R8DIO_METADATA_INTERVAL) {
      fetchR8dioMetadata(net);
    }
    
    // Update bars
    const lerp = num?.lerp || ((a, b, t) => a + (b - a) * t);
    for (let i = 0; i < R8DIO_BAR_COUNT; i++) {
      if (!r8dioBars[i]) r8dioBars[i] = { height: 0, targetHeight: 0 };
      
      if (r8dioPlaying && r8dioFrequencyData.length > 0) {
        const dataIndex = Math.floor((i / R8DIO_BAR_COUNT) * r8dioFrequencyData.length);
        r8dioBars[i].targetHeight = (r8dioFrequencyData[dataIndex] || 0) / 255;
        r8dioNoAnalyserCount = 0;
      } else if (r8dioPlaying && r8dioWaveformData.length > 0) {
        const dataIndex = Math.floor((i / R8DIO_BAR_COUNT) * r8dioWaveformData.length);
        const sample = r8dioWaveformData[dataIndex] || 128;
        r8dioBars[i].targetHeight = Math.abs(sample - 128) / 128;
      } else if (r8dioPlaying) {
        // Fake animation while playing without analyser data
        const wave = Math.sin(r8dioAnimPhase + i * 0.3) * 0.3 + 0.4;
        const noise = Math.random() * 0.2;
        r8dioBars[i].targetHeight = wave + noise;
      } else {
        r8dioBars[i].targetHeight = 0;
      }
      
      r8dioBars[i].height = lerp(r8dioBars[i].height, r8dioBars[i].targetHeight, 0.15);
    }
  }
}

// 📻 Handle BIOS messages for radio streaming
function receive({ type, content }) {
  // 📎 Camera-roll clip → !tape upload result. The bios mints the code via
  // track-tape and fires this back; insert !code like the photo path inserts
  // #code. (Handled here, not in act, because bios→piece routing for these
  // custom types lands on the piece's receive function.)
  if (type === "chat:video-tape:posted") {
    attachUploading = false;
    const code = content?.code;
    if (code) {
      insertIntoInput(`!${code}`, sendApi);
      noticeApi?.("ATTACHED");
    } else {
      noticeApi?.("UPLOAD ERROR", ["red", "yellow"]);
    }
    return;
  }
  if (type === "tape:post-error") {
    if (attachUploading) {
      attachUploading = false;
      noticeApi?.("UPLOAD ERROR", ["red", "yellow"]);
    }
    return;
  }

  if (!r8dioEnabled) return;
  const streamId = radioConfig().streamId;
  if (content?.id !== streamId) return;

  if (type === "stream:playing") {
    r8dioPlaying = true;
    r8dioLoading = false;
    r8dioError = null;
    r8dioState = "playing";
  }

  if (type === "stream:paused") {
    r8dioPlaying = false;
    r8dioState = "idle";
  }

  if (type === "stream:stopped") {
    r8dioPlaying = false;
    r8dioLoading = false;
    r8dioState = "idle";
  }

  if (type === "stream:error") {
    r8dioPlaying = false;
    r8dioLoading = false;
    r8dioError = content.error;
    r8dioState = "error";
  }

  // Rich lifecycle telemetry: connecting → loading → buffering → playing
  if (type === "stream:state") {
    r8dioState = content.state;
    if (content.state === "playing") {
      r8dioPlaying = true;
      r8dioLoading = false;
      r8dioError = null;
    } else if (content.state === "error") {
      r8dioError = content.message || "stream error";
      r8dioLoading = false;
    } else if (
      content.state === "connecting" ||
      content.state === "loading" ||
      content.state === "buffering" ||
      content.state === "stalled"
    ) {
      // Keep the loading spinner going for any pre-play state.
      r8dioLoading = true;
      r8dioError = null;
    }
  }

  if (type === "stream:frequencies-data") {
    const data = content.data || [];
    if (data.length > 0 && data.some(v => v > 0)) {
      r8dioFrequencyData = data;
      r8dioNoAnalyserCount = 0;
    } else {
      r8dioNoAnalyserCount++;
      r8dioFrequencyData = [];
    }
  }

  if (type === "stream:waveform-data") {
    r8dioWaveformData = content.data || [];
  }
}

// function leave() {
// chat?.kill();
// }

// Force a full relayout and drop per-message color caches. Pieces that
// restyle chat live (laklok's theme + filter switches) call this — a theme
// swap recolors cached lines and a filter swap changes which messages lay out.
function refresh(system) {
  messagesNeedLayout = true;
  system?.messages?.forEach((m) => {
    delete m._colorLineCache;
    delete m._colorLineHoverKey;
    delete m._cachedLastLineWidth;
  });
}

export { boot, paint, act, sim, receive, refresh };

// 📚 Library
//   (Useful functions used throughout the piece)

// 📻 Fetch current track metadata for the active station
async function fetchR8dioMetadata(net) {
  r8dioLastMetadataFetch = Date.now();
  const cfg = radioConfig();
  try {
    const response = await fetch(cfg.metadataUrl);
    if (response.ok) {
      const data = await response.json();
      const track = cfg.parseTrack?.(data);
      if (track) r8dioTrack = track;
    }
  } catch (err) {
    // Silently fail - metadata is optional
    console.log("📻 Could not fetch radio metadata:", err.message);
  }
}

// 📻 Radio playback control
function toggleR8dioPlayback(send) {
  if (r8dioLoading) return;
  const cfg = radioConfig();

  if (r8dioPlaying) {
    send({ type: "stream:pause", content: { id: cfg.streamId } });
  } else {
    r8dioLoading = true;
    r8dioError = null;
    r8dioState = "connecting";
    send({
      type: "stream:play",
      content: {
        id: cfg.streamId,
        url: cfg.streamUrl,
        volume: r8dioVolume,
        cors: cfg.cors !== false, // default true; false for Icecast/no-CORS
      },
    });
  }
}

// 📻 Parse a chat input string into a radio command, or null if it's not one.
//   `bj`              → switch to KPBJ and play
//   `r8dio`           → switch to r8dio and play
//   `radio`           → toggle the active station
//   `radio off` / `hush` / `mute radio` → pause
function parseRadioCommand(text) {
  const t = (text || "").trim().toLowerCase();
  if (!t) return null;
  if (t === "radio off" || t === "hush" || t === "mute radio" || t === "radio stop") {
    return { action: "stop", toast: "RADIO OFF" };
  }
  if (t === "radio") return { action: "toggle", toast: "RADIO" };
  if (RADIO_STATIONS[t]) {
    return { action: "play", station: t, toast: RADIO_STATIONS[t].label.toUpperCase() };
  }
  return null;
}

// 📻 Apply a parsed radio command.
function applyRadioCommand(cmd, send) {
  if (cmd.action === "stop") {
    if (r8dioPlaying || r8dioLoading) {
      send({ type: "stream:pause", content: { id: radioConfig().streamId } });
    }
    return;
  }
  if (cmd.action === "toggle") {
    toggleR8dioPlayback(send);
    return;
  }
  if (cmd.action === "play" && cmd.station) {
    // Switching stations? Pause the current one first so there's no overlap.
    if (r8dioPlaying && activeRadioStation !== cmd.station) {
      send({ type: "stream:pause", content: { id: radioConfig().streamId } });
      r8dioPlaying = false;
    }
    activeRadioStation = cmd.station;
    if (!r8dioPlaying) toggleR8dioPlayback(send);
  }
}

// 📻 Radio volume control
function setR8dioVolume(vol, send) {
  r8dioVolume = Math.max(0, Math.min(1, vol));
  if (r8dioPlaying && send) {
    send({ type: "stream:volume", content: { id: radioConfig().streamId, volume: r8dioVolume } });
  }
}

// Top scroll limit. Never below 0: with fewer messages than a screenful the
// raw difference goes negative, and clamping to it would shove the feed up
// past the bottom edge. (`|| 0` guards the pre-layout NaN.)
function maxScroll() {
  return Math.max(0, totalScrollHeight - chatHeight + 5 || 0);
}

// A NaN scroll passes every comparison below untouched and makes every
// message's `y` NaN — and graph draws a box with a NaN coordinate at a random
// spot, so the room turns to confetti. Nothing unbounded gets past here.
function finiteScroll() {
  if (!Number.isFinite(scroll)) scroll = 0;
}

function boundScroll() {
  finiteScroll();
  if (scroll < 0) scroll = 0;
  const max = maxScroll();
  if (scroll > max) scroll = max;
}

// Soft bound allows overscroll up to MAX_OVERSCROLL (for bounce feel while dragging)
function boundScrollSoft() {
  finiteScroll();
  if (scroll < -MAX_OVERSCROLL) scroll = -MAX_OVERSCROLL;
  const max = maxScroll();
  if (scroll > max + MAX_OVERSCROLL) scroll = max + MAX_OVERSCROLL;
}

// 🎨 Load painting preview by code
// 🖼️ The wallpaper: the newest confirmed painting in `client.messages`,
// covering the screen and veiled with the room's background at `fade`
// (0–255, default 205). Built once per painting, size and colour, then
// copied in each frame.
let wallpaperCache = null; // { key, bitmap }
function paintWallpaper(api, client, theme, opts, store) {
  const bg = theme.background;
  if (!Array.isArray(bg)) return;
  const fade = Number.isFinite(opts?.fade) ? opts.fade : 205;
  let cached = null;
  for (let i = client.messages.length - 1; i >= 0 && !cached; i--) {
    const codes = client.messages[i].layout?.paintingCodes;
    if (!codes) continue;
    for (let c = codes.length - 1; c >= 0; c--) {
      const code = codes[c];
      if (paintingFailedCache.has(code) || nonPaintingCodeCache.has(code)) continue;
      cached = paintingPreviewCache.get(code);
      if (!cached && !paintingLoadQueue.has(code)) {
        loadPaintingPreview(code, api.get, store).then(() => api.needsPaint?.());
      }
      break; // the newest real one, loaded or loading
    }
    if (!cached && codes.some((code) => !paintingFailedCache.has(code) && !nonPaintingCodeCache.has(code))) return;
  }
  const painting = cached?.painting;
  const pw = painting?.width, ph = painting?.height;
  if (!pw || !ph) return;
  const { width: W, height: H } = api.screen;
  const key = `${cached.code}|${W}x${H}|${bg.join(",")}|${fade}`;
  if (wallpaperCache?.key !== key) {
    const scale = Math.max(W / pw, H / ph);
    const x = Math.floor((W - pw * scale) / 2), y = Math.floor((H - ph * scale) / 2);
    const bitmap = api.painting(W, H, (p) => {
      p.wipe(...bg);
      p.paste(painting, x, y, scale);
      p.ink(bg[0], bg[1], bg[2], fade).box(0, 0, W, H);
    });
    if (!bitmap?.pixels) return;
    wallpaperCache = { key, bitmap };
  }
  api.paste(wallpaperCache.bitmap, 0, 0, 1, true);
}

async function loadPaintingPreview(code, get, store) {
  // Check cache first
  if (paintingPreviewCache.has(code)) {
    return paintingPreviewCache.get(code);
  }

  // 🛑 Give up on codes that already failed — otherwise the paint loop retries
  // every frame and floods the network/console.
  if (paintingFailedCache.has(code)) {
    return null;
  }
  if (nonPaintingCodeCache.has(code)) {
    return null;
  }

  // Check if already loading
  if (paintingLoadQueue.has(code)) {
    return null; // Still loading
  }

  // Mark a failure (after a few transient retries) so we stop hammering.
  const markFailed = () => {
    paintingLoadQueue.delete(code);
    paintingLoadProgress.delete(code);
    const attempts = (paintingAttemptCounts.get(code) || 0) + 1;
    paintingAttemptCounts.set(code, attempts);
    if (attempts >= PAINTING_LOAD_MAX_ATTEMPTS) {
      paintingFailedCache.add(code);
      console.warn(`🚫 Painting #${code.replace(/^#/, "")} unavailable — giving up after ${attempts} tr${attempts === 1 ? "y" : "ies"}.`);
    }
  };

  paintingLoadQueue.add(code);
  paintingLoadProgress.set(code, 0); // Start at 0%
  
  try {
    // Resolve metadata (same approach as painting.mjs)
    const normalized = code.replace(/^#/, '');
    const cached = store[`painting-code:${normalized}`];
    
    paintingLoadProgress.set(code, 0.2); // 20% - starting metadata fetch
    
    let metadata;
    if (cached?.slug && cached?.handle) {
      metadata = cached;
      paintingLoadProgress.set(code, 0.4); // 40% - metadata from cache
    } else {
      const response = await fetch(`/api/painting-code?code=${normalized}`);
      if (!response.ok) {
        if (response.status === 404) {
          paintingLoadQueue.delete(code);
          paintingLoadProgress.delete(code);
          nonPaintingCodeCache.add(code);
          return null;
        }
        markFailed();
        return null;
      }
      metadata = await response.json();
      paintingLoadProgress.set(code, 0.4); // 40% - metadata fetched
      
      // Cache the metadata
      if (metadata?.slug && metadata?.handle) {
        store[`painting-code:${normalized}`] = metadata;
      }
    }
    
    if (!metadata?.slug || !metadata?.handle) {
      markFailed();
      return null;
    }
    
    paintingLoadProgress.set(code, 0.6); // 60% - starting image load

    // Load the painting BY ITS SHORT CODE, not the stored slug. The slug from
    // painting-code is the full storage key (e.g. "auth0|…/painting/<ts>"),
    // which get.painting would turn into /media/paintings/<full-slug>.png — a
    // path the /media route can't resolve (it reads one segment as the code) →
    // 404. The code endpoint /media/paintings/<code>.png resolves correctly
    // (get-painting handles the fully-qualified slug server-side).
    const got = await get.painting(normalized).by(metadata.handle);
    const painting = got.img;
    
    paintingLoadProgress.set(code, 0.9); // 90% - image loaded
    
    // Cache it
    const result = { painting, metadata, code: normalized };
    paintingPreviewCache.set(code, result);
    paintingLoadQueue.delete(code);
    paintingLoadProgress.delete(code);
    
    return result;
  } catch (err) {
    markFailed(); // logs once on final give-up
    return null;
  }
}

// � Load Open Graph preview for a URL
async function loadOgPreview(url, preload) {
  // Check cache first
  if (ogPreviewCache.has(url)) {
    return ogPreviewCache.get(url);
  }
  if (globalOgPreviewCache && globalOgPreviewCache.has(url)) {
    const cached = globalOgPreviewCache.get(url);
    ogPreviewCache.set(url, cached);
    return cached;
  }
  
  // Check if already loading
  if (ogLoadQueue.has(url)) {
    return null; // Still loading
  }
  
  ogLoadQueue.add(url);
  
  try {
    // Fetch OG metadata from our serverless function
    // In local dev, Netlify Dev can't make outbound HTTP from functions,
    // so use the production endpoint instead
    const isLocal = typeof window !== "undefined" &&
      (window.location.hostname === "localhost" || window.location.hostname === "127.0.0.1");
    const apiBase = isLocal ? "https://aesthetic.computer" : "";
    const apiUrl = `${apiBase}/api/og-preview?url=${encodeURIComponent(url)}`;
    const response = await fetch(apiUrl);

    if (!response.ok) {
      throw new Error(`Failed to fetch OG data: ${response.status}`);
    }

    const data = await response.json();

    // Route third-party image URLs through our CORS-friendly proxy so
    // toBitmap's canvas read doesn't get tainted by missing CORS headers.
    // preload() guesses the type from the URL's last dot, which misses
    // extensionless images (archive.org, WeTransfer) and .ico favicons, so
    // name it: the bitmap loader decodes whatever the browser can.
    const proxied = (u) => ({ path: `${apiBase}/api/og-image?url=${encodeURIComponent(u)}`, extension: "png" });

    // If there's an og:image, load it
    let imageData = null;
    let faviconData = null;

    if (data.image) {
      try {
        const loaded = await preload(proxied(data.image));
        imageData = loaded?.img || loaded;
      } catch (imgErr) {
        console.warn(`Failed to load OG image for ${url}:`, imgErr);
      }
    }

    // If no OG image or it failed, try to load favicon as fallback
    if (!imageData && data.favicon) {
      try {
        const loaded = await preload(proxied(data.favicon));
        faviconData = loaded?.img || loaded;
      } catch (favErr) {
        console.warn(`Failed to load favicon for ${url}:`, favErr);
      }
    }

    // If still no image, try common favicon paths
    if (!imageData && !faviconData && !data.unavailable) {
      try {
        const urlObj = new URL(url);
        const defaultFavicon = `${urlObj.origin}/favicon.ico`;
        const loaded = await preload(proxied(defaultFavicon));
        faviconData = loaded?.img || loaded;
      } catch (defaultFavErr) {
        // Ignore - no favicon available
      }
    }
    
    const result = {
      url,
      title: data.title,
      description: data.description,
      image: data.image,
      imageData,
      faviconData, // Fallback favicon
      siteName: data.siteName,
      favicon: data.favicon,
    };
    
    ogPreviewCache.set(url, result);
    if (globalOgPreviewCache) {
      globalOgPreviewCache.set(url, result);
    }
    ogLoadQueue.delete(url);
    return result;
  } catch (err) {
    console.warn(`Failed to load OG preview for ${url}:`, err);
    
    // Try to load just the favicon as a fallback
    let faviconData = null;
    try {
      const isLocal = typeof window !== "undefined" &&
        (window.location.hostname === "localhost" || window.location.hostname === "127.0.0.1");
      const apiBase = isLocal ? "https://aesthetic.computer" : "";
      const urlObj = new URL(url);
      const defaultFavicon = `${urlObj.origin}/favicon.ico`;
      const loaded = await preload({ path: `${apiBase}/api/og-image?url=${encodeURIComponent(defaultFavicon)}`, extension: "png" });
      faviconData = loaded?.img || loaded;
    } catch (favErr) {
      // No favicon either
    }
    
    // Cache result with favicon fallback
    const result = { 
      url, 
      title: null, 
      image: null, 
      imageData: null, 
      faviconData, // May have favicon even if OG failed
      failed: !faviconData // Only mark as fully failed if no favicon either
    };
    ogPreviewCache.set(url, result);
    ogLoadQueue.delete(url);
    return result;
  }
}

// �📺 Load YouTube thumbnail by video ID
async function loadYoutubePreview(videoId, preload) {
  // Check cache first
  if (youtubePreviewCache.has(videoId)) {
    return youtubePreviewCache.get(videoId);
  }
  if (globalYoutubeThumbCache && globalYoutubeThumbCache.has(videoId)) {
    const cached = globalYoutubeThumbCache.get(videoId);
    youtubePreviewCache.set(videoId, cached);
    return cached;
  }
  
  // Check if already loading
  if (youtubeLoadQueue.has(videoId)) {
    return null; // Still loading
  }
  
  youtubeLoadQueue.add(videoId);
  
  try {
    // YouTube thumbnails are publicly available without API key
    // mqdefault is 320x180 (16:9 aspect ratio)
    const thumbnailUrl = `https://i.ytimg.com/vi/${videoId}/mqdefault.jpg`;
    
    // Load the thumbnail image using net.preload
    const loaded = await preload(thumbnailUrl);
    const thumbnail = loaded?.img || loaded;
    
    if (thumbnail) {
      const result = { thumbnail, videoId };
      youtubePreviewCache.set(videoId, result);
      if (globalYoutubeThumbCache) {
        globalYoutubeThumbCache.set(videoId, result);
      }
      youtubeLoadQueue.delete(videoId);
      return result;
    }
    
    youtubeLoadQueue.delete(videoId);
    return null;
  } catch (err) {
    console.warn(`Failed to load YouTube thumbnail ${videoId}:`, err);
    youtubeLoadQueue.delete(videoId);
    return null;
  }
}

// 📺 YouTube links jump out to youtube.com on every platform now.
// Previously this opened an embedded iframe modal; that path is disabled.
function openYoutubeModal(videoId) {
  jumpApi?.(`out:https://www.youtube.com/watch?v=${videoId}`);
  return;
  // eslint-disable-next-line no-unreachable
  if (!domApi) return;

  // Already open — the existing overlay owns itself, so do nothing.
  if (youtubeModalOpen) return;

  youtubeModalOpen = true;
  youtubeModalVideoId = videoId;

  domApi.html`
    <div id="youtube-modal-overlay">
      <style>
        #youtube-modal-overlay {
          position: fixed;
          top: 0;
          left: 0;
          right: 0;
          bottom: 0;
          background: rgba(0, 0, 0, 0.75);
          z-index: 9999;
          display: flex;
          align-items: center;
          justify-content: center;
          flex-direction: column;
          animation: ytFadeIn 0.2s ease-out;
          cursor: pointer;
          -webkit-tap-highlight-color: transparent;
          touch-action: none;
        }
        @keyframes ytFadeIn {
          from { opacity: 0; }
          to { opacity: 1; }
        }
        #youtube-modal-content {
          width: min(90vw, 720px);
          max-width: calc(100vw - 32px);
          aspect-ratio: 16/9;
          background: #000;
          border-radius: 8px;
          overflow: hidden;
          box-shadow: 0 8px 32px rgba(0, 0, 0, 0.5);
          cursor: default;
          position: relative;
        }
        #youtube-modal-content iframe {
          width: 100%;
          height: 100%;
          border: none;
          pointer-events: auto;
        }
        #youtube-modal-close {
          position: absolute;
          top: -40px;
          right: 0;
          width: 36px;
          height: 36px;
          background: rgba(255, 255, 255, 0.9);
          border: none;
          border-radius: 50%;
          cursor: pointer;
          font-size: 24px;
          line-height: 36px;
          text-align: center;
          color: #333;
          z-index: 10000;
          transition: background 0.15s, transform 0.15s;
        }
        #youtube-modal-close:hover {
          background: #fff;
          transform: scale(1.1);
        }
        #youtube-modal-close:active {
          transform: scale(0.95);
        }
        #youtube-modal-tap-hint {
          color: rgba(255, 255, 255, 0.6);
          font-size: 14px;
          margin-top: 16px;
          font-family: system-ui, sans-serif;
        }
      </style>
      <div id="youtube-modal-content">
        <button id="youtube-modal-close" type="button" aria-label="Close YouTube video">&times;</button>
        <iframe
          src="https://www.youtube.com/embed/${videoId}?autoplay=1&rel=0"
          allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture"
          allowfullscreen>
        </iframe>
      </div>
      <div id="youtube-modal-tap-hint">tap outside to close</div>
      <script>
        (function () {
          var overlay = document.getElementById("youtube-modal-overlay");
          if (!overlay) return;
          var closeButton = document.getElementById("youtube-modal-close");
          var tapHint = document.getElementById("youtube-modal-tap-hint");
          var closed = false;

          function close() {
            if (closed) return;
            closed = true;
            overlay.removeEventListener("pointerup", onOverlayUp);
            closeButton && closeButton.removeEventListener("pointerup", onButtonUp);
            window.removeEventListener("keydown", onKey, true);
            overlay.remove();
            // Report closure back to the chat piece (in the disk worker).
            try { window.acDISK_SEND && window.acDISK_SEND({ type: "youtube:modal:closed" }); } catch (e) {}
          }

          function onOverlayUp(event) {
            // Only the dark backdrop and the hint text close on tap; taps on
            // the video frame fall through to the iframe.
            if (event.target !== overlay && event.target !== tapHint) return;
            event.preventDefault();
            event.stopPropagation();
            close();
          }

          function onButtonUp(event) {
            event.preventDefault();
            event.stopPropagation();
            close();
          }

          function onKey(event) {
            if (event.key === "Escape" || event.key === "Esc") {
              event.preventDefault();
              event.stopPropagation();
              close();
            }
          }

          overlay.addEventListener("pointerup", onOverlayUp);
          closeButton && closeButton.addEventListener("pointerup", onButtonUp);
          window.addEventListener("keydown", onKey, true);

          // Tear the modal down if the piece is left while it is open.
          window.acCONTENT_EVENTS = window.acCONTENT_EVENTS || [];
          window.acCONTENT_EVENTS.push(close);
        })();
      </script>
    </div>
  `;
}

// 🔗 `https://aesthetic.computer/sack~9ty` → `'sack 9ty'*`. Returns the text to
// show and, for each link, where it sits in that text, the address it came
// from and the piece to jump to. Addresses with a query, a file, an API path
// or a quote in them are left as they are.
const PIECE_LINK = /https?:\/\/(?:www\.)?(?:aesthetic\.computer|prompt\.ac)\/([^\s]+)/g;
function shortenPieceLinks(text) {
  const links = [];
  if (typeof text !== "string" || !text.includes("://")) return { text, links };
  let out = "", last = 0, match;
  PIECE_LINK.lastIndex = 0;
  while ((match = PIECE_LINK.exec(text)) !== null) {
    let path = match[1], tail = "";
    const trail = path.match(/[.,!?;:)\]]+$/);
    if (trail) { tail = trail[0]; path = path.slice(0, -tail.length); }
    const before = text[match.index - 1];
    if (!path || /[?#'.%]|^api\/|^media\/|^assets\//.test(path) || (before !== undefined && !/[\s(\[{]/.test(before))) continue;
    const word = path.replaceAll("~", " ");
    out += text.slice(last, match.index);
    links.push({ start: out.length, end: out.length + word.length + 2, url: match[0].slice(0, match[0].length - tail.length), jumpTo: path });
    out += "'" + word + "'*" + tail;
    last = match.index + match[0].length;
  }
  return { text: out + text.slice(last), links };
}

function computeMessagesHeight({ text, screen, typeface }, chat, defaultTypefaceName, defaultRowHeight) {
  let height = 0;
  
  // System default row height (for fonts with rowHeight: null) - always use typeface.blockHeight
  const systemDefaultRowHeight = typeface.blockHeight + 1;
  
  const wrapNow = performance.now();
  // Iterate through the messages array.
  for (let i = 0; i < chat.messages.length; i += 1) {
    const message = chat.messages[i];
    
    // 🔤 Use per-message font (as sender chose) - fallback to font_1 for old messages
    const msgFontId = message.font || "font_1";
    const msgFontConfig = CHAT_FONTS[msgFontId] || CHAT_FONTS["font_1"];
    // null in config means "use system default" - NOT the user's current selection!
    const msgTypefaceName = msgFontConfig.typeface; // null = system default typeface
    const fontRowHeight = msgFontConfig.rowHeight ?? systemDefaultRowHeight;
    const words = translator ? translator.text(message) : message.text; // 🌐 or its translation
    message._emojiText = showEmoji && hasEmoji(words)
      ? emojiMetrics(text, msgTypefaceName, fontRowHeight) : null;
    const msgRowHeight = message._emojiText?.rowHeight ?? fontRowHeight;
    
    // Store computed font info on the message for use in paint
    message.computedTypefaceName = msgTypefaceName;
    message.computedRowHeight = msgRowHeight;
    message.computedFontId = msgFontId;
    
    // Add count multiplier if message was repeated
    const countSuffix = message.count > 1 ? ` x${message.count}` : "";

    // 📺 Televised guests carry a clickable " yt" chip that opens the
    // broadcast's popout live chat (message.link, sent by the bridge).
    const ytSuffix = message.via === "youtube" ? "  yt" : "";

    // Use plain handle for layout (colors applied during rendering)
    // 🔗 A link to a piece here reads as the word you would type: 'sack 9ty'*
    // (the * says it was shortened), and a tap goes there inside AC.
    const short = shortenPieceLinks(words);
    const fullMessage = message.from + " " + short.text + countSuffix + ytSuffix;
    const bounds = screen.width - leftMargin - (chat.commentCounts ? 28 : 0);
    const pos = { x: leftMargin, y: 0 };
    // Wrapping and parsing depend on the words, the width and the font, not
    // on the scroll: a message is wrapped once, not on every scroll event.
    const wrapKey = fullMessage + "\u0001" + bounds + "\u0001" + msgTypefaceName + "\u0001" + msgRowHeight +
      (message._emojiText ? "\u0001e" : "") + "\u0001" + (message.link || "") +
      // A glyph that loads late changes a width: each message is wrapped
      // again every few seconds, at its own moment.
      "\u0001" + Math.floor((wrapNow + i * 53) / 4000);
    if (message._wrapKey !== wrapKey) {
      message._wrapKey = wrapKey;
      message.tb = message._emojiText
        ? message._emojiText.box(fullMessage, pos, bounds)
        : text.box(fullMessage, pos, bounds, 1, true, msgTypefaceName);
      message.fullMessage = fullMessage;
      // Cache parsed elements on the message object (reused in paint + layout + act)
      // AI assistant messages are markdown, not AC chat syntax — skip painting/handle parsing
      message._parsedElements = message.from === "aa" ? [] : parseMessageElements(fullMessage);
      const base = message.from.length + 1;
      for (const link of short.links) {
        for (const el of message._parsedElements) {
          if ((el.type === "prompt" || el.type === "prompt-content") &&
            el.start >= base + link.start && el.end <= base + link.end) el.jumpTo = link.jumpTo;
        }
        // Sack links open the file list directly. Their generic piece thumbnail
        // adds an empty-looking row below the inline link.
        if (/^sack~[a-z0-9]+$/i.test(link.jumpTo)) continue;
        // Other piece links keep their preview.
        message._parsedElements.push({ type: "url", text: link.url, start: base + link.end, end: base + link.end, sensitive: false });
      }
      if (ytSuffix) {
        message._parsedElements.push({
          type: "ytlink",
          start: fullMessage.length - 2,
          end: fullMessage.length,
          text: message.link || "https://www.youtube.com/@aesthetic.computer/streams",
        });
      }
    }
    const tb = message.tb;
    // Add height for all lines in the message
    // Each line is msgRowHeight tall (per-message font height)
    // Plus add lineGap between lines within the message and after the message
    height += tb.lines.length * msgRowHeight + lineGap;

    // 🎨 Add space for painting previews (if any)
    const paintingElements = message._parsedElements.filter(el => el.type === "painting");
    if (paintingElements.length > 0) {
      // 4px gap above + 64px image + 4px padding + 2px gap below = 74px
      const previewHeight = 74;
      height += previewHeight;
    }

    const { youtubeBand } = linkPreviewSize(screen);
    const youtubeElements = message._parsedElements.filter(el => el.type === "youtube");
    if (youtubeElements.length > 0) height += youtubeBand;

    const urls = message._parsedElements
      .filter(el => el.type === "url" && !el.sensitive)
      .map(el => el.text);
    height += ogPreviewBand(urls, screen);

    // 🧬 Add space for live KidLisp previews
    if (kidlispPreviewCodes(message._parsedElements).length > 0) height += KIDLISP_PREVIEW_BAND;
  }
  return height;
}

// Build a display graph for the messages.
// (From the bottom to the top.)
function computeMessagesLayout({ screen, text, typeface }, chat, defaultTypefaceName, defaultRowHeight, bottomMargin) {
  // System default row height for fallback
  const systemDefaultRowHeight = typeface.blockHeight + 1;
  
  // Start from bottom, but use the first message's row height for initial positioning
  const lastMsg = chat.messages[chat.messages.length - 1];
  const lastMsgRowHeight = lastMsg ? (lastMsg.computedRowHeight ?? systemDefaultRowHeight) : systemDefaultRowHeight;
  finiteScroll(); // Every `y` below starts from `scroll`.
  let y = screen.height - lastMsgRowHeight - bottomMargin + scroll;

  // Delete all layouts and invalidate color line caches.
  for (let i = chat.messages.length - 1; i >= 0; i--) {
    const msg = chat.messages[i];
    msg.lastLayout = msg.layout;
    delete msg.layout;
    delete msg._colorLineCache;
    delete msg._colorLineHoverKey;
  }

  for (let i = chat.messages.length - 1; i >= 0; i--) {
    const msg = chat.messages[i];

    // 🎨 Ask once for every author's colors (cached, "none" included) so a
    // scroll never surfaces a handle that hasn't been asked about yet.
    if (msg.from && msg.from !== "log" && !handleColorsCache.has(msg.from.replace(/^@/, ""))) {
      fetchHandleColors(msg.from).catch(() => {});
    }

    // 🔤 Use per-message font settings (computed in computeMessagesHeight)
    // null typeface means "system default", not user's current selection
    const msgTypefaceName = msg.computedTypefaceName; // null = system default
    const msgRowHeight = msg.computedRowHeight || systemDefaultRowHeight;
    const msgFontId = msg.computedFontId || "font_1";
    const msgTimestampGap = getFontTimestampGap(msgFontId);
    
    // Use cached parsed elements from computeMessagesHeight
    const parsedElements = msg._parsedElements || parseMessageElements(msg.fullMessage);
    const paintingElements = parsedElements.filter(el => el.type === "painting");
    const paintingCodes = paintingElements.map(el => el.text.replace(/^#/, ''));
    
    // 📺 YouTube video IDs
    const youtubeElements = parsedElements.filter(el => el.type === "youtube");
    const youtubeVideoIds = youtubeElements.map(el => el.videoId);
    
    // 🔗 OG preview URLs (non-YouTube, non-sensitive URLs)
    const urlElements = parsedElements.filter(el => el.type === "url" && !el.sensitive);
    const ogUrls = urlElements.map(el => el.text);
    // 🎨 Move up for painting previews FIRST (before positioning this message)
    if (paintingCodes.length > 0) {
      // 4px gap above + 64px image + 4px padding + 2px gap below = 74px
      const previewHeight = 74;
      y -= previewHeight;
    }
    
    const { youtubeBand } = linkPreviewSize(screen);
    const youtubeSpace = youtubeVideoIds.length > 0 ? youtubeBand : 0;
    const ogSpace = ogPreviewBand(ogUrls, screen);
    y -= youtubeSpace + ogSpace;

    // 🧬 Move up for live KidLisp previews — the last band, under the others
    const kidlispCodes = kidlispPreviewCodes(parsedElements);
    if (kidlispCodes.length > 0) y -= KIDLISP_PREVIEW_BAND;
    const kidlispOffset = (paintingCodes.length > 0 ? 74 : 0) + youtubeSpace + ogSpace;

    y -= msgRowHeight * (msg.tb.lines.length - 1) + lineGap;
    if (y > screen.height - bottomMargin) {
      y -= msgRowHeight;
      continue;
    }
    
    // Create a modern color-coded message using \color\ syntax like KidLisp
    let colorCodedMessage = msg.fullMessage;
    let msgColor = "white";
    let inBox = msg.lastLayout?.inBox || false;

    // Sort elements by start position (reverse order for safe replacement)
    parsedElements.sort((a, b) => b.start - a.start);
    
    // Replace each element with color-coded version
    for (const element of parsedElements) {
      const elementText = msg.fullMessage.substring(element.start, element.end);
      let colorCodedText = "";
      
      if (element.type === "log") {
        // System log messages get cyan color with a distinctive look
        colorCodedText = `\\cyan\\${elementText}\\white\\`;
      } else if (element.type === "handle") {
        colorCodedText = `\\pink\\${elementText}\\white\\`;
      } else if (element.type === "email") {
        colorCodedText = `\\cyan\\${elementText}\\white\\`;
      } else if (element.type === "url") {
        colorCodedText = `\\cyan\\${elementText}\\white\\`;
      } else if (element.type === "prompt") {
        colorCodedText = `\\yellow\\${elementText}\\white\\`;
      }
      
      // Replace the original text with the color-coded version
      colorCodedMessage = 
        colorCodedMessage.substring(0, element.start) + 
        colorCodedText + 
        colorCodedMessage.substring(element.end);
    }

    // Create layout using the color-coded message with per-message font
    const lastLineWidth = (msg._emojiText || text).width(msg.tb.lines[msg.tb.lines.length - 1], msgTypefaceName);
    const timestamp = {
      x: lastLineWidth + msgTimestampGap,
      y: y + (msg.tb.lines.length - 1) * msgRowHeight,
      height: 8, // MatrixChunky8 height
      width: text.width(timeAgo(msg.when), "MatrixChunky8"),
    };
    // 🗣️ The vox chip rides just past the timestamp; paint refines `x`/`y`
    // from the widths it actually renders (hearts shift the whole tail).
    const linked = voxLink(msg);
    const voxChip = (linked || voxable(msg))
      ? {
          x: timestamp.x + timestamp.width + VOX_CHIP_GAP,
          y: timestamp.y,
          width: VOX_ICON_W + VOX_HIT_PAD * 2,
          height: 8, // The full MatrixChunky8 row, not just the 7px glyph.
          over: msg.lastLayout?.vox?.over || false,
          linked: !!linked, // Paint reads this; a tap re-reads the message.
        }
      : undefined;
    // 🌐 The translate chip rides last; paint places it, like the vox chip.
    const tr = translator?.chip(msg);
    const trChip = tr
      ? {
          x: 0,
          y: timestamp.y,
          width: text.width(tr.label, "MatrixChunky8") + TR_PAD * 2,
          height: 8,
          label: tr.label,
          translated: tr.translated,
          over: msg.lastLayout?.tr?.over || false,
        }
      : undefined;
    let timestampColor = [100 / 1.3, 100 / 1.3, 145 / 1.3];
    
    // Calculate box dimensions based on per-message rowHeight
    const boxHeight = msg.tb.lines.length * msgRowHeight;
    
    // paintingElements and paintingCodes already extracted at the top of the loop
    
    msg.layout = {
      x: leftMargin,
      y,
      width: msg.tb.box.width,
      height: boxHeight, // Use our calculated height instead of tb.box.height
      timestamp,
      vox: voxChip,
      tr: trChip,
      timestampColor,
      msgColor,
      inBox,
      handles: [], // No longer needed with color codes
      prompts: [], // No longer needed with color codes  
      urls: [], // No longer needed with color codes
      paintableMessage: colorCodedMessage,
      paintingCodes: paintingCodes.length > 0 ? paintingCodes : undefined, // Store painting codes
      paintingPreviews: paintingCodes.length > 0 ? [] : undefined, // Will store loaded previews
      youtubeVideoIds: youtubeVideoIds.length > 0 ? youtubeVideoIds : undefined, // 📺 Store YouTube video IDs
      ogBand: ogSpace,
      ogUrls: ogUrls.length > 0 ? ogUrls : undefined, // 🔗 Store OG preview URLs
      kidlispCodes: kidlispCodes.length > 0 ? kidlispCodes : undefined, // 🧬 Live KidLisp previews
      kidlispOffset, // where their band starts, under the other previews
    };

    delete msg.lastLayout;

    // Move up for the next message using THE NEXT MESSAGE'S row height (not current)
    // This ensures proper spacing when fonts have different heights
    const nextMsg = chat.messages[i - 1];
    const nextMsgRowHeight = nextMsg ? (nextMsg.computedRowHeight ?? defaultRowHeight) : defaultRowHeight;
    y -= nextMsgRowHeight; // Use next message's height for stepping
    
    // Check against next message's row height for break condition
    if (y < topMargin - nextMsgRowHeight) {
      break; // Break if y is below top line.
    }
  }
}

function computeScrollbarHeight(api, bottomMargin) {
  return api.screen.height - bottomMargin - topMargin + 2;
}

function timeAgo(timestamp) {
  const now = new Date();
  const past = new Date(timestamp);
  const seconds = floor((now - past) / 1000);

  if (seconds < 60) return "now";
  const units = [
    { abbr: "y", seconds: 31536000 },
    { abbr: "mo", seconds: 2592000 },
    { abbr: "w", seconds: 604800 },
    { abbr: "d", seconds: 86400 },
    { abbr: "h", seconds: 3600 },
    { abbr: "m", seconds: 60 },
  ];

  for (const unit of units) {
    const count = floor(seconds / unit.seconds);
    if (count >= 1) return `${count}${unit.abbr}`;
  }
  return "now";
}

// Build a mapping of word positions in the text.box output to their positions in the original message
function buildWordPositionMap(originalMessage, textBoxLines) {
  const wordMap = new Map();
  
  // Reconstruct the full text as it appears in the text box
  let reconstructedText = "";
  const wordPositions = [];
  
  for (let rowIndex = 0; rowIndex < textBoxLines.length; rowIndex++) {
    for (let wordIndex = 0; wordIndex < textBoxLines[rowIndex].length; wordIndex++) {
      const word = textBoxLines[rowIndex][wordIndex];
      const startPos = reconstructedText.length;
      
      wordPositions.push({
        word,
        rowIndex,
        wordIndex,
        key: `${rowIndex}-${wordIndex}`,
        reconstructedStart: startPos,
        reconstructedEnd: startPos + word.length
      });
      
      reconstructedText += word;
      
      // Add space between words (except for the last word in a row)
      if (wordIndex < textBoxLines[rowIndex].length - 1) {
        reconstructedText += " ";
      }
    }
    
    // Add space between rows (except for the last row)
    if (rowIndex < textBoxLines.length - 1) {
      reconstructedText += " ";
    }
  }
    // Debug logging (can be removed once mapping is confirmed stable)
  // console.log("🔨 Building word position map:");
  // console.log("  Original message:", originalMessage);
  // console.log("  Reconstructed text:", reconstructedText);
  // console.log("  Word positions:", wordPositions);
  
  // Now find the mapping between reconstructed text and original message
  // Handle cases where text wrapping might have changed the structure
  let originalIndex = 0;
  let reconstructedIndex = 0;
  
  for (const wordPos of wordPositions) {
    // Find where this reconstructed word appears in the original message
    let found = false;
    
    // Look for the word starting from our current position in the original
    for (let searchStart = originalIndex; searchStart <= originalMessage.length - wordPos.word.length; searchStart++) {
      const candidate = originalMessage.substr(searchStart, wordPos.word.length);
      
      if (candidate === wordPos.word) {
        // Found a match!
        wordMap.set(wordPos.key, {
          startIndex: searchStart,
          endIndex: searchStart + wordPos.word.length
        });
        
        // Debug mapping (can be removed once confirmed stable)
        // console.log(`  Mapped "${wordPos.word}" (${wordPos.key}) to ${searchStart}-${searchStart + wordPos.word.length}`);
        
        // Update our position in the original message
        originalIndex = searchStart + wordPos.word.length;
        found = true;
        break;
      }
    }
      // Debug warning (can be removed once confirmed stable)
    // if (!found) {
    //   console.log(`  Warning: Could not map word "${wordPos.word}" (${wordPos.key})`);
    // }
  }
    // Debug final result (can be removed once confirmed stable)
  // console.log("  Final word map:", Array.from(wordMap.entries()));
  return wordMap;
}

// Use shared parsing function from chat-highlighting.mjs
function parseMessageElements(message) {
  return parseMessageElementsShared(message).filter((element) => {
    if (element.type !== "painting") return true;
    const code = element.text.replace(/^#/, "");
    return !nonPaintingCodeCache.has(code);
  });
}

// Calculate the rendered position of an interactive element in the text layout
function calculateElementPosition(element, fullMessage, textLines, text, currentRowHeight, typefaceName, charMap) {
  // Find which line(s) and character positions this element spans
  let charCount = 0;
  const linePositions = []; // Track all lines this element spans
  
  for (let lineIndex = 0; lineIndex < textLines.length; lineIndex++) {
    const lineText = textLines[lineIndex];
    const lineStart = charMap?.[lineIndex]?.[0] ?? charCount;
    const lineEnd = lineStart + lineText.length;
    
    // Check if element overlaps with this line
    if (element.start < lineEnd && element.end > lineStart) {
      const startInLine = Math.max(0, element.start - lineStart);
      const endInLine = Math.min(element.end - lineStart, lineText.length);
      
      // Calculate pixel position for this line segment
      const startX = text.width(lineText.substring(0, startInLine), typefaceName);
      const elementTextInLine = lineText.substring(startInLine, endInLine);
      const width = text.width(elementTextInLine, typefaceName);
      
      linePositions.push({
        x: startX,
        y: lineIndex * currentRowHeight,
        width: width,
        height: currentRowHeight,
        lineIndex: lineIndex
      });
    }
    
    // Don't add +1 for space - text.box wraps without adding spaces
    charCount += lineText.length;
  }
  
  // Return array of line positions for multi-line elements, or single position
  return linePositions.length > 0 ? linePositions : null;
}

// Check if a click position is inside an element's bounds (handles multi-line elements)
function isClickInsideElement(clickX, clickY, elementPositions, text, typefaceName) {
  if (!elementPositions) return false;
  
  // Handle array of positions for multi-line elements
  const positions = Array.isArray(elementPositions) ? elementPositions : [elementPositions];
  
  // Get average character width for tolerance
  const charWidth = text ? text.width("M", typefaceName) : 8;
  
  return positions.some(pos => 
    clickX >= pos.x &&
    clickX <= pos.x + pos.width + charWidth && // Add one character width tolerance
    clickY >= pos.y &&
    clickY < pos.y + pos.height
  );
}

// Generate a color-coded message with dynamic hover states
function generateDynamicColorMessage(message, theme) {
  let colorCodedMessage = message.fullMessage;
  const parsedElements = message._parsedElements || parseMessageElements(message.fullMessage);
  const hoveredElements = message.layout.hoveredElements || new Set();
  
  // Sort elements by start position (reverse order for safe replacement)
  parsedElements.sort((a, b) => b.start - a.start);
  
  // Helper to get color string for ink() calls
  const getColorString = (color) => {
    if (Array.isArray(color)) {
      return color.map(c => c.toString()).join(',');
    }
    return color;
  };
  
  // Replace each element with color-coded version
  for (const element of parsedElements) {
    const elementText = message.fullMessage.substring(element.start, element.end);
    let colorCodedText = "";
    
    // Check if this element is being hovered
    const isHovered = Array.from(hoveredElements).some(hoveredEl => 
      hoveredEl.start === element.start && 
      hoveredEl.end === element.end && 
      hoveredEl.type === element.type
    );
    
    if (element.type === "log") {
      const color = isHovered ? theme.logHover : theme.log;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "handle") {
      const color = isHovered ? theme.handleHover : theme.handle;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "ytlink") {
      const color = isHovered ? [255, 130, 130] : [255, 70, 70]; // YouTube red chip
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "email") {
      const color = isHovered ? theme.emailHover : theme.email;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "url") {
      const color = isHovered ? theme.urlHover : theme.url;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "prompt") {
      const color = isHovered ? theme.promptHover : theme.prompt;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "painting") {
      const color = isHovered ? theme.paintingHover : theme.painting;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    } else if (element.type === "r8dio") {
      const color = isHovered ? theme.r8dioHover : theme.r8dio;
      colorCodedText = `\\${getColorString(color)}\\${elementText}\\${getColorString(theme.messageText)}\\`;
    }
    
    // Replace the original text with the color-coded version
    colorCodedMessage = 
      colorCodedMessage.substring(0, element.start) + 
      colorCodedText + 
      colorCodedMessage.substring(element.end);
  }
  
  return colorCodedMessage;
}
// 📰 News ticker: single row of scrolling headlines
// Fetches from news.aesthetic.computer API (see fetchNewsHeadlines)

function paintNewsTicker($, theme) {
  const { ink, screen, text, hud } = $;
  const tickerCharWidth = 4; // MatrixChunky8 char width
  const tickerHeight = 8;
  const rightMargin = 0; // Flush right, no margin

  // "News" prefix styling - uniform width with r8Dio label
  const newsPrefix = "News";
  const uniformLabelWidth = 28; // Fixed width to match both labels

  // Ticker dimensions - SINGLE ROW. Width auto-expands to fill space
  // between the HUD label and the right edge.
  const tickerRight = screen.width - rightMargin;
  const tickerY = 14; // Row Y position (leaves room for online counter above)
  const totalTickerHeight = tickerHeight + 4; // Row + padding

  // Use dynamic news text (fetched from API or fallback)
  const displayText = newsTickerText || "Report a story";

  // Seamless loop with separator (always scroll, even for fallback text)
  const hasNews = newsHeadlines.length > 0;
  const separator = "   -   ";
  const loopText = displayText + separator;
  const loopWidth = loopText.length * tickerCharWidth;

  // Scroll animation (always scroll, slower for fallback text)
  const scrollSpeed = hasNews ? 0.5 : 0.25;
  const scrollOffset = (performance.now() * scrollSpeed / 16) % loopWidth;
  
  // Calculate HUD label right edge to avoid overlap
  // HUD label starts at x=6 and has width from hud.currentLabel()
  const hudLabelOffset = 6; // Default HUD x offset
  const hudLabelWidth = hud?.currentLabel?.()?.btn?.box?.w || 0;
  const hudLabelRight = hudLabelOffset + hudLabelWidth;
  const minGapAfterHud = 10; // Minimum spacing between HUD label and News ticker
  
  // Position calculations - flush against HUD label on the left, screen edge on the right
  const scrollAreaRight = tickerRight;
  const newsBgX = hudLabelRight + minGapAfterHud;
  const scrollAreaLeft = newsBgX + uniformLabelWidth;
  
  // Colors from theme
  const handleColor = theme?.handle ? 
    (Array.isArray(theme.handle) ? theme.handle : [255, 150, 200]) : [255, 150, 200];
  const textColor = theme?.messageText ?
    (Array.isArray(theme.messageText) ? theme.messageText : [200, 200, 200]) : [200, 200, 200];

  // "News" label - magenta background with white text (like aesthetic.news banner)
  const newsBgColor = newsTickerHovered ? [200, 50, 150] : [180, 40, 130]; // Bright magenta
  const newsFgColor = newsTickerHovered ? [255, 255, 255] : [255, 255, 255]; // White text
  
  // Scrolling area - darker magenta-tinted background (brighter on hover)
  const scrollBgColor = newsTickerHovered ? [50, 25, 45] : [35, 18, 32];
  
  // Calculate actual scrolling area width based on position
  const actualTickerWidth = scrollAreaRight - scrollAreaLeft;
  
  // Store bounds for click detection (entire ticker area including "News" label)
  const totalWidth = uniformLabelWidth + actualTickerWidth + 1;
  newsTickerBounds = {
    x: newsBgX,
    y: tickerY - 2,
    w: totalWidth,
    h: totalTickerHeight,
  };
  
  // Draw "News" label background
  ink(...newsBgColor, 230).box(newsBgX, tickerY - 2, uniformLabelWidth + 1, totalTickerHeight);
  // Center "News" text vertically in label area
  const newsTextY = tickerY + Math.floor((totalTickerHeight - tickerHeight - 4) / 2);
  const newsTextX = newsBgX + Math.floor((uniformLabelWidth - newsPrefix.length * tickerCharWidth) / 2);
  ink(...newsFgColor).write(newsPrefix, { x: newsTextX, y: newsTextY }, undefined, undefined, false, "MatrixChunky8");

  // Draw scrolling ticker background (use actual width)
  ink(...scrollBgColor, 200).box(scrollAreaLeft, tickerY - 2, actualTickerWidth + 1, totalTickerHeight);

  // Draw hover underline indicator (shows it's clickable)
  if (newsTickerHovered) {
    ink(255, 255, 255, 180).box(newsBgX, tickerY + totalTickerHeight - 1, totalWidth, 1);
  }

  // Parse text for @handles to highlight
  const handleRegex = /@[\w]+/g;
  const handles = [];
  let match;
  while ((match = handleRegex.exec(loopText)) !== null) {
    handles.push({ start: match.index, end: match.index + match[0].length, text: match[0] });
  }

  // Draw seamless looping HEADLINES with handle highlighting
  for (let copy = 0; copy < 3; copy++) {
    const baseX = scrollAreaLeft - scrollOffset + (copy * loopWidth);

    for (let i = 0; i < loopText.length; i++) {
      const charX = baseX + i * tickerCharWidth;

      // Manual clip: only draw if within scroll area bounds
      if (charX >= scrollAreaLeft && charX + tickerCharWidth <= scrollAreaRight) {
        // Check if this character is part of a handle
        const isHandle = handles.some(h => i >= h.start && i < h.end);
        const charColor = isHandle ? handleColor : textColor;

        ink(...charColor).write(loopText[i], { x: Math.round(charX), y: tickerY }, undefined, undefined, false, "MatrixChunky8");
      }
    }
  }
}

// 📻 Radio mini-player bar (styled like News ticker). Station picked by options.radio.
function paintR8dioPlayer($, theme) {
  const { ink, screen, help, hud } = $;
  const cfg = radioConfig();

  // Initialize bars if needed
  if (r8dioBars.length === 0) {
    for (let i = 0; i < R8DIO_BAR_COUNT; i++) {
      r8dioBars.push({ height: 0, targetHeight: 0 });
    }
  }

  const tickerCharWidth = 4; // MatrixChunky8 char width
  const tickerHeight = 8;
  const rightMargin = 0; // Flush right, no margin

  // Uniform label width matches News label
  const uniformLabelWidth = 28;

  // Match news ticker height so we can sit directly beneath it without overlap.
  // News ticker total height = tickerHeight + 4 = 12, drawn from y=newsTopPad.
  const newsTopPad = 12; // keep in sync with paintNewsTicker tickerY (= 2 + newsTopPad)
  const newsTotalHeight = tickerHeight + 4;
  const tickerRight = screen.width - rightMargin;
  const tickerY = newsTopPad + newsTotalHeight + 4; // 4px gap below news ticker

  // Calculate HUD label right edge to avoid overlap (same as news ticker)
  const hudLabelOffset = 6;
  const hudLabelWidth = hud?.currentLabel?.()?.btn?.box?.w || 0;
  const hudLabelRight = hudLabelOffset + hudLabelWidth;
  const minGapAfterHud = 10;

  // Position calculations - auto-widen: flush against HUD label on left, screen edge on right
  const scrollAreaRight = tickerRight;
  const r8dioBgX = hudLabelRight + minGapAfterHud;
  const contentAreaLeft = r8dioBgX + uniformLabelWidth;
  const actualContentWidth = scrollAreaRight - contentAreaLeft;
  const totalWidth = uniformLabelWidth + actualContentWidth + 1;

  // Store bounds for click detection (entire bar)
  r8dioPlayerBounds = { x: r8dioBgX, y: tickerY - 2, w: totalWidth, h: tickerHeight + 4 };

  // Label background + foreground from station config
  const labelBgColor = r8dioHovered ? cfg.labelBgHover : cfg.labelBg;
  const labelFgColor = r8dioHovered ? cfg.labelFgHover : cfg.labelFg;

  ink(...labelBgColor, 230).box(r8dioBgX, tickerY - 2, uniformLabelWidth + 1, tickerHeight + 4);

  // Centered station label
  const labelTextWidth = cfg.label.length * tickerCharWidth;
  const labelX = r8dioBgX + Math.floor((uniformLabelWidth - labelTextWidth) / 2);
  ink(...labelFgColor).write(cfg.label, { x: labelX, y: tickerY }, undefined, undefined, false, "MatrixChunky8");

  // Content area background
  const contentBgColor = r8dioHovered ? cfg.contentBgHover : cfg.contentBg;
  ink(...contentBgColor, 200).box(contentAreaLeft, tickerY - 2, actualContentWidth + 1, tickerHeight + 4);

  // Subtle separator line at the top of the bar
  ink(...cfg.separator).box(r8dioBgX, tickerY - 3, totalWidth, 1);

  // Hover underline indicator
  if (r8dioHovered) {
    ink(...cfg.underline).box(r8dioBgX, tickerY + tickerHeight + 1, totalWidth, 1);
  }

  // Play/Pause button right after label
  const btnSize = 10;
  const btnX = contentAreaLeft + 2;
  const btnY = tickerY - 1;

  r8dioPlayBtnBounds = { x: btnX - 2, y: btnY - 2, w: btnSize + 4, h: btnSize + 4 };

  const btnBg = r8dioPlayHovered ? cfg.buttonBgHover : cfg.buttonBg;
  ink(...btnBg).box(btnX, btnY, btnSize, btnSize);
  ink(...(r8dioPlayHovered ? cfg.buttonOutlineHover : cfg.buttonOutline)).box(btnX, btnY, btnSize, btnSize, "outline");

  const iconColor = r8dioPlayHovered ? cfg.iconColorHover : cfg.iconColor;
  const iconCenterX = btnX + btnSize / 2;
  const iconCenterY = btnY + btnSize / 2;

  if (r8dioLoading) {
    const phase = Math.floor((help?.repeat || 0) / 15) % 2;
    ink(...cfg.loadingColor, phase ? 255 : 100).box(iconCenterX - 1, iconCenterY - 1, 3, 3);
  } else if (r8dioPlaying) {
    ink(...iconColor).box(iconCenterX - 3, iconCenterY - 3, 2, 6);
    ink(...iconColor).box(iconCenterX + 1, iconCenterY - 3, 2, 6);
  } else {
    ink(...iconColor).box(iconCenterX - 2, iconCenterY - 3, 2, 6);
    ink(...iconColor).box(iconCenterX, iconCenterY - 2, 2, 4);
    ink(...iconColor).box(iconCenterX + 2, iconCenterY - 1, 1, 2);
  }

  // Mini visualizer bars
  const barAreaX = btnX + btnSize + 4;
  const barAreaWidth = Math.min(60, actualContentWidth - btnSize - 12);
  const barWidth = Math.max(1, Math.floor(barAreaWidth / R8DIO_BAR_COUNT) - 1);
  const maxBarHeight = tickerHeight;

  for (let i = 0; i < R8DIO_BAR_COUNT; i++) {
    const bar = r8dioBars[i];
    const x = barAreaX + i * (barWidth + 1);
    const height = Math.max(1, Math.floor(bar.height * maxBarHeight));

    if (r8dioPlaying || bar.height > 0.05) {
      ink(...cfg.barGradient(bar.height)).box(x, tickerY + maxBarHeight - height, barWidth, height);
    } else {
      ink(...cfg.barIdle).box(x, tickerY + maxBarHeight - 1, barWidth, 1);
    }
  }

  // Status text after visualizer
  const statusX = barAreaX + barAreaWidth + 4;
  const statusEndX = scrollAreaRight - 2;

  if (r8dioError) {
    ink(255, 100, 100).write("err", { x: statusX, y: tickerY }, undefined, undefined, false, "MatrixChunky8");
  } else if (r8dioLoading) {
    // Rich lifecycle labels so the user can see the stream actually making
    // progress (connecting → buffering → ready), not just a static "...".
    const dots = ellipsisTicker?.text?.(help?.repeat || 0) || "";
    let label;
    switch (r8dioState) {
      case "connecting": label = "connect" + dots; break;
      case "loading":    label = "load" + dots; break;
      case "buffering":  label = "buffer" + dots; break;
      case "stalled":    label = "stall" + dots; break;
      case "ready":      label = "ready" + dots; break;
      default:           label = "..." + dots; break;
    }
    // Truncate to fit
    const maxLen = Math.max(1, Math.floor((statusEndX - statusX) / tickerCharWidth));
    if (label.length > maxLen) label = label.substring(0, maxLen);
    ink(...cfg.statusColor).write(label, { x: statusX, y: tickerY }, undefined, undefined, false, "MatrixChunky8");
  } else if (r8dioPlaying) {
    const maxLen = Math.floor((statusEndX - statusX) / tickerCharWidth);
    const text = r8dioTrack
      ? (r8dioTrack.length > maxLen ? r8dioTrack.substring(0, maxLen - 1) + "…" : r8dioTrack)
      : "live";
    ink(...cfg.statusColor).write(text, { x: statusX, y: tickerY }, undefined, undefined, false, "MatrixChunky8");
  } else {
    const blink = Math.floor((help?.repeat || 0) / 20) % 2;
    const arrowColor = blink ? cfg.statusIdleOn : cfg.statusIdleOff;
    ink(...arrowColor).write(">", { x: statusX, y: tickerY }, undefined, undefined, false, "MatrixChunky8");
    ink(...cfg.statusDim).write("Listen Now", { x: statusX + 6, y: tickerY }, undefined, undefined, false, "MatrixChunky8");
    ink(...arrowColor).write("<", { x: statusX + 46, y: tickerY }, undefined, undefined, false, "MatrixChunky8");
  }

  // Volume slider removed for slim design
  r8dioVolSliderBounds = null;
}
