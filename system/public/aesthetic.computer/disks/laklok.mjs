// laklok, 2025.5.08.16.31.51.182
// Read along or say hi in the community conversation.
// 🌐 Backed by the branded domain laklok.com.

/* 📝 Notes
  This piece is the room's one interface. The vector client that used to
  live at laklok.com/html was retired on 2026-12-03 (@jeffrey); that address
  now forwards here.

  The tema, the census and the corner QR live in `common/laklok-tema.mjs`,
  shared with `mail` so the two rooms always wear the same dress.

  The room has no settings. The pane (media-links filter, interface language)
  and the typed radio words went on 2026-12-05 (@jeffrey): a week of feature
  counts recorded no use of any of them.
 */

import { createCommentCounts } from "../lib/chat-comments.mjs";
import { Chat } from "../lib/chat.mjs"; // TODO: Eventually expand to `net.Socket`
import * as chat from "./chat.mjs"; // Import chat everywhere.
import { paintSnowflakes } from "../lib/snowflakes.mjs";
import { laklokAction } from "../lib/laklok-activity.mjs";
import {
  LAK_THEMES,
  temaTick,
  makeQR,
  paintQR,
  lakChatOptions,
} from "./common/laklok-tema.mjs";

let client;
let commentCounts;

// 📱 laklok.com QR rendered in the top-right corner (see paintCorner).
let lakQRCells = null;

const lakTheme = "himmel"; // the room wears Copenhagen's sky; there is no chooser
let lakTV = false; // 📺 `~tv` colon token — broadcast chrome (no input)
let lakDemo = false; // 🎭 `~demo` colon token — a staged room, never the real one

// 🕰️ Who was last here — the presence line under the HUD label names the
// people whose signed-in tab most recently had the room open, and how long
// ago (/api/laklok-recent). Someone still here reads "now". Re-asked each
// minute and when the window comes back into focus.
const RECENT_POLL_MS = 60_000;
const RECENT_NOW_MS = 2 * 60_000; // a visible tab ticks once a minute
let recent = []; // [{ handle, at: ms }]
let recentAsking = false;
let recentAskedAt = 0;

function askRecent($) {
  recentAsking = true;
  recentAskedAt = Date.now();
  fetch("/.netlify/functions/laklok-recent") // functions path: `netlify dev` serves only that
    .then((res) => (res.ok ? res.json() : null))
    .then((body) => {
      if (!Array.isArray(body?.recent)) return;
      // Measure against the server's clock so a skewed device still reads true.
      const skew = Date.now() - (Date.parse(body.now) || Date.now());
      recent = body.recent
        .map((r) => ({ handle: r.handle, at: Date.parse(r.at) + skew }))
        .filter((r) => r.handle && Number.isFinite(r.at));
      $.needsPaint?.();
    })
    .catch(() => {})
    .finally(() => { recentAsking = false; });
}

// 🎭 `laer-klokken~demo` / `laklok:demo` — the room with invented people in
// it, for store screenshots and app review. It never connects to the chat
// server and never asks who was here, so no real message or handle can
// appear. The handles below are checked to belong to nobody.
const LAK_DEMO_LINES = [
  ["@tinybell", "is anyone awake"],
  ["@lanternfish", "always"],
  ["@tinybell", "i learned baktok. say something backward"],
  ["@lanternfish", "olleh"],
  ["@slowkite", "that's just hello with extra steps"],
  ["@pondlight", "what did everyone make today"],
  ["@lanternfish", "a song with four notes"],
  ["@tinybell", "four is plenty"],
  ["@pondlight", "good morning everyone"],
  ["@slowkite", "morning! i made a painting on the train"],
  ["@tinybell", "show us"],
  ["@slowkite", "it's mostly yellow"],
  ["@lanternfish", "notepat sounds so good in headphones"],
  ["@pondlight", "try holding three keys"],
  ["@tinybell", "ok that is a chord. i get it now"],
  ["@lanternfish", "what time is it where you all are"],
  ["@slowkite", "late. still here"],
  ["@pondlight", "same. one more painting"],
];

function stageDemo() {
  const sys = client.system;
  const t = Date.now();
  sys.connecting = false;
  sys.chatterCount = 4;
  sys.messages.length = 0;
  LAK_DEMO_LINES.forEach(([from, text], i) => {
    sys.messages.push({
      id: `demo-${i}`,
      from,
      text,
      when: new Date(t - (LAK_DEMO_LINES.length - i) * 95_000).toISOString(),
    });
  });
  sys.hearts.set("demo-3", { count: 2, heartedByMe: false });
  sys.hearts.set("demo-9", { count: 3, heartedByMe: false });
  chat.refresh(sys);
}

function ago(ms) {
  const m = Math.floor(ms / 60_000);
  if (m < 60) return `${Math.max(1, m)}m`;
  const h = Math.floor(m / 60);
  if (h < 48) return `${h}h`;
  return `${Math.floor(h / 24)}d`;
}

// [{ handle, label }] newest first, without the viewer, with anyone connected
// to the room right now promoted to "now".
function recentLine($) {
  const me = $.handle?.()?.replace(/^@/, "");
  const online = new Set((client?.system?.onlineHandles || []).map((h) => h.replace(/^@/, "")));
  const t = Date.now();
  const rows = recent.map((r) => ({
    handle: r.handle,
    at: online.has(r.handle) ? t : r.at,
  }));
  for (const h of online) if (!rows.some((r) => r.handle === h)) rows.push({ handle: h, at: t });
  return rows
    .filter((r) => r.handle !== me)
    .sort((a, b) => b.at - a.at)
    .map((r) => ({ handle: r.handle, label: t - r.at < RECENT_NOW_MS ? "now" : ago(t - r.at) }));
}

async function boot({ api, wipe, debug, send, hud, store, colon, params, jump, net, query }) {
  // 🧊 The paint calls are recorded and drawn by the GPU (lib/gpu-record.mjs);
  // a browser with neither WebGPU nor WebGL2 paints pixels as before.
  // `laklok~pixels` asks for the pixel path, to compare the two.
  if (![...(colon || []), ...(params || [])].includes("pixels")) { api.gpuFrame.paints = true; api.gpuFrame.probe(); }
  client = new Chat(debug, send);
  commentCounts?.dispose();
  commentCounts = createCommentCounts("clock", () => api.needsPaint?.());
  client.system.commentCounts = commentCounts.counts;
  client.system.commentInstance = "clock";
  lakDemo = [...(colon || []), ...(params || [])].includes("demo");
  if (!lakDemo) client.connect("clock"); // Connect to 'clock' chat. (DB stays `chat-clock`.)
  // Keep the room in the authors' words. Tap a line's language to translate it.
  await chat.boot(api, client.system, { emoji: true, radioCommands: false, onAction: name => laklokAction(api, name) });
  if (lakDemo) stageDemo();

  // 🚫 chat.boot stamps an aesthetic.computer/chat QR to the LEFT of the HUD label; clear
  // it so laklok shows only its own laklok.com QR in the top-right (paintCorner).
  hud.qr(null);

  recent = [];
  recentAsking = false;
  recentAskedAt = 0;
  // 📺 `laer-klokken~tv` / `laklok:tv` — the broadcast face: no login or
  // message bar; the room is the whole picture. URL `~` separators land in
  // params, `:` in colon, so scan both.
  lakTV = [...(colon || []), ...(params || [])].includes("tv");

  // 📱 Generate the laklok.com QR once; painted top-right each frame.
  // The bare domain: a 21×21 code that fits the 25px header (the full
  // https:// address needs 25×25). Phone cameras open it as a link.
  lakQRCells = makeQR("laklok.com");
  // 🏷️ Ensure label shows piece name (not "chat"), pinned white so it doesn't
  // ride the red/orange/lime connection-status color.
  hud.label("laklok\\0,220,255\\.com", "white", undefined, "laklok.com");
  // One string in one face, ".com" in cyan by colour code: the system's
  // compact ".com" suffix sat a pixel under the label's baseline, its dot a
  // pixel above that (2026-12-03, @jeffrey).
  hud.suffix(null);
}

// 🏷️ The header, one short band (2026-12-03, @jeffrey). Top left, a badge:
// the laklok.com corner label (still the tap back to the prompt) with the
// snowflake and the bouncing "Laer Klokken" beside it on one plate. Then who
// was here, on the same row, and the QR top right. Behind it all runs
// the newest $kidlisp code posted in the room, the same banner for everyone
// in it; until one is posted, the tema's stripes scroll there.
const LAK_HEADER_H = 25; // the QR (21 cells + its paper) and a pixel each side
const LAK_BADGE_TOP = 3;
const LAK_BADGE_H = 19;
const LAK_SIGN_FONT = "MatrixChunky8";
const LAK_SIGN_H = 8; // MatrixChunky8 glyph height
const LAK_SIGN_TOP = 8; // centred on the corner label's row
const LAK_CIRCUS_COLS = [
  [255, 150, 50],  // ember orange
  [140, 210, 255], // sky
  [235, 245, 255], // snow
  [255, 190, 90],  // amber
  [110, 170, 255], // cornflower
  [190, 230, 255], // frost
];
const LAK_SIGN_SHADOW = [10, 18, 40]; // deep winter navy under each letter
const LAK_HUD_FALLBACK_WIDTH = 78;
const LAK_USERS_MIN = 40; // the sign gives way before the people line shrinks under this

// ❄️ A snowflake, 9×7, with an ember-orange heart; it bobs a pixel so it
// sweeps the full 8px sign height.
const SNOWFLAKE = {
  rows: [
    "....i....",
    ".w.wiw.w.",
    "..wwiww..",
    "iiiioiiii",
    "..wwiww..",
    ".w.wiw.w.",
    "....i....",
  ],
  palette: {
    i: [150, 215, 255],
    w: [235, 248, 255],
    o: [255, 150, 40],
  },
};
const SNOWFLAKE_W = 9;
const SNOWFLAKE_H = 7;
const SIGN_PAD = 3; // between the snowflake and the word

function paintSprite($, rows, palette, x, y) {
  const { ink } = $;
  for (let r = 0; r < rows.length; r++) {
    const row = rows[r];
    for (let c = 0; c < row.length; c++) {
      const col = palette[row[c]];
      if (col) ink(col[0], col[1], col[2]).box(x + c, y + r, 1, 1);
    }
  }
}

// ⏱️ The banner is anyone's program, run for everyone in the room, so it
// gets one frame's time and no more (and the disk rests it between frames).
// A frame still looping when the time is up is stopped and not shown. Three
// of those in a row and the code is out for this visit: the banner goes to
// the code posted before it. ($lsb, a million boxes a frame, held the whole
// room for seconds at a time from 2026-12-27 to 12-29.)
const LAK_BANNER_BUDGET_MS = 16;
const LAK_BANNER_STRIKES = 3;
const LAK_BANNER_STRIKE_MS = 2000; // strikes further apart than this are not "in a row"
const bannerStrikes = new Map(); // "$code" → { n, at }
const bannerOut = (code) => bannerStrikes.get(code.toLowerCase())?.n >= LAK_BANNER_STRIKES;
function bannerStrike(code) {
  const key = code.toLowerCase(), was = bannerStrikes.get(key), at = performance.now();
  bannerStrikes.set(key, { n: was && at - was.at < LAK_BANNER_STRIKE_MS ? was.n + 1 : 1, at });
}

// The newest $code anyone posted here (the last 300 messages) that keeps to
// the banner's budget, or null. A staged demo room never runs real content.
function latestKidlisp() {
  if (lakDemo) return null;
  const msgs = client?.system?.messages || [];
  for (let i = msgs.length - 1; i >= 0 && i >= msgs.length - 300; i--) {
    const m = /(?:^|[\s(])(\$[a-z][a-z0-9]{1,24})\b/i.exec(msgs[i]?.text || "");
    if (m && !bannerOut(m[1])) return m[1];
  }
  return null;
}

// 📐 Where the badge and the people line go this frame. The label's right
// edge is measured, so a long handle label pushes the sign, and the sign is
// dropped before the people line would get too short.
function headerLayout($) {
  const { text } = $;
  const box = $.hud?.currentLabel?.()?.btn?.box;
  const labelRight = box ? (box.x || 0) + (box.w || 0) : 6 + LAK_HUD_FALLBACK_WIDTH;
  const corner = cornerLayout($);
  const laneRight = (corner ? corner.left : $.screen.width) - 4;
  const label = "Laer Klokken";
  const widths = [...label].map((ch) => text.width(ch, LAK_SIGN_FONT));
  const signW = SNOWFLAKE_W + SIGN_PAD + widths.reduce((a, b) => a + b, 0);
  const signLeft = labelRight + 2;
  const sign = signLeft + signW + 4 + LAK_USERS_MIN <= laneRight;
  const badgeRight = (sign ? signLeft + signW : labelRight) + 3;
  return { label, widths, sign, signLeft, badgeRight, usersLeft: badgeRight + 5, laneRight };
}

// A plate with its corners cut by a pixel.
function plate($, x, y, w, h, col) {
  $.ink(...col).box(x + 1, y, w - 2, h).box(x, y + 1, w, h - 2);
}

function paintHeader($, h = LAK_HEADER_H) {
  const { ink, screen } = $;
  const t = (typeof performance !== "undefined" ? performance.now() : 0) * 0.004;
  const themed = LAK_THEMES[lakTheme];

  // The tema's stripes, slowly scrolling like a barber pole; the room's
  // kidlisp, once it has loaded, runs over them.
  const stripeW = 14, scroll = Math.floor(t * 6);
  for (let bx = 0; bx < screen.width; bx += stripeW) {
    const c = Math.floor((bx + scroll) / stripeW) % 2 ? themed.stripeB : themed.stripeA;
    ink(c[0], c[1], c[2]).box(bx, 0, Math.min(stripeW, screen.width - bx), h);
  }
  const code = latestKidlisp();
  if (code) { try { $.kidlisp(0, 0, screen.width, h, code, { budget: LAK_BANNER_BUDGET_MS, onOverrun: bannerStrike }); } catch {} }

  const L = headerLayout($);
  plate($, 2, LAK_BADGE_TOP, L.badgeRight - 2, LAK_BADGE_H, [...themed.bg, 235]);
  ink(...themed.chat.handle, 90).line(3, LAK_BADGE_TOP + LAK_BADGE_H - 1, L.badgeRight - 2, LAK_BADGE_TOP + LAK_BADGE_H - 1);

  if (L.sign) {
    let cx = L.signLeft;
    const bob = Math.round((Math.sin(t * 1.2) + 1) / 2 * (LAK_SIGN_H - SNOWFLAKE_H));
    paintSprite($, SNOWFLAKE.rows, SNOWFLAKE.palette, cx, LAK_SIGN_TOP + bob);
    cx += SNOWFLAKE_W + SIGN_PAD;
    for (let i = 0; i < L.label.length; i++) {
      const ch = L.label[i];
      if (ch !== " ") {
        const bounce = Math.round(Math.sin(t * 2.6 + i * 0.7));
        const c = LAK_CIRCUS_COLS[i % LAK_CIRCUS_COLS.length];
        const sh = LAK_SIGN_SHADOW;
        ink(sh[0], sh[1], sh[2]).write(ch, { x: cx + 1, y: LAK_SIGN_TOP + bounce + 1 }, undefined, undefined, false, LAK_SIGN_FONT);
        ink(c[0], c[1], c[2]).write(ch, { x: cx, y: LAK_SIGN_TOP + bounce }, undefined, undefined, false, LAK_SIGN_FONT);
      }
      cx += L.widths[i];
    }
  }

  // A plate under the people line too, so it reads over any banner.
  if (L.laneRight - L.usersLeft > 8) plate($, L.usersLeft - 3, LAK_BADGE_TOP + 2, L.laneRight - L.usersLeft + 6, LAK_BADGE_H - 4, [...themed.bg, 200]);
}

// 📐 Where the corner QR lands. `left` is its leftmost pixel, so the badge and
// people line keep clear of it. Shared by paintCorner and headerLayout.
function cornerLayout($) {
  if (!lakQRCells) return null;
  const { screen } = $;
  const qrBoxSize = lakQRCells.length + 2;
  const qrX = screen.width - qrBoxSize - 3;
  return { qrX, qrY: Math.floor((LAK_HEADER_H - qrBoxSize) / 2), qrBoxSize, left: qrX };
}

// 📱 The top-right corner: the laklok.com QR.
function paintCorner($) {
  const c = cornerLayout($);
  if (c) paintQR($, lakQRCells, c.qrX, c.qrY);
}

function paint($) {
  const header = headerLayout($);
  // The widgets themselves are shared with `lairk` — see lakChatOptions.
  chat.paint($, lakChatOptions(lakTheme, {
    otherChat: client.system,
    // A newcomer named before confirming their address keeps the name only if
    // the letter is opened within the week (backend/signup-handle.mjs). Say so
    // here, quietly, for as long as it is true.
    inputPlaceholder: $.user?.email && $.user.email_verified === false && $.handle?.()
      ? `Say hi... check your email to keep ${$.handle()}`
      : "Say hi...",
    hideInput: lakTV, // 📺 broadcast face drops the login/message footer
    // 🏷️ One short band: the badge, then who was here on the same row.
    topMargin: LAK_HEADER_H,
    linkPreviewWidth: 240,
    presenceTop: LAK_SIGN_TOP,
    presenceLeft: header.usersLeft,
    presenceRightInset: $.screen.width - header.laneRight,
    presenceRecent: recentLine($),
    // 🖼️ The newest painting posted here, behind the room. The veil is the
    // room's own ground; at 205 the picture could not be seen at all.
    paintingWallpaper: { fade: 150 },
    // ❄️ A few snowflakes behind the messages.
    paintBackdrop: (api, top) => paintSnowflakes(api, [235, 248, 255], { top, alpha: 110 }),
    // The banner, badge and plates, under the people line.
    paintHeader: (api, tm) => paintHeader(api, tm),
  }));

  // The QR top right, over everything.
  paintCorner($);
}

function act($) {
  const { event: e } = $;

  // Back from another tab or window: who was here is due now, not next minute.
  // (bios forwards window focus; a plain visibilitychange never reaches act.)
  if (e.is("focus")) recentAskedAt = 0;

  chat.act($, client.system, { allowDelete: true, onAction: name => laklokAction($, name) });
}

function sim($) {
  commentCounts?.refresh(client.system.messages);
  // 🌅 The ambient tema drifts a hair each minute; recolor when it does.
  if (temaTick(lakTheme, () => chat.refresh(client.system))) chat.refresh(client.system);

  // 🕰️ Who was last here — on boot, then every minute.
  if (!lakDemo && !recentAsking && Date.now() - recentAskedAt >= RECENT_POLL_MS) askRecent($);

  chat.sim($);
}

function leave() {
  commentCounts?.dispose();
  client.system.server.kill(); // (`client.kill()` was never a function: the throw left the socket open and skipped the rest.)
  // A loaded module is never freed: do not keep the room's history with it.
  // (Once the last frames of the switch have drawn.)
  const gone = client;
  setTimeout(() => (gone.system.messages.length = 0), 2000);
}

export { boot, paint, act, sim, leave };
