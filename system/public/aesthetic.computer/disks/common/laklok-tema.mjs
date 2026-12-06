// laklok-tema — the shared dress of the Laer Klokken rooms: `laklok` (the
// chat), `mail` (the post) and `lairk` (the chat as a place). One tema
// (himmel: ler terracotta under Copenhagen's sky), one interface language (`laklok:lang`), the
// chat widgets (lakChatOptions), and the corner chrome — the QR, the ⚙ gear, the envelope with its count, and the
// indstillinger pane.
//
// (The vector sister at laklok.com/html that mirrored these was retired on
// 2026-12-03; that address forwards to the piece.)

import { skyPaper, skyPhase, zoneClock, contrast, mix } from "../../lib/sky-paper.mjs";
import { hslToRgb } from "../../lib/num.mjs";
import { qrcode as qr, ErrorCorrectLevel } from "../../dep/@akamfoad/qr/qr.mjs";

export const LANG_KEY = "laklok:lang";

// 🧱 `himmel` — ler, the room's old terracotta, under Copenhagen's sky over
// 1050 København K (2026-12-06, @jeffrey, after @snakes asked for the old
// colours back: "a ler terracotta but it should also have day night
// variants ... it should evolve"). The clay is keyed around the sky's day,
// stretched to the real sunrise and sunset (/api/sky-weather?place=kbh): dark
// fired clay at night, rose at dawn, the historical ler at noon, gold in the
// afternoon, red at dusk. Cloud greys it a little.
export const HIMMEL_ZONE = "Europe/Copenhagen";
export const HIMMEL_WEATHER = "/api/sky-weather?place=kbh";
const CLAY = [ // sky phase (0 midnight, 0.25 sunrise, 0.75 sunset) → ground
  [0, [58, 30, 28]], [0.21, [74, 38, 34]], [0.25, [190, 100, 84]], [0.33, [184, 104, 70]],
  [0.5, [180, 100, 60]], [0.67, [186, 98, 50]], [0.75, [164, 72, 48]], [0.79, [74, 38, 34]], [1, [58, 30, 28]],
];
function clay(phase) {
  let k = 0;
  while (k < CLAY.length - 2 && phase >= CLAY[k + 1][0]) k++;
  const [t0, a] = CLAY[k], [t1, b] = CLAY[k + 1];
  return mix(a, b, Math.min(1, Math.max(0, (phase - t0) / (t1 - t0))));
}

// Handles and links are never clay-coloured: each kind keeps its own hue, far
// from the ground's orange and from each other, lightened until it reads on
// the ground of the moment. The hues swing 18° either way over the day.
const HUES = { handle: 255, url: 185, prompt: 110, painting: 60, kidlisp: 330, log: 150 };
function accent(hue, bg, phase) {
  const h = (hue + 18 * Math.sin(phase * 2 * Math.PI) + 360) % 360;
  let light = 70, color = hslToRgb(h, 100, light);
  while (light < 90 && contrast(color, bg) < 3) color = hslToRgb(h, 100, (light += 2));
  return color;
}

let himmelWeather = null;
export function himmelTheme(weather = himmelWeather, now = Date.now()) {
  const w = weather && now - weather.at < 3_600_000 ? weather : null; // a reading counts for an hour
  const phase = skyPhase(zoneClock(now, HIMMEL_ZONE), w?.rise, w?.set);
  const ground = clay(phase), y = Math.round(0.3 * ground[0] + 0.59 * ground[1] + 0.11 * ground[2]);
  const bg = mix(ground, [y, y, y], Math.min(1, Math.max(0, w?.cloud ?? 0)) * 0.3);
  const shade = (k) => bg.map((v, i) => Math.round(v * k[i])); // ler's stripes, as parts of its ground
  const hover = [255, 240, 120];
  const tint = Object.fromEntries(Object.entries(HUES).map(([name, hue]) => [name, accent(hue, bg, phase)]));
  return {
    bg,
    stripeA: shade([0.68, 0.6, 0.43]),
    stripeB: shade([0.83, 0.78, 0.57]),
    weather: skyPaper(weather, true, now, HIMMEL_ZONE).weather,
    chat: {
      background: bg,
      chromeBg: bg,
      lines: [...mix(bg, [255, 210, 150], 0.45), 64],
      scrollbar: mix(bg, [255, 190, 110], 0.8),
      messageText: [255, 255, 240],
      messageBox: [255, 220, 180],
      log: tint.log,
      logHover: hover,
      handle: tint.handle,
      handleHover: hover,
      url: tint.url,
      urlHover: hover,
      prompt: tint.prompt,
      promptContent: tint.url,
      promptHover: hover,
      promptContentHover: hover,
      painting: tint.painting,
      paintingHover: hover,
      kidlisp: tint.kidlisp,
      kidlispHover: hover,
      timestamp: mix(bg, [255, 225, 195], 0.6),
      timestampHover: hover,
      heart: [255, 220, 240],
    },
  };
}

// The `himmel` slot is refilled each minute while it is worn, and the
// weather asked for every ten. Returns true when the palette moved.
let himmelMinute = 0, himmelAskedAt = 0, himmelAsking = false;
export function himmelTick(onWeather) {
  const now = Date.now();
  if (!himmelAsking && now - himmelAskedAt > 10 * 60_000) {
    himmelAsking = true;
    himmelAskedAt = now;
    fetch(HIMMEL_WEATHER).then((r) => (r.ok ? r.json() : null)).then((w) => {
      if (!w || !Number.isFinite(w.cloud)) return;
      himmelWeather = w;
      himmelMinute = 0;
      onWeather?.();
    }).catch(() => {}).finally(() => { himmelAsking = false; });
  }
  const minute = Math.floor(now / 60000);
  if (minute === himmelMinute) return false;
  himmelMinute = minute;
  Object.assign(LAK_THEMES.himmel, himmelTheme());
  return true;
}

// The live temas, ticked from each room's sim. True when the palette moved.
export function temaTick(name, onChange) {
  return name === "himmel" ? himmelTick(onChange) : false;
}

// 🎨 The room wears one tema, ler under Copenhagen's sky (2026-12-03,
// @jeffrey: the chooser and the other temas — nat, skov, lakrids, realtime —
// are gone; 2026-12-06: the sky's inks gave way to ler's clay).
// A tema saved before then is no longer a tema, so every room falls back here.
export const LAK_THEMES = {
  himmel: himmelTheme(), // 🌥️ see himmelTheme / himmelTick
};

// A visitor who never chose wears Copenhagen’s sky (2026-12-03, @jeffrey).
export const DEFAULT_TEMA = "himmel";

// 💬 The chat widgets every Laer Klokken room draws — the options `chat.paint`
// gets, so the message bar, the ＋ attach button after the input, the online
// counter and the tema's colors are one thing in `laklok` and `lairk`. A room
// passes only what is its own: the chat to show, a header backdrop, how much
// corner chrome sits top-right, whether the input is drawn at all.
export const LAK_CHAT_TOP = 34; // Top chrome height (chat.mjs' default is 42).
export function lakChatOptions(tema, room = {}) {
  return {
    hideChrome: true,
    topMargin: LAK_CHAT_TOP,
    // 📎 No + here for now (@jeffrey, 2026-12-05): a share-media module is to
    // take its place. `#code` and `!code` typed by hand still show.
    attach: false,
    inputPlaceholder: "Chat...",
    presenceOnlineOnly: true,
    presenceTop: 24, // "N online" sits low in the header.
    theme: (LAK_THEMES[tema] || LAK_THEMES.himmel).chat,
    ...room,
  };
}

// 🗣️ Interface language — the words on the chrome, not the letters or the
// chat. `da` is the rooms' mother tongue; `en` for everyone else. One saved
// choice for both rooms, like the tema. Each room names its own fallback.
export const LANGS = ["da", "en"];
const STRINGS = {
  da: {
    settings: "indstillinger",
    mode: "tilstand",
    tema: "tema",
    filter: "filter",
    all: "alle",
    links: "links",
    language: "sprog",
    // mail
    inbox: "indbakke",
    sent: "sendt",
    prefs: "valg",
    write: "skriv",
    send: "send",
    markRead: "markér læst",
    reply: "svar",
    back: "tilbage",
    writeTo: "skriv til",
    sayHi: "intet endnu — sig hej",
    you: "dig",
    replyingTo: "svar til",
    noMail: "ingen post endnu",
    nothingSent: "intet sendt endnu",
    tryHint: "prøv: mail @jeffrey hej",
    composeHint: "enter går ned  ·  tryk på en række",
    mediaHint: "#maleri · !bånd · $kidlisp",
    download: "hent",
    openLink: "åbn",
    downloading: "henter fil…",
    downloadFailed: "filen kunne ikke hentes",
    noPreview: "ingen forhåndsvisning",
    whoTo: "til hvem?",
    nothingToSay: "intet at sige endnu",
    noOne: "ingen svarer på",
    fullHandle: "brug hele @handlet fra chatten",
    couldntSend: "kunne ikke sendes",
    to: "til",
    re: "re",
    say: "sig",
    optional: "(valgfri)",
    loading: "henter",
    loadingPrefs: "henter valg…",
    updating: "opdaterer…",
    subscribed: "tilmeldt",
    unsubscribed: "afmeldt",
    subscribe: "tilmeld",
    unsubscribe: "afmeld",
    blastHistory: "udsendelser",
    noBlasts: "ingen udsendelser endnu",
    unverified: "ubekræftet",
    outside: "udefra",
    error: "fejl",
    adTitle: "breve mellem @handles",
    adBody:
      "mail er posten på aesthetic.computer — til @handles og emailadresser. log ind, tag et @handle, og din boks er klar.",
    adPrompt: "fra enhver prompt:  mail @handle dine ord",
    signup: "opret dig",
    login: "log ind",
  },
  en: {
    settings: "settings",
    mode: "mode",
    tema: "theme",
    filter: "filter",
    all: "all",
    links: "links",
    language: "language",
    // mail
    inbox: "inbox",
    sent: "sent",
    prefs: "prefs",
    write: "write",
    send: "send",
    markRead: "mark read",
    reply: "reply",
    back: "back",
    writeTo: "write to",
    sayHi: "nothing yet — say hi",
    you: "you",
    replyingTo: "replying to",
    noMail: "no mail yet",
    nothingSent: "nothing sent yet",
    tryHint: "try: mail @jeffrey hello",
    composeHint: "enter moves down  ·  tap a row to jump",
    mediaHint: "#painting · !tape · $kidlisp",
    download: "download",
    openLink: "open",
    downloading: "downloading…",
    downloadFailed: "couldn't download that file",
    noPreview: "no preview",
    whoTo: "who is it to?",
    nothingToSay: "nothing to say yet",
    noOne: "no one answers to",
    fullHandle: "use the full @handle from chat",
    couldntSend: "couldn't send that",
    to: "to",
    re: "re",
    say: "say",
    optional: "(optional)",
    loading: "loading",
    loadingPrefs: "loading prefs…",
    updating: "updating…",
    subscribed: "subscribed",
    unsubscribed: "unsubscribed",
    subscribe: "subscribe",
    unsubscribe: "unsubscribe",
    blastHistory: "blast history",
    noBlasts: "no blasts sent yet",
    unverified: "unverified",
    outside: "outside",
    error: "error",
    adTitle: "letters between @handles",
    adBody:
      "mail is the post of aesthetic.computer — to @handles and email addresses. log in, take a @handle, and your box is ready.",
    adPrompt: "from any prompt:  mail @handle your words",
    signup: "sign up",
    login: "log in",
  },
};

export function isLang(name) {
  return LANGS.includes(name);
}

export function strings(lang) {
  return STRINGS[isLang(lang) ? lang : "en"];
}

// A `~da` / `:en` token pins the language; otherwise the saved one; otherwise
// the room's own fallback.
export function pickLang(tokens, store, fallback = "en") {
  const pinned = (tokens || []).find((t) => isLang(t));
  if (pinned) return { name: pinned, pinned: true };
  return { name: isLang(store[LANG_KEY]) ? store[LANG_KEY] : fallback, pinned: false };
}

export function restoreLang(store, pinned, onLang) {
  store.retrieve(LANG_KEY).then((v) => onLang(!pinned && isLang(v) ? v : null));
}

export function saveLang(store, name) {
  store[LANG_KEY] = name;
  store.persist(LANG_KEY);
}

// 📱 A QR's cells for a url, or null when the encoder balks.
export function makeQR(url) {
  try {
    return qr(url, { errorCorrectLevel: ErrorCorrectLevel.L }).modules;
  } catch (e) {
    console.error("QR generation failed:", url, e);
    return null;
  }
}

// 1px per cell on a `paper` ground with a 1px border of the same. The two
// rooms use different paper so their corners read apart at a glance.
export function paintQR($, cells, x, y, paper = [255, 255, 255]) {
  const { ink } = $;
  const size = cells.length;
  ink(...paper).box(x, y, size + 2, size + 2);
  for (let cy = 0; cy < size; cy++) {
    for (let cx = 0; cx < size; cx++) {
      if (cells[cy][cx]) ink(0, 0, 0).box(x + 1 + cx, y + 1 + cy, 1, 1);
    }
  }
  return { x, y, w: size + 2, h: size + 2 };
}

// ⚙️ The settings toggle — a little hamburger. Returns its padded hit box.
export const GEAR = 13;
export function paintGear($, x, y, open) {
  const { ink } = $;
  ink(open ? [255, 240, 120] : [255, 255, 255, 200]).box(x, y, GEAR, GEAR, "outline");
  const lineCol = open ? [255, 240, 120] : [255, 255, 255, 220];
  for (let li = 0; li < 3; li++) {
    ink(...lineCol).box(x + 3, y + 3 + li * 3, GEAR - 6, 1);
  }
  return { x: x - 2, y: y - 2, w: GEAR + 4, h: GEAR + 4 };
}

// 📬 The envelope — shut and grey when the box is empty, lit teal with its
// flap open when something is waiting. Same palette as the prompt curtain.
export const ENVELOPE = { w: 15, h: 10 };
export function paintEnvelope($, x, y, { lit = false, hot = false, down = false, open = false } = {}) {
  const { ink, line } = $;
  const { w, h } = ENVELOPE;
  const fill = down
    ? [0, 80, 100, 235]
    : lit
      ? hot ? [0, 150, 175, 230] : [0, 120, 140, 210]
      : hot ? [40, 46, 58, 205] : [26, 30, 38, 170];
  const edge = down
    ? [210, 255, 255]
    : lit
      ? hot ? [200, 255, 255] : [120, 255, 255]
      : hot ? [150, 162, 186] : [80, 88, 104];
  ink(fill).box(x, y, w, h);
  ink(edge).box(x, y, w, h, "outline");
  ink(lit || hot ? [190, 255, 255] : [60, 66, 80]);
  if (open) {
    // The flap stands up above the body — the box you are looking into.
    line(x, y, x + (w >> 1), y - (h >> 1) - 1);
    line(x + w - 1, y, x + (w >> 1), y - (h >> 1) - 1);
  } else {
    line(x, y, x + (w >> 1), y + (h >> 1));
    line(x + w - 1, y, x + (w >> 1), y + (h >> 1));
  }
}

// 🔴 A red count badge. MatrixChunky8 digits are 3×7 at rows 0–6 of their
// cell; 11 tall with the glyph at +2 gives them two clear pixels above and
// below. Returns its width so a caller can centre the cluster it sits on.
export const BADGE_H = 11;
export function badgeWidth(label) {
  return label.length * 4 + 5;
}
export function paintBadge($, x, y, label, hot = false) {
  const { ink } = $;
  const w = badgeWidth(label);
  ink(hot ? [255, 60, 70] : [220, 30, 40]).box(x, y, w, BADGE_H);
  ink(hot ? [255, 180, 185] : [255, 120, 130]).box(x, y, w, BADGE_H, "outline");
  ink(255, 240, 240).write(label, { x: x + 3, y: y + 2 }, undefined, undefined, false, "MatrixChunky8");
  return w;
}

// 🏷️ A chip — the unit of the pane and of mail's compact controls. Filled
// gold when selected, outlined otherwise; `tint` colours an outlined chip so
// an action can carry its own hue. Returns its hit box.
export const CHIP_H = 11;
export const CHIP_FONT = "MatrixChunky8";
export function chipWidth(text) {
  return text.length * 5 + 8;
}
export function paintChip($, x, y, text, { selected = false, tint = null, dim = false } = {}) {
  const { ink } = $;
  const w = chipWidth(text);
  if (selected) {
    ink(255, 240, 120).box(x, y, w, CHIP_H);
    ink(20, 10, 6).write(text, { x: x + 4, y: y + 2 }, undefined, undefined, false, CHIP_FONT);
  } else {
    const edge = tint ? [...tint, dim ? 110 : 200] : [255, 255, 255, dim ? 70 : 120];
    const face = tint ? [...tint, dim ? 170 : 255] : [255, 255, 255, dim ? 140 : 200];
    ink(edge).box(x, y, w, CHIP_H, "outline");
    ink(face).write(text, { x: x + 4, y: y + 2 }, undefined, undefined, false, CHIP_FONT);
  }
  return { x, y, w, h: CHIP_H };
}

// ⚙️ The indstillinger pane — rows of chips hung from the top-right under the
// corner chrome. `rows` is [{ label, chips: [{ text, selected, action }] }].
// Returns the chip hit boxes, with the pane's own bounds on `.pane` so act()
// can tell a tap inside from a tap that should close it.
export function paintTemaPane($, { theme, rows, right, top, title = "indstillinger" }) {
  const { ink } = $;
  const hits = [];

  const lineH = 16;
  const padX = 6;
  const labelW = 42;

  // The pane is as wide as its widest row wants, but never wider than the
  // screen allows; a row that doesn't fit flows its chips onto more lines
  // (phones are ~256px, and the tema row alone is wider than that).
  let paneW = 0;
  for (const row of rows) {
    let w = labelW;
    for (const chip of row.chips) w += chipWidth(chip.text) + 4;
    paneW = Math.max(paneW, w);
  }
  paneW = Math.min(paneW + padX * 2, right - 2);
  const chipsLeft = padX + labelW;
  const chipsRight = paneW - padX;

  // Lay the chips out once (relative to the pane) so the height is known
  // before anything is drawn.
  const placed = []; // [{ chip, x, y }]
  let lineY = 14 + 4;
  for (const row of rows) {
    let chipX = chipsLeft;
    let y = lineY;
    for (const chip of row.chips) {
      const w = chipWidth(chip.text);
      if (chipX + w > chipsRight && chipX > chipsLeft) {
        chipX = chipsLeft;
        y += CHIP_H + 3;
      }
      placed.push({ chip, x: chipX, y, label: chipX === chipsLeft && y === lineY ? row.label : null });
      chipX += w + 4;
    }
    lineY = y + lineH;
  }
  const paneH = lineY + 4;
  const paneX = Math.max(2, right - paneW);
  const paneY = top;

  ink(theme.stripeA[0], theme.stripeA[1], theme.stripeA[2], 245).box(paneX, paneY, paneW, paneH);
  ink(255, 240, 120).box(paneX, paneY, paneW, paneH, "outline");
  ink(255, 240, 120).write(title, { x: paneX + padX, y: paneY + 4 }, undefined, undefined, false, CHIP_FONT);

  for (const { chip, x, y, label } of placed) {
    if (label) {
      ink(255, 255, 255, 180).write(label, { x: paneX + padX, y: paneY + y + 2 }, undefined, undefined, false, CHIP_FONT);
    }
    const box = paintChip($, paneX + x, paneY + y, chip.text, { selected: chip.selected });
    hits.push({ ...box, action: chip.action });
  }

  hits.pane = { x: paneX, y: paneY, w: paneW, h: paneH };
  return hits;
}

// The sprog row every room's pane carries.
export function langRow(current, s) {
  return {
    label: s.language,
    chips: LANGS.map((name) => ({
      text: name,
      selected: current === name,
      action: { type: "lang", value: name },
    })),
  };
}
