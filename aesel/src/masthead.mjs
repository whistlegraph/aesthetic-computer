// The masthead: Aesel's name and slogan as aesel.app broadcasts them.
//
// system/public/aesel/masthead.json is the one source. The site stamps its
// page from it, bin/site-installer.mjs stamps the installer's TITLE and LEDE
// from it, and the TUI reads it over the network: the door and the letterhead
// at the top of a thread draw from the copy cached in ~/.local/share/aesel
// (or, offline on a first run, from MASTHEAD below, which a test holds equal
// to the site's file), while a fresh copy is fetched in the background. A
// slogan changed on the site reaches every TUI on its next open, no release.
//
// Whatever arrives goes to a terminal, so it is checked before it is used or
// kept: short strings with no control or format characters (an escape
// sequence in a slogan would be an escape sequence on screen), and inks named
// from the five every Aesel surface can draw.
//
// `node:fs` is taken as a namespace, as in paths.mjs, so the phone's shimmed
// fs can load this.
import * as fs from "node:fs";
import { dirname, join } from "node:path";
import { dataDir } from "./paths.mjs";

// aesel.app's inks, as the door and the installer draw them, and the TUI's
// orange (the dot in Aesthetic.Computer).
export const INKS = Object.freeze({
  purple: [160, 118, 190],
  pink: [216, 92, 158],
  green: [96, 170, 96],
  red: [214, 84, 84],
  orange: [255, 135, 40],
});

export const MASTHEAD = Object.freeze({
  title: "Ae5el",
  sup: "tui",
  spoken: "Aesel TUI",
  slogan: "Make and host MIMEs easily, for free*!",
  asterisk: "https://aesel.app/#allowance",
  ink: Object.freeze({ title: "purple", sup: "pink" }),
  spelled: Object.freeze({ sup: "terminal user interface" }),
});

// The title line's furniture, shared by the door and the thread letterhead so
// the two read the same: a sparkle before the name, dots between the parts.
export const TITLE_MARK = "✦";
export const TITLE_DOT = " · ";

// The wordmark as a title sets it: in capitals, like a sign over a door, with
// the fifth letter left to the caller — it is the one that moves (5 while he
// thinks, S once the work comes back). Any other title the site sends is
// drawn as it came.
export function wordmark(masthead, glyph = "5") {
  return masthead.title === "Ae5el" ? `AE${glyph}EL` : masthead.title;
}

// Use the full subtitle when it fits and its initials on narrow terminals.
export function subtitle(masthead, tone, width = Infinity) {
  const words = masthead.spelled?.sup;
  if (masthead.sup.toLowerCase() !== "tui" || words?.toLowerCase() !== "terminal user interface") {
    return tone(masthead.ink.sup, words && words.length <= width ? words : masthead.sup);
  }
  const inks = ["pink", "green", "orange"];
  const full = words.length <= width;
  return ["Terminal", "User", "Interface"].map((word, i) =>
    tone(inks[i], word[0]) + (full ? tone(masthead.ink.sup, word.slice(1)) : "")
  ).join(full ? " " : "");
}

const URL = "https://aesel.app/masthead.json";
const TIMEOUT_MS = 1500;
const LIMITS = { title: 24, sup: 12, spoken: 48, slogan: 80 };
// The sup spelled out ("terminal user interface"), drawn in gray after it where
// the row has room. Optional; a malformed one is dropped, not fatal.
const SPELLED = 32;

const fits = (value, max) => typeof value === "string" && value.length > 0 && value.length <= max
  && value.trim() === value && !/[\p{Cc}\p{Cf}\u2028\u2029]/u.test(value);

// Where the slogan's asterisk points (the fine print behind "free*"): an https
// address in plain ASCII. Optional; a malformed one is dropped, not fatal.
const link = value => typeof value === "string" && /^https:\/\/[\x21-\x7e]{1,200}$/.test(value);

// The masthead in `value`, keeping only the fields Aesel uses, or null when
// any of them is missing, too long, unprintable or names an unknown ink.
export function validMasthead(value) {
  if (!value || typeof value !== "object") return null;
  for (const [field, max] of Object.entries(LIMITS)) if (!fits(value[field], max)) return null;
  const ink = value.ink || {};
  if (!Object.hasOwn(INKS, ink.title) || !Object.hasOwn(INKS, ink.sup)) return null;
  return {
    title: value.title, sup: value.sup, spoken: value.spoken, slogan: value.slogan,
    ...(link(value.asterisk) ? { asterisk: value.asterisk } : {}),
    ink: { title: ink.title, sup: ink.sup },
    ...(fits(value.spelled?.sup, SPELLED) ? { spelled: { sup: value.spelled.sup } } : {}),
  };
}

export const sameMasthead = (a, b) => JSON.stringify(validMasthead(a)) === JSON.stringify(validMasthead(b));

export const mastheadFile = (options = {}) => join(dataDir(options), "masthead.json");

// The asterisk's address as a footnote reads it: "aesel.app/#allowance".
export const footnote = masthead => masthead?.asterisk ? `* ${masthead.asterisk.replace(/^https:\/\//, "")}` : "";

export function readMasthead(file = mastheadFile()) {
  try { return validMasthead(JSON.parse(fs.readFileSync(file, "utf8"))); } catch { return null; }
}

// Keeps a checked copy for the next open. Written beside and renamed over, so
// an Aesel opening at the same moment reads the old copy or the new, never half.
export function saveMasthead(masthead, file = mastheadFile()) {
  const valid = validMasthead(masthead);
  if (!valid || sameMasthead(readMasthead(file), valid)) return false;
  try {
    fs.mkdirSync(dirname(file), { recursive: true });
    const scratch = `${file}.${process.pid}.tmp`;
    fs.writeFileSync(scratch, `${JSON.stringify(valid, null, 2)}\n`);
    fs.renameSync(scratch, file);
    return true;
  } catch { return false; }
}

export async function fetchMasthead({ fetch = globalThis.fetch, url = process.env.AESEL_MASTHEAD_URL || URL, timeoutMs = TIMEOUT_MS } = {}) {
  const response = await fetch(url, {
    cache: "no-store",
    headers: { "Cache-Control": "no-cache" },
    signal: AbortSignal.timeout(timeoutMs),
  });
  if (!response.ok) throw new Error(`masthead HTTP ${response.status}`);
  const masthead = validMasthead(await response.json());
  if (!masthead) throw new Error("masthead.json is not a masthead Aesel can draw");
  return masthead;
}

// This process's masthead: the cached copy, else the built-in one, replaced by
// the site's once refreshMasthead's fetch lands.
let current = null;
let pending = null;

export function currentMasthead() {
  return current ||= readMasthead() || MASTHEAD;
}

// Fetches the site's masthead once per process and keeps it. Resolves to the
// fresh masthead, or null on any failure (offline, slow, malformed), which
// leaves the current one standing.
export function refreshMasthead(options = {}) {
  return pending ||= fetchMasthead(options).then(masthead => {
    saveMasthead(masthead, options.file);
    current = masthead;
    return masthead;
  }, () => null);
}
