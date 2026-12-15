// changes, 2025.1.14
// Live commit feed for aesthetic.computer/core, one line per commit.
// Source: https://tangled.org/aesthetic.computer/core (via /api/commits)

const { max, min, floor, abs, sin, log2 } = Math;

const TANGLED_URL = "https://tangled.org/aesthetic.computer/core";
const GITHUB_URL = "https://github.com/whistlegraph/aesthetic-computer";
const POLL_INTERVAL = 30000;
const PER_PAGE = 40;
const FONT = "MatrixChunky8";
const ROW = 12; // One commit per row.
const MARK = 11; // A day divider.
const TICK_PAUSE = 2400; // ms a long message rests before sliding.
const TICK_MS = 28; // ms per pixel of slide.
const PULL = 28; // Overscroll at the top that refreshes on lift.

// Chat's scroll feel: drag, fling, and spring back at the edges.
const FRICTION = 0.92;
const MIN_VELOCITY = 0.5;
const STIFFNESS = 0.15;
const DAMPING = 0.7;
const MAX_OVERSCROLL = 60;

const C = {
  bg: [10, 12, 18],
  stripe: [16, 18, 26],
  rule: [40, 45, 60],
  time: [90, 100, 125],
  message: [196, 198, 216],
  piece: [140, 230, 110],
  quote: [110, 210, 230],
  add: [100, 220, 130],
  del: [255, 115, 115],
  day: [130, 140, 170],
  status: [90, 96, 120],
  punct: [112, 120, 148], // — ; ( )
  arrow: [240, 180, 90],
  number: [240, 190, 100], // 3×3.006, 12-02, 25px, v10
  code: [235, 150, 200], // `ticks`, camelCase, snake_case, a.b.c
  string: [220, 190, 140], // "double quotes"
  link: [120, 165, 255], // laklok.com/html
  path: [100, 215, 195], // lith/release.sh, /api/commits, disk.mjs
  sigil: [250, 235, 110], // $kidlisp, #code, ~tv
  flag: [255, 160, 90], // --reveal
  caps: [180, 160, 240], // HUD, SSH, RAX
  revert: [255, 115, 115],
  merge: [190, 150, 220],
};

// What a commit message is made of, tried in this order at each character.
// A rule only starts where a word does not run into it, so `ID@Xbox` has no
// handle and `it's` opens no quote.
const EXT = "mjs|js|ts|json|md|sh|fish|html|css|swift|lisp|py|tex|pdf|yml|toml|mp3|wav|png";
const TLD = "com|org|net|computer|app|ac|io|dev|studio|life|art";
const RULES = [
  ["code", /`[^`]+`/y],
  ["string", /"[^"]+"/y],
  ["quote", /'[^'\s][^']{0,60}'(?!\w)/y],
  ["link", new RegExp(`(?:https?:\\/\\/)?[a-z0-9-]+(?:\\.[a-z0-9-]+)*\\.(?:${TLD})(?:\\/[\\w.\\/~@$#%?=&+-]*)?(?![\\w-])`, "y")],
  ["handle", /@[A-Za-z0-9][A-Za-z0-9._-]*/y],
  ["sigil", /[$#~][A-Za-z0-9][\w-]*/y],
  ["flag", /--?[a-z][\w-]*/y],
  ["hash", /(?=[a-f]*\d)(?=\d*[a-f])[0-9a-f]{7,40}(?![\w-])/y],
  ["number", /v?\d+(?:[.,:×x-]\d+)*(?:px|ms|fps|hz|kb|mb|gb|[kxs%])?(?![A-Za-z_])/iy],
  ["path", new RegExp(`\\.{0,2}\\/?[\\w.@~-]+(?:\\/[\\w.@~-]+)+\\/?|\\/[A-Za-z][\\w.-]*|[\\w-]+(?:\\.[\\w-]+)*\\.(?:${EXT})(?![\\w-])`, "y")],
  ["code", /[A-Za-z][A-Za-z0-9]*(?:_[A-Za-z0-9]+)+(?![\w-])|[a-z]{2,}[A-Z][a-z][A-Za-z0-9]*(?![\w-])|[a-z_]\w+(?:\.[a-z_]\w+)+(?:\(\))?|[A-Za-z_]\w*\(\)/y],
  ["caps", /[A-Z][A-Z0-9]+(?![A-Za-z0-9_])/y],
  ["punct", /[—–;()[\]{}]/y],
  ["arrow", /[→←↑↓⇒]|->|=>/y],
  ["word", /[A-Za-z0-9_][A-Za-z0-9_-]*/y],
];
const LOOSE = new Set(["link", "path", "handle"]); // May end a sentence: drop its stop.

// Plain English words that happen to be pieces are only highlighted
// inside quotes or as the message's scope prefix.
const COMMON = new Set(
  ("about new line box play sign list word words help back home hello top " +
    "bottom left right done gone text time wipe ink paint now one two three " +
    "four five six seven eight nine ten zero all and the then some more less " +
    "out off over under open close find show hide make made keep stop start " +
    "end tap test run go up down map key keys pad pen mood moods log " +
    "type face name names day week year month gate dark light bright blur " +
    "color colors changes shape shapes field world room wall walls door spin clock " +
    "song sing note notes beat drum bass loop live fade form share view")
    .split(" "),
);

let commits = [];
let pieces = null; // Set of piece names from /docs.json.
let handleColors = {}; // handle → [{r,g,b}] (null when unset).
let scroll = 0;
let velocity = 0;
let flinging = false;
let dragging = false;
let pressAt = null;
let contentHeight = 0;
let viewHeight = 0;
let top = 20;
const bottom = 12;
let rows = []; // { y, commit } for taps, rebuilt each paint.
let loading = true;
let loadingMore = false;
let refreshing = false;
let error = null;
let lastFetch = 0;
let pollTimer = null;
let page = 1;
let hasMore = true;
let freshSha = null; // The newest commit glows for a moment when it lands.
let freshAt = 0;
let frame = 0;

let tangledBtn, githubBtn, hashBtn;
const widths = new Map();
const parsed = new Map(); // message → runs, until the piece list changes.

// 🧮 Helpers

function timeAgo(date) {
  const s = floor((Date.now() - Date.parse(date)) / 1000);
  if (!Number.isFinite(s)) return "";
  if (s < 60) return "now";
  if (s < 3600) return floor(s / 60) + "m";
  if (s < 86400) return floor(s / 3600) + "h";
  if (s < 604800) return floor(s / 86400) + "d";
  if (s < 31536000) return floor(s / 604800) + "w";
  return floor(s / 31536000) + "y";
}

function short(n) {
  if (n >= 10000) return floor(n / 1000) + "k";
  if (n >= 1000) return (n / 1000).toFixed(1) + "k";
  return String(n);
}

// "prompt.ac/@jeffrey" → "@jeffrey".
function handleOf(name) {
  if (!name) return "@?";
  const at = name.match(/@([A-Za-z0-9._-]+)/);
  if (at) return "@" + at[1];
  if (name === "Jeffrey Alan Scudder") return "@jeffrey";
  return "@" + name.split(/\s+/)[0].toLowerCase();
}

// The hash's own first six hex digits pick its hue, as on the prompt's badge.
function hashColor(sha) {
  const hex = (sha || "").padEnd(6, "8").slice(0, 6);
  const rgb = [0, 2, 4].map((i) => parseInt(hex.slice(i, i + 2), 16) || 0);
  const peak = max(...rgb, 1);
  return rgb.map((v) => 120 + floor((v / peak) * 120));
}

// A name always lands on the same hue.
function seedHue(name) {
  let seed = 0;
  for (const ch of name) seed = (seed * 31 + ch.charCodeAt(0)) % 360;
  return seed;
}

// A soft, bright color at a hue.
function soft(hue) {
  const f = (n) => {
    const k = (n + hue / 30) % 12;
    return floor(255 * (0.72 - 0.28 * max(-1, min(k - 3, 9 - k, 1))));
  };
  return [f(0), f(8), f(4)];
}

// A handle's colors from its owner, or a soft rainbow seeded by the name.
function handleInk(handle, i) {
  const set = handleColors[handle.slice(1)];
  if (set?.[i]) return [set[i].r, set[i].g, set[i].b];
  return soft((seedHue(handle) + i * 22) % 360);
}

// Add a run, joining it to the last one when the color is the same.
function push(out, s, color) {
  const last = out[out.length - 1];
  if (last && last[1] === color) last[0] += s;
  else out.push([s, color]);
}

// Split a message into colored runs. Each scope keeps its own hue down the
// list (every `rax …:` the same), then the body is read rule by rule.
function runs(message) {
  const out = [];
  let rest = message;
  const lead = rest.match(/^(Revert|Reapply|Merge)\b/);
  const scope = !lead && rest.match(/^([a-z0-9$@~._\-/ +,]{2,40}):\s/i);
  if (lead) {
    out.push([lead[1], lead[1] === "Merge" ? C.merge : C.revert]);
    rest = rest.slice(lead[1].length);
  } else if (scope && scope[1].split(/\s*[+,]\s*|\s+/).length <= 4) {
    for (const part of scope[1].split(/(\s*[+,]\s*)/)) {
      if (!part) continue;
      const joint = /^[\s+,]+$/.test(part);
      out.push([part, joint ? C.punct : soft(seedHue(part.split(/\s+/)[0].toLowerCase()))]);
    }
    out.push([":", C.punct]);
    rest = rest.slice(scope[1].length + 1);
  }

  let i = 0;
  while (i < rest.length) {
    const midWord = i > 0 && /[A-Za-z0-9_']/.test(rest[i - 1]);
    let hit = null;
    for (const [kind, rule] of RULES) {
      if (midWord && kind !== "punct" && kind !== "arrow") continue;
      rule.lastIndex = i;
      const m = rule.exec(rest);
      if (!m) continue;
      hit = [kind, LOOSE.has(kind) ? m[0].replace(/[.,:]+$/, "") : m[0]];
      break;
    }
    if (!hit) {
      push(out, rest[i], C.message);
      i += 1;
      continue;
    }
    const [kind, s] = hit;
    if (kind === "word") {
      const word = s.toLowerCase();
      const piece = word.length >= 3 && pieces?.has(word) && !COMMON.has(word);
      push(out, s, piece ? C.piece : C.message);
    } else if (kind === "handle") {
      // Lettered like the author column.
      for (let k = 0; k < s.length; k++) out.push([s[k], handleInk(s, k)]);
    } else if (kind === "hash") out.push([s, hashColor(s)]);
    else push(out, s, C[kind]);
    i += s.length;
  }
  return out;
}

function handleWidth(handle, width) {
  let w = 0;
  for (const ch of handle) w += width(ch);
  return w;
}

function dayLabel(date) {
  const d = new Date(date);
  const today = new Date();
  const days = floor((new Date(today.toDateString()) - new Date(d.toDateString())) / 86400000);
  if (days === 0) return "today";
  if (days === 1) return "yesterday";
  const weekdays = ["sun", "mon", "tue", "wed", "thu", "fri", "sat"];
  const months = ["jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec"];
  const label = `${weekdays[d.getDay()]} ${months[d.getMonth()]} ${d.getDate()}`;
  return d.getFullYear() === today.getFullYear() ? label : `${label} ${d.getFullYear()}`;
}

function maxScroll() {
  return max(0, contentHeight - viewHeight);
}

function boundSoft() {
  scroll = max(-MAX_OVERSCROLL, min(maxScroll() + MAX_OVERSCROLL, scroll));
}

// 📡 Data

async function fetchCommits(want, store) {
  const append = want > 1;
  if (append) loadingMore = true;
  else refreshing = commits.length > 0;
  try {
    const res = await fetch(`/api/commits?page=${want}&per_page=${PER_PAGE}`);
    if (!res.ok) throw new Error(`commits ${res.status}`);
    const data = await res.json();
    if (data.error) throw new Error(data.error);
    const fresh = (data.commits || []).map((c) => ({
      sha: c.shortSha,
      fullSha: c.sha,
      message: (c.message || "").split("\n")[0],
      handle: handleOf(c.author),
      date: c.date,
      merge: (c.parents || 0) > 1,
      additions: c.additions || 0,
      deletions: c.deletions || 0,
    }));
    if (append) {
      const seen = new Set(commits.map((c) => c.fullSha));
      commits = commits.concat(fresh.filter((c) => !seen.has(c.fullSha)));
      page = want;
      hasMore = !!data.hasMore;
    } else {
      if (commits.length && fresh[0] && fresh[0].fullSha !== commits[0].fullSha) {
        freshSha = fresh[0].fullSha;
        freshAt = Date.now();
      }
      // Keep the pages already read; only the head changes.
      const seen = new Set(fresh.map((c) => c.fullSha));
      commits = fresh.concat(commits.filter((c) => !seen.has(c.fullSha)));
      if (page === 1) hasMore = !!data.hasMore;
    }
    for (const h of new Set(commits.map((c) => c.handle))) fetchHandleColors(h.slice(1), store);
    store["commits:cache"] = { commits, page, hasMore };
    error = null;
    lastFetch = Date.now();
  } catch (err) {
    error = err.message;
    console.error("commits:", err);
  }
  loading = loadingMore = refreshing = false;
}

async function fetchHandleColors(handle, store) {
  if (!handle || handle in handleColors) return;
  handleColors[handle] = null;
  try {
    const res = await fetch(`/.netlify/functions/handle-colors?handle=${encodeURIComponent(handle)}`);
    if (!res.ok) return;
    const data = await res.json();
    if (Array.isArray(data.colors) && data.colors.length) handleColors[handle] = data.colors;
    store["commits:handles"] = handleColors;
  } catch {}
}

async function fetchPieces(store) {
  try {
    const data = await (await fetch("/docs.json")).json();
    pieces = new Set(Object.keys(data.pieces || {}).map((k) => k.toLowerCase()));
    parsed.clear();
    store["commits:pieces"] = pieces;
  } catch {}
}

// 🥾

function boot({ ui, screen, hud, store }) {
  hud?.label(); // The hash badge is the way back.
  frame = 0;
  scroll = velocity = 0;
  flinging = dragging = false;
  pressAt = null;
  // Open on what was read last time; refresh behind it.
  const cache = store["commits:cache"];
  if (cache?.commits?.length) {
    ({ commits, page, hasMore } = cache);
    loading = false;
  }
  handleColors = store["commits:handles"] || {};
  pieces = store["commits:pieces"] || null;
  if (!pieces) fetchPieces(store);
  fetchCommits(1, store);
  pollTimer = setInterval(() => fetchCommits(1, store), POLL_INTERVAL);
  tangledBtn = new ui.TextButton("tangled", { left: 4, top: 4, screen });
  githubBtn = new ui.TextButton("github", { left: 4 + tangledBtn.width + 3, top: 4, screen });
}

// 🎨

const TANGLED = [[24, 18, 40], [110, 80, 170], [200, 170, 255]];
const TANGLED_HOT = [[44, 32, 72], [170, 130, 255], [240, 225, 255]];
const GITHUB = [[22, 24, 30], [90, 96, 110], [215, 220, 230]];
const GITHUB_HOT = [[40, 44, 54], [170, 176, 190], [255, 255, 255]];

function paint($) {
  const { wipe, ink, screen, text, mask, unmask, needsPaint } = $;
  const { width: w, height: h } = screen;
  frame += 1;
  wipe(...C.bg);

  tangledBtn.reposition({ left: 4, top: 4, screen });
  githubBtn.reposition({ left: 4 + tangledBtn.width + 3, top: 4, screen });
  top = 4 + tangledBtn.height + 4;
  viewHeight = h - top - bottom;

  const width = (s) => {
    let v = widths.get(s);
    if (v === undefined) {
      v = text.box(s, undefined, undefined, undefined, undefined, FONT).box.width;
      widths.set(s, v);
    }
    return v;
  };
  const write = (s, x, y, color) => {
    ink(...color).write(s, { x, y }, undefined, undefined, false, FONT);
    return x + width(s);
  };

  if (loading && !commits.length) {
    write("loading" + ".".repeat(floor(frame / 10) % 4), 4, top + 4, C.time);
    paintChrome($, w, h, write);
    return needsPaint();
  }
  if (error && !commits.length) {
    write(error.slice(0, 48), 4, top + 4, C.del);
    paintChrome($, w, h, write);
    return;
  }

  const view = { x: 0, y: top, width: w, height: viewHeight };
  mask(view);

  // Pull to refresh.
  if (scroll < 0) {
    const ready = scroll <= -PULL;
    const label = refreshing ? "refreshing" : ready ? "let go to refresh" : "pull to refresh";
    write(label, floor(w / 2 - width(label) / 2), top + floor(-scroll / 2) - 4, ready ? C.add : C.time);
  }

  // Columns line up: time and handle take the widest visible width.
  const timeW = width("00m");
  let handleW = 0;
  for (const c of commits) handleW = max(handleW, handleWidth(c.handle, width));
  const addW = width("+8.8k");
  const delW = width("-8.8k");
  const statW = addW + 3 + delW;
  const now = performance.now();
  const glowing = freshSha && Date.now() - freshAt < 6000;
  let y = top - scroll;
  let prevDay = null;
  rows = [];

  for (let i = 0; i < commits.length; i++) {
    const c = commits[i];
    const day = new Date(c.date).toDateString();
    if (day !== prevDay) {
      if (y + MARK > top && y < h) {
        const lx = write(dayLabel(c.date), 4, y + 2, C.day) + 4;
        ink(...C.rule).line(lx, y + 6, w - 4, y + 6);
      }
      y += MARK;
      prevDay = day;
    }
    if (y + ROW > top && y < h - bottom) {
      rows.push({ y, commit: c });
      if (i % 2 === 0) ink(...C.stripe).box(0, y, w, ROW);
      if (glowing && c.fullSha === freshSha) ink(120, 255, 140, 40 + 30 * sin(frame * 0.2)).box(0, y, w, ROW);
      const ty = y + 2;
      let x = write(c.sha, 4, ty, hashColor(c.sha)) + 4;
      if (c.merge) x = write("⊕", x, ty, [190, 150, 220]) + 3;
      const ago = timeAgo(c.date);
      write(ago, x + timeW - width(ago), ty, C.time);
      x += timeW + 4;
      // Each letter of the handle in its own color.
      let hx = x;
      for (let k = 0; k < c.handle.length; k++) hx = write(c.handle[k], hx, ty, handleInk(c.handle, k));
      x += handleW + 5;

      // Changes: right-aligned "+12 -3" over a split bar that grows with the log of the change.
      const showStats = w >= 160;
      const right = w - 6;
      const msgEnd = showStats ? right - statW - 4 : right;
      if (showStats) {
        const add = "+" + short(c.additions);
        const del = "-" + short(c.deletions);
        write(del, right - width(del), ty, c.deletions ? C.del : C.time);
        write(add, right - delW - 3 - width(add), ty, c.additions ? C.add : C.time);
        const total = c.additions + c.deletions;
        if (total) {
          const len = min(statW, max(2, floor(log2(total + 1) * 2.4)));
          const gw = Math.round(len * (c.additions / total));
          ink(...C.add, 170).box(right - len, y + ROW - 1, gw, 1);
          ink(...C.del, 170).box(right - len + gw, y + ROW - 1, len - gw, 1);
        }
      }

      // The message, ticking sideways when it's longer than its room.
      const room = msgEnd - x;
      if (room > 8) {
        let parts = parsed.get(c.message);
        if (!parts) parsed.set(c.message, (parts = runs(c.message)));
        const full = parts.reduce((sum, [s]) => sum + width(s), 0);
        let offset = 0;
        let copies = [0];
        if (full > room) {
          // Rest on the start, then slide one lap, like the prompt's badge.
          const lap = full + 24;
          const t = now % (TICK_PAUSE + lap * TICK_MS);
          offset = max(0, floor((t - TICK_PAUSE) / TICK_MS));
          copies = [0, lap];
        }
        const my = max(top, y);
        mask({ x, y: my, width: room, height: min(y + ROW, top + viewHeight) - my });
        for (const start of copies) {
          let cx = x + start - offset;
          for (const [s, color] of parts) {
            const sw = width(s);
            if (cx > x + room) break;
            if (cx + sw > x && s.trim()) write(s, cx, ty, color);
            cx += sw;
          }
        }
        mask(view);
      }
    }
    y += ROW;
  }

  contentHeight = y + scroll - top + (loadingMore ? ROW : 0);
  if (loadingMore) write("loading more" + ".".repeat(floor(frame / 10) % 4), 4, y + 2, C.time);

  unmask();

  // Scroll thumb.
  if (contentHeight > viewHeight) {
    const thumb = max(8, floor((viewHeight / contentHeight) * viewHeight));
    const ratio = min(1, max(0, scroll / max(1, maxScroll())));
    ink(140, 120, 220, 160).box(w - 2, top + floor(ratio * (viewHeight - thumb)), 2, thumb);
  }

  paintChrome($, w, h, write);
  needsPaint(); // Tickers and times keep moving.
}

function paintChrome($, w, h, write) {
  $.ink(...C.rule).line(0, top - 1, w, top - 1);
  tangledBtn.paint($, TANGLED, TANGLED_HOT);
  githubBtn.paint($, GITHUB, GITHUB_HOT);
  paintHash($);
  const since = lastFetch ? floor((Date.now() - lastFetch) / 1000) : 0;
  const when = refreshing ? "checking" : `${since}s ago`;
  write(`${commits.length}${hasMore ? "+" : ""} changes · ${when}`, 4, h - bottom + 2, C.status);
}

// Same badge as the prompt's top-right, so the two pieces flip back and forth.
function paintHash($) {
  const { screen, system, ui, text } = $;
  const info = system?.update?.versionInfo;
  const hash = info?.running || info?.deployed;
  if (!hash) {
    hashBtn = null;
    return;
  }
  const pos = { center: "x", y: 6, screen };
  if (!hashBtn) hashBtn = new ui.TextButtonSmall(hash, pos);
  else hashBtn.reposition(pos, hash);
  const box = hashBtn.btn.box;
  box.w = text.box(hash, undefined, undefined, undefined, undefined, FONT).box.width + 4;
  box.x = screen.width - box.w - 6;

  const stale = system.update.ready;
  const hot = hashBtn.btn.over || hashBtn.btn.down;
  const blink = stale ? 0.5 + 0.5 * sin(frame * 0.18) : 0;
  const fill = stale
    ? [80 + 40 * blink, 45 + 20 * blink, 10, hot ? 210 : 180]
    : hot ? [35, 42, 50, 160] : [20, 25, 30, 128];
  const outline = stale
    ? [200 + 40 * blink, 110 + 40 * blink, 20, 230]
    : hot ? [70, 84, 100, 180] : [40, 50, 60, 128];
  const scheme = [fill, outline, stale ? min(255, 200 + 60 * blink) : 255, fill];
  hashBtn.paint($, scheme, scheme, scheme, scheme);
}

// 🎪

function act({ event: e, jump, system, store }) {
  // Flip back to the prompt's curtain; a stale build reloads here first.
  hashBtn?.btn.act(e, () => {
    if (system?.update?.ready) system.update.reload();
    else {
      store["prompt:splash"] = true;
      jump("prompt");
    }
  });
  tangledBtn?.act(e, () => jump(`out:${TANGLED_URL}`));
  githubBtn?.act(e, () => jump(`out:${GITHUB_URL}`));

  if (e.is("touch") && e.y >= top && e.y < top + viewHeight) {
    flinging = false;
    velocity = 0;
    dragging = false;
    pressAt = { x: e.x, y: e.y };
  }

  if (e.is("draw") && pressAt) {
    if (abs(e.x - pressAt.x) > 4 || abs(e.y - pressAt.y) > 4) dragging = true;
    velocity = velocity * 0.4 - e.delta.y * 0.6;
    scroll -= e.delta.y;
    boundSoft();
  }

  if (e.is("lift") && pressAt) {
    if (scroll <= -PULL && !refreshing) fetchCommits(1, store);
    if (dragging || scroll < 0 || scroll > maxScroll()) flinging = true;
    else {
      // A tap on a row opens that commit on Tangled.
      const row = rows.find((r) => e.y >= r.y && e.y < r.y + ROW);
      if (row) jump(`out:${TANGLED_URL}/commit/${row.commit.fullSha}`);
    }
    pressAt = null;
    dragging = false;
  }

  const step = (n) => {
    flinging = false;
    scroll = max(0, min(maxScroll(), scroll + n));
  };
  if (e.is("scroll")) step(e.y);
  if (e.is("keyboard:down:arrowdown")) step(ROW);
  if (e.is("keyboard:down:arrowup")) step(-ROW);
  if (e.is("keyboard:down:pagedown") || e.is("keyboard:down:space")) step(viewHeight - ROW);
  if (e.is("keyboard:down:pageup")) step(-(viewHeight - ROW));
  if (e.is("keyboard:down:home")) step(-scroll);
  if (e.is("keyboard:down:end")) step(maxScroll());

  // Back to a focused prompt.
  if (e.is("keyboard:down:escape") || e.is("keyboard:down:backspace")) {
    jump("prompt");
  }
}

// 🧮

function sim({ store }) {
  if (flinging) {
    const edge = maxScroll();
    if (scroll < 0 || scroll > edge) {
      // Spring back to the edge, landing on it rather than crossing.
      const target = scroll < 0 ? 0 : edge;
      const displacement = scroll - target;
      velocity -= displacement * STIFFNESS;
      velocity *= DAMPING;
      scroll += velocity;
      const crossed = Math.sign(scroll - target) !== Math.sign(displacement);
      if (crossed || (abs(displacement) < 0.5 && abs(velocity) < MIN_VELOCITY)) {
        scroll = target;
        velocity = 0;
        flinging = false;
      }
    } else {
      velocity *= FRICTION;
      scroll += velocity;
      if (scroll < 0 || scroll > edge) velocity *= 0.5;
      if (abs(velocity) < MIN_VELOCITY) {
        velocity = 0;
        flinging = false;
      }
    }
  }
  if (hasMore && !loadingMore && !error && commits.length && scroll > maxScroll() - viewHeight) {
    fetchCommits(page + 1, store);
  }
}

function leave() {
  clearInterval(pollTimer);
  pollTimer = null;
}

function meta() {
  return {
    title: "Changes",
    desc: "Live commit feed for aesthetic.computer/core.",
  };
}

export { boot, paint, act, sim, leave, meta };
