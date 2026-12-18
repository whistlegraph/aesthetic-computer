// Profile, 2026.10.30
// @handle pages: the corner label is the handle, wearing its colors; under it
// the mood, the numbers, then the media you scroll through.
// MIMEs is the default tab — everything this handle has made that mime can
// comment on. The other tabs are one kind each.

const SMALL = "MatrixChunky8";
const TOP = 22; // under the corner label
const PAD = 6;
const GAP = 1;
const TABS = [
  ["mime", "MIMEs"], ["painting", "paintings"], ["piece", "pieces"],
  ["kidlisp", "kidlisp"], ["tape", "tapes"], ["whistlegraph", "whistlegraphs"],
];
const KIND_COLOR = {
  mime: [235, 235, 225], painting: [100, 200, 255], piece: [255, 160, 200],
  kidlisp: [120, 255, 120], tape: [255, 200, 80], whistlegraph: [200, 160, 255],
};
const SACK_COLOR = [255, 170, 90];
const ORIGIN = typeof location !== "undefined" && /^https?:$/.test(location.protocol)
  ? location.origin : "https://aesthetic.computer";
const { floor, round, max, min, abs } = Math;

let net, hud, visiting, card, cardError, tab, feeds, images, bg;
let scroll = 0; // <= 0, 0 = top
let drag; // { moved } while a finger is down
let hits = []; // tap targets from the last paint: { x, y, w, h, go }
let contentH = 0;
let noprofileAction, noprofileBtn;
let ask; // the open tile's choices: { label, color, text, btns: [{ label, go, tone }] }

export function meta({ piece }) {
  return { title: `${piece} - aesthetic.computer`, desc: `Profile for ${piece}.` };
}

export function boot({ params, handle, user, net: n, hud: h, store }) {
  net = n; hud = h;
  visiting = normalize(params[0] || handle());
  card = cardError = drag = ask = undefined;
  tab = "mime"; feeds = {}; images = {}; hits = []; scroll = 0; bg = [16, 26, 22];
  if (!visiting) {
    const canChoose = user?.email_verified || user?.sub?.startsWith("oauth2|bluesky|");
    noprofileAction = user ? canChoose ? "handle" : "email" : "imnew";
    return;
  }
  net.rewrite(visiting);
  loadCard();
  loadFeed(tab);
}

export function paint({ api, wipe, ink, screen, paste, text, pen, ui }) {
  wipe(...bg);
  hits = [];
  if (!visiting) return paintNoProfile({ api, ink, ui });
  const W = screen.width;
  let y = TOP + scroll;

  // Mood as the bio line.
  const mood = card?.mood?.text?.replace(/\s+/g, " ").trim();
  if (mood) {
    const bounds = W - PAD * 2;
    const h = text.box(mood, { x: PAD, y }, bounds, 1, true)?.box?.height || 10;
    ink(190).write(mood, { x: PAD, y }, undefined, bounds, true);
    y += min(h, 32) + 4;
  } else if (!card && !cardError) {
    ink(90).write("fetching...", { x: PAD, y });
    y += 12;
  } else if (cardError) {
    ink(255, 120, 120).write(cardError, { x: PAD, y }, undefined, W - PAD * 2, true);
    y += 12;
  }

  // The numbers double as tabs: count on top, kind below, active one underlined.
  const shown = TABS.filter(([k]) => k === "mime" || k === tab || card?.counts?.[k] > 0);
  let x = PAD, rowTop = y, rowH = 0;
  for (const [k, label] of shown) {
    const n = card?.counts?.[k];
    const num = n === undefined ? "-" : compact(n);
    const w = max(text.width(num), text.width(label, SMALL)) + 8;
    if (x + w > W - PAD && x > PAD) { x = PAD; rowTop += 22; }
    const on = k === tab, col = KIND_COLOR[k];
    ink(on ? 255 : 170).write(num, { x: x + 2, y: rowTop });
    ink(on ? col : 120).write(label, { x: x + 2, y: rowTop + 11 }, undefined, undefined, false, SMALL);
    if (on) ink(col).box(x, rowTop + 19, w - 4, 1);
    hits.push({ x, y: rowTop, w, h: 22, go: () => switchTab(k) });
    x += w; rowH = rowTop + 22 - y;
  }
  // What this handle keeps in sacks, at the end of the row. Not a tab: the
  // files are reached by a sack's own link.
  if (card?.storage?.bytes > 0) {
    const num = bytes(card.storage.bytes), label = card.storage.sacks === 1 ? "in 1 sack" : `in ${compact(card.storage.sacks)} sacks`;
    const w = max(text.width(num), text.width(label, SMALL)) + 8;
    if (x + w > W - PAD && x > PAD) { x = PAD; rowTop += 22; }
    ink(170).write(num, { x: x + 2, y: rowTop });
    ink(SACK_COLOR).write(label, { x: x + 2, y: rowTop + 11 }, undefined, undefined, false, SMALL);
    hits.push({ x, y: rowTop, w, h: 22, go: (jump) => jump("sack") });
    rowH = rowTop + 22 - y;
  }
  y += rowH + 2;
  ink(bg[0] + 30, bg[1] + 30, bg[2] + 30).box(0, y, W, 1);
  y += GAP + 1;

  // The grid.
  const feed = feeds[tab];
  const cols = clamp(floor(W / 64), 2, 8);
  const tile = floor((W - (cols - 1) * GAP) / cols);
  const left = floor((W - (cols * tile + (cols - 1) * GAP)) / 2);
  const posts = feed?.posts || [];
  const rows = Math.ceil(posts.length / cols);
  for (let r = 0; r < rows; r++) {
    const ty = y + r * (tile + GAP);
    if (ty + tile < 0 || ty > screen.height) continue;
    for (let c = 0; c < cols; c++) {
      const post = posts[r * cols + c];
      if (!post) break;
      paintTile({ ink, paste, text, pen }, post, left + c * (tile + GAP), ty, tile);
    }
  }
  y += rows * (tile + GAP);

  // Footer line: loading, empty, error, or more to fetch.
  const nearEnd = y - screen.height < tile * 2;
  if (feed?.hasMore && !feed.loading && !feed.error && nearEnd) loadFeed(tab);
  let foot;
  if (feed?.error) foot = [feed.error + " - tap to retry", [255, 120, 120], () => loadFeed(tab)];
  else if (feed?.loading || !feed) foot = ["loading...", 110];
  else if (posts.length === 0) foot = [tab === "mime" ? "nothing on mime yet" : `no ${TABS.find(([k]) => k === tab)[1]} yet`, 110];
  if (foot) {
    ink(foot[1]).write(foot[0], { x: PAD, y: y + 6 }, undefined, W - PAD * 2, true);
    if (foot[2]) hits.push({ x: 0, y: y, w: W, h: 20, go: foot[2] });
    y += 20;
  }
  contentH = y - scroll - TOP + TOP + PAD;
  if (ask) paintAsk({ ink, screen, text, pen, paste });
}

// A tapped tile asks before it goes anywhere, as a link in chat does.
const TONES = {
  yes: [[40, 90, 40], [70, 130, 70], [150, 220, 150]],
  alt: [[0, 90, 105], [120, 255, 255], [170, 240, 240]],
  no: [[90, 35, 35], [130, 60, 60], [220, 150, 150]],
};
function paintAsk({ ink, screen, text, pen, paste }) {
  hits = [];
  ink(20, 15, 30, 230).box(0, 0, screen.width, screen.height);
  // The media sits on top, as large as the screen leaves room for: a lightbox
  // with the choices under it.
  const w = min(screen.width - 24, 180), foot = 58;
  const img = image(ask.post);
  const room = min(w - 12, screen.height - 24 - foot - 6);
  const scale = img?.width && room >= 24 ? min(room / img.width, room / img.height) : 0;
  const iw = scale ? max(1, round(img.width * scale)) : 0, ih = scale ? max(1, round(img.height * scale)) : 0;
  const top = ih ? ih + 6 : 0, h = foot + top;
  const x = floor((screen.width - w) / 2), y0 = floor((screen.height - h) / 2), y = y0 + top;
  ink(35, 30, 50).box(x, y0, w, h);
  ink(45, 40, 65).box(x + 1, y0 + 1, w - 2, h - 2);
  ink(80, 70, 110).box(x, y0, w, h, "outline");
  ink(100, 90, 140).box(x + 1, y0, w - 2, 1);
  if (ih) {
    const ix = x + floor((w - iw) / 2);
    ink(20, 15, 30).box(ix, y0 + 6, iw, ih);
    paste(img.frames ? img.frames[frameAt(img)] : img, ix, y0 + 6, { scale });
  }
  ink(ask.color).write(ask.label, { x: x + 6, y: y + 4 }, undefined, undefined, false, SMALL);
  const fits = floor((w - 12) / 6);
  ink(255).write(ask.text.length > fits ? ask.text.slice(0, fits - 1) + "…" : ask.text, { x: x + 6, y: y + 16 });
  const n = ask.btns.length, bw = 40, bh = 14, gap = n > 2 ? 6 : 12;
  let bx = x + floor((w - (bw * n + gap * (n - 1))) / 2);
  const by = y + foot - bh - 6;
  for (const b of ask.btns) {
    b.box = { x: bx, y: by, w: bw, h: bh };
    const over = pen && inside(pen, b.box);
    const [fill, edge, word] = TONES[b.tone].map((c) => over ? c.map((v) => min(255, round(v * 1.4))) : c);
    ink(fill).box(bx, by, bw, bh);
    ink(edge).box(bx, by, bw, bh, "outline");
    ink(word).write(b.label, { x: bx + floor((bw - text.width(b.label, SMALL)) / 2), y: by + 3 }, undefined, undefined, false, SMALL);
    bx += bw + gap;
  }
}
const inside = (p, b) => p.x >= b.x && p.x < b.x + b.w && p.y >= b.y && p.y < b.y + b.h;

function paintTile({ ink, paste, text, pen }, post, x, y, s) {
  const kind = post.media?.kind || "mime";
  const col = KIND_COLOR[kind];
  const img = image(post);
  ink(bg[0] + 12, bg[1] + 12, bg[2] + 14).box(x, y, s, s);
  if (img && img.width) {
    const frame = img.frames ? img.frames[frameAt(img)] : img;
    const scale = min(s / img.width, s / img.height);
    const w = max(1, round(img.width * scale)), h = max(1, round(img.height * scale));
    paste(frame, x + floor((s - w) / 2), y + floor((s - h) / 2), { scale });
  } else {
    // Code and words wear the kind's color.
    ink(col[0], col[1], col[2], img === null ? 40 : 18).box(x, y, s, s);
    ink(col).write(tileLabel(post, kind), { x: x + 3, y: y + 3 }, undefined, s - 5, true, SMALL);
  }
  if (post.replies > 0) {
    const n = compact(post.replies), w = text.width(n, SMALL) + 5;
    ink(0, 0, 0, 170).box(x + s - w - 1, y + s - 10, w, 9);
    ink(255).write(n, { x: x + s - w + 2, y: y + s - 9 }, undefined, undefined, false, SMALL);
  }
  if (pen && pen.x >= x && pen.x < x + s && pen.y >= y && pen.y < y + s) ink(col).box(x, y, s, s, "outline");
  hits.push({ x, y, w: s, h: s, go: open(post) });
}

function paintNoProfile({ api, ink, ui }) {
  const label = { handle: "Create a handle", email: "Verify your email", imnew: "Log in or sign up" }[noprofileAction];
  ink(200).write("No profile to show.", { x: PAD, y: TOP });
  noprofileBtn ||= new ui.TextButton(label, { x: PAD, y: TOP + 16 });
  noprofileBtn.paint(api);
}

export function act({ event: e, jump, store, user, screen }) {
  if (!visiting) {
    if (e.is("reframed")) noprofileBtn = undefined;
    noprofileBtn?.act(e, () => {
      if (noprofileAction === "handle") jump("prompt~handle");
      else if (noprofileAction === "email") jump("prompt~email~" + user?.email);
      else { store["prompt:splash"] = true; jump("prompt"); }
    });
    return;
  }
  if (ask) {
    drag = undefined;
    if (e.is("lift")) {
      const btn = ask.btns.find((b) => b.box && inside(e, b.box));
      ask = undefined; // a tap off the buttons closes it
      btn?.go?.(jump);
    }
    return;
  }
  if (e.is("touch")) drag = { moved: 0 };
  if (e.is("draw") && drag) {
    scroll += e.delta?.y || 0;
    drag.moved += abs(e.delta?.y || 0) + abs(e.delta?.x || 0);
    clampScroll(screen);
  }
  if (e.is("lift")) {
    if (drag && drag.moved < 4) hits.find((h) => e.x >= h.x && e.x < h.x + h.w && e.y >= h.y && e.y < h.y + h.h)?.go(jump);
    drag = undefined;
  }
  if (e.is("scroll")) { scroll -= e.y || 0; clampScroll(screen); }
  if (e.is("keyboard:down:arrowdown")) { scroll -= 24; clampScroll(screen); }
  if (e.is("keyboard:down:arrowup")) { scroll += 24; clampScroll(screen); }
  if (e.is("keyboard:down:pagedown") || e.is("keyboard:down:space")) { scroll -= screen.height - 20; clampScroll(screen); }
  if (e.is("keyboard:down:pageup")) { scroll += screen.height - 20; clampScroll(screen); }
  if (e.is("keyboard:down:r")) { feeds[tab] = undefined; loadCard(); loadFeed(tab); }
  if (e.is("reframed")) clampScroll(screen);
}

export function leave() { net = undefined; }

function clampScroll(screen) {
  const minScroll = min(0, screen.height - contentH);
  if (scroll > 0) scroll = 0;
  if (scroll < minScroll) scroll = minScroll;
}

function switchTab(k) {
  if (k === tab) return;
  tab = k;
  if (!feeds[k]) loadFeed(k);
}

// Where a tap goes: a tile asks first, then opens the thing itself here.
// The mime thread, where the comments are, is the second choice; it is the
// only one for a post that is words or a file and nothing on AC.
function open(post) {
  return () => {
    const m = post.media, code = m?.code;
    const thread = (jump) => jump("out:https://mime.ac/" + encodeURIComponent(post.code));
    const to = (path) => (jump) => jump(path);
    const [label, text, go] =
      m?.kind === "painting" && code ? ["View painting?", "#" + code, to("painting~" + code)]
      : m?.kind === "kidlisp" && code ? ["Run code?", "$" + code, to("$" + code)]
      : m?.kind === "tape" && code ? ["Play tape?", "!" + code, to("!" + code)]
      : m?.kind === "piece" && m.url ? ["Run?", tileLabel(post, "piece"), to(new URL(m.url).pathname.slice(1))]
      : m?.kind === "whistlegraph" && (m.tokenUrl || m.url) ? ["Open URL?", m.title || "whistlegraph", to("out:" + (m.tokenUrl || m.url))]
      : ["Open URL?", "mime.ac/" + post.code, thread];
    const btns = [{ label: "open", go, tone: "yes" }];
    if (go !== thread) btns.push({ label: "thread", go: thread, tone: "alt" });
    btns.push({ label: "no", tone: "no" });
    ask = { post, label, color: KIND_COLOR[m?.kind] || KIND_COLOR.mime, text, btns };
  };
}

function tileLabel(post, kind) {
  const m = post.media;
  if (kind === "kidlisp") return "$" + (m.code || "");
  if (kind === "tape") return "!" + (m.code || "");
  if (kind === "piece") return m.url ? decodeURIComponent(m.url.split("/").pop()) : m.code || "piece";
  if (kind === "whistlegraph") return m.title || "whistlegraph";
  if (kind === "painting") return "#" + (m.code || "");
  return post.text?.trim() || post.file?.name || post.code;
}

// Lazy, by visibility: a tile asks for its image the first time it paints.
// KidLisp and piece posters are the oven's animated webps; every frame comes
// over so the grid can move. Everything else is one bitmap.
function image(post) {
  const key = post.code;
  if (key in images) return images[key] === "loading" ? undefined : images[key];
  if (Object.keys(images).length > 90) for (const old of Object.keys(images).slice(0, 30)) delete images[old];
  // Paintings go by short code: that route resolves legacy storage folders.
  const m = post.media;
  // KidLisp has no stored poster: the oven renders one by code. A tile asks
  // for the piece at its own 128 pixels, 30 frames, drawn without a browser:
  // ~15 KB where the shared 512 poster was up to 6.5 MB.
  const grab = m?.kind === "kidlisp" && m.code
    ? `https://oven.aesthetic.computer/grab/webp/128/128/${encodeURIComponent("$" + m.code)}?duration=4000&cacheKey=tile30` : null;
  const url = m?.kind === "painting" && m.code ? `/media/paintings/${m.code}.png`
    : grab || post.file?.poster || (post.file?.type?.startsWith("image/") ? post.file.url : null);
  if (!url || !net) return (images[key] = null);
  images[key] = "loading";
  const href = new URL(url, ORIGIN).href;
  const still = () => net.preload({ path: href, extension: "png" }).then((got) => { images[key] = got?.img || got || null; });
  const animated = grab || (m?.kind === "piece" && post.file?.poster)
    ? queued(() => net.preloadAnimatedWebp(href, TILE_WEBP)).then((got) => {
      if (!got?.frames?.length) throw new Error("no frames");
      const frames = got.frames.map((f) => ({ width: got.width, height: got.height, pixels: f.pixels }));
      const ends = [];
      let total = 0;
      for (const f of got.frames) ends.push(total += f.duration || 125);
      images[key] = got.frameCount > 1 ? { width: got.width, height: got.height, frames, ends, total } : frames[0];
    }).catch(still)
    : still();
  animated.catch((err) => { images[key] = null; console.warn("profile: image failed", url, err?.message || err); });
  return undefined;
}

// Posters are decoded at tile size, a few at a time: the oven's are 512²
// and 90 frames, ~94 MB each when decoded whole, and a first screen asks
// for a dozen at once.
const TILE_WEBP = { size: 128, frames: 30 };
const DECODES = 3;
let decoding = 0;
const waiting = [];
function queued(job) {
  return new Promise((resolve, reject) => {
    waiting.push(() => {
      decoding += 1;
      Promise.resolve().then(job).then(resolve, reject).finally(() => {
        decoding -= 1;
        waiting.shift()?.();
      });
    });
    if (decoding < DECODES) waiting.shift()();
  });
}

function frameAt(anim) {
  const t = Date.now() % anim.total;
  let i = 0;
  while (i < anim.ends.length - 1 && anim.ends[i] <= t) i++;
  return i;
}

async function loadCard() {
  cardError = undefined;
  try {
    card = await json(`/api/profile-card?handle=${encodeURIComponent(visiting)}`);
    // The handle is written once: the corner label, one color per character.
    const name = card.handle || visiting;
    hud.label([...name].map((ch, i) => {
      const c = card.colors?.[i];
      return c ? `\\${c.r},${c.g},${c.b}\\${ch}` : `\\235,235,235\\${ch}`;
    }).join(""), undefined, undefined, name);
    const cs = (card.colors || []).filter(Boolean);
    if (cs.length) {
      const avg = ["r", "g", "b"].map((k) => cs.reduce((a, c) => a + c[k], 0) / cs.length);
      bg = avg.map((v) => round(10 + v * 0.1));
    }
  } catch (err) {
    cardError = reason(err);
  }
}

async function loadFeed(k) {
  const feed = (feeds[k] ||= { posts: [], page: 0, hasMore: true });
  if (feed.loading) return;
  feed.loading = true; feed.error = undefined;
  try {
    const got = await json(`/api/profile-card?handle=${encodeURIComponent(visiting)}&kind=${k}&page=${feed.page}`);
    if (feeds[k] !== feed) return;
    feed.posts.push(...got.posts);
    feed.hasMore = got.hasMore;
    feed.page += 1;
  } catch (err) {
    feed.error = reason(err);
  } finally {
    feed.loading = false;
  }
}

async function json(path) {
  const res = await fetch(new URL(path, ORIGIN), { signal: AbortSignal.timeout(25000) });
  if (!res.ok) throw new Error(res.status === 404 ? "no such profile" : "profile unavailable");
  return res.json();
}

function reason(err) {
  return err?.name === "TimeoutError" ? "slow network" : err?.message || "profile unavailable";
}

const normalize = (v) => {
  const h = String(v || "").replace(/^@/, "").toLowerCase();
  return /^[a-z0-9][a-z0-9_.-]{0,63}$/.test(h) ? "@" + h : null;
};
const clamp = (v, lo, hi) => max(lo, min(hi, v));
// 1.9 GB, 124 MB, 12 KB: three figures at most.
const bytes = (n) => {
  const units = ["B", "KB", "MB", "GB", "TB"];
  let u = 0;
  while (n >= 1000 && u < units.length - 1) { n /= 1000; u++; }
  return (n >= 100 || u === 0 ? round(n) : n.toFixed(1).replace(/\.0$/, "")) + " " + units[u];
};
const compact = (n) => n >= 1e6 ? (n / 1e6).toFixed(1).replace(/\.0$/, "") + "m"
  : n >= 1e4 ? round(n / 1e3) + "k" : n >= 1e3 ? (n / 1e3).toFixed(1).replace(/\.0$/, "") + "k" : String(n);
