// Music, 2026.12.06
// Plays the /pop catalog for you: one track fills the screen with its cover,
// and the next one follows by itself, in shuffled order, around and around.
// `music slug` starts on that track. Tap = play/pause; `<<` `>>`, a sideways
// swipe or the arrow keys change track; drag the bar to scrub.
// Audio streams over `stream:*` (see disks/pop/README.md for why).

const { floor, round, min, max, abs, random } = Math;

const CATALOG = "https://pop.aesthetic.computer/releases/catalog.json";
const STREAM = "music";
const BAND = 56; // px of readout along the bottom
const BAR_ZONE = 20; // px above the bottom edge where a touch scrubs
const SWIPE = 30; // px sideways before a drag is a track change
const cream = [255, 240, 200], muted = [220, 210, 195], pink = [255, 112, 190], dark = [8, 6, 12];

let tracks = [], at = 0; // shuffled play order and the place in it
let note = "loading /pop..."; // shown when there is nothing to play
let mode = "idle"; // idle | loading | playing | paused | waiting (for a tap)
let elapsed = 0, duration = 0, stampAt = 0, heard = false, fails = 0;
let arts = {}; // slug → decoded cover, for the current track and the next
let backdrop = null, backdropKey = "";
let wave = [];
let press = null, scrubTo = null; // press = { x, y, zone: "bar" | "art" }
let prev, next, tick = 0, controller, repaint, send, net;

const current = () => tracks[at];
const moving = () => mode === "playing" || mode === "loading";

function boot($) {
  controller?.abort();
  controller = new AbortController();
  ({ needsPaint: repaint, send, net } = $);
  tracks = []; at = 0; note = "loading /pop..."; mode = "idle"; arts = {};
  backdrop = null; backdropKey = ""; wave = []; press = scrubTo = null;
  elapsed = duration = fails = tick = 0; heard = false;
  $.hud.labelBack();
  prev = new $.ui.TextButton("<<", { right: 36, bottom: 30, screen: $.screen });
  next = new $.ui.TextButton(">>", { right: 6, bottom: 30, screen: $.screen });

  const lifetime = controller, wanted = $.params?.[0];
  fetch(CATALOG, { signal: AbortSignal.any([lifetime.signal, AbortSignal.timeout(12000)]) })
    .then((response) => response.json())
    .then((data) => {
      if (lifetime.signal.aborted) return;
      const list = (data.tracks || []).filter((t) => t.slug && t.audio);
      if (!list.length) throw Error("empty catalog");
      for (let i = list.length - 1; i > 0; i--) { // shuffle
        const j = floor(random() * (i + 1));
        [list[i], list[j]] = [list[j], list[i]];
      }
      const first = list.findIndex((t) => t.slug === wanted);
      if (first > 0) list.unshift(...list.splice(first, 1));
      tracks = list; note = "";
      play(0);
    })
    .catch(() => { if (!lifetime.signal.aborted) note = "Couldn't load /pop."; })
    .finally(() => { if (!lifetime.signal.aborted) repaint(); });
}

// Start a track from its beginning. A browser that refuses sound before a
// gesture answers with `stream:error`; the piece then waits for a tap.
function play(i) {
  if (!tracks.length) return;
  at = (i + tracks.length) % tracks.length;
  const track = current();
  elapsed = 0; duration = track.duration || 0; stampAt = performance.now();
  mode = "loading"; scrubTo = null; wave = [];
  loadArt(track);
  loadArt(tracks[(at + 1) % tracks.length]);
  for (const slug in arts) if (slug !== track.slug && slug !== tracks[(at + 1) % tracks.length].slug) delete arts[slug];
  send({ type: "stream:play", content: { id: STREAM, url: track.audio, volume: 1 } });
  repaint();
}

function loadArt(track) {
  const url = track.art || track.cover;
  if (!url || arts[track.slug]) return;
  arts[track.slug] = "loading";
  net.preload(url).then((res) => {
    const img = res?.img || res;
    if (arts[track.slug] !== "loading" || !img?.width) return;
    arts[track.slug] = img;
    if (current() === track) repaint?.();
  }).catch(() => { if (arts[track.slug] === "loading") delete arts[track.slug]; });
}

function toggle() {
  if (!tracks.length) return;
  if (mode === "paused") send({ type: "stream:resume", content: { id: STREAM } });
  else if (moving()) send({ type: "stream:pause", content: { id: STREAM } });
  else play(at); // idle or waiting: a fresh stream, inside the gesture
  repaint();
}

function seek(time) {
  if (!duration || mode === "idle" || mode === "waiting") return;
  elapsed = max(0, min(duration - 0.25, time)); stampAt = performance.now();
  send({ type: "stream:seek", content: { id: STREAM, time: elapsed } });
}

// The reported time, run forward on the local clock so the bar glides.
function nowSec() {
  if (scrubTo !== null) return scrubTo;
  if (mode !== "playing") return elapsed;
  return min(duration || Infinity, elapsed + (performance.now() - stampAt) / 1000);
}

function clock(seconds) {
  const s = max(0, floor(seconds));
  return `${floor(s / 60)}:${String(s % 60).padStart(2, "0")}`;
}

const fit = (text, chars) => (text.length > chars ? text.slice(0, max(1, chars - 1)) + "~" : text);

// The cover twice, scaled once per track and screen size: dimmed and filling
// the screen, then whole and sharp in the space above the readout.
function buildBackdrop($, img, w, h) {
  return $.painting(w, h, ({ wipe, paste, ink }) => {
    wipe(...dark);
    const fill = max(w / img.width, h / img.height);
    paste(img, round((w - img.width * fill) / 2), round((h - img.height * fill) / 2), fill);
    ink(0, 0, 0, 170).box(0, 0, w, h, "fill");
    const room = max(1, h - BAND), whole = min(w / img.width, room / img.height);
    paste(img, round((w - img.width * whole) / 2), round((room - img.height * whole) / 2), whole);
  });
}

function paint($) {
  const { ink, wipe, paste, screen } = $;
  const w = screen.width, h = screen.height, track = current();
  const art = track && arts[track.slug]?.width ? arts[track.slug] : null;
  if (art) {
    const key = `${track.slug}:${w}x${h}`;
    if (backdropKey !== key) { backdrop = buildBackdrop($, art, w, h); backdropKey = key; }
    paste(backdrop, 0, 0);
  } else wipe(...dark);

  if (!track) {
    ink(...muted).write(note, { center: "xy", screen });
    return false;
  }

  ink(0, 0, 0, 150).box(0, h - BAND, w, BAND, "fill");
  prev.reposition({ right: 12 + next.width, bottom: 30, screen });
  next.reposition({ right: 6, bottom: 30, screen });
  const scheme = [[0, 0, 0, 150], [...cream, 120], cream, [0, 0, 0, 150]];
  const hover = [[...cream, 200], cream, [20, 16, 24], [...cream, 200]];
  prev.paint($, scheme, hover);
  next.paint($, scheme, hover);

  const chars = max(4, floor((prev.btn.box.x - 12) / 6));
  const by = [track.artist, track.album !== track.title && track.album].filter(Boolean).join(" · ");
  ink(...cream).write(fit(track.title, chars), { x: 6, y: h - 50 });
  ink(...muted).write(fit(by, chars), { x: 6, y: h - 38 });

  // A live waveform rides the top edge of the readout while there is sound.
  if (mode === "playing" && wave.length > 1) {
    const n = wave.length, step = max(1, floor(n / max(2, floor(w / 3))));
    let px = 0, py = h - BAND;
    for (let i = 0; i < n; i += step) {
      const x = round((i / (n - 1)) * w), y = h - BAND + round(max(-1, min(1, ((wave[i] - 128) / 128) * 1.6)) * 9);
      if (i) ink(...pink, 200).line(px, py, x, y);
      px = x; py = y;
    }
  }

  const barX = 6, barW = w - 12, barY = h - 12, t = nowSec();
  const played = duration ? max(0, min(1, t / duration)) : 0, knob = barX + round(barW * played);
  ink(0, 0, 0, 180).box(barX, barY, barW, 6, "fill");
  ink(...pink).box(barX, barY, knob - barX, 6, "fill");
  ink(...(scrubTo === null ? cream : pink)).box(knob - 1, barY - (scrubTo === null ? 1 : 6), 2, scrubTo === null ? 8 : 13, "fill");
  const state = { loading: "loading...", paused: "paused", waiting: "tap to play", idle: "tap to play" }[mode];
  const time = `${clock(t)} / ${duration ? clock(duration) : "-:--"}`;
  ink(...cream).write(state ? `${time}  ${state}` : time, { x: barX, y: h - 25 });
  return false; // sim and receive ask for the next frame
}

function act($) {
  const e = $.event, { width: w, height: h } = $.screen;
  if (e.is("reframed")) { backdropKey = ""; return repaint(); }
  if (e.is("keyboard:down:space")) return toggle();
  if (e.is("keyboard:down:arrowright")) return play(at + 1);
  if (e.is("keyboard:down:arrowleft")) return play(at - 1);
  if (!tracks.length) return;

  const pens = $.pens?.();
  prev.act(e, { push: () => play(at - 1), down: repaint, cancel: repaint }, pens);
  next.act(e, { push: () => play(at + 1), down: repaint, cancel: repaint }, pens);
  if ((e.is("touch") || e.is("draw") || e.is("lift")) && !press &&
    (prev.btn.box.contains(e) || next.btn.box.contains(e))) return repaint();

  const barTime = () => duration * max(0, min(1, (e.x - 6) / max(1, w - 12)));
  if (e.is("touch")) {
    press = { x: e.x, y: e.y, zone: e.y >= h - BAR_ZONE && duration ? "bar" : "art" };
    if (press.zone === "bar") scrubTo = barTime();
  } else if (e.is("draw") && press?.zone === "bar") {
    scrubTo = barTime();
  } else if (e.is("lift") && press) {
    const dx = e.x - press.x;
    if (press.zone === "bar") { const to = scrubTo; scrubTo = null; seek(to); }
    else if (abs(dx) >= SWIPE && abs(dx) > abs(e.y - press.y)) play(at + (dx < 0 ? 1 : -1));
    else toggle();
    press = null;
  }
  repaint();
}

function sim() {
  tick++;
  if (!moving()) return;
  if (tick % 15 === 0) send({ type: "stream:time", content: { id: STREAM } });
  if (tick % 4 === 0) { // ~30 frames a second while there is sound
    send({ type: "stream:waveform", content: { id: STREAM } });
    repaint();
  }
}

function receive({ type, content }) {
  if (content?.id !== STREAM) return;
  if (type === "stream:playing") { mode = "playing"; heard = true; fails = 0; stampAt = performance.now(); }
  if (type === "stream:paused") { elapsed = nowSec(); mode = "paused"; }
  if (type === "stream:stopped") mode = "idle";
  if (type === "stream:seeked" && Number.isFinite(content.time)) { elapsed = content.time; stampAt = performance.now(); }
  if (type === "stream:waveform-data") wave = content.data || [];
  if (type === "stream:time-data") {
    elapsed = content.currentTime || 0; stampAt = performance.now();
    if (content.duration && isFinite(content.duration)) duration = content.duration;
    if (content.ended && moving()) return play(at + 1);
  }
  if (type === "stream:error") {
    // Sound refused before a gesture: wait for a tap. A track that breaks
    // after sound has played: move on, but not through the whole catalog.
    if (heard && ++fails < 3) return play(at + 1);
    mode = "waiting";
  }
  repaint?.();
}

function leave() {
  controller?.abort();
  send?.({ type: "stream:stop", content: { id: STREAM } });
  arts = {}; backdrop = null; backdropKey = ""; tracks = [];
}

function meta() {
  return { title: "Music", desc: "Plays the /pop catalog for you, one cover at a time." };
}

export { boot, paint, act, sim, receive, leave, meta };
