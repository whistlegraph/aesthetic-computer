// $, 2025.8.29.15.30 — Recent KidLisp programs with a live preview.

const ROW = 24;
const FONT = "MatrixChunky8";
const WIDTH = 320, HEIGHT = 180;
let entries = [];
let feedStatus;
let selection;
let worker, frame, spare, pending;
let previewError;
let scroll = 0;
const gestures = new Map();
let feedRequest;

function stopPreview() {
  worker?.terminate();
  worker = frame = spare = selection = undefined;
  previewError = pending = false;
}

function select(entry, hud) {
  if (selection === entry) return;
  stopPreview();
  selection = entry;
  hud.label(`$${entry.code}`, "cyan");
  try {
    const url = new URL("/aesthetic.computer/lib/kidlisp-preview-worker.mjs", self.location.origin);
    const active = new Worker(url, { type: "module" });
    worker = active;
    function fail(error) {
      if (worker !== active) return;
      console.warn(`Preview $${entry.code}`, error);
      active.terminate();
      worker = frame = spare = undefined;
      previewError = true;
    }
    active.onerror = event => fail(event.message);
    active.onmessage = ({ data }) => {
      if (worker !== active) return;
      if (data.error) return fail(data.error);
      // KidLisp also posts diagnostics and first-frame notifications.
      if (!(data instanceof Uint8ClampedArray)) return;
      spare = frame?.pixels;
      frame = { width: WIDTH, height: HEIGHT, pixels: data };
      pending = false;
    };
    pending = true;
    active.postMessage({ code: entry.code, source: entry.source, width: WIDTH, height: HEIGHT });
  } catch (error) {
    stopPreview();
    selection = entry;
    previewError = true;
    console.warn(`Preview $${entry.code}`, error);
  }
}

function boot({ params, hud }) {
  leave();
  entries = [];
  scroll = 0;
  feedStatus = "Retrieving codes...";
  const request = new AbortController();
  feedRequest = request;
  const limit = parseInt(params[0], 10) || 100;
  fetch(`/api/store-kidlisp?recent=true&limit=${limit}`, { signal: request.signal })
    .then(async response => {
      if (!response.ok) throw Error(response.statusText);
      const { recent } = await response.json();
      if (request.signal.aborted) return;
      entries = recent.filter(entry => entry?.code);
      feedStatus = entries.length ? "" : "No recent codes found";
      if (entries.length) select(entries[0], hud);
    })
    .catch(() => {
      if (!request.signal.aborted) feedStatus = "Failed to load codes";
    });
}

function layout(screen) {
  const height = Math.min(Math.floor(screen.height / 2), Math.round(screen.width * HEIGHT / WIDTH));
  const width = Math.min(screen.width, Math.round(height * WIDTH / HEIGHT));
  return { x: Math.floor((screen.width - width) / 2), width, height, listY: height + 1 };
}

function boundScroll(screen, listY) {
  const max = Math.max(0, entries.length * ROW - (screen.height - listY));
  scroll = Math.min(max, Math.max(0, scroll));
  return max;
}

function paint({ screen, wipe, ink, paste, mask, unmask }) {
  wipe(8, 8, 12);
  if (feedStatus) {
    ink("gray").write(feedStatus, { center: "xy" });
    return;
  }

  const { x, width, height, listY } = layout(screen);
  if (frame && width && height) {
    paste(frame, x, 0, width / WIDTH);
    if (worker && !pending) {
      pending = true;
      worker.postMessage({ output: spare }, spare ? [spare.buffer] : []);
      spare = undefined;
    }
  } else {
    ink(previewError ? "red" : "gray").write(previewError ? "Preview unavailable" : "Loading preview...",
      { x: screen.width / 2, y: height / 2, center: "xy" });
  }
  ink(64).line(0, height, screen.width - 1, height);

  const listHeight = screen.height - listY;
  const max = boundScroll(screen, listY);
  mask({ x: 0, y: listY, width: screen.width, height: listHeight });
  const first = Math.floor(scroll / ROW);
  for (let i = first; i < entries.length; i++) {
    const y = listY + i * ROW - Math.floor(scroll);
    if (y >= screen.height) break;
    const entry = entries[i], selected = entry === selection;
    if (selected) ink(32, 32, 48).box(0, y, screen.width, ROW);
    else if (i % 2) ink(12, 12, 16).box(0, y, screen.width, ROW);
    ink(selected ? "white" : "cyan").write(`$${entry.code}`, { x: 4, y: y + 2 }, undefined, undefined, false, FONT);
    ink(selected ? 200 : 120).write(`by ${entry.handle || "anon"}  ${entry.hits || 0} hits`,
      { x: 4, y: y + 14 }, undefined, undefined, false, FONT);
    if (screen.width > 354 && entry.preview) {
      ink(100).write(entry.preview.replace(/\s+/g, " ").trim().slice(0, 30), { x: screen.width - 150, y: y + 14 }, undefined, undefined, false, FONT);
    }
  }
  if (max > 0) {
    const thumb = Math.max(1, Math.min(listHeight, Math.max(8, Math.floor(listHeight ** 2 / (entries.length * ROW)))));
    ink(32, 32, 32).box(screen.width - 4, listY, 4, listHeight);
    ink("white").box(screen.width - 4, listY + Math.round((listHeight - thumb) * scroll / max), 4, thumb);
  }
  unmask();
}

function act({ event, screen, hud, sound }) {
  if (!entries.length) return;
  const { x, width, height, listY } = layout(screen);
  if (event.is("scroll")) {
    scroll += event.y * 2;
    boundScroll(screen, listY);
    return;
  }
  if (event.is("touch")) {
    gestures.delete(event.pointer);
    if (event.y >= listY) gestures.set(event.pointer, { area: "list", startY: event.y });
    else if (frame && event.x >= x && event.x < x + width && event.y < height) {
      gestures.set(event.pointer, { area: "preview", worker });
    }
  }
  const gesture = gestures.get(event.pointer);
  if (!gesture) return;
  if (gesture.area === "preview") {
    const name = ["touch", "draw", "lift"].find(type => event.is(type));
    if (name && gesture.worker === worker && worker) worker.postMessage({ point: [name, (event.x - x) * WIDTH / width,
      event.y * HEIGHT / height, event.pointer, event.device] });
  } else if (event.is("draw")) {
    if (Math.abs(event.y - gesture.startY) > 2) gesture.dragged = true;
    scroll -= event.delta.y;
    boundScroll(screen, listY);
  } else if (event.is("lift") && !gesture.dragged && event.y >= listY) {
    const entry = entries[Math.floor((event.y - listY + scroll) / ROW)];
    if (entry) {
      select(entry, hud);
      sound?.synth({ type: "triangle", tone: 800, duration: 0.12 });
    }
  }
  if (event.is("lift")) gestures.delete(event.pointer);
}

function leave() {
  feedRequest?.abort();
  gestures.clear();
  stopPreview();
}

function meta() {
  return { title: "KidLisp Feed", desc: "Browse recent KidLisp codes with a live preview." };
}

function preview({ wipe }) {
  wipe("black").ink("cyan").write("$", { center: "xy", size: 4 });
}

export { boot, paint, act, leave, meta, preview };
