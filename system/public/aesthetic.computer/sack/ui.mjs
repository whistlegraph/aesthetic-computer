import { attachNativeControlLayout } from "../lib/ui/native-control-layout.mjs";

// Main-thread controls for the Sack piece. All remote filenames are inserted as text.
const API = "/api/sack";
const PARALLEL = 3; // parts in flight per file
const TRIES = 4; // per part

const root = document.querySelector("#sack");
const mode = root?.dataset.mode || "sack";
const state = { code: root?.dataset.code || "", sack: null, mine: null, uploads: [] };
let authToken;
const get = id => root.querySelector("#sack-" + id);
const say = text => { get("status").textContent = text; };
const report = error => { get("error").textContent = error.message || String(error); };
let uploading = false;

async function token() {
  if (authToken) return authToken;
  try { authToken = window.acTOKEN || await window.auth0Client?.getTokenSilently(); }
  catch { authToken = null; }
  return authToken;
}

async function api(method, { query = "", body } = {}) {
  const auth = await token();
  const res = await fetch(API + query, {
    method,
    headers: { ...(auth ? { Authorization: `Bearer ${auth}` } : {}), ...(body ? { "Content-Type": "application/json" } : {}) },
    body: body ? JSON.stringify(body) : undefined,
  });
  const data = await res.json().catch(() => ({}));
  if (!res.ok) throw Object.assign(new Error(data.error || `sack answered ${res.status}`), { status: res.status, data });
  return data;
}

const yours = () => !!(state.sack && state.mine && state.sack.handle === state.mine.handle);
export function size(n) {
  const units = ["B", "KB", "MB", "GB", "TB"];
  let u = 0;
  while (n >= 1000 && u < units.length - 1) { n /= 1000; u++; }
  return (n >= 100 || u === 0 ? Math.round(n) : n.toFixed(1).replace(/\.0$/, "")) + " " + units[u];
}

// ── Uploading ───────────────────────────────────────────────────────────────
function putPart(url, blob, onProgress) {
  return new Promise((resolve, reject) => {
    const xhr = new XMLHttpRequest();
    xhr.open("PUT", url);
    xhr.upload.onprogress = (e) => onProgress(e.loaded);
    xhr.onload = () => xhr.status >= 200 && xhr.status < 300 ? resolve() : reject(new Error(`storage answered ${xhr.status}`));
    xhr.onerror = () => reject(new Error("connection lost"));
    xhr.send(blob);
  });
}

async function sendFile(upload, partBytes) {
  const sent = new Array(upload.parts.length).fill(0);
  const tick = () => { upload.sent = sent.reduce((a, b) => a + b, 0); showTransfers(); };
  let next = 0;
  const lane = async () => {
    while (next < upload.parts.length) {
      const n = next++;
      const blob = upload.file.slice(n * partBytes, (n + 1) * partBytes);
      for (let attempt = 1; ; attempt++) {
        try {
          await putPart(upload.parts[n], blob, (loaded) => { sent[n] = loaded; tick(); });
          sent[n] = blob.size; tick();
          break;
        } catch (error) {
          sent[n] = 0; tick();
          if (attempt >= TRIES) throw error;
          await new Promise((wait) => setTimeout(wait, attempt * 1500));
        }
      }
    }
  };
  await Promise.all(Array.from({ length: Math.min(PARALLEL, upload.parts.length) }, lane));
}

async function drop(fileList) {
  if (mode !== "sack" || uploading) return;
  uploading = true;
  setUploadAvailable();
  get("error").textContent = "";
  try { await uploadFiles(fileList); }
  catch (error) { report(error); }
  finally { uploading = false; setUploadAvailable(); }
}

async function uploadFiles(fileList) {
  const files = [...fileList].filter((file) => file.size > 0);
  if (!files.length) return;
  if (!(await token())) return say("log in to keep a sack");
  if (state.code && !yours()) return say("this sack is not yours: open `sack` to start your own");
  say("");
  const name = files.length === 1 ? files[0].name : `${files[0].name} + ${files.length - 1} more`;
  let begun;
  try {
    begun = await api("POST", { body: { action: "begin", code: state.code || undefined, name,
      files: files.map((file) => ({ name: file.name, bytes: file.size, type: file.type })) } });
  } catch (error) {
    const d = error.data;
    return say(error.status === 413 && d
      ? `not enough space: you use ${size(d.used)} of ${size(d.limit)} and this drop is ${size(d.adding)}` : error.message);
  }
  if (begun.code !== state.code) window.signal({ type: "sack:created", code: begun.code });
  state.code = begun.code;
  const batch = begun.uploads.map((upload, i) => ({ ...upload, file: files[i], sent: 0, status: "waiting" }));
  state.uploads.push(...batch);
  showTransfers();
  for (const upload of batch) {
    upload.status = "sending"; showTransfers();
    try {
      await sendFile(upload, begun.partBytes);
      upload.status = "saving"; showTransfers();
      const done = await api("POST", { body: { action: "commit", code: begun.code, ids: [upload.id] } });
      if (done.failed.includes(upload.id)) throw new Error("storage did not keep it");
      state.sack = done.sack;
      renderSack();
      state.uploads = state.uploads.filter((each) => each !== upload);
    } catch (error) {
      upload.status = "failed"; upload.error = error.message;
      report(new Error(`Upload failed for ${upload.name}: ${error.message}`));
    }
    showTransfers();
  }
  await load();
  const kept = batch.filter(up => !state.uploads.includes(up)).length;
  if (kept) say(`${kept} file${kept === 1 ? "" : "s"} uploaded.`);
}

const audio = new Audio();
let active = null;
const rows = new Map();
const transferRows = new Map();
const el = (tag, text, cls) => {
  const node = document.createElement(tag);
  if (text !== undefined) node.textContent = text;
  if (cls) node.className = cls;
  return node;
};
function button(label, cls, run) {
  const b = el("button", label, cls);
  b.type = "button";
  b.addEventListener("click", run);
  return b;
}
function link(label, href, cls) {
  const a = el("a", label, cls);
  a.href = href;
  return a;
}
function clock(seconds) {
  const whole = Math.floor(seconds || 0);
  return Math.floor(whole / 60) + ":" + String(whole % 60).padStart(2, "0");
}

function spokenTime(seconds) {
  const whole = Math.floor(seconds || 0);
  const minutes = Math.floor(whole / 60), remainder = whole % 60;
  const unit = (n, label) => n + " " + label + (n === 1 ? "" : "s");
  return [minutes && unit(minutes, "minute"), (!minutes || remainder) && unit(remainder, "second")].filter(Boolean).join(" ");
}

const transport = el("div", undefined, "transport");
transport.hidden = true;
const seek = el("input");
seek.type = "range";
seek.min = 0;
seek.step = 1;
const timing = el("span", "", "clock");
const stop = button("Stop", "", () => stopPlaying(true));
transport.append(seek, timing, stop);
seek.addEventListener("input", () => {
  if (!Number.isFinite(audio.duration)) return;
  const seconds = Math.min(audio.duration, seek.valueAsNumber);
  seek.setAttribute("aria-valuetext", spokenTime(seconds) + " of " + spokenTime(audio.duration));
  audio.currentTime = seconds;
});
function updatePlayback() {
  if (!active) return;
  const row = rows.get(active);
  if (!row) return;
  const action = audio.paused ? "Resume" : "Pause";
  if (row.preview.textContent !== action) {
    row.preview.textContent = action;
    row.preview.setAttribute("aria-label", action + " " + row.name);
  }
  const duration = Number.isFinite(audio.duration) ? audio.duration : 0;
  seek.disabled = !duration;
  // Some platform accessibility trees expose only the numeric range value.
  const description = duration ? "Position in seconds. Track length " + spokenTime(duration) + "." : "Loading audio.";
  if (seek.getAttribute("aria-description") !== description) seek.setAttribute("aria-description", description);
  seek.max = duration;
  seek.value = Math.floor(audio.currentTime || 0);
  timing.textContent = duration ? clock(audio.currentTime) + " / " + clock(duration) : "Loading audio…";
  seek.setAttribute("aria-valuetext", spokenTime(audio.currentTime) + " of " + spokenTime(duration));
}
function stopPlaying(focus = false) {
  const row = rows.get(active);
  active = null;
  audio.pause();
  audio.removeAttribute("src");
  audio.load();
  transport.hidden = true;
  if (row) {
    delete row.li.dataset.active;
    row.preview.textContent = "Play";
    row.preview.setAttribute("aria-label", "Play " + row.name);
    if (focus) row.preview.focus();
  }
}
async function play(file) {
  if (active === file.id && !audio.paused) return audio.pause();
  if (active !== file.id) {
    if (active) stopPlaying();
    active = file.id;
    const row = rows.get(active);
    row.li.dataset.active = "";
    row.li.append(transport);
    transport.hidden = false;
    seek.setAttribute("aria-label", "Seek in " + file.name);
    stop.setAttribute("aria-label", "Stop " + file.name);
    audio.src = file.inline;
  }
  get("error").textContent = "";
  try { await audio.play(); }
  catch (error) {
    if (active !== file.id || error.name === "AbortError") return;
    stopPlaying(transport.contains(document.activeElement));
    report(new Error("Could not play " + file.name + ". " + error.message));
  }
}
for (const event of ["play", "pause", "timeupdate", "durationchange", "seeked"]) audio.addEventListener(event, updatePlayback);
audio.addEventListener("ended", () => stopPlaying(transport.contains(document.activeElement)));
audio.addEventListener("error", () => {
  if (!active || !audio.error) return;
  const name = rows.get(active)?.name;
  stopPlaying(transport.contains(document.activeElement));
  report(new Error(`Could not play ${name}. You can still download the file.`));
});

function showTransfers() {
  const list = get("transfers");
  for (const upload of state.uploads) {
    let row = transferRows.get(upload.id);
    if (!row) {
      const li = el("li"), label = el("span"), progress = el("progress");
      progress.max = upload.file.size;
      progress.setAttribute("aria-label", "Uploading " + upload.name);
      li.append(label, progress);
      list.append(li);
      row = { li, label, progress };
      transferRows.set(upload.id, row);
    }
    row.label.textContent = upload.name + " / " + (upload.error || upload.status);
    row.progress.value = upload.sent;
  }
  for (const [id, row] of transferRows) {
    if (!state.uploads.some(up => up.id === id)) { row.li.remove(); transferRows.delete(id); }
  }
}
function setUploadAvailable() {
  const zone = get("upload");
  zone.hidden = !state.mine || (!!state.code && !yours());
  zone.querySelector("button").setAttribute("aria-disabled", String(uploading));
  get("drop-hint").textContent = state.mine ? `or drop files here / ${size(state.mine.fileLimit)} per file` : "";
}

const previews = new Map();
const previewLifetime = new AbortController();
let fetchingPreviews = 0;
async function loadVisiblePreviews() {
  for (const [title, row] of previews) {
    if (fetchingPreviews >= 2 || previewLifetime.signal.aborted) break;
    if (!row.visible || !title.isConnected) continue;
    previews.delete(title);
    fetchingPreviews++;
    try {
      const response = await fetch(row.waveform, { signal: previewLifetime.signal });
      if (response.ok) {
        row.peaks = (await response.json()).peaks;
        root.dispatchEvent(new Event("input"));
      }
    } catch { /* Playback remains available when the preview cannot load. */ }
    finally { fetchingPreviews--; }
  }
}
const sizedTitles = new ResizeObserver(entries => {
  for (const entry of entries) {
    if (entry.contentRect.width <= 0) continue;
    sizedTitles.unobserve(entry.target);
    visibleFiles.observe(entry.target);
  }
});
const visibleFiles = new IntersectionObserver(entries => {
  for (const entry of entries) {
    const row = previews.get(entry.target);
    if (row) row.visible = entry.isIntersecting && entry.boundingClientRect.width > 0;
  }
  loadVisiblePreviews();
}, { root, threshold: [0, 0.01] });

function makeRow(file) {
  const li = el("li", undefined, "file");
  const info = el("div", undefined, "file-info");
  const isAudio = file.inline && file.type.startsWith("audio/");
  const detail = el("div"), actions = el("div", undefined, "file-actions");
  const download = link("Download", file.download, "button download");
  download.setAttribute("aria-label", "Download " + file.name);
  const preview = isAudio ? button("Play", "play", () => play(file))
    : file.inline ? link("Preview", file.inline, "button play") : null;
  // The filename also activates the primary action. There is one tab stop per action.
  const title = isAudio ? el("label", file.name, "file-title") : link(file.name, file.inline || file.download, "file-title");
  if (isAudio) { preview.id = "play-" + file.id; title.htmlFor = preview.id; }
  else title.tabIndex = -1; // The adjacent Preview or Download link has the same destination.
  if (preview) {
    preview.setAttribute("aria-label", preview.textContent + " " + file.name);
    actions.append(preview);
  }
  actions.append(download);
  detail.append(title, el("span", size(file.bytes), "details"));
  info.append(detail);
  li.append(info, actions);
  const row = { li, preview, actions, name: file.name, waveform: file.waveform };
  if (Array.isArray(file.waveform)) row.peaks = file.waveform;
  else if (file.waveform) {
    previews.set(title, row);
    sizedTitles.observe(title);
  }
  return row;
}

function removal(file) {
  const b = button("Remove", "danger", async () => {
    if (!window.confirm(`Permanently remove “${file.name}”? Individual files do not go to Trash.`)) return;
    b.disabled = true;
    try {
      await api("DELETE", { query: "?code=" + encodeURIComponent(state.code) + "&file=" + encodeURIComponent(file.id) });
      if (active === file.id) stopPlaying();
      await load();
      get("title").focus();
      say("Removed " + file.name + ".");
    } catch (error) { report(error); b.disabled = false; }
  });
  b.setAttribute("aria-label", "Remove " + file.name);
  return b;
}

function moveToTrash(sack, label = "Move to Trash") {
  const { name, code } = sack;
  const b = button(label, "danger", async () => {
    if (uploading) return say("Wait for the upload to finish.");
    if (!window.confirm(`Move “${name}” (sack ${code}) to Trash? Its shared links will stop working. You can restore it in Trash.`)) return;
    b.disabled = true;
    try {
      // Older servers only know permanent DELETE. Never fall back to it.
      await api("POST", { body: { action: "trash", code } });
      if (root.isConnected) location.assign("/trash");
    } catch (error) { report(error); b.disabled = false; }
  });
  b.setAttribute("aria-label", label + " " + name + (mode === "delete" ? " (sack " + code + ")" : ""));
  return b;
}

function trashAction(sack, action) {
  const { name, code, trashId, purging } = sack;
  const restore = action === "restore";
  const label = restore ? "Restore" : purging ? "Retry deletion" : "Delete forever";
  const target = `“${name}” (sack ${code})`;
  const b = button(label, restore ? "upload" : "danger", async () => {
    if (!window.confirm(restore ? `Restore ${target}? Anyone with the original link can access it again.`
      : `Delete ${target} and all its files forever? This cannot be undone.`)) return;
    for (const other of b.parentElement.children) other.disabled = true;
    get("error").textContent = "";
    say(restore ? "Restoring…" : "Deleting…");
    try {
      await api("POST", { body: { action, code, trashId } });
      if (!root.isConnected) return;
      if (restore) return location.assign("/sack~" + encodeURIComponent(code));
      if (state.code) return location.assign("/trash");
      await load();
      if (!get("error").textContent) say(`Deleted ${name} forever.`);
    } catch (error) {
      // A partial deletion leaves only Retry. Never offer to restore it.
      if (!root.isConnected) return;
      await load();
      report(error);
    }
    get("title").focus();
  });
  b.setAttribute("aria-label", label + " " + name + " (sack " + code + ")");
  return b;
}

async function loadManagement() {
  const trash = mode === "trash";
  const title = get("title"), tools = get("tools"), list = get("items");
  title.textContent = trash ? "Trash" : "Delete";
  tools.replaceChildren();
  list.replaceChildren();
  list.hidden = true;
  get("error").textContent = "";
  say("");
  if (mode === "invalid") {
    title.textContent = "Sacks";
    get("meta").textContent = "Enter delete sack followed by a code, or choose a sack.";
    tools.append(link("Choose a sack", "/delete~sack"), link("Trash", "/trash"));
    return;
  }
  if (!(await token())) {
    tools.append(button("Log in", "upload", () => window.signal({ type: "sack:login" })));
    return;
  }
  const query = new URLSearchParams();
  if (trash) query.set("trash", "1");
  if (state.code) query.set("only", state.code);
  const mine = await api("GET", { query: query.size ? "?" + query : "" });
  if (!root.isConnected) return;
  const sacks = mine.sacks.filter(sack => (!state.code || sack.code === state.code) && !!sack.trashId === trash);
  tools.append(link("Your sacks", "/sack"));
  if (!trash || state.code) tools.append(link("Trash", "/trash"));
  get("meta").textContent = trash && sacks.length ? mine.handle + "\nTrash still uses space." : mine.handle;
  if (!sacks.length) {
    if (state.code) report(new Error(trash ? "No such sack in your Trash." : "No such sack of yours."));
    else say(trash ? "Trash is empty." : "You have no sacks.");
    return;
  }
  for (const sack of sacks) {
    const li = el("li"), actions = el("div");
    const count = sack.files + (sack.files === 1 ? " file" : " files");
    li.append(el("h2", sack.name), el("p", `${sack.code} / ${count} / ${size(sack.bytes)}`), actions);
    if (trash) {
      if (!sack.purging) actions.append(trashAction(sack, "restore"));
      actions.append(trashAction(sack, "purge"));
    } else {
      actions.append(link("Open", "/sack~" + encodeURIComponent(sack.code)), moveToTrash(sack));
    }
    list.append(li);
  }
  list.hidden = false;
}

function renderSack() {
  const sack = state.sack;
  if (!sack) return;
  const list = get("files").querySelector("ul");
  get("files").hidden = false;
  get("title").textContent = sack.name;
  document.title = sack.name + " / Sack / Aesthetic Computer";
  const meta = get("meta");
  meta.replaceChildren();
  if (sack.handle) meta.append(link(sack.handle, "/" + sack.handle));
  meta.append(el("span", `${sack.files.length} file${sack.files.length === 1 ? "" : "s"} / ${size(sack.bytes)}`));
  const tools = get("tools");
  if (!tools.querySelector(".share")) {
    tools.replaceChildren(button("Copy link", "share", async () => {
      const url = location.origin + "/sack~" + state.code;
      try { await navigator.clipboard.writeText(url); say("Sack link copied."); }
      catch { say(url); }
    }));
  }
  if (sack.files.length && !tools.querySelector(".download")) tools.prepend(link("Download ZIP", sack.zip, "button download"));
  if (!sack.files.length) tools.querySelector(".download")?.remove();
  for (const file of sack.files) {
    let row = rows.get(file.id);
    if (!row) { row = makeRow(file); rows.set(file.id, row); list.append(row.li); }
    if (yours() && !row.actions.querySelector(".danger")) row.actions.append(removal(file));
    else if (!yours()) row.actions.querySelector(".danger")?.remove();
  }
  for (const [id, row] of rows) if (!sack.files.some(f => f.id === id)) {
    if (active === id) stopPlaying();
    const title = row.li.querySelector(".file-title");
    sizedTitles.unobserve(title);
    visibleFiles.unobserve(title);
    previews.delete(title);
    row.li.remove(); rows.delete(id);
  }
  if (yours() && !get("manage").firstChild)
    get("manage").append(moveToTrash(sack, "Delete sack"), link("Trash", "/trash"));
  if (!yours()) get("manage").replaceChildren();
  setUploadAvailable();
}

async function load() {
  try {
    if (mode !== "sack") return await loadManagement();
    const [sack, mine] = await Promise.all([
      state.code ? api("GET", { query: "?code=" + encodeURIComponent(state.code) }) : null,
      token().then(auth => auth ? api("GET").catch(error => { report(error); return null; }) : null),
    ]);
    if (!root.isConnected) return;
    state.sack = sack?.sack; state.mine = mine;
    if (state.sack) renderSack();
    else {
      get("title").textContent = mine ? "Your sacks" : "Sack";
      get("meta").textContent = "Upload files and share them with one link.";
      get("tools").replaceChildren();
      if (!mine) get("tools").append(button("Log in to upload", "upload", () => window.signal({ type: "sack:login" })));
      else get("tools").append(link("Delete a sack", "/delete~sack"), link("Trash", "/trash"));
    }
    setUploadAvailable();
    const storage = get("storage");
    storage.hidden = !mine;
    if (mine) {
      storage.querySelector("p").textContent = `${mine.handle} / ${size(mine.used)} of ${size(mine.limit)} used`;
      const meter = storage.querySelector("meter");
      meter.max = mine.limit; meter.value = mine.used;
      const list = storage.querySelector("ul");
      list.replaceChildren();
      if (!state.code || yours()) for (const item of mine.sacks.filter(item => item.files && item.code !== state.code)) {
        const li = el("li");
        li.append(link(item.name, "/sack~" + item.code), el("span", `sack ${item.code} / ${size(item.bytes)}`));
        list.append(li);
      }
    }
    say("");
  } catch (error) {
    say("");
    get("title").textContent = error.status === 404 ? "Sack not found" : "Could not open Sack";
    report(error);
  }
}

// Supply content and action identities. The disk chooses every visible position.
function describeSack(item) {
  const lines = [];
  const line = (...items) => { if (items.length) lines.push(items); };
  const text = (node, kind = "text") => {
    if (node?.textContent) line(item(node, kind));
  };
  const action = node => item(node, node.classList.contains("danger") ? "danger" :
    ["play", "upload", "download", "share"].find(kind => node.classList.contains(kind)) || "button");
  line(item(root.querySelector(".sack-brand"), "nav", ""), item(get("title"), "title"));
  const meta = get("meta");
  if (meta.children.length) line(...Array.from(meta.children, n => item(n, n.tagName === "A" ? "link" : "muted")));
  else text(meta, "muted");
  line(...Array.from(get("tools").children, action));
  text(get("status")); text(get("error"), "error");
  for (const li of get("items")?.children || []) {
    const [name, detail, actions] = li.children;
    line({ ...item(name, "file"), rowCount: 3 });
    text(detail, "muted");
    line(...Array.from(actions.children, action));
  }
  if (!get("upload").hidden) {
    const upload = action(get("upload").querySelector("button"));
    if (root.hasAttribute("data-over")) upload.text = "Drop to upload";
    line(upload);
    text(get("drop-hint"), "muted");
  }
  for (const row of transferRows.values()) {
    text(row.label); line({ ...item(row.progress, "meter", ""), fraction: row.progress.position });
  }
  if (!get("files").hidden) text(get("files-title"), "heading");
  for (const row of rows.values()) {
    const start = lines.length;
    line({ ...item(row.li.querySelector(".file-title"), "file"), waveform: !!row.waveform && row.peaks?.length !== 0, peaks: row.peaks, playing: row.li.hasAttribute("data-active") });
    text(row.li.querySelector(".details"), "muted");
    line(...Array.from(row.actions.children, action));
    if (row.li.contains(transport) && !transport.hidden) {
      line({ ...item(seek, "seek", ""), fraction: +seek.max ? seek.valueAsNumber / Number(seek.max) : 0 });
      line(item(timing, "muted"), action(stop));
    }
    lines[start][0].rowCount = lines.length - start;
  }
  if (!get("storage").hidden) {
    text(get("storage-title"), "heading"); text(get("storage").querySelector("p"), "muted");
    const meter = get("storage").querySelector("meter");
    line({ ...item(meter, "meter", ""), fraction: meter.value / meter.max });
    for (const li of get("storage").querySelectorAll("li")) {
      text(li.firstElementChild, "link"); text(li.lastElementChild, "muted");
    }
  }
  line(...Array.from(get("manage").children, action));
  return lines;
}

if (root) {
  const input = get("upload").querySelector("input");
  get("upload").querySelector("button").addEventListener("click", () => { if (!uploading) input.click(); });
  input.addEventListener("change", () => { drop([...input.files]); input.value = ""; });
  // Keep native typing, tabbing, scrolling and gestures inside the HTML interface.
  for (const type of ["keydown","keyup","keypress","pointerdown","pointerup","pointermove","mousedown","mouseup","touchstart","touchend","wheel","click","dblclick"]) {
    root.addEventListener(type, event => {
      if (event.key === "Escape" || (event.key === "`" && !event.ctrlKey && !event.metaKey && !event.altKey && !event.isComposing)) return;
      event.stopPropagation();
    });
  }
  const detachLayout = attachNativeControlLayout(root, describeSack);
  const lifetime = new AbortController();
  for (const type of ["dragover", "dragleave", "drop"]) {
    window.addEventListener(type, event => {
      if (![...event.dataTransfer.types].includes("Files")) return;
      event.stopImmediatePropagation(); event.preventDefault();
      root.toggleAttribute("data-over", type === "dragover");
      if (type === "drop") drop([...event.dataTransfer.files]);
    }, { capture: true, signal: lifetime.signal });
  }
  window.addEventListener("beforeunload", event => {
    if (uploading) event.preventDefault();
  }, { signal: lifetime.signal });
  window.acCONTENT_EVENTS?.push(() => { detachLayout(); lifetime.abort(); sizedTitles.disconnect(); visibleFiles.disconnect(); previewLifetime.abort(); audio.pause(); });
  root.focus({ preventScroll: true });
  load();
}
