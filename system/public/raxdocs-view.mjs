import { raxAddress } from "/aesthetic.computer/lib/rax-address.mjs";
import { weatherPaper } from "/aesthetic.computer/lib/weather-paper.mjs";
import { phase, skyAt, sunTimes } from "/rax/sky.mjs";
import { at } from "/rax/lattice.mjs";

const byId = id => document.getElementById(id);
const chartInk = "#5ccd9b", accent = "#cd5c9b", grid = "#353b4f";
const localDate = new Intl.DateTimeFormat(undefined, { month: "short", day: "numeric", hour: "numeric", minute: "2-digit" });

let weather, nextWeatherCheck = 0, fetchingWeather = false;
function paintWeather() {
  const day = skyAt(phase()).day;
  const paper = weatherPaper(weather);
  const background = `rgb(${(day ? paper.day : paper.night).join(", ")})`;
  const root = document.documentElement;
  root.toggleAttribute("data-daylight", day);
  root.style.setProperty("--bg", background);
  const accent = day ? paper.accent.map(c => Math.round(c * .45)) : paper.accent;
  root.style.setProperty("--link", `rgb(${accent.join(", ")})`);
  document.querySelector('meta[name="theme-color"]').content = background;
}

async function refreshWeather() {
  if (document.hidden) return;
  paintWeather(); // The LA clock keeps turning between reports and while offline.
  const now = Date.now();
  if (fetchingWeather || now < nextWeatherCheck) return;
  fetchingWeather = true;
  nextWeatherCheck = now + 5 * 60_000;
  try {
    const response = await fetch("/rax/weather", { credentials: "omit", signal: AbortSignal.timeout(5000) });
    if (!response.ok) return;
    const w = await response.json();
    if (!Number.isFinite(w.rain) || !Number.isFinite(w.cloud) || !Number.isFinite(w.at)) return;
    weather = w;
    sunTimes(w.rise, w.set);
    paintWeather();
  } catch {
    // Keep the last observation; weatherPaper uses clear colors once it expires.
  } finally {
    fetchingWeather = false;
  }
}

function mark(parent, kind, attrs, label) {
  const node = document.createElementNS("http://www.w3.org/2000/svg", kind);
  for (const [key, value] of Object.entries(attrs)) node.setAttribute(key, value);
  if (label !== undefined) node.textContent = label;
  parent.append(node);
  return node;
}
function caption(svg, x, y, label, color = chartInk, align = "start") {
  mark(svg, "text", { x, y, fill: color, "font-size": 13, "text-anchor": align }, label);
}

function drawAtlas(blocks, screens, edge) {
  const svg = byId("atlas-map");
  svg.replaceChildren();
  caption(svg, 9, 18, "↑ N");
  caption(svg, 291, 145, "E →", chartInk, "end");
  if (!blocks.length) {
    byId("atlas-caption").textContent = "No plaza blocks appear in the current map.";
    return;
  }
  const x0 = Math.min(...blocks.map(b => b.x0)), x1 = Math.max(...blocks.map(b => b.x1));
  const z0 = Math.min(...blocks.map(b => b.z0)), z1 = Math.max(...blocks.map(b => b.z1));
  const scale = Math.min(240 / (x1 - x0), 124 / (z1 - z0));
  const x = v => 150 + (v - (x1 + x0) / 2) * scale;
  const z = v => 77 - (v - (z1 + z0) / 2) * scale;
  const step = edge * scale;
  if (step > 8) {
    for (let col = x(x0) % step - step; col < 300; col += step)
      mark(svg, "line", { x1: col, x2: col, y1: 8, y2: 146, stroke: grid, "stroke-dasharray": "2 5" });
    for (let row = z(z1) % step; row < 150; row += step)
      mark(svg, "line", { x1: 6, x2: 294, y1: row, y2: row, stroke: grid, "stroke-dasharray": "2 5" });
  }
  for (const b of blocks) {
    const fill = b.role === "plaza" ? accent : chartInk;
    const width = (b.x1 - b.x0) * scale, height = (b.z1 - b.z0) * scale;
    const rect = mark(svg, "rect", { x: x(b.x0), y: z(b.z1), width, height, fill, stroke: "#141720", "stroke-width": 2 });
    mark(rect, "title", {}, b.id);
    if (width >= b.id.length * 8 + 6 && height > 18)
      caption(svg, x((b.x0 + b.x1) / 2), z((b.z0 + b.z1) / 2) + 4, b.id, "#141720", "middle");
  }
  for (const panel of screens) {
    const dot = mark(svg, "circle", { cx: x(panel.x), cy: z(panel.z), r: 3.4, fill: "#fff4cf", stroke: "#141720", "stroke-width": 1.5 });
    mark(dot, "title", {}, panel.label || "Screen");
  }
  const description = mark(svg, "desc", {id:"block-names"}, blocks.map(b => b.id).join(", "));
  svg.setAttribute("aria-describedby", description.id);
  byId("atlas-caption").textContent = edge + " m blocks" + (screens.length ? " · dots mark screens." : ".");
}

function drawSection(stage) {
  const svg = byId("section-map");
  svg.replaceChildren();
  const roof = stage?.shapes?.find(s => s.role === "roof");
  const street = stage?.shapes?.find(s => s.role === "street");
  const tower = stage?.shapes?.find(s => s.role === "tower");
  const roofInk = "#ffe37a";
  if (!roof || !street || !tower || !(roof.y1 > street.y1)) {
    byId("section-caption").textContent = "No rooftop section in this map.";
    return;
  }
  const drop = roof.y1 - street.y1, width = roof.x1 - roof.x0, depth = roof.z1 - roof.z0;
  const planScale = 84 / Math.max(width, depth);
  const w = width * planScale, h = depth * planScale;
  mark(svg, "rect", {x: 72-w/2, y: 68-h/2, width: w, height: h, rx: (roof.round || 0)*planScale, fill: grid, stroke: roofInk, "stroke-width": 2});
  mark(svg, "line", {x1: 72-w/2, x2: 72+w/2, y1: 68, y2: 68, stroke: roofInk, "stroke-dasharray": "3 3"});
  if (stage.fixtures) {
    const { rack, nadeTable, dispenser, radio } = stage.fixtures;
    const cx = p => 72 + p.x * planScale, cy = p => 68 - p.z * planScale;
    const shelf = mark(svg, "rect", { x: cx(rack) - 8, y: cy(rack) - 2, width: 16, height: 4, fill: roofInk });
    mark(shelf, "title", {}, "Gun rack");
    if (nadeTable) {
      const tray = mark(svg, "rect", { x: cx(nadeTable) - 3, y: cy(nadeTable) - 2, width: 6, height: 4, fill: accent });
      mark(tray, "title", {}, "Nade table");
    }
    const nozzle = mark(svg, "circle", { cx: cx(dispenser), cy: cy(dispenser), r: 3, fill: chartInk });
    mark(nozzle, "title", {}, "Balloon dispenser");
    if (radio) {
      const receiver = mark(svg, "rect", { x: cx(radio) - 2, y: cy(radio) - 2, width: 4, height: 4, fill: chartInk });
      mark(receiver, "title", {}, "Tabletop radio");
    }
    for (const b of stage.balloons || []) {
      const balloon = mark(svg, "circle", { cx: cx(b), cy: cy(b), r: Math.max(2, b.r * planScale), fill: accent });
      mark(balloon, "title", {}, "Balloon " + b.id + ", " + b.y + " m high");
    }
  }
  caption(svg, 72, 134, width + " m across", roofInk, "middle");

  const scale = Math.min(112 / drop, 76 / width);
  const x = v => 181 + (v - (roof.x1 + roof.x0) / 2) * scale;
  const y = v => 22 + (roof.y1 - v) * scale;
  mark(svg, "rect", {x: x(tower.x0), y: y(tower.y1), width: (tower.x1-tower.x0)*scale, height:(tower.y1-tower.y0)*scale, fill:grid});
  mark(svg, "line", {x1:x(roof.x0), x2:x(roof.x1), y1:y(roof.y1), y2:y(roof.y1), stroke:roofInk, "stroke-width":3});
  mark(svg, "line", {x1:145, x2:293, y1:y(street.y1), y2:y(street.y1), stroke:chartInk});
  caption(svg, 206, y(roof.y1)+4, roof.y1 + " m", roofInk);
  caption(svg, 206, y(street.y1)-5, street.y1 + " m");
  byId("section-caption").textContent = drop + " m from rooftop to street."
    + (stage.fixtures ? " Gun rack south, balloon dispenser north." : "")
    + (stage.fixtures?.nadeTable ? " Nade table just west of the rack." : "")
    + (stage.fixtures?.radio ? " Radio table east." : "")
    + (stage.balloons ? " Balloons in the air: " + stage.balloons.length + "." : "");
}

function drawPlayerRecords(tapes) {
  const players = new Map();
  for (const tape of tapes) {
    const handles = (tape.players || []).filter(name => typeof name === "string" && name.startsWith("@"));
    for (const handle of new Set(handles.map(name => name.toLowerCase()))) {
      const record = players.get(handle) || { handle, tapes: 0, wave: null, longest: null };
      record.tapes++;
      if (Number.isInteger(tape.wave)) record.wave = Math.max(record.wave ?? 0, tape.wave);
      if (Number.isFinite(tape.seconds)) record.longest = Math.max(record.longest ?? 0, Math.round(tape.seconds));
      players.set(handle, record);
    }
  }
  const rows = [];
  for (const record of [...players.values()].sort((a, b) => b.tapes - a.tapes || a.handle.localeCompare(b.handle))) {
    const row = document.createElement("tr");
    const name = document.createElement("th");
    name.scope = "row";
    name.textContent = record.handle;
    row.append(name);
    const seconds = record.longest;
    const duration = seconds === null ? "—" : Math.floor(seconds / 60) + ":" + String(seconds % 60).padStart(2, "0");
    for (const value of [record.tapes, record.wave ?? "—", duration]) row.insertCell().textContent = value;
    rows.push(row);
  }
  byId("records").replaceChildren(...rows);
  byId("record-table").hidden = !rows.length;
  byId("sample").textContent = "Signed-in players in the latest " + tapes.length + (tapes.length === 1 ? " tape" : " tapes");
  if (!tapes.length) return "No finished tapes yet.";
  if (!rows.length) return "No signed-in players in the latest tapes.";
  const latest = Math.max(...tapes.map(tape => Number.isFinite(tape.ended) ? tape.ended : 0));
  return latest ? "Last tape ended " + localDate.format(latest) : "Latest finished tapes";
}

let readingTapes = false, lastTapeRead;
async function refreshTapes() {
  if (document.hidden || readingTapes) return;
  readingTapes = true;
  try {
    const response = await fetch("/rax/tapes", { cache: "no-store", signal: AbortSignal.timeout(10000) });
    if (!response.ok) throw Error("Tape archive unavailable");
    const { tapes } = await response.json();
    if (!Array.isArray(tapes)) throw Error("Missing tapes");
    byId("tape-status").textContent = drawPlayerRecords(tapes);
    lastTapeRead = new Date().toLocaleTimeString();
  } catch {
    byId("tape-status").textContent = lastTapeRead ? "Archive offline · last checked " + lastTapeRead : "Archive unavailable";
  } finally {
    readingTapes = false;
  }
}

let lastRead, loading = false;
async function refresh() {
  if (document.hidden || loading) return;
  loading = true;
  const status = byId("status");
  try {
    const response = await fetch("/rax/map", { cache:"no-store", signal:AbortSignal.timeout(10000) });
    if (!response.ok) throw Error("No map");
    const map = await response.json();
    if (!Array.isArray(map.structure) || !Array.isArray(map.content) || !(map.block > 0)) throw Error("Incomplete map");
    const blocks = map.structure.filter(b => b.role === "block" || b.role === "plaza");
    drawAtlas(blocks, map.content.filter(s => s.role === "screen"), map.block);
    drawSection(map.stage);
    lastRead = new Date().toLocaleTimeString();
    const bodies = map.stage?.bodies;
    if (Array.isArray(bodies)) {
      const names = bodies.map(body => body.handle && "@" + body.handle).filter(Boolean);
      byId("rooftop").textContent = bodies.length + (bodies.length === 1 ? " player" : " players") + " alive on the rooftop"
        + (names.length ? " · " + names.join(", ") : "") + " · " + lastRead;
    } else {
      byId("rooftop").textContent = "Rooftop count unavailable.";
    }
    status.textContent = "Map read at " + lastRead;
    status.removeAttribute("data-error");
  } catch {
    byId("rooftop").textContent = "Rooftop count unavailable.";
    status.dataset.error = "";
    status.textContent = lastRead ? "Map offline · showing " + lastRead : "Map unavailable · retrying every 30 s";
  } finally {
    loading = false;
  }
}

function inspect() {
  const address = raxAddress(byId("point").value), result = byId("result");
  if (!address?.point) {
    result.textContent = "Enter three metre coordinates, e.g. 12,4,-8.";
    return;
  }
  if (address.room !== "origin") {
    result.textContent = "This is a room-local pin. Its global placement is unassigned.";
    return;
  }
  const c = at(address.point);
  if (!c || c.x < -32768 || c.x >= 32768 || c.y < -2048 || c.y >= 2048 || c.z < -32768 || c.z >= 32768) {
    result.textContent = "Outside the proposed world.";
    return;
  }
  result.textContent = "Cell " + [c.x,c.y,c.z].join(", ");
}
byId("point").addEventListener("input", inspect);
byId("inspector").addEventListener("submit", event => { event.preventDefault(); inspect(); });
inspect();
refreshWeather();
setInterval(refreshWeather, 60_000);
document.addEventListener("visibilitychange", refreshWeather);
function refreshData() {
  refresh();
  refreshTapes();
}
refreshData();
setInterval(refreshData, 30000);
document.addEventListener("visibilitychange", refreshData);

// The manual is usable even while its map feed is offline.
if (window === window.top) {
  window.webkit?.messageHandlers?.iOSApp?.postMessage(JSON.stringify({ type: "boot:ready" }));
}
