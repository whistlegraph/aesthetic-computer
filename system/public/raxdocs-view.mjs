import { raxAddress } from "/aesthetic.computer/lib/rax-address.mjs";
import { weatherPaper } from "/aesthetic.computer/lib/weather-paper.mjs";
import { phase, skyAt, sunTimes } from "/rax/sky.mjs";
import { at } from "/rax/lattice.mjs";

const byId = id => document.getElementById(id);
const chartInk = "#5ccd9b", accent = "#cd5c9b", grid = "#353b4f";
const number = new Intl.NumberFormat("en");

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
  caption(svg, 72, 134, width + " m across", roofInk, "middle");

  const scale = Math.min(112 / drop, 76 / width);
  const x = v => 181 + (v - (roof.x1 + roof.x0) / 2) * scale;
  const y = v => 22 + (roof.y1 - v) * scale;
  mark(svg, "rect", {x: x(tower.x0), y: y(tower.y1), width: (tower.x1-tower.x0)*scale, height:(tower.y1-tower.y0)*scale, fill:grid});
  mark(svg, "line", {x1:x(roof.x0), x2:x(roof.x1), y1:y(roof.y1), y2:y(roof.y1), stroke:roofInk, "stroke-width":3});
  mark(svg, "line", {x1:145, x2:293, y1:y(street.y1), y2:y(street.y1), stroke:chartInk});
  caption(svg, 206, y(roof.y1)+4, roof.y1 + " m", roofInk);
  caption(svg, 206, y(street.y1)-5, street.y1 + " m");
  byId("section-caption").textContent = drop + " m from rooftop to street.";
}

function drawCounts(content) {
  const bars = byId("bars");
  const counts = new Map();
  for (const {role} of content) counts.set(role, (counts.get(role) || 0) + 1);
  bars.replaceChildren();
  const maximum = Math.max(...counts.values(), 1);
  for (const [role, count] of [...counts].sort((a,b) => b[1]-a[1] || a[0].localeCompare(b[0]))) {
    const row = document.createElement("li"), track = document.createElement("div");
    const fill = document.createElement("div"), value = document.createElement("b");
    row.className = "bar-row";
    track.className = "track";
    track.setAttribute("aria-hidden", "true");
    fill.className = "fill";
    fill.style.width = (100 * count / maximum) + "%";
    value.textContent = number.format(count);
    track.append(fill);
    row.append(role, track, value);
    bars.append(row);
  }
  if (!counts.size) {
    const item = document.createElement("li");
    item.textContent = "0 mapped content shapes";
    bars.append(item);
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
    drawCounts(map.content);
    byId("blocks").textContent = number.format(blocks.length);
    byId("edge").textContent = map.block + " m";
    byId("floors").textContent = Number.isInteger(map.tower?.floors) ? number.format(map.tower.floors) : "—";
    lastRead = new Date().toLocaleTimeString();
    status.textContent = "Map read at " + lastRead;
    status.removeAttribute("data-error");
  } catch {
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
refresh();
setInterval(refresh, 30000);
document.addEventListener("visibilitychange", refresh);

// The manual is usable even while its map feed is offline.
if (window === window.top) {
  window.webkit?.messageHandlers?.iOSApp?.postMessage(JSON.stringify({ type: "boot:ready" }));
}
