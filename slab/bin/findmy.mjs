#!/usr/bin/env node
// findmy.mjs — read the People list in Find My from the command line.
//
// Find My keeps its data encrypted on disk, so this reads the app's own
// accessibility tree instead. The app is launched hidden, switched to the
// People tab, read, and hidden again — it never takes the front.
// It only shows people who already share their location with this Apple ID.
//
//   findmy people          every person: name, distance, place, age
//   findmy people <name>   that person, plus the map center after selecting
//                          them (approximate coordinates of their pin)
//
// Prints JSON. Needs Accessibility permission for the calling terminal.

import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";

const JXA = String.raw`
function run(argv) {
  const want = (argv[0] || "").toLowerCase();
  const se = Application("System Events");
  const p = se.processes.byName("FindMy");
  const people = p.menuBars[0].menuBarItems.byName("View").menus[0].menuItems.byName("People");
  people.click();
  delay(1.5);
  const read = () => {
    const rows = [], maps = [];
    for (const e of p.windows[0].entireContents()) {
      let r; try { r = e.role(); } catch (_) { continue; }
      if (r === "AXButton") {
        let d = ""; try { d = e.description() || ""; } catch (_) {}
        if (d.includes("·")) rows.push({ el: e, text: d });
      } else if (r === "AXImage") {
        try { const v = e.value(); if (v && String(v).includes('"center"')) maps.push(JSON.parse(v).center); } catch (_) {}
      }
    }
    return { rows, maps };
  };
  let { rows } = read();
  const out = { people: rows.map((r) => r.text) };
  if (want) {
    const hit = rows.find((r) => r.text.toLowerCase().startsWith(want));
    if (!hit) { out.error = "no person matched " + JSON.stringify(argv[0]); return JSON.stringify(out); }
    hit.el.actions.byName("AXPress").perform();
    delay(3);
    const after = read();
    out.selected = hit.text;
    out.mapCenter = after.maps[0] || null;
  }
  return JSON.stringify(out);
}`;

function sh(cmd, args, opts = {}) {
  return spawnSync(cmd, args, { encoding: "utf8", timeout: 60000, ...opts });
}

function running() {
  return sh("pgrep", ["-x", "FindMy"]).status === 0;
}

// "Fía · 0.63 mi · Los Angeles, CA · 9 min. ago" → fields.
export function parseRow(text) {
  const parts = text.split("·").map((s) => s.trim());
  const name = parts.shift();
  const age = parts.length > 1 && /ago|now/i.test(parts.at(-1)) ? parts.pop() : null;
  const distance = parts.length && /\b(mi|km|ft|m)\b|^nearby$/i.test(parts[0]) ? parts.shift() : null;
  return { name, distance, place: parts.join(" · ") || null, age };
}

export function findMyPeople(name = "") {
  const wasRunning = running();
  if (!wasRunning) {
    sh("open", ["-g", "-j", "-a", "FindMy"]);
    for (let i = 0; i < 20 && !running(); i++) sh("sleep", ["0.5"]);
    sh("sleep", ["4"]); // let it load locations before reading
  }
  const r = sh("osascript", ["-l", "JavaScript", "-", name], { input: JXA });
  // Keep it out of the way: hidden, never frontmost.
  sh("osascript", ["-e", 'tell application "System Events" to set visible of process "FindMy" to false']);
  if (r.status !== 0) throw new Error((r.stderr || "osascript failed").trim());
  const raw = JSON.parse(r.stdout.trim());
  const result = { people: raw.people.map(parseRow) };
  if (raw.error) result.error = raw.error;
  if (raw.selected) {
    result.selected = parseRow(raw.selected);
    if (raw.mapCenter) {
      const { lat, lon } = raw.mapCenter;
      result.selected.approx = { lat, lon, maps: `https://maps.apple.com/?ll=${lat},${lon}` };
    }
  }
  return result;
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [cmd = "people", ...rest] = process.argv.slice(2);
  if (cmd !== "people") {
    console.error("usage: findmy people [name]");
    process.exit(2);
  }
  try {
    console.log(JSON.stringify(findMyPeople(rest.join(" ")), null, 2));
  } catch (e) {
    console.error(e.message);
    process.exit(1);
  }
}
