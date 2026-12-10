// oskie-bundle.mjs — `.oskie` bundles from a single game module, with no
// imports, so runtimes.mjs can carry the oskie runtime without pulling in the
// network. Publishing lives in oskie.mjs; the format's own rules are in
// system/public/oskie/format.mjs, which a packed bundle must pass.

export const FORMAT = "ac.oskiewar.game";
export const MIME = "application/vnd.aesthetic.oskie+json";
export const EXTENSION = ".oskie.mjs";
export const ENGINE = "oskiewar-1";
export const MAX_BYTES = 2 * 1024 * 1024;

// The service's slug rule (format.mjs): a lowercase letter, then 1–31 of
// lowercase letters, digits and dashes. Aesel's names are looser.
export function oskieSlug(name) {
  let slug = String(name || "").toLowerCase().replace(/_/g, "-").replace(/[^a-z0-9-]/g, "").replace(/^[^a-z]+/, "");
  slug = slug.slice(0, 32).replace(/-+$/, "");
  return slug.length >= 2 ? slug : `game-${slug || "x"}`.slice(0, 32);
}

// A game names itself with `export const title = "…"`; otherwise its slug does.
export function oskieTitle(source, slug = "") {
  const named = /(?:^|\n)\s*export\s+const\s+title\s*=\s*(["'`])([^"'`\n]+)\1/.exec(String(source || ""))?.[2]?.trim();
  return (named || String(slug).replace(/[-_]+/g, " ").trim() || "untitled").slice(0, 80);
}

// The engine calls boot, sim, paint and signal; a module that exports none of
// them draws nothing.
export function looksLikeOskie(source) {
  return /(?:^|\n)\s*export\s+(?:async\s+)?function\s+(?:boot|sim|paint|signal)\b|(?:^|\n)\s*export\s*\{/.test(String(source || ""));
}

export function packOskie(source, { slug = "", title = "" } = {}) {
  return {
    format: FORMAT,
    version: 1,
    manifest: {
      slug: oskieSlug(slug),
      title: title || oskieTitle(source, slug),
      mode: "own",
      runtime: ENGINE,
      entry: "game.mjs",
    },
    files: { "game.mjs": { type: "text/javascript", text: String(source) } },
  };
}

// The address that plays a channel's saves as they arrive.
export const liveUrl = (host, channel) => `${host}/oskie/?live=${channel}`;

const backdrop = () => Array.from({ length: 3 }, () => 40 + Math.floor(Math.random() * 150));

// The blank: a figure standing on a lit square of floor, the camera turning
// slowly round it, so the first frame already shows a 3D world. No words.
export function oskieBlank(name, stamp) {
  const [r, g, b] = backdrop();
  return `// ${name}, ${stamp}
// A blank oskie game: the original Oskiewar 3D engine.

export const title = "${name}";

const FLOOR = 1800; // y grows down; the floor is at 1800.
let turn = 0;

// A standing figure's joints, in height above the floor.
const STAND = {
  head: [0, 196, 0], look: [0, 196, 22], neck: [0, 170, 0], pelvis: [0, 100, 0],
  "shoulder-l": [-22, 168, 0], "shoulder-r": [22, 168, 0],
  "elbow-l": [-27, 132, 0], "elbow-r": [27, 132, 0],
  "hand-l": [-28, 100, 4], "hand-r": [28, 100, 4],
  "hip-l": [-11, 95, 0], "hip-r": [11, 95, 0],
  "knee-l": [-12, 48, 2], "knee-r": [12, 48, 2],
  "foot-l": [-12, 0, 6], "foot-r": [12, 0, 6],
};

export function sim() {
  turn += 0.004; // Every change of state happens here, 60 times a second.
}

export function paint(a) {
  a.wipe(${r}, ${g}, ${b});
  a.camera({ position: [Math.sin(turn) * 900, 1460, Math.cos(turn) * 900], target: [0, 1690, 0], fov: 50 });
  const s = 420, light = a.shade(-s, FLOOR, -s, s, FLOOR, -s, s, FLOOR, s);
  const c = (v) => Math.round(v * light);
  a.face(-s, FLOOR, -s, s, FLOOR, -s, s, FLOOR, s, c(${Math.round(r * 0.6)}), c(${Math.round(g * 0.6)}), c(${Math.round(b * 0.6)}));
  a.face(-s, FLOOR, -s, s, FLOOR, s, -s, FLOOR, s, c(${Math.round(r * 0.6)}), c(${Math.round(g * 0.6)}), c(${Math.round(b * 0.6)}));
  const joints = {};
  for (const [name, [x, up, z]] of Object.entries(STAND)) joints[name] = [x, FLOOR - up, z];
  a.figure(joints, { eyes: "dots", mouth: "smile" });
}
`;
}
