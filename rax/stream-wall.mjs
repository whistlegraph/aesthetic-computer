import { liveBadges } from './tiktok-ui.mjs';
import { studioPlatforms } from './studio-platforms.mjs';

// 📺 A TV nobody is signed in to keeps the room's chat and the live show's
// public comments on its title and through attract mode, beside each live
// service's audience. Text only: comments are heard at player seats.
export const WALL_LINES = 6, WALL_MS = 60000;

// The room relays the signed station's latest counts, or null once they end.
// A missing count stays distinct from an actual zero.
export function wallCounts(studio) {
  if (!studio || typeof studio !== 'object' || Array.isArray(studio)) return null;
  const counts = {};
  for (const name of studioPlatforms) {
    if (!Object.hasOwn(studio, name)) continue;
    const n = studio[name];
    counts[name] = Number.isInteger(n) && n >= 0 && n < 1e9 ? n : null;
  }
  return Object.keys(counts).length ? counts : null;
}

function sameList(a, b) {
  if (a === b) return true;
  if (!a || !b || a.length !== b.length) return false;
  for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
  return true;
}

export function streamWall() {
  let counts = null, shown = null;
  return {
    audience(studio) { counts = wallCounts(studio); },
    clear() { counts = shown = null; },
    // The same object until a line comes or goes or a count changes, so the
    // view keeps its meshes between frames: the FF1 has none to spare.
    // `platforms` are the public camera's: a service it confirms with no
    // count yet shows a dash.
    read(log, now, platforms) {
      let from = log.length;
      while (from > 0 && log.length - from < WALL_LINES && now - log[from - 1].at < WALL_MS) from--;
      const camera = platforms?.length ? platforms : null;
      let same = !!shown && shown.counts === counts && sameList(shown.camera, camera) &&
        shown.lines.length === log.length - from;
      for (let i = 0; same && i < shown.lines.length; i++) same = shown.lines[i] === log[from + i];
      if (!same) {
        const seen = Object.fromEntries((camera ?? []).map(name => [name, null]));
        const channels = liveBadges({ ...seen, ...counts })?.channels ?? null;
        shown = { lines: log.slice(from), channels, counts, camera: camera?.slice() ?? null };
      }
      return shown.lines.length || shown.channels ? shown : null;
    },
  };
}
