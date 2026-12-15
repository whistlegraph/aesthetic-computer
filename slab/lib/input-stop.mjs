// The user's stop switch (Esc twice, recorded by SlabMenubar's FrameStop).
// Input on this host is refused while the stop is fresh; observation is not.
import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";

export const INPUT_STOP_PATH = join(homedir(), ".local/share/slab/input-stop.json");

export function inputStopReason({ path = INPUT_STOP_PATH, now = Date.now() } = {}) {
  let record;
  try { record = JSON.parse(readFileSync(path, "utf8")); } catch { return null; }
  const at = Number(record?.at), windowMs = Number(record?.windowMs ?? 20000);
  if (!Number.isFinite(at) || now - at < 0 || now - at >= windowMs) return null;
  return `Stopped by the user (Esc twice) ${Math.round((now - at) / 1000)} s ago; no action sent. Ask the user before acting again`;
}

// Local specs only: a remote Mac's stop file lives on that Mac, and its
// native Frame guard enforces it there.
export function assertInputAllowed(spec, options) {
  if (!spec?.local) return;
  const reason = inputStopReason(options);
  if (reason) throw new Error(reason);
}
