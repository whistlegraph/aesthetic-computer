import { lstatSync, readFileSync } from "node:fs";

// The relay refreshes this one-word marker every 16 seconds during a public
// broadcast. Expire it if the monitor dies or TikTok stops answering.
export function liveChannel(file, now = Date.now()) {
  try {
    const stat = lstatSync(file);
    const age = now - stat.mtimeMs;
    if (!stat.isFile() || stat.size > 32 || age < -1000 || age > 45000) return "";
    const channel = readFileSync(file, "utf8").trim();
    return /^[A-Za-z0-9_][A-Za-z0-9_.]{0,23}$/.test(channel) ? channel : "";
  } catch {
    return "";
  }
}
