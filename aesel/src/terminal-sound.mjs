// One local mixer per terminal, started by its first sound. The wire carries
// notes and positions only. Input text and turn contents stay in the TUI.
import { spawn } from "node:child_process";
import { fileURLToPath } from "node:url";

const worker = fileURLToPath(new URL("./terminal-sound.py", import.meta.url));
// The chromatic key order and stereo positions from prompt.mjs's compkey.
const keyboard = "zxcvdsefwgraqbhtiyjkulompn";
const positions = [-.9,-.8,-.7,-.5,-.6,-.4,-.5,-.4,-.3,-.3,-.2,-.2,-.1,-.1,.1,.1,.2,.2,.3,.4,.3,.5,.4,.6,.5,.7];

export function terminalSound() {
  let enabled = process.env.AESEL_SOUND === "1" || (process.env.AESEL_SOUND !== "0" && !process.env.SSH_CONNECTION);
  let player, unavailable = false, nextHover = 0, nextKey = 0;

  function close() {
    player?.stdin.end();
    player = null;
  }
  function play(cue, pan = 0, key = "") {
    if (!enabled || unavailable || process.env.AESEL_DESKTOP || !process.stdout.isTTY) return;
    if (cue === "hover") {
      const now = performance.now();
      if (now < nextHover) return;
      nextHover = now + 65;
    }
    if (cue === "key") {
      const now = performance.now();
      if (now < nextKey) return;
      nextKey = now + 22;
    }
    if (!player) {
      const child = spawn(process.platform === "win32" ? "python" : "python3", ["-I", "-B", worker], {stdio:["pipe","ignore","ignore"]});
      player = child;
      const stopped = () => {
        if (player === child) { player = null; unavailable = true; }
      };
      child.once("error", stopped);
      child.once("exit", stopped);
      child.stdin.on("error", stopped);
    }
    const index = key ? keyboard.indexOf(key.toLowerCase()) : -1;
    const position = positions[index] ?? Math.min(1, Math.max(-1, pan));
    if (player.stdin.writable && player.stdin.writableLength < 256)
      player.stdin.write(`${cue} ${index < 0 ? 0 : index - 13} ${position.toFixed(2)}\n`);
  }
  return {play, close, get enabled() { return enabled; }, set(enabledNow) {
    enabled = enabledNow;
    process.env.AESEL_SOUND = enabled ? "1" : "0";
    unavailable = false;
    if (!enabled) close();
  }};
}
