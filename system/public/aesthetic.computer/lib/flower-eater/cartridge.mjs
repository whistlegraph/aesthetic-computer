// ac-game-1 host. No clipboard or file system in the cabinet.
import { game, pixels } from "./game.mjs";
import { finished } from "./meadow.mjs";
import { cue } from "./voice.mjs";

let walk, held;

export function boot(api) {
  held = false;
  walk = game({
    onSound(event, index) {
      const { offset, duration, volume } = cue(event.miss ? -1 : index);
      api.sample?.("radio.mp3", offset, duration, volume);
    },
  });
}

export function sim(api) {
  const pen = api.pointer();
  const keys = api.keys();
  const pad = api.pad().down;
  const button =
    keys.includes("Enter") ||
    keys.includes("Space") ||
    pad.some((key) => ["A", "B", "X", "Y", "RightTrigger"].includes(key));
  const replay = keys.includes("KeyR") || (finished(walk.state) && pad.includes("X"));
  const down = pen.down || button || replay;
  if (!held && down) {
    const view = api.view();
    if (pen.down) walk.press("Eat", pen.x / view.width, pen.y / view.height);
    else walk.press(replay ? "Replay" : "Eat");
  }
  held = down;
  walk.step();
}

export function paint(api) {
  const { width, height } = api.view();
  const scale = Math.min(800 / width, 512 / height);
  const w = Math.max(1, Math.round(width * scale));
  const h = Math.max(1, Math.round(height * scale));
  api.bitmap(pixels(walk.render(w, h)), w, h, 0, 0, width, height);
}
