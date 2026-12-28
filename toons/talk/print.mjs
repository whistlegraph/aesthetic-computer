import { projector } from "./projector.mjs";
import lines from "../out/talk/lines.json";
const screen = document.createElement("canvas");
const view = screen.getContext("2d", { alpha: false });
const stage = projector(lines, { strict: true });

export function frame(w, h, f, guests = 0) {
  if (screen.width !== w || screen.height !== h) {
    screen.width = w;
    screen.height = h;
  }
  stage.draw(view, f, { guests });
  return screen.toDataURL("image/png").split(",")[1];
}
