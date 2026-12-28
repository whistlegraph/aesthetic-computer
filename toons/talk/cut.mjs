import lines from "../out/talk/lines.json";
import url from "../out/talk/Fetch.mp3";
import { projector } from "./projector.mjs";
export { lines, url };
export const start = () => ({ frame: 0, guests: 0, tap: null });
export const stage = () => projector(lines);
export function call(show, x, y) {
  show.tap = { x, y, frame: show.frame };
  show.guests = Math.min(3, show.guests + 1);
}
export function paint(stage, ctx, show) {
  if (show) stage.draw(ctx, show.frame, show);
  else stage.draw(ctx, 18, { poster: true });
}
