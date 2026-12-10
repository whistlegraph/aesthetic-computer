// The whistlegraph core: a .whistlegraph file played as a machine. See
// src/cores.mjs for the contract every core keeps and the host that runs it.
//
// The machine is a clock over a performance. step() moves it 1/30 s; the
// frame is the renderer's picture at that second. The buttons change what is
// performed, never the file: left and right swap the renderer, up and down
// the voice, a draws another take (alternate gestures, chosen by a seed), b
// goes back to the take as written, start plays from the top. It loops two
// seconds after its last syllable. No sound here yet: the films carry it.
import { readWhistlegraph, perform, EXTENSION, MIME } from "../media/whistlegraph/format.mjs";
import { stage, paint, rendererIds, DEFAULT_RENDERER } from "../media/whistlegraph/render.mjs";

const WIDTH = 270, HEIGHT = 480, FPS = 30, REST = 2;

export default {
  id: "whistlegraph",
  name: "Whistlegraph",
  engine: "aesel whistlegraph 1",
  extensions: [EXTENSION],
  mime: MIME,
  width: WIDTH,
  height: HEIGHT,
  fps: FPS,
  buttons: ["left", "right", "up", "down", "a", "b", "start"],

  boot(bytes) {
    const wg = readWhistlegraph(bytes);
    const renderers = rendererIds();
    let renderer = Math.max(0, renderers.indexOf(wg.manifest.renderer || DEFAULT_RENDERER));
    let voice = 0, take = 0, frame = 0, staged, picture = null, pictured = -1;
    const restage = () => { staged = stage(wg, perform(wg, { voice, take }), { width: WIDTH, height: HEIGHT }); pictured = -1; };
    restage();
    const held = new Set();
    const turn = {
      left: () => { renderer = (renderer + renderers.length - 1) % renderers.length; pictured = -1; },
      right: () => { renderer = (renderer + 1) % renderers.length; pictured = -1; },
      up: () => { voice = (voice + wg.voices.length - 1) % wg.voices.length; frame = 0; restage(); },
      down: () => { voice = (voice + 1) % wg.voices.length; frame = 0; restage(); },
      a: () => { take += 1; restage(); },
      b: () => { take = 0; restage(); },
      start: () => { frame = 0; pictured = -1; },
    };
    return {
      step() { frame = (frame + 1) % Math.ceil((staged.seconds + REST) * FPS); },
      frame() {
        if (pictured !== frame) { picture = paint(staged, frame / FPS, renderers[renderer]); pictured = frame; }
        return picture;
      },
      // Each button acts once as it goes down.
      press(button, down) {
        if (down && !held.has(button)) turn[button]?.();
        if (down) held.add(button); else held.delete(button);
      },
      // What is playing, for a host that wants to say so.
      status: () => ({ renderer: renderers[renderer], voice: wg.voices[voice].id, lang: wg.voices[voice].lang, take, second: +(frame / FPS).toFixed(2), seconds: staged.seconds }),
      save: () => ({ renderer, voice, take, frame }),
      restore(state) { ({ renderer, voice, take, frame } = state); restage(); },
    };
  },
};
