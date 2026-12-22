import { ROZ_SOURCE } from './roz-wallpaper.mjs';
import { keyOf } from './texture-keys.mjs';

// @jeffrey's scores from kidlisp/conformance/top100.json. The mat can play
// offline, and both renderers always see the same source.
export const TRAMP_SOURCES = Object.freeze({
  roz: ROZ_SOURCE,
  berz: `black
ink (? white black)
repeat 100 line
spin 1
(zoom 1.05)
(blur 1)`,
  bop: 'purple, ink, line, blur 5',
});
export const TRAMP_SIDE = 128;
const DEFAULT_TRAMP = 'berz';
export const trampTexture = (code, still = false) => Object.hasOwn(TRAMP_SOURCES, code) ? `$${code}:${still ? 'still:' : ''}${TRAMP_SIDE}` : null;
export const VIDEOTRAMP = trampTexture(DEFAULT_TRAMP);

export function trampAddress(word) {
  if (word === 'tramp') return DEFAULT_TRAMP;
  const code = /^tramp:([a-z0-9]+)$/.exec(word)?.[1];
  return Object.hasOwn(TRAMP_SOURCES, code) ? code : null;
}

// Each view chooses its own program. Only ask for a texture while the cover
// is open. Keep the last cloth on screen until the next has a picture.
export function createVideotramp(textures) {
  let code = DEFAULT_TRAMP, live = keyOf(VIDEOTRAMP), still = keyOf(trampTexture(code, true)), showing = null;
  function select(next) {
    const name = trampTexture(next);
    if (!name) return false;
    code = next;
    live = keyOf(name);
    still = keyOf(trampTexture(next, true));
    return true;
  }
  return {
    get code() { return code; },
    select,
    command(line) {
      if (!/^\s*\/tramp\b/i.test(line)) return null;
      const next = line.trim().toLowerCase().match(/^\/tramp\s+\$?([a-z0-9]+)$/)?.[1];
      if (select(next)) return `Trampoline · $${code}`;
      return `$${code} · /tramp $roz, $berz or $bop`;
    },
    resolve(distance, reducedMotion = false) {
      const wanted = reducedMotion ? still : live;
      // Never keep a flashing frame live while a still loads.
      if (reducedMotion && showing !== still) showing = null;
      textures.hint(wanted, distance);
      if (textures.resolve(wanted) >= 0) showing = wanted;
      else if (showing === wanted || (showing !== null && textures.resolve(showing) < 0)) showing = null;
      return showing;
    },
  };
}
