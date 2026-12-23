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
// Tidepool belongs to the outer bowl. Two sets of petals turn in opposite
// directions under the animal, leaving room for the riders' rings.
export const TIDEPOOL = Object.freeze({ code: 'tidepool', source: `(once (def wave 0))
(now wave (+ wave 0.042))
(wipe 26 12 74)
(ink 36 50 152)
(circle 64 64 62)
(ink 22 204 207)
(circle 64 64 61 "outline:2")
(ink 10 30 98)
(circle 64 64 57)
(repeat 12 i
  (def a (+ (* i 0.523599) (* wave 0.42)))
  (def r (+ 46 (* 4 (sin (+ wave (* i 2.094))))))
  (def u (+ 64 (* r (cos a))))
  (def v (+ 64 (* r (sin a))))
  (ink 38 61 190) (circle u v 11)
  (ink 45 173 255) (circle u v 8)
  (ink 72 255 225) (circle u v 6)
  (ink 18 66 150) (circle u v 4)
  (ink 255 253 191) (circle (- u 2) (- v 2) 1))
(repeat 6 i
  (def a (- (* i 1.047198) (* wave 0.27)))
  (def u (+ 64 (* 32 (cos a))))
  (def v (+ 64 (* 32 (sin a))))
  (ink 37 16 100) (circle u v 14)
  (ink 168 64 248) (circle u v 12)
  (ink 255 97 191) (circle u v 10)
  (ink 255 168 89) (circle u v 6)
  (ink 255 252 148) (circle u v 3))
(ink 39 18 108)
(circle 64 64 29)
(ink 105 71 232)
(circle 64 64 25)
(ink 92 221 253)
(circle 64 64 22)
(ink 35 125 213)
(circle 64 64 20)` });

export const TRAMP_SIDE = 128;
const DEFAULT_TRAMP = 'bop';
const rotation = [DEFAULT_TRAMP, 'roz', 'berz'];
export const trampTexture = (code, still = false) => code === TIDEPOOL.code || Object.hasOwn(TRAMP_SOURCES, code)
  ? `$${code}:${still ? 'still:' : ''}${TRAMP_SIDE}` : null;
export const VIDEOTRAMP = trampTexture(DEFAULT_TRAMP);

export function trampAddress(word) {
  if (word === 'tramp') return DEFAULT_TRAMP;
  const code = /^tramp:([a-z0-9]+)$/.exec(word)?.[1];
  return Object.hasOwn(TRAMP_SOURCES, code) ? code : null;
}

// Follow the room's drain bells unless this view picked a picture for the
// current round. Only ask for a texture while the cover is open.
export function createVideotramp(textures, home = DEFAULT_TRAMP) {
  let code = home, live = keyOf(trampTexture(code)), still = keyOf(trampTexture(code, true)), showing = null;
  // A startup link has no room time until the first draw. An untouched
  // view starts with the shared picture, even when joining mid-round.
  let selectedRound;
  function select(next, round = null) {
    const name = trampTexture(next);
    if (!name || (next === TIDEPOOL.code && home !== TIDEPOOL.code)) return false;
    selectedRound = round;
    code = next;
    live = keyOf(name);
    still = keyOf(trampTexture(next, true));
    return true;
  }
  return {
    get code() { return code; },
    select,
    update(round) {
      if (home === TIDEPOOL.code) return;
      if (selectedRound === null) selectedRound = round;
      else if (selectedRound !== round) select(rotation.at(round % rotation.length), round);
    },
    command(line, round) {
      if (!/^\s*\/tramp\b/i.test(line)) return null;
      const next = line.trim().toLowerCase().match(/^\/tramp\s+\$?([a-z0-9]+)$/)?.[1];
      if (select(next, round)) return `Trampoline · $${code}`;
      const choices = home === TIDEPOOL.code ? '$tidepool, $roz, $berz or $bop' : '$roz, $berz or $bop';
      return `$${code} · /tramp ${choices}`;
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
