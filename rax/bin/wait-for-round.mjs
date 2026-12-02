// Wait at the point of activation. A stopped pad or an empty room is not a round reset.
import { setTimeout as delay } from 'node:timers/promises';
import { schemeFor } from '../schemes.mjs';

const base = new URL(process.argv[2]);
// lith's SSH name is private. Its public Rax route is served on aesthetic.computer.
if (base.hostname === 'lith.aesthetic.computer') base.hostname = 'aesthetic.computer';
const previous = process.argv[3];
const observedReset = Number(previous);
// Release preparation can outlast a quiet window estimate. Recheck live activity on every handoff.
let baseline, priorWave, legacyReset = Number.isSafeInteger(observedReset) && observedReset > 0 && observedReset <= Date.now() ? observedReset : 0;
async function read(path) {
  const r = await fetch(new URL(path, base), { cache: 'no-store', signal: AbortSignal.timeout(4000) });
  if (r.status === 404 && path === 'release-window') return null;
  if (!r.ok) throw Error('Release state unavailable');
  return r.json();
}
console.error('Waiting for a round reset with all schemes stopped…');
for (;;) {
  try {
    let state = await read('release-window');
    if (state === null) {
      // Bootstrap from the previous production host, where only verified handles take seats.
      // /geography also includes named schemes whose rooms have no map coordinates.
      const [{ stage }, { awake }] = await Promise.all([read('people'), read('geography')]);
      if (!Number.isInteger(stage.wave) || !Array.isArray(awake) || !Array.isArray(stage.bodies)) throw Error('Unknown play state');
      if (priorWave > 0 && stage.wave === 0) legacyReset = Date.now();
      priorWave = stage.wave;
      const active = stage.wave > 0 || stage.bodies.length > 0 || awake.some(p => !!schemeFor(p.room));
      if (active) legacyReset = 0;
      state = { reset: legacyReset, active };
    }
    if (!Number.isFinite(state.reset) || typeof state.active !== 'boolean') throw Error('Unknown play state');
    baseline ??= state.reset;
    if (!state.active && state.reset > 0 && (state.reset > baseline || String(state.reset) === previous)) {
      console.log(state.reset);
      break;
    }
  } catch { priorWave = undefined; }
  await delay(500);
}
