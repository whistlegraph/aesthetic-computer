// The Mac app serves this page on loopback for a single run. Use the real
// first-person renderer without joining a room or touching the player's login.
import { createView } from '../../../rax/view.mjs';
import { spawn, STAGE, STAGE_HALF, slabOf } from '../../../rax/world.mjs';
import { SEA_PERIOD } from '../../../rax/bowl-ship.mjs';
import { FrameQuality } from '../../../rax/screen-lod.mjs';
import { summarize } from './metrics.mjs';

const status = document.querySelector('output');
const width = 1408, height = 881, warm = 6000, duration = 40000;
const atSea = Date.UTC(2026, 11, 13) / 1000 + SEA_PERIOD * 4;
const frame = () => new Promise(resolve => requestAnimationFrame(resolve));
const windowed = document.documentElement.hasAttribute('data-windowed');
const focused = () => document.visibilityState === 'visible' && (windowed || document.hasFocus());
function fit() {
  document.documentElement.style.setProperty('--fit', String(Math.min(1, innerWidth / width, innerHeight / height)));
}
fit();
addEventListener('resize', fit);

async function measure() {
  // Keep the pixels, eye count and geometry tier fixed across engines. Let
  // the browser select the same production GPU path it uses in the game.
  const quality = Object.assign(new FrameQuality(), { level: 3, picture: 4, singleView: true });
  let draws = 0;
  sessionStorage.setItem('ac-density', '1');
  const view = await createView(document.querySelector('#game'), () => { draws++; }, undefined, quality);
  // A failed adapter can bind the first canvas before the WebGL 2 fallback
  // creates a fresh one. Only the active canvas receives frame counters.
  const canvas = document.querySelector('#game');
  const me = { ...spawn(0, 1, STAGE_HALF), x: -12, y: 5.8, z: -7.4, yaw: 59.2, pitch: -20.4,
    alive: true, onGround: true, skyEntry: false, vx: 0, vy: 0, vz: 0 };
  const scene = {
    roomKey: STAGE, half: STAGE_HALF, roof: true, stageScheme: 'practice', stats: true,
    shotSlab: { ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true },
    me, seat: 0, players: [me], items: [], sunAt: .43, third: false,
  };
  let interrupted = false, foreground = true;
  const lost = () => { interrupted = true; };
  try {
    status.textContent = 'Bring this window to the front';
    while (!focused()) await frame();
    let start = await frame();
    let origin, label, renderer, scale, stereo;
    if (!windowed) addEventListener('blur', lost);
    document.addEventListener('visibilitychange', lost);
    const frames = [];
    while (true) {
      const at = await frame();
      if (interrupted || !focused()) {
        // Don't advance to another engine and take focus from the user.
        // Discard the entire partial wave, including its warm-up.
        frames.length = 0;
        origin = label = undefined;
        foreground = true;
        status.textContent = 'Paused · return to restart this run';
        while (!focused()) await frame();
        interrupted = false;
        start = await frame();
        continue;
      }
      if (origin == null && at - start >= warm) origin = at;
      if (origin != null && !document.hasFocus()) foreground = false;
      const elapsed = origin == null ? at - start - warm : at - origin;
      scene.frameAt = at;
      scene.worldTime = 100 + elapsed / 1000;
      scene.windSeconds = atSea - 10 + elapsed / 1000;
      const before = performance.now();
      view.render(scene);
      const work = performance.now() - before;
      const stats = canvas.raxStats;
      if (canvas.dataset.engine === 'lost') throw Error('Graphics device lost');
      if (!stats) {
        if (elapsed < 0) continue;
        throw Error('No frame from ' + canvas.dataset.engine);
      }
      if (canvas.width !== width || canvas.height !== height || view.densityNow() !== 1)
        throw Error('Renderer cannot sustain the requested canvas');
      renderer ??= stats.backend;
      scale ??= stats.worldScale;
      stereo ??= stats.stereo;
      if (renderer !== stats.backend || scale !== stats.worldScale || stereo !== stats.stereo)
        throw Error('Render mode changed during the test');
      if (stereo || scale !== .6) throw Error('Expected one view at 60% world scale');
      const text = elapsed < 0 ? 'Warming up' : Math.ceil((duration - elapsed) / 1000) + ' s';
      if (text !== label) {
        label = text;
        status.textContent = renderer + ' · ' + text;
      }
      if (origin != null) frames.push({ at, work, draws });
      if (elapsed >= duration) break;
    }
    const impact = frames.findIndex(f => f.at - origin >= 14000);
    const pool = frames.findIndex(f => f.at - origin >= 22000);
    if (impact < 1 || pool <= impact || pool >= frames.length - 1) throw Error('Incomplete wave');
    return {
      renderer, width, height, scale, stereo, density: 1, foreground, total: summarize(frames),
      engineVersion: navigator.userAgent.match(/(?:Firefox|Chrome)\/([0-9.]+)/)?.[1],
      approach: summarize(frames.slice(0, impact + 1)),
      impact: summarize(frames.slice(impact, pool + 1)),
      pool: summarize(frames.slice(pool)),
    };
  } finally {
    removeEventListener('blur', lost);
    document.removeEventListener('visibilitychange', lost);
    view.destroy();
  }
}

async function finish() {
  let result;
  try {
    result = await measure();
    status.textContent = result.renderer + ' · ' + result.total.fps + ' FPS · ' +
      result.total.stalls + ' stalls · ' + result.total.skipped + ' skipped draws';
  } catch (error) {
    console.error(error);
    result = { error: String(error.message).slice(0, 160) };
    status.textContent = result.error;
  }
  document.body.classList.add('done');
  try {
    const response = await fetch('./result', {
      method: 'POST', headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(result), credentials: 'omit',
    });
    if (!response.ok) throw Error('report');
    document.title = 'AC · Bowl complete';
  } catch {
    status.textContent += ' · AC did not receive this run';
  }
}
finish();
