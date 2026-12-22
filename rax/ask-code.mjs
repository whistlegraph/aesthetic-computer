// Protocol shared by the listener and the queue. Deployment, account,
// transport, storage, worker and test harness code stay outside this set.
export const gameplay = new Set(`
  match world view client bike board-models bowl-chalk bowl-groove bowl-ship
  bowl-soccer bowl-texture bowl-walk bowl-wash chalk-tool chalk-trail dock
  flagstones footwork gait hop-preview hud hud-pack hud-strokes landing map
  meteors monowheel movement-input orbits outline panel park platform-material
  pool-view radio-field rc-cars rc-view ride-geometry rig rope rounds sea-return shadow
  skate-bowl skate-sfx skateboard-model skateboard sky-dome sky soccer-panels
  solids spin spray-particles trampoline trampoline-clock trampoline-props
  trick-hud water-motion water-sfx weather wings
`.trim().split(/\s+/).map(name=>name+'.mjs'));

export const regression = file => typeof file === 'string' && /^test\/[a-z][a-z0-9-]{1,55}\.test\.mjs$/.test(file);
export function codeFiles(files) {
  return Array.isArray(files) && files.length >= 2 && files.length <= 9 &&
    new Set(files).size === files.length && files.every(f=>gameplay.has(f) || regression(f)) &&
    files.filter(regression).length === 1;
}

// Only fixed labels can cross the worker boundary. Test output, model
// replies and exception messages stay off the private board and journal.
const details = new Map([
  ['tests', ['peer','regression','suite','browser']],
  ['scope', ['review','no edits','edit mismatch']],
  ['model', ['source limit','timeout','no answer']],
]);
export const askDetail = (reason,detail) => details.get(reason)?.includes(detail) ? detail : undefined;
