// Protocol shared by the listener and the queue. What a player sees, hears
// and handles is in this set. Deployment, account, pairing, shop, chat,
// microphone, camera, transport, storage, object sandbox, worker and test
// harness code stay outside it.
export const gameplay = new Set(`
  air armory balloon-props balloons bang-nade bank-reflection bank-stone
  basement battlefield-art battlefield-stones battlefields bike
  binocular blackout-art blackout-blood blackout-creature blackout-enemies
  blackout-kit blackout-light board-models bop boss-shape bowl-chalk bowl-drop
  bowl-groove bowl-light bowl-paint bowl-samples bowl-ship bowl-soccer
  bowl-surface bowl-texture bowl-walk bowl-wash bowl-windows brisk camera-tape
  bear-voice chalk-tool chalk-trail chunky-font client clothing controller cuts
  death-show demo-camera device dive dock drone-parts drone-sfx drone-training
  elevator emotes enemies eye-fusion field-calls fire-lettering flags
  flagstones flower-cast flower-dome flower-finish flower-fire flower-garden
  flower-lines flower-meshes flower-music flower-rig flower-score flower-seeds
  flower-shader flyover footwork freaky-flower freecam fungus-room
  fungus-stone fungus-stone-paint fur fur-shader gait gamepad geyser glass
  glow-stones goo gore guest-eye gyro hair handle-hint heads-round heads-show
  high-bar high-bar-view highlight hitboxes holiday hop-preview hud hud-pack
  hud-strips hud-strokes jungle jungle-art jungle-door jungle-door-paint
  jungle-medallion jungle-portal laklok-marquee landing lattice lens-grade
  lens-host lens-host-gl lens-water light-shader light-volume line-kernel
  line-tramp map marble-mirror match maypole menu-controls meteors midlife
  midlife-view monowheel mouse-sound movement-input nade-throw neon no-signal
  obby obby-grip obby-playback obby-shapes obby-speakers obby-spring
  obby-stones office-furniture office-props orbits outline pad-art pad-colour
  paint panel park pitch planet platform-material pool-life pool-shader
  pool-view pop povkite project radial radio-field radio-visualizer rag-view
  rail-arcade rail-bank ribbons rax-mark raxball-board raxball-display raxball-effects
  raxball-playback raxball-preview raxbowlpole raxbear raxbear-body raxette
  raxette-playback raxette-preview rc-cars rc-view reticle ride-geometry rig
  rocket-calls rocket-fire rocket-show rocket-wave rope rounds rox-model
  roz-kernel roz-tramp roz-wallpaper rumble saber-model scene-canvas
  scheme-line scheme-scroll schemes screen-lod sea-return sfx shadow sights
  skate-bowl skate-sfx skateboard skateboard-model skin sky sky-dome skylight
  smash smash-sfx smoke snow-sim snowball snowbed soccer-panels solids
  sound-sight spatial-audio spectator-models spin spine spray-flight
  spray-particles stage-clouds stage-flag stage-furniture stalls stone-glyphs
  stone-plug stone-screen stone-song studio-platforms sunglass-lens sunglasses
  symbols texture-keys textures title-pad torch touch touch-art trail-cam
  tramp-alphabet tramp-animals tramp-bowl tramp-gpu tramp-ink trampoline
  trampoline-clock trampoline-combo trampoline-props trick-hud
  videotramp view vox-arp walkway-piano water-motion water-sfx
  weather wings world world-label wrist wrist-pickup zombie-art zombie-loop
  zombie-voice
`.trim().split(/\s+/).map(name=>name+'.mjs'));

export const regression = file => typeof file === 'string' && /^test\/[a-z][a-z0-9-]{1,55}\.test\.mjs$/.test(file);
// A code ask changes at least one gameplay module and adds one new test. It
// may also update existing tests whose expectations the ask itself changes
// (2026-12-31, @jeffrey: "why cant they be / can't our system take asks like
// those from now on": removing Raxbear and moving where a round's guns come
// from were both declined because the tests that pin today's behavior were
// read-only). Which test is the new one is checked where the base is known:
// applyEdits (bin/ask-code.mjs) and inspect (bin/ask-candidate.mjs).
export const CODE_FILES = 12, CODE_TESTS = 6;
export function codeFiles(files) {
  if (!Array.isArray(files) || files.length < 2 || files.length > CODE_FILES ||
    new Set(files).size !== files.length || !files.every(f=>gameplay.has(f) || regression(f))) return false;
  const tests = files.filter(regression).length;
  return tests >= 1 && tests <= CODE_TESTS && tests < files.length;
}

// Only fixed labels can cross the worker boundary. Test output, model
// replies and exception messages stay off the private board and journal.
const details = new Map([
  ['tests', ['peer','regression','suite','browser']],
  ['scope', ['review','no edits','edit mismatch']],
  ['model', ['source limit','timeout','no answer']],
]);
export const askDetail = (reason,detail) => details.get(reason)?.includes(detail) ? detail : undefined;
