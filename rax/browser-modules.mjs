// Browser code served by Rax. Adding a module here changes the page's
// import map without changing the server process. Only the entries in
// liveModules can also replace code in a running page.
export const liveModules = [
  'lens-water.mjs', 'laklok-marquee.mjs', 'hud-strips.mjs', 'chat-label.mjs',
  'scheme-line.mjs', 'scheme-scroll.mjs', 'raxball-board.mjs', 'raxball-effects.mjs',
  'release-notice.mjs',
];

export const browserModules = [
  'favicon',
  'pair',
  'pair-number',
  'nade-throw',
  'pair-badge', 'guest-title', 'title-pad', 'handle-alert', 'handle-hint',
  'guest-eye', 'live-channels',
  'reticle', 'rocket-fire', 'rocket-show', 'rocket-calls', 'field-calls', 'zombie-voice', 'rocket-wave', 'rox-model', 'fireworks', 'fireworks-show',
  'pair-desk',
  'pair-card',
  'pair-voice',
  'pair-view',
  'client', 'entry-client', 'release-catalog', 'release-notice',
  'view', 'povkite', 'tiktok-ui', 'live-connect', 'stream-wall', 'studio-platforms',
  'departure',
  'spectate', 'spectator-state', 'spectator-scene', 'spectator-models', 'spectator-puppet',
  'pool-view', 'glow-stones', 'stone-song', 'neon',
  'paint',
  'bowl-stream', 'bowl-drop', 'bowl-cache', 'bowl-surface', 'bowl-samples',
  'project',
  'presentation',
  'facecam', 'facecam-worker', 'facecam-pose', 'facecam-puppet', 'facecam-live',
  'mic-meter', 'mic-worklet', 'browser-speech', 'voice-ask', 'voice-tape', 'ask-word',
  'hop-preview', 'raxball-preview', 'raxball-display', 'raxette-preview',
  'net', 'movement-channel', 'movement-standby', 'route-race-client', 'direct', 'body-packet',
  'world', 'drone-training', 'drone-parts', 'scheme-scroll', 'scheme-line', 'office-furniture', 'office-props', 'stage-furniture', 'stage-clouds', 'skate-bowl', 'bowl-ship', 'raxbowlpole', 'high-bar', 'high-bar-view', 'rc-cars', 'raxbear', 'raxbear-body', 'bear-voice', 'fur', 'fur-shader', 'rc-view', 'bowl-wash', 'skylight', 'pool-life', 'meteors', 'water-motion', 'lens-water', 'cuts', 'rope', 'bowl-walk', 'bowl-tablet', 'bowl-groove', 'glass', 'flagstones', 'bowl-paint', 'spray-particles', 'spray-flight', 'bowl-texture', 'platform-material', 'bowl-chalk', 'chalk-tool', 'chalk-trail', 'ride-geometry', 'marble-mirror', 'bank-reflection',
  'objects',
  'object-language', 'armory', 'goo',
  'prompt',
  'connection', 'reconnect',
  'account',
  'agent', 'frame-sample',
  'bowl-sampler', 'bowl-worker', 'bowl-wake', 'bowl-jet',
  'agent-flight',
  'lattice',
  'controller',
  'freecam',
  'hud', 'hud-strips',
  'build-line',
  'radial',
  'touch', 'touch-art',
  'gyro',
  'immersive',
  'sfx', 'spatial-audio',
  'water-sfx',
  'mouse-sound', // 🖱️ the mouse heard (client.mjs)
  'highlight', 'world-label',
  'caller', // 📞 the speaker's picture and words, top left, while a line is said (view.mjs)
  'shout', // 📣 the letters a streak is shouted in, and how they jump (view.mjs)
  'pad-art', // 🎮 the drawing of the pad in the hand (view.mjs's controls)
  'death-reel', 'demo-camera', 'reel-format', 'reel-player',
  'boss-shape', 'wrist-share', 'wrist-pickup', 'wrist', // ⌚ the screen on the wrist: where it is, how fine, and its pixels (view.mjs, client.mjs)
  'kidlisp-wall', 'roz-wallpaper', 'radio-visualizer',
  'videotramp', 'tramp-bowl', 'tramp-alphabet', 'tramp-animals', 'tramp-ink', 'tramp-gpu', 'roz-tramp', 'roz-kernel', 'line-tramp', 'line-kernel',
  'screen-lod',
  'ball', 'bowl-soccer', 'trick-calls', 'trick-voice', 'soccer-panels', 'bowl-light', 'light-volume', 'light-shader', 'raxball-effects', 'raxball-playback', 'raxball-board',
  'bank-stone', 'stone-plug', 'heads-round', 'heads-show', 'raxette', 'raxette-playback', 'saber-model', 'ff80-mesh', 'flower-meshes', 'flower-cast', 'flower-rig', 'flower-fire', 'freaky-flower',
  'flower-lines', 'flower-score', 'flower-finish', 'flower-shader', 'pool-shader', 'flower-dome', 'flower-music',
  'flower-seeds', 'flower-garden',
  'obby', 'torch', 'obby-grip', 'bell-grip', 'obby-shapes', 'obby-spring', 'obby-stones', 'obby-speakers', 'obby-playback', 'stone-glyphs', 'fire-lettering',
  'bang-nade',
  'balloons', 'balloon-props', 'stage-flag',
  'weather', 'holiday', 'snowball', 'pitch', 'snow-sim','snowbed', 'geyser', 'maypole', 'ribbons', 'brisk', 'ghosts', // 🎄
  'times', 'times-view', 'times-voice', // ✖️ the origin's tower of trampolines
  'air',
  'planet',
  'lens-host', 'lens-host-gl', 'lens-grade', 'binocular', 'eye-fusion', 'sunglass-lens', 'scene-canvas', // 🔭 the lens on the card: WebGPU, and WebGL 2 where there is none
  'flyover', // 🛫 a drone's idle tour // 🔭 the lens on the card // 🌍 the small planet's sums (project.mjs, view.mjs, freecam.mjs)
  'diagnostics-client', 'audio-health',
  'stalls',
  'wire', // 📡 the wire, watched: each lane's numbers, for the ` panel and /wire
  'profiler',
  'resident',
  'death-show',
  'radio-field',
  'smoke', // 🌫️ a puff as hot air in the wind, and how much shows through it
  'frame-guard', // 🩹 frames that throw in a row: shed what is optional, then say so
  'idle-sleep', // 🌙 the room under a still prompt holds its picture
  'rounds', // 🔫 rounds in flight, flown on and fired at once
  'gore', 'gore-goo', 'gore-body', 'rag-view', // 🩸 ragdolls, gibs, spurts and splats
  'park',
  'bop',
  'noodle', // 🍝 pool noodles: their measurements and the foam the page steps
  'footwork', 'landing', 'spin', 'trick-hud', 'trampoline-combo',
  'emotes', // 🙋 a body's emotes: which there are and how they hold the arms (match.mjs, view.mjs)
  'spine', // 🫁 a body's trunk breathing and bending on its spine (view.mjs)
  'clothing',
  'wings', // 🦋 the butterfly-wing backpack: its flight, hits and drawing
  'phones', // 🎧 the headphones: the loudness that throws a head, its cord and its drawing
  'rax-mark', // 🟥🟩🟦 the rax mark, its X the axes (the invite's caption, view.mjs)
  'gait', // 🦶 a body's rig and its feet, each kept where it is put down (view.mjs)
  'schemes',
  'elevator', 'basement',
  'notepat-screen',
  'kiosks-plan', // 🧩 which kiosks stand where
  'panel', 'stone-screen', // 🖼️ world panels, and the pieces on them
  'dock', // 🖥️ going in to a screen: its sums
  'pieces/keypad', 'pieces/midi-pad',
  'pieces/asks', 'pieces/pool-panel', 'pieces/oskie-panel', 'oskie-stream', 'pieces/oskie-worker', 'pieces/oskie-scene', 'pieces/cop',
  'no-paint', 'no-paint-client', 'no-paint-model', 'no-paint-sound',
  'rail-bank', 'rail-arcade', 'pieces/rail-rules', 'pieces/rail-ink', 'pieces/rail-stage', 'pieces/rail-cast', 'pieces/rail-worlds', 'pieces/rail-game', 'pieces/rail-radio', 'walkway-piano',
  'drift-client', 'pieces/drift-track', 'pieces/drift-rules',
  'pieces/tower-dial',
  'ac-piece', // 🧩 real AC disks on world panels
  'prompt-layer', 'ac-window', // 🪟 whole AC pages on world panels
  'partitions', 'partition-chat', 'laklok-marquee', 'chat-label', 'chat-scroll', 'comment-voice', // 🧩 the cubes of the lattice that are rooms of their own, 💬 and a partition's chat joined to one of AC's
  'dive', // 🤿 the cliff over deep water: its measurements and drawing
  'fungus-room', 'fungus-stone', 'fungus-stone-paint', // ✏️ Fungushead's room, out of the drawing: its measurements and drawing, and the picture stone in the bowl that leads to it
  'blackout-light', 'blackout-enemies', 'blackout-creature', 'blackout-art', 'blackout-kit', 'blackout-blood',
  'beretta', 'beretta-kit', 'battlefields', 'zombie-loop', 'battlefield-art', 'battlefield-stones', 'zombie-art', // Foundry and Silt
  'jungle', 'jungle-art', 'jungle-medallion', 'jungle-door', 'bowl-windows', 'jungle-door-paint', 'jungle-portal', 'trail-cam',
  'solids',
  'sky',
  'sky-dome', 'mime-sky', 'outline', 'midlife', 'midlife-view', 'gib-showroom', 'gib-place', 'gib-kind', 'gib-mirror', 'gib-tee', 'gib-models', 'sea-return', 'gib-t', 'gib-t-product', 'gib-gear', 'gib-handle', 'gib-tag', 'gib-print', 'gib-replay', 'menu-controls', 'pop', 'sunglasses',
  'shadow',
  'flags', // 🏳️ a flag by each name: where they connect from (bin/flags.mjs)
  'ywft-bold', 'ywft-hud', // 🔤 YWFT Processing Bold as pixels, for the big words (bin/ywft-font.mjs)
  'unifont', // 🔤 GNU Unifont for nearby $labels and the mirror hint (bin/unifont-font.mjs)
  'orbits', // 🪐 the planets going round (view.mjs's sky)
  'bike', 'monowheel', 'skateboard', 'skateboard-model', 'skate-sfx', 'no-signal', 'device', 'drone-sfx', 'sound-sight', 'pad-colour', 'board-models', 'trampoline', 'trampoline-clock', 'trampoline-props', 'handle-style',
  'skin', 'texture-keys', 'textures', 'texture-loaders', 'texture-demo', // 🖼️ textures: models' skins, their sources, the cube
  'smash', 'smash-sfx', // 💥 what breaks, lands and goes off, and its sound (sfx.mjs fetches it)
  'symbols', // ✳️ rax's own small marks (view.mjs draws them)
  'real-place', // 🗺️ a real place's land, streets and buildings, drawn when a page asks for one (?place=; bin/osm-place.mjs)
  'sights', // 🎯 a gun held by its own sights (view.mjs)
  'profile', 'portrait', // 🖼️ flat pictures taken from the models (view.mjs)
  'rumble', // 🫨 a controller's motors, on a hit, a death and your own shot (the Mac app plays the trigger motors)
  'voice', 'vox-arp', 'vox-fetch', 'vox-song', 'release-voice', 'ball-calls', // 🗣️ the spoken lines' player (voice.mjs; its clips are below)
  'enemies', // 👹 enemies as records: their names, laws and KidLisp bodies (match.mjs steps them, view.mjs draws them)
  'hud-strokes', 'hitboxes', // 🔲 the volumes the room's sums are done on, for the debugging layer (view.mjs draws them, match.mjs reads its sizes from it)
];
