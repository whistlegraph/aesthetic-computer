import { freshComments, viewerName, hostComment } from './tiktok-chat.mjs';
import { studioReader } from './studio-reader.mjs';
import { studioPlatforms } from './studio-platforms.mjs';
import { broadcastOwner, tiktokStation } from './tiktok-station.mjs';
import { emoteOf } from './emotes.mjs';
import { openEntrance, shopSpawn, shopEntry, throughShopExit, shopExit } from './gib-place.mjs';
import { GIB_ROOM, FOUNDRY, PARTITIONS, latticeCentre, sightOffset, roundRouter } from './partitions.mjs';
import { readFace } from './wrist-share.mjs';
import { raceHome, raceRelay } from './route-race.mjs';
import { RACE_HOSTS } from './route-race-client.mjs';
import { movementBackups } from './movement-backup.mjs';
import { MovementInput } from './movement-input.mjs';
import { movementPeer, warmMovementPeer } from '../lith/rax-movement-peer.mjs';
import { timedMP3Blocks } from '../system/public/ac-radio/stream.mjs';
import { stationFeeds } from '../system/public/aesthetic.computer/lib/station-feeds.mjs';
import { POOL_PANEL, OSKIE_PANEL } from './bowl-walk.mjs';
import { pianoProgram, VOICE_PANEL } from './bell-grip.mjs';
import { oskieRelay } from './oskie-stream.mjs';
import { rides } from './pieces/rail-rules.mjs';
import { flowerEaterBundle } from './flower-eater-bundle.mjs';
import { cabinetAt, cabinetFor, driftCabinets } from './rail-bank.mjs';
import { railRoom } from './rail-room.mjs';
import { driftRoom } from './drift-room.mjs';
import { noPaintRoom } from './no-paint-room.mjs';
import { paintRecordings } from './no-paint-sound.mjs';
import { DRONE_RESPAWN_MS, EVENT_TICKS, skyEntry, BARE_STAGE, PLAIN_ROOF, COMPETITIVE, isBowl, FOCUSED_BOWL, HOLIDAY_BOWL, ICE_BOWL, TIMES_BOWL, bowlFocused } from './world.mjs';
import { FairPlay, games, signedPlayer } from './fair-play.mjs';
import { courtView, spectatorsPaused } from './competitive-view.mjs';
import { CourtReview } from './court-review.mjs';
import { rackFor } from './armory.mjs';
import { BASEMENT, cellarFixtures, STAIR, stairHeight, stairPassage } from './basement.mjs';
import http from 'node:http';
import { commitInfo, deployPhase, deployStageAge } from '../lith/release-info.mjs';
import { stateHome } from './env.mjs'; // first: it reads the old DOOL_* names
import { tailDevLog } from './dev-log.mjs';
import { readFile, stat } from 'node:fs/promises';
import { fileURLToPath } from 'node:url';
import { resolve, dirname } from 'node:path';
import { createRequire } from 'node:module';
import { attachSocketRoute } from '../lith/socket-routing.mjs';
import { sharedZoom } from './flyover.mjs';
import { Room, keepsSeat, microphoneAllowed } from './room.mjs';
import { RejoinPositions, rejoinKey } from './rejoin.mjs';
import { SchemeHandoff, playingScheme } from './scheme-handoff.mjs';
import { GeographyStore, fromWorld, BLOCK, LOTS, lot, blockAt, blockId, blockIndex, parseBlock, isGrounds } from './geography.mjs';
import { edgeAt, landing, SPAN, wrap, onLap } from './park.mjs';
import { createHorde, ZOMBIE } from './horde.mjs';
import { createBowlSoccer } from './bowl-soccer.mjs';
import { HATCH_HOMES } from './heads-round.mjs';
import { saberEvent } from './raxette.mjs';
import { tide } from './bowl-ship.mjs';
import { createDispenser, clearPass, DISPENSER_WALL, MAX_BALLS, FLIGHT_TICKS, carry as carryBall, liftOf } from './ball.mjs';
import { readFileSync as readBall, existsSync as fileThere } from 'node:fs';
import { auditBowl } from './bowl-audit.mjs';
import { recordBowl } from './tape.mjs';
import { tapeSender } from './tape-link.mjs';
import { mkdir as mkdirBall, writeFile as writeBall, rename as renameBall } from 'node:fs/promises';
import { MAX_FOCUS_ZOOM, OBJECT_PROXY_DISTANCE } from './screen-lod.mjs';
import { objectBoxes, distantBoxes } from './objects.mjs';
import { livePages } from './live-pages.mjs';
import { raxMarkSVG } from './rax-mark.mjs';
import { renderDecree } from './io-decree.mjs';
import { guideHead } from './meta/guide.mjs';
import { steamAvailability, steamStore } from './steam-store.mjs';
import { WEATHER_URL, CLEAR, weatherAt, holidayWeather, iceWeather, read as readWeather } from './weather.mjs';
import { RIBBONS } from './ribbons.mjs';
import { hungFor } from './orbits.mjs';
import { atriumRoof, aloft, storeyWindows, towerSides, SLAB, clearOfCar, altitude, floorsNear, rideSeconds, rideEase, shutTicks, ROOF, roofOf, roofNumber, roofWalls, storeyAt, storeyOf, PARAPET } from './elevator.mjs';
import { TowerStore, GROUND, floorRoom, isFloorRoom, carTo, carWalls, lobbyWalls, inCar, CAR_ARRIVAL, CAR, CAR_Z, LOBBY_FRONT, DOOR } from './tower.mjs';
import { kioskPlan } from './kiosks-plan.mjs';
import { isArena, LEDGES } from './bop.mjs';
import { handleColors } from './handle-style.mjs';
import { BowlPaintStore } from './bowl-paint-store.mjs';
import { BowlHistory } from './bowl-history.mjs';
import { pageTiles } from './bowl-stream.mjs';
// 📦 The most a snapshot may be and still go down the datagram lane whole (2026-12-14: 964 bytes in a quiet room).
const SNAPSHOT_DATAGRAM = 1150;
// Avoid queuing each small tick behind async zlib work on the shared pool.
const COMPRESS_GAME_BYTES = 8 * 1024;
import { ObjectStore } from './object-store.mjs';
import { Builders, GUEST_BUILDS } from './builders.mjs';
import { createDiagnostics } from './diagnostics.mjs';
import { framePaceRow, stallRow } from './stalls.mjs';
import { stallCauses, wireRow, wireSummary, relaySummary, snapshotHeld } from './wire.mjs';
import { wireKeep } from './wire-keep.mjs';
import { ROUTE_PROBE } from './direct.mjs';
import { automatedVisit, visitReferrer } from '../system/public/aesthetic.computer/lib/visit-model.mjs';
import { createWalks } from './walks.mjs';
import { entryCounts } from './entry-counts.mjs';
import { ScoreStore } from './scores.mjs';
import { StageActions } from './stage-actions.mjs';
import { originEpisode, lines as episodeLines } from './origin-episode.mjs';
import { createTapes } from './tapes.mjs';
import { labBuilder, inLab, LAB_BAYS, bayAt, MAX_PLAYERS, HZ, HORIZON, DEBUG_RATES, PROTOCOL, PROTOCOLS, halfOf, clamp, CHALK, CFG, ONE_ROOM, HOME_ROOM, CONJURE_MS, placeFor, worldPlace, slabOf, roofBoxes, STAGE, TOWER_DIAL } from './world.mjs';
import { TRAINING_SIGN_IN } from './drone-training.mjs';
import { devicePose, deviceStop, DEVICE_EVERY_MS, DEVICE_FRESH_MS, DEVICE_REBUILD_MS, bodyRows, bodyRowsFor } from './net.mjs';
import { BODY_PACKET_VERSION, encodeBodyPacket } from './body-packet.mjs';
import { schemeFor } from './schemes.mjs';
import { DIVE_ROOM, diveSpawn } from './dive.mjs';
import { battlefield, fieldSpawn, zombieField, FOUNDRY_MAT } from './battlefields.mjs';
import { ZombieWaves } from './zombie-waves.mjs';
import { Trampoline } from './trampoline.mjs';
import { JUNGLE_ROOM } from './jungle.mjs';
import { popOut } from './jungle-door.mjs';
import { bowlWindows, portalArrival, windowById } from './bowl-windows.mjs';
import { canStep, tellWindows, windowAim } from './window-view.mjs';
import { FUNGUS_ROOM, FUNGUS_ARRIVALS, fungusSpawn } from './fungus-room.mjs';
import { DRAWN_MISSION } from './enemies.mjs';
import { handsValid, headValid } from './immersive.mjs';
import { pageBuild, contentStamp, watchReleases, movingThroughRelease } from './page-build.mjs';
import { createPublicKey, randomBytes, randomUUID, verify as verifySignature } from 'node:crypto';
import { verifyAccount } from '../aesel/src/account-access.mjs';
import { deviceAuthorization } from './pair-device.mjs';
import { AgentLane } from './agent-lane.mjs';
import { askFleet, fleetCommand } from './ask-fleet.mjs';
import { CHAT_MAX } from './prompt.mjs';
import { AeselQueue, STATUSES as QUEUE_STATUSES } from './aesel-queue.mjs';
import { AskTapes, MAX_BYTES as ASK_AUDIO_MAX, audioKey, spacesStore, wavSeconds } from './ask-audio.mjs';
import { GHOSTS, createGhosts, readPost, bowlOpen, webBodies } from './ghosts.mjs';
import { ASKS } from './ask-word.mjs';
import { ballCommentary, raxballVoice } from './raxball-voice.mjs';
import { countKey, trickWatch, TRICK_GAMES } from './trick-calls.mjs';
import { createCross } from './cross-tricks.mjs';
import { createWeatherCross } from './cross-weather.mjs';
import { releaseSpeech } from './release-catalog.mjs';
import { installedRelease } from './release-record.mjs';
import { createChatVoices, releaseRecording } from './vox-line.mjs';
import { localComments } from './vox-comment.mjs';
import { validReticle } from './reticle.mjs';
import { validPose } from './facecam-live.mjs';
import { gibTKey, issueGibT, phoneProof } from './gib-t-ticket.mjs';
import { createPairing, ipOf, jsonBody } from './pairing.mjs';
import { createCommunalNotepat } from './communal-notepat.mjs';
import { createKiosks } from './kiosks.mjs';

const here = dirname(fileURLToPath(import.meta.url));
// Lith installs this dependency in production; standalone development can resolve root's copy.
const { WebSocketServer, WebSocket } = createRequire(
  new URL('../lith/package.json', import.meta.url),
)('ws');
// The page identifies the files it booted with, including a Rax-only release or a local module edit.
async function servedPage() {
  const full = resolve(here, '../system/public/.commit-ref'), pages = resolve(here, '.served');
  const [site, rax] = await Promise.all([stat(full).catch(() => null), stat(pages).catch(() => null)]);
  const [ref, record, { build, stamps, live }] = await Promise.all([
    site ? readFile(full, 'utf8').catch(() => 'local') : 'local',
    rax ? readFile(pages, 'utf8').catch(() => '') : '',
    readBuild(site,rax),
  ]);
  const revision = ref.trim();
  const release = installedRelease(revision, record, !site || rax?.mtimeMs > site.mtimeMs);
  const { sha } = release;
  const version = /^[a-f0-9]{7,40}$/i.test(sha) ? sha.slice(0, 10) : 'local';
  return { revision, version, build, stamps, live, ...release };
}
async function servedCommit({ sha, date, author, message, changes }) {
  if (message) return { hash: sha.slice(0, 7), date, author, message, changes };
  const commit = await commitInfo(here, sha);
  return changes?.length ? { ...commit, changes } : commit;
}
const fixedAssets = new Map([
  ['/', ['index.html', 'text/html']],
  ['/release-follow.mjs', ['release-follow.mjs', 'application/javascript']],
  ['/aesel/pixel.woff', ['../system/public/aesel/pixel.woff', 'font/woff']],
  ['/manual.mjs', ['manual.mjs', 'application/javascript']],
  ['/auth0/card.css', ['../system/public/auth0/card.css', 'text/css']],
  ['/auth0/handle.css', ['../system/public/auth0/handle.css', 'text/css']],
  ['/manual.css', ['../system/public/raxdocs.css', 'text/css']],
  ['/radio-stream.mjs', ['../system/public/ac-radio/stream.mjs', 'application/javascript']],
  ['/precise.svg', ['../system/public/aesthetic.computer/cursors/precise.svg', 'image/svg+xml']],
  ['/spectate', ['spectate.html', 'text/html']],
  ['/wasm/project.mjs', ['wasm/project.mjs', 'application/javascript']],
  ['/wasm/project.wasm', ['wasm/project.wasm', 'application/wasm']],
  ['/wasm/strokes.wasm', ['wasm/strokes.wasm', 'application/wasm']],
  ['/live-connect', ['live-connect.html', 'text/html']], // 🎚️ where a channel's sign-in popup lands (/live connect, tiktok-ui.mjs)
  ['/pair', ['pair.html', 'text/html']], // 📱 the phone's side of a pairing (pairing.mjs)
  // 🔗 For whoever finds rax.ac: search engines, link previews and models (meta/llms.txt). The preview art itself is on the assets CDN (index.html).
  // Public IndexNow ownership proof for rax.ac.
  ['/9f20b9b1df25e2002d9e0508765cb73c.txt', ['meta/9f20b9b1df25e2002d9e0508765cb73c.txt', 'text/plain; charset=utf-8']],
  ['/about', ['meta/about.html', 'text/html; charset=utf-8']],
  ['/robots.txt', ['meta/robots.txt', 'text/plain; charset=utf-8']],
  ['/sitemap.xml', ['meta/sitemap.xml', 'application/xml']],
  ['/llms.txt', ['meta/llms.txt', 'text/plain; charset=utf-8']],
  ['/whistlegraph-butterfly.png', ['whistlegraph-butterfly.png', 'image/png']],
  ['/whistlegraph-factory.png', ['whistlegraph-factory.png', 'image/png']],
  ['/raxball.webm', ['raxball.webm', 'video/webm']],
  ['/favicon.png', ['meta/favicon.png', 'image/png']],
  ['/favicon.ico', ['meta/favicon.png', 'image/png']],
  ['/apple-touch-icon.png', ['meta/apple-touch-icon.png', 'image/png']],
  ['/browser-modules.mjs', ['browser-modules.mjs','text/javascript']],
  ['/scream.mp3', ['scream.mp3', 'audio/mpeg']], // 😱 a real scream, for a fall off the roof (sfx.mjs fallScream)
  ['/tablet-voice.mjs', ['tablet-voice.mjs','text/javascript']],
  // The stone uses the same sandbox and .oskie format as the AC player.
  ...['format', 'runtime', 'engine-runtime', 'screen-fx', 'webgpu-scene'].map(name =>
    [`/oskie/${name}.mjs`, [`../system/public/oskie/${name}.mjs`, 'text/javascript']]),
  ['/oskie/examples/nopaint.oskie', ['../nopaint/oskie/nopaint.oskie', 'application/vnd.aesthetic.oskie+json']],
  ...Object.entries(paintRecordings).map(([key,name]) => [
    '/sounds/no-paint/'+key+'.webm', ['../system/public/nopaint.art/media/'+name+'.webm','audio/webm'],
  ]),
  ['/oskie/examples/bell-garden.oskie', ['../system/public/oskie/examples/bell-garden.oskie', 'application/vnd.aesthetic.oskie+json']],
  ['/oskie/examples/flower-eater.oskie', [flowerEaterBundle, 'application/vnd.aesthetic.oskie+json']],
  ['/oskie/examples/island-crisis.oskie', ['../system/public/oskie/examples/island-crisis-engine-455.oskie', 'application/vnd.aesthetic.oskie+json']],
  ['/oskie/examples/drift-carts.oskie', ['pieces/drift-carts.mjs','application/vnd.aesthetic.oskie+json',
    {slug:'drift-carts',title:'Drift Carts',rule:'Two drivers. WASD and arrows. Brake through bends and release to boost.'}]],
  ...[{slug:'cop',title:'COP'}, ...rides].map(ride => [
    '/oskie/examples/'+ride.slug+'.oskie',
    [ride.slug==='cop' ? 'pieces/cop.mjs' : 'pieces/rail-game.mjs', 'application/vnd.aesthetic.oskie+json', ride],
  ]),
  ...['oskiewar-engine.js','scene3d.mjs','scene3d-webgl.mjs','oskiewar-sfx.mjs'].map(name =>
    [`/oskie/engine/${name}`, [`../xbox/live/${name}`, 'text/javascript']]),
  ['/oskie/engine/ComicRelief-Regular.woff2', ['../system/public/papers.aesthetic.computer/foundry/fonts/ComicRelief-Regular.woff2', 'font/woff2']],
  ['/sfx/dojo-punch.wav', ['../xbox/live/sfx/dojo-punch.wav','audio/wav']],
  ['/hair.mjs', ['../system/public/aesthetic.computer/lib/rax-hair.mjs', 'text/javascript']],
  ['/tape-strings.mjs', ['../system/public/aesthetic.computer/lib/pitch-string.mjs','text/javascript']],
  ['/scratch-physics.mjs', ['../system/public/aesthetic.computer/lib/scratch-physics.mjs','text/javascript']],
  ['/tape-stretch.mjs', ['../system/public/aesthetic.computer/lib/sound/tape-stretch.mjs','text/javascript']],
  ['/lib/baked-tape.mjs', ['../system/public/aesthetic.computer/lib/baked-tape.mjs', 'text/javascript']],
  ...['ada','bea','june','ruth'].flatMap(name=>[
    [`/media/silver-room/${name}.frames.gz`, [`../system/public/aesthetic.computer/media/silver-room/${name}.frames.gz`, 'application/gzip']],
    [`/sounds/silver-room-${name}.wav`, [`sounds/silver-room-${name}.wav`, 'audio/wav']],
  ]),
  ['/sounds/bowl-groove.wav', ['sounds/bowl-groove.wav','audio/wav']],
  ['/sounds/heads-voice.mp3', ['sounds/heads-voice.mp3','audio/mpeg']],
  ['/sounds/handle-voice.mp3', ['sounds/handle-voice.mp3','audio/mpeg']],
  ['/sounds/pair-voice.mp3', ['sounds/pair-voice.mp3','audio/mpeg']],
  ['/sounds/tramp-alphabet.mp3', ['sounds/tramp-alphabet.mp3','audio/mpeg']],
  ['/sounds/rocket-voice.mp3', ['sounds/rocket-voice.mp3','audio/mpeg']],
  ['/sounds/field-voice.mp3', ['sounds/field-voice.mp3','audio/mpeg']],
  ['/sounds/flower-voices.mp3', ['sounds/flower-voices.mp3','audio/mpeg']],
  ['/sounds/flower-protests.mp3', ['sounds/flower-protests.mp3','audio/mpeg']],
  ['/sounds/imab-pop.mp3', ['sounds/imab-pop.mp3','audio/mpeg']],
  ['/sounds/fire.mp3', ['sounds/fire.mp3','audio/mpeg']],
  ['/sounds/jungle-roar.mp3', ['sounds/jungle-roar.mp3','audio/mpeg']],
  ['/sounds/park-wheels.wav', ['sounds/park-wheels.wav', 'audio/wav']],
  ['/sounds/board-rev.wav', ['sounds/board-rev.wav', 'audio/wav']],
  ...['pipes', 'grate', 'water'].map(name => [`/sounds/${name}.mp3`, [`sounds/${name}.mp3`, 'audio/mpeg']]),
  // 🗣️ The game's lines, spoken (rax/voice/: @jeffrey's voice, made and tuned by generate.mjs): the list of them, and each clip it names. Read once as the server starts.
  ...[...episodeLines, ...['listen','wish','sky','whisper'].map(id => id + '-prutti'), 'roof','board','mount','push','bank','ollie','flip','double','out','end','roof-skater','out-skater'].map(id => [`/voice/episode/${id}.mp3`, [`voice/episode/${id}.mp3`, 'audio/mpeg']]),
  ...['post-tape', 'camera-tape', 'camera-monitor', 'episode-speech'].map(name => ['/'+name+'.mjs', [name+'.mjs','text/javascript']]),
  ['/director-account.mjs', ['../aesel/src/account-access.mjs', 'text/javascript']],
  ['/episode-hud.mjs', ['episode-hud.mjs', 'text/javascript']],
  ['/episode-deck.mjs', ['episode-deck.mjs', 'text/javascript']],
  ['/voice/manifest.json', ['voice/manifest.json', 'application/json']],
  ...(() => { try { return Object.values(JSON.parse(readBall(new URL('./voice/manifest.json', import.meta.url), 'utf8')).clips).map((c) => [`/voice/${c.file}`, [`voice/${c.file}`, 'audio/mpeg']]); } catch { return []; } })(),
  ...['aesel-guide-sprite', 'chunky-font', 'gamepad', 'drone-controls', 'note-colors', 'rax-audience', 'visit-model', 'hud-pack', 'vox'].map(name => [
    `/${name}.mjs`, [`../system/public/aesthetic.computer/lib/${name}.mjs`, 'text/javascript'],
  ]),
  ['/system/public/aesthetic.computer/lib/gamepad.mjs', ['../system/public/aesthetic.computer/lib/gamepad.mjs', 'text/javascript']],
  ['/system/public/aesthetic.computer/lib/drone-controls.mjs', ['../system/public/aesthetic.computer/lib/drone-controls.mjs', 'text/javascript']],
  ['/system/public/aesthetic.computer/lib/note-colors.mjs', ['../system/public/aesthetic.computer/lib/note-colors.mjs', 'text/javascript']],
  // 🎶 The singer of the wrist's lines (drone-sfx.mjs SONGS): AesthetiVox's worker, and the WORLD vocoder it loads from beside itself.
  ['/aesthetivox-worker.mjs', ['../system/public/aesthetic.computer/lib/aesthetivox-worker.mjs', 'text/javascript']],
  ['/aesthetivox.wasm', ['../system/public/aesthetic.computer/lib/aesthetivox.wasm', 'application/wasm']],
  ['/jszip.js', ['../system/public/aesthetic.computer/dep/jszip.min.js', 'text/javascript']],
  ['/qr.mjs', ['../system/public/aesthetic.computer/dep/@akamfoad/qr/qr.mjs', 'text/javascript']],
  ['/object-compiler.mjs', ['../xbox/live/object-lisp.mjs', 'text/javascript']],
  [
    '/handle-font.mjs',
    [
      '../system/public/aesthetic.computer/lib/pixel-font-data.mjs',
      'text/javascript',
    ],
  ],
  [
    '/auth0.js',
    [
      '../system/public/aesthetic.computer/dep/auth0-spa-js.production.js',
      'text/javascript',
    ],
  ],
  ...['scene3d', 'scene3d-webgpu', 'block-font'].map((n) => [
    `/engine/${n}.mjs`,
    [`../xbox/live/${n}.mjs`, 'text/javascript'],
  ]),
  [
    '/system/public/aesthetic.computer/lib/pmove.mjs',
    ['../system/public/aesthetic.computer/lib/pmove.mjs', 'text/javascript'],
  ],
  [
    '/pmove.mjs',
    ['../system/public/aesthetic.computer/lib/pmove.mjs', 'text/javascript'],
  ],
]);
const pages = livePages(here);
let assets = fixedAssets, catalog, scan, installed;
async function loadModules() {
  const next = await pages.modules(m => m);
  if (!next || next === catalog) return;
  const entries = next.browserModules.map(n => ['/' + n + '.mjs', [n + '.mjs', 'text/javascript']]);
  assets = new Map([...fixedAssets, ...entries]);
  catalog = next;
  scan = pageBuild(here, assets, Date.now, next.liveModules);
}
function readBuild(site, rax) {
  // A deploy writes its marker last. Between markers serve one settled
  // manifest, even when a poll arrives while the next files are unpacking.
  // A local checkout without a marker still picks up direct edits.
  const key = (site || rax) && [site,rax].map(f => f && [f.ino,f.size,f.ctimeMs,f.mtimeMs].join(':')).join('/');
  if (key && installed?.key === key) return installed.read;
  const read = loadModules().then(() => scan ? scan(!!key) : {build:null,stamps:{},live:null});
  installed = key && {key,read};
  read.catch(() => { if (installed?.read === read) installed = null; });
  return read;
}

// 🧵 The addresses a split screen's other views are loaded from (pair-desk.mjs `viewOrigin`): rax.ac under another name, to the browser a place of its own.
const VIEW_HOST = /^p[2-4]\.rax\.ac$/;
const isLightpanda = req => /\bLightpanda\b/i.test(req.headers['user-agent'] || '');
// Verification keys for the two broadcast cameras. No platform credential
// or account login is needed to show the lens.
const tvCameraKeys = [
  'MCowBQYDK2VwAyEACF3QLpylOpihVzh/YVxxUDX7vGlX+IQE3L/2KhtgRDw=',
  'MCowBQYDK2VwAyEA3uyOU7ot+/ySvlGBljpbL5qMMCtVBeh809saDhwM1wc=',
].map(key => createPublicKey({ key: Buffer.from(key, 'base64'), format: 'der', type: 'spki' }));

// Origin on Lith and the standalone server share the same persistent settings.
export function createRaxHomeServer({stateDir = stateHome(), ...options} = {}) {
  return createRaxServer({stateDir, ...options});
}

export function createRaxServer({
  cameraKeys = tvCameraKeys,
  steamListed = steamAvailability(),
  ballVoice = raxballVoice(),
  prefix = '',
  // The mount it answered at before a rename: pages are sent on to `prefix`
  // and sockets are taken as if they had asked there.
  alias = '',
  stateDir,
  // 👻 What a Roblox server must send with its bodies to trade them for ours (ghosts.mjs). None: /ghosts is not there.
  ghostsSecret = process.env.RAX_GHOSTS_SECRET,
  defaultBowlMode = process.env.RAX_BOWL_MODE || 'open',
  // The Open Cloud key the trampoline's boards are traded with (cross-tricks.mjs). None: no Roblox rows.
  robloxKey = process.env.ROBLOX_API_KEY,
  // These props are available to isolated previews, independent of the live mode.
  enableSideBowl = false,
  enableRC = false,
  builderToken = process.env.RAX_BUILDER_TOKEN,
  verifyIdentity = verifyAccount,
  sayFetch = (...args) => fetch(...args),
  loadChatFilter = async () => (await import('../shared/filter.mjs')).filterPlainText,
  readComment = localComments(),
  viewerCharacters = Number(process.env.RAX_STUDIO_ELEVEN_CHARS || 0),
  resolveHandleColors = handleColors,
  // 🧹 Who keeps the ground nobody owns: the plaza and the blocks' commons.
  keeper = process.env.RAX_KEEPER || 'jeffrey',
  fleet = process.env.AESEL_FLEET,
  // 📼 Given each line of the bowl's tape, a tick a line (tape.mjs): a function, or { write, …recordBowl's options }. Nothing is taped unless this is given.
  bowlTape = null,
  // 👥 Where the bowl's tape is sent for a shadow bowl to play (tape-link.mjs, shadow-box.mjs): wss://kc.rax.ac/rax/shadow/tape. Unset, the keeper may still name one (/bowl-shadow).
  shadowTo = process.env.RAX_SHADOW || '',
  // 🎙️ Where spoken asks' recordings are kept: { put(key, bytes, type), url(key), remove(key) } (ask-audio.mjs). Lith's Spaces when it has the keys.
  askAudio = spacesStore(),
  // 🔒 A floor or pod is arranged by its owner, the roof, plaza and blocks by
  // the keeper: the first gate of papers/arxiv-gated-making (2026-11-25).
  // RAX_OPEN_BUILD=1 opens every room to everyone, as 2026-11-23 to 11-25.
  openBuild = process.env.RAX_OPEN_BUILD === '1',
  // 🏠 One room (world.mjs ONE_ROOM): everyone lands in the plaza and no way
  // leads out. RAX_ONE_ROOM=0 or 1 says so outright; the tests, which still
  // cover the whole world's ways, run with it off unless they ask.
  oneRoom = process.env.RAX_ONE_ROOM ? process.env.RAX_ONE_ROOM === '1' : process.env.NODE_TEST_CONTEXT ? false : ONE_ROOM,
  // ✨ How long a conjuring stands there (ms).
  conjureMs = CONJURE_MS,
  // 🏢 Every handle on the network, oldest first, for the tower's floors.
  listHandles = async () => {
    const r = await fetch('https://aesthetic.computer/api/handles?limit=100000&order=created', { signal: AbortSignal.timeout(20000) });
    const data = await r.json();
    if (data.order !== 'created' || !Array.isArray(data.handles)) throw Error('handles are not in founding order');
    return data.handles;
  },
  publicURL = process.env.RAX_PUBLIC_URL,
  devLog = process.env.RAX_DEV_LOG,
  publishKidlisp = null,
  // ☠️ Where deaths are counted (deaths.mjs deathLedger): { count(handle, kind), read(handle) }. None given, none are.
  deaths = null,
  // 📡 Where a scheme's runs are told (game-events.mjs gameLedger): { play(live), result(live, result) }. None given, none are.
  gameEvents = null,
  gibKey = gibTKey(),
  gibPhonePost,
  diagnosticsEnabled = process.env.RAX_DIAGNOSTICS === '1',
  diagnosticWrite,
  debugClock = false,
  movementRTC = process.env.RAX_RTC === '1',
  devLogRooms = (process.env.RAX_DEV_LOG_ROOMS || 'studio').split(','),
  // Private local play may seat everyone without restrictions. Public
  // browsers request a limited seat only when the game is in front.
  guests = process.env.RAX_GUESTS === '1',
  guestPlay = process.env.RAX_GUEST_PLAY !== '0',
  pairDeviceClientId = process.env.RAX_PAIR_CLIENT_ID,
  pairLimits, // 📱 pairing.mjs PAIR_LIMITS, for a test
  // 🛰️ A satellite: a rax on another box (nearer some players) that keeps
  // only these rooms (satellite.mjs, ROOM_HOSTS in world.mjs). It takes
  // sockets from pages served by the hosts in `origins` as well as its own,
  // builds nothing (lith keeps the store) and sends nobody up to a roof it
  // does not have. Unset, this is the whole world: lith's rax.
  onlyRooms = process.env.RAX_ONLY_ROOMS ? process.env.RAX_ONLY_ROOMS.split(',') : null,
  origins = (process.env.RAX_ORIGINS || '').split(',').filter(Boolean),
  // 🌐 One world across hosts: which rooms another box keeps (lith: world.mjs
  // ROOM_HOSTS, passed by lith/rax-process.mjs; unset, every room is here),
  // the host this rax answers at, and home (lith) for a satellite's
  // neighbours. A walk into a room kept elsewhere hands the walker over with
  // a passage the other host fetches from this one (GET /passage).
  roomHosts = {},
  selfHost = process.env.RAX_SELF_HOST || 'aesthetic.computer',
  homeHost = process.env.RAX_HOME_HOST || 'aesthetic.computer',
  // 🔗 The link between hosts: a satellite takes it only from these addresses
  // (lith's own); lith dials each satellite at `linkURL`.
  linkFrom = (process.env.RAX_LINK_FROM || '').split(',').filter(Boolean),
  raceHosts = (process.env.RAX_RACE_HOSTS || '').split(','),
  linkURL = (host) => `wss://${host}/rax/link`,
  fetchPassage = async (host, receipt) => {
    const r = await fetch(`https://${host}/rax/passage?receipt=${encodeURIComponent(receipt)}`, { signal: AbortSignal.timeout(4000) });
    return r.ok ? r.json() : null;
  },
} = {}) {
  // One UTC timeline for every room on this process, including late arrivals.
  const lifecycle = { startAt: Date.now() + 4000, stopAt: 0, updateAt: 0, build: null, phase: 0, previousPhase: 0, phaseAt: 0 };
  function broadcastLifecycle(type = 'lifecycle', page) {
    const epoch = Date.now();
    const message = { type, lifecycle, epoch };
    if (page) Object.assign(message,{pageLive:page.live,version:page.version});
    if (type === 'restart') message.seconds = Math.max(0, (lifecycle.stopAt - epoch) / 1000);
    const keeping = type === 'restart' && new Set([...connections].filter(m => handoff.keeping(m)).map(m => m.ws));
    for (const ws of wss.clients) send(ws, keeping && keeping.has(ws) ? {...message, keepingGame:true} : message);
  }
  function observeBuild(page, announced = false) {
    const {build} = page;
    if (build === lifecycle.build) return;
    const changed = lifecycle.build !== null;
    lifecycle.build = build;
    if (changed || announced) {
      reloadAt = watchWindowUntil = 0;
      windowActive = null;
      lifecycle.updateAt = Date.now() + 1800;
      broadcastLifecycle('lifecycle',page);
    }
  }
  function announceShutdown(noticeMs = 5000) {
    if (!lifecycle.stopAt) {
      lifecycle.stopAt = Date.now() + (wss.clients.size ? noticeMs : 0);
      broadcastLifecycle('restart');
    }
    // A timer can fire just before the wall-clock deadline sent to players.
    return new Promise(resolve => {
      function finish() {
        const remaining = lifecycle.stopAt - Date.now();
        if (remaining > 0) setTimeout(finish, remaining);
        else resolve();
      }
      finish();
    });
  }
  const satellite = Array.isArray(onlyRooms) && onlyRooms.length > 0;
  const relayRevision = /^[a-f0-9]{7,40}$/.test(process.env.RAX_SATELLITE_REVISION)
    ? process.env.RAX_SATELLITE_REVISION : 'local';
  // Where a room is kept, when not here (null: here).
  if (oneRoom && !satellite) roomHosts = {}; // (🏠 one room: nothing is kept on another box)
  const keptAt = (room) => (satellite ? (onlyRooms.includes(room) ? null : homeHost) : roomHosts[room] || null);
  const peers = new Set([homeHost, ...Object.values(roomHosts)].filter((h) => h && h !== selfHost));
  if ((prefix && !/^\/[a-z0-9-]+$/.test(prefix)) || (alias && (!prefix || !/^\/[a-z0-9-]+$/.test(alias))))
    throw new Error('Invalid mount path');
  let simulationRate = 1;
  // ⏱️ A film shot offline (rax/film/shoot.mjs --offline): the room's clock stops taking wall time and advances only by app.clock.step(ms), one frame at a time.
  let stepRequests = [], stepping = false;
  const rooms = new Map();
  // 🔎 The bowl is audited for a while when the keeper asks (bowl-audit.mjs, for one bowl on several boxes):
  // GET /bowl-audit?seconds=N with the keeper's session starts it for N seconds (900 at the most) and GET
  // /bowl-audit reads what was seen (rax/bin/bowl-audit.mjs does both). On the box itself, a file does the
  // same: `touch <state>/bowl-audit.on` and bowl-audit.json beside it. It only reads the bowl.
  let bowlAudit = null, auditUntil = 0, auditSeen = null, taping = null;
  // 👥 The shadow's link. It is named by RAX_SHADOW, or by the keeper while the server runs (kept in
  // <state>/bowl-shadow.to across restarts). A bowl is taped from its birth or not at all, so a link
  // named now is used from the next time Origin is born: when it has stood empty, or the server starts.
  let shadowLink = null;
  const shadowFile = stateDir ? resolve(stateDir, 'bowl-shadow.to') : null;
  const nameShadow = (to) => {
    shadowLink?.close();
    shadowLink = /^wss?:\/\//.test(to) ? tapeSender(to, { WebSocket, onLost: () => taping?.stop() }) : null;
  };
  if (!satellite) { let to = shadowTo; if (!to && shadowFile) try { to = readBall(shadowFile, 'utf8').trim(); } catch {} nameShadow(to); }
  const bowlBorn = (match) => {
    match.enableSideBowl = enableSideBowl;
    match.enableRC = enableRC;
    if (bowlTape) return (taping = recordBowl(match, typeof bowlTape === 'function' ? { write: bowlTape } : bowlTape)).match;
    if (!shadowLink) { taping = null; return match; }
    const link = shadowLink;
    link.reset(`${Date.now().toString(36)}-${Math.random().toString(36).slice(2, 8)}`);
    return (taping = recordBowl(match, { write: link.write, most: 250 })).match;
  };
  const auditTimer = !satellite ? setInterval(() => {
    const on = Date.now() < auditUntil || (!!stateDir && fileThere(resolve(stateDir, 'bowl-audit.on'))), match = rooms.get(STAGE)?.match;
    if (on && match && bowlAudit?.match !== match) {
      bowlAudit?.audit.stop();
      bowlAudit = { match, audit: auditBowl(match) };
    }
    if (!bowlAudit) return;
    auditSeen = { at: Date.now(), ...bowlAudit.audit.report() };
    if (stateDir) writeBall(resolve(stateDir, 'bowl-audit.json'), JSON.stringify(auditSeen)).catch(() => {});
    if (!on) { bowlAudit.audit.stop(); bowlAudit = null; }
  }, 5000) : null;
  auditTimer?.unref();
  const freshComment = freshComments();
  // 🚪 Drones the keeper has sent away, by name (a browser's own, kept across its reconnects), until the server starts again (2026-12-03, @jeffrey: "can we kick siya drone? … close it").
  const barredDrones = new Set();
  // 📺 An FF1 runs rax twice: the page on the TV and a second, unseen one (2026-12-03: siya, then cuno). The unseen one, signed out and on the same
  // network as a signed-in FF1 page, is told to keep out (4005): no drone, no name, nobody looking on. A second pad's page and a second FF1 that signs in still come in.
  const shadowFF1 = () => {
    const seen = [];
    for (const r of rooms.values()) for (const [ws, m] of r.sessions) if (m.ff1 && m.ff1Where === 'top' && m.ip) seen.push([ws, m]);
    for (const [ws, m] of seen)
      if (!m.handle && !m.signedIn && seen.some(([, o]) => o !== m && o.handle && o.ip === m.ip) && ws.readyState === WebSocket.OPEN) { send(ws, { type: 'kicked', shadow: true }); ws.close(4005, 'shadow'); }
  };
  let roundResetAt = 0, reloadAt = 0, windowActive = null, watchWindowUntil = 0, checkWindowAt = 0;
  const runningScheme = () => handoff.pending() ||
    Array.from(rooms.values()).some(room => room.handoff || playingScheme(room.match));

  // Share one refresh time. Notify waiting pages on either edge of play,
  // including a new game starting during the countdown. The check expires
  // after the last interested browser stops asking.
  function releaseWindow(now) {
    const playing = !!lifecycle.stopAt || runningScheme();
    // 🏃 (Someone walking is not at a break either, for a minute at the most: page-build.mjs movingThroughRelease. 2026-12-19: three releases in twelve minutes reloaded the room eleven times, mid-bounce.)
    const active = playing || movingThroughRelease(now, lifecycle.updateAt,
      Array.from(connections, m => (m.seat >= 0 && m.lastSeatInputAt) || 0));
    if (playing) reloadAt = roundResetAt = 0;
    else if (active) reloadAt = 0;
    else if (!reloadAt || now > reloadAt + 2000) {
      const afterGame = windowActive || (roundResetAt && now - roundResetAt < 5000);
      reloadAt = now + (afterGame ? 1800 : 10000);
    }
    const state = { reset:roundResetAt, active, reloadAt, push:!!lifecycle.build };
    if (state.push && windowActive !== null && active !== windowActive) {
      const message = {type:'release-window', build:lifecycle.build, ...state};
      for (const ws of wss.clients) send(ws,message);
    }
    windowActive = active;
    checkWindowAt = now + 100;
    return state;
  }

  const connections = new Set();
  // Only these two fixed feeds need a same-origin stream for Web Audio.
  const radioOrigin = process.env.AC_RADIO_ORIGIN;
  const radioFeeds = new Map([...stationFeeds].map(([station, direct]) => [
    '/' + station + '.mp3',
    { url: radioOrigin ? new URL('/api/radio-live/' + station, radioOrigin) : direct, listeners: new Map(), active: null },
  ]));
  radioFeeds.set('/ac-radio.mp3', {
    url: new URL('/api/radio-live/ac', radioOrigin || 'http://127.0.0.1:8777'),
    listeners: new Map(), active: null,
    // 💬 RAX RADIO's DJ lines as subtitles (pop/radio/station.mjs): followed while the station is, stamped with when the audio they came beside will play.
    captions: { url: new URL('/api/radio-captions/ac', radioOrigin || 'http://127.0.0.1:8777'), clients: new Set() },
    edge: 0, // (UTC ms at which the audio sent so far runs out)
  });
  radioFeeds.set('/rax-radio.mp3', radioFeeds.get('/ac-radio.mp3'));
  // 🇩🇰 r8Dio in English (2026-12-06, @jeffrey: "live danish->translation in r8Dio … that can show in rax radio", then "so the subtitles and audio arrive on time"):
  // the station is held back thirteen seconds here, and in that time each eight seconds of it is translated, so a line is ready before its sentence is played and is
  // stamped with when that will be. On lith the audio is read all the time from the station's own relay on this box, so a page tuning in hears it at once; the
  // thirteen seconds it starts on are translated when the first reader arrives. Nothing is translated while nobody reads, and no more than four hours a day.
  const translateKey = process.env.OPENAI_API_KEY;
  const HOLD_MS = 13000, SLICE_MS = 8000, TRANSLATE_DAY_MS = 4 * 3600 * 1000, CUE_CHARS = 48;
  if (translateKey && radioFeeds.has('/r8dio.mp3'))
    Object.assign(radioFeeds.get('/r8dio.mp3'), { held: [], heardTo: 0, captions: { clients: new Set(), translate: true, recent: [], slice: null } });
  let translatedDay = '', translatedMs = 0;
  // One read of a held station: every block is stamped for thirteen seconds later than it would have played, and waits here until then.
  async function holdStation(feed) {
    if (feed.active) return;
    const request = feed.active = new AbortController();
    const timeout = setTimeout(() => request.abort(), 12000);
    const c = feed.captions;
    Object.assign(feed, { held: [], heardTo: 0 });
    Object.assign(c, { recent: [], slice: null });
    try {
      const upstream = await fetch(feed.url, { signal: request.signal });
      if (!upstream.ok || !upstream.body) return;
      const encode = timedMP3Blocks();
      for await (const data of upstream.body) {
        if (request !== feed.active) break;
        timeout.refresh();
        const chunk = Buffer.from(data), packets = [...encode(chunk)], from = feed.heardTo || Date.now() + 800 + HOLD_MS;
        for (const p of packets) {
          const h = new DataView(p.buffer, p.byteOffset, 20), utc = h.getFloat64(4) + HOLD_MS;
          h.setFloat64(4, utc);
          feed.heardTo = utc + h.getFloat32(16) * 1000; // (when the audio read so far will have been played)
        }
        feed.held.push({ due: Date.now() + HOLD_MS, chunk, packets });
        c.recent.push({ chunk, from });
        while (c.recent.length && c.recent[0].from < feed.heardTo - HOLD_MS - 1000) c.recent.shift();
        if (!c.clients.size) { c.slice = null; continue; }
        c.slice ||= { parts: [], from };
        c.slice.parts.push(chunk);
        if (feed.heardTo - c.slice.from >= SLICE_MS) { translate(feed, c.slice.parts, c.slice.from, feed.heardTo - c.slice.from); c.slice = null; }
      }
    } catch { /* The station is unavailable. */ }
    finally {
      clearTimeout(timeout);
      if (feed.active === request) {
        closeStation(feed);
        // (Read from this box's relay it stays warm; read from the station itself, only while someone listens.)
        if (radioOrigin) setTimeout(() => void holdStation(feed), 3000).unref();
      }
    }
  }
  if (radioOrigin) for (const feed of radioFeeds.values()) if (feed.held) void holdStation(feed);
  setInterval(() => {
    for (const feed of new Set(radioFeeds.values())) {
      if (!feed.held) continue;
      const now = Date.now();
      while (feed.held.length && feed.held[0].due <= now) {
        const { chunk, packets } = feed.held.shift();
        for (const [out, timed] of feed.listeners) {
          if (timed && !packets.length) continue;
          if (out.writableLength > 128 * 1024) { out.destroy(); continue; }
          if (!out.headersSent) out.writeHead(200, { 'Content-Type': timed ? 'application/octet-stream' : 'audio/mpeg', 'Cache-Control': 'no-store, no-transform', 'X-Accel-Buffering': 'no', 'Accept-Ranges': 'none' });
          if (timed) { for (const packet of packets) out.write(packet); }
          else out.write(chunk);
        }
      }
    }
  }, 50).unref();
  // The first reader: what is about to be played was read before anyone asked, so it goes now, in one piece.
  function translateHeld(feed) {
    const c = feed.captions;
    Object.assign(c, { said: '', last: '', slice: null });
    if (c.recent.length) translate(feed, c.recent.map(r => r.chunk), c.recent[0].from, feed.heardTo - c.recent[0].from);
  }
  function translate(feed, parts, from, ms) {
    const day = new Date().toISOString().slice(0, 10);
    if (day !== translatedDay) { translatedDay = day; translatedMs = 0; }
    if (translatedMs >= TRANSLATE_DAY_MS) return;
    translatedMs += ms;
    const c = feed.captions;
    c.turn = (c.turn || Promise.resolve()).then(() => translateSlice(feed, Buffer.concat(parts), from, ms)).catch(() => {});
  }
  async function translateSlice(feed, audio, from, ms) {
    const c = feed.captions;
    if (!c.clients.size || from + ms < Date.now()) return; // (nobody reads, or it has already been played)
    const form = new FormData();
    form.set('model', 'whisper-1');
    form.set('response_format', 'verbose_json');
    if (c.said) form.set('prompt', c.said); // (the last lines, so a sentence cut by the slice reads on)
    form.set('file', new Blob([audio], { type: 'audio/mpeg' }), 'r8dio.mp3');
    const res = await fetch('https://api.openai.com/v1/audio/translations', { method: 'POST', headers: { Authorization: 'Bearer ' + translateKey }, body: form, signal: AbortSignal.timeout(HOLD_MS) });
    if (!res.ok) { await res.body?.cancel(); return; }
    const heard = await res.json();
    // Music and silence come back as invented words: leave out what the model itself doubts was speech, and a slice that only repeats the last.
    // Each line is placed where the model heard it, within its segment by its length.
    const cues = [];
    for (const s of heard.segments || []) {
      const text = String(s.text || '').replace(/\s+/g, ' ').trim();
      if (!text || s.no_speech_prob > 0.6) continue;
      const pieces = [];
      let line = '';
      for (const word of text.split(' ')) {
        if (line && (line + ' ' + word).length > CUE_CHARS) { pieces.push(line); line = word; }
        else line = line ? line + ' ' + word : word;
      }
      if (line) pieces.push(line);
      const start = Math.max(0, s.start * 1000 || 0), span = Math.max(600, Math.min(ms, s.end * 1000 || ms) - start);
      const total = pieces.reduce((n, p) => n + p.length + 4, 0);
      let at = from + start;
      for (const piece of pieces) {
        const pieceMs = Math.round(span * (piece.length + 4) / total);
        cues.push({ text: piece, ms: pieceMs, utc: Math.round(at) });
        at += pieceMs;
      }
    }
    const text = cues.map(q => q.text).join(' ');
    if (!text || text === c.last) return;
    c.last = text;
    c.said = text.slice(-200);
    for (const q of cues) sayCaption(feed, q.text, q.ms, q.utc);
  }
  function sayCaption(feed, text, ms, utc) {
    const line = 'data: ' + JSON.stringify({ text: text.slice(0, 200), ms, utc }) + '\n\n';
    const queued = (feed.captions.queued || []).filter(c => c.until > Date.now());
    feed.captions.queued = [...queued.slice(-15), { line, until: utc + ms }];
    for (const out of feed.captions.clients) {
      if (out.writableLength > 64 * 1024) out.destroy();
      else out.write(line);
    }
  }
  function closeStation(feed) {
    feed.active?.abort();
    feed.active = null;
    for (const res of feed.listeners.keys()) {
      if (!res.headersSent) res.writeHead(503);
      res.end();
    }
    feed.listeners.clear();
  }
  async function followCaptions(feed, signal) {
    while (!signal.aborted) {
      await readCaptions(feed, signal);
      if (!signal.aborted) await new Promise(resolve => setTimeout(resolve, 1500));
    }
  }
  async function readCaptions(feed, signal) {
    try {
      const upstream = await fetch(feed.captions.url, { signal });
      if (!upstream.ok || !upstream.body) return;
      let pending = '';
      for await (const chunk of upstream.body) {
        pending += Buffer.from(chunk).toString('utf8');
        let end;
        while ((end = pending.indexOf('\n\n')) >= 0) {
          const event = pending.slice(0, end);
          pending = pending.slice(end + 2);
          const data = event.split('\n').find((l) => l.startsWith('data: '));
          if (!data) continue;
          let cue;
          try { cue = JSON.parse(data.slice(6)); } catch { continue; }
          if (typeof cue?.text !== 'string' || !Number.isFinite(cue.ms)) continue;
          sayCaption(feed, cue.text, Math.min(cue.ms, 15000), Math.max(feed.edge, Date.now()));
        }
      }
    } catch { /* The station went quiet or the last listener left. */ }
  }
  const radioNowKept = new Map(); // station → { at, promise } (a failed read is forgotten at once, so the next page asks again)
  function radioNow(station) {
    const kept = radioNowKept.get(station);
    if (kept && Date.now() - kept.at < 5000) return kept.promise; // (five seconds: shared by every page, and a page asks every six)
    const promise = (async () => {
      const signal = AbortSignal.timeout(6000);
      if (station === 'rax-radio') {
        const response = await fetch(new URL('/api/ac-radio-now-playing', radioOrigin || 'http://127.0.0.1:8777'), { signal });
        if (!response.ok) throw Error('Station metadata unavailable');
        const d = await response.json();
        return { title: String(d.title || '').slice(0, 256), artist: String(d.artist || '').slice(0, 60) };
      }
      // A zero-length ICY block means no change; wait for a title block on this connection.
      const res = await fetch(stationFeeds.get(station), { headers: { 'Icy-MetaData': '1' }, signal });
      if (!res.ok) { await res.body?.cancel(); throw Error('Station metadata unavailable'); }
      const every = Number(res.headers.get('icy-metaint'));
      const reader = res.body.getReader();
      try {
        if (!(every > 0)) return {};
        let buf = new Uint8Array(0);
        let title = '';
        for (let block = 0; block < 8; block++) {
          while (buf.length <= every || buf.length < every + 1 + buf[every] * 16) {
            const { value, done } = await reader.read();
            if (done) return {};
            const next = new Uint8Array(buf.length + value.length);
            next.set(buf); next.set(value, buf.length); buf = next;
          }
          const end = every + 1 + buf[every] * 16;
          const meta = new TextDecoder().decode(buf.subarray(every + 1, end));
          const field = /StreamTitle='(.*?)';/.exec(meta);
          if (field) { title = field[1].trim(); break; }
          buf = buf.subarray(end);
        }
        if (/^KPBJ 95\.9 FM - /.test(title)) title = title.replace(/^KPBJ 95\.9 FM - /, ''); // (the station's own name is said already)
        title = title.replace(/&(amp|apos|quot|lt|gt|#[0-9]+|#x[0-9a-f]+);/gi, (entity, code) => {
          const named = {amp:'&', apos:"'", quot:'"', lt:'<', gt:'>'};
          if (code[0] !== '#') return named[code.toLowerCase()];
          const n = code[1].toLowerCase() === 'x' ? parseInt(code.slice(2),16) : Number(code.slice(1));
          return n > 0 && n <= 0x10ffff ? String.fromCodePoint(n) : entity;
        });
        return { title: title.slice(0, 256) };
      } finally { reader.cancel().catch(() => {}); }
    })();
    radioNowKept.set(station, { at: Date.now(), promise });
    promise.catch(() => { if (radioNowKept.get(station)?.promise === promise) radioNowKept.delete(station); });
    return promise;
  }
  function listenToCaptions(feed, res) {
    res.writeHead(200, { 'Content-Type': 'text/event-stream', 'Cache-Control': 'no-store, no-transform', 'X-Accel-Buffering': 'no' });
    res.write(': rax radio subtitles\n\n');
    for (const cue of feed.captions.queued || []) if (cue.until > Date.now()) res.write(cue.line);
    if (feed.captions.translate && !feed.captions.clients.size) translateHeld(feed);
    feed.captions.clients.add(res);
    res.on('close', () => feed.captions.clients.delete(res));
  }
  setInterval(() => {
    for (const feed of new Set(radioFeeds.values())) for (const out of feed.captions?.clients || []) out.write(': keep\n\n');
  }, 15000).unref();
  async function listenToStation(feed, res, timed) {
    feed.listeners.set(res, timed);
    res.on('close', () => {
      feed.listeners.delete(res);
      if (!feed.listeners.size && !(feed.held && radioOrigin)) closeStation(feed);
    });
    if (feed.held) return void holdStation(feed);
    if (feed.active) return;
    const request = feed.active = new AbortController();
    const timeout = setTimeout(() => request.abort(), 12000);
    if (feed.captions?.url) void followCaptions(feed, request.signal);
    try {
      const upstream = await fetch(feed.url, { signal: request.signal });
      if (!upstream.ok || !upstream.body) return;
      const encode = timedMP3Blocks();
      for await (const chunk of upstream.body) {
        if (request !== feed.active) break;
        timeout.refresh();
        const packets = [...encode(chunk)];
        for (const p of packets) { const h = new DataView(p.buffer, p.byteOffset, 20); feed.edge = h.getFloat64(4) + h.getFloat32(16) * 1000; }
        for (const [out, timed] of feed.listeners) {
          if (timed && !packets.length) continue;
          if (out.writableLength > 128 * 1024) { out.destroy(); continue; }
          if (!out.headersSent) out.writeHead(200, { 'Content-Type': timed ? 'application/octet-stream' : 'audio/mpeg', 'Cache-Control': 'no-store, no-transform', 'X-Accel-Buffering': 'no', 'Accept-Ranges': 'none' });
          if (timed) { for (const packet of packets) out.write(packet); }
          else out.write(chunk);
        }
      }
    } catch { /* The last listener left or the feed is unavailable. */ }
    finally {
      clearTimeout(timeout);
      if (feed.active === request) closeStation(feed);
    }
  }
  const bodyPose = ({ x, y, z, yaw, pitch }) => ({ x, y, z, yaw, pitch });
  const diagnostics = createDiagnostics({ enabled: diagnosticsEnabled, write: diagnosticWrite });
  // One short-lived ticket per voiced chat line. The room can wait for it on
  // HTTP while synthesis runs, without queuing MP3s ahead of game snapshots.
  const speech = createChatVoices(sayFetch, readComment, viewerCharacters, stateDir);
  const recording = releaseRecording();
  // Elapsed time to the timed MP3, including storage. No line or session data.
  const voiceService = { requests:0, failures:0, totalMs:0, maxMs:0 };
  // 📡 (Both lists are kept through a restart: wire-keep.mjs. A release used to empty them, and the hour asked for was the ten minutes since.)
  const WIRE_ROWS = 6000, wireKept = wireKeep(stateDir && resolve(stateDir, 'wire'), { most: WIRE_ROWS }), wireWas = wireKept.load();
  const loopStalls = wireWas.loop; // 🧊 when this process's own clock came late (over 100 ms), newest last
  // ⏳ What a stop was made of (2026-12-19: the stops came with the joins, and nothing here said which part of a join). Since the loop
  // last turned: the longest single piece of work on the thread and its name (a join, a page's word by its type, a request),
  // and the longest collection of garbage. The turn before is counted apart: its ticks, their steps, and their snapshots and sends.
  const held = { what: '', ms: 0, gc: 0 };
  const holding = (what, began) => { const ms = performance.now() - began; if (ms > held.ms) { held.ms = ms; held.what = what; } };
  const collections = new PerformanceObserver((list) => { for (const e of list.getEntries()) held.gc = Math.max(held.gc, e.duration); });
  try { collections.observe({ entryTypes: ['gc'] }); } catch { /* a runtime that does not report its collections */ }
  // 🔥 (the datagram lane's library, certificate and first peer are made now, before the first join: lith/rax-movement-peer.mjs)
  if (movementRTC) void warmMovementPeer().then((ms) => console.log(`[rax] datagram lane warmed in ${Math.round(ms)} ms`), (e) => console.warn('[rax] datagram lane not warmed:', e.message));
  const frameErrors = [];
  const framePace = []; // Five-second samples, independent of the stall budget.
  const stallLog = []; // 🧊 The newest stalls clients reported (GET /stalls).
  const wirePace = wireWas.rows; // 📡 Five-second rows of how each page's lanes brought the room (wire.mjs; GET /wire).
  const lanes = new Set(); // 📡 the sockets with a datagram lane open (lith/rax-movement-peer.mjs: a port each, from 128)
  const LANE_DRONES = 48; // (signed-in drones may have one too, while this many or fewer are open: they watch bodies move)
  let stallRevision = 'local';
  // 👣 Who came in and how they moved, kept beside the stores (walks.mjs).
  // 🧍 An idle body is only in the room while somebody is at one of its person's screens (2026-11-29, @jeffrey: "they are just idle so are they actually present or not … shouldnt they be kicked by now?"). A body stood for a page that looks on, or left standing by a screen that stepped back to a drone, stayed for as long as any tab of that person was open, behind another window or on its paper for hours. Now it goes AWAY_MS after the last sign that someone is there: a screen of theirs seated anywhere, or a drone's eye heard of (a page says where its eye is about once a second, and only while it is drawing the room). It is stood again the moment an eye of theirs is heard.
  const AWAY_MS = 120000, awaySince = new Map();
  let awaySwept = 0;
  function sweepAway() {
    const now = (awaySwept = Date.now());
    if (debugClock !== 'film') for (const room of rooms.values()) room.expireIdleSeats(now); // (a film's cast stands where it is put for as long as the take needs, in wall time)
    for (const [roomKey, room] of rooms) for (const key of [...room.parked.keys()]) {
      if (typeof key !== 'string') continue;
      const at = `${roomKey}\n${key}`;
      const here = [...connections].some((c) => c.ready && (c.handle?.toLowerCase() || c.owner) === key && (keepsSeat(c) || c.seat >= 0 || (c.look && now - c.look.at < 15000)));
      if (here) { awaySince.delete(at); continue; }
      if (!awaySince.has(at)) { awaySince.set(at, now); continue; }
      if (now - awaySince.get(at) < AWAY_MS) continue;
      awaySince.delete(at);
      if (room.unpark(key)) room.assign();
    }
    for (const at of [...awaySince.keys()]) { const [roomKey, key] = at.split('\n'); if (!rooms.get(roomKey)?.parked.has(key)) awaySince.delete(at); }
  }
  const entries = entryCounts({ directory: stateDir && resolve(stateDir, 'entry-counts') });
  // 👻 The Roblox room's people, as its servers last posted them (ghosts.mjs; 2027-01-01, @jeffrey: "can rax.ac show ambient ghost shadows of robloxians and vice versa").
  const ghosts = createGhosts({ secret: ghostsSecret });
  const walks = createWalks({ directory: stateDir && resolve(stateDir, 'walks') });
  // 📋 Everyone who has been here, with their kills and deaths (scores.mjs), for the wrist's scores (2026-12-06, @jeffrey: "why doesnt scores show all users who have been in rax").
  const scores = new ScoreStore(stateDir);
  const cross = createCross({ key: robloxKey, leaders: game => scores.trickLeaders(game) });
  const stageActions = new StageActions();
  const publicRooms = [STAGE, GIB_ROOM, ...bowlWindows.map(w => w.to)];
  // Turning off recording must not leave old reviews on disk forever.
  const reviews = stateDir && !satellite ? new CourtReview(stateDir) : null;
  const review = !guests && !debugClock && process.env.RAX_COURT_REVIEW !== '0' ? reviews : null;
  // 🎙️ The announcer counts clean bounces and the flips in one air, and names a landed trick (trick-calls.mjs). A run that ends is ranked for a signed-in player, and the room hears where it placed.
  function callTricks(room) {
    room.trickWatch ??= trickWatch((seat, game, count) => {
      const handle = (guests ? room.members?.[seat] : signedPlayer(room, seat))?.handle;
      return handle ? scores.recordTrick(handle, game, count) : null;
    });
    for (const { name, ...call } of room.trickWatch(room.match.seats)) {
      // Start each take now, and the next numbers with it: a count has no time to wait for a render.
      if (call.game !== 'alphabet') {
        const ahead = call.kind === 'count' ? [1, 2].map(n => countKey(call.count + n)).filter(Boolean) : [];
        for (const key of [...call.keys, ...ahead]) ballVoice.trick?.(key);
      }
      // (`roblox`: the longest runs in the Roblox room, as counts alone: cross-tricks.mjs.)
      room.match.emit('trickcall', call.kind === 'end' ? { ...call, top: scores.trickLeaders(call.game), ...(cross.theirs(call.game).length && { roblox: cross.theirs(call.game) }) } : call);
    }
  }
  function dress(seat,id) {
    const row = scores.tees.get(id);
    seat.tees = row?.own;
    seat.tee = row?.on || undefined;
  }
  function equip(member,seat) {
    const id = rejoinKey(member);
    seat.pop = scores.pops.has(id);
    seat.medallion = scores.medallions.has(id);
    seat.sunglasses = scores.sunglasses.get(id);
    dress(seat,id);
  }
  // Only the verified account's screens see its collection. Never take
  // flower numbers or completion claims from a client.
  const flowerId = m => m?.signedIn && m.handle && m.accountId ? rejoinKey(m) : null;
  function sendFlowers(member) {
    const id = flowerId(member);
    if (id) send(member.ws, { type:'flower-progress', handle:member.handle,
      progress:scores.flowers.get(id) || {fought:[], beaten:[]} });
  }
  function flowerBook(member) {
    const id = flowerId(member);
    if (!id) return;
    return {id, progress:scores.flowers.get(id), record(number, won) {
      if (!scores.recordFlower(id, number, won)) return;
      for (const other of connections) if (other.accountId === member.accountId) sendFlowers(other);
    }};
  }
  const handoff = new SchemeHandoff(stateDir);
  // 📼 Whole games, kept from the first wave to the last body down (tapes.mjs).
  const tapes = createTapes({ directory: stateDir && resolve(stateDir, 'tapes'), origin: () => bowlMode() });
  void tapes.ready();
  function startBowlEpisode() {
    const room = rooms.get(STAGE);
    if (!room || room.match.stageScheme !== 'practice' || !room.match.walls.some(wall => wall.slab && wall.round)) throw Error('Enter the Origin practice bowl first');
    if (!stateDir) throw Error('Configure a state directory to archive episodes');
    if (room.match.focusedBowl || room.match.competitive) throw Error('The bowl is unavailable for a performance');
    if (room.production) throw Error('An episode is already filming');
    const take = randomUUID();
    room.production = originEpisode(take, room.match.tick + 1);
    return take;
  }
  const paintWall = noPaintRoom(stateDir,(ws,text)=>sendText(ws,text,'no-paint'));
  const paintStore = new BowlPaintStore(stateDir), platformStore = new BowlPaintStore(stateDir,true);
  const paintHistory = new BowlHistory(stateDir);
  let clearingPaint = false, lastClear;
  // ⏳ (What the paint stores hold the thread for is named too, for `held`: a checkpoint's snapshot writes every tile out again,
  // and runs after a turn of the loop, on nobody's record.)
  for (const store of [paintStore, platformStore]) for (const work of ['snapshot', 'page', 'preview']) {
    const run = store[work];
    store[work] = function (...args) { const began = performance.now(); try { return run.apply(this, args); } finally { holding('paint:' + work, began); } };
  }
  const store = new ObjectStore(stateDir),
    geography = new GeographyStore(stateDir), // 🗺️ who lives where (GEOGRAPHY.md)
    tower = new TowerStore(stateDir), // 🏢 who holds which floor (tower.mjs)
    loaded = Promise.all([paintWall.load(),paintStore.load().then(() => paintHistory.resume(paintStore.map)), platformStore.load(), store.load(), geography.load(), tower.load(), scores.load(), readFile(resolve(here, '../system/public/.commit-ref'), 'utf8')
      .then((r) => { diagnostics.setRevision(r.trim()); stallRevision = r.trim().slice(0, 10); }).catch(() => {})]);
  // The pool and rooftop remember separate stations, including an explicit Off.
  const stationKey = BARE_STAGE ? 'poolStation' : 'towerStation';
  // 🎄 A holiday is kept with the moment it ends and the mode it gives back to
  // (`bowlHoliday`), so it ends on time through a restart or an empty room.
  const holidayLeft = () => store.data.bowlMode === HOLIDAY_BOWL ? Math.max(0, (store.data.bowlHoliday?.until || 0) - Date.now()) : 0;
  const bowlMode = () => {
    const kept = store.data.bowlMode, mode = kept === HOLIDAY_BOWL && !holidayLeft() ? store.data.bowlHoliday?.then : kept;
    return bowlFocused(mode) ? mode : 'open';
  };
  let holidayTimer = null;
  function watchHoliday() {
    clearTimeout(holidayTimer);
    if (store.data.bowlMode !== HOLIDAY_BOWL) return;
    holidayTimer = setTimeout(() => {
      if (store.data.bowlMode !== HOLIDAY_BOWL || holidayLeft()) return watchHoliday();
      setBowlMode(bowlMode()).catch(e => {
        console.warn('[rax] the holiday did not end:', e.message);
        holidayTimer = setTimeout(watchHoliday, 5000);
        holidayTimer.unref?.();
      });
    }, holidayLeft());
    holidayTimer.unref?.();
  }
  const savedStation = () => bowlFocused(bowlMode()) ? 'off' : store.data[stationKey] ?? (BARE_STAGE ? 'off' : 'ac');

  // Change only Origin. Empty rooms are re-created on demand, so store the
  // selection before applying it to any current players and spectators.
  function clearBowlRound() {
    handoff.saved.delete(STAGE);
    const flight = flights.get(STAGE);
    if (flight?.chalk) flights.set(STAGE, {chalk:flight.chalk});
    else flights.delete(STAGE);
  }
  async function setBowlMode(mode, hours) {
    const then = bowlMode() === HOLIDAY_BOWL ? store.data.bowlHoliday?.then : bowlMode();
    await store.transact(data => {
      data.bowlMode = mode;
      if (mode === HOLIDAY_BOWL) data.bowlHoliday = { until: Date.now() + hours * 3600e3, then };
      else delete data.bowlHoliday;
    });
    watchHoliday();
    const focused = bowlFocused(mode);
    if (focused) clearBowlRound();
    const room = rooms.get(STAGE), tower = mode === TIMES_BOWL;
    if (!room) return;
    if (room.match.focusedBowl === focused) {
      // ✖️ (the tower goes up on ice that is already there, and comes down off it: times.mjs)
      if (room.match.times !== tower) { room.match.setTimes(tower); room.match.setObjects(store.objects(STAGE)); builders.broadcast(STAGE); }
      return;
    }
    if (focused) room.fairPlay?.finish([], 'interrupted');
    else if (room.fairPlay) room.fairPlay.last = null;
    room.match.setFocusedBowl(focused);
    room.match.setTimes(tower);
    room.match.setWalls(solidsFor(STAGE)); // (the bowl's own solids go and come with it)
    room.match.setObjects(store.objects(STAGE));
    builders.broadcast(STAGE); // (and the gun on the maypole: beretta.mjs)
    if (focused) {
      delete room.trickWatch;
      room.production = null;
      for (const m of room.sessions.values()) {
        leaveBowlScreens(m.ws);
        delete m.screenFocus;
        if (['nopaint','jukebox'].includes(m.guestView?.mode)) delete m.guestView;
      }
      if (room.handoff) {
        delete room.handoff;
        for (const ws of room.clients.keys()) send(ws, {type:'scheme-ready'});
      }
      delete room.admitWaiting;
      room.assign();
    }
    for (const ws of room.clients.keys()) {
      send(ws, {type:'tower-station', towerStation:savedStation()});
      sendSnapshot(ws, room);
    }
  }
  async function clearBowlPaint() {
    const map = paintStore.map, tiles = map.tiles.size, at = Date.now();
    if (tiles) {
      await paintHistory.preserve(paintStore,at);
      void Promise.resolve(ballVoice.get('clean')).catch(() => {});
    }
    // Take the frame and replace the live pixels in the same turn. Any
    // subsequent spray belongs to the new surface, including during the wipe.
    const before = tiles && paintHistory.capture(map,'before',at);
    const room = rooms.get(STAGE);
    if (room?.match.bowlPaint === map) room.match.cleanBowl();
    else map.clear();
    if (tiles) lastClear = {epoch:map.epoch, at:Date.now()};
    const saved = paintStore.save();
    const after = tiles && paintHistory.capture(map,'clear',at+1);
    await Promise.all([saved,before,after]);
    return {room:STAGE,mode:bowlMode(),cleared:tiles,remaining:map.tiles.size};
  }
  // 📋 Who came before the scores were kept, once: the handles the geography holds and everyone the walks still index.
  void loaded.then(() => {
    // Rescue Pops still worn in a game saved by the seat-only shop.
    for (const run of handoff.saved.values()) for (const {id, progress} of run.players)
      if (progress.pop) scores.keepPop(id);
    return scores.backfill({ geography: geography.geography, walks: stateDir && resolve(stateDir, 'walks') });
  })
    .catch((e) => console.warn('[rax] the scores were not filled from the walks', e?.message));
  // 👹 The stage is cleared, once (2026-11-27): what was built on home, its standing screens and its floor's paint are taken out, each kept as the store keeps what is cleared (the builds among what was removed, the paint and screens under `cleared`), so all of it can be put back. After this the room is built in as before.
  void loaded.then(() => {
    if (store.data.stageCleared || process.env.NODE_TEST_CONTEXT) return;
    return store.clearRoom(STAGE, 'stage').then(() => store.transact((data) => { data.stageCleared = Date.now(); return true; })).then(() => {
      rooms.get(STAGE)?.match.setObjects(store.objects(STAGE));
      builders.broadcast(STAGE);
    });
  }).catch((e) => console.warn('[rax] the stage was not cleared', e?.message));
  // 🧽 The roof's squares are bare again, once (2026-11-28, @jeffrey: "reset the texture / make it unpainted squares"): the paint on home's floor is taken off and kept (ObjectStore.unpaint), and the floor is painted on as before.
  void loaded.then(() => {
    if (store.data.stageUnpainted || process.env.NODE_TEST_CONTEXT) return;
    return store.unpaint(STAGE, 'unpaint').then(() => store.transact((data) => { data.stageUnpainted = Date.now(); return true; })).then(() => builders.broadcast(STAGE));
  }).catch((e) => console.warn('[rax] the roof was not unpainted', e?.message));
  // 🏢 The houses beside the tower come down (2026-11-17): a home is a floor
  // of the tower. What stood inside each goes up to its handle's floor; both
  // ledgers are kept as they stood (geography.before-houses.json,
  // objects.before-houses.json). Runs once: after it there are no houses.
  // 📺 The lobby's own screens: three KidLisp pieces running on its walls,
  // facing in (east, west, and north beside the car), so there is always
  // something live to walk up to. Each is four metres wide. They are the
  // building's, not anyone's: told with the room's own screens and never
  // written down (object-store.mjs standing).
  store.standing = { [GROUND]: [['roz', 7.2, 4.6, 90], ['bop', -7.2, 4.6, 270], ['berz', 4.9, 7.7, 0]]
    .map(([code, x, z, yaw]) => ({ id: `lobby-${code}`, owner: null, code, x, z, yaw, at: 0 })) };
  const ready = loaded.then(async () => {
    if (store.data.bowlMode == null && bowlFocused(defaultBowlMode)) store.data.bowlMode = defaultBowlMode;
    if (bowlFocused(bowlMode())) clearBowlRound();
    watchHoliday();
    if (!satellite) await loadModules();
    const pods = Object.values(geography.geography.pods);
    if (!pods.length) return;
    await geography.keep('geography.before-houses.json');
    const pairs = [];
    for (const p of pods) {
      const f = await tower.change((t) => {
        try { return t.arrive(p.handle, p.accountId || null); } catch { return t.forHandle(p.handle); }
      }).catch(() => null);
      if (f) pairs.push([p.id, floorRoom(f.id)]);
    }
    // (A house whose handle has no floor keeps its things in the store, under its old name.)
    const moved = await store.moveRooms(pairs);
    await geography.change((g) => g.retire());
    console.log(`rax: ${pods.length} houses retired, ${moved} builds moved to ${pairs.length} floors`);
  }).catch((e) => console.error('rax: houses not retired:', e?.message || e))
    // 🧹 The ground is cleared once (2026-11-17): the plaza and the blocks
    // start empty; what stood there is kept with the removals.
    .then(async () => {
      const swept = await store.clearGround((room) => room === GROUND || !!parseBlock(room), 'keeper');
      if (swept) console.log(`rax: ${swept} builds cleared from the ground`);
    }).catch((e) => console.error('rax: ground not cleared:', e?.message || e))
    // 📺 The three screens the lobby was once given as its own (2026-11-19) were written down; they come out. Nobody's: no owner, and the building's ids.
    .then(() => store.transact((data) => {
      const list = data.screens?.[GROUND];
      if (list) data.screens[GROUND] = list.filter((s) => !(s.owner == null && /^lobby-/.test(s.id || '')));
    })).catch((e) => console.error('rax: lobby screens not removed:', e?.message || e));
  const positions = new RejoinPositions(stateDir);
  const profiles = new Map();
  // Carry public RGBs across a rolling restart, never an identity or a seat.
  // Only a verified handle can use them, while its current palette loads.
  const paletteFile = stateDir && resolve(stateDir, 'rejoin-colors.json');
  const rejoinColors = new Map();
  let rejoinUntil = 0;
  if (paletteFile) try {
    const { until, palettes } = JSON.parse(readBall(paletteFile, 'utf8'));
    if (until > Date.now()) {
      rejoinUntil = until;
      for (const [handle, colors] of palettes) rejoinColors.set(handle, colors);
    }
  } catch {} // first boot
  const keepColors = async () => {
    if (!paletteFile) return;
    const palettes = [];
    for (const [handle, { colors }] of profiles) if (colors) palettes.push([handle, colors]);
    await mkdirBall(stateDir, { recursive: true });
    await writeBall(paletteFile + '.tmp', JSON.stringify({ until: Date.now() + 60000, palettes }));
    await renameBall(paletteFile + '.tmp', paletteFile);
  };
  const previousColors = handle => Date.now() < rejoinUntil && rejoinColors.get(handle);

  const colorsFor = (handle) => {
    let cached = profiles.get(handle);
    if (!cached || Date.now() - cached.at > 60000) {
      cached = { at: Date.now(), colors: null };
      cached.promise = Promise.resolve().then(() => resolveHandleColors(handle)).then(colors => {
        cached.colors = colors; return colors;
      }).catch(() => null);
      profiles.set(handle, cached);
      if (profiles.size > 256) profiles.delete(profiles.keys().next().value);
    }
    return cached;
  };
  // 🏠 One room: a place on the lattice has no side that leads on (an empty
  // list, not none: the plaza is still the plaza, drawn with all four walls).
  const neighboursOf = (key) => { const n = geography.geography.neighbours(key); return oneRoom && n ? {} : n; };
  const parkData = key => ({ neighbours: neighboursOf(key), plaza: key === 'lobby', ...(oneRoom ? { one: true } : {}) });
  // What a socket hears of the place (its neighbours), and what the room
  // keeps of it: its solids and the sides that lead on.
  const sendPark = (ws, key) => {
    send(ws, { type: 'park', ...parkData(key) });
    if (rooms.get(key)?.match.competitive) return;
    rooms.get(key)?.match.setWalls(solidsFor(key)); // the elevator and the lobby are solid, and a planet hung overhead
    if (rooms.has(key)) rooms.get(key).match.open = aloft(key) ? towerSides : Object.keys(neighboursOf(key) || {});
  };
  // 🏠 Home is the handle's floor of the tower.
  const sendHome = (ws, handle) => {
    const f = tower.tower.forHandle(handle);
    if (f) send(ws, { type: 'home', room: floorRoom(f.id), floor: f.number });
  };
  // 🏢 The tower as this socket sees it: how tall, whose floor this is, and
  // which floor is theirs.
  const hasCar = (key) => key === BASEMENT || key === GROUND || key === ROOF || isFloorRoom(key);
  // (🏠 one room: the car still stands on the plaza, and goes nowhere.)
  // The elevator is solid on every floor; the lobby's glass on the ground; the parapet on the roof.
  const wallsFor = (key) => [...(key === BASEMENT ? cellarFixtures : []), ...(hasCar(key) ? carWalls() : []), ...(key === GROUND ? [...lobbyWalls(), DISPENSER_WALL, atriumRoof()] : key === ROOF ? roofWalls() : isFloorRoom(key) ? storeyWindows() : [])];
  // 🪐 …and the planets hung over the plaza and the blocks (orbits.mjs): what a body there meets, besides the room's own boxes.
  // (🧱 A room that is no place in the world and no game stands on a platform: its block is its one solid, and its only ground.)
  const solidsFor = (key) => {
    const match = rooms.get(key)?.match;
    const roof = !worldPlace(key) && !schemeFor(key)
      ? roofBoxes(halfOf(key), key, match?.focusedBowl === ICE_BOWL ? ICE_BOWL : match?.stageScheme ?? 'practice', match?.survival?.field.space ?? match?.wave ?? 0,
        match?.waveChangedAt != null ? match.tick - match.waveChangedAt : undefined) : [];
    return [...wallsFor(key), ...(key === GROUND || parseBlock(key) ? hungFor(key === GROUND ? { i:0, j:0 } : parseBlock(key)) : []), ...roof];
  };
  // Keep one old gun elevator per seated player, retaining occupied slots first.
  function syncStageLoadout(match, heldSlots = []) {
    let slots = null;
    store.hatches = match.headsRound ? HATCH_HOMES : null;
    if (store.hatches) slots = store.hatches.map((_, i) => i);
    else if (match.waves) {
      const occupied = new Set([...match.items.values()].filter(it => it.stageSlot != null &&
        it.holder >= 0 && match.seats[it.holder]).map(it => it.stageSlot));
      for (const slot of heldSlots) occupied.add(slot);
      slots = [...new Set([...occupied, ...(store.combatSlots || [])])]
        .sort((a,b) => Number(occupied.has(b)) - Number(occupied.has(a)) || a-b).slice(0, match.count);
      for (let i = 0; slots.length < match.count; i++) if (!slots.includes(i)) slots.push(i);
    }
    store.stageScheme = match.stageScheme;
    store.trainingWeapon = match.training?.weapon;
    store.combatSlots = slots;
    if (match.stageScheme === 'tower-trampoline') {
      for (const [id, carried] of store.carried) if (carried.room === STAGE && carried.object.item) match.goingHome.push(id);
    }
    builders.broadcast(STAGE);
  }
  function flushChalk(room, except) {
    if (!room.match.chalkDirty) return;
    for (const msg of room.match.takeChalk())
      for (const ws of room.clients.keys()) if (ws !== except) send(ws,msg);
  }
  const paintCursors = new WeakMap();
  const paintInFlight = new WeakMap();
  // A restart or a scrub invalidates every previous snapshot, even when a
  // checkpoint happens to reuse the same tile revision numbers.
  const paintBoot = randomUUID();
  const paintPath = () => '/bowl-paint/' + paintBoot + '/' + paintStore.map.epoch + '/';
  function resumePaint(cursor) {
    cursor.loadingUntil = 0;
    cursor.scan = null;
    cursor.revision = -1;
  }
  function confirmPages(cursor, pages) {
    if (!Array.isArray(pages) || pages.length > pageTiles.length) return;
    for (const index of pages) {
      if (!Number.isInteger(index) || !pageTiles[index]) continue;
      for (const id of pageTiles[index]) {
        const tile = paintStore.map.tiles.get(id);
        if (tile?.rev <= cursor.offered) cursor.tiles.set(id, tile.rev);
      }
    }
  }
  // Deliver accepted brush samples in the simulation tick, even with a
  // bulk paint packet in flight. Only replay over an exact known base.
  // Missing tiles and congested sockets catch up through sendPaint.
  function sendStroke(room, map, stroke, before, revision) {
    for (const [ws, seat] of room.clients) {
      if (ws.readyState !== WebSocket.OPEN || ws.bufferedAmount > 8192) continue;
      const cursors = paintCursors.get(ws), cursor = cursors?.get(map);
      if (!cursors?.get(room.match.bowlPaint)?.strokes || cursor?.epoch !== map.epoch) continue;
      const ids = [];
      for (const [id, base] of before) {
        if (base > cursor.restored && cursor.tiles.get(id) !== base) continue;
        ids.push(id);
        cursor.tiles.set(id, revision);
      }
      if (ids.length) send(ws, {type:'paint-stroke', platform:map.square, stroke, ids, revision,
        ack:room.match.seats[seat]?.ack});
    }
  }
  function sendPaint(ws, map, cursors, ack) {
    if (!map) return false;
    const flat = ws.flatPaint && map === paintStore.map;
    let cursor = cursors.get(map);
    if (!cursor || cursor.epoch !== map.epoch) {
      const clearAt = cursor && map === paintStore.map && lastClear?.epoch === map.epoch &&
        Date.now()-lastClear.at < 2800 ? lastClear.at : undefined;
      cursor = { tiles: new Map(), revision: -1, restored: 0, scan: null, reset: true, epoch: map.epoch, clearAt };
      cursors.set(map, cursor);
      // Let a page-aware client start with a whole preview. Don't flash a
      // handful of full-resolution tiles while its first frame is loading.
      if (ws.paintPages && map === paintStore.map && map.tiles.size > 8) {
        cursor.offered = map.revision;
        cursor.loadingUntil = performance.now() + 5000;
      }
    }
    if (flat) map = paintStore.flatView().map;
    // Only pause the old pixels, and only after the client opts in. New
    // marks, movement and the other surfaces never wait on an HTTP request.
    if (cursor.loadingUntil && performance.now() >= cursor.loadingUntil) resumePaint(cursor);
    const through = cursor.loadingUntil ? cursor.offered : cursor.restored;
    // Skip a full repaint after a wave. Only advance tiles for which this
    // client already has the exact input. Missed edits still travel normally.
    let wash;
    if (cursor.washReady && map.wash && cursor.lastWash !== map.wash.revision) {
      const {revision, before} = map.wash, ids = [];
      cursor.lastWash = revision;
      if (revision > cursor.restored) {
        for (const [id, rev] of before) {
          const sent = cursor.tiles.get(id) || 0;
          if (sent >= revision || (sent !== rev && rev > cursor.restored)) continue;
          ids.push(id);
          cursor.tiles.set(id, revision);
        }
        if (ids.length) wash = {revision, ids};
      }
    }
    if (!cursor.scan) {
      if (cursor.revision === map.revision && !wash) return false;
      cursor.scan = map.tiles.entries();
      cursor.revision = map.revision;
    }
    const rows = [];
    let bytes = 0;
    while (bytes < 2048 && rows.length < 8) {
      const next = cursor.scan.next();
      if (next.done) { cursor.scan = null; break; }
      const [id, tile] = next.value;
      if (tile.rev <= through || tile.rev === cursor.tiles.get(id)) continue;
      // If a wave arrived in flight, its pre-wave pixels are already in
      // the pages. Send the wash once those exact pixels are confirmed.
      if (cursor.loadingUntil && tile.rev === map.wash?.revision && map.wash.before.get(id) <= through) continue;
      const row = map.packet(id);
      rows.push(row);
      bytes += row[2].length;
      cursor.tiles.set(id, tile.rev);
    }
    if (!rows.length && !cursor.reset && !wash) return false;
    // The old single gzip snapshot and paced stream remain valid for clients
    // that do not know the separate, cacheable pages.
    if (cursor.reset && (flat || map === paintStore.map) && map.tiles.size > rows.length) {
      cursor.offered = map.revision;
      cursor.snapshot = paintPath() + (flat ? 'v1/' : '') + map.revision;
    }
    const offer = cursor.reset && cursor.snapshot && ws.paintPages ? paintStore.offer() : undefined;
    send(ws, { type: map.square ? 'platform-paint' : 'bowl-paint', reset: cursor.reset,
      surface: ws.paintPages && !map.square || undefined,
      clearAt: cursor.reset ? cursor.clearAt : undefined,
      snapshot: cursor.reset ? cursor.snapshot : undefined,
      ...offer, wash, ack, tiles: rows });
    cursor.reset = false;
    return true;
  }
  function sendRoomPaint(ws, match, seat) {
    if (ws.readyState !== WebSocket.OPEN || ws.bufferedAmount > 8192 || paintInFlight.has(ws)) return;
    const cursors = paintCursors.get(ws);
    if (!cursors) return;
    const bowl = sendPaint(ws, match.bowlPaint, cursors, match.seats[seat]?.ack);
    // The bare bowl has no raised decks. Older clients still get both maps.
    const platform = cursors.get(match.bowlPaint)?.platform !== false && sendPaint(ws, match.platformPaint, cursors);
    if (bowl || platform) {
      // A writable server socket can still have seconds of paint queued downstream.
      // The browser answers this ping after the preceding batch reaches it.
      const sentAt = performance.now();
      paintInFlight.set(ws, sentAt);
      ws.ping(`paint:${sentAt}`);
    }
  }
  function sendChalk(ws, room) {
    // The full state already includes queued point operations.
    flushChalk(room, ws);
    paintCursors.set(ws, new Map());
    send(ws, {type:'chalk', strokes:room.match.chalk});
  }
  function sendWristFaces(ws, room) {
    for (const m of room.sessions.values()) {
      if (m.ws !== ws && m.wristFace?.room === room.key && room.match.hasWrist(m.seat) && m.wristFace.seat === m.seat) send(ws,m.wristFace);
    }
  }
  const sendTower = (ws, key, member) => {
    const t = tower.tower, here = t.forRoom(key);
    // Every room hears how tall the tower is: it stands on the skyline.
    // (`listed`: the floors with a storey of their own, so the page counts heights as the server does: elevator.mjs SHORT.)
    if (!hasCar(key)) return void send(ws, { type: 'tower', count: t.count, top: t.top, listed: t.listed(), revision: t.revision, here: null, yours: null, owner: false });
    const mine = member?.handle ? t.forHandle(member.handle) : null;
    // The floors with someone on them now, lowest first: [number, whose, how many].
    const inside = [];
    for (const [id, r] of rooms) {
      const f = t.forRoom(id), people = f ? r.members.filter(Boolean).length : 0;
      if (people) inside.push([f.number, f.handle, people]);
    }
    inside.sort((a, b) => a[0] - b[0]);
    send(ws, { type: 'tower', count: t.count, top: t.top, listed: t.listed(), revision: t.revision, inside: inside.slice(0, 8),
      here: key === BASEMENT ? { room: BASEMENT, number: -1 } : here ? { ...t.public(here), colors: profiles.get(here.handle)?.colors || null }
        : key === ROOF ? { room: ROOF, number: roofNumber(t.top), roof: true } // 🏙️ nobody's: its number is one over the highest floor
        : { room: GROUND, number: 0 },
      yours: t.public(mine), owner: !!here && t.owns(here, member) });
    if (here && !profiles.get(here.handle)?.colors)
      void colorsFor(here.handle).promise.then((colors) => {
        if (colors && rooms.get(key)?.sessions.has(ws)) sendTower(ws, key, member);
      });
  };
  const towerChanged = () => {
    for (const [key, room] of rooms) for (const [ws, m] of room.sessions) {
      sendTower(ws, key, m);
      if (m.handle) sendHome(ws, m.handle);
    }
  };
  // New handles are given floors as the network grows.
  // (At start the handles API may not be answering yet — on lith it is this
  // same process — so a failed read is tried again soon, a few times.)
  const admitHandles = async (triesLeft = 0) => {
    try {
      const handles = await listHandles();
      if (await tower.change((t) => t.admit(handles))) towerChanged();
    } catch {
      // The tower keeps the floors it has.
      if (triesLeft > 0) setTimeout(() => admitHandles(triesLeft - 1), 20000).unref?.();
    }
  };
  void ready.then(() => admitHandles(6), () => {});
  const admitTimer = setInterval(() => admitHandles(), 10 * 60 * 1000);
  // 🌧️ The weather over 90026, asked every ten minutes (never under test).
  let weather = { ...CLEAR };
  const askWeather = async () => {
    try {
      const r = await fetch(WEATHER_URL, { signal: AbortSignal.timeout(10000) });
      if (r.ok) weather = readWeather(await r.json());
    } catch {}
    // 🌧️ The reading rax holds is told to the Roblox room after each asking, as one line of numbers (cross-weather.mjs): only where ROBLOX_API_KEY is set, and home alone does it. (Nothing asks under test, so nothing is told.)
    if (!satellite) void weatherCross.turn();
  };
  const weatherCross = createWeatherCross({ key: robloxKey, weather: () => weather });
  const weatherTimer = process.env.NODE_TEST_CONTEXT ? null : setInterval(askWeather, 10 * 60 * 1000);
  // 🤝 The trampoline's longest runs, traded with the Roblox room every five minutes (cross-tricks.mjs): counts only, and only where ROBLOX_API_KEY is set. Never under test, and home alone does it.
  const crossTimer = process.env.NODE_TEST_CONTEXT || satellite ? null : setInterval(() => void cross.turn(), 5 * 60 * 1000);
  crossTimer?.unref?.();
  if (crossTimer) void loaded.then(() => cross.turn(), () => {});
  // ✨ The conjurings' sweep (the one room): every second, what has stood its
  // time is taken out, with a puff where each build stood.
  const fadeTimer = oneRoom && !satellite ? setInterval(() => {
    void store.fade(HOME_ROOM).then(({ gone, changed }) => {
      if (!changed) return;
      const room = rooms.get(HOME_ROOM);
      for (const g of gone) room?.match.emit('removed', { at: { x: g.x, y: 1, z: g.z } });
      builders.broadcast(HOME_ROOM);
    }).catch(() => {});
  }, Math.max(50, Math.min(1000, conjureMs / 4))) : null;
  weatherTimer?.unref?.();
  if (weatherTimer) void askWeather();
  admitTimer.unref?.();
  // Short-lived, one-use travel receipts bind a server position to an owner.
  const passages = new Map();
  // What a passage carries besides the place: who walked through it. The
  // room they left knew them, so the room they reach need not ask again.
  const carry = (member) => ({ droneName: member.droneName, lostFans:member.lostFans || 0, handle: member.handle || null, accountId: member.accountId || null,
    colors: member.colors || null, token: member.token || null });
  // 🔐 A token that verified a few minutes ago is not asked about again: a
  // reload or a new room would otherwise wait on two round trips every time.
  const verified = new Map();
  const VERIFY_MS = Number(process.env.RAX_VERIFY_MS) || 8000, VERIFY_TRIES = 3;
  const verifyOnce = async (token, refreshMissing = false) => {
    const known = verified.get(token);
    if (known && known.until > Date.now() && (!refreshMissing || known.account?.handle)) return known.account;
    // (Asked with a limit: a check that never answers is a check that failed, and is asked again by whoever asked: identifyAccount.)
    let limit;
    const account = await Promise.race([verifyIdentity(token), new Promise((_, no) => { limit = setTimeout(() => no(new Error('verify timed out')), VERIFY_MS); limit.unref?.(); })]).finally(() => clearTimeout(limit));
    for (const [t, v] of verified) if (v.until < Date.now()) verified.delete(t);
    if (verified.size < 2048) verified.set(token, { account, until: Date.now() + 300000 });
    return account;
  };
  // The handle an account wears here, or null (none yet, or not one of ours).
  const handleOf = (account) => {
    const h = String(account?.handle || '').replace(/^@/, '');
    return /^[a-z0-9]+([._][a-z0-9]+)*$/i.test(h) && h.length <= 16 ? h : null;
  };
  const pairing = createPairing({
    verify: verifyOnce, handleOf, limits: pairLimits,
    authorizeDevice: pairDeviceClientId && deviceAuthorization(pairDeviceClientId),
    showDeviceCode: (ws, pair) => send(ws, { type: 'pair', ...pair }),
  });
  // Prefer the most recently controlled tab of the verified account, newest on a tie.
  const aeselQueue = new AeselQueue({ stateDir }); // 🎫 the keeper's "aesel …" lines, kept (aesel-queue.mjs)
  const askTapes = new AskTapes();
  // (A recording is handed out as a signed GET that lasts minutes; the key alone opens nothing.)
  const askOut = async (ask) => ask?.audio?.key && askAudio
    ? { ...ask, audio: { ...ask.audio, url: await askAudio.url(ask.audio.key).catch(() => null) } } : ask;
  const agentLane = new AgentLane({
    stateDir,
    queue: aeselQueue,
    verify: async (token) => {
      const account = await verifyOnce(token).catch(() => null);
      return account?.sub ? { sub: account.sub, handle: handleOf(account) } : null;
    },
    tabsOf: (sub) => [...connections].reverse()
      .filter(m => m.accountId === sub && m.ws?.readyState === WebSocket.OPEN)
      .sort((a, b) => (b.lastControlAt || 0) - (a.lastControlAt || 0)),
    sendTab: (ws, data) => send(ws, data),
    // 🔎 (The keeper's agent reads a signed-out screen by its drone's name: agent-lane.mjs.)
    guestsOf: (drone) => [...connections].filter((m) => !m.handle && !m.accountId && String(m.droneName || '').toLowerCase() === drone && m.ws?.readyState === WebSocket.OPEN).map((m) => ({ ws: m.ws })),
    keeps: (handle) => !!handle && handle.toLowerCase() === keeper,
  });
  // Only the primary owns leases. A satellite must never start a second queue.
  let engineering;
  if (!satellite && fleet) {
    try {
      engineering = askFleet({config:fleet,stateDir,keeper,verify:verifyOnce,handleOf,connections,
        sync:member=>agentLane.syncBoard(member)});
    } catch {
      console.warn('[rax] Remote asks disabled. Check AESEL_FLEET and the state directory.');
    }
  }
  let localBox;
  function sendPage(res, body, type, cors = false, cache = 'no-store') {
    if (body == null) return void res.writeHead(503, { 'Cache-Control': 'no-store' }).end();
    if (cors) res.setHeader('Access-Control-Allow-Origin', '*');
    res.writeHead(200, { 'Content-Type': type, 'Cache-Control': cache }).end(body);
  }
  const handle = async (req, res) => {
    // Local renderer mode. Neither a public room nor a client connection.
    if (/^\/(?:~raxbox(?:~|$)|_raxbox\/)/.test(req.url) &&
        /^(?:127\.0\.0\.1|localhost)(?::\d+)?$/.test(req.headers.host || '') &&
        ['127.0.0.1','::1','::ffff:127.0.0.1'].includes(req.socket.remoteAddress) &&
        !req.headers['x-forwarded-for'] && !req.headers.forwarded) {
      localBox ??= (await import('./box/server.mjs')).raxboxHandler();
      return localBox(req,res);
    }
    let url;
    try {
      url = new URL(req.url, 'http://localhost');
    } catch {
      res.writeHead(400).end();
      return;
    }
    if (alias && (url.pathname === alias || url.pathname.startsWith(`${alias}/`))) {
      res
        .writeHead(307, {
          Location: `${prefix}${url.pathname.slice(alias.length) || '/'}${url.search}`,
          'Cache-Control': 'no-store',
        })
        .end();
      return;
    }
    if (prefix && url.pathname === prefix) {
      res
        .writeHead(307, {
          Location: `${prefix}/${url.search}`,
          'Cache-Control': 'no-store',
        })
        .end();
      return;
    }
    if (prefix && !url.pathname.startsWith(`${prefix}/`)) {
      res.writeHead(404).end();
      return;
    }
    const path = url.pathname.slice(prefix.length);
    // A relative redirect keeps both the standalone and /rax/ links on their
    // original mount, even when the proxy has added its own prefix.
    if (['GET', 'HEAD'].includes(req.method) && ['/about/', '/manual/', '/io/'].includes(path)) {
      res.writeHead(308, { Location: '..' + path.slice(0, -1) }).end();
      return;
    }
    if ((req.method === 'GET' || req.method === 'HEAD') && (path === '/steam' || path === '/steam/')) {
      res.setHeader('Cache-Control', 'no-store');
      res.setHeader('Referrer-Policy', 'no-referrer');
      if (satellite) {
        // A socket relay has no copy of the public pages.
        res.writeHead(302, { Location:'https://rax.ac/steam' }).end();
      } else if (await steamListed()) {
        res.writeHead(302, { Location:steamStore }).end();
      } else {
        const preview = await readFile(new URL('./meta/steam.html', import.meta.url));
        res.writeHead(200, { 'Content-Type':'text/html; charset=utf-8', 'Content-Length':preview.length })
          .end(req.method === 'HEAD' ? undefined : preview);
      }
      return;
    }
    if (req.method === 'POST' && !satellite) {
      const shop = /^\/gib-t\/(?:phone|checkout\/([A-Z0-9]{1,3}))$/.exec(path);
      if (shop) return phoneProof(req, res, gibKey, gibPhonePost, shop[1]);
    }
    if (req.method === 'GET' && path.startsWith('/raxball-voice/')) {
      const clip = await ballVoice.get(path.slice('/raxball-voice/'.length));
      res.writeHead(clip ? 200 : 404, { 'Content-Type':'application/json',
        'Cache-Control':clip ? 'public, max-age=86400' : 'no-store' }).end(JSON.stringify(clip || null));
      return;
    }
    if (req.method === 'GET' && path.startsWith('/release-voice/')) {
      // Only the installed release can choose the words spoken in this voice.
      const page = !satellite && await servedPage();
      const text = page && path === '/release-voice/' + page.build && releaseSpeech(await servedCommit(page));
      const clip = text && await recording(text);
      res.writeHead(clip ? 200 : 404, { 'Content-Type':'application/json', 'Cache-Control':'no-store' })
        .end(JSON.stringify(clip || null));
      return;
    }
    if (req.method === 'GET' && path.startsWith('/vox/')) {
      const bytes = await speech.clip(path.slice(5));
      if (!bytes?.length) return void res.writeHead(404, { 'Cache-Control':'no-store' }).end();
      const type = bytes.toString('ascii',0,4) === 'RIFF' ? 'audio/wav' : 'audio/mpeg';
      res.writeHead(200, { 'Content-Type':type, 'Content-Length':bytes.length,
        'Cache-Control':'private, no-store', 'X-Content-Type-Options':'nosniff', 'Access-Control-Allow-Origin':'*' }).end(bytes);
      return;
    }
    if (req.method === 'GET' && path.startsWith(paintPath())) {
      const request = /^(?:(v1|preview|page\/(\d{1,2})(?:\/since\/([1-9]\d*))?)\/)?(\d+)(\.webp)?$/.exec(path.slice(paintPath().length));
      if (!request) return res.writeHead(404).end();
      const [, kind, index, since, version, webp] = request;
      if (webp && kind !== 'preview') return res.writeHead(404).end();
      const part = !kind ? paintStore.snapshot() : kind === 'v1' ? paintStore.flatView().snapshot() : kind === 'preview' ? paintStore.preview(!!webp)
        : paintStore.page(Number(index), Number(version), Number(since || 0));
      if (!part || part.revision < Number(version)) return res.writeHead(404).end();
      // Painting may have continued between the invitation and this request.
      // Never cache those newer pixels under an older version's address.
      const cache = part.revision !== Number(version) ? 'no-store'
        : kind ? 'private, max-age=86400, immutable' : 'private, max-age=60, immutable';
      try {
        const compressed = await part.bytes;
        res.writeHead(200, { 'Content-Type': webp ? 'image/webp' : kind && kind !== 'v1' ? 'application/octet-stream' : 'application/json',
          ...(!webp && { 'Content-Encoding': 'gzip' }), 'Content-Length': compressed.length,
          'Cache-Control': cache, 'Access-Control-Allow-Origin': '*' }).end(compressed);
      } catch { res.writeHead(503).end(); }
      return;
    }
    if (path === '/microphone-access' && req.method === 'GET') {
      const grant = /^Bearer ([a-f0-9-]{36})$/.exec(req.headers.authorization || '')?.[1];
      const allowed = grant && [...connections].some(m => m.ws.readyState === WebSocket.OPEN && m.micGrant === grant && microphoneAllowed(m));
      res.writeHead(allowed ? 204 : 403, {'Cache-Control':'no-store'}).end();
      return;
    }
    if ((req.method === 'GET' || req.method === 'HEAD') && path === '/io') {
      const page = renderDecree(await readFile(resolve(here, 'INPUT.md'), 'utf8'));
      res.writeHead(200, { 'Content-Type': 'text/html; charset=utf-8', 'Cache-Control': 'no-cache' }).end(page);
      return;
    }
    if (req.method === 'GET' && path === '/manual.json') {
      const body = await pages.manual(({manual}) => JSON.stringify(manual));
      return sendPage(res, body, 'application/json', true, 'no-cache');
    }
    if (req.method === 'GET' && path === '/origin-presence') {
      const room = rooms.get(HOME_ROOM), active = new Set(), cutoff = Date.now() - 60000;
      for (const member of room?.sessions.values() || []) {
        if (member.lastControlAt > cutoff) active.add(room.person(member));
      }
      res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify({ active: active.size }));
      return;
    }
    if ((req.method === 'GET' || req.method === 'HEAD') && path === '/manual') {
      const body = await pages.manual(({manual, renderManual}) => {
        const nav = manual.sections.map(s => `<a href="#${s.id}">${s.name}</a>`).join(' ');
        const head = guideHead('manual', 'Rax player’s manual · Skating, Raxball and Obby',
          'Learn how to ollie, score through the Raxball hatch, play chords on the Obby and draw on the marble with friends.');
        return `${head}
        <body><header>
          <h1 aria-label="Rax player’s manual">${raxMarkSVG({ em: true })} manual</h1>
          <nav aria-label="Manual"><a href="./">Play Rax</a> <a href="./about">How to play</a> <a href="./io">Device layouts</a> ${nav}</nav>
        </header>
        <main id="manual">${renderManual()}</main>
        <footer><a href="./manual.json">Manual data</a></footer></body></html>`;
      });
      return sendPage(res, body, 'text/html; charset=utf-8', false, 'no-cache');
    }
    if (req.method === 'GET' && /^\/\d{4}$/.test(path)) {
      res.writeHead(302, { Location: 'pair#' + path.slice(1), 'Cache-Control': 'no-store', 'Referrer-Policy': 'no-referrer' }).end();
      return;
    }
    // 📻 What each station is playing (2026-12-03, @jeffrey: "the radio metadata info … for all stations"): RAX RADIO's track from its own station, the others' StreamTitle from their streams' ICY metadata. Read at most every twenty seconds a station, and only when a page asks.
    const nowStation = /^\/radio-now\/(rax-radio|kpbj|r8dio)$/.exec(path);
    if (nowStation && req.method === 'GET') {
      const now = await radioNow(nowStation[1]).catch(() => null);
      res.writeHead(now ? 200 : 503, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(now || {}));
      return;
    }
    const captionStation = /^\/radio-captions\/(rax-radio|r8dio)$/.exec(path);
    if (captionStation && req.method === 'GET') {
      const captioned = radioFeeds.get('/' + captionStation[1] + '.mp3');
      if (captioned?.captions) listenToCaptions(captioned, res);
      else res.writeHead(404).end();
      return;
    }
    const timedStation = /^\/radio-sync\/(rax-radio|kpbj|r8dio)$/.exec(path);
    const feed = radioFeeds.get(timedStation ? '/' + timedStation[1] + '.mp3' : path);
    if (feed && req.method === 'GET') {
      void listenToStation(feed, res, !!timedStation);
      return;
    }
    if (path === '/incoming' && req.method === 'GET') {
      // An operator can update the public release board independently of the game process.
      const file = stateDir && resolve(stateDir, 'incoming.json');
      try {
        const board = JSON.parse(await (file ? readFile(file, 'utf8').catch(e => {
          if (e.code !== 'ENOENT') throw e;
          return readFile(resolve(here, 'incoming.json'), 'utf8');
        }) : readFile(resolve(here, 'incoming.json'), 'utf8')));
        const items = board.filter(item => item && typeof item.title === 'string' &&
          ['building', 'testing', 'ready', 'shipped'].includes(item.stage)).slice(0, 32)
          .map(({ title, stage }) => ({ title: title.slice(0, 48), stage }));
        res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(items));
      } catch { res.writeHead(503).end(); }
      return;
    }
    if (path === '/release-window' && req.method === 'GET') {
      const now = Date.now();
      watchWindowUntil = now + 12000;
      res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' })
        .end(JSON.stringify(releaseWindow(now)));
      return;
    }
    if (path === '/health' && req.method === 'GET') {
      // The satellite serves sockets only. Its bundle has no index.html or page release.
      const page = satellite ? null : await servedPage();
      if (page) observeBuild(page);
      const commit = page && await servedCommit(page);
      res
        .writeHead(200, {
          'Content-Type': 'application/json',
          'Cache-Control': 'no-store',
        })
        .end(
          JSON.stringify({
            name: 'rax',
            building: builders.jobs.size,
            persistent: !!stateDir, // false means the room dies with the process
            protocol: PROTOCOL,
            revision: page?.revision ?? relayRevision,
            // A Rax-only deploy can precede the full site's revision.
            version: page?.version ?? relayRevision.slice(0, 10), pageRevision: page?.sha ?? null, pageBuild: page?.build ?? null, pageLive: page?.live,
            lifecycle: { ...lifecycle }, epoch: Date.now(), commit, phase: deployPhase(), stageAgeMs: deployStageAge(),
          }),
        );
      return;
    }
    // 🏢 The tower's directory: [number, handle, held] from the ground up,
    // or one floor by number or handle (?q=89, ?q=@jeffrey).
    if (path === '/tower' && req.method === 'GET') {
      await ready;
      const t = tower.tower, q = url.searchParams.get('q');
      const found = q === null ? null : t.public(t.resolve(q));
      res.writeHead(q !== null && !found ? 404 : 200, { 'Content-Type': 'application/json',
        'Cache-Control': 'no-store', 'Access-Control-Allow-Origin': '*' })
        .end(JSON.stringify(q !== null ? found || { error: 'No such floor' }
          : { revision: t.revision, count: t.count, top: t.top, floors: t.directory() }));
      return;
    }
    // AC's own libraries, read-only, so a wall can run real KidLisp; and its disks, so a world panel can run a real piece (ac-piece.mjs).
    const offlineEmoji = /^\/ac\/disks\/common\/emoji-atlas\/atlas-[0-9a-f]{16}\.bin$/.test(path);
    if (req.method === 'GET' && (offlineEmoji || /^\/ac\/(lib|dep|disks)\/[\w@./-]+\.(mjs|js)$/.test(path)) && !path.includes('..')) {
      const root = resolve(here, '../system/public/aesthetic.computer');
      const file = resolve(root, path.slice(4));
      if (file.startsWith(root + '/')) {
        try {
          const body = await readFile(file);
          res.writeHead(200, { 'Content-Type': offlineEmoji ? 'application/octet-stream' : 'text/javascript', 'Cache-Control': 'max-age=60', 'X-Content-Type-Options': 'nosniff' }).end(body);
        } catch {
          res.writeHead(404).end();
        }
        return;
      }
    }
    // 🥽 The room as boxes, for the native headset app (native-scene.mjs): asked for every few seconds, never kept.
    if (req.method === 'GET' && path === '/native-scene.txt')
      return sendPage(res, await pages.scene(m => m.nativeScene()), 'text/plain; charset=utf-8');
    if (req.method === 'GET' && path === '/native-live.txt')
      return sendPage(res, await pages.live(m => m.nativeLive(rooms.get(HOME_ROOM)?.match)), 'text/plain; charset=utf-8');
    // A $code's source from AC's KidLisp store, fetched here to avoid CORS.
    if (req.method === 'GET' && path === '/kidlisp-source') {
      const code = url.searchParams.get('code') || '';
      if (!/^[A-Za-z0-9]{2,16}$/.test(code)) return void res.writeHead(400).end();
      try {
        const r = await fetch(`https://aesthetic.computer/api/store-kidlisp?code=${code}`, { signal: AbortSignal.timeout(6000) });
        const { source } = await r.json();
        if (typeof source !== 'string') throw Error('no source');
        res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'max-age=300' }).end(JSON.stringify({ code, source }));
      } catch {
        res.writeHead(404).end();
      }
      return;
    }
    // The room as it stands, for a guest that only looks (the world behind
    // the prompt's curtain shows what is built without taking a seat).
    // 🧊 What clients said about stopped frames (stalls.mjs): numbers only.
    // 🌐 A passage this host gave for a room kept elsewhere, handed to that
    // host once (it asks with the receipt the walker brought). Only passages
    // marked away are ever given out, and only once, within their 30 s.
    if (path === '/passage' && req.method === 'GET') {
      const receipt = url.searchParams.get('receipt') || '', pass = passages.get(receipt);
      if (!pass?.away || pass.until < Date.now()) { res.writeHead(404, { 'Cache-Control': 'no-store' }).end(); return; }
      passages.delete(receipt);
      const { handle, accountId, colors, room: to, position, at, until, ride, heldObject } = pass;
      res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' })
        .end(JSON.stringify({ handle, accountId, colors, room: to, position, at, until, ride, heldObject }));
      return;
    }
    // Use the same keeper credentials and native-only writes as /cut.
    const modePath = path === '/raxbowl/mode', clearPath = path === '/raxbowl/clear-paint';
    const historyPath = /^\/raxbowl\/history(?:\/([\w.-]+))?$/.exec(path);
    if ((modePath && (req.method === 'GET' || req.method === 'POST')) ||
        (clearPath && req.method === 'POST') || (historyPath && req.method === 'GET')) {
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      await ready;
      if (req.method === 'POST' || historyPath) {
        const token = /^Bearer (\S+)$/.exec(req.headers.authorization || '')?.[1];
        const account = !req.headers.origin && token ? await verifyOnce(token).catch(() => null) : null;
        if (!keeper || handleOf(account)?.toLowerCase() !== keeper) return say(403, {error:'Keeper access required'});
        if (historyPath) {
          await paintHistory.pending;
          if (!historyPath[1]) return say(200,{room:STAGE,frames:await paintHistory.list()});
          const bytes = await paintHistory.read(historyPath[1])?.catch(() => null);
          if (!bytes) return say(404,{error:'No such frame'});
          return res.writeHead(200,{'Content-Type':'image/webp','Cache-Control':'no-store'}).end(bytes);
        }
        const request = await jsonBody(req);
        if (clearPath) {
          if (request?.action !== 'clear-paint') return say(400,{error:'Expected clear-paint'});
          if (clearingPaint) return say(409,{error:'Already clearing paint'});
          clearingPaint = true;
          try { return say(200,await clearBowlPaint()); }
          catch (error) {
            console.warn('[rax] clear paint:',error.message);
            return say(503,{error:'Could not finish saving the painting'});
          } finally { clearingPaint = false; }
        }
        const mode = request?.mode;
        if (!bowlFocused(mode) && mode !== 'open') return say(400, {error:'Choose times, ice, holiday, focused-bowl or open'});
        const hours = request.hours ?? 48;
        if (mode === HOLIDAY_BOWL && !(Number.isFinite(hours) && hours > 0 && hours <= 336)) return say(400, {error:'A holiday lasts up to 336 hours'});
        try { await setBowlMode(mode, hours); }
        catch { return say(503, {error:'Could not change Raxbowl'}); }
      }
      return say(200, {room:STAGE, mode:bowlMode(), ...(holidayLeft() && {until:store.data.bowlHoliday.until})});
    }
    // 🔎 The keeper's agent has the bowl audited for a while, or reads what the audit saw (bowl-audit.mjs). The key is as for a cut.
    if (path === '/bowl-audit' && req.method === 'GET') {
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      const token = /^Bearer (\S+)$/.exec(req.headers.authorization || '')?.[1];
      const account = !req.headers.origin && token ? await verifyOnce(token).catch(() => null) : null;
      if (handleOf(account)?.toLowerCase() !== keeper) return say(403, { error: 'Only the keeper audits the bowl' });
      const seconds = Number(url.searchParams.get('seconds'));
      if (seconds > 0) auditUntil = Date.now() + Math.min(900, seconds) * 1000;
      else if (url.searchParams.get('seconds') === '0') auditUntil = 0;
      return say(200, { running: !!bowlAudit, left: Math.max(0, Math.round((auditUntil - Date.now()) / 1000)), seated: rooms.get(STAGE)?.match.seats.filter(Boolean).length ?? 0, seen: auditSeen });
    }
    // 👥 The keeper's agent names the box a shadow bowl runs on, or reads how the tape to it goes (tape.mjs). The key is as for a cut.
    //    GET /bowl-shadow               the link, and the tape of the bowl now running
    //    GET /bowl-shadow?to=wss://…    name the box (from Origin's next birth) · ?to=off  none
    if (path === '/bowl-shadow' && req.method === 'GET') {
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      const token = /^Bearer (\S+)$/.exec(req.headers.authorization || '')?.[1];
      const account = !req.headers.origin && token ? await verifyOnce(token).catch(() => null) : null;
      if (handleOf(account)?.toLowerCase() !== keeper) return say(403, { error: 'Only the keeper names the shadow' });
      const to = url.searchParams.get('to');
      if (to !== null) {
        if (to !== 'off' && !/^wss?:\/\/[a-z0-9.-]+(:\d+)?\/rax\/shadow\/tape$/.test(to)) return say(400, { error: 'to=wss://<box>/rax/shadow/tape, or to=off' });
        nameShadow(to === 'off' ? '' : to);
        if (to === 'off') taping?.stop();
        if (shadowFile) await writeBall(shadowFile, to === 'off' ? '' : to).catch(() => {});
      }
      const t = taping?.stats;
      return say(200, { to: shadowLink?.stats.to ?? null, link: shadowLink?.stats ?? null, seated: rooms.get(STAGE)?.match.seats.filter(Boolean).length ?? 0, born: rooms.has(STAGE),
        tape: t ? { ticks: t.ticks, records: t.records, bytes: t.bytes, calls: t.calls, writes: t.writes, asks: t.asks, reads: t.reads, msATick: t.ticks ? Math.round((t.ms / t.ticks) * 1000) / 1000 : 0, worstMs: Math.round(t.worstMs * 100) / 100, ended: t.ended, unfed: [...t.unfed], unsaid: [...t.unsaid], asked: [...t.asked] } : null });
    }
    // ✂️ The keeper's agent cuts a box out of a room while it runs, or puts one back (cuts.mjs, bin/cut.mjs). The keeper's AC token is the key; a page is refused (it could hold its person's token), as on the agent lane.
    if (path === '/cut' && (req.method === 'POST' || req.method === 'GET')) {
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      const token = /^Bearer (\S+)$/.exec(req.headers.authorization || '')?.[1];
      const account = !req.headers.origin && token ? await verifyOnce(token).catch(() => null) : null;
      if (handleOf(account)?.toLowerCase() !== keeper) return say(403, { error: 'Only the keeper cuts the room' });
      const ask = req.method === 'POST' ? await jsonBody(req) : null;
      const key = typeof ask?.room === 'string' ? ask.room : HOME_ROOM, room = rooms.get(key);
      if (!room) return say(404, { error: 'Nobody is in that room: it is not running' });
      let made = null, removed = 0;
      if (ask?.undo !== undefined) removed = room.match.uncut(ask.undo === 'all' ? null : ask.undo);
      else if (ask?.box || ask?.add) {
        made = ask.add ? room.match.add(ask.add, Number.isFinite(ask.warn) ? ask.warn : undefined) : room.match.cut(ask.box, Number.isFinite(ask.warn) ? ask.warn : undefined);
        if (!made) return say(400, { error: 'Nothing done: give a box of a fair size ({x,y,z,w,h,d}), and no more than eight of a kind stand at once' });
      }
      return say(200, { room: key, tick: room.match.tick, hz: HZ, made, removed, cuts: room.match.cuts, adds: room.match.adds });
    }
    if (path === '/aesel/work' || path === '/aesel/worker') {
      if (engineering) return engineering.http(path,req,res);
      req.resume();
      res.writeHead(503,{'Content-Type':'application/json','Cache-Control':'no-store'}).end(JSON.stringify({error:'Aesel workers unavailable',disabled:true}));
      return;
    }
    // 🎫 The keeper's Aesel queue (aesel-queue.mjs), for Aesel to pull and settle. The keeper's AC token is the key and a page is refused, as on /cut.
    // GET /aesel/queue[?status=waiting|open|claimed|done|failed|dropped|all] → { asks } · GET /aesel/queue/<id> → { ask }
    // POST /aesel/queue { task } · POST /aesel/queue/<id> { action: claim|done|failed|drop|open, by?, note? } · DELETE /aesel/queue/<id> (and its recording)
    // A spoken ask's `audio` carries `url`, a signed GET good for ten minutes.
    if (path === '/aesel/queue' || path.startsWith('/aesel/queue/')) {
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      const token = /^Bearer (\S+)$/.exec(req.headers.authorization || '')?.[1];
      const account = !req.headers.origin && token ? await verifyOnce(token).catch(() => null) : null;
      if (handleOf(account)?.toLowerCase() !== keeper) return say(403, { error: 'Only the keeper reads the Aesel queue' });
      const id = path.slice('/aesel/queue/'.length);
      if (req.method === 'GET' && !id) {
        const status = url.searchParams.get('status') || 'waiting';
        if (!['waiting', 'all', ...QUEUE_STATUSES].includes(status)) return say(400, { error: 'status is waiting, all, ' + QUEUE_STATUSES.join(', ') });
        return say(200, { [ASKS]: await Promise.all(aeselQueue.list(status).map(askOut)) });
      }
      if (req.method === 'GET') return aeselQueue.get(id) ? say(200, { ask: await askOut(aeselQueue.get(id)) }) : say(404, { error: 'Not in the queue' });
      if (req.method === 'DELETE' && id) {
        const active = aeselQueue.get(id);
        if (active?.status === 'claimed' && active.run) return say(409,{error:'The worker is handling this ask'});
        const gone = aeselQueue.remove(id);
        if (!gone) return say(404, { error: 'Not in the queue' });
        agentLane.refreshQueue(account.sub);
        if (gone.audio?.key) await askAudio?.remove(gone.audio.key).catch(() => console.warn('🎙️ Rax could not delete a recording'));
        return say(200, { removed: id });
      }
      if (req.method !== 'POST') return say(405, { error: 'GET, POST or DELETE' });
      const body = await jsonBody(req);
      if (!id) {
        const ask = aeselQueue.add({ task: body?.task, from: handleOf(account), source: 'api' });
        if (!ask) return say(400, { error: 'Give a task of printable words, or settle some of the queue first' });
        agentLane.offer(ask);
        return say(201, { ask });
      }
      const { ask, error, code } = aeselQueue.settle(id, body?.action, {
        by:body?.by, note:body?.note, recover:!agentLane.missions?.runner,
      });
      if (!error && body?.action === 'open') agentLane.offer(ask);
      else if (!error) agentLane.refreshQueue(account.sub);
      return error ? say(code, { error }) : say(200, { ask: await askOut(ask) });
    }
    // 🎙️ A spoken ask's recording, posted by the page that said it with the one-time grant its socket was given (ask-audio.mjs). A 16-bit PCM WAV.
    if (path.startsWith('/aesel/ask-audio/') && req.method === 'POST') {
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      const id = path.slice('/aesel/ask-audio/'.length);
      const grant = askTapes.take(/^Grant ([a-f0-9]{32})$/.exec(req.headers.authorization || '')?.[1], id);
      if (!grant || !askAudio || !aeselQueue.get(id)) { req.resume(); return say(403, { error: 'No recording is asked for' }); }
      const parts = [];
      let bytes = 0;
      for await (const part of req) {
        bytes += part.length;
        if (bytes > ASK_AUDIO_MAX) return say(413, { error: 'Too long' });
        parts.push(part);
      }
      const wav = Buffer.concat(parts), seconds = wavSeconds(wav);
      if (seconds === null) return say(400, { error: 'A PCM WAV, please' });
      const key = audioKey(grant.sub, id);
      try { await askAudio.put(key, wav, 'audio/wav'); } catch { return say(502, { error: 'Could not keep the recording' }); }
      aeselQueue.hear(id, { key, type: 'audio/wav', bytes: wav.length, seconds });
      return say(201, { id, seconds });
    }
    if (path === '/frame-error' && req.method === 'POST') {
      if (req.headers.origin && req.headers.origin !== 'http://' + req.headers.host && req.headers.origin !== 'https://' + req.headers.host) {
        res.writeHead(403).end(); return;
      }
      const report = await jsonBody(req);
      if (!report || !['Error', 'ReferenceError', 'TypeError', 'RangeError', 'SyntaxError'].includes(report.kind)) {
        res.writeHead(400).end(); return;
      }
      const module = typeof report.module === 'string' && assets.has('/' + report.module) &&
        /^[a-z][a-z0-9-]*\.mjs$/.test(report.module) ? report.module : null;
      const line = Number.isInteger(report.line) && report.line >= 0 && report.line < 100000 ? report.line : 0;
      const last = frameErrors.at(-1);
      if (!last || Date.now() - last.at > 5000 || last.kind !== report.kind || last.module !== module || last.line !== line) {
        frameErrors.push({ at: Date.now(), revision: stallRevision, kind: report.kind, module, line });
        if (frameErrors.length > 64) frameErrors.shift();
      }
      res.writeHead(204).end(); return;
    }
    // 🖼️ Finished No Paint pictures (no-paint-room.mjs), newest first, as the turns and frames
    // that redraw them. ?limit=N (100 at most) and ?before=NUMBER page back through the shelf.
    if (path === '/raxbowl/paintings' && req.method === 'GET') {
      await ready;
      const limit = Number(url.searchParams.get('limit')) || undefined, before = Number(url.searchParams.get('before')) || undefined;
      res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store', 'Access-Control-Allow-Origin': '*' })
        .end(JSON.stringify(paintWall.paintings(limit, before)));
      return;
    }
    if (path === '/stalls' && req.method === 'GET') {
      res
        .writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' })
        .end(JSON.stringify({ building: builders.jobs.size, stalls: stallLog, framePace, loop: loopStalls, frameErrors, wire: wirePace.slice(-1000), voiceService }));
      return;
    }
    // 📡 How each page's lanes brought the room lately (wire.mjs): its rows, a
    // line a page, and this process's own late clocks beside them, so the wire
    // can be told from a page's machine and from the server. ?minutes=N (15).
    if (path === '/wire' && req.method === 'GET') {
      const minutes = Math.min(24 * 60, Math.max(1, Number(url.searchParams.get('minutes')) || 15)), since = Date.now() - minutes * 60000;
      const rows = wirePace.filter((r) => r.at >= since), loop = loopStalls.filter((r) => r.at >= since);
      res
        .writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' })
        .end(JSON.stringify({ minutes, lanes: lanes.size, pages: wireSummary(rows, loop), relays: relaySummary(rows), loop, causes: stallCauses(loop), rowCount: rows.length,
          ...(url.searchParams.get('rows') !== '0' && { rows }) })); // (?rows=0: the lines a page and the late clocks alone)
      return;
    }
    // 🗺️ The map: every open block, who settled it, and the world's size.
    if (path === '/geography' && req.method === 'GET') {
      // Who is seated now, and where everyone else's avatar rests.
      const awake = [];
      for (const [room, r] of rooms)
        for (const m of r.sessions.values()) {
          if (r.match.competitive) continue;
          const p = m.handle && r.match.seats[m.seat]?.player;
          if (p) awake.push({ handle: m.handle.toLowerCase(), room, x: Math.round(p.x * 100) / 100, z: Math.round(p.z * 100) / 100 });
        }
      const up = new Set(awake.map((a) => a.handle));
      const resting = Object.entries(geography.geography.rests)
        .filter(([handle]) => !up.has(handle))
        .map(([handle, r]) => ({ handle, ...r }));
      res
        .writeHead(200, {
          'Content-Type': 'application/json',
          'Cache-Control': 'no-store',
          'Access-Control-Allow-Origin': '*', // the map piece reads it from any AC host
        })
        .end(
          JSON.stringify({
            ...geography.geography.census(),
            block: BLOCK,
            lotRects: Array.from({ length: LOTS }, (_, k) => lot(k)),
            awake,
            resting,
          }),
        );
      return;
    }
    // 🗺️ The world as a drawing (map.mjs): every block, house, the tower
    // and what stands in the rooms as plain shapes in world metres, with
    // everyone who is in rax now. Readers outside rax draw from this.
    // ⚡ /people is the same people alone, for a reader that wants them moving.
    // 👻 A Roblox server gives its bodies and is answered with the stage bowl's (ghosts.mjs): slots and numbers, no name either way.
    // Only while the stage is the open bowl that room copies (bowlOpen). Otherwise nothing is kept and no one is told of.
    if (path === '/ghosts' && req.method === 'POST') {
      if (!ghosts.on) return void res.writeHead(404).end();
      const say = (status, body) => res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(body));
      if (!ghosts.allowed(req.headers['x-rax-ghosts'])) return say(401, { error: 'Not the secret' });
      const post = readPost(await jsonBody(req, GHOSTS.post));
      if (!post) return say(400, { error: 'Not a post of bodies' });
      const match = rooms.get(STAGE)?.match, open = bowlOpen(match);
      if (!open) ghosts.clear();
      else if (!ghosts.take(post)) return say(429, { error: 'Servers enough already' });
      return say(200, { at: Date.now(), bodies: open ? webBodies(match.seats) : [] });
    }
    // 🌧️ What is falling over Los Angeles now (weather.mjs).
    if (path === '/weather' && req.method === 'GET') {
      res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'public, max-age=60', 'Access-Control-Allow-Origin': '*' }).end(JSON.stringify(weather));
      return;
    }
    // 🤸 The trampoline's boards, for any reader: each game's three longest runs here, by name, and the Roblox room's, as counts (cross-tricks.mjs). All-time: rax keeps no other period.
    if (path === '/tricks' && req.method === 'GET') {
      const games = Object.fromEntries(Object.keys(TRICK_GAMES).map(game => [game, { web: scores.trickLeaders(game), roblox: cross.theirs(game) }]));
      res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'public, max-age=60', 'Access-Control-Allow-Origin': '*' }).end(JSON.stringify({ games }));
      return;
    }
    // 📼 The games kept (tapes.mjs): the list, newest first, and a tape itself, gzipped as it lies.
    if (path === '/tapes' && req.method === 'GET')
      return void res.writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store', 'Access-Control-Allow-Origin': '*' }).end(JSON.stringify({ tapes: await tapes.list(20, url.searchParams.has('episodes') ? url.searchParams.get('episodes') === '1' : null, url.searchParams.get('take')) }));
    if (path.startsWith('/tapes/') && req.method === 'GET') {
      const file = tapes.open(decodeURIComponent(path.slice(7)));
      if (!file) return void res.writeHead(404).end();
      res.writeHead(200, { 'Content-Type': 'application/gzip', 'Cache-Control': 'public, max-age=86400', 'Access-Control-Allow-Origin': '*' });
      file.on('error', () => res.destroy());
      return void file.pipe(res);
    }
    if ((path === '/map' || path === '/people') && req.method === 'GET') {
      await ready;
      const origin = rooms.get(STAGE);
      const seated = [], watching = [], match = origin?.match.competitive ? null : origin?.match || null, names = new Map(); // (🏙️ the stage's match and its seats' handles: map.mjs stageNow)
      for (const [room, r] of rooms)
        for (const m of r.sessions.values()) {
          if (r.match.competitive) continue;
          if (room === STAGE && m.handle && m.seat >= 0) names.set(m.seat, m.handle);
          const p = m.handle && r.match.seats[m.seat]?.player;
          if (p) seated.push({ handle: m.handle, room, x: p.x, y: p.y, z: p.z, yaw: p.yaw });
          // Someone looking on, if their eye was heard from in the last ten seconds.
          else if (m.seat < 0 && m.look && Date.now() - m.look.at < 10000 && (m.handle || m.droneName))
            watching.push({ name: m.handle ? `${m.droneName ? m.droneName + ' ' : ''}@${m.handle}` : m.droneName, room, ...m.look });
        }
      if (path === '/people') {
        const ff1Sessions = [...connections].filter(m => !m.room.match.competitive && m.ff1 && m.ready && m.welcomed && m.droneName)
          .map((m, i, all) => ({ drone: m.droneName, handle: m.handle, room: m.room.key, where: m.ff1Where || null, country: m.country || null, sameNetworkAs: all.filter((o) => o !== m && o.ip && o.ip === m.ip).map((o) => o.droneName) })) // (🔎 which screens share a network, never the address);
        const body = await pages.map(({peopleNow}) => JSON.stringify({
          ...peopleNow({ geography: geography.geography, tower: tower.tower, seated, watching, ball: ball.ball, match, names }),
          ...(!origin?.match.competitive && url.searchParams.get('actions') === '1' && {
            actions:{...stageActions.read(origin), players:stageActions.players(rooms, publicRooms)}
          }),
          // Only the four public audience measurements, never the operator report.
          studio: station.audience(),
          ff1Sessions,
        }));
        return sendPage(res, body, 'application/json', true);
      }
      const body = await pages.map(({worldMap}) => JSON.stringify(worldMap({
        geography: geography.geography,
        tower: tower.tower,
        seated,
        watching,
        ball: ball.ball,
        match,
        names,
        contents: (id) => ({ tiles: store.tiles(id), objects: store.objects(id), screens: store.screens(id) }),
      })));
      return sendPage(res, body, 'application/json', true);
    }
    // 🌍 The world around a block: itself and every open block beside it,
    // each with its lots and what stands and is painted there, so a client
    // draws the neighbourhood in place and keeps it between visits.
    if (path === '/world' && req.method === 'GET') {
      await ready;
      const asked = url.searchParams.get('room') || '';
      const at = asked === 'lobby' ? { i: 0, j: 0 } : parseBlock(asked);
      const blocks = [];
      const contents = (id, distant = false) => {
        const items = rooms.get(id)?.match.items;
        const objects = store.objects(id).map(o => {
          const pose = o.item && items?.get(o.id);
          const placed = pose ? { ...o, x: pose.x, y: pose.y, z: pose.z } : o;
          if (!distant) return placed;
          return { id: o.id, x: placed.x, y: placed.y || 0, z: placed.z, version: o.version,
            geometry: { name: o.geometry.name, boxes: distantBoxes(o.geometry) }, coarse: true };
        });
        return { objects, screens: store.screens(id) };
      };
      if (onLap(at)) {
        const near = new Set();
        for (let dj = -1; dj <= 1; dj++)
          for (let di = -1; di <= 1; di++) {
            const id = blockId({ i: wrap(at.i + di), j: wrap(at.j + dj) });
            near.add(id);
            blocks.push({ id, di, dj, plaza: id === 'lobby', neighbours: neighboursOf(id),
              ...contents(id), tiles: store.tiles(id) });
          }
        // Beyond the ground tiles only occupied blocks need a record. Send
        // full models several blocks before their distance tier needs them.
        const zoom = url.searchParams.get('detail') === 'zoom' ? MAX_FOCUS_ZOOM : 1;
        const fullRadius = Math.ceil(OBJECT_PROXY_DISTANCE * zoom / SPAN) + 1;
        const occupied = new Set([...Object.keys(store.data.rooms), ...Object.keys(store.data.screens || {}), 'lobby']);
        for (const id of occupied) {
          const cell = parseBlock(id);
          if (near.has(id) || !onLap(cell)) continue;
          const di = wrap(cell.i - at.i), dj = wrap(cell.j - at.j);
          const scenery = contents(id, Math.max(Math.abs(di), Math.abs(dj)) > fullRadius);
          if (scenery.objects.length || scenery.screens.length)
            blocks.push({ id, di, dj, sceneryOnly: true, ...scenery });
        }
      }
      // 🏢 And the floors of the tower near a height asked for (an eye flying
      // up its side, or standing on one): what stands on each, to be drawn
      // where the floor is. Three storeys either way.
      const y = Number(url.searchParams.get('y')), floors = [];
      if (onLap(at) && url.searchParams.has('y') && Number.isFinite(y)) {
        for (const n of floorsNear(y, 3)) { // (a short tower: only the floors with a storey of their own)
          const f = tower.tower.at(n);
          if (!f) continue;
          const id = floorRoom(f.id);
          floors.push({ id, number: n, y: altitude(n), ...contents(id), tiles: store.tiles(id) });
        }
        // 🏙️ And the roof, when it is that near: what its keeper stood on it.
        const top = tower.tower.top;
        if (top && Math.abs(storeyOf(top) + 1 - storeyAt(Math.max(0, y))) <= 3)
          floors.push({ id: ROOF, number: roofNumber(top), y: roofOf(top), ...contents(ROOF), tiles: store.tiles(ROOF) });
      }
      res
        .writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' })
        .end(JSON.stringify({ room: at ? blockId(at) : null, revision: geography.geography.revision, blocks, floors }));
      return;
    }
    if (path === '/room' && req.method === 'GET') {
      await ready;
      const id = url.searchParams.get('room') || 'lobby';
      if (!/^[a-z0-9-]{1,32}$/.test(id)) {
        res.writeHead(400).end();
        return;
      }
      res
        .writeHead(200, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' })
        .end(
          JSON.stringify({
            park: parkData(id),
            tower: { top: tower.tower.top, listed: tower.tower.listed() },
            objects: store.objects(id),
            tiles: store.tiles(id),
            screens: store.screens(id),
            chalk: rooms.get(id)?.match.chalk || [],
          }),
        );
      return;
    }
    // 📱 A phone approves a pairing: the code it scanned and its own token
    // (pairing.mjs). Only from our own page; neither is ever logged.
    // (/pair/who: the same token alone, answered with its handle.)
    if (['/pair', '/pair/who', '/pair/device', '/pair/scan', '/pair/locate'].includes(path) && req.method === 'POST') {
      let foreign = false;
      try { foreign = !!req.headers.origin && new URL(req.headers.origin).host !== req.headers.host; } catch { foreign = true; }
      const body = foreign ? null : await jsonBody(req);
      const { status, ...said } = foreign ? { status: 403, error: 'bad' }
        : path === '/pair/scan' ? pairing.scan(body?.code, ipOf(req))
        : path === '/pair/locate' ? await pairing.locate(body?.address, body?.check, ipOf(req))
        : path === '/pair/device' ? await pairing.device(body?.code, ipOf(req))
        : path === '/pair' ? await pairing.approve(body?.code, body?.accessToken, ipOf(req))
        : await pairing.who(body?.accessToken, ipOf(req));
      // Show the same saved palette before and after approval.
      if ((path === '/pair/who' || path === '/pair') && said.ok) {
        const colors = await colorsFor(said.handle).promise;
        if (colors) said.colors = colors;
      }
      res.writeHead(status, { 'Content-Type': 'application/json', 'Cache-Control': 'no-store' }).end(JSON.stringify(said));
      return;
    }
    // (`/~word` is the page itself, asked for a room by name: client.mjs reads the word.)
    // 🗣️ (A clip is served by its name's shape, from the folder: the list read as the server started named only the clips of that moment, and a deploy that remade some lines left this process, which a page's change does not restart, refusing the new clips and failing on the old: 2026-11-29, the voice gone.)
    // (`/prompt` is the page too: the address while the prompt is laid over the game, rax/prompt-layer.mjs `restore`.)
    let asset = assets.get(/^\/~[a-z0-9:,-]{1,40}$/.test(decodeURIComponent(path)) || path === '/prompt' ? '/' : path)
      || (/^\/voice\/clips\/[a-z0-9-]{1,80}\.mp3$/.test(path) ? [path.slice(1), 'audio/mpeg'] : undefined); // (a room's word, or a cube's: ~studio, ~1,0,-2, ~2:0,0,0)
    // Lightpanda runs page scripts. Give it the static guide so a read never starts a game or a reconnect loop.
    if (asset?.[0] === 'index.html' || asset?.[0] === 'spectate.html') {
      res.setHeader('Vary', 'User-Agent');
      if (isLightpanda(req)) asset = assets.get('/about');
    }
    // (HEAD is answered as GET without its body: some link previewers ask that first.)
    if (!['GET', 'HEAD'].includes(req.method) || !asset) {
      res.writeHead(404).end();
      return;
    }
    try {
      let body = typeof asset[0] === 'function'
        ? JSON.stringify(await asset[0]())
        : await readFile(resolve(here, asset[0]));
      // Package the same source the game tests exercise. The panel runs it
      // only in the opaque player, exactly like a dropped cartridge.
      if (asset[2]) {
        const {slug,title,rule}=asset[2];
        const source=text=>({type:'text/javascript',text:String(text)});
        const files={'game.mjs':source(body)};
        const driving=slug==='drift-carts';
        const modules=driving ? ['drift-track','drift-rules','drift-view','drift-harbor','drift-model',
          'rail-ink','rail-stage','rail-rules'] : ['rail-radio'];
        if(!driving && slug!=='cop') modules.push('rail-rules','rail-ink','rail-stage','rail-worlds','rail-cast');
        const bodies=await Promise.all(modules.map(name=>readFile(resolve(here,'pieces',name+'.mjs'))));
        if(!driving) {
          const reel=await readFile(resolve(here,'sounds/rail',slug+'.mp3'));
          files['radio.mp3']={type:'audio/mpeg',base64:reel.toString('base64')};
        }
        modules.forEach((name,i)=>{ files[name+'.mjs']=source(bodies[i]); });
        body=JSON.stringify({
          format:'ac.oskiewar.game',version:1,
          manifest:{slug,title,description:rule,author:'Aesthetic.Computer',mode:'own',runtime:'ac-game-1',entry:'game.mjs'},
          files,
        });
      }
      // 🏷️ The page names each of its modules by the file's content hash, in its import map: `./view.mjs` is asked for as `./view.mjs?v=…`. A browser keeps a module it was handed for minutes whatever this says of caching (the edge answers max-age=60, stale-while-revalidate=300 over it, and WebKit served one four commits old on a reload), so a changed page is given an address nothing has seen. An unchanged one keeps its address and its place in every cache.
      if (asset[0] === 'index.html') {
        const page = await servedPage();
        const { build, version, stamps, live } = page;
        observeBuild(page);
        body = String(body)
          .replace('<meta name="rax-debug-regions">', () => '<meta name="rax-debug-regions" content="'+PARTITIONS.map(p=>p.debug).filter(Boolean).join(',')+'">')
          .replace('<meta name="rax-build">', () => `<meta name="rax-build" content="${build}" data-version="${version}" data-revision="${version === 'local' ? version : page.sha}" data-live='${JSON.stringify(live)}'>`)
          .replace('{"imports":{', () => `{"imports":{${Object.entries(stamps).map(([name, v]) => `"./${name}":"./${name}?v=${v}",`).join('')}`)
          .replace('src="./client.mjs"', () => `src="./client.mjs?v=${stamps['client.mjs'] || 0}"`);
      }
      res
        .writeHead(200, {
          'Content-Type': asset[1],
          // 🧵 Each address a process of its own in the browser (pair-desk.mjs `apart`: the views of a split screen are p2, p3 and p4.rax.ac, and a view only gets its own thread if both it and the page it stands in ask for this).
          'Origin-Agent-Cluster': '?1',
          ...(path === '/pair' ? { 'Content-Security-Policy': "frame-ancestors 'none'; base-uri 'none'; form-action 'none'" } : {}),
          // ⏱️ (`?profile`: the browser may sample this page's stacks, for window.raxProfile: profiler.mjs. Asked for only then, as it costs a little.)
          ...(asset[0] === 'index.html' && url.searchParams.has('profile') ? { 'Document-Policy': 'js-profiling' } : {}),
          // ⚡ A module asked for by its file's own stamp (the page's import map: ?v=…) is that file as it is now and always will be at that
          // address, so it is kept for a year and never asked again: a prompt reload no longer fetches all of rax afresh (2026-12-04: 141
          // files, 933 KB, every time). Anything else, the page included, is never kept: a release is seen at once.
          'Cache-Control': path.endsWith('.mjs') && url.searchParams.has('v') && url.searchParams.get('v') === contentStamp(body) ? 'public, max-age=31536000, immutable' : 'no-store',
          'X-Content-Type-Options': 'nosniff',
        })
        .end(req.method === 'HEAD' ? undefined : body);
    } catch {
      res.writeHead(500).end('Asset unavailable');
    }
  };
  const server = http.createServer((req, res) => {
    // ⏳ (a request holds the thread only up to its first wait: that piece is what `held` can name, by the first two steps of its path)
    const began = performance.now(), answer = handle(req, res);
    // (the painting's requests by their kind as well: a page of tiles, the preview, an older page's whole snapshot)
    const path = String(req.url).split('?')[0], paint = /\/bowl-paint\/[^/]+\/[^/]+\/(v1|preview|page)?/.exec(path);
    holding('request:' + (paint ? 'bowl-paint:' + (paint[1] || 'whole') : path.split('/').slice(0, 3).join('/').slice(0, 40)), began);
    return answer;
  });
  let stopWatching;
  server.once('listening', () => {
    lifecycle.startAt = Date.now() + 4000;
    if (!satellite) stopWatching = watchReleases(here, async () => {
      if (lifecycle.stopAt) return;
      try {
        const page = await servedPage();
        if (!lifecycle.stopAt) observeBuild(page, true);
      } catch { /* An interrupted install will be retried by /health. */ }
    });
  });
  const wss = new WebSocketServer({
    noServer: true,
    maxPayload: 8192,
    // Reuse the previous ticks on the way out. Only public room state
    // enters this socket's dictionary (see writeFrame). A client
    // can still request server_no_context_takeover or skip deflate.
    perMessageDeflate: {
      clientNoContextTakeover: true,
      threshold: 512, zlibDeflateOptions: { level: 1, memLevel: 7 },
    },
  });
  const backups = movementBackups(WebSocketServer);
  // Measure the other WebSocket path without entering a room, reserving a
  // seat or starting another snapshot stream. Only two fixed echoes.
  const probes = new WebSocketServer({ noServer: true, maxPayload: 1, perMessageDeflate: false });
  const routes = !satellite && movementRTC ? RACE_HOSTS.filter(host => raceHosts.includes(host)) : [];
  const race = routes.length ? raceHome(WebSocket, routes, linkURL) : null;
  const relay = satellite ? raceRelay(WebSocketServer) : null;
  const builderWss = new WebSocketServer({
    noServer: true,
    maxPayload: 32768,
    perMessageDeflate: false,
  });
  // 🛸 An agent flying its own person's tab (agent-lane.mjs): small asks only.
  const agentWss = new WebSocketServer({ noServer: true, maxPayload: 8192, perMessageDeflate: false });
  const tvWss = new WebSocketServer({ noServer: true, maxPayload: 512, perMessageDeflate: false });
  // 🔗 The link: hosts that keep neighbouring rooms tell each other who
  // stands in them (tellBeyond), so a seam between hosts is looked across
  // like any other. lith dials; a satellite answers only lith's address,
  // read from Caddy's X-Forwarded-For (it sets that itself; a client's own
  // headers are not believed).
  const linkWss = new WebSocketServer({ noServer: true, maxPayload: 1 << 20, perMessageDeflate: false });
  const links = new Map(); // socket → the host at its other end
  const heard = new Map(); // host → { at, rooms: [{ key, people, eyes }] }
  // ⚽ The balls as home says (a satellite runs no dispenser of its own: one ball, one clock, lith's).
  let farBallsHeard = { at: 0, balls: [] };
  // 🧱 A build asked in a room another host keeps: run here for the asker's
  // own identity at home (the page's home token, sent on by that host), and
  // every word of it said back to their page over the link.
  const buildFor = async (host, m) => {
    const op = m.op || {}, who = m.who || {};
    if (!['prompt', 'restore', 'remove'].includes(op.type) || !Number.isInteger(m.seat)) return;
    const pose = m.pose && ['x', 'y', 'z', 'yaw'].every((k) => Number.isFinite(m.pose[k])) ? { ...m.pose, pitch: m.pose.pitch || 0 } : null;
    let owner;
    try { owner = (await store.identity(typeof who.homeToken === 'string' ? who.homeToken : '')).owner; } catch { return; }
    const page = { readyState: 1, bufferedAmount: 0, send: (text) => sendTo(host, { type: 'to', linkId: m.linkId, text }) };
    const handle = typeof who.handle === 'string' ? who.handle : null, token = typeof who.token === 'string' ? who.token : null;
    if (op.type === 'prompt') {
      const keeping = typeof op.objectId === 'string' && !!handle && handle.toLowerCase() === keeper;
      builders.request(page, m.room, owner, m.seat, op, { guest: !token, keeper: keeping, player: pose, member: { handle, token } });
    } else if (op.type === 'restore' && typeof op.code === 'string' && /^[A-Za-z0-9]{2,16}$/.test(op.code))
      void builders.restore(page, m.room, owner, m.seat, op.code, Builders.rid(op) || undefined, pose);
    else if (op.type === 'remove' && typeof op.objectId === 'string')
      void store.removeObject(m.room, op.objectId, handle || owner).then((gone) => { if (gone) builders.broadcast(m.room); });
  };
  // 🎯 Score a kill made over a seam, if that seat is still the one who fired.
  const creditHere = (key, seat, by) => {
    const there = rooms.get(key), m = there?.members?.[seat];
    if (!there || !Number.isInteger(seat) || !m) return;
    const name = m.handle ? `@${m.handle}` : m.name || null;
    if (by && name !== by) return;
    there.match.credit(seat);
  };
  // Who stands in a room kept elsewhere, as bodies a ball can meet (from the link's people).
  const farBodies = (key) => {
    for (const { at, rooms: far } of heard.values()) {
      if (Date.now() - at > 1500) continue;
      const f = far.find((x) => x.key === key);
      if (f) return f.people.map(([, , seat, x, y, z, yaw, pitch, vx, vz]) => ({ seat: -1 - seat, x, y, z, yaw, pitch, vx, vz, vy: 0, alive: true, onGround: true }));
    }
    return [];
  };
  let linking = true;
  const linkIp = (req) => {
    const peer = (req.socket?.remoteAddress || '').replace(/^::ffff:/, '');
    if (!/^(::1|127\.)/.test(peer)) return peer;
    return String(req.headers['x-forwarded-for'] || '').split(',').pop().trim() || peer;
  };
  const sendLink = (message) => {
    const text = JSON.stringify(message);
    for (const ws of links.keys()) if (ws.readyState === WebSocket.OPEN && ws.bufferedAmount < 1 << 20) ws.send(text);
  };
  const sendTo = (host, message) => {
    const text = JSON.stringify(message);
    for (const [ws, h] of links) if (h === host && ws.readyState === WebSocket.OPEN) ws.send(text);
  };
  // One outstanding identity per live satellite client. Resend the same
  // request if the home link returns before the client disconnects.
  const pendingIdentities = new Map();
  const worldIdentity = (ws, token) => {
    if (!satellite) return store.identity(token);
    const request = { type: 'reserve-drone', id: randomUUID(), token, fresh: randomBytes(32).toString('hex') };
    return new Promise((resolve, reject) => {
      const closed = () => {
        pendingIdentities.delete(request.id);
        reject(new Error('Client disconnected'));
      };
      ws.once('close', closed);
      pendingIdentities.set(request.id, { request, finish(identity) {
        ws.off('close', closed);
        pendingIdentities.delete(request.id);
        if (identity) resolve(identity);
        else reject(new Error('Home identity unavailable'));
      } });
      sendTo(homeHost, request);
    });
  };
  const hearLink = (ws, host) => {
    links.set(ws, host);
    if (satellite && host === homeHost)
      for (const { request } of pendingIdentities.values()) ws.send(JSON.stringify(request));
    // 🧱 A satellite's rooms: what home keeps of them, said as the link opens.
    if (!satellite) for (const [room, h] of Object.entries(roomHosts)) if (h === host) sendTo(host, { type: 'objects', room, objects: store.stored(room) });
    ws.on('message', (raw) => {
      let m;
      try { m = JSON.parse(raw); } catch { return; }
      if (!satellite && m?.type === 'reserve-drone' && typeof m.id === 'string' && /^[0-9a-f]{64}$/.test(m.fresh)) {
        const reply = (identity) => {
          if (ws.readyState === WebSocket.OPEN) ws.send(JSON.stringify({ type: 'reserved-drone', id: m.id, identity }));
        };
        void store.identity(m.token, m.fresh).then(reply, () => reply(null));
        return;
      }
      if (!satellite && m?.type === 'drone-crash' && typeof m.owner === 'string') {
        const name = store.data.droneLedgerNames?.[m.owner] || store.data.droneNames?.[m.owner];
        if (typeof name === 'string') void deaths?.countDrone?.(name, 'crash');
        return;
      }
      if (satellite && host === homeHost && m?.type === 'reserved-drone') {
        pendingIdentities.get(m.id)?.finish(m.identity);
        return;
      }
      // Only what that host keeps is believed of it.
      // 🎒 A thing of ours, carried to that host, left lying there: home again here.
      if (m?.type === 'home' && typeof m.id === 'string') {
        if (store.carried.get(m.id)?.room === `~${host}`) { const was = store.uncarry(m.id); builders.broadcast(was.origin); }
        return;
      }
      if (m?.type === 'balls' && Array.isArray(m.balls) && satellite) {
        farBallsHeard = { at: Date.now(), balls: m.balls.slice(0, 16).filter((b) => typeof b?.room === 'string' && ['x', 'y', 'z', 'vx', 'vy', 'vz'].every((k) => Number.isFinite(b[k]))) };
        return;
      }
      // A peer on the previous build can still have shots and scoring
      // receipts in flight. Only accept transfers across a live seam.
      if ((m?.type === 'round' || m?.type === 'credit') && typeof m.room === 'string' && !keptAt(m.room)) {
        const match = rooms.get(m.room)?.match;
        if (!match?.routeRound && !match?.open?.length) return;
        if (m.type === 'credit') creditHere(m.room, m.seat, m.by);
        else if (!match.routeRound || !m.from?.room || latticeCentre(m.from.room, HOME_ROOM)) match.takeRound(m);
        return;
      }
      // 🧱 Building in a room another host keeps, done here (home keeps the store).
      if (m?.type === 'build' && !satellite && typeof m.room === 'string' && keptAt(m.room) === host) { void buildFor(host, m); return; }
      if (satellite && m?.type === 'objects' && typeof m.room === 'string' && !keptAt(m.room)) { store.setMirror(m.room, m.objects); builders.broadcast(m.room); return; }
      if (satellite && m?.type === 'jobs' && typeof m.room === 'string' && rooms.has(m.room)) {
        const text = JSON.stringify({ type: 'jobs', jobs: Array.isArray(m.jobs) ? m.jobs : [] });
        for (const ws of rooms.get(m.room).clients.keys()) sendText(ws, text);
        return;
      }
      if (satellite && m?.type === 'to' && typeof m.linkId === 'string' && typeof m.text === 'string') {
        for (const room of rooms.values()) for (const [ws, member] of room.sessions)
          if (member.linkId === m.linkId && ws.readyState === WebSocket.OPEN) return sendText(ws, m.text);
        return;
      }
      if (m?.type === 'stood' && Array.isArray(m.rooms))
        heard.set(host, { at: Date.now(), rooms: m.rooms.filter((r) => typeof r?.key === 'string' && keptAt(r.key) === host &&
          Array.isArray(r.people) && Array.isArray(r.eyes)).slice(0, 64).map((r) => ({ key: r.key, people: r.people.slice(0, 64), eyes: r.eyes.slice(0, 64),
            shots: Array.isArray(r.shots) ? r.shots.slice(0, 32).filter((b) => Array.isArray(b) && b.length === 7 && b.every(Number.isFinite)) : [] })) });
    });
    ws.on('close', () => { if (links.get(ws) === host) links.delete(ws); heard.delete(host); });
    ws.on('error', () => {});
  };
  const dial = (host) => {
    if (!linking) return;
    let ws;
    try { ws = new WebSocket(linkURL(host)); } catch { setTimeout(() => dial(host), 3000).unref?.(); return; }
    ws.on('open', () => hearLink(ws, host));
    ws.on('close', () => { if (linking) setTimeout(() => dial(host), 3000).unref?.(); });
    ws.on('error', () => {});
  };
  if (!satellite) for (const host of new Set(Object.values(roomHosts))) if (host && host !== selfHost) dial(host);
  const upgrade = (req, socket, head) => {
    let url, origin;
    try {
      url = new URL(req.url, 'http://localhost');
      origin = req.headers.origin && new URL(req.headers.origin);
    } catch {
      socket.destroy();
      return;
    }
    if (alias && url.pathname.startsWith(`${alias}/`)) url.pathname = prefix + url.pathname.slice(alias.length);
    if (url.pathname === `${prefix}/link`) {
      if (!satellite || !linkFrom.includes(linkIp(req))) {
        socket.write('HTTP/1.1 403 Forbidden\r\nConnection: close\r\n\r\n');
        socket.destroy();
        return;
      }
      if (url.searchParams.get('race') === '1') {
        if (origin) return socket.destroy();
        return linkWss.handleUpgrade(req, socket, head, relay.attach);
      }
      linkWss.handleUpgrade(req, socket, head, (ws) => hearLink(ws, homeHost));
      return;
    }
    if (url.pathname === `${prefix}/builder`) {
      if (!builders.authorized(req.headers.authorization)) {
        socket.write('HTTP/1.1 401 Unauthorized\r\nConnection: close\r\n\r\n');
        socket.destroy();
        return;
      }
      builderWss.handleUpgrade(req, socket, head, (ws) => builders.attach(ws));
      return;
    }
    if (url.pathname === `${prefix}/tv`) {
      if (req.headers.origin || satellite || tvWss.clients.size >= 8) {
        socket.destroy();
        return;
      }
      tvWss.handleUpgrade(req, socket, head, station.attach);
      return;
    }
    if (url.pathname === `${prefix}/agent`) {
      // (A page has an Origin; Aesel and an agent's tool have none. A piece can hold its person's token, so no page may fly.)
      if (req.headers.origin) {
        socket.write('HTTP/1.1 403 Forbidden\r\nConnection: close\r\n\r\n');
        socket.destroy();
        return;
      }
      agentWss.handleUpgrade(req, socket, head, (ws) => agentLane.attach(ws));
      return;
    }
    if (
      (url.pathname !== `${prefix}/play` && url.pathname !== `${prefix}/race`) ||
      (origin && origin.host !== req.headers.host && !origins.includes(origin.host.replace(VIEW_HOST, 'rax.ac')))
    ) {
      socket.destroy();
      return;
    }
    // Already loaded pages and direct sockets: 4005 stops the client's retries.
    // Close before opening a room, assigning a drone or registering a movement socket.
    if (isLightpanda(req)) {
      return wss.handleUpgrade(req, socket, head, ws => {
        ws.on('error', () => ws.terminate());
        ws.close(4005, 'read only');
      });
    }
    if (url.pathname === `${prefix}/race`)
      return relay ? relay.upgrade(req, socket, head) : socket.destroy();
    if (req.headers['sec-websocket-protocol'] === ROUTE_PROBE) {
      if (satellite || !origin || url.search || probes.clients.size >= 32) return socket.destroy();
      return probes.handleUpgrade(req, socket, head, ws => {
        const deadline = setTimeout(() => ws.terminate(), 3000);
        deadline.unref();
        ws.on('error', () => ws.terminate());
        ws.once('close', () => clearTimeout(deadline));
        let replies = 0;
        ws.on('message', (raw, binary) => {
          if (binary || raw.toString() !== '?' || ++replies > 2) return ws.terminate();
          ws.send('!');
          if (replies === 2) ws.close();
        });
      });
    }
    if (url.searchParams.get('movement') === 'backup')
      return backups.upgrade(req, socket, head);
    const audienceAllowed = ['https://aesthetic.computer', 'https://rax.ac', 'https://www.aesthetic.computer'].includes(origin?.origin.replace(VIEW_HOST, 'rax.ac')) &&
      req.headers.dnt !== '1' && req.headers['sec-gpc'] !== '1' &&
      !automatedVisit({ userAgent: req.headers['user-agent'] });
    // 🏳️ The country the visitor connects from, as Cloudflare says (CF-IPCountry: two letters), for the flag by their name (view.mjs). Not for a browser that asks not to be tracked, and never anything finer.
    const country = req.headers.dnt === '1' || req.headers['sec-gpc'] === '1' ? null
      : /^[A-Z]{2}$/.test(req.headers['cf-ipcountry'] || '') && !['XX', 'T1'].includes(req.headers['cf-ipcountry']) ? req.headers['cf-ipcountry'] : null;
    wss.handleUpgrade(req, socket, head, (ws) =>
      wss.emit('connection', Object.assign(ws, { ip: ipOf(req), country }), url, req.headers.authorization, audienceAllowed),
    );
  };
  const detach = [];
  const attach = (host) =>
    detach.push(
      attachSocketRoute(
        host,
        [prefix, ...(alias ? [alias] : [])].flatMap((p) => [`${p}/play`, `${p}/race`, `${p}/builder`, `${p}/link`, `${p}/agent`, `${p}/tv`]),
        upgrade,
        {
          allowQuery: true,
        },
      ),
    );
  attach(server);
  // With context takeover, ws ignores its size threshold. Keep grants,
  // identity, chat, and other private replies out even when they are large.
  const publicBulk = new Set(['bowl-paint', 'platform-paint', 'chalk', 'chalk-ops']);
  const writeFrame = (ws, text, type) => {
    const compress = type === 'snapshot' || type === 'ball'
      ? Buffer.byteLength(text) >= COMPRESS_GAME_BYTES
      : text.length >= 512 && publicBulk.has(type);
    ws.send(text, { compress });
  };
  const send = (ws, data) => {
    // A handle joining mid-show needs the current counts even if they never change.
    if (data.type === 'presence' && data.self?.signedIn && data.self.handle)
      data = { ...data, studio: station.audience() };
    if (ws.readyState !== WebSocket.OPEN) return;
    if (ws.bufferedAmount > 256 * 1024) {
      ws.close(1013, 'Connection too slow');
      return;
    }
    if (movementRTC && ['welcome', 'role', 'arrival'].includes(data.type)) {
      backups.reset(ws);
      race?.reset(ws);
      ws.movementEpoch = (ws.movementEpoch || 0) + 1;
      ws.movementSeen = undefined;
      data = { ...data, movementEpoch: ws.movementEpoch, movementRecovery: 1,
        ...(race && rooms.get(STAGE)?.clients.get(ws) >= 0 && { raceHosts: routes }) };
    }
    if (data.type === 'role' && data.seat < 0) {
      notepat.release(ws);
      garden.stop(ws);
      arcade.release(ws);
      drift.release(ws);
    }
    if (diagnostics.enabled && ws.diagnosticJobs &&
      ['objects', 'build-accepted', 'build-result'].includes(data.type)) {
      const now = Date.now();
      for (const [id, at] of ws.diagnosticJobs) if (now - at > 300000) ws.diagnosticJobs.delete(id);
      const ids = data.type === 'objects' ? data.jobs.map((j) => j.id)
        : ['build-accepted', 'build-result'].includes(data.type) && data.id ? [data.id] : [];
      for (const id of ids) ws.diagnosticJobs.set(id, now);
      while (ws.diagnosticJobs.size > 32) ws.diagnosticJobs.delete(ws.diagnosticJobs.keys().next().value);
    }
    writeFrame(ws, JSON.stringify(data), data.type);
  };
  const sendSnapshot = (ws, room) => send(ws, courtView(room, room.match.snapshot(), room.clients.get(ws)));
  // 📺 A TV nobody is signed in to shows the show's public counts on its
  // title and in attract mode (stream-wall.mjs), as soon as they change.
  const station = tiktokStation({ keys: cameraKeys, origin: () => rooms.get(STAGE), send,
    audience: studio => {
      // Changes and the final null go to every signed-in handle, in any room.
      // Keep tv-status and tv-control on the owner's authenticated path.
      const stage = rooms.get(STAGE);
      for (const m of connections)
        if (((m.streamWall || m.streamCounts) && m.room === stage) || (m.ready && m.signedIn && m.handle))
          send(m.ws, { type: 'stream-audience', studio });
    } });
  // Broadcast speech independently of the private Aesel receipt.
  // Derive the identity and mouth exclusively from the current player.
  function sayInRoom(room, member, text, source) {
    const who = room.public(member);
    const present = () => room.sessions.get(member.ws) === member && member.seat === who.seat && member.handle === who.handle;
    void speakInRoom(room, { type: 'said', seat: who.seat, handle: who.handle, name: who.name, colors: who.colors, text, ...(source && { source }) }, present,
      !source && member.signedIn ? member.accountId : null);
  }
  async function speakInRoom(room, message, present, verifiedAccountId) {
    // Load lazily so a missing dependency cannot take down the game. Nothing
    // reaches the room, voice cache or synthesizer if moderation is offline.
    try {
      const clean = await loadChatFilter();
      if (!present()) return false;
      message.text = clean(message.text);
      if (message.name) message.name = clean(message.name);
      if (message.handle) message.handle = clean(message.handle);
    } catch {
      return false;
    }
    // Never put merged service chat into the camera or a spectator replay.
    // Check seats again when synthesis finishes, including after a handoff.
    // A signed-out TV's title shows it too, but only a seat ever hears it.
    const seated = client => {
      const seat = room.clients.get(client);
      return seat >= 0 && room.sessions.get(client)?.seat === seat;
    };
    const wall = client => room.clients.get(client) === -1 && !!room.sessions.get(client)?.streamWall;
    const hears = client => !message.studio || seated(client);
    const listening = client => message.studio ? seated(client) || wall(client) : room.clients.has(client);
    const listeners = [...room.clients.keys()].filter(listening);
    if (!listeners.length) return false;
    // The wall's copy carries no voice to fetch or play.
    const shown = message.studio ? { ...message } : message;
    if (!listeners.some(hears)) {
      for (const client of listeners) send(client, shown);
      return true;
    }
    const requested = performance.now();
    const { voiceId, line } = speech.request(message, present, verifiedAccountId);
    if (line) message.lineId = randomUUID();
    if (voiceId) message.voiceId = voiceId;
    for (const client of listeners) send(client, hears(client) ? message : shown);
    if (!line) return true;
    if (voiceId) line.then(voice => {
      const ms = Math.round(performance.now() - requested);
      voiceService.requests++;
      if (!voice) voiceService.failures++;
      voiceService.totalMs += ms;
      voiceService.maxMs = Math.max(voiceService.maxMs, ms);
    });
    // Synthesize in parallel, then release in chat order to the listeners
    // who were here for the text. A cached answer cannot beat its question.
    room.voiceTail = Promise.all([room.voiceTail, line]).then(([, voice]) => {
      if (!voice || !present()) return;
      const voiced = { type: 'voiced', lineId: message.lineId, seat: message.seat, text: message.text, voiceId, ...voice };
      for (const client of listeners) if (listening(client) && hears(client)) send(client, voiced);
    });
    return true;
  }
// Players plus as many watchers again.
const ROOM_CONNECTIONS = MAX_PLAYERS * 2;
const bowlCommands = new Map(Object.keys(games).map(game=>[game+'-open',game]));
const bowlActions = new Set([
  ...bowlCommands.keys(), 'wings-take','torch-take','jungle-return','drone-training',
  'no-paint-press','tower-station','piano-voice','screen-focus',
  'drift-watch','drift-drive','rail-watch','rail-start','rail-pulse','oskie-watch','oskie-frame',
]);
// The court has no travelling, building, cameras or pilot controls.
const courtMessages = new Set([
  'identity','account','account-none','handle-check','pair','seat-active','ping','reticle','ac-view',
  'input','movement-open','movement-answer','movement-backup','shapes-kept','shapes-lost',
  'scores','say','court-report','court-standings','linger','rise','wear-sunglasses',...bowlCommands.keys(),
]);
// Public guests can move, use the Whistlegraph stone and browse the shop.
// Keep transport, recovery, identity and pairing working on the same wire.
// New game actions need an explicit decision here before trials can use them.
const trialPlace = place => place === STAGE || place === GIB_ROOM;
const trialMessages = new Set([
  'identity','account','account-none','handle-check','pair','arrive','take-body','guest-play','seat-active',
  'input','movement-open','movement-answer','movement-backup','race-bind','ping','reticle','ac-view','pad','device',
  'frame-pace','wire-pace','stall','diagnostic','shapes-kept','shapes-lost','scores',
  'bowl-resume','bowl-restored','bowl-wash-ready','linger','obby-open','gib-t','rc-control',
  // 📏 Counting, not play: the walk log's audience row and the labelled-link milestones (entry-counts.mjs). Left off
  // this list, a guest's open, first input and first jump were dropped here before their handlers below (2026-12-19).
  'audience','entry-milestone',
]);
// Only an explicit choice on a screen warrants a reminder. Focus and
// cursor updates from older clients are passive.
const screenHandle = new Map([
  ['no-paint-press','paint'], ['tower-station','radio'], ['piano-voice','piano'],
]);
const needsHandle = new Set(['window-step','jungle-return',...bowlCommands.keys(),'wings-take','torch-take',
  'buy-pop','buy-sunglasses','buy-tee','wear-tee','prompt','screen','kidlisp-mod','paint','restore','say','take-drone','drone-training','teleport']);
  const sendText = (ws, text, type) => {
    if (ws.readyState !== WebSocket.OPEN) return;
    if (ws.bufferedAmount > 256 * 1024) {
      ws.close(1013, 'Connection too slow');
      return;
    }
    writeFrame(ws, text, type);
  };
  // Only the observers who were here when the last screen left see the launch.
  // A disconnect has a short grace period for a reload or a network handoff.
  const departures = new Map();
  function depart(room, member, seat, about, deliberate) {
    if (room.match.competitive) return;
    const body = room.match.seats[seat]?.player;
    if (!body) return;
    const who = room.person(member);
    const present = () => [...connections].some(c => c !== member && c.ready && room.person(c) === who);
    if (present()) return;
    clearTimeout(departures.get(who));
    departures.delete(who);
    const peers = [...room.sessions.values()].filter(r => r !== member && r.ready);
    if (!peers.length) return;
    const { x, y, z } = body;
    const frame = JSON.stringify({ type: 'departure', room: room.key, oldSeat: seat, handle: about.handle,
      name: about.name || 'guest ' + (seat + 1), colors: about.colors, x, y, z });
    const announce = () => {
      departures.delete(who);
      if (present()) return;
      for (const peer of peers)
        if (peer.ready && room.sessions.get(peer.ws) === peer) sendText(peer.ws, frame);
    };
    if (deliberate) announce();
    else departures.set(who, setTimeout(announce, 850).unref());
  }
  // A handle's whole $ history: every KidLisp object it has published, from
  // any session, newest first. Read from the store for at most 30 s at a time.
  // The newest THUMBED rows carry a tiny picture (base64 RGB, TINY square).
  const THUMBED = 64;
  const handleHistories = new Map();
  async function handleHistory(handle) {
    const cached = handleHistories.get(handle);
    if (cached && Date.now() - cached.at < 30000) return cached.items;
    const r = await fetch(`https://aesthetic.computer/api/store-kidlisp?recent=true&limit=100000&handle=${encodeURIComponent(handle)}`, { signal: AbortSignal.timeout(10000) });
    const { recent = [] } = await r.json();
    // Loaded on first use, so the renderer can never stop lith from starting.
    const { tinyThumb, isObjectLisp } = await import('./tiny-thumbs.mjs');
    const items = recent
      .filter((x) => typeof x.code === 'string' && isObjectLisp(x.source))
      .map((x, i) => ({
        code: x.code,
        name: (/^\s*;\s*([^#\n][^\n]*)/.exec(x.source)?.[1] || x.code).trim().slice(0, 40),
        at: x.when,
        thumb: i < THUMBED ? tinyThumb(x.code, x.source) : null,
      }));
    handleHistories.set(handle, { at: Date.now(), items });
    if (handleHistories.size > 256) handleHistories.delete(handleHistories.keys().next().value);
    return items;
  }
  async function sendHandleHistory(ws, handle) {
    try {
      send(ws, { type: 'handle-history', handle, items: await handleHistory(handle) });
    } catch {
      send(ws, { type: 'handle-history', handle, items: [], error: true });
    }
  }
  // Braincells: AC's allowance, read with the player's own sign-in and sent
  // to them alone. Refreshed every minute and after each build.
  async function braincellsWith(token) {
    try {
      const r = await fetch('https://aesthetic.computer/api/aesel-credits', { headers: { authorization: `Bearer ${token}` }, signal: AbortSignal.timeout(6000) });
      if (!r.ok) return null;
      const b = await r.json();
      return Number.isFinite(b.remaining) ? { remaining: b.remaining + (Number.isFinite(b.purchased) ? b.purchased : 0), limit: b.limit } : null;
    } catch { return null; }
  }
  async function refreshBraincells(ws, member) {
    if (ws.readyState !== WebSocket.OPEN) return;
    if (!member?.token) {
      // A guest: the day's allowance, once their identity is known.
      if (member?.owner && !member.handle) send(ws, { type: 'braincells', remaining: builders.guestRemaining(member.owner), limit: GUEST_BUILDS }); // (a paired handle has no token here, and is no guest: its count came once at pairing)
      return;
    }
    try {
      const r = await fetch('https://aesthetic.computer/api/aesel-credits', {
        headers: { authorization: `Bearer ${member.token}` },
        signal: AbortSignal.timeout(6000),
      });
      if (!r.ok) return;
      const b = await r.json();
      if (Number.isFinite(b.remaining))
        send(ws, { type: 'braincells', remaining: b.remaining + (Number.isFinite(b.purchased) ? b.purchased : 0), limit: b.limit });
    } catch {}
  }
  // Every 4 s for anyone with a build going (so spending shows as it
  // happens), otherwise every minute.
  let braincellTick = 0;
  const braincellTimer = setInterval(() => {
    braincellTick++;
    for (const [key, room] of rooms)
      for (const [ws] of room.clients) {
        const member = room.sessions.get(ws);
        const busy = member?.owner && [...builders.jobs.values()].some((j) => j.room === key && j.owner === member.owner);
        if (busy || braincellTick % 15 === 0) void refreshBraincells(ws, member);
      }
  }, 4000);
  // 🚧 Where a build may not stand: in the room's own solids, in the car, in
  // front of its door, in the lobby's entrance or on the walk that leads to it.
  const clear = (xMin, xMax, zMin, zMax) => ({ type: 'box', xMin, xMax, yMin: 0, yMax: 12, zMin, zMax });
  const keepClear = (key) => [
    ...wallsFor(key),
    // The car, and an aisle from its door to the middle of the room.
    ...(hasCar(key) ? [clear(-CAR, CAR, -1, CAR_Z + CAR)] : []),
    ...(key === GROUND ? [clear(-DOOR, DOOR, LOBBY_FRONT - 2, LOBBY_FRONT + 2), clear(-1.2, 1.2, -halfOf(key), CAR_Z - CAR)] : []),
  ];
  const builders = new Builders({ token: builderToken, store, rooms, send, sendText, publish: publishKidlisp, diagnostics, solids: keepClear });
  // 🌐 A room kept on another host is told there of what is built in it (objects) and the line of builds (jobs).
  builders.onRoom = (room, kind) => {
    const host = keptAt(room);
    if (satellite || !host) return;
    if (kind === 'state') sendTo(host, { type: 'objects', room, objects: store.stored(room) });
    else sendTo(host, { type: 'jobs', room, jobs: builders.jobRows(room) });
  };
  // Off unless a transcript is named, and only in the listed rooms.
  const devRecent = [];
  const devRoom = (key) => !!devLog && devLogRooms.includes(key);
  const stopDevLog = devLog
    ? tailDevLog(devLog, (entry) => {
        const item = { ...entry, at: Date.now() };
        devRecent.push(item);
        if (devRecent.length > 4) devRecent.shift();
        for (const [key, room] of rooms)
          if (devRoom(key))
            for (const ws of room.clients.keys())
              send(ws, { type: 'dev-log', entries: [item] });
      })
    : () => {};
  wss.on('connection', async (ws, url, authorization, audienceAllowed) => {
    try {
      await ready;
    } catch {
      ws.close(1011, 'Object storage unavailable');
      return;
    }
    if (ws.readyState !== WebSocket.OPEN) return;
    const joinBegan = performance.now(); // ⏳ (everything from here to the socket's listener below runs in one piece)
    // (🏠 one room: whatever place in the world was asked for, it is the one room.)
    const requested = url.searchParams.get('room') || (oneRoom ? HOME_ROOM : 'lobby');
    const roomId = placeFor(requested, oneRoom);
    if (
      !/^[a-z0-9-]{1,32}$/.test(roomId) ||
      !PROTOCOLS.includes(url.searchParams.get('protocol'))
    ) {
      ws.close(1008, 'Invalid room or build');
      return;
    }
    if (satellite && !onlyRooms.includes(roomId)) {
      ws.close(1008, 'Not kept here');
      return;
    }
    // 🧵 The place this socket stands in. It changes when the body walks over a
    // line or rides the car on a socket that stays (`stay=1`, relocate below).
    let key = roomId;
    if ((key.startsWith('pod-') && !geography.geography.pod(key)) ||
        (key.startsWith('floor-') && !tower.tower.forRoom(key)) ||
        (key === ROOF && !tower.tower.top) || // (the roof lies on the highest floor: no floors, no roof)
        (parseBlock(key) && !onLap(parseBlock(key)))) {
      ws.close(1008, 'Place is not open'); return;
    }
    // The room of a place, made if nobody is in it yet; null when the server is full.
    const openRoom = (key) => {
      if (rooms.has(key)) return rooms.get(key);
      if (rooms.size >= 96) return null;
      rooms.set(key, new Room(send, { guests, connections, equip, born: key === STAGE ? bowlBorn : undefined }));
      const opened = rooms.get(key);
      opened.key = key;
      opened.match.handleNeeded = seat => {
        for (const m of opened.sessions.values())
          if (m.seat === seat && m.trial) m.needHandle?.();
      };
      if (key === GIB_ROOM) {
        opened.match.shop = true;
        opened.match.wristMode = 'off';
        opened.match.spawnAt = seat => openEntrance(shopSpawn(seat),opened.match.seats);
      }
      opened.match.routeRound = roundRouter(key, HOME_ROOM, HORIZON);

      const bodySeatFor = m => {
        if (m.seat>=0) return m.seat;
        const person=opened.person(m);
        return opened.parked.get(person)?.seat ?? [...opened.sessions.values()].find(r=>r.seat>=0 && opened.person(r)===person)?.seat;
      };
      opened.trainerSeat = bodySeatFor;
      opened.match.flowerBook = seat => flowerBook([...opened.sessions.values()].find(m=>m.ready && m.seat===seat));
      opened.match.mayTrain = (seat, pilotEye) => [...opened.sessions.values()].some(m =>
        m.ready && m.signedIn && (pilotEye ? m.eye === pilotEye && bodySeatFor(m) === seat : m.seat === seat));
      opened.match.trainingDenied = seat => {
        const player=[...opened.sessions.values()].find(m=>m.seat===seat);
        if (player) send(player.ws,{type:'training-reply',message:TRAINING_SIGN_IN});
      };
      opened.match.trainerEyeOf = seat => [...opened.sessions.values()].find(m=>m.seat===seat)?.eye;
      opened.match.pilotingSideDrone = seat => [...opened.sessions.values()].some(m=>m.ready && m.seat<0 && bodySeatFor(m)===seat);
      opened.match.trainerNameOf = seat => [...opened.sessions.values()].find(m=>m.seat===seat)?.droneName ||
        [...opened.sessions.values()].find(m=>bodySeatFor(m)===seat)?.droneName;
      opened.match.droneFanLost = (eye,mask) => {
        const pilot=[...opened.sessions.values()].find(m=>m.eye===eye);
        if (pilot) pilot.lostFans=mask;
      };
      // 🛸 A body's device shot down (match.mjs roundImpact): gone from the room, and not out again until it has rebuilt.
      opened.match.deviceDown = seat => {
        const m = [...opened.sessions.values()].find(m => m.seat === seat);
        if (m) { m.device = null; m.deviceDownUntil = Date.now() + DEVICE_REBUILD_MS; }
      };
      opened.match.droneDown = event => {
        const m = [...opened.sessions.values()].find(m => m.eye === event.eye);
        if (!m) return;
        const now = Date.now();
        if (opened.match.training?.eye===m.eye) opened.match.endTraining('interrupted');
        m.lostFans=0;
        m.respawnAt = now + DRONE_RESPAWN_MS;
        m.look = null;
      };
      { const made = rooms.get(key); made.match.nameOf = (seat) => { const m = made.members?.[seat]; return m ? (m.handle ? `@${m.handle}` : m.name || null) : null; }; }
      rooms.get(key).match.half = halfOf(key);
      const field = battlefield(key);
      if (field) {
        opened.match.spawnAt = seat => fieldSpawn(opened.match.survival?.field ?? field, seat, CFG.eyeHeight);
        if (zombieField(key)) opened.match.survival = new ZombieWaves(field);
        if (field.key === FOUNDRY.key) opened.match.trampoline = new Trampoline([], FOUNDRY_MAT);
      }
      if (key === STAGE) {
        opened.match.onAction = (type, fields) => stageActions.record(opened, type, fields);
        opened.match.bowlPaint = paintStore.map;
        opened.match.guestSessions = () => opened.sessions.values();
        opened.match.liveLens = () => {
          const tv = opened.tvEye;
          if (!tv || tv.ws.readyState !== WebSocket.OPEN || Date.now()-tv.at > 1200) return null;
          const [x,y,z] = tv.pose;
          return {x,y,z};
        };
        opened.match.platformPaint = platformStore.map;
        for (const map of [paintStore.map, platformStore.map])
          map.onStroke = (...args) => sendStroke(opened, map, ...args);
      }
      if (isBowl(key) && BARE_STAGE && PLAIN_ROOF) {
        opened.bowlBall = opened.match.bowlBall = createBowlSoccer(opened.match,
          seat => [...opened.parked.values()].some(body => body.seat === seat));
        opened.match.onPlayerBop = (attacker, target) =>
          opened.match.stageScheme === 'practice' && opened.bowlBall.playerBop(attacker, target);
        opened.callPlay = ballCommentary(ballVoice, HZ);
        opened.match.soccer = true;
        const m = opened.match;
        const mode = process.env.RAX_BOWL_WRIST;
        const wrist = mode === 'attached' || mode === 'off' ? mode : 'pickup';
        m.wristMode = wrist;
        store.bowlGuns = [];
        store.waveItems = [];
        delete store.courtGear;
        m.onBowlGuns = guns => {
          // Only a projected snapshot may place a gun in a player's hand.
          store.bowlGuns = guns.map(o => ({...o, x:0, z:0}));
          if (m.competitive) store.courtGear = store.bowlGuns;
          builders.broadcast(STAGE);
        };
        m.onWaveItems = items => {
          store.waveItems = items;
          builders.broadcast(STAGE);
        };
        // The public bowl keeps its full capacity between games. Protect a
        // verified round in place, then admit everyone who arrived during it.
        opened.fairPlay = new FairPlay(opened, scores, {
          official:!guests && !debugClock && !satellite, review,
          ledger:!guests && !debugClock && !satellite ? gameEvents : null,
          protect(on) {
            m.competitive = on;
            m.wristMode = on ? 'off' : wrist;
            if (on) {
              store.courtGear = m.headsRound
                ? rackFor(STAGE, HATCH_HOMES.map((_, i) => i), HATCH_HOMES) : store.bowlGuns;
              for (const ws of opened.clients.keys()) leaveBowlScreens(ws);
            } else {
              delete store.courtGear;
              // Ranked results have their own ledger. Keep their final
              // knockouts out of public kill and death totals.
              m.deaths.length = 0;
              scores.baseline(opened);
              opened.admitWaiting = true;
            }
            builders.broadcast(STAGE);
          },
        });
        opened.match.setObjects(store.objects(key));
      }
      if (isBowl(key)) {
        opened.match.refreshWaveWalls = () => opened.match.setWalls(solidsFor(key));
        opened.match.stageChanged = heldSlots => {
          if (opened.match.competitive) {
            store.courtGear = opened.match.headsRound
              ? rackFor(STAGE, HATCH_HOMES.map((_, i) => i), HATCH_HOMES) : [];
            builders.broadcast(key);
          } else syncStageLoadout(opened.match, heldSlots);
          opened.match.setWalls(solidsFor(key));
        };
        opened.match.setStageScheme(!BARE_STAGE && flights.get(key)?.stageScheme === 'tower-trampoline' ? 'tower-trampoline' : 'practice'); // (🪨 the bare roof has no mat to stand on)
      }
      if (flights.has(key)) {
        rooms.get(key).match.setObjects(store.objects(key));
        rooms.get(key).match.resume(flights.get(key));
        flights.delete(key);
      }
      // 🛗 In a room with the car, bodies land in a row south of the middle,
      // facing the car: never inside it, never against a planter.
      if (key === BASEMENT) rooms.get(key).match.spawnAt = seat => ({ x: seat % 4 * 1.2, z: -5 - Math.floor(seat / 4)*0.65, yaw: 0 });
      else if (hasCar(key)) rooms.get(key).match.spawnAt = (seat) => seat === 0 ? { x: 0, z: -5, yaw: 0 }
        : { x: (seat % 2 ? -1 : 1) * 1.5 * Math.ceil((seat % 8 || 8) / 2), z: seat < 9 ? -6.3 : -7.2, yaw: 0 };
      if (key === JUNGLE_ROOM) opened.match.startJungle(seat => {
        // The room alone opens a chest. Ownership follows the runner across rooms.
        const runner = [...opened.sessions.values()].find(m=>m.ready && m.seat===seat);
        if (runner) scores.keepMedallion(rejoinKey(runner));
      });
      if (key === DIVE_ROOM) rooms.get(key).match.spawnAt = diveSpawn; // 🤿 (on the ledge, facing over the edge)
      if (key === FUNGUS_ROOM) { rooms.get(key).match.spawnAt = fungusSpawn; rooms.get(key).match.startMission({ ...DRAWN_MISSION, ...FUNGUS_ARRIVALS }); } // ✏️ (by the south wall, and the drawn cast comes from the north once a gun is taken up)
      if (isArena(key)) rooms.get(key).match.setArena(LEDGES);
      if (key === STAGE && bowlFocused(bowlMode())) { opened.match.setFocusedBowl(bowlFocused(bowlMode())); opened.match.setTimes(bowlMode() === TIMES_BOWL); opened.match.setWalls(solidsFor(key)); }
      else handoff.open(opened);
      return rooms.get(key);
    };
    let room = openRoom(key);
    if (!room) {
      ws.close(1013, 'Server full');
      return;
    }
    if (room.clients.size >= ROOM_CONNECTIONS) {
      ws.close(1013, 'Room full');
      return;
    }
    const nativeAccount = authorization?.startsWith('Bearer ');
    ws.diagnosticSession = randomUUID();
    ws.diagnosticJobs = new Map();
    let reticleAt = -Infinity;
    let diagnosticAt = -Infinity, stallAt = -Infinity, paceAt = -Infinity, wireAt = -Infinity, saidAt = -Infinity;
    const stallSession = randomUUID().slice(0, 6); // One visit, not a person.
    const creditRefreshes = new Set();
    // A page that says it is signed in waits for its handle before it is
    // seated or named, for a few seconds at most.
    const webAccount = !nativeAccount && url.searchParams.get('account') === '1';
    // 🎬 watch=1 looks on without ever taking a seat (a film's camera).
    const watching = url.searchParams.get('watch') === '1';
    ws.puppets = url.searchParams.get('puppets') === '1';
    ws.paintPages = url.searchParams.get('paint') === 'surface';
    ws.flatPaint = url.searchParams.get('paint') === 'pages';
    let cameraChallenge = watching && key === STAGE && url.searchParams.get('camera') === 'tiktok'
      ? randomBytes(24).toString('hex') : null;
    let cameraVerified = false;
    const reader = watching && key === STAGE && url.searchParams.get('camera') === 'studio-chat'
      ? studioReader({room, ws, keys:cameraKeys, send, speak:speakInRoom, fresh:freshComment}) : null;
    // 🚪 wait=1 stands at the door: a walker near a seam opens the next
    // room ahead of the step and says who they are, and is seated only when
    // they hand in the passage (an `arrive` message). So the step over the
    // line costs a word each way, not a new connection.
    let waiting = !room.match.competitive && url.searchParams.get('wait') === '1';
    // 🧵 stay=1: this page keeps its one socket from room to room (relocate).
    const stays = url.searchParams.get('stay') === '1';
    let passageAsked = !room.match.competitive && url.searchParams.get('passage');
    const dropIn = key === STAGE && BARE_STAGE && !watching && !waiting && !passageAsked &&
      url.searchParams.get('entry') === 'sky';
    const canTrial = () => guestPlay && !guests && !watching && !waiting && stays &&
      !nativeAccount && trialPlace(key);
    const trial = canTrial() && url.searchParams.get('trial') === '1';
    const member = room.add(ws, nativeAccount || webAccount || watching || waiting, dropIn, trial);
    member.needHandle = (reason='items') => {
      const now = Date.now();
      if (now - (member.promptedAt || 0) < 3000) return;
      member.promptedAt = now;
      send(ws, {type:'handle-needed',reason});
    };
    if (room.bowlBall) room.ballJoin = true;
    member.country = ws.country || null;
    // 🚁 drone=1: this screen looks on by choice (it left as a drone and comes back as one). It is given no body until it asks (`take-body`), even when it is the handle's only screen.
    member.drone = !room.match.competitive && url.searchParams.get('drone') === '1';
    // Nobody with a handle is here: say what the seat waits for, so the
    // page can ask for it (an account, or a handle on the account).
    const gate = () => {
      if (guests || watching || waiting || member.trial || member.handle || !room.sessions.has(ws)) return;
      send(ws, { type: 'gate', needs: member.signedIn ? 'handle' : 'account' });
    };
    const seatGuest = () => {
      clearTimeout(accountHold);
      if (room.sessions.has(ws) && !member.ready && !watching && !waiting) {
        member.ready = true;
        room.assign(member.handle);
      }
      gate();
    };
    // 🔐 A page that says it is signed in is waited for: six seconds for its token to come and be checked. If the check is still
    // out then (the room has just restarted and knows nobody, or the account's keeper is slow), the page is told so (`auth: slow`)
    // and waited for a while longer, and is not told it has no account while the question is still open. It was: a signed-in
    // page was shown the sign-in gate and left looking on, and the seat came later or never (2026-11-28).
    let accountSettled = false;
    let accountHold = webAccount ? setTimeout(() => {
      if (!accountAttempted || accountSettled) return seatGuest();
      send(ws, { type: 'auth', state: 'slow' });
      accountHold = setTimeout(seatGuest, VERIFY_MS * VERIFY_TRIES + 4000);
      accountHold.unref?.();
    }, 6000) : null;
    accountHold?.unref?.();
    // What stands in the room is solid for whoever comes into it.
    const furnish = () => {
      const at = key, here = room;
      // Court furniture only changes when the simulation issues or
      // returns items. A spectator joining must never rebuild live cover.
      if (here.match.competitive && here.match.slab) return;
      here.match.setObjects(at === GIB_ROOM ? [] : store.objects(at));
      here.match.setWalls(solidsFor(at));
      // An old build in the way of the car or the entrance is stood aside.
      if (hasCar(at)) void builders.tidy(at).then((moved) => {
        if (!moved) return;
        here.match.setObjects(store.objects(at));
        builders.broadcast(at);
      }).catch(() => {});
    };
    furnish();
    let arrived = false, leaving = null; // leaving: the passage this socket was last given
    // 👀 Told its place is another room, and not yet walked a step in this
    // one: a look in on the way, which leaves the avatar's rest where it was.
    let passing = false, resumed = false;
    // Restore only after proving the same account or guest identity. A
    // passage and a body already here take priority over a saved position.
    const resumeBody = () => {
      if (room.match.competitive || resumed || watching || waiting || arrived || passageAsked) return;
      if (handoff.claim(member)) { positions.forget(member); resumed = true; return; }
      // A full room might give this player a seat later. A guest can
      // already have one by the time their identity is confirmed.
      if (member.seat < 0) member.onSpawn = seat => { resumed = positions.restore(member, seat); };
      else if ((resumed = positions.restore(member))) {
        const {yaw, pitch} = room.match.seats[member.seat].player;
        send(ws, {type:'arrival', seat:member.seat, yaw, pitch});
      }
    };
    // 🎟️ A passage is the visitor themself, known a moment ago in the room
    // they left: it seats them where it leads as soon as the page says whose
    // it is, with the handle they wore, and the account is checked after.
    const arrive = () => {
      if (room.match.competitive || arrived || watching || waiting) return;
      const receipt = passageAsked, pass = passages.get(receipt);
      // 🌐 A passage from another host: fetched from it once (its name is in the receipt), then this runs again.
      if (!pass && receipt && receipt.includes('|') && !member.passageFetch) {
        const host = receipt.split('|')[0];
        if (peers.has(host)) member.passageFetch = fetchPassage(host, receipt).then((got) => {
          if (!got || got.room !== key || !(got.until > Date.now())) return;
          passages.set(receipt, { ...got, owner: null, away: false, fetched: true, from: host });
          if (ws.readyState === WebSocket.OPEN && room.sessions.has(ws)) arrive();
        }).catch(() => {});
        return;
      }
      // Whose it is: the page's owner, or (the account answered first) the
      // account the walker wore. Else the body stood two ticks at the
      // room's spawn before it was set down (seen 2026-11-19).
      // (From another host the page's owner is not known there: only the verified account can claim it.)
      const mine = pass && (pass.fetched ? !!member.accountId && pass.accountId === member.accountId
        : member.owner ? pass.owner === member.owner : !!member.accountId && pass.accountId === member.accountId);
      if (!mine || pass.room !== key || pass.until < Date.now()) return;
      passages.delete(receipt);
      for (const k of ['handle', 'accountId', 'colors', 'token']) if (pass[k] && !member[k]) member[k] = pass[k];
      if (pass.accountId) {
        member.signedIn = true;
        sendFlowers(member);
      }
      member.droneName ||= pass.droneName;
      member.lostFans=pass.lostFans || 0;
      member.owner ||= pass.owner; // the page's own word may still be on its way
      // (Looking on until now, with no account of the page's own: a screen a
      // phone signed in. The handle it brought seats it.)
      if (!member.ready || member.seat < 0) { clearTimeout(accountHold); member.ready = true; room.assign(member.handle); }
      const body = room.match.seats[member.seat]?.player;
      if (!body) return;
      arrived = true;
      passing = false;
      Object.assign(body, pass.position);
      if (room.match.stageScheme === 'tower-trampoline') room.match.liftOntoMat(body);
      // 🛗 Come by the car: its door is shut for what is left of the ride (world.mjs `shut`).
      if (pass.ride) {
        member.ride = pass.ride;
        body.shut = Math.max(0, shutTicks(pass.ride.seconds, HZ) - Math.round(((Date.now() - pass.at) * HZ) / 1000));
      }
      // The time on the way was lived: the commands given in it are owed a run.
      room.match.owe(member.seat, Math.round(((Date.now() - pass.at) * HZ) / 1000));
      // 🎒 What was in hand on the way over is in hand here (object-store.mjs carry; carryIn from another host).
      const moved = pass.heldObject && pass.from ? store.carryIn(pass.heldObject, key, { x: body.x, z: body.z }, `~${pass.from}`) && { from: null }
        : pass.held && store.carry(pass.held, key, { x: body.x, z: body.z });
      if (pass.heldObject && moved) pass.held = pass.heldObject.id;
      if (moved && room.match.stageScheme === 'tower-trampoline') room.match.goingHome.push(pass.held);
      if (moved) {
        if (moved.from) builders.broadcast(moved.from);
        builders.broadcast(key);
        const it = room.match.items.get(pass.held);
        if (it) Object.assign(it, { holder: member.seat, thrownBy: -1, lyingSince: 0 });
      }
      sendTower(ws, key, member); // whose floor this is, known with the passage
      send(ws, { type: 'arrival', yaw: pass.position.yaw, pitch: pass.position.pitch });
      sendSnapshot(ws, room);
      bringWatchers();
    };
    // 🪞 The same handle looking on from another screen, and following (the
    // page's `follow`): where the body goes, that drone is brought.
    const bringWatchers = () => {
      const body = room.match.seats[member.seat]?.player, person = member.handle?.toLowerCase();
      if (!body || !person) return;
      for (const r of [...connections])
        if (r !== member && r.following && r.ready && r.seat < 0 && r.room !== room && r.handle?.toLowerCase() === person)
          r.followBody?.(key, bodyPose(body));
    };
    // 👥 Leaving with a hand still on a kiosk: the room is told it was let go.
    const pressing = new Map();
    const sendPanels = () => send(ws, {
      type: 'panels', kept: kiosks.of(key),
      towerStation: BARE_STAGE && key !== STAGE ? 'off' : savedStation(),
      pianoVoice: pianoProgram(store.data.pianoVoice),
    });
    // A landed or hovering drone can operate the face in front of it. A docked
    // camera stands back by the panel's size (dockPose), particularly at Notepat.
    const droneAtPanel = panel => {
      const eye = member.look;
      if (waiting || !panel || !eye || Date.now() - eye.at > 4000 || member.respawnAt > Date.now()) return false;
      const dx = eye.x - panel.x, dy = eye.y - panel.y, dz = eye.z - panel.z;
      const yaw = panel.yaw * Math.PI / 180;
      const front = -(dx * Math.sin(yaw) + dz * Math.cos(yaw));
      if (front < -.08) return false;
      const side = Math.max(0, Math.abs(dx * Math.cos(yaw) - dz * Math.sin(yaw)) - panel.w / 2);
      const height = Math.max(0, Math.abs(dy) - panel.h / 2);
      return Math.hypot(front, side, height) <= 3.25 ||
        (side === 0 && height === 0 && front <= Math.max(panel.w, panel.h) * 1.2 + .85);
    };

    // Transient spectator overlay only. The verified controller supplies
    // the motion, the room supplies the actor. Never queue it on a slow link.
    let lastPuppet = -Infinity, puppetOn = false;
    function relayPuppet(pose) {
      puppetOn = pose !== null;
      const text = JSON.stringify({type:'facecam-pose', seat:member.seat, handle:member.handle, pose});
      for (const [viewer,seat] of room.clients)
        if (seat < 0 && viewer.puppets && viewer !== ws && viewer.bufferedAmount < 32768)
          sendText(viewer, text, 'facecam-pose');
    }
    const letGo = () => {
      if (puppetOn && member.seat >= 0) relayPuppet(null);
      leaveBowlScreens(ws);
      notepat.leave(ws);
      for (const [finger, {id, actor}] of pressing) {
        const word = JSON.stringify({ type: 'panel', id, seat: member.seat, actor, finger, name: 'lift', x: -1, y: -1 });
        kiosks.record(key, id, 'lift', -1, -1, actor, finger);
        for (const client of room.clients.keys()) if (client !== ws) sendText(client, word);
      }
      pressing.clear();
    };
    // 🧵 The body goes to another room and the socket stays. Nothing is
    // closed or opened and nobody is asked again who they are: the same
    // member leaves this room's match and takes a seat in the next, set down
    // where the line or the car left them, and the next room's words follow
    // the `travel` on the same wire, in order. → whether it was done (a page
    // that does not stay, or a room with no place left, takes a passage).
    const relocate = (destination, position, { ride = null, told = {}, visit = null } = {}) => {
      if (destination === COMPETITIVE) destination = STAGE;
      if (room.match.competitive || rooms.get(destination)?.match.competitive) return false;
      if (member.trial && !trialPlace(destination)) return false;
      if (!stays || destination === key || keptAt(destination)) return false; // (a room kept elsewhere: a passage, not a move)
      const next = openRoom(destination);
      if (!next || next.clients.size >= ROOM_CONNECTIONS) return false;
      const from = room, fromKey = key;
      const shop = destination === GIB_ROOM || fromKey === GIB_ROOM;
      const leavingSeat = from.match.seats[member.seat];
      if ((shop || told.window) && leavingSeat && !next.hasSpaceFor(member)) return false;
      // Only the bank and best combo travel with the shop visit.
      // The destination equips the buyer's saved accessories.
      const wallet = shop && leavingSeat && {
        bops:leavingSeat.bops || 0, best:leavingSeat.best || 0,
      };
      if (visit) position = openEntrance(position,next.match.seats);
      if (position.midlife) position.respawnAt = next.match.tick + 2;
      // 🎒 What is in hand goes over with the hand (object-store.mjs carry).
      const heldId = !shop && !told.window && !from.match.jungle && !next.match.jungle && !from.match.slab?.fieldKey && member.seat >= 0 ? from.match.held(member.seat)?.id : null;
      send(ws, { type: 'travel', room: destination, here: true, at: position, ...told });
      letGo();
      from.remove(ws, true);
      if (!from.clients.size && !from.production) {
        const kept = from.match.flight();
        if (kept) flights.set(fromKey, kept);
        rooms.delete(fromKey);
      }
      key = destination;
      member.look = null;
      room = next;
      member.gibVisit = visit;
      member.gibT = null;
      room.adopt(member);
      if (room.bowlBall) room.ballJoin = true;
      furnish();
      arrived = true;
      passing = false;
      leaving = null;
      member.walk = null;
      const body = room.match.seats[member.seat]?.player;
      if (body) {
        if (told.window) room.match.takeFieldKit(member.seat);
        Object.assign(body, position);
        room.bowlBall?.assign(room.match.seats[member.seat]);
        if (wallet) Object.assign(room.match.seats[member.seat], wallet);
        if (visit) visit.shopper = room.match.seats[member.seat];
        if (position.midlife) room.match.seats[member.seat].deathWatched = true;
        if (room.match.stageScheme === 'tower-trampoline') room.match.liftOntoMat(body);
        // 🛗 Come by the car: its door is shut for the ride (world.mjs `shut`).
        if (ride) { member.ride = ride; body.shut = shutTicks(ride.seconds, HZ); }
        // The commands given while the word was on its way are owed a run.
        room.match.owe(member.seat, HZ / 2);
        if (heldId && store.carry(heldId, destination, { x: body.x, z: body.z })) {
          if (room.match.stageScheme === 'tower-trampoline') room.match.goingHome.push(heldId);
          builders.broadcast(fromKey);
          builders.broadcast(destination);
          const it = room.match.items.get(heldId);
          if (it) Object.assign(it, { holder: member.seat, thrownBy: -1, lyingSince: 0 });
        }
      }
      send(ws, { type: 'role', seat: member.seat, role: member.seat < 0 ? 'spectator' : 'player' });
      if (devRoom(key) && devRecent.length) send(ws, { type: 'dev-log', entries: devRecent });
      sendChalk(ws, room);
      sendWristFaces(ws, room);
      sendPanels();
      sendPark(ws, key);
      sendTower(ws, key, member);
      send(ws, { type: 'arrival', yaw: position.yaw, pitch: position.pitch });
      sendSnapshot(ws, room);
      send(ws, builders.state(key, member, ws));
      if (member.seat >= 0) bringWatchers();
      return true;
    };
    // Only crossing the server's ring grants a print. A visitor arriving
    // by address shares the same shop, with no other shopper's photo.
    member.crossShop = () => {
      const p = room.match.seats[member.seat]?.player;
      if (!p || !stays) return;
      if (key !== GIB_ROOM && !p.alive && p.midlife?.phase === 'hall') {
        const { kind = 'water', tick } = p.midlife;
        const visit = { source:key, life:p.life, kind, tick, ...(p.times && { run:p.times }) }; // (✖️ a run in the tower waits for it: times.mjs)
        if (!relocate(GIB_ROOM, { ...shopEntry(p.midlife), y:CFG.eyeHeight, life:p.life, score:p.score },
            { visit, told:{ gib:{ kind, life:p.life } } })) {
          // No private copy of the shop while it is full. Respawn here.
          p.midlife.phase = 'return';
          p.respawnAt = room.match.tick+1;
          send(ws,{type:'gib-full',entering:true});
        }
      } else if (key === GIB_ROOM && throughShopExit(p)) {
        const { source = STAGE, kind = 'water' } = member.gibVisit || {};
        if (member.shopRetry > room.match.tick) return;
        if (!relocate(source, { ...shopExit(p,kind), life:p.life, score:p.score, ...(member.gibVisit?.run && { timesRun:member.gibVisit.run }) })) {
          if (!member.shopRetry) send(ws,{type:'gib-full',entering:false});
          member.shopRetry = room.match.tick + Math.ceil(HZ/2);
        } else delete member.shopRetry;
      } else delete member.shopRetry;
    };
    member.followBody = (destination, position) => relocate(destination, position);
    let returnSent=false;
    member.returnFromField = source => {
      if (room!==source || returnSent) return;
      // Leave the destination spawn intact. No gun, fallen body, stale aim
      // or upper walkway altitude should travel into the bowl.
      if (!relocate(STAGE, {}, {told:{at:null}})) {
        returnSent=true;
        send(ws,{type:'travel',room:STAGE});
      }
    };
    member.jungleBite = run => {
      const at = popOut();
      if (relocate(STAGE, bowlFocused(bowlMode()) === ICE_BOWL ? {} : {...at, y:at.y+CFG.eyeHeight, pitch:0, onGround:true, skyEntry:false},
          {told:{jungleBite:run.bitten, gold:run.gold}})) room.match.popFromJungle(member.seat);
    };
    // 🏙️ Instagibbed: come back on the tower's roof, at its south edge, looking out over the city.
    member.toRoof = () => {
      // (🪨 On the bare roof, the middle, as every arrival there is: 2026-12-05, @jeffrey: "when you port in from the top it should be back in center so you dont get lost".)
      const landing = { x: 0, y: CFG.eyeHeight, z: BARE_STAGE ? 0 : -(PARAPET.at - 1.4), yaw: 180, pitch: 0,
        vx: 0, vy: 0, vz: 0, onGround: true, alive: true };
      return relocate(ROOF, room.match.seats[member.seat]?.player.fell ? skyEntry(landing) : landing);
    };
    member.crossWindow = () => {
      const seat = room.match.seats[member.seat], p = seat?.player;
      if (!stays || !p?.alive || p.shut > 0 || Math.max(Math.abs(p.x), Math.abs(p.z)) <= SLAB + 0.4) return;
      const {block, local} = fromWorld(p);
      const height = cellOf(key).h;
      relocate(blockId(block), { ...local, y: height + p.y, yaw: p.yaw, pitch: p.pitch,
        vx: p.vx, vy: p.vy, vz: p.vz, onGround: false }, { told: {ack: seat.ack} });
    };
    member.crossStairs = () => {
      if (!stays || !member.owner || member.seat < 0 || (key !== GROUND && key !== BASEMENT)) return;
      const seat = room.match.seats[member.seat], p = seat?.player;
      const pass = stairPassage(key, p);
      if (pass) relocate(pass.room, { x: p.x, y: pass.y, z: p.z, yaw: p.yaw, pitch: p.pitch,
        vx: p.vx, vy: p.vy, vz: p.vz, onGround: p.onGround }, { told: { ack: seat.ack } });
    };
    // 🪪 This socket is now this verified account, whichever way it was
    // verified: by the page's own token (`account`), or by a phone's
    // (pairing.mjs). → whether the socket took a handle.
    // Paired, no token is kept (the phone's stays the phone's: the screen
    // wears the handle and builds on a guest's allowance), and the body
    // stands up here: going to where the handle last stood would open a new
    // socket, and the pairing is this socket's alone.
    let pendingHandle;
    const signIn = (account, token, paired = false, previousEye) => {
      if (member.accountId && (member.accountId !== account?.sub || member.handle !== handleOf(account))) {
        delete member.fleetBoard;
        send(ws, { type: 'aesel-board', board: null });
        // A replacement account without a handle cannot keep the prior identity.
        if (!handleOf(account)) { member.accountId = null; member.handle = null; }
      }
      member.signedIn = !!account?.sub; // A verified account, with or without a handle yet.
      const handle = handleOf(account);
      const micAccount = handle?.toLowerCase() === 'jeffrey' ? account.sub : null;
      if (!micAccount || micAccount !== member.accountId) delete member.tvPlayedAt;
      const revoked = member.micGrant && member.micAccount !== micAccount;
      member.micAccount = micAccount;
      if (revoked) delete member.micGrant;
      if (!handle) {
        if (account?.sub && token && canTrial()) pendingHandle = { sub:account.sub, token };
        room.broadcast();
        return false;
      }
      pendingHandle = null;
      if (ws.readyState !== WebSocket.OPEN || !room.sessions.has(ws)) return false;
      // 🗺️ A handle has one home, settled the first time it arrives, and
      // its avatar wakes where it rested if that was this room. A reload
      // that takes over a body already here leaves the body where it is.
      const person = handle.toLowerCase();
      const incumbent = room.counterpart(person, member, true);
      const takeover = !!incumbent;
      // A route switch can arrive before the old close. Hand over only
      // the verified account's own seat on that exact screen in this room.
      const replacing = previousEye && incumbent?.eye === previousEye && incumbent.room === room &&
        account.sub && incumbent.accountId === account.sub && !room.match.competitive;
      const mirror = incumbent && !replacing && url.searchParams.get('mirror') === '1' && !watching && !waiting;
      if (mirror) {
        // Keep the controlling screen last in the seat election. An explicit
        // take-body promotes the requesting connection in the same way.
        connections.delete(incumbent);
        connections.add(incumbent);
        member.following = true;
        member.selfFlown = true;
      }
      const profile = colorsFor(handle);
      member.colors = profile.colors || incumbent?.colors ||
        (member.handle === handle && member.colors) || previousColors(handle) || null;
      // A newly signed-in player with an existing loan can earn credit on
      // their first hit, without inheriting the previous screen's attempt.
      const previousSeat = room.match.seats[member.seat];
      if (previousSeat && member.accountId !== account.sub) delete previousSeat.flowerFought;
      member.handle = handle;
      member.trial = false;
      member.accountId = account.sub;
      sendFlowers(member);
      agentLane.syncBoard(member);
      if (engineering) void engineering.joined(member);
      send(ws, { type: 'pad-colour', colour: scores.padOf(handle) }); // 🎨 the colour this handle's pad is drawn in (scores.mjs setPad)
      if (member.ff1) setTimeout(shadowFF1, 0);
      // 🏢 Its floor of the tower is its home, held for good from now on.
      // (Homes on the park's lots stay where they stand; none are added.)
      void tower.change((t) => t.arrive(handle, account.sub)).then(() => {
        sendHome(ws, handle);
        sendTower(ws, key, member);
        if (room.match.competitive || paired || takeover || arrived || waiting || resumed) return;
        // 🌍 One persistent world: say where this handle last stood, so a
        // visit that has not gone anywhere yet picks up there. A first
        // visit starts on the plaza, at the foot of the tower.
        const last = geography.geography.whereabouts(handle)?.room;
        const open = last && (last === BASEMENT || last === 'lobby' || tower.tower.forRoom(last) || (last === ROOF && !!tower.tower.top) ||
          onLap(parseBlock(last)));
        const place = oneRoom ? HOME_ROOM : open ? last : 'lobby';
        passing = place !== key && !arrived;
        send(ws, { type: 'whereabouts', room: place });
      }).catch(() => {});
      if (!waiting && !watching) member.ready = true;
      // The $ history is the handle's, ready before the menu opens.
      member.wantsHistory = false;
      void sendHandleHistory(ws, handle);
      // Kept in memory only, to read this player's braincells.
      member.token = paired ? null : token;
      void refreshBraincells(ws, member);
      void deaths?.read(handle).then((total) => { if (total !== null) { scores.deathsKnown(handle, total); send(ws, { type: 'deaths', deaths: total }); } });
      // (🪞 A newer screen comes to where the handle's body stands. Not out of a
      // room asked for by name or a game's arena, though: nobody arrives there
      // except by asking, so the body comes to it instead — assign() below
      // seats this newest screen, and the older one looks on.)
      if (incumbent && room !== incumbent.room && (mirror || (!passageAsked && worldPlace(key) && room.counterpart(person) === member))) {
        const body = incumbent.room.match.seats[incumbent.seat]?.player;
        if (body) relocate(incumbent.room.key, bodyPose(body));
      }
      // 🧍 A screen that comes as a drone, with no body of its handle anywhere, has one stood here idle: the body is always in the world while its person is.
      const parked = room.parked.has(person);
      if (!takeover && !parked) resumeBody();
      if (member.drone && !room.counterpart(person, member, true) && ![...rooms.values()].some((r) => r.parked.has(person))) room.stand(member);
      room.assign(member.handle);
      const rest = geography.geography.whereabouts(handle),
        body = room.match.seats[member.seat]?.player;
      if (!room.match.competitive && !resumed && !arrived && !takeover && !parked && body && !body.skyEntry && rest?.room === key) {
        const edge = BLOCK / 2 - 0.4; // inside the walls
        body.x = Math.max(-edge, Math.min(edge, rest.x));
        body.z = Math.max(-edge, Math.min(edge, rest.z));
        body.yaw = rest.yaw;
        if (key === BASEMENT && body.x >= STAIR.left && body.x <= STAIR.right && body.z >= STAIR.landing && body.z <= STAIR.end)
          body.y += stairHeight(body.z);
      }
      room.bowlBall?.assign(room.match.seats[member.seat]);
      arrive();
      void profile.promise.then((colors) => {
        if (colors) for (const current of rooms.values()) current.setHandleColors(handle, colors);
      });
      return true;
    };
    let accountAttempted = false;
    const identifyAccount = async (token, previousEye) => {
      if (
        accountAttempted ||
        typeof token !== 'string' ||
        !token ||
        token.length > 7500
      )
        return;
      accountAttempted = true;
      try {
        // (Three askings, a little further apart each time: one that fails or does not answer is not the last word.)
        let account = null, failed = null;
        for (let n = 0; n < VERIFY_TRIES && room.sessions.has(ws); n++) {
          try { account = await verifyOnce(token); failed = null; break; }
          catch (e) { failed = e; if (n < VERIFY_TRIES - 1) await new Promise((go) => setTimeout(go, 600 * (n + 1))); }
        }
        if (failed) throw failed;
        // On a cold start give the first palette a short head start. A slow
        // profile service must never keep a verified player out of the room.
        const handle = handleOf(account);
        if (handle && !member.ready && !watching && !waiting && !previousColors(handle)) {
          const profile = colorsFor(handle);
          let timer;
          await Promise.race([profile.promise, new Promise(resolve => {
            timer = setTimeout(resolve, 500);
          })]).finally(() => clearTimeout(timer));
        }
        if (room.sessions.has(ws)) signIn(account, token, false, previousEye);
      } catch {
        /* Unverified sessions remain guests: and the page is told the check did not go through, so it can say so and ask again. */
        send(ws, { type: 'auth', state: 'failed' });
      } finally {
        accountSettled = true;
        if (room.sessions.has(ws) && !member.ready && !waiting && !watching) {
          member.ready = true;
          room.assign(member.handle);
        }
      }
    };
    send(ws, {
      type: 'welcome', lifecycle, epoch: Date.now(),
      ...(!satellite && { routeProbe: 1 }),
      ...(room.handoff && {resuming:true, resumeUntil:room.handoff.until}),
      ...(cameraChallenge && { cameraChallenge }),
      ...(reader && { studioChallenge:reader.challenge }),
      eye: (member.eye ||= randomUUID().slice(0, 8)), // 🚁 its drone's name among the rest, to leave its own undrawn
      seat: member.seat,
      role: member.seat < 0 ? 'spectator' : 'player',
      protocol: PROTOCOL,
      guests,
      ...(canTrial() && {guestPlay:true}),
      diagnostics: diagnostics.enabled,
      ...(debugClock && { simulationRate }),
      room: roomId,
      ...(key === STAGE && store.data.episodeScreen && {episodeScreen:store.data.episodeScreen}),
      ...(isBowl(key) ? {stageScheme:room.match.stageScheme} : {}),
      joinURL: publicURL ? (() => {
        const join = new URL(publicURL);
        join.search = new URLSearchParams({ room: roomId });
        join.hash = '';
        return join.href;
      })() : null,
    });
    member.welcomed = true;
    if (devRoom(key) && devRecent.length)
      send(ws, { type: 'dev-log', entries: devRecent });
    sendChalk(ws, room);
    sendWristFaces(ws, room);
    sendPanels();
    sendPark(ws, key);
    sendTower(ws, key, member);
    sendSnapshot(ws, room);
    if (room.match.ribbons) send(ws, room.match.ribbons.pack(true)); // 🪢 as they lie
    send(ws, builders.state(key, member, ws));
    room.broadcast();
    if (nativeAccount) void identifyAccount(authorization.slice(7)).finally(gate);
    else if (!webAccount) gate();
    let owner = null,
      identifying = false;
    let windowAt = performance.now(),
      messages = 0,
      alive = true;
    let pingAt = 0, link = null;
    const probe = () => {
      pingAt = performance.now();
      ws.ping(String(pingAt));
    };
    let proven = true;
    member.prove = () => {
      if (!proven) return;
      proven = false;
      ws.ping('prove');
      setTimeout(() => { if (!proven && debugClock !== 'film') ws.terminate(); }, 1500).unref?.(); // (a film's page under frame control answers no ping between frames)
    };
    ws.on('pong', payload => {
      const echo = payload.toString(), paintAt = paintInFlight.get(ws);
      alive = true;
      if (echo.startsWith('paint:')) {
        if (paintAt !== undefined && echo === `paint:${paintAt}`) paintInFlight.delete(ws);
        return;
      }
      proven = true;
      if (!pingAt || echo !== String(pingAt)) return;
      // A peer may coalesce pongs. A later heartbeat also confirms delivery.
      if (paintAt !== undefined && pingAt >= paintAt) paintInFlight.delete(ws);
      const sample = Math.max(0, performance.now() - pingAt);
      pingAt = 0;
      if (!link) link = { rtt: sample, jitter: 0 };
      else {
        link.jitter += (Math.abs(sample - link.rtt) - link.jitter) * 0.25;
        link.rtt += (sample - link.rtt) * 0.25;
      }
      if (room.match.seats[member.seat]) room.match.seats[member.seat].link = link;
    });
    probe();
    const heartbeat = setInterval(() => {
      if (!alive && debugClock !== 'film') return ws.terminate(); // (a film's page under frame control answers no ping between frames)
      alive = false;
      probe();
      backups.probe(ws);
    }, 10000);
    let backupAt = -Infinity, feedback = false;
    let movementInput, movementAttempt = 0, movementAt = -Infinity, fastWindow = 0, fastCount = 0;
    ws.on('error', () => ws.terminate());
    let wordType = ''; // ⏳ (the type of the word being taken, for `held` above)
    function receive(raw, fast = false) {
      const now = performance.now();
      if (now - windowAt >= 1000) {
        windowAt = now;
        messages = 0;
      }
      // (A link that held its messages back delivers seconds of them at once: that is not a flood.)
      if (fast === 'race') {
        // Each regional socket already has a separate rate limit. Do not
        // consume the UDP or ordered budgets with duplicate commands.
        if (key !== STAGE) return;
      } else if (fast) {
        if (now - fastWindow >= 1000) { fastWindow = now; fastCount = 0; }
        if (++fastCount > 120) return;
      } else if (++messages > 600) {
        ws.close(1008, 'Input rate exceeded');
        return;
      }
      let data;
      try {
        data = JSON.parse(raw.toString());
        wordType = typeof data?.type === 'string' ? data.type.slice(0, 24) : '';
      } catch {
        if (!fast) ws.close(1008, 'Invalid JSON');
        return;
      }
      if (fast === 'race' && data?.type !== 'input') return;
      if (key === STAGE && (requested === COMPETITIVE || requested === FOCUSED_BOWL || requested === HOLIDAY_BOWL || requested === ICE_BOWL || requested === TIMES_BOWL) && data?.in === requested) data.in = STAGE;
      if (room.match.competitive && !courtMessages.has(data?.type)) return;
      if (room.match.focusedBowl && (bowlActions.has(data?.type) ||
          (data?.type === 'guest-view' && ['nopaint','jukebox'].includes(data.mode)))) return;
      if (!fast && data?.type === 'handle-check') {
        // The Prompt just closed. Re-read only this connection's verified
        // account, even if the five-minute cache still has an empty handle.
        const pending = pendingHandle;
        if (pending && member.trial && !pending.checking && !(pending.next > Date.now())) {
          pending.checking = true;
          pending.next = Date.now()+3000;
          void verifyOnce(pending.token,true).then(account=>{
            if (pendingHandle === pending && member.trial && room.sessions.has(ws) &&
                account?.sub === pending.sub && handleOf(account))
              signIn(account,pending.token);
          }).catch(()=>{}).finally(()=>{pending.checking=false;});
        }
        return;
      }
      if (!fast && data?.type === 'guest-play') {
        if (canTrial() && !member.handle && !member.trial && !member.drone) {
          // The TV has put its sign-in card away. An old scan must not
          // sign in the next person using this controller.
          pairing.drop(ws);
          member.trial = true;
          room.assign();
          if (member.seat >= 0) sendSnapshot(ws, room);
        }
        return;
      }
      if (!fast && data?.type === 'guest-watch') {
        // Release the trial entirely, including a place in a full room.
        // Never park a guest body or touch a verified account.
        if (member.trial && !member.handle && !member.signedIn) {
          member.trial = false;
          member.seatExpired = member.drone = false;
          room.assign();
          gate();
          sendSnapshot(ws, room);
        }
        return;
      }
      if (member.trial && !trialMessages.has(data?.type)) {
        if (screenHandle.has(data?.type)) member.needHandle(screenHandle.get(data.type));
        else if (needsHandle.has(data?.type)) member.needHandle(
          data.type.endsWith('-open') ? 'games' :
          ['buy-pop','buy-sunglasses','buy-tee','wear-tee'].includes(data.type) ? 'bops' : data.type==='say' ? 'chat' : 'items');
        return;
      }
      // 🛸 A tab's word to an agent flying it, or asking to (agent-lane.mjs).
      if (!fast && typeof data?.type === 'string' && data.type.startsWith('agent-') && agentLane.hearTab(ws, data)) return;
      if (fast) {
        if (data?.type !== 'input' || data.in !== key || data.epoch !== ws.movementEpoch ||
            !member.ready || member.seat < 0 || room.clients.get(ws) !== member.seat) return;
        if (Number.isSafeInteger(data.seen) && data.seen >= 0 && data.seen <= room.match.tick) {
          if (fast === 'backup') {
            ws.backupSeen = Math.max(ws.backupSeen ?? 0, data.seen);
            ws.backupUntil = now + 250;
          } else if (fast === 'udp') ws.movementSeen = Math.max(ws.movementSeen ?? 0, data.seen);
        }
      } else if (data?.type === 'race-bind') {
        if (race && key === STAGE && ws.movementEpoch && member.ready && member.seat >= 0 &&
            room.clients.get(ws) === member.seat && race.bind(ws, data, raw => receive(raw, 'race')))
          movementInput ??= new MovementInput();
        return;
      } else if (data?.type === 'movement-backup') {
        if (!movementRTC || !ws.movementEpoch || data.epoch !== ws.movementEpoch || now - backupAt < 2500 ||
            !member.ready || member.seat < 0 || room.clients.get(ws) !== member.seat) return;
        backupAt = now;
        movementInput ??= new MovementInput();
        const ticket = backups.issue(ws, raw => receive(raw, 'backup'));
        if (ticket) send(ws, { type: 'movement-ticket', epoch: ws.movementEpoch, ticket });
        return;
      } else if (data?.type === 'movement-open') {
        // Older pages send one untagged request. Only a newer attempt on
        // this socket can replace a peer. Bound allocation independently
        // of the browser's retry policy.
        const attempt = data.attempt ?? 1;
        if (!movementRTC || !Number.isSafeInteger(attempt) || attempt <= movementAttempt) return;
        const refused = reason => send(ws, { type: 'movement-unavailable', attempt, reason });
        if (now - movementAt < 2500) return refused('cooldown');
        if (!member.ready) return refused('not-ready');
        if (member.seat < 0 && !member.handle) return refused('ineligible');
        if (member.seat < 0 && !lanes.has(ws) && lanes.size >= LANE_DRONES) return refused('capacity');
        movementAttempt = attempt;
        movementAt = now;
        ws.movementPeer?.close();
        ws.movementPeer = null;
        ws.movementSeen = undefined;
        ws.binaryBodies = data.bodyPacket === BODY_PACKET_VERSION;
        feedback = data.feedback === 1;
        // The sequence window belongs to the seat and survives peer loss.
        movementInput ??= new MovementInput();
        lanes.add(ws);
        let ended = false;
        const closed = () => ended || movementAttempt !== attempt || ws.readyState !== WebSocket.OPEN;
        const onEnd = reason => {
          if (closed()) return;
          ended = true;
          lanes.delete(ws);
          ws.movementPeer = null;
          refused(reason);
        };
        void movementPeer({
          offer: sdp => { if (!closed()) send(ws, { type: 'movement-offer', attempt: data.attempt, sdp }); },
          input: packet => { if (!closed()) receive(packet, 'udp'); },
          closed, onEnd,
        }).then(peer => {
          if (closed()) peer?.close();
          else if (peer) ws.movementPeer = peer;
          else onEnd('server');
        }).catch(() => onEnd('server'));
        return;
      } else if (data?.type === 'movement-answer') {
        if ((data.attempt ?? 1) === movementAttempt) ws.movementPeer?.answer(data.sdp);
        return;
      }
      // 🧵 Said in a room this socket has since left (the word crossed the move on the wire): not this room's to hear.
      if (typeof data?.in === 'string' && data.in !== key) return;
      if (data?.type === 'no-paint-press') {
        if (key===STAGE && data.in===key && BARE_STAGE && !waiting && !watching &&
            data.bowlTurn===room.match.bowlTurn &&
            (ws.movementEpoch===undefined || data.epoch===ws.movementEpoch))
          paintWall.press(room,ws,data,guests);
        return;
      }
      if (data?.type==='window-step') {
        const w=windowById(data.id), back=key!==STAGE, seat=member.seat;
        if (waiting || watching || data.in!==key || !member.ready || seat<0 || room.clients.get(ws)!==seat ||
            data.epoch!==(ws.movementEpoch??0) || !back && data.bowlTurn!==room.match.bowlTurn ||
            !canStep(room,seat,w)) {
          send(ws,{type:'window-blocked',id:data.id});
          return;
        }
        const destination=back ? STAGE : w.to;
        if (keptAt(destination) || !stays) {
          send(ws,{type:'travel',room:destination,window:w.id});
          return;
        }
        const s=room.match.seats[seat];
        const target=rooms.get(destination);
        // A team that has gone on round the loop is joined where it is. The yard is shut.
        // And on the empty ice there is no stone to come out of: the way back is to the maypole.
        if (!back && target?.match.survival?.field.yard===false || back && bowlFocused(bowlMode())===ICE_BOWL) {
          if (!relocate(destination,{},{told:{at:null,ack:s.ack}}))
            send(ws,{type:'window-blocked',id:w.id,full:true});
          return;
        }
        const {yaw,pitch}=windowAim(s);
        const at=portalArrival(w,{...s.player,yaw,pitch},back,target?.match.seats,target?.bowlBall?.active);
        if (!relocate(destination,at,{told:{window:w.id,ack:s.ack}}))
          send(ws,{type:'window-blocked',id:w.id,full:true});
        return;
      }
      // 📍 Coordinates typed at the prompt move the body in its own room (match.mjs teleport). Once a second at most.
      if (data?.type === 'teleport') {
        if (data.in !== key || room.handoff || waiting || watching || !member.ready || member.seat < 0 || room.clients.get(ws) !== member.seat) return;
        const soon = Date.now() - member.teleportAt < 1000;
        if (!soon) member.teleportAt = Date.now();
        send(ws, { type: 'teleported', ok: !soon && room.match.teleport(member.seat, data.point) });
        return;
      }
      if (data?.type==='jungle-return') {
        if (!room.handoff && member.ready && member.seat>=0 && room.clients.get(ws)===member.seat)
          room.match.popFromJungle(member.seat);
        return;
      }
      if (bowlCommands.has(data?.type) || data?.type === 'wings-take' || data?.type === 'torch-take') {
        if (room.fairPlay?.official && !member.trial && (data.in !== key || data.epoch !== ws.movementEpoch ||
            data.bowlTurn !== room.match.bowlTurn)) return;
        if (!room.handoff && member.ready && member.seat >= 0 && room.clients.get(ws) === member.seat &&
            room.match.stageScheme === 'practice' && (data.epoch === undefined || data.epoch === ws.movementEpoch)) {
          if (data.type === 'wings-take') room.match.takeWings(member.seat);
          else if (data.type === 'torch-take') room.match.takeTorch(member.seat);
          else room.match.pressStone(bowlCommands.get(data.type), member.seat, data.bowlTurn);
        }
        return;
      }
      if (data?.type === 'bowl-wash-ready') {
        const cursors = paintCursors.get(ws), cursor = cursors?.get(room.match.bowlPaint);
        if (cursor) {
          // A v1 tab can display projected tiles, but its local rasterizer
          // would replay strokes and weather at the wrong addresses.
          cursor.washReady = !ws.flatPaint;
          cursor.strokes = !ws.flatPaint && data.strokes === true;
          cursor.platform = data.platform !== false;
          // No base means no incremental strokes either. Re-enabling starts
          // from a fresh map instead of assuming skipped edits were seen.
          if (!cursor.platform) cursors.delete(room.match.platformPaint);
          if (cursor.snapshot && data.snapshot === cursor.snapshot && cursor.epoch === paintStore.map.epoch) {
            cursor.loadingUntil = performance.now() + 60000;
            confirmPages(cursor, data.pages);
          }
        }
        return;
      }
      if (data?.type === 'bowl-resume') {
        const map = room.match.bowlPaint, cursor = paintCursors.get(ws)?.get(map);
        if (cursor?.snapshot && data.snapshot === cursor.snapshot && cursor.epoch === map.epoch) {
          // A failed page should not cost another trip for the successful ones.
          confirmPages(cursor, data.pages);
          cursor.snapshot = null;
          resumePaint(cursor);
        }
        return;
      }
      if (data?.type === 'bowl-restored') {
        const map = room.match.bowlPaint, cursor = paintCursors.get(ws)?.get(map);
        if (cursor?.snapshot && cursor.snapshot === data.snapshot && cursor.epoch === map.epoch &&
            Number.isSafeInteger(data.revision) && data.revision > 0 && data.revision <= map.revision) {
          cursor.restored = data.revision;
          cursor.snapshot = null;
          cursor.loadingUntil = 0;
          if (map.wash?.revision > data.revision) cursor.lastWash = null;
        }
        return;
      }
      if (data?.type==='rc-control') {
        if (!fast && key===STAGE && data.in===key && data.epoch===(ws.movementEpoch??0) &&
            member.ready && member.seat>=0 && room.clients.get(ws)===member.seat && !watching && !waiting &&
            room.match.remoteControl(member.seat,data.action,data.id,data.bowlTurn))
          member.lastControlAt=Date.now();
        return;
      }
      if (data?.type === 'input' && (data.epoch !== undefined || room.match.competitive) && data.epoch !== ws.movementEpoch) return;
      if (data?.type === 'input' && room.match.competitive &&
          (data.in !== key || !member.ready || room.clients.get(ws) !== member.seat)) return;
      if (data?.type === 'facecam-pose') {
        if (data.in !== key || !member.ready || !member.signedIn || !member.accountId ||
            !member.handle || member.seat < 0 || room.clients.get(ws) !== member.seat) return;
        if (data.pose === null) {
          if (puppetOn) relayPuppet(null);
        } else if (now-lastPuppet >= 50 && validPose(data.pose)) {
          lastPuppet = now;
          relayPuppet(data.pose);
        }
        return;
      }
      if (data?.type === 'ac-view') {
        if (data.in === key && member.ready && room.sessions.get(ws) === member)
          room.setACView(member, data.view);
        return;
      }
      // 🎮 A pad touched, as it names itself: kept with the visit (walks.mjs).
      if (data?.type === 'reticle') {
        if (member.seat < 0 || room.clients.get(ws) !== member.seat || !member.ready ||
            now - reticleAt < 100 || !validReticle(data.stamp)) return;
        reticleAt = now;
        member.reticle = data.stamp;
        for (const [viewer, seat] of room.clients) if (seat < 0)
          send(viewer, { type: 'reticle', seat: member.seat, stamp: data.stamp });
        return;
      }
      if (data?.type === 'pad') {
        const id = String(data.id || '').replace(/[^\x20-\x7e]/g, '').slice(0, 120);
        const count = (n) => (Number.isInteger(n) && n >= 0 && n < 256 ? n : 0);
        if (id && !waiting && !watching)
          walks.pad(key, member, { id, layout: String(data.layout || '').replace(/[^a-z0-9]/g, '').slice(0, 12), buttons: count(data.buttons), axes: count(data.axes), mapping: data.mapping === 'standard' ? 'standard' : '' });
        return;
      }
      if (data?.type === 'debug-rate') {
        // (A film's clock, debugClock 'film' (rax/film/shoot.mjs), takes any rate down to a twentieth, so a take can ramp into slow motion and out.)
        const allowed = DEBUG_RATES.includes(data.rate) || (debugClock === 'film' && Number.isFinite(data.rate) && data.rate >= 0 && data.rate <= 1);
        if (debugClock && allowed && data.rate !== simulationRate) {
          simulationRate = data.rate;
          for (const client of wss.clients) send(client, { type: 'debug-rate', rate: simulationRate });
        }
        return;
      }
      if (data?.type === 'entry-milestone') {
        if (audienceAllowed && !waiting && !watching && data.version === 1 && member.ready)
          entries.observe(ws, data);
        return;
      }
      if (data?.type === 'audience') {
        if (audienceAllowed && !waiting && !watching && data.version === 1 && typeof data.interacted === 'boolean')
          walks.observe(key, member, data.interacted,
            typeof data.referrerHost === 'string' && data.referrerHost.length <= 253 &&
            visitReferrer(data.referrerHost) === data.referrerHost ? data.referrerHost : null);
        return;
      }
      if (data?.type === 'frame-pace') {
        if (now - paceAt < 4000) return;
        const row = framePaceRow(data, { session: stallSession });
        if (row) {
          paceAt = now;
          // A sample with an audio fault is also kept in the private journal.
          if (row.audio?.fault) {
            row.revision = stallRevision;
            diagnostics.emit('audio.sample', { session: ws.diagnosticSession, audio: row.audio });
          }
          framePace.push(row);
          if (framePace.length > 500) framePace.shift();
        }
        return;
      }
      // 📡 Five seconds of this page's lanes (wire.mjs), with the server's own side of the same socket.
      if (data?.type === 'wire-pace') {
        if (now - wireAt < 4000) return;
        wireAt = now;
        const sent = ws.movementPeer?.take?.();
        const held = ws.snapshotsHeld || 0;
        ws.snapshotsHeld = 0;
        // 📶 (`srvRtt`: this server's own ping to the page. The browser answers it off the page's drawing thread, so the page's `rtt` less this is the time its own frames add.)
        const row = wireRow({ ...data, srvSent: sent?.sent ?? 0, srvDropped: sent?.dropped ?? 0, srvQueued: ws.bufferedAmount, srvHeld: held, ...(link && { srvRtt: link.rtt }) },
          { session: stallSession, revision: stallRevision,
            raceHosts: key === STAGE && member.seat >= 0 ? routes : [],
            kind: member.ff1 ? 'ff1' : member.drone ? 'drone' : member.trial ? 'trial' : member.seat >= 0 ? 'seat' : 'watch' });
        if (row) {
          wirePace.push(row);
          wireKept.add(row);
          if (wirePace.length > WIRE_ROWS) wirePace.splice(0, wirePace.length - WIRE_ROWS);
        }
        return;
      }
      if (data?.type === 'stall') {
        if (now - stallAt < 200) return;
        stallAt = now;
        const row = stallRow(data, { session: stallSession, revision: stallRevision });
        if (row) {
          stallLog.push(row);
          if (stallLog.length > 500) stallLog.splice(0, stallLog.length - 500);
        }
        return;
      }
      if (data?.type === 'diagnostic') {
        if (!diagnostics.enabled || now - diagnosticAt < 5000) return;
        diagnosticAt = now;
        const fields = {};
        for (const k of ['durationMs', 'frames', 'frameGapMaxMs', 'frameWorkMaxMs', 'renderMaxMs',
          'snapshotGapMaxMs', 'longTasks', 'longTaskMaxMs', 'frameErrors', 'messageMaxMs',
          'reconcileMaxMs', 'pendingCommandsMax', 'snapshotsCoalesced',
          'rttMs', 'jitterMs', 'queuedBytes', 'objects', 'triangles', 'backend', 'gyroState', 'gyroSamples', 'gyroValid', 'gyroTurns']) fields[k] = data[k];
        diagnostics.emit('client.sample', { ...fields, session: ws.diagnosticSession,
          buildIds: Array.isArray(data.buildIds) ? data.buildIds.slice(0, 12).filter((id) =>
            ws.diagnosticJobs.has(id) && Date.now() - ws.diagnosticJobs.get(id) <= 300000) : [] });
        return;
      }
      if (data?.type === 'tv-control') {
        station.control(member, data.enabled);
        return;
      }
      if (data?.type === 'tv-show') {
        station.show(member, data);
        return;
      }
      if (data?.type === 'studio-proof' || data?.type === 'studio-comment') {
        if (!reader || !watching || key !== STAGE || member.seat >= 0) return;
        if (data.type === 'studio-proof') reader.prove(data.proof);
        else void reader.comment(data).catch(() => {});
        return;
      }
      // Guest join screens and the camera's scan invitation need only
      // aggregate counts. They do not subscribe to comments or controls.
      if (data?.type === 'stream-counts') {
        member.streamCounts = data.on === true && key === STAGE && member.seat < 0;
        if (member.streamCounts) send(ws, { type:'stream-audience', studio:station.audience() });
        return;
      }
      // 📺 A signed-out TV's title and attract mode (stream-wall.mjs). Never
      // a camera, a film or a seat: those keep speakInRoom's rule.
      if (data?.type === 'stream-wall') {
        member.streamWall = data.on === true && !watching && key === STAGE && member.seat < 0 && !member.handle;
        if (member.streamWall) send(ws, { type: 'stream-audience', studio: station.audience() });
        return;
      }
      // Only the current signed camera can relay a public TikTok comment.
      // An external label alone can never identify a speaker.
      if (data?.type === 'tv-chat') {
        if (!cameraVerified || room.tvEye?.ws !== ws || Date.now() - room.tvEye.at > 1200 ||
            typeof data.text !== 'string' || typeof data.user !== 'string' || now - saidAt < 700) return;
        const user = viewerName(data.user);
        const text = data.text.replace(/[\p{C}\s]+/gu,' ').trim().slice(0,140);
        const host = room.tvEye.platforms.includes('tiktok') && hostComment(data);
        if (!user || !text || !(host ? freshComment('#host', data.commentId, now) : freshComment(user, text, now))) return;
        saidAt = now;
        if (host) {
          const speaker = [...room.sessions.values()].find(r => r.seat >= 0 && keepsSeat(r));
          if (speaker) {
            // Only the keeper receives the private queue receipt.
            sayInRoom(room, speaker, text, 'tiktok-host');
            agentLane.mission(speaker, text, { source: 'tiktok', room: key, commentId: data.commentId });
            return;
          }
        }
        const message = { type: 'said', seat: -1, source: 'tiktok', name: 'TikTok @' + user, text };
        void speakInRoom(room, message, () => room.tvEye?.ws === ws && room.sessions.has(ws));
        return;
      }
      // A TV lens is never a seat or a drone.
      if (data?.type === 'tv-eye') {
        if (!watching || key !== STAGE || member.seat >= 0) return;
        if (cameraChallenge) {
          const challenge = Buffer.from('rax:tiktok:' + cameraChallenge);
          cameraChallenge = null;
          if (typeof data.proof !== 'string' || data.proof.length !== 88) return;
          const signature = Buffer.from(data.proof, 'base64');
          cameraVerified = cameraKeys.some(k => verifySignature(null, challenge, k, signature));
        }
        if (!cameraVerified || !Array.isArray(data.pose) || data.pose.length !== 5 ||
            !data.pose.every(n => Number.isFinite(n) && Math.abs(n) <= 50000)) return;
        const platforms = studioPlatforms.filter(name =>
          Array.isArray(data.platforms) ? data.platforms.includes(name) : name === 'tiktok');
        room.tvEye = { ws, at: Date.now(), pose: data.pose, platforms };
        return;
      }
      // Only the person holding a body can name a public screen. The viewer
      // fits it to their own viewport. Never relay a camera pose or input.
      if (data?.type === 'screen-focus') {
        if (data.in !== key || !member.ready || member.seat < 0 || room.clients.get(ws) !== member.seat) return;
        if (data.id === null) { delete member.screenFocus; arcade.release(ws); drift.release(ws); return; }
        const body = room.match.seats[member.seat]?.player;
        if (!body?.alive || now - (member.focusAt ?? -Infinity) < 65 ||
            ![data.zoom,data.peekX,data.peekY].every(Number.isFinite)) return;
        const id = data.id;
        if (typeof id !== 'string' || id.length > 100 || !(
          (key === STAGE && (BARE_STAGE ? id === 'panel:oskie-panel' || id === 'panel:pool-panel' ||
            id === 'panel:no-paint' || cabinetAt(id) : id === 'panel:tower-dial')) ||
          (key === 'lobby' && kioskPlan(key).some(k => 'panel:'+k.id === id)) ||
          (id.startsWith('screen:') && store.screens(key).some(s => 'screen:'+s.id === id))
        )) return;
        if (member.screenFocus?.id!==id) { arcade.release(ws); drift.release(ws); }
        member.focusAt = now;
        member.focusLife = body.life;
        member.screenFocus = { id, zoom:clamp(data.zoom,1,2*MAX_FOCUS_ZOOM),
          peekX:clamp(data.peekX,-1,1), peekY:clamp(data.peekY,-1,1) };
        return;
      }
      // Share a camera selection only. A guest never drives a physical eye.
      if (data?.type === 'guest-view') {
        if (key !== STAGE || !member.ready || member.seat >= 0 || member.handle ||
            !['orbit', 'chase', 'overview', 'nopaint'].includes(data.mode) ||
            (data.mode === 'nopaint' && (data.subject !== -1 || !BARE_STAGE)) ||
            !Number.isInteger(data.subject) || data.subject < -1 || data.subject >= MAX_PLAYERS ||
            now - (member.guestViewAt ?? -Infinity) < 100) return;
        const zoom = sharedZoom(data.zoom);
        if (member.guestView?.mode === data.mode && member.guestView.subject === data.subject &&
            (member.guestView.zoom ?? 1) === zoom) return;
        member.guestViewAt = now;
        member.guestView = { mode: data.mode, subject: data.subject, ...(zoom !== 1 && { zoom }) };
        room.broadcast();
        return;
      }
      // 🪞 A drone that follows its own body (or has been taken back by hand).
      if (data?.type === 'follow') {
        member.following = data.on === true;
        member.selfFlown = data.auto === true; // (flying itself: following, on its tour, or idle)
        if (!member.following || !member.ready || member.seat >= 0 || !member.handle) return;
        const other = room.counterpart(member.handle, member, true);
        const body = other && other.room !== room && other.room.match.seats[other.seat]?.player;
        if (body) relocate(other.room.key, bodyPose(body));
        return;
      }
      // 🚁 A body's own screen steps back to look on: the body goes to the handle's next screen, and if there is none it stays where it stands, idle (room.mjs `park`). The screen stays a drone until it asks for the body.
      if (data?.type === 'drone-training') {
        const reply=(message,body=false)=>send(ws,{type:'training-reply',message,body});
        if (!member.signedIn) return reply(TRAINING_SIGN_IN);
        if (key!==STAGE || !member.ready || waiting || !member.eye || member.respawnAt>Date.now()) return;
        const seat=room.trainerSeat(member);
        if (seat==null) return reply('Bring your player to the bowl');
        if (!room.match.hasWrist(seat) && data.action !== 'finish') return;
        const match=room.match;
        if (match.training && (match.training.seat!==seat || (match.training.eye && match.training.eye!==member.eye)))
          return reply('Another drone owns this scheme');
        if (data.action==='finish') {
          if (match.training?.seat===seat) match.endTraining('finished');
          if (match.seats[seat]) delete match.seats[seat].trainingResult;
          return reply('Training finished');
        }
        if (data.action!=='start') return;
        match.syncBowl();
        if (room.handoff || (data.bowlTurn !== undefined && data.bowlTurn !== match.bowlTurn)) return reply('Training unavailable');
        const started=match.startTraining(seat,{goal:data.goal,weapon:data.weapon},member.droneName,null,member.seat<0 && member.look && {...member.look,lostFans:member.lostFans},member.eye);
        if (!started) return reply('Training unavailable');
        return reply('Training started',room.parked.get(room.person(member))?.seat===seat);
      }
      if (data?.type === 'take-drone') {
        if (!member.ready || !room.match.hasWrist(member.seat)) return;
        const s=room.match.seats[member.seat];
        if (s?.sideDroneStowed) s.sideDroneStowed=false;
        if (!member.handle) return;
        member.drone = true;
        const heir = room.counterpart(member.handle, member);
        if (!heir || heir.drone) room.park(member);
        room.assign(member.handle);
        return;
      }
      if (data?.type === 'take-body') {
        if (!member.ready || watching || waiting || member.seat >= 0 || !(member.handle || ((guests || member.trial) && member.seatExpired))) return;
        member.seatExpired = false;
        const chose = member.drone;
        member.drone = false;
        const other = room.counterpart(member.handle, member, true);
        if (!other) {
          // (No screen has the body: one that had chosen to look on takes up the body standing idle here, or is seated afresh. A body left idle in another room is let go.)
          if (chose && member.handle) for (const [k, r] of rooms) if (r !== room && r.unpark(member.handle.toLowerCase())) r.assign();
          if (chose) { connections.delete(member); connections.add(member); room.assign(member.handle); sendSnapshot(ws, room); }
          return;
        }
        const position = bodyPose(other.room.match.seats[other.seat].player);
        // Move first as a spectator. A full destination leaves the incumbent in control.
        if (other.room !== room && !relocate(other.room.key, position)) return;
        connections.delete(member);
        connections.add(member);
        room.assign(member.handle);
        sendSnapshot(ws, room);
        return;
      }
      if (data?.type === 'identity' && !owner && !identifying) {
        identifying = true;
        member.ff1 = data.surface === 'ff1';
        // 👻 An FF1's page is nobody's drone until it has been judged (2026-12-06, @jeffrey: "sometimes when we rejoin rooms like a guest drone is there maybe its a broken thing or like a ghost"). Each time it joins, a TV looks on signed out for a moment before its kept sign-in is taken up (`resume-tv`), and its unseen second page looks on until it is sent away (shadowFF1): both were told to the room as a guest's drone, where the body was about to stand. Its eye is told once that time is over, or at once with a handle.
        if (member.ff1) member.settling = Date.now() + 4500;
        member.ff1Where = typeof data.where === 'string' ? data.where.slice(0, 16) : null; member.ip = ws.ip; setTimeout(shadowFF1, 4000); // (📺 after an account, if one comes, has had time to settle) // (🔎 which of an FF1's pages: its top one, a second pad's, or framed)
        member.linkId ||= randomUUID();
        worldIdentity(ws, data.token)
          .then((identity) => {
            owner = identity.owner;
            if (ws.readyState === WebSocket.OPEN && room.sessions.has(ws)) {
              member.owner = owner;
              // 👻 The same browser is here on an older wire too: that one is asked at once whether anyone is still on it, and is closed in a second and a half if not (a page that dropped off the network and came back stood beside its own last drone for four seconds).
              for (const other of connections) if (other !== member && other.owner === owner) other.prove?.();
              member.droneName = identity.droneName;
              if (!member.handle && barredDrones.has(String(identity.droneName || '').toLowerCase())) { send(ws, { type: 'kicked' }); ws.close(4003, 'kicked'); return; }
              member.homeToken = identity.token;
              if (guests && !webAccount && !nativeAccount && !member.handle &&
                  ![...connections].some(other => other !== member && other.owner === owner && other.seat >= 0))
                resumeBody();
              room.assign(member.handle);
              arrive();
              void refreshBraincells(ws, member);
            }
            send(ws, { type: 'identity', ...identity, homeIdentity: true });
          })
          .catch(() =>
            send(ws, { type: 'build-result', error: 'Identity unavailable' }),
          )
          .finally(() => {
            identifying = false;
          });
      }
      // 🧩 The page keeps shapes it was sent (builders.shapes); one it lost asks for the room whole again.
      if (data?.type === 'shapes-kept' || data?.type === 'shapes-lost') {
        ws.keptShapes = new Set();
        if (data.type === 'shapes-lost') send(ws, builders.state(key, member, ws));
      }
      if (data?.type === 'cancel-build' && owner && member.seat >= 0)
        builders.cancel(owner, key);
      if (data?.type === 'account' && !accountAttempted) void identifyAccount(data.accessToken, data.previousEye).finally(seatGuest);
      if (data?.type === 'account-none') seatGuest();
      // 📱 Looking on with nobody signed in: a code a phone can sign this
      // socket in with (pairing.mjs). A reload is a new socket: scan again.
      if (member.ff1 && owner && !satellite && !waiting && !watching && !guests) {
        if (data?.type === 'resume-tv' && !member.handle) {
          const account = store.rememberedTV(owner, data.grant);
          if (account) signIn(account, null, true, data.previousEye);
          else send(ws, { type: 'forget-tv' });
        }
        if (data?.type === 'forget-tv') {
          void store.forgetTV(owner, data.grant).then(() => send(ws, { type: 'forget-tv', reload: true })).catch(() => {});
        }
      }
      if (data?.type === 'pair') {
        if (guests || watching || waiting || member.handle) return;
        const approve = (account, phoneToken) => {
          let ok = false;
          try { ok = !member.handle && signIn(account, null, true); } catch { return false; }
          // 🧠 (A paired screen holds no token of its own, so its braincells are read once now with the phone's, which is then let go: it said the guest allowance, five, for @jeffrey. 2026-11-30.)
          if (ok && member.ff1 && owner && !satellite && account.sub)
            void store.rememberTV(owner, { sub: account.sub, handle: member.handle }).then(grant => {
              if (ws.readyState === WebSocket.OPEN) send(ws, { type: 'remember-tv', grant });
            }).catch(() => {});
          if (ok && phoneToken) void braincellsWith(phoneToken).then((b) => b && send(ws, { type: 'braincells', ...b }));
          return ok;
        };
        void pairing.create(ws, ws.ip, approve, [member.ff1 ? 'FF1' : 'Rax', member.droneName || key].join(' · '), member.droneName).then((made) => send(ws, { type: 'pair', ...made }));
        return;
      }
      if (data?.type === 'episode-screen') {
        if (!member.ready || !member.signedIn || member.handle?.toLowerCase() !== keeper || key !== STAGE)
          return send(ws,{type:'episode-status',text:'Only the keeper can screen a tape in Origin'});
        if (typeof data.code !== 'string' || !/^![a-z0-9]{1,18}$/i.test(data.code))
          return send(ws,{type:'episode-status',text:'Choose a !tape code'});
        void store.transact(state => { state.episodeScreen = data.code.toLowerCase(); }).then(() => {
          for (const client of rooms.get(STAGE)?.clients.keys() || [])
            send(client, {type:'episode-screen',episodeScreen:store.data.episodeScreen});
        }).catch(() => send(ws,{type:'episode-status',text:'Could not save the screening'}));
        return;
      }
      if (data?.type === 'episode-start') {
        if (!member.ready || !member.signedIn || member.handle?.toLowerCase() !== keeper || key !== STAGE)
          return send(ws, {type:'episode-status', text:'Only the keeper can roll an episode in Origin'});
        try { startBowlEpisode(); }
        catch (error) { send(ws, {type:'episode-status', text:error.message}); }
        return;
      }
      // 💬 Room chat: a seated player's line goes to everyone in the room.
      // Printable ASCII (the room's font), short, filtered like AC's chat,
      // slowed to a line or so a second, and never stored.
      // A spoken line requires the same per-socket grant as capture. Drop
      // unauthorized speech before it can fall through to public chat.
      if (data?.type === 'say' && /^\s*\/(report|standings)\b/i.test(data.text)) return;
      if (data?.type === 'court-report' || data?.type === 'court-standings') {
        if (now - (member.courtAt ?? -Infinity) < 750) return;
        member.courtAt = now;
        const reply = text => send(ws, {type:'court-reply', text});
        if (!room.fairPlay || data.in !== key) return reply('Enter the bowl to use this command');
        if (data.type === 'court-report') {
          if (!review) return reply('Private review unavailable on this server');
          const saved = review.report(member, data.id);
          if (!saved) return reply('No eligible round to report');
          return void saved.then(ok => reply(ok ? 'Sent for private review' : 'Could not save this report'));
        }
        const game = room.fairPlay.status.game;
        const leaders = (game ? [game] : Object.keys(games)).flatMap(id => {
          const rows = scores.standings(id, game ? 3 : 1);
          return rows.length ? [games[id] + ' ' + rows.map(([name,n]) => name + ' ' + n).join(', ')] : [];
        });
        if (room.match.rc) {
          const laps=scores.fastest().map(([handle,ticks])=>handle+' '+(ticks/HZ).toFixed(2)+'s');
          if (laps.length) leaders.unshift('RC '+laps.join(', '));
          else if (!leaders.length && room.match.focusedBowl) return reply('Drive clockwise around the bowl for a timed lap');
        }
        return reply(leaders.join(' · ') || 'No verified wins yet');
      }
      const privateAsk = data?.type === 'aesel';
      if ((privateAsk || data?.type === 'say') && data.voice === true && (!member.micGrant || !microphoneAllowed(member))) return;
      // 🙋 An emote (emotes.mjs): asked for outright, or said in chat as /wave, /cheer, /point or /clap.
      if ((data?.type === 'emote' || (data?.type === 'say' && emoteOf(data.text))) && member.seat >= 0) {
        if (now - (member.emoteAt || 0) < 300) return;
        member.emoteAt = now;
        room.match.emote(member.seat, data.type === 'emote' ? data.name : emoteOf(data.text), data.type === 'emote' ? data.seconds : undefined);
        return;
      }
      // Private asks have their own frame. Also catch older clients' say lines.
      if ((privateAsk || data?.type === 'say') && typeof data.text === 'string' && (member.seat >= 0 || /^\s*aesel\s/i.test(data.text))) {
        const text = data.text.replace(/[^\x20-\x7e]/g, ' ').replace(/\s+/g, ' ').trim().slice(0, CHAT_MAX);
        const addressed = /^aesel\s/i.test(text);
        if (privateAsk && !addressed) return;
        if (addressed) {
          // Permit quick parallel submissions without bypassing public chat's rate limit.
          if (!member.askBurst || now-member.askBurst.at>=2000) member.askBurst = {at:now,n:0};
          if (++member.askBurst.n>4) return;
        } else {
          if (now - saidAt < 700) return;
          saidAt = now;
        }
        // Older clients must never turn a private TV control into public chat.
        if (!text || /^\/(?:tiktok|live)(?:\s|$)/i.test(text)) return;
        // 🎙️ A spoken ask with a recording on the page (`tape`): that socket alone is given a one-time grant to post it.
        const heard = (ask) => {
          if (data.voice === true && askAudio && typeof data.tape === 'string' && /^[a-z0-9]{1,24}$/.test(data.tape))
            send(ws, { type: 'ask-tape', tape: data.tape, id: ask.id, grant: askTapes.grant(ask.id, member.accountId) });
        };
        const line = fleetCommand(text,member.handle?.toLowerCase() === keeper);
        if (line) {
          if (agentLane.keeperStatus(member,line)) return;
          const sub = member.accountId;
          const note = message => {
            if (member.accountId === sub && member.ws === ws && ws.readyState === WebSocket.OPEN)
              send(ws,{type:'said',seat:-1,name:'Aesel',text:message});
          };
          if (!member.signedIn || !sub || !member.handle) return note('Sign in with an AC handle');
          if (!engineering) return note('Aesel workers unavailable');
          return void engineering.chat(member,line,note).catch(()=>note('Aesel workers unavailable'));
        }
        if (agentLane.mission(member, text, { source: data.voice === true ? 'voice' : 'chat', room: key, heard })) return;
        // A failed sign-in, missing worker or malformed command is still private.
        if (addressed) return;
        if (member.seat < 0) return;
        sayInRoom(room, member, text);
        return;
      }
      // 🚪 The one at the door steps in with their passage. Not yet known
      // (their own word still on its way)? Then when it is; and if the
      // passage is no good, they are seated as anyone arriving would be.
      if (data?.type === 'arrive' && waiting) {
        waiting = false;
        passageAsked = String(data.passage || '');
        arrive();
        if (!arrived) setTimeout(() => {
          if (arrived || member.ready || !room.sessions.has(ws)) return;
          member.ready = true;
          room.assign(member.handle);
          gate();
        }, 1500).unref?.();
        return;
      }
      // 👥 A press on a world panel (a kiosk: panel.mjs) is told to everyone else in the room, with whose it is, so the piece on it is worked by all of them together.
      // ✋ Hands in a headset, told to everyone else in the room as they are (immersive.mjs handsPacked): as often as the headset draws, a hundred and twenty times a second at the most from one screen.
      // 📟 A body with its deck out says so about once a second, and the room passes it on: the others draw the deck in its hand (the word is not kept: it stops, and the deck is gone).
      if (data?.type === 'wrist-face') {
        const at=Date.now();
        if (!room.match.hasWrist(member.seat) || member.room!==room || data.in!==key || at-(member.wristFaceAt || 0)<300) return;
        member.wristFaceAt=at;
        if (typeof data.tab!=='string' || !/^[a-z-]{1,16}$/.test(data.tab) || !readFace(data.image,false)) return;
        const frame=member.wristFace={type:'wrist-face', room:key, seat:member.seat, name:member.droneName || '', tab:data.tab, image:data.image};
        const word=JSON.stringify(frame);
        for (const other of room.clients.keys()) if (other!==ws && other.bufferedAmount<32768) sendText(other,word);
        return;
      }
      if (data?.type === 'debug-die' && process.env.RAX_DEBUG_DIE === '1' && member.seat >= 0) { room.match.damage(member.seat, 1000, -1); return; } // (a test's own death: only where the server is started with RAX_DEBUG_DIE=1)
      if ((data?.type === 'linger' || data?.type === 'rise') && member.seat >= 0) { room.match.linger(member.seat, data.type === 'linger'); return; } // 🪽 (death-show.mjs)
      if ((data?.type === 'deck' || data?.type === 'deck-down') && room.match.hasWrist(member.seat)) {
        if (data.type === 'deck') {
          const at = Date.now();
          if (at - (member.deckAt || 0) < 400) return;
          member.deckAt = at;
          member.deckOpen = true;
        } else {
          if (!member.deckOpen) return;
          member.deckOpen = false;
        }
        const word = JSON.stringify({ type: data.type, seat: member.seat });
        for (const other of room.clients.keys()) if (other !== ws) sendText(other, word);
        return;
      }
      if (data?.type === 'hands') {
        const at = Date.now();
        if (at - (member.handsAt || 0) < 8 || !handsValid(data.hands) || !headValid(data.head)) return;
        member.handsAt = at;
        const word = JSON.stringify({ type: 'hands', id: (member.eye ||= randomUUID().slice(0, 8)), seat: member.seat, hands: data.hands, ...(data.head ? { head: data.head } : {}),
          // 🧍 (The seat it rides in: its own, or its handle's body on another screen. Nobody rides in a stranger.)
          ...(Number.isInteger(data.ride) && data.ride >= 0 && data.ride < MAX_PLAYERS && (data.ride === member.seat || (member.handle && room.members[data.ride]?.handle?.toLowerCase() === member.handle.toLowerCase())) ? { ride: data.ride } : {}) });
        for (const other of room.clients.keys()) if (other !== ws) sendText(other, word);
        return;
      }
      if (data?.type==='drift-watch') {
        if (key===STAGE && data.in===key && BARE_STAGE && !waiting && (member.ready || watching) &&
            typeof data.on==='boolean' && (!data.on || now-(member.driftWatchAt ?? -Infinity)>=100)) {
          if (data.on) {member.driftWatchAt=now;drift.watch(ws,true);}
          else drift.leave(ws);
        }
        return;
      }
      if (data?.type==='drift-stop') return drift.release(ws);
      if (data?.type==='drift-drive') {
        if (key!==STAGE || data.in!==key || !BARE_STAGE || watching || waiting || !member.ready ||
            !(member.signedIn || guests) || member.seat<0 || room.clients.get(ws)!==member.seat ||
            (data.side!==0 && data.side!==1) || member.screenFocus?.id!=='panel:'+driftCabinets[data.side].face.id ||
            now-member.focusAt>1500) return;
        const body=room.match.seats[member.seat]?.player;
        if (body?.alive && body.life===member.focusLife)
          drift.input(ws,member.seat,member.accountId,data,now);
        return;
      }
      if (data?.type === 'rail-watch') {
        if (key===STAGE && data.in===key && BARE_STAGE && !waiting && typeof data.on==='boolean' &&
            (!data.on || now-(member.railWatchAt ?? -Infinity)>=100)) {
          if (data.on) member.railWatchAt=now;
          arcade.watch(ws,data.on,now);
        }
        return;
      }
      if (data?.type === 'rail-stop') return arcade.release(ws);
      if (data?.type === 'rail-start' || data?.type === 'rail-pulse') {
        if (key!==STAGE || data.in!==key || !BARE_STAGE || waiting || watching ||
            !member.ready || !(member.signedIn || guests)) return;
        const cabinet=cabinetFor(data.slug);
        if (!cabinet) return;
        const seated=member.seat>=0 && room.clients.get(ws)===member.seat;
        if (seated ? member.screenFocus?.id!=='panel:'+cabinet.face.id
          : member.following || !droneAtPanel(cabinet.face)) return;
        if (data.type==='rail-start') arcade.begin(ws,data.slug,member,now);
        else arcade.pulse(ws,data,member,now);
        return;
      }
      if (data?.type === 'oskie-watch') {
        if (key === STAGE && data.in === key && BARE_STAGE && !waiting && (member.ready || watching) &&
            (data.fps === 0 || now-(member.gardenWatchAt ?? -Infinity) >= 100)) {
          member.gardenWatchAt=now;
          garden.watch(ws,data.fps,now);
        }
        return;
      }
      if (data?.type === 'oskie-end') return garden.stop(ws);
      if (data?.type === 'oskie-frame') {
        if (key === STAGE && data.in === key && BARE_STAGE && !waiting && !watching &&
            member.ready && (member.signedIn || guests) &&
            (member.seat >= 0 || (!member.following && droneAtPanel(OSKIE_PANEL))))
          garden.frame(ws,data,room.clients,now);
        return;
      }
      if (data?.type === 'notepat-watch' || data?.type === 'notepat-key') {
        if (key !== 'lobby') return;
        if (data.type === 'notepat-watch') notepat.watch(ws);
        else if (member.seat >= 0 || data.way === 'up' || droneAtPanel(kioskPlan(key).find(k => k.id === 'yard-notepat'))) notepat.key(ws, data);
        return;
      }
      // 🎛️ The walkway piano's voice, a General MIDI program typed on the pad by the bells for everyone at the bowl (bell-grip.mjs).
      if (data?.type === 'piano-voice') {
        if (key !== STAGE || !Number.isInteger(data.voice) || data.voice < 0 || data.voice > 127 || (member.seat < 0 && !droneAtPanel(VOICE_PANEL))) return;
        const now = Date.now();
        if (now - (member.voicedAt || 0) < 40) return; // (two digits typed quickly are two voices)
        member.voicedAt = now;
        void store.transact(d => { d.pianoVoice = data.voice; }).then(() => {
          for (const client of rooms.get(STAGE)?.clients.keys() || [])
            send(client, { type: 'piano-voice', pianoVoice: pianoProgram(store.data.pianoVoice) });
        }).catch(() => {});
        return;
      }
      if (data?.type === 'tower-station') {
        if (key !== STAGE || room.match.stageScheme !== 'practice' || (BARE_STAGE && !PLAIN_ROOF) ||
            (member.seat < 0 && !droneAtPanel(BARE_STAGE ? POOL_PANEL : TOWER_DIAL)) ||
            !['ac', 'kpbj', 'r8dio', 'off'].includes(data.station)) return;
        const now = Date.now();
        if (now - (member.tunedAt || 0) < 200) return;
        member.tunedAt = now;
        void store.transact(d => { d[stationKey] = data.station; }).then(() => {
          for (const client of rooms.get(STAGE)?.clients.keys() || [])
            send(client, { type: 'tower-station', towerStation: savedStation() });
        }).catch(() => {});
        return;
      }
      if (data?.type === 'panel') {
        // (Only a kiosk that stands in this room: kiosks-plan.mjs. Any other id is dropped.)
        const panel = kioskPlan(key).find(k => k.id === data.id);
        if (!panel || !['touch', 'draw', 'lift', 'reset'].includes(data.name) || !Number.isFinite(data.x) || !Number.isFinite(data.y)) return;
        // ↻ The kiosk's name was pressed: its piece begins again, for everyone here and whoever comes later.
        if (data.name === 'reset') {
          if (member.seat < 0) return;
          if (data.id === 'yard-notepat') {
            if (!notepat.reset()) return;
          } else kiosks.reset(key, data.id);
          const again = JSON.stringify({ type: 'panel', id: data.id, seat: member.seat, name: 'reset', x: -1, y: -1 });
          for (const client of room.clients.keys()) if (client !== ws) sendText(client, again);
          return;
        }
        const finger = data.finger ?? 1;
        if (!Number.isInteger(finger) || finger < 1 || finger > 16) return;
        if (member.seat < 0 && data.name !== 'lift' && !droneAtPanel(panel)) return;
        let pressed = pressing.get(finger);
        if (data.name === 'touch') {
          if (pressed || (member.seat < 0 && (data.x < 0 || data.y < 0 || data.x >= panel.cols || data.y >= panel.rows))) return;
          pressed = { id: data.id, actor: member.seat >= 0 ? member.seat : MAX_PLAYERS + parseInt(member.eye, 16) };
          pressing.set(finger, pressed);
        } else if (pressed?.id !== data.id) return;
        const actor = pressed.actor;
        if (data.name === 'lift') pressing.delete(finger);
        const px = clamp(Math.round(data.x), -1, 1024), py = clamp(Math.round(data.y), -1, 1024);
        if (data.id === 'yard-notepat') notepat.pointer(ws, data.name, finger, px, py);
        kiosks.record(key, data.id, data.name, px, py, actor, finger); // 🧩 kept, so the piece is one piece for whoever comes later (kiosks.mjs)
        const word = JSON.stringify({ type: 'panel', id: data.id, seat: member.seat, actor, finger, name: data.name, x: px, y: py });
        for (const client of room.clients.keys()) if (client !== ws) sendText(client, word);
        return;
      }
      // 🫧 The page's own count of a walk over a seam: from the old room's
      // word to its first place in this one.
      if (data?.type === 'seam' && member.seat >= 0) {
        const ms = Number(data.ms);
        if (Number.isFinite(ms) && ms >= 0 && ms < 60000 && /^[a-z0-9-]{1,32}$/.test(String(data.from || '')))
          walks.seam(member, { from: data.from, ms: Math.round(ms) });
        return;
      }
      if (data?.type === 'walk' && member.owner && member.seat >= 0) {
        const p = room.match.seats[member.seat]?.player;
        if (!p) return;
        let destination, position, walked;
        if (data.type === 'walk') {
          const edge = edgeAt(p);
          destination = neighboursOf(key)?.[edge];
          // Asked a moment early (the commands that carry the body over the
          // line are still queued): the world's clock asks again each tick.
          if (!destination || edge !== data.edge) {
            if (!data.again) member.walk = { until: Date.now() + 1500,
              ask: () => { messages--; ws.emit('message', JSON.stringify({ type: 'walk', edge: data.edge, again: true })); } };
            return;
          }
          member.walk = null;
          // The whole motion crosses, not only the place: speed and a jump carry over.
          // (A body that walked on past the line lands that much further in,
          // unless a house stands there: then in the yard, as from the line.)
          let spot = landing(p, edge);
          const inWall = (q) => wallsFor(destination).some((b) => q.x + 0.4 > b.xMin && q.x - 0.4 < b.xMax && q.z + 0.4 > b.zMin && q.z - 0.4 < b.zMax);
          if (inWall(spot)) spot = landing({ ...p, x: clamp(p.x, -halfOf(key) + 0.4, halfOf(key) - 0.4), z: clamp(p.z, -halfOf(key) + 0.4, halfOf(key) - 0.4) }, edge);
          position = { ...spot, y: p.y, vx: p.vx, vy: p.vy, vz: p.vz, onGround: p.onGround };
          walked = room.match.seats[member.seat].ack;
        }
        // 🧵 On a socket that stays, the body is in the next room now. `ack` is the last command this room ran.
        if (relocate(destination, position, { told: walked === undefined ? {} : { ack: walked } })) return;
        // Asked again before the answer got there (a slow link): the same
        // passage again, never a new one that would void the first.
        if (leaving && leaving.until > Date.now()) return void send(ws, leaving.message);
        for (const [id, pass] of passages) if (pass.until < Date.now() || pass.owner === member.owner) passages.delete(id);
        if (passages.size >= 1024) return;
        // 🌐 Into a room kept elsewhere: the receipt names this host, and the
        // other host fetches the passage from here (GET /passage), once.
        const away = keptAt(destination);
        const receipt = away ? `${selfHost}|${randomUUID()}` : randomUUID();
        // 🎒 What is in hand goes with the passage to the other host; here it is put away meanwhile.
        const inHand = room.match.held(member.seat), heldObject = away && inHand ? store.objects(key).find((o) => o.id === inHand.id) || null : null;
        if (heldObject && store.carry(heldObject.id, `~${away}`, { x: p.x, z: p.z })) builders.broadcast(key);
        passages.set(receipt, { owner: member.owner, ...carry(member), held: away ? null : inHand?.id || null, heldObject, room: destination, position, at: Date.now(), until: Date.now() + 30000, away: !!away });
        // `ack` is the last command this room ran: the walker's later ones go with them.
        leaving = { until: Date.now() + 10000, message: { type: 'travel', room: destination, passage: receipt, at: position, ...(walked === undefined ? {} : { ack: walked }) } };
        send(ws, leaving.message);
        return;
      }
      // 🛗 The elevator: from the car, to a floor by number or handle, to
      // the ground, or one floor up or down.
      if (data?.type === 'elevator' && !oneRoom && member.owner && member.seat >= 0 && hasCar(key)) {
        const p = room.match.seats[member.seat]?.player, t = tower.tower;
        // Asked from outside the car: say so, rather than nothing.
        if (!inCar(p)) return void send(ws, { type: 'elevator-result', error: 'step into the car' });
        // 🛗 Where to, for what was asked (tower.mjs carTo): a floor, the ground, or the roof.
        const went = carTo(t, key, data.to, member.handle);
        if (went.error) return void send(ws, { type: 'elevator-result', error: went.error });
        const destination = went.room;
        // 🛗 A rider stays where they stand in the car, looking where they look: the car moves, they do not. (No facing is given, so the page keeps its own.)
        const stood = { x: p.x, z: p.z };
        // 🚪 How long the car runs, as the page counts it (asked while it ran, it starts from where it is): the door is shut for that long, and the rider walks about inside.
        const was = member.ride, since = was ? (Date.now() - was.at) / 1000 : Infinity;
        const running = was && since < was.seconds ? was.span * (1 - rideEase(since / was.seconds)) : 0;
        const span = altitude(went.from) - altitude(went.number) + running; // (the roof's number is its height too: elevator.mjs roofNumber)
        const run = { at: Date.now(), span, seconds: rideSeconds(span) };
        const riding = { from: went.from, to: went.number, handle: went.handle };
        // 🧵 On a socket that stays, the rider is on the next floor now (and a ball in the car with them).
        const carried = dispenser.balls.map(s => s.ball).filter(b => b.room === key && inCar(b));
        const moveCargo = () => { for (const b of carried) { b.room = destination; carryBall(b, span, run.seconds); } if (carried.length) keepBall(); };
        if (relocate(destination, stood, { ride: run, told: { ride: riding } })) {
          moveCargo();
          return;
        }
        // Asked again before the answer got there (a slow link): the same
        // passage again, never a new one that would void the first.
        if (leaving && leaving.until > Date.now()) return void send(ws, leaving.message);
        for (const [id, pass] of passages) if (pass.until < Date.now() || pass.owner === member.owner) passages.delete(id);
        if (passages.size >= 1024) return;
        const receipt = randomUUID();
        passages.set(receipt, { owner: member.owner, ...carry(member), held: room.match.held(member.seat)?.id || null, room: destination, position: stood, ride: run, at: Date.now(), until: Date.now() + 30000 });
        // ⚽ A ball in the car rides with it.
        moveCargo();
        leaving = { until: Date.now() + 10000, message: { type: 'travel', room: destination, passage: receipt, at: { ...stood },
          ride: riding } };
        send(ws, leaving.message);
        return;
      }
      // Ask for a floor number, the way a name is registered.
      if (data?.type === 'take-floor' && !oneRoom) {
        if (!member.handle) return void send(ws, { type: 'elevator-result', error: 'sign in to take a floor' });
        void tower.change((t) => t.take(member.handle, Number(data.number)))
          .then((f) => { towerChanged(); send(ws, { type: 'elevator-result', note: `floor ${f.number} is yours` }); })
          .catch((e) => send(ws, { type: 'elevator-result', error: e.message.toLowerCase() }));
        return;
      }
      // Practice accepts KidLisp screens and creations. Paid changes, room cleanup,
      // paint and carryable gear keep their separate permissions.
      // 🤖 The lab (world.mjs LAB, BOTS.md): its builders build on its bays, standing in it, and what they build stays. A new build goes to
      // the bay they aimed at (the page says which, or the one nearest them); a change to one of their bay builds, or taking it out, is theirs too.
      if (member.seat >= 0 && ['prompt', 'restore', 'screen', 'kidlisp-mod', 'wall-res', 'paint'].includes(data?.type) &&
          room.match.held(member.seat)?.kind === 'shoot') {
        send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: 'Drop your gun to build' });
        if (data.type === 'paint') builders.broadcast(key);
        return;
      }
      const labPose = room.match.seats[member.seat]?.player;
      const labTarget = typeof data?.objectId === 'string' ? store.objects(key).find((o) => o.id === data.objectId) : null;
      const labWork = key === HOME_ROOM && labBuilder(member.handle) && inLab(labPose) && (
        (data?.type === 'prompt' && (!labTarget || (labTarget.y ?? 0) < -1)) || (data?.type === 'remove' && labTarget && (labTarget.y ?? 0) < -1 && labTarget.owner === owner));
      const labBay = labWork && data?.type === 'prompt' && !labTarget ? (Number.isInteger(data.bay) && LAB_BAYS[data.bay]) || bayAt(labPose.x, labPose.z, 99) : null;
      const bowlWork = BARE_STAGE && key === STAGE && !room.match.bowlScheme && !room.match.competitive &&
        process.env.RAX_ORIGIN_BUILD !== '0' && labPose?.alive && labPose.y >= 0 && !labPose.seaTicks &&
        labPose.remote == null && !labPose.pole && !labPose.highBar && !labPose.flipOpen?.bar && data?.bay == null &&
        (data?.type === 'screen' || (data?.type === 'kidlisp-mod' && typeof data.code==='string') ||
          (data?.type === 'prompt' && !data.item && !data.chalk && (!labTarget || labTarget.bowlBuild)) ||
          data?.type === 'restore');
      if ((key === GIB_ROOM || (key === HOME_ROOM && !labWork && !bowlWork && process.env.RAX_ORIGIN_BUILD !== '1')) && ['prompt', 'clear-room', 'remove', 'wall-res', 'kidlisp-mod', 'screen', 'paint', 'restore', 'chalk-clear', 'chalk-dust'].includes(data?.type)) {
        send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: key === GIB_ROOM ? 'No building in the Gib Shop' : 'building is off in the origin for now' });
        if (data.type === 'paint') builders.broadcast(key);
        return;
      }
      // A pod or a floor is public to visit, but only its verified owner arranges it.
      const floor = tower.tower.forRoom(key);
      const pod = geography.geography.pod(key) || floor;
      const ownPod = floor ? tower.tower.owns(floor, member)
        : pod && (pod.accountId ? pod.accountId === member.accountId : pod.handle === member.handle?.toLowerCase());
      // 🧹 The keeper may revise an object where it stands, in anyone's pod.
      const keeping = data?.type === 'prompt' && typeof data.objectId === 'string' && !!member.handle && member.handle.toLowerCase() === keeper;
      if (!openBuild && pod && !ownPod && !keeping && ['prompt', 'clear-room', 'remove', 'wall-res', 'kidlisp-mod', 'screen', 'paint', 'restore', 'chalk-clear', 'chalk-dust'].includes(data?.type)) {
        send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: floor ? `Only @${floor.handle} can arrange this floor` : 'Only the pod owner can arrange this pod' }); // (`rid`: the page's own name for what it asked, said back so it knows which asking was refused)
        if (data.type === 'paint') builders.broadcast(key); // the page drew the square already: take it back
        return;
      }
      // 🛰️ A satellite keeps no store: a build, a $code called in or a thing
      // taken out goes home over the link, for the page's home identity
      // (server.mjs buildFor); the rest of building waits for later.
      if (satellite && ['prompt', 'remove', 'restore'].includes(data?.type) && member.seat >= 0 && links.size) {
        const p = room.match.seats[member.seat]?.player;
        sendLink({ type: 'build', room: key, linkId: member.linkId, seat: member.seat, op: data,
          who: { homeToken: member.homeToken || '', handle: member.handle || null, token: member.token || null },
          pose: p ? { x: p.x, y: p.y, z: p.z, yaw: p.yaw, pitch: p.pitch || 0 } : null });
        return;
      }
      if (satellite && ['prompt', 'clear-room', 'remove', 'wall-res', 'kidlisp-mod', 'screen', 'paint', 'restore', 'chalk-clear', 'chalk-dust'].includes(data?.type)) {
        send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: 'Nothing is built in this room' });
        return;
      }
      // 🏙️ The roof is nobody's floor and is kept as it is, as the plaza is: only the keeper arranges it.
      if (!openBuild && key === ROOF && member.handle?.toLowerCase() !== keeper && ['prompt', 'clear-room', 'remove', 'wall-res', 'kidlisp-mod', 'screen', 'paint', 'restore', 'chalk-clear', 'chalk-dust'].includes(data?.type)) {
        send(ws, { type: 'build-result', error: 'The roof is kept as it is: build on your floor' });
        if (data.type === 'paint') builders.broadcast(key); // the page drew the square already: take it back
        return;
      }
      // 🧹 The plaza and the blocks belong to the world, not to whoever walks
      // in: only the keeper arranges them, or (in a block) someone who lives
      // there. A visitor builds on their own floor. Rooms outside the world
      // (a game, a room made by name) stay open to whoever is in them.
      // ✨ In the one room everyone builds, and what they build is a
      // conjuring: it stands for `conjureMs` and is gone (the sweep below).
      // The keeper's stays, and only the keeper takes things out, clears the
      // room or changes its walls: the room is theirs to furnish.
      const conjuring = oneRoom && key === HOME_ROOM && member.handle?.toLowerCase() !== keeper && !labWork;
      const fades = conjuring ? conjureMs : 0;
      // (🧭 Home is `origin`, which is no block of the old park: the same word is said here. A visitor conjures; only the keeper takes things out, clears the room or changes its walls.)
      // 🌱 2026-11-29: a `kidlisp-mod` that names a $code changes no wall. It
      // makes a new piece and stands it up as a screen, so here and below it
      // is let through where a `screen` is, and it fades as a conjuring does.
      const variation = data?.type === 'kidlisp-mod' && data.code !== undefined;
      if (conjuring && !variation && !parseBlock(key) && ['clear-room', 'remove', 'wall-res', 'kidlisp-mod'].includes(data?.type)) {
        send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: 'Only the keeper takes things out of the room: what you make fades by itself' });
        return;
      }
      const block = !openBuild && !pod && parseBlock(key);
      if (block && ['prompt', 'clear-room', 'remove', 'wall-res', 'kidlisp-mod', 'screen', 'paint', 'restore'].includes(data?.type)
        && !(conjuring && (variation || ['prompt', 'screen', 'paint', 'restore'].includes(data.type)))) {
        const handle = member.handle?.toLowerCase();
        const lives = key !== GROUND && handle && geography.geography.home(handle)?.block === blockIndex(block);
        if (handle !== keeper && !lives) {
          send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: key === GROUND ? (oneRoom ? 'Only the keeper takes things out of the room: what you make fades by itself' : 'The plaza is kept as it is: build on your floor') : 'Only someone who lives on this block arranges it' });
          if (data.type === 'paint') builders.broadcast(key);
          return;
        }
      }
      if (!openBuild && pod && !ownPod && data?.type === 'input' && Array.isArray(data.commands))
        data.commands = data.commands.map(c => ({ ...c, chalk: null, use: false, drop: false, fire: false }));
      // Rooftop practice validates each stroke against the held chalk and the marble surface.
      else if (!CHALK && !room.match.stageScheme && data?.type === 'input' && Array.isArray(data.commands))
        for (const c of data.commands) if (c && c.chalk) c.chalk = null;
      if (data?.type === 'prompt') {
        if (member.seat >= 0) {
          const accepted = builders.request(ws, key, owner, member.seat, data, { guest: !member.token, keeper: keeping, fades: keeping ? 0 : fades, bay: labBay || null, bowlBuild:bowlWork });
          void refreshBraincells(ws, member);
          if (accepted) for (const ms of [20000, 90000, 180000]) {
            const timer = setTimeout(() => {
              creditRefreshes.delete(timer);
              void refreshBraincells(ws, member);
            }, ms);
            timer.unref();
            creditRefreshes.add(timer);
          }
        }
        else send(ws, { type: 'build-result', rid: Builders.rid(data) || undefined, error: 'Spectators cannot build' });
      }
      if (data?.type === 'buy-sunglasses' || data?.type === 'wear-sunglasses') {
        const s = room.match.seats[member.seat];
        if (!s || data.in !== key || !member.ready || room.clients.get(ws) !== member.seat ||
            room.handoff || s.trial || s.player.life !== data.life) return;
        const id = rejoinKey(member);
        if (!id) return;
        if (data.type === 'buy-sunglasses') {
          if (scores.sunglasses.has(id) || !room.match.buySunglasses(member.seat,data.life,data.lens)) return;
        } else if (!scores.sunglasses.has(id) || !(isBowl(key) || room.match.shop)) return;
        if (!scores.keepSunglasses(id,data.lens)) return;
        // Only an owner can change lenses. Reflect the choice on every
        // seated copy of this identity, including local guest sessions.
        for (const other of connections)
          if (other.seat >= 0 && rejoinKey(other) === id)
            other.room.match.seats[other.seat].sunglasses = data.lens;
        return;
      }
      if (data?.type === 'buy-tee' || data?.type === 'wear-tee') {
        const id = rejoinKey(member);
        if (!id || data.in !== key || !member.ready || room.clients.get(ws) !== member.seat || room.handoff ||
            !room.match.shopper(member.seat,data.life)) return;
        if (data.type === 'buy-tee' ? scores.tees.get(id)?.own.includes(data.tee) ||
            !room.match.buyTee(member.seat,data.life,data.tee) || !scores.keepTee(id,data.tee)
          : !scores.wearTee(id,data.tee)) return;
        for (const other of connections)
          if (other.seat >= 0 && rejoinKey(other) === id) dress(other.room.match.seats[other.seat],id);
        return;
      }
      if (data?.type === 'buy-pop') {
        const id = rejoinKey(member);
        if (id && !scores.pops.has(id) && room.match.buyPop(member.seat, data.life)) {
          scores.keepPop(id);
          // A guest identity can also be seated in a different room.
          for (const other of connections)
            if (other !== member && other.seat >= 0 && rejoinKey(other) === id)
              other.room.match.seats[other.seat].pop = true;
        }
        return;
      }
      if (data?.type === 'gib-t') {
        const player = room.match.seats[member.seat]?.player;
        const ticket = player?.life === data.life ? issueGibT(member, player, gibKey, Date.now(), data.color) : null;
        send(ws, { type:'gib-t', life:data.life, color:data.color, ticket });
        return;
      }
      if (data?.type === 'chalk-clear' && member.seat >= 0) room.match.clearChalk(member.seat);
      if (data?.type === 'chalk-dust' && member.seat >= 0) {
        // Dust the chalk around where the server has this player, not where it says it is.
        const p = room.match.seats[member.seat]?.player;
        if (p) room.match.dustChalk(p.x, p.z, 0.5);
      }
      // 🚪 The keeper sends a drone away (one looking on, signed out): its page is told and closed, and its name kept out until the server starts again.
      if (data?.type === 'kick' && typeof data.drone === 'string' && member.handle?.toLowerCase() === keeper) {
        const name = data.drone.toLowerCase().replace(/^@/, '').slice(0, 40);
        barredDrones.add(name);
        let closed = 0;
        for (const r of rooms.values()) for (const [other, m] of r.sessions) if (!m.handle && String(m.droneName || '').toLowerCase() === name && other.readyState === WebSocket.OPEN) { send(other, { type: 'kicked' }); other.close(4003, 'kicked'); closed++; }
        send(ws, { type: 'kick', drone: name, closed });
        return;
      }
      if (data?.type === 'clear-room' && member.seat >= 0) void builders.clearRoom(key);
      // LB: take an object out of the room (it stays in the $ history).
      if (data?.type === 'remove' && member.seat >= 0 && typeof data.objectId === 'string')
        void store.removeObject(key, data.objectId, member.handle || owner).then((gone) => {
          if (!gone) return;
          room.match.emit('removed', { at: { x: gone.x, y: 1, z: gone.z } });
          builders.broadcast(key);
        });
      // Everything this handle has made that can stand in the space.
      // 📋 The scores tab asks who has been here (scores.mjs): everyone, most kills first. No more than once a second to a screen.
      // 🎨 `pad blue` at the prompt: kept with the handle, and said back (a number, or null to forget it). Once a second at most.
      if (data?.type === 'pad-colour' && member.handle && !(Date.now() - member.padColourAt < 1000)) {
        member.padColourAt = Date.now();
        send(ws, { type: 'pad-colour', colour: scores.setPad(member.handle, data.colour) });
      }
      // 🔎 A lens closed on somebody asks who they are (view.mjs, the lines under a name): for each body seated here, how long they have been a raxer and their counts. Once a second at most.
      if (data?.type === 'stats' && member.ready && !(Date.now() - member.statsAt < 1000)) {
        member.statsAt = Date.now();
        scores.tally(room);
        send(ws, { type: 'stats', rows: room.members.map((m, seat) => m && scores.statsOf(m, seat)).filter(Boolean) });
      }
      if (data?.type === 'scores' && member.ready && !(Date.now() - member.scoresAt < 1000)) {
        member.scoresAt = Date.now();
        send(ws, { type: 'scores', rows: scores.rows() });
      }
      if (data?.type === 'handle-history') {
        // Asked before the account check finished: answered once it does.
        if (member.handle) void sendHandleHistory(ws, member.handle);
        else {
          member.wantsHistory = true;
          // A guest never signs in: say so rather than leave the menu waiting.
          setTimeout(() => {
            if (member.handle || !member.wantsHistory) return;
            member.wantsHistory = false;
            send(ws, { type: 'handle-history', handle: null, items: [] });
          }, 6000).unref();
        }
      }
      // A spectator's eye sets the drone position and its contact with stage balloons.
      if (data?.type === 'look' && (member.ready || watching) && member.seat < 0 && !(member.respawnAt > Date.now()) && [data.x, data.y, data.z, data.yaw].every(Number.isFinite)) {
        member.look = { x: clamp(data.x, -4000, 4000), y: clamp(data.y, -50000, 50000), z: clamp(data.z, -4000, 4000), yaw: data.yaw % 360, pitch: clamp(Number(data.pitch) || 0, -90, 90), at: Date.now() };
        const match = room.match;
        if (!waiting) match.balloons?.droneContact(member, member.look, data.flight, b => match.popBalloon(b, -1));
        // 🧍 (Back at the page: a drone whose person's idle body went while they were away has it stood again.)
        const who = member.handle?.toLowerCase();
        if (who && member.ready && member.drone && !room.counterpart(who, member, true) && ![...rooms.values()].some((r) => r.parked.has(who)) && room.stand(member)) room.assign(member.handle);
      }
      // Both tethered cameras share a bounded pose. Equipment on the server
      // decides which can fly. A player cannot label a wrist drone as a kite.
      if (data?.type === 'device' && member.seat >= 0) {
        const seat = member.seat, body = room.match.seats[seat]?.player;
        const kite = !room.match.hasWrist(seat), at = Date.now();
        if (!body?.alive || body.tabFit || body.paxPull || data.out === false || (!kite && member.deviceDownUntil > at)) member.device = null;
        else if (kite === (data.kite === true) && at - (member.device?.at || 0) >= DEVICE_EVERY_MS) {
          const pose = devicePose(data, body);
          if (pose) member.device = { ...deviceStop(body, pose, (from, dir, max) => room.match.firstSurface(from, dir, max)),
            seat, life:body.life, kite, at };
        }
        return;
      }
      // 💥 A drone that flew into something goes up as one shot down does (match.mjs 'downed'): a burst everyone sees, and its own eye set back at the perch. The death is counted under its drone's name (deaths.mjs countDrone), a handle's drone and a guest's alike. (Once in a second and a half at most: a client says it, and is not believed faster.) 2026-11-30, @jeffrey.
      if (data?.type === 'crash' && member.seat < 0 && !(member.respawnAt > Date.now()) && [data.x, data.y, data.z].every(Number.isFinite) && Date.now() - (member.crashedAt || 0) > 1500) {
        member.crashedAt = Date.now();
        const at = { x: clamp(data.x, -4000, 4000), y: clamp(data.y, -50000, 50000), z: clamp(data.z, -4000, 4000) };
        room.match.emit('blast', { at, seat: -1 });
        room.match.emit('downed', { eye: (member.eye ||= randomUUID().slice(0, 8)), attacker: -1, at, crash: true, solid: !!data.solid }); // (🧱 flown into something built: it chips, view.mjs)
        if (member.droneName) {
          if (satellite) sendTo(homeHost, { type: 'drone-crash', owner: member.owner });
          else void deaths?.countDrone?.(store.data.droneLedgerNames?.[member.owner] || member.droneName, 'crash');
        }
        // 🧍 What it flew into takes the blow (2026-11-30, @jeffrey: "the drone impact should have ragdoll … and breakability"): a body within reach of the burst is knocked down, thrown back from it, and falls as a ragdoll (match.mjs damage → 'frag', client gore); a loose thing near it is thrown off the way the burst pushes.
        const m = room.match;
        m.seats.forEach((s, seat) => {
          const p = s?.player;
          if (!p?.alive || Math.hypot(p.x - at.x, p.z - at.z) > 1.1 || at.y < p.y - 2 || at.y > p.y + 0.6) return;
          const d = Math.hypot(p.x - at.x, p.z - at.z) || 1;
          p.vx = (p.vx || 0) + ((p.x - at.x) / d) * 6; p.vz = (p.vz || 0) + ((p.z - at.z) / d) * 6; p.vy = (p.vy || 0) + 3;
          m.damage(seat, 1000, -1);
        });
        for (const it of m.items.values()) {
          if (it.holder >= 0) continue;
          const d = Math.hypot(it.x - at.x, it.y - at.y, it.z - at.z);
          if (d > 1.6) continue;
          const k = 1 - d / 1.6, n = d || 1;
          it.vx += ((it.x - at.x) / n) * 8 * k; it.vz += ((it.z - at.z) / n) * 8 * k; it.vy += 3 + 4 * k; it.spin = (it.spin || 0) + 12 * k;
        }
      }
      // Where a screen asked for at (x, z) stands: in the room, and never on the car, in its shaft or across its door.
      const screenAt = (d) => {
        if (bowlWork) {
          const yaw=(Number.isFinite(d.yaw) ? d.yaw : labPose.yaw)%360, a=yaw*Math.PI/180;
          const x=labPose.x+3.5*Math.sin(a), z=labPose.z+3.5*Math.cos(a);
          const r=Math.hypot(x,z), k=clamp(r,2.4,12.8)/(r||1);
          return {x:x*k,z:r ? z*k : 2.4,yaw};
        }
        return {
        ...((x, z) => (hasCar(key) ? clearOfCar(x, z) : { x, z }))(clamp(Number(d.x) || 0, -halfOf(key) + 1, halfOf(key) - 1), clamp(Number(d.z) || 0, -halfOf(key) + 1, halfOf(key) - 1)),
        yaw: Number(d.yaw) || 0,
        };
      };
      // Sharper or chunkier: change a screen's pixel grid; no Aesel needed.
      if (data?.type === 'wall-res' && member.seat >= 0 && ['north', 'west'].includes(data.face) && [-1, 1].includes(data.dir))
        void store.stepWallRes(key, data.face, data.dir).then(() => builders.broadcast(key));
      else if (data?.type === 'kidlisp-mod' && member.seat >= 0) {
        void builders.requestKidlisp(ws, key, owner, data, variation ? { guest: !member.token, fades, screen: screenAt(data) } : {});
        if (variation) void refreshBraincells(ws, member);
      }
      // A $code prompt stands that KidLisp piece on the field: no Aesel needed.
      if (data?.type === 'screen' && member.seat >= 0 && typeof data.code === 'string' && /^[A-Za-z0-9]{2,16}$/.test(data.code))
        void store
          .addScreen(key, {
            id: randomUUID(),
            owner,
            code: data.code,
            ...screenAt(data),
            at: Date.now(),
            ...(fades ? { fades: Date.now() + fades } : {}),
          })
          .then(() => builders.broadcast(key));
      if (data?.type === 'paint' && member.seat >= 0 && Number.isInteger(data.i) && Number.isInteger(data.j) && data.i >= 0 && data.i < 18 && data.j >= 0 && data.j < 18)
        void store.paintTile(key, data.i, data.j, data.c, fades).then(() => builders.broadcast(key));
      if (data?.type === 'restore' && member.seat >= 0 && typeof data.code === 'string' && /^[A-Za-z0-9]{2,16}$/.test(data.code))
        void builders.restore(ws, key, owner, member.seat, data.code, Builders.rid(data) || undefined, null, fades, bowlWork);
      if (data?.type === 'seat-active') {
        if (!waiting && !watching) member.lastControlAt = Date.now();
        if (member.seat >= 0) member.lastSeatInputAt = Date.now();
      }
      if (data?.type === 'input' && member.seat >= 0) {
        if (passing && Array.isArray(data.commands) && data.commands.some((c) => c?.fwd || c?.right || c?.buttons)) passing = false;
        const active = movementInput ? movementInput.receive(room.match, member.seat, ws.movementEpoch, data.commands, fast)
          : room.match.input(member.seat, data.commands);
        if (active) {
          member.lastSeatInputAt = Date.now();
          if (key === STAGE && broadcastOwner(member, room)) member.tvPlayedAt = member.lastSeatInputAt;
        }
        const reply = fast === 'backup' ? ws.movementBackup :
          fast === 'udp' && feedback && ws.movementPeer?.ready() ? ws.movementPeer : null;
        if (reply && (fast !== 'backup' || reply.bufferedAmount < 4096)) {
          const receipt = movementInput.receipt(room.match, member.seat, data.commands, now, fast);
          // 🕰️ A datagram's own stamp goes back on its receipt with this room's clock and tick: the page times the trip on the lane that
          // is held behind nothing, and sets its room clock by it (connection.mjs echo), so what is played by that clock lands together on every screen.
          const echo = fast === 'udp' && Number.isFinite(data.at) && data.at >= 0 && data.at < 1e12
            ? { at: data.at, utc: Date.now(), tick: room.match.tick } : null;
          if (receipt) reply.send(JSON.stringify({ epoch: ws.movementEpoch, room: key, ...receipt, ...echo }));
        }
      }
      if (data?.type === 'ping' && Number.isFinite(data.at))
        send(ws, { type: 'pong', at: data.at, epoch: Date.now(), tick:room.match.tick });
    }
    ws.on('message', raw => { const began = performance.now(); wordType = ''; try { receive(raw); } finally { holding('word:' + wordType, began); } });
    holding('join', joinBegan);
    ws.on('close', (code, reason) => {
      backups.reset(ws);
      race?.reset(ws);
      ws.movementPeer?.close();
      lanes.delete(ws);
      agentLane.tabGone(ws);
      if (room.match.training?.eye===member.eye && room.match.training) room.match.endTraining('interrupted');
      diagnostics.emit('connection.closed', { session: ws.diagnosticSession, closeCode: code });
      clearTimeout(accountHold);
      for (const timer of creditRefreshes) clearTimeout(timer);
      clearInterval(heartbeat);
      // 🗺️ The avatar rests where it stood (rooms outside the lattice are refused).
      const body = member.handle && room.match.seats[member.seat]?.player;
      if (!room.match.competitive && body && !passing)
        void geography
          .change((g) => g.rest(member.handle, { room: key, x: body.x, z: body.z, yaw: body.yaw }))
          .catch(() => {});
      const quit = member.ready && !passing && !(leaving?.until > Date.now());
      const deliberate = code === 1000 && reason?.toString() === 'left';
      const forget = deliberate || code === 4003 || code === 4005;
      if (quit && member.seat >= 0) {
        positions.remember(member, forget);
        depart(room, member, member.seat, room.public(member), deliberate);
      }
      walks.leave(member);
      pairing.drop(ws);
      letGo();
      if (body) {
        const next = room.counterpart(member.handle, member);
        member.ready = false;
        if (next?.room !== room) next?.followBody?.(key, bodyPose(body));
        room.assign(member.handle);
      }
      room.remove(ws);
      // 🧍 The last screen of a handle is gone: its idle body goes too.
      if (member.handle && ![...connections].some((c) => c !== member && c.ready && c.handle?.toLowerCase() === member.handle.toLowerCase()))
        for (const r of rooms.values()) {
          const who = member.handle.toLowerCase(), parked = r.parked.get(who);
          if (quit && parked) {
            positions.remember(member, forget, parked.seat, r);
            depart(r, member, parked.seat, parked.about, deliberate);
          }
          if (r.unpark(who)) r.assign();
        }
      if (!room.clients.size && !room.production) {
        handoff.defer(room);
        const kept = room.match.flight();
        if (kept) flights.set(key, kept);
        rooms.delete(key);
      }
    });
  });

  // The world clock runs the dispenser and its balls across room boundaries.
  // A place's cell of the lattice and how high it is: a floor of the tower
  // stands over the plaza's cell.
  const cellOf = (key) => {
    if (key === BASEMENT) return { i: 0, j: 0, h: altitude(-1), floor: -1 };
    if (key === GROUND) return { i: 0, j: 0, h: 0 };
    const floor = tower.tower.forRoom(key);
    if (floor) return { i: 0, j: 0, h: altitude(floor.number), floor: floor.number };
    if (key === ROOF) return tower.tower.top ? { i: 0, j: 0, h: roofOf(tower.tower.top), floor: roofNumber(tower.tower.top) } : null;
    const block = parseBlock(key);
    return block ? { ...block, h: 0 } : null;
  };
  // 🏬 Two floors on one storey of the short tower (elevator.mjs SHORT) are
  // different rooms in the same place: neither sees into the other.
  const overlaid = (a, b) => !!a.floor && !!b.floor && a.floor !== b.floor && a.h === b.h;
  const dispenser = createDispenser({
    neighbours: (key) => neighboursOf(key),
    boxes: (key) => [...wallsFor(key), ...objectBoxes(store.objects(key).filter((o) => !o.item), Date.now() / 1000)],
    bodies: (key) => keptAt(key) ? farBodies(key) : (rooms.get(key)?.match.ballBodies() || []), // (🌐 a block kept elsewhere: who stands there, as the link says)
    below: (key) => { const floor = tower.tower.forRoom(key); return floor ? { room: GROUND, dy: altitude(floor.number) } : key === ROOF && tower.tower.top ? { room: GROUND, dy: roofOf(tower.tower.top) } : null; },
  });
  const ball = dispenser.balls[0]; // first ball for readers of the original map format
  // It lies where it was left: kept in the state directory when it comes to
  // rest, every few seconds while it rolls, and when the server closes.
  const kiosks = createKiosks({ directory: stateDir }); // 🧩 what has been done to the pieces on the panels
  const notepat = createCommunalNotepat({ kiosks, send, sendText });
  const garden = oskieRelay(sendText);
  const arcade = railRoom(scores,sendText);
  const drift = driftRoom(sendText);
  function leaveBowlScreens(ws) {
    garden.leave(ws);
    arcade.leave(ws);
    drift.leave(ws);
    paintWall.leave(ws);
  }
  const ballFile = stateDir && resolve(stateDir, 'ball.json');
  let ballSaved = Promise.resolve(), ballRolling = false, ballKeptAt = 0, ballLinkTick = 0;
  const keepBall = () => {
    if (!ballFile || satellite) return ballSaved; // (a satellite's ball is home's)
    const [first, ...others] = dispenser.balls.map(sim => sim.ball);
    const text = JSON.stringify({ ...first, others });
    ballKeptAt = Date.now();
    return (ballSaved = ballSaved.then(async () => {
      await mkdirBall(stateDir, { recursive: true });
      await writeBall(`${ballFile}.tmp`, text);
      await renameBall(`${ballFile}.tmp`, ballFile);
    }).catch(() => {}));
  };
  try {
    const was = ballFile && JSON.parse(readBall(ballFile, 'utf8'));
    const saved = [was, ...(Array.isArray(was?.others) ? was.others : [])].filter(b => b && cellOf(String(b.room)) &&
      ['x', 'y', 'z', 'vx', 'vy', 'vz'].every(k => Number.isFinite(b[k]))).slice(0, MAX_BALLS);
    for (const [i, b] of saved.entries()) {
      const sim = i ? dispenser.make() : ball;
      Object.assign(sim.ball, { room: b.room, x: clamp(b.x, -SPAN / 2, SPAN / 2), y: Math.max(0, b.y),
        z: clamp(b.z, -SPAN / 2, SPAN / 2), vx: b.vx, vy: b.vy, vz: b.vz });
      if (i) dispenser.balls.push(sim);
    }
  } catch {} // none kept yet: it starts in the courtyard
  let ballTick = 0, ballSequence = 0;
  // ✈️ What was in the air in a room that emptied, or when the server last
  // stopped (match.mjs flight): taken up when the room is next made.
  const flightFile = stateDir && resolve(stateDir, 'flight.json');
  const flights = new Map();
  try { for (const [key, kept] of Object.entries(JSON.parse(readBall(flightFile, 'utf8')))) flights.set(key, kept); } catch {}
  let flightSaved = Promise.resolve(), flightText = '', flightAt = 0;
  const keepFlights = () => {
    flightAt = Date.now();
    if (!flightFile) return flightSaved;
    const all = Object.fromEntries(flights);
    for (const [key, room] of rooms) { const f = room.match.flight(); if (f) all[key] = f; else delete all[key]; }
    const text = JSON.stringify(all);
    if (text === flightText) return flightSaved;
    flightText = text;
    return (flightSaved = flightSaved.then(async () => {
      await mkdirBall(stateDir, { recursive: true });
      await writeBall(`${flightFile}.tmp`, text);
      await renameBall(`${flightFile}.tmp`, flightFile);
    }).catch(() => {}));
  };
  const seeingBalls = new WeakSet();
  const tellBall = (moved) => {
    const stopped = ballRolling && !moved;
    const tick = ++ballSequence;
    if (stopped) keepBall(); // come to rest
    else if (moved && Date.now() - ballKeptAt > 5000) keepBall();
    ballRolling = moved;
    const due = moved || stopped || ++ballTick % 30 === 0;
    const positions = !due ? [] : satellite
      ? (Date.now() - farBallsHeard.at < 1500 ? farBallsHeard.balls : []).map((b, id) => ({ b, id: b.id ?? id, at: cellOf(b.room) }))
      : dispenser.balls.map(({ ball: b }, id) => ({ b, id, at: cellOf(b.room) }));
    const r = n => Math.round(n * 1000) / 1000;
    for (const [key, room] of rooms) {
      const here = cellOf(key);
      if (!room.clients.size || (!room.bowlBall && (!here || !due))) continue;
      const visible = [];
      let kicked = false, rolling = false, settled = false;
      if (room.bowlBall) {
        const active = !room.match.focusedBowl && room.match.stageScheme === 'practice';
        rolling = active && !room.handoff && room.bowlBall.step();
        settled = room.ballMoving && !rolling;
        const changed = rolling || settled || room.ballJoin || active !== seeingBalls.has(room);
        room.ballMoving = rolling;
        room.ballJoin = false;
        if (!due && !changed) continue;
        if (active) {
          const b = room.bowlBall.ball;
          const panels = room.bowlBall.panels;
          room.callPlay(panels, room.members, tick);
          // Match the room ping clock, even when the film clock is slowed.
          if (panels.bopCall || panels.possessionCall || (panels.cue && panels.cue !== 'kick')) panels.cueAt = Date.now();
          // The scorer is a seat whose original visit still owns the touch.
          if ((panels.cue === 'net' || panels.cue === 'goal') && panels.winner != null)
            panels.winnerCall = ballVoice.winner(room.members[panels.winner]?.handle);
          visible.push({ id: 0, panels, roomTick:room.match.tick,
            ...(panels.phase === 'play' && {wash:r(tide(room.match.now()/1000).age)}),
            ...(panels.phase === 'play' && !panels.cue && clearPass(b,room.match.seats) && {clear:true}),
            x: r(b.x), y: r(b.y), z: r(b.z), vx: r(b.vx), vy: r(b.vy), vz: r(b.vz) });
          kicked = room.bowlBall.kicked;
        }
      } else for (const { b, id, at } of positions) {
        if (!at || overlaid(at, here)) continue;
        const bi = wrap(at.i - here.i), bj = wrap(at.j - here.j);
        if (Math.abs(bi) > 2 || Math.abs(bj) > 2) continue;
        // `g`: the ground it lies on, here (another floor's, or the car's while it runs: `lift` is the car's share).
        if (!satellite && dispenser.balls[id]?.kicked) kicked = true;
        const lift = liftOf(b), g = at.h - here.h + lift;
        visible.push({ id, x: r(b.x + bi * SPAN), y: r(b.y + g), z: r(b.z + bj * SPAN),
          vx: r(b.vx), vy: r(b.vy), vz: r(b.vz), ...(g ? { g: r(g) } : {}), ...(b.ride ? { lift: r(lift) } : {}) });
      }
      room.tapeBalls = visible;
      if (!visible.length) {
        if (seeingBalls.delete(room)) for (const ws of room.clients.keys()) send(ws, { type: 'balls-away', tick });
        continue;
      }
      seeingBalls.add(room);
      // Older clients draw the first ball. New clients draw all visible slots.
      const [first, ...others] = visible;
      const state = { type: 'ball', tick, ...first, ...(others.length ? { others } : {}) };
      const word = JSON.stringify(state);
      const urgent = room.bowlBall ? (settled || first.panels.cue || first.panels.bop) : kicked || stopped;
      const early = urgent && tick - (room.lastFastBall ?? -Infinity) >= 3;
      if (early) room.lastFastBall = tick;
      // Between impacts, carry a moving Raxball past a backed-up WebSocket.
      // The client needs the last one-tick event before it can use this copy.
      // Keep the strike's priority and cap additional traffic at 15 × 512 B/s
      // within the movement budget. Older clients ignore the flight envelope.
      if (room.bowlBall && (urgent || first.panels.cueAt || first.panels.phase !== 'play')) {
        // Spend the next flight slot on a second chance at a lost kick.
        // Its original tick makes the copy silent if either lane already won.
        // A second push in the same stride may be too soon for another
        // fast copy. Its retry would depend on the very kick we just lost.
        if (first.panels.cue !== 'kick') room.repeatKick = null;
        else if (early || !room.repeatKick || room.repeatKick.flight.panels.lastTouch !== first.panels.lastTouch)
          room.repeatKick = {flight:state, after:room.ballEvent ?? 0};
        room.ballEvent = tick;
      }
      let fast = early ? {ball:state} : null;
      if (room.bowlBall && rolling && tick%FLIGHT_TICKS === 0 && room.ballEvent !== tick) {
        fast = room.repeatKick || {flight:state, after:room.ballEvent ?? 0};
        room.repeatKick = null;
      }
      for (const [ws, seat] of room.clients) {
        if (seat < 0 && spectatorsPaused(room)) {
          if (!ws.ballHidden) send(ws, { type:'balls-away', tick });
          ws.ballHidden = true;
          continue;
        }
        ws.ballHidden = false;
        sendText(ws, word, state.type);
        if (!fast || !ws.movementPeer?.ready()) continue;
        const packet = JSON.stringify({epoch:ws.movementEpoch,room:key,...fast});
        if (Buffer.byteLength(packet) <= (early ? 1200 : 512)) ws.movementPeer.send(packet,early ? 0 : 2048);
      }
    }
  };
  // 🧟 The horde walks the whole lap on the world's clock (horde.mjs); a block kept on another host is a wall to it.
  const horde = satellite ? null : createHorde({
    neighbours: (key) => {
      const n = neighboursOf(key);
      if (!n) return n;
      return Object.fromEntries(Object.entries(n).filter(([, room]) => !keptAt(room)));
    },
    boxes: (key) => [...wallsFor(key), ...objectBoxes(store.objects(key).filter((o) => !o.item), Date.now() / 1000)],
    start: ['lobby', ...Object.values(neighboursOf('lobby') || {})].filter(key => !keptAt(key)),
    ...(oneRoom ? { count: 2 } : {}), // (🏠 one room: two to shoot at, not eight shut in with you)
  });
  // 👀 The people beyond: each room is told who walks the rooms around it
  // (two blocks out, and the floors over the plaza), in its own metres, 15
  // times a second. A room simulates only its own; what it hears of the rest
  // is for the eye, so the park is one place to look across however many
  // rooms it is made of, and a room's cost does not grow with the world's.
  const BEYOND = 2;
  function visibleOffset(here, there) {
    if (here.centre || there.centre) return sightOffset(here.centre, there.centre, HORIZON);
    const di = wrap(there.at.i - here.at.i), dj = wrap(there.at.j - here.at.j);
    if (Math.abs(di) > BEYOND || Math.abs(dj) > BEYOND || overlaid(there.at, here.at)) return null;
    return { x: di * SPAN, y: there.at.h - here.at.h, z: dj * SPAN };
  }
  let beyondTick = 0;
  const tellBeyond = () => {
    if (++beyondTick % 4 || (!rooms.size && !links.size)) return;
    const r = (n) => Math.round(n * 100) / 100, stood = [], fresh = Date.now() - 4000;
    tellWindows(rooms,bowlFocused(bowlMode()),send);
    for (const [key, room] of rooms) {
      if (room.match.competitive) continue;
      const centre = latticeCentre(key, HOME_ROOM), at = cellOf(key);
      const people = [], eyes = [];
      // 🚁 Whoever looks on is a small drone where their eye is (heard of in the last four seconds).
      for (const m of room.sessions.values())
        if (m.seat < 0 && m.eye && m.eye!==room.match.training?.eye && m.look && m.look.at > fresh && (m.handle || !(m.settling > Date.now()))) // (👻 an FF1's page not yet judged is not told)
          eyes.push([m.eye, m.handle ? `${m.droneName ? m.droneName + ' ' : ''}@${m.handle}` : m.droneName || '', m.look.x, m.look.y, m.look.z, m.look.yaw, m.country || null, m.look.pitch || 0, key,m.lostFans || 0, (m.following || m.selfFlown) && m.handle ? 1 : 0]); // (🚁 a handle's drone by its own name, and whose; and its flag; and whether it follows its own body, which that body's screen does not draw)
      if (!centre && !at) {
        // Standalone game rooms share local drones without joining the world lattice.
        if (eyes.length || room.beyondSeen) {
          const word = JSON.stringify({ type: 'beyond', people: [], drones: eyes });
          for (const ws of room.clients.keys()) sendText(ws, word);
          room.beyondSeen = eyes.length;
        }
        continue;
      }
      room.match.seats.forEach((s, seat) => {
        const p = s?.player, m = room.members[seat];
        if (p?.alive && m) {
          const colors = m.colors?.map(c => (c.r << 16) | (c.g << 8) | c.b);
          people.push([`${key}:${seat}`, m.handle ? `@${m.handle}` : m.name || '', seat, p.x, p.y, p.z,
            p.yaw, p.pitch || 0, p.vx || 0, p.vz || 0, !!p.boat, !!p.bike,
            ...(p.monowheel ? [colors || null, p.monowheel] : colors ? [colors] : [])]);
        }
      });
      // 🔫 Its rounds in flight, so the rooms around see a shot fly on.
      const shots = room.match.bullets.map((b) => [b.id, r(b.x), r(b.y), r(b.z), r(b.vx), r(b.vy), r(b.vz)]);
      stood.push({ key, room, at, centre, people, eyes, shots });
    }
    // 🔗 Over the link: ours to the other hosts, theirs (heard in the last 1.5 s) beside ours.
    if (links.size) sendLink({ type: 'stood', rooms: stood.map(({ key, people, eyes, shots }) => ({ key, people, eyes, shots })) });
    for (const { at, rooms: far } of heard.values()) {
      if (Date.now() - at > 1500) continue;
      for (const f of far) {
        const centre = latticeCentre(f.key, HOME_ROOM), at = cellOf(f.key);
        if ((centre || at) && !rooms.has(f.key)) stood.push({ ...f, room: null, centre, at });
      }
    }
    for (const here of stood) {
      if (!here.room?.clients.size) continue;
      const seen = [], drones = [], shots = [];
      for (const there of stood) {
        const offset = visibleOffset(here, there);
        if (!offset) continue;
        for (const [id, name, x, y, z, yaw, country, pitch,,lostFans,following] of there.eyes)
          drones.push([id, name, r(x + offset.x), r(y + offset.y), r(z + offset.z), r(yaw), country || null, r(pitch || 0), there.key,lostFans || 0,following || 0]);
        if (there === here) continue; // (its own people are in its snapshot)
        for (const [id, x, y, z, vx, vy, vz] of there.shots || [])
          shots.push([`${there.key}:${id}`, r(x + offset.x), r(y + offset.y), r(z + offset.z), vx, vy, vz]);
        for (const [id, name, seat, x, y, z, yaw, pitch, vx, vz, boat, bike, ...appearance] of there.people)
          seen.push([id, name, seat, r(x + offset.x), r(y + offset.y), r(z + offset.z), r(yaw), r(pitch), r(vx), r(vz), boat, bike, ...appearance]);
      }
      for (const z of horde?.zombies || []) { // 🧟 (its own block's too: they are not in any snapshot)
        const at = cellOf(z.room);
        if (!at || !here.at || here.centre) continue;
        const di = wrap(at.i - here.at.i), dj = wrap(at.j - here.at.j);
        if (Math.abs(di) > BEYOND || Math.abs(dj) > BEYOND || overlaid(at, here.at)) continue;
        seen.push([`z${z.id}`, '', 3, r(z.x + di * SPAN), r(ZOMBIE.eye + at.h - here.at.h), r(z.z + dj * SPAN), r(z.yaw), 0, r(z.vx), r(z.vz), false, false]);
      }
      // PvP across an open block seam uses the same safety as a local opponent.
      here.room.match.nearOpponent = here.centre ? seen.length > 0 : seen.some(([, , , x, y, z]) =>
        Math.abs(x) <= SPAN && Math.abs(z) <= SPAN && Math.abs(y) <= SPAN);
      const tv = here.room.tvEye;
      if (tv && (tv.ws.readyState !== WebSocket.OPEN || Date.now() - tv.at > 1200)) here.room.tvEye = null;
      const tvEye = here.room.tvEye?.pose;
      if (!seen.length && !drones.length && !shots.length && !tvEye && !here.room.beyondSeen) continue; // (nobody, and it was said)
      here.room.beyondSeen = seen.length + drones.length + shots.length + (tvEye ? 1 : 0);
      const word = JSON.stringify({ type: 'beyond', people: seen, drones, ...(tvEye && { tvEye, tvPlatforms: tv.platforms }), ...(shots.length ? { shots } : {}) });
      for (const ws of here.room.clients.keys()) sendText(ws, word);
    }
  };
  // A camera cannot follow its owner into a new seat or life, or turn
  // into another kind of camera between a pickup and the next report.
  function activeDevice(match, m, fresh) {
    const d = m.device;
    if (!d || d.at <= fresh || d.seat !== m.seat) return false;
    const body = match.seats[m.seat]?.player;
    return body?.alive && !body.tabFit && !body.paxPull && body.life === d.life && d.kite === !match.hasWrist(m.seat);
  }
  // [seat, x, y, z, yaw, pitch, kite?]. Never echo a camera to its owner.
  let deviceTick = 0;
  const tellDevices = () => {
    if (++deviceTick % 4) return;
    arcade.expire(performance.now());
    const fresh = Date.now() - DEVICE_FRESH_MS;
    const focusFresh = performance.now() - 1500;
    for (const room of rooms.values()) {
      if (room.match.competitive) continue;
      // Only the verified LIVE camera needs lens changes. Keep these out
      // of player snapshots and tapes, and expire a stalled input stream.
      const tv = room.tvEye;
      if (tv && Date.now() - tv.at < 1200) {
        const zooms = [];
        for (const m of room.sessions.values()) {
          const s = room.match.seats[m.seat];
          if (s?.player.alive && s.last.focusZoom && room.match.tick - s.zoomTick < HZ / 2)
            zooms.push([m.seat, s.last.focusZoom, !!s.last.outside]);
        }
        if (zooms.length || room.zoomTold) sendText(tv.ws, JSON.stringify({ type: 'tv-zoom', list: zooms }));
        room.zoomTold = zooms.length;
      }
      const list = [], screens = [];
      for (const m of room.sessions.values()) {
        if (m.screenFocus) {
          const body=room.match.seats[m.seat]?.player;
          // A timed ride owns the screen until its own input timeout. Dropping
          // focus sooner would cancel the ride on the next focus heartbeat.
          if (!body?.alive || body.life !== m.focusLife) {
            arcade.release(m.ws);
            drift.release(m.ws);
            delete m.screenFocus;
          } else if (m.focusAt < focusFresh && !arcade.riding(m.ws)) {
            drift.release(m.ws);
            delete m.screenFocus;
          }
          else screens.push([m.seat,m.screenFocus]);
        }
        if (activeDevice(room.match, m, fresh)) {
          const d = m.device;
          list.push([m.seat, d.x, d.y, d.z, d.yaw, d.pitch, ...(d.kite ? [1] : [])]);
        }
      }
      // Presence covers late arrivals. Only changes need a separate message.
      if (screens.length || room.focusTold) {
        const word=JSON.stringify({type:'screen-focus',in:room.key,list:screens});
        if (room.focusTold !== word) for (const ws of room.clients.keys()) sendText(ws,word);
        room.focusTold=screens.length ? word : null;
      }
      if (!list.length && !room.devicesSeen) continue;
      room.devicesSeen = list.length;
      const word = JSON.stringify({ type: 'devices', list });
      for (const [ws, m] of room.sessions) {
        if (!list.some((d) => d[0] === m.seat)) { m.devicesTold = list.length; sendText(ws, word); continue; }
        const others = list.filter((d) => d[0] !== m.seat);
        if (others.length || m.devicesTold) sendText(ws, JSON.stringify({ type: 'devices', list: others }));
        m.devicesTold = others.length;
      }
    }
  };
  let previous = performance.now(),
    debt = 0;
  let diagnosticStart = previous, loopGapMaxMs = 0, tickMaxMs = 0;
  let cpuWas = (({ user, system }) => user + system)(process.cpuUsage());
  let ranMs = 0, ranTicks = 0, ranStep = 0, ranSend = 0; // (what the last turn of the loop below took itself: in all, the ticks it ran, their steps, their snapshots and sends)
  const phaseTimer = setInterval(() => {
    if (!wss.clients.size) return;
    const phase = deployPhase();
    if (phase === lifecycle.phase) return;
    lifecycle.previousPhase = lifecycle.phase;
    lifecycle.phase = phase;
    lifecycle.phaseAt = Date.now() + 750;
    broadcastLifecycle();
  }, 1000);
  const timer = setInterval(() => {
    const now = performance.now();
    // ⏳ (the processor time this process had since the last turn, every thread of it: a stop it had little of was the machine's, not this code's)
    const cpuNow = process.cpuUsage(), cpuMs = (cpuNow.user + cpuNow.system - cpuWas) / 1000;
    cpuWas = cpuNow.user + cpuNow.system;
    if (diagnostics.enabled) loopGapMaxMs = Math.max(loopGapMaxMs, now - previous);
    // 🧊 The server's own stops: the world's clock is asked for every 16 ms,
    // and when it comes this late something else held the one thread (this
    // process serves the whole site). Kept beside what the pages reported
    // (GET /stalls), so a page's quiet can be told from the wire's. `own` is
    // how much of the wait was this loop's last turn (the world's step, its
    // snapshots and sends): the rest was something else on the thread.
    if (now - previous > 100 && rooms.size) {
      loopStalls.push({ at: Date.now(), gap: Math.round(now - previous), cpu: Math.round(cpuMs), own: Math.round(ranMs), ticks: ranTicks, step: Math.round(ranStep), send: Math.round(ranSend),
        ...(held.ms >= 5 && { held: held.what, heldMs: Math.round(held.ms) }), ...(held.gc >= 5 && { gc: Math.round(held.gc) }), rooms: rooms.size, clients: wss.clients.size });
      wireKept.add(loopStalls.at(-1));
      if (loopStalls.length > 300) loopStalls.shift();
    }
    // After a stall the world catches up (to half a second): ticks lost here
    // would leave every player's commands waiting behind the world's clock.
    if (!stepping) debt += Math.min(500, now - previous) * simulationRate;
    previous = now;
    held.what = ''; held.ms = held.gc = 0;
    let stepMs = 0, sendMs = 0;
    const stepped = stepRequests.splice(0);
    for (const r of stepped) debt += r.ms * simulationRate; // (a slowed room steps less a frame: ramps hold offline)
    let ticksRun = 0;
    if (Date.now() - awaySwept >= 1000) sweepAway();
    while (debt >= 1000 / HZ) {
      debt -= 1000 / HZ;
      ticksRun++;
      if (satellite) {
        // ⚽ Home's balls, told to whoever is near them here.
        if (rooms.size) tellBall(farBallsHeard.balls.some((b) => Math.hypot(b.vx, b.vy, b.vz) > 0.01));
      } else {
        if (rooms.size) tellBall(dispenser.step());
        // ⚽ …and to the other hosts, fifteen times a second.
        if (links.size && !(++ballLinkTick % 4))
          sendLink({ type: 'balls', balls: dispenser.balls.map(({ ball: b }, id) => ({ id, room: b.room, x: b.x, y: b.y, z: b.z, vx: b.vx, vy: b.vy, vz: b.vz, g: b.g || 0 })) });
      }
      horde?.step();
      drift.step(now);
      tellBeyond();
      tellDevices();
      if (Date.now() - flightAt > 2000) {
        keepFlights();
        void positions.save(connections);
      }
      for (const [key, room] of rooms) {
        if (room.handoff && handoff.waiting(room)) continue;
        if (key === STAGE && room.match.waves && !room.match.headsRound && store.combatSlots?.length !== room.match.count) syncStageLoadout(room.match);
        // 🚁 Who is looking on here, for rounds to meet; 🏙️ whether a gibbed body has a roof to go to.
        room.match.watchers = room.match.competitive ? [] : [...room.sessions.values()].filter((m) => m.seat < 0 && m.eye && m.eye!==room.match.training?.eye && m.look && Date.now() - m.look.at < 3000 && (m.handle || !(m.settling > Date.now())))
          .map((m) => ({ eye:m.eye, ownerSeat:room.trainerSeat(m),name:m.droneName,x:m.look.x,y:m.look.y,z:m.look.z,yaw:m.look.yaw,lostFans:m.lostFans || 0 }));
        // Only a wrist drone has a hitbox. Shots pass through a POVkite.
        room.match.devices = room.match.competitive ? [] : [...room.sessions.values()]
          .filter(m => m.device && !m.device.kite && activeDevice(room.match, m, Date.now()-DEVICE_FRESH_MS))
          .map(m => ({ seat:m.seat, x:m.device.x, y:m.device.y, z:m.device.z }));
        room.match.roofBound = !room.match.competitive && !oneRoom && !satellite && key !== ROOF && !!tower.tower.top && !room.match.arena;
        // Wave deliveries use the same sunrise and sunset as the room's sky.
        if (room.match.balloons || room.match.onWaveItems) {
          const second = Math.floor(room.match.now() / 1000);
          if (room.weatherSecond !== second) {
            room.match.weather = room.match.focusedBowl === ICE_BOWL ? iceWeather(weather, second) : room.match.snowFight ? holidayWeather(weather, second) : weatherAt(weather, second);
            room.weatherSecond = second;
          }
        }
        else if (horde && !isBowl(key)) room.match.zombies = horde.inRoom(key);
        const wasRun = room.match.waves && (room.match.wave > 0 || room.match.openingWaveAt !== null);
        const wasFinished = room.match.phase === 'finished';
        const stepAt = performance.now();
        room.match.step();
        stepMs += performance.now() - stepAt;
        const back=room.match.fieldReturnAt;
        if (back && room.match.tick>=back) {
          // Removing the last player clears the field. Snapshot the entire
          // party first so a second player or accompanying eye is not lost.
          for (const m of [...room.sessions.values()]) if (m.ready) m.returnFromField?.(room);
          continue;
        }
        if (key===STAGE && BARE_STAGE) paintWall.step(room,guests);
        if ((wasRun && !room.match.wave && room.match.openingWaveAt === null) ||
            (wasFinished && room.match.phase === 'countdown')) roundResetAt = Date.now();
        if (horde && room.match.zombieKills.length) for (const id of room.match.zombieKills.splice(0)) horde.kill(id);
        room.fairPlay?.step();
        if (room.admitWaiting) {
          delete room.admitWaiting;
          room.assign();
        }
        if (!room.match.competitive) {
          walks.tick(key, room);
          scores.tally(room);
          if (!room.match.focusedBowl) callTricks(room);
        }
        if (!oneRoom && (key === GROUND || key === BASEMENT)) for (const m of room.sessions.values()) m.crossStairs?.();
        if (aloft(key)) for (const m of room.sessions.values()) m.crossWindow?.();
        for (const m of room.sessions.values())
          if (m.walk) { if (m.walk.until < Date.now()) m.walk = null; else m.walk.ask(); }
        if (room.match.tick % 3 === 0) flushChalk(room);
        if (room.match.bowlPaint && room.match.tick % (3*HZ) === 0) {
          void Promise.all([paintStore.save(),platformStore.save()]).catch(e=>console.warn('[rax] bowl paint checkpoint:',e.message));
          if (!clearingPaint) void paintHistory.capture(paintStore.map).catch(e=>console.warn('[rax] bowl history:',e.message));
        }
        // Every tick (60 Hz): smaller gaps to interpolate across.
        if (key === STAGE || key === JUNGLE_ROOM) { // 🎥 (so a camera in one knows of bodies in the other: trail-cam.mjs)
          const bodies = rooms.get(key === STAGE ? JUNGLE_ROOM : STAGE)?.match.seats.filter((s) => s?.player.alive).length || 0;
          if ((room.match.away?.bodies || 0) !== bodies) room.match.away = bodies ? { bodies } : null;
        }
        const sendAt = performance.now();
        const full = room.match.snapshot();
        if (room.fairPlay) full.court = room.fairPlay.status;
        // Cache the projected state and every derived representation by
        // audience. Open rooms still encode one copy for everyone.
        const shared = {state:full};
        const views = room.match.competitive ? new Map() : null;
        const frameFor = seat => {
          if (!views) return shared;
          if (!views.has(seat)) views.set(seat, {state:courtView(room, full, seat)});
          return views.get(seat);
        };
        // Queue movement before serializing and recording the full snapshot.
        // The ordered copy goes out every tick, even when the lane is full.
        if (lanes.size || backups.active) {
          for (const [ws, seat] of room.clients) {
            if ((seat < 0 && spectatorsPaused(room)) || room.sessions.get(ws)?.acView === 'piece') continue;
            const frame = frameFor(seat), {state} = frame;
            const lane = ws.movementPeer, udp = lane?.ready();
            const backup = ws.movementBackup;
            // Only send movement over a backup that is actively
            // reporting a stale game stream. Never queue a history of fixes.
            const rescue = backup?.readyState === WebSocket.OPEN && backup.bufferedAmount < 4096 && now < ws.backupUntil;
            const seen = rescue ? ws.backupSeen : ws.movementSeen;
            if (seat >= 0 && (udp || rescue) && state.tick % 3 === 0 && state.tick - seen > 3) {
              const { tick, phase, players, acks, bikes, trampoline, stageScheme } = state;
              const fix = JSON.stringify({ epoch: ws.movementEpoch, tick, phase,
                players: players.map((p, i) => i === seat || p?.trampoline ? p : null),
                acks, bikes, trampoline, trampBowl:state.trampBowl, stageScheme,
                bowlScheme: state.bowlScheme, bowlTurn: state.bowlTurn, bowlMode: state.bowlMode,
                ...(rescue && { room: key, bodies: bodyRowsFor(frame.rows ??= bodyRows(state), seat, players[seat]) }) });
              if (rescue) backup.send(fix);
              else lane.send(fix);
            }
            if (!udp) continue;
            // Retry only the events included in this player's view.
            const blades = state.duel?.startedAt == null || state.duel.kind === 'rocket' ? null :
              frame.blades ??= state.events.filter(e => (e.tick === state.tick || e.tick === state.tick-2) && saberEvent(e));
            if (blades?.length && ws.movementEpoch && state.duel.holders.includes(seat)) {
              const packet=JSON.stringify({epoch:ws.movementEpoch,room:key,tick:state.tick,seat,
                life:state.players[seat].life,ack:state.acks[seat],duel:state.duel,blades});
              if (Buffer.byteLength(packet)<=SNAPSHOT_DATAGRAM) lane.send(packet);
            }
            // A pad edge needn't queue behind a large room snapshot. The
            // reliable copy still goes out this tick, including every lift.
            if (state.obby && room.match.obby?.changedAt===state.tick && ws.movementEpoch) {
              const packet=JSON.stringify({epoch:ws.movementEpoch,room:key,tick:state.tick,
                seat,ack:state.acks[seat] ?? 0,pads:state.obby});
              if (Buffer.byteLength(packet)<=SNAPSHOT_DATAGRAM) lane.send(packet);
            }
            const rows = frame.rows ??= bodyRows(state);
            if (rows.length <= (seat >= 0 ? 1 : 0)) continue;
            const near = bodyRowsFor(rows, seat, seat >= 0 ? state.players[seat] : room.sessions.get(ws)?.look);
            if (near.length && (near.length <= 4 || state.tick % 2 === 0)) {
              const packed = ws.binaryBodies && encodeBodyPacket(ws.movementEpoch, key, state.tick, near);
              lane.send(packed ? Buffer.from(packed) : JSON.stringify({ epoch: ws.movementEpoch, room: key, tick: state.tick, bodies: near }));
            }
          }
        }
        const episode = room.production?.step(full.tick, room.match.walls);
        if (episode) full.episode = episode;
        else if (room.production) {
          room.production = null;
          if (!room.clients.size) {
            const kept = room.match.flight();
            if (kept) flights.set(key, kept);
            rooms.delete(key);
          }
        }
        const eyes = episode && (full.tick % 2 === 0 || episode.playbackRate < 1) ? [...room.sessions.values()]
          .filter(m => m.seat < 0 && m.look && Date.now() - m.look.at < 3000)
          .map(m => ({id:m.eye, name:m.droneName || 'spectator', x:m.look.x, y:m.look.y, z:m.look.z, yaw:m.look.yaw, pitch:m.look.pitch || 0})) : [];
        if (!views) {
          shared.text = JSON.stringify(full);
          if (key === STAGE) race?.frame(shared.text, full.tick);
          tapes.frame(key, room.match, shared.text, room.members, room.tapeBalls, episode, eyes);
        }
        for (const [ws, seat] of room.clients) {
          // Under a different piece the client draws nothing. Keep one
          // snapshot per event window. The transparent prompt still draws.
          if (full.tick % EVENT_TICKS && room.sessions.get(ws)?.acView === 'piece') continue;
          const frame = frameFor(seat);
          const snap = frame.text ??= JSON.stringify(frame.state);
          const datagram = snap.length <= SNAPSHOT_DATAGRAM ? snap : null;
          const lane = ws.movementPeer;
          if (datagram && lane?.snapshot && ws.movementEpoch)
            lane.snapshot('{"epoch":' + ws.movementEpoch + ',"room":' + JSON.stringify(key) + ',"snapshot":' + datagram + '}');
          // 🚰 A snapshot is the whole room again and the next tick's replaces it, so one that would only wait in a
          // backed-up pipe is held back: the page gets the newest when the pipe clears, not seconds of old ticks in order.
          if (snapshotHeld(ws.bufferedAmount, snap.length)) { ws.snapshotsHeld = (ws.snapshotsHeld || 0) + 1; continue; }
          sendText(ws, snap, full.type);
        }
        // 👻 The Roblox room's people, told when a post has changed them (about six times a second for each of its servers) and once when they go: a word of its own, so no snapshot carries them (ghosts.mjs).
        if (key === STAGE && ghosts.on) {
          if (!bowlOpen(room.match)) ghosts.clear();
          if (room.ghostTurn !== ghosts.turn) {
            const word = JSON.stringify({ type: 'ghosts', rows: ghosts.rows() });
            room.ghostTurn = ghosts.turn;
            for (const ws of room.clients.keys()) sendText(ws, word);
          }
        }
        // 🪢 The maypole's ribbons, those that have moved, twenty times a second.
        const ribbons = room.match.tick % RIBBONS.every ? null : room.match.ribbons?.pack();
        if (ribbons) { const word = JSON.stringify(ribbons); for (const ws of room.clients.keys()) sendText(ws, word); }
        if (room.match.bowlPaint && room.match.tick % 3 === 0)
          for (const [ws,seat] of room.clients) sendRoomPaint(ws, room.match, seat);
        sendMs += performance.now() - sendAt;
      }
      // 📼 A room that has closed has no more ticks to end its tape with.
      for (const key of tapes.running()) if (!rooms.has(key)) void tapes.end(key);
      // Transfer after every room has advanced. Never simulate the same
      // body twice, even when both the shop and the source are awake.
      for (const r of [...rooms.values()])
        for (const m of [...r.sessions.values()])
          if (m.seat >= 0 && (r.key === GIB_ROOM || r.match.seats[m.seat]?.player.midlife?.phase === 'hall'))
            m.crossShop?.();
      // 🏙️ Gibbed bodies queued for the roof go up now, outside the loop over rooms (relocate changes it).
      for (const room of [...rooms.values()])
        for (const seat of room.match.toRoof.splice(0))
          [...room.sessions.values()].find((m) => m.seat === seat)?.toRoof?.();
      // 🌐 Rounds that flew out over an open side go on in the room beside: here, or over the link.
      for (const [key, room] of [...rooms])
        for (const r of room.match.outbound.splice(0)) {
          const { place, side, ...flight } = r;
          const to = place?.to ?? neighboursOf(key)?.[side];
          if (!to) continue;
          const offset = place ?? { x: side === 'east' ? SPAN : side === 'west' ? -SPAN : 0,
            y: 0, z: side === 'north' ? SPAN : side === 'south' ? -SPAN : 0 };
          const round = { ...flight, x: r.x - offset.x, y: r.y - offset.y, z: r.z - offset.z,
            from: r.from && !r.from.room ? { ...r.from, room: key } : r.from };
          const host = keptAt(to);
          if (host) sendTo(host, { type: 'round', room: to, ...round });
          else rooms.get(to)?.match.takeRound(round);
        }
      // 🎯 Kills owed to shooters in other rooms: credited there (here, or over the link), if the seat is still theirs.
      for (const room of [...rooms.values()])
        for (const c of room.match.credits.splice(0)) {
          if (keptAt(c.from.room)) sendLink({ type: 'credit', room: c.from.room, seat: c.from.seat, by: c.by });
          else creditHere(c.from.room, c.from.seat, c.by);
        }
      // ☠️ Each body that died is one more for its handle, in the database; every screen of that handle is told the new count.
      if (deaths) for (const room of rooms.values())
        for (const { seat, attacker, fell } of room.match.deaths.splice(0)) {
          if (room.match.competitive) continue;
          const handle = room.members?.[seat]?.handle;
          if (!handle) continue;
          void deaths.count(handle, fell ? 'fell' : attacker === seat ? 'self' : attacker >= 0 ? 'shot' : 'other').then((total) => {
            if (total === null) return;
            scores.deathsKnown(handle, total);
            for (const m of connections) if (m.handle?.toLowerCase() === handle.toLowerCase()) send(m.ws, { type: 'deaths', deaths: total });
          });
        }
      else for (const room of rooms.values()) room.match.deaths.length = 0;
      // Count the death against the original seat before moving that runner.
      const trail = rooms.get(JUNGLE_ROOM);
      if (trail) for (const m of [...trail.sessions.values()]) {
        const run = trail.match.seats[m.seat]?.run;
        if (run?.bitten && trail.match.tick === run.returnAt) m.jungleBite?.(run);
      }
      // 🔫 A gun that fired its last round and broke on impact is taken out of its room (kept among what was removed, to put back).
      for (const [key, room] of [...rooms])
        for (const id of room.match.broken.splice(0))
          void store.removeObject(key, id, 'spent').then((gone) => { if (gone) builders.broadcast(key); });
      // 🎒 Carried-in things left lying go home: listed where they came from again.
      for (const room of [...rooms.values()])
        for (const id of room.match.goingHome.splice(0)) {
          const was = store.uncarry(id);
          if (!was) continue;
          builders.broadcast(was.room);
          // (Brought from another host: that host lists it at home again.)
          if (was.origin.startsWith('~')) sendLink({ type: 'home', id });
          else builders.broadcast(was.origin);
        }
    }
    for (const r of stepped) r.resolve(ticksRun); // ⏱️ (the offline film's frame may be drawn now)
    if (watchWindowUntil) {
      const epoch = Date.now();
      if (epoch >= watchWindowUntil) { watchWindowUntil = 0; windowActive = null; }
      else if (epoch >= checkWindowAt) releaseWindow(epoch);
    }
    if (diagnostics.enabled) {
      tickMaxMs = Math.max(tickMaxMs, performance.now() - now);
      if (now - diagnosticStart >= 5000) {
        if (rooms.size) diagnostics.emit('server.sample', { durationMs: now - diagnosticStart,
          loopGapMaxMs, tickMaxMs, clients: wss.clients.size, builds: builders.jobs.size,
          buildIds: [...builders.jobs.keys()] });
        diagnosticStart = now;
        loopGapMaxMs = tickMaxMs = 0;
      }
    }
    ranMs = performance.now() - now;
    ranTicks = ticksRun; ranStep = stepMs; ranSend = sendMs;
  }, 4);

  return {
    server,
    startBowlEpisode,
    announceShutdown,
    // ⏱️ The room's clock for a film shot offline: stepping(true) stops wall time; peek(ms) says how many ticks a step of ms would run; step(ms) runs them and resolves with the count.
    clock: { stepping: (on) => { stepping = !!on; }, peek: (ms) => Math.floor((debt + ms * simulationRate) / (1000 / HZ)), step: (ms) => new Promise((resolve) => stepRequests.push({ ms, resolve })), rate: () => simulationRate, tick: (key) => rooms.get(key)?.match.tick ?? null },
    rooms,
    taping: () => taping,
    horde,
    ball,
    flights,
    handle,
    attach,
    store,
    geography,
    ghosts,
    tower,
    builders,
    walks,
    scores,
    cross,
    weatherCross,
    pairing,
    ready,
    async close() {
      wireKept.close();
      collections.disconnect();
      station.close();
      for (const ws of tvWss.clients) ws.terminate();
      for (const ws of probes.clients) ws.terminate();
      await new Promise(resolve => probes.close(resolve));
      await new Promise(resolve => tvWss.close(resolve));
      speech.close();
      stopWatching?.();
      for (const feed of radioFeeds.values()) closeStation(feed);
      for (const feed of new Set(radioFeeds.values())) for (const out of feed.captions?.clients || []) out.end();
      linking = false;
      race?.close();
      relay?.close();
      for (const ws of links.keys()) ws.terminate();
      builders.close();
      stopDevLog();
      clearInterval(phaseTimer);
      clearInterval(braincellTimer);
      clearInterval(timer);
      clearInterval(admitTimer);
      clearInterval(weatherTimer);
      clearInterval(crossTimer);
      clearTimeout(holidayTimer);
      clearInterval(fadeTimer);
      clearInterval(auditTimer);
      bowlAudit?.audit.stop();
      shadowLink?.close();
      for (const remove of detach) remove();
      // Capture every body before closing sockets can transfer a seat
      // to another screen or unpark an idle player.
      const savedPositions = positions.save(connections, true);
      const savedRun = handoff.save(rooms).catch(error => console.warn('[rax] scheme handoff failed', error.code || error.message));
      backups.close();
      for (const ws of wss.clients) ws.terminate();
      for (const ws of agentWss.clients) ws.terminate();
      await new Promise((resolve) => agentWss.close(resolve));
      await agentLane.saved;
      await aeselQueue.saved;
      if (engineering) await engineering.close();
      await new Promise((resolve) => wss.close(resolve));
      for (const timer of departures.values()) clearTimeout(timer);
      departures.clear();
      await new Promise((resolve) => builderWss.close(resolve));
      await Promise.all([paintStore.save(),platformStore.save(),paintWall.flush(),paintHistory.pending]);
      await store.queue;
      await geography.queue;
      await tower.queue;
      await entries.close();
      await walks.close();
      await scores.close();
      await reviews?.close();
      await tapes.close();
      await keepBall();
      await notepat.close();
      await kiosks.keep();
      await keepFlights();
      await savedPositions;
      await savedRun;
      await keepColors().catch(() => {});
      // Everything is written down: what still holds a connection (a browser's
      // keep-alive, a radio or subtitle stream) is let go, or close() waits on
      // it until rax-process.mjs gives up after eight seconds.
      if (server.listening) {
        const closed = new Promise((resolve) => server.close(resolve));
        server.closeAllConnections?.();
        await closed;
      }
    },
  };
}

if (
  process.argv[1] &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url) &&
  /server\.mjs$/.test(process.argv[1]) // (bundled into satellite.mjs, this file is not the one being run)
) {
  const app = createRaxHomeServer({
    debugClock: process.env.RAX_DEBUG_CLOCK === '1',
    // On its own (a laptop, a private server) there is no AC session to
    // sign in with: anyone is seated unless RAX_GUESTS=0.
    guests: process.env.RAX_GUESTS !== '0',
  });
  await app.ready;
  const port = Number(process.env.PORT || 8787),
    host = process.env.HOST || '127.0.0.1';
  app.server.listen(port, host, () =>
    console.log(`rax → http://${host}:${port}`),
  );
  for (const signal of ['SIGINT', 'SIGTERM'])
    process.once(signal, () => app.announceShutdown().then(() => app.close()).then(() => process.exit(0)));
}
