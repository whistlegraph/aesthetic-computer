import { ChatScroll } from './chat-scroll.mjs';
import { tiktokPanel } from './tiktok-ui.mjs';
import { liveConnect } from './live-connect.mjs';
import { streamWall, wallCounts } from './stream-wall.mjs';
import { liveChannels } from './live-channels.mjs';
import { createGibShop } from './gib-t.mjs';
import { warning as swimWarning } from './midlife.mjs';
import { commentVoice, externalChat } from './comment-voice.mjs';
import { promptLayer, promptUnavailable, turnPaper } from './prompt-layer.mjs';
import { TRAINING, WEAPONS, trainerRows, isSchemeDrone, isThreat } from './drone-training.mjs';
import { sampleSurvival } from './zombie-art.mjs';
import { FieldCalls } from './field-calls.mjs';
import { ZombieEars, zombieSound } from './zombie-voice.mjs';
import { sampleOfficePatrol, soldierStride } from './office-props.mjs';
import { ChalkTrail } from './chalk-trail.mjs';
import { activeLaunch, sprayFlight, sprayTarget } from './spray-flight.mjs';
import { sprayShape, spraySettings, bowlHeight, bowlPaintRay, bowlChalkPoint, BOWL_CHALK_REACH, SPRAY_REACH, sprayInk, canRideAndPaint, washNozzle } from './skate-bowl.mjs';
import { BowlPaint, LocalBowlPaint } from './bowl-paint.mjs';
import { bowlFocus, loadBowl, openBowl } from './bowl-stream.mjs';
import { preloadBowl } from './bowl-cache.mjs';
import { MatClock, soundMat, bounceClip, trampolineSpeaker } from './trampoline-clock.mjs';
import { Trampoline, sampleTrampoline, trampolineGeometry } from './trampoline.mjs';
import { TRAMP_BED, TRAMP_BOWL, inTrampBowl, trampFloor } from './tramp-bowl.mjs';
import { letterFor } from './tramp-alphabet.mjs';
import { trampAddress, trampTexture } from './videotramp.mjs';
import { boardType, isRideBoard } from './monowheel.mjs';
import { skateCamera, ollieGesture } from './skateboard.mjs';
import { rebuilt, cutsDone, cutsComing } from './cuts.mjs';
import { episodeGraphics, episodeAnnouncer } from './episode-hud.mjs';
import { episodeDeck, liveRadios } from './episode-deck.mjs';
import { voxArp } from './vox-arp.mjs';
import { voiceURL, voiceAhead, decodeVoice } from './vox-fetch.mjs';
import { chatSong } from './vox-song.mjs';
import { SPEECH_HOLD, joinCode, guestViewHint, mirrorViewHint, typedChatText } from './hud.mjs';
import { voxWordAt } from './vox.mjs';
import { skateRoom, skateRollEnd } from './skate-sfx.mjs';
import { droneSound } from './drone-sfx.mjs';
import { DEVICE, deviceUnfold, outsideView, scoreNote } from './device.mjs';
import { POVKITE } from './povkite.mjs';
import { sightFrame, heardBodies } from './sound-sight.mjs';
import { padCommand, setPadColour, padColour, colourOf, padNames, adoptPadColour } from './pad-colour.mjs';
import { boardObject } from './board-models.mjs';
import { nadePower, nadeArc } from './nade-throw.mjs';
import { pickupAvailable, pickupReach, platformTopRay, schemeScreenRow, schemeSwitchFor, reachesSchemeSwitch, tableNade, STAGE_CLOUD_BOTTOM } from './stage-furniture.mjs';
import { BASEMENT, DEPTH, cellarFixtures, canUseBoat, mooredBoats } from './basement.mjs';
import { edgeAt, SPAN, groundsOf, cellOf, wrap } from './park.mjs';
import { airAt, sun } from './air.mjs';
import { balloonRadii } from './balloons.mjs';
import { openingAudience } from './entry-client.mjs';
import { startRaxAudience } from './rax-audience.mjs';
import { actionShot, cameraLenses, flyover, guestHop, guestShot, guestZoom, sharedZoom, homeDroneShot, liveFollowDirector, liveGroupDirector, raisedWatches, sprayEye, tvAttractDirector, tvGuestDirector, wristDirector, zoomDirector } from './flyover.mjs';
import { PLANET } from './planet.mjs';
import { phase as skyPhase, sunTimes } from './sky.mjs';
import { bowlSunglasses, lensFor, SUNGLASSES_COST } from './sunglasses.mjs';
import { rideable, boardable, vehicleGauge, mountTarget, steppedOn, clearOfBoards } from './bike.mjs';
import { SPIN, spinRpm } from './spin.mjs';
import { ENEMIES, jawPhase, munchEnvelope } from './enemies.mjs';
import { hungFor } from './orbits.mjs';
import { bossCollider, actorRay } from './boss-shape.mjs';
import { headsCues, REEL_STOPS, HATCH_HOMES, rocketDoorCue } from './heads-round.mjs';
import { FLOWER_BUTTON, HEADS_BUTTON, atFlower, atHeads, facesStone, stoneEnabled } from './bank-stone.mjs';
import { RACK, ROCKET_BUTTON, rocketCooldown, atRack, rackApproach, saberFor, rival, duelCount, duelState, saberEvent, saberMove } from './raxette.mjs';
import { rocketReport } from './rocket-calls.mjs';
import { replayRocketBursts } from './rocket-show.mjs';
import { DuelPlayback, canPlayDuel } from './raxette-playback.mjs';
import { duelPreview } from './raxette-preview.mjs';
import { flowerMouth, flowerStage, flowerTargets, flowerWalls, isFlowerGun } from './freaky-flower.mjs';
import { cube as actorBox, watcherBox, headRadius, shotContact, bodyBounds } from './hitboxes.mjs';
import { DRONE, NAME as BOP_NAME } from './bop.mjs';
import { towerSides, storeyWindows, carWalls, lobbyWalls, inCar, clearOfCar, altitude, floorAt, listFloors, rideSeconds, rideEase, CAR_PAD, roofOf, shutTicks, storeyOf, ROOF, aloft, roofWalls, atriumRoof } from './elevator.mjs';
import { createNotepatScreen } from './notepat-screen.mjs';
import { kioskPlan, kioskSigns, KIOSK_DEEP } from './kiosks-plan.mjs';
import { createPanels, panelAxes, panelHit, fingertipHit, PANEL_REACH, BOWL_SCREEN_REACH, bowlFocusPanels, campfireTarget } from './panel.mjs';
import { poolPiece } from './pieces/pool-panel.mjs';
import { stoneIdle, stoneScreensaver } from './stone-screen.mjs';
import { oskiePiece, oskiePad, wideScreen } from './pieces/oskie-panel.mjs';
import { gameAddress, jukeboxAt, jukeboxStepAt, nextGame, rotationMs, stoneGames } from './rail-bank.mjs';
import { railArcade } from './rail-arcade.mjs';
import { driftArcade } from './drift-client.mjs';
import { noPaintDisplay } from './no-paint-client.mjs';
import { paintScreen, paintPads, paintPadAt, paintApproach, aimPaintTarget, onPaintPad, canReachPad } from './no-paint.mjs';
import { WALK, POOL_PANEL, POOL_SPEAKER, OSKIE_PANEL } from './bowl-walk.mjs';
import { HIGH_BAR, canReachBar, highBarWalls } from './high-bar.mjs';
import { barLookYaw, highBarLabel } from './high-bar-view.mjs';
import { windChimes, musicPads } from './pool-view.mjs';
import { VOICE_PANEL } from './bell-grip.mjs';
import { midiPadPiece } from './pieces/midi-pad.mjs';
import { createWalkwayPiano } from './walkway-piano.mjs';
import { GM_PROGRAM_NAMES, gmDigitSelection } from './ac/lib/notepat-programs.mjs';
import { dockPose, dockCamera, dockSwim, arcadeExitKey, peek, boxStandoff, boxMiddle, bearingFrom, glide, smooth, cursorStep, rates } from './dock.mjs';
import { PLANTERS } from './elevator.mjs'; // (the courtyard's trees, for where an eye may stand)
import * as keypad from './pieces/keypad.mjs';
import * as towerDial from './pieces/tower-dial.mjs';
import { paintRozWallpaper } from './roz-wallpaper.mjs';
import { schemeFor } from './schemes.mjs';
import { SCHEME as TIMES_SCHEME, fly, level, centre, settle, padAt, operator, joined } from './times.mjs';
import { towerAnnouncer } from './times-voice.mjs';
import { createVoice } from './voice.mjs';
import { fuseNear, fuseReady, fireworkCues } from './fireworks.mjs';
import { BARE_STAGE, COMPETITIVE, ICE_BOWL, TIMES_BOWL, iceSlab, bowlFocused, isBowl, HZ, DT, SWIM_TICKS, EVENT_TICKS, CFG, DEBUG_RATES, PROTOCOL, HORIZON, move, spawn, clamp, CHALK, playURL, ONE_ROOM, HOME_ROOM, PLAZA, PLAZA_WORD, placeFor, servedFrom, worldPlace, slabOf, slabOut, slabEdge, roofBoxes, muzzleOf, TOWER_DROP, FALL_Y, skyEntry, SKY_ENTRY_PITCH, CLOCK, BILLBOARD, STAGE, stagePractice, STAGE_SPEAKER, TOWER_DIAL, inTowerOffice, inOffice, inLab, LAB, LAB_BAYS } from './world.mjs';
import { reconcile, bowlMovement, movementCorrection, roomTimeAtTick, interpolate, tapeFrame, sampleBalloons, sampleSkateboards, sampleWaveItems, command as wireCommand, commandActive, DEVICE_REBUILD_MS, BodyTracks } from './net.mjs';
import { WireWatch, browserFamily, engineNames } from './wire.mjs';
import { Rounds } from './rounds.mjs';
import { LocalPresentation, SnapshotClock, RemoteEase, SeatClocks, HeadPresentation, predictsMovement, VolumeHud, shownCast } from './presentation.mjs';
import { trackMotion } from './hop-preview.mjs';
import { openFF1Mic } from './mic-meter.mjs';
import { createFacecam, facecamAddress, facecamCommand } from './facecam.mjs';
import { livePuppets } from './facecam-live.mjs';
import { handleColors } from './handle-style.mjs';
import { VoiceAsk, WakeListener, LiveSpeech, connectFF1Voice } from './voice-ask.mjs';
import { VoiceTape } from './voice-tape.mjs';
import { CHAT_MAX, Prompt } from './prompt.mjs';
import { objectBoxes } from './objects.mjs';
import { gripPoint } from './sights.mjs';
import { actionOrigin, actionRay, bodyBox, direction, rayBox, airSprayPoint, wallDistance, surfaceHit, wallsOf, SIDES, cityBoxes, droneSolidHit, DRONE_RESPAWN_MS, along, SCREEN, WORLD, halfOf, stepLifts, PLAIN_ROOF, seatColor } from './world.mjs';
import { createView } from './view.mjs';
import { routeRace } from './route-race-client.mjs';
import { canReroute, gameSocket } from './direct.mjs';
import { compactCommand, movementChannel } from './movement-channel.mjs';
import { Connection } from './connection.mjs';
import { radioFeedback } from './radio-field.mjs';
import { RoomRecovery } from './reconnect.mjs';
import { ClientDiagnostics } from './diagnostics-client.mjs';
import { wristVideo } from './reel-player.mjs';
import { REEL_FPS } from './reel-format.mjs';
import { cameraRecorder, spliceCameraTapes } from './camera-tape.mjs';
import { cameraMonitor } from './camera-monitor.mjs';
import { verifyAccount } from './director-account.mjs';
import { deathCuts, prepareDeathTape, postTape } from './death-reel.mjs';
import { Stalls } from './stalls.mjs';
import { profile } from './profiler.mjs';
import { showCamera, showPhase, cutAt, riseLeft, SHOW } from './death-show.mjs';
import { frameGuard, errorPanel } from './frame-guard.mjs';
import { idleSleep, livePaperPacer, APP_PAPER_FPS, BACKGROUND_PAPER_FPS } from './idle-sleep.mjs';
import { accountToken, accountExpected, askAccount, promptAccount, takeHandleRequest, warmSignIn, sameOriginHost } from './account.mjs';
import { immersive, wristOf, pokerOf, SLATE_LIFT, SLATE_REACH, handsPacked, handsValid, handsUnpacked, tableEye, fistOf, grabStart, grabStep, turnHeadset, handAim, headPacked, headValid, tapStep } from './immersive.mjs';
import { BUTTON, readGamepads, Controller, neutralPad, LOOK, TURN_RIM, TURN_BOOST, TURN_RAMP, HOLD_MS, TRIGGER_BREAK, TRIGGER_RESET, trigger, holdTap } from './controller.mjs';
import { droneAxes } from '../system/public/aesthetic.computer/lib/drone-controls.mjs';
import { createBuilds } from './build-line.mjs';
import { moveFreecam, peerWarpPose, PeerWarpHint, FLOOR } from './freecam.mjs';
import { bowlMirror, GLASS_STANDS } from './glass.mjs';
import { createAgentSurface } from './agent.mjs';
import { createAgentFlight } from './agent-flight.mjs';
import { ORIGIN, fromWord as cubeFromWord, key as cubeKey, word as cubeWord, full as cubeFull, fromKey as cubeFromKey, middle as cubeMiddle, PER } from './lattice.mjs';
import { Radial, ringGeometry } from './radial.mjs';
import { iphoneDisplay } from './ac/lib/iphone-display.mjs';
import { TouchPad, touchProfile, moveZone, stickHome, TAP_PX, TOUCH_LOOK_GAIN, playButtons, touchButtons, tapSteer, tapTurn, tapAngles } from './touch.mjs';
import { gyroLook } from './gyro.mjs';
import { Sfx, SpatialTones, obbyTones, wristStations, wristBlipHz, radioPreview, fallDepth, edgeProximity } from './sfx.mjs';
import { MouseSound } from './mouse-sound.mjs'; // 🖱️ the mouse heard: looking, clicks, drags, and what the cursor or aim comes onto (window.raxMouseSounds = false: off)
import { kick } from './rumble.mjs';
import { trickResult, TRICK_END_MS } from './trick-hud.mjs';
import { flutterLevel } from './wings.mjs';
import { PHONES, easeLoud, phonesLink } from './phones.mjs';
import { ballCalls, loadCall } from './ball-calls.mjs';
import { handleAlert } from './handle-alert.mjs';
import { trickVoice } from './trick-voice.mjs';
import { prepareReleaseVoice } from './release-voice.mjs';
import { ReleaseFollower, RejoinStatus, WorldCues, reloadInOutage } from './release-follow.mjs';
import { releaseNotice as initialNotice } from './release-notice.mjs';
import { signalStrength, signalStep, signalCut, reconnectNotice } from './no-signal.mjs';
import { createPairDesk, ff1Player, ff1Artwork, secondPlayer, localSeat, leaveSplit, splitFlight, splitLanded, tvWindow, splitActive, updateSplit, playerPads, padBrowser, playerLocal as localStorage, playerSession as sessionStorage } from './pair-desk.mjs';
import { createPairVoice } from './pair-voice.mjs';
import { pickGoreSounds } from './gore.mjs';
// 🐌 KidLisp is some thirty modules deep (its runtime and AC's graphics): it
// was fetched before the room could start at all, about 0.4 s of the way in
// on a cold cache (measured 2026-11-19). Now it comes when the first screen
// or wall asks for a program, and the room is up before it.
const kidlispWall = (...given) => import('./kidlisp-wall.mjs').then((m) => m.kidlispWall(...given));
import { MAX_FOCUS_ZOOM, screenRows, carryPixels } from './screen-lod.mjs';
import { tapeDots, tapePlan, wristPiece, wristPointer, wristApps, wristRadioRows, wristXYZ, wristTheme } from './wrist.mjs';
import { weatherAt, holidayWeather, iceWeather } from './weather.mjs';
import { GEYSER } from './geyser.mjs';
import { SNOW, HAND, onSnow } from './snowball.mjs';
import { RibbonShape } from './ribbons.mjs';
import { Shades } from './ghosts.mjs';
import { acWindows } from './ac-window.mjs'; // 🪟 whole AC pages on world panels
import { contactLevelAt, feetWet } from './water-motion.mjs';
import { surfAt, waterSurface, bowlBuildHeight, voyage, tide, matCountdown } from './bowl-ship.mjs';
import { nearbyRemote, unpackCar, driveCar, rcHandset } from './rc-cars.mjs';
import { unpackCat, nearCat, MOOD } from './raxbear.mjs';
import { DIVE_ROOM, waterLevelIn, immersion } from './dive.mjs'; // 🤿 the cliff over deep water
import { JUNGLE, JUNGLE_ROOM, inHole, catBox, isCat } from './jungle.mjs';
import { jungleSound } from './jungle-art.mjs';
import { fieldDoors, fieldDoor, facingField } from './battlefield-stones.mjs';
import { DRAWING_STONE, atDrawingStone } from './fungus-stone.mjs'; // ✏️ the picture stone in the bowl that leads to it
import { cameraRoom, trailLead, trailShot } from './trail-cam.mjs'; // 🎥
import { JUNGLE_STONE, atJungleStone } from './jungle-door.mjs';
import { aimsHome, homeWindow, portalCommand, portalYaw, portalTurn, STEP_IN_MS, STEP_OUT_MS, windowById } from './bowl-windows.mjs';
import { GIB_ROOM, FOUNDRY, SILT, partition, crossing as partitionCrossing } from './partitions.mjs';
import { BERETTA, berettaId } from './beretta.mjs';
import { BLACKOUT, REVOLVER, revolverId, sidearmOf, battlefield, fieldCommand, fieldWord, zombieField, FOUNDRY_MAT } from './battlefields.mjs';
import { laklokFeed } from './laklok-marquee.mjs';
import { partitionChat } from './partition-chat.mjs'; // 💬 a partition's chat, joined to one of AC's
import { atServe, SERVE } from './bowl-soccer.mjs';
import { BowlPlayback, canPlayFlight, visibleBall } from './raxball-playback.mjs';
import { trackBall, trackStride } from './raxball-preview.mjs';
import { atObby, obbyWalls, stonesFor, stoneAt, wingPrize, torchPrize, OBBY_BUTTON, FIRE_BUTTON } from './obby.mjs';
import { PadPlayback } from './obby-playback.mjs';
import { BallClock, ballAt, DISPENSER_WALL } from './ball.mjs';
import { beatAt } from './object-language.mjs';
let farShots = []; // 🌐 rounds in the rooms around (beyond)
const rounds = new Rounds(); // 🔫 Rounds in flight, flown on between snapshots and fired at once (rounds.mjs).

// ⏱️ How long the way in takes, once: when this module ran, when the view
// was ready, the first connect, the socket open, the welcome, the seat and
// the first frame, in ms since the page began (window.raxBoot; one line in
// the console and the connection's log when the seat is had). Each time the
// paper is put away, how long until the body is there is logged too.
const boot = {};
const bootMark = (name) => { if (!(name in boot)) boot[name] = Math.round(performance.now()); };
try { window.raxBoot = boot; } catch {}
bootMark('module');
let cachedBowl = preloadBowl();
// 🍎 Standing alone in AC's native app (no prompt page around it), rax says it
// is alive and then that it is there, as AC's own boot does. The app watches
// every page it loads for that word and loads the page again if 25 seconds
// pass without it: until 2026-11-20 rax never said it, so the app took a rax
// opened on its own for a page that had hung and loaded it again and again,
// and whoever was in it froze and was set down afresh each time.
const tellApp = (type, body) => { try { if (window.parent === window) window.webkit?.messageHandlers?.iOSApp?.postMessage(JSON.stringify({ type, body })); } catch {} };
let appTold = false;
tellApp('boot:heartbeat');
// A pulse from here on says this thread still answers, and nothing else: the
// app loads the page again only when it stops. A room slow to let us in, or
// a picture gone quiet, is not a hung page.
setInterval(() => tellApp('boot:heartbeat'), 8000);
const stalls = new Stalls({ send: (m) => send(m), audio: () => sfx.health, snow: () => canvas.raxStats?.snow?.report() });
// 📡 How each lane brings the room (wire.mjs): the ` panel's wire rows, and a row to the server every five seconds.
const wire = new WireWatch();
// 🙈 (A hidden page's messages are held back by the browser: none of them is measured, and the tally starts again when it is seen. wire.mjs rest.)
document.addEventListener('visibilitychange', () => {
  wire.rest();
  ws?.raxRoute?.reset();
});
// 🚪 Why this page's last connection ended, said once on the first wire row of the next (wire.mjs WIRE_ENDS): a fixed word, kept over a reload.
// A page that rejoins every quarter of a minute, or twice for one release, is then read off /wire and not guessed at.
let endedWas = (() => { try { const was = sessionStorage.getItem('rax-ended'); sessionStorage.removeItem('rax-ended'); return was; } catch { return null; } })(), leavingFor = null;
addEventListener('pagehide', () => { try { sessionStorage.setItem('rax-ended', leavingFor || 'reload'); } catch {} });
let wireFrameAt = null, wireWork = 0;
const view = await createView(document.getElementById('game'), () => stalls.submitted(), (hits, length, dt) => sfx.rainHits(hits, length, dt));
bootMark('view');
const chalkTrail = new ChalkTrail();
const canvas = view.canvas,
  keys = new Set();
const gibShop = createGibShop({
  localOnly:window.raxSteam===true, join:requestHandle,
  handheld:()=>handheld,
  sound:(cue,index)=>{
    if(cue==='move') sfx.ringMove(index);
    else if(cue==='back') sfx.ringBack();
    else if(cue==='error') sfx.refuse();
    else if(cue==='open') sfx.ringOpen();
    else sfx.ringPick(({size:1,zoom:2,checkout:3,ready:5})[cue]);
  },
  canvas, send:message=>send({...message,in:room}), release:()=>releaseInput(), resume:()=>void capture(), useControls,
});
const query = new URLSearchParams(location.search);
const consoleMode = query.has('console') ? query.get('console') !== '0' : (window.raxConsole ?? ff1Player);
// 🏷️ A room is asked for the way AC asks for anything: a word after `~`
// (rax.ac/~studio, as aesthetic.computer/rax~studio). `?room=` is still read
// (the prompt's paper loads the page that way) but never written.
// 🧊 A cube of the lattice is asked for by its numbers (rax.ac/~1,0,-2, ~2:0,0,0: lattice.mjs) and becomes its room key.
const COARSE = !!globalThis.matchMedia?.('(pointer: coarse)').matches; // 📱 a finger, not a mouse
const askedRoom = decodeURIComponent(location.pathname).match(/\/~([a-z0-9:,-]{1,40})$/)?.[1] || query.get('room');
// The address lands at a screen in Origin. Keep the same room and seat.
let visitJukebox = askedRoom==='jukebox';
let visitTitle = visitJukebox ? jukeboxAt(Date.now()) : askedRoom;
let automaticCart=visitTitle==='drift-carts';
// These addresses approach a stone with ordinary movement. The player
// still has to press it. The shorter jungle and fungushead addresses
// continue to go directly into their rooms.
const bankStones = new Map([
  ['rocket-fight','rocket'], ['raxette','saber'], ['raxball','soccer'],
  ['obby','obby'], ['sad-campfire','campfire'], ['flower','flower'], ['flying-heads','flying-heads'],
  ['jungle-door','jungle'], ['fungushead-door','drawing'],
  ...fieldDoors.map(({id})=>[id+'-door',id]),
  ['foundry-door','foundry-zombies'], ['silt-door','silt-zombies'], // (links from when the duels had stones)
]);
const rackVisit = word => bankStones.get(word?.startsWith?.(COMPETITIVE+':') ? word.slice(COMPETITIVE.length+1) : word);
const stoneSites = {...Object.fromEntries(fieldDoors.map(d=>[d.id,d.site])),
  rocket:ROCKET_BUTTON, saber:RACK, soccer:SERVE, obby:OBBY_BUTTON, campfire:FIRE_BUTTON,
  flower:FLOWER_BUTTON, 'flying-heads':HEADS_BUTTON, jungle:JUNGLE_STONE, drawing:DRAWING_STONE};
const doorReach = {jungle:atJungleStone, drawing:atDrawingStone,
  ...Object.fromEntries(fieldDoors.map(d=>[d.id,d.near]))};
const stoneTarget = stone => stone==='rocket' || stone==='saber' ? stone+'-rack' : stone==='flying-heads' ? 'heads-stone' : stone+'-stone';
function stoneApproach(seat, stone) {
  if (stone==='rocket' || stone==='saber') return rackApproach(seat,stone);
  const {x,z} = stoneSites[stone], r = Math.hypot(x,z);
  // Leave room to drift in the current when approaching an east-bank door.
  const door=windowById(stone);
  const k=1-(door ? 2.3 : 2.5)/r, side=(seat%2 ? -1 : 1)*(door ? .08 : .75)/r;
  return {x:x*k+side*z, z:z*k-side*x};
}
const paintAddress = 'nopaint';
let visitPaint = askedRoom === paintAddress;
let visitGarden = gameAddress(visitTitle), visitRack = rackVisit(askedRoom);
const practiceAddress = word => word==='rc' || word==='highbar' || word==='trampbowl' ? word : null;
let visitPractice = practiceAddress(askedRoom);
let visitFacecam = facecamAddress(askedRoom);
const visitTramp = trampAddress(askedRoom);
if (visitTramp) view.tramp.select(visitTramp);
const requestedRoom = visitGarden || visitRack || visitPractice || visitPaint || visitFacecam || visitTramp ? STAGE : cubeFromWord(askedRoom) ? cubeKey(cubeFromWord(askedRoom)) : askedRoom;
// 🏷️ What this browser kept under the world's old name (dool, until
// 2026-11-18) comes along: who you are, where you live, where you stood.
try {
  for (const key of ['owner', 'home', 'place', 'world', 'tower-top', 'boom', 'blur']) {
    const was = localStorage.getItem(`dool-${key}`);
    if (was !== null && localStorage.getItem(`rax-${key}`) === null) localStorage.setItem(`rax-${key}`, was);
  }
} catch {}
// 🎯 Hosted under the AC prompt (lib/rax-sheet.mjs on aesthetic.computer):
// the paper over this frame drops on a tap and rises on Escape, Back or a tap
// on the corner block. Behind the curtain the world keeps drawing, bare of
// its HUD. A cold preview is silent. Returning keeps the seat and sound.
const hosted = query.get('embed') === 'prompt' && window.parent !== window;
const nativePane = !!(window.acElectron || query.has('desktop') || window.webkit?.messageHandlers || /\bElectron\//.test(navigator.userAgent));
const appPaper = nativePane || (hosted && !!(sameOriginHost()?.acElectron || sameOriginHost()?.webkit?.messageHandlers?.iOSApp));
// 🫥 Under the prompt's paper the world is not shown until the prompt has said where its pixels are. Before that it does not know it lies under a paper, and its first frame was the open world from orbit, brighter than the parked one: a flash over the whole prompt as it loaded (2026-11-29). The canvas comes up two frames after the grid, or after three seconds if no grid comes.
let gridAwaited = hosted;
const showWorld = () => { if (!gridAwaited) return; gridAwaited = false; requestAnimationFrame(() => requestAnimationFrame(() => { view.canvas.style.visibility = ''; })); };
if (hosted) { view.canvas.style.visibility = 'hidden'; setTimeout(showWorld, 3000); }
let sheetOpen = !hosted, blueprint = false;
let enteredRax = sheetOpen;
let revealTrip = null;
let chartClip = '';
const listeningToWorld = () => sheetOpen || (blueprint && !away);
let touchBeforeCursor = false;
let freeCursor = false;
let lockGlide = null, sightGlide = null; // 🎯 a double click's ease onto the sight, and where the sight is drawn meanwhile
let sightX = 0.5, sightY = 0.5, sightDrag = null, sightClick = false, lastSightTap = null;
// 🎯 (2026-12-03, @jeffrey: "when in mouse / click to look mode … when hovering the double tappable cursor it has special graphics, and clicking it once fires, and clicking it twice locks in … so its all about dragging or double tapping that cursor with proper labeling there").
// Draw the unlocked pointer on the page so macOS key repeats cannot hide a stationary cursor.
const pagePointer = Object.assign(document.createElement('img'), { src: './precise.svg', alt: '' });
const gameLabel = canvas.getAttribute('aria-label');
const playLabel = window.raxSteam ? gameLabel
  .replace('Escape returns to the prompt', 'Escape opens the game menu')
  .replace('return to the prompt', 'open the game menu') : gameLabel;
const localLabel = gameLabel.replace('Escape returns to the prompt', 'Escape releases the mouse')
  .replace('Tap the upper-left rax label to return to the prompt.', '');
const kiteLabel = ' You start in third person with the Pocket POVkite. Scroll up or spread two fingers on the right for first person. Scroll down or pinch to fly it again. On a controller, hold Y and move the left stick up or down.';
const trialLabel = 'Rax guest. WASD moves, mouse aims and Space jumps.' + kiteLabel + ' K toggles the local face puppet. On touch, drag the left stick to move and swipe right of it to look. Jump to bop other players. Both players need handles to score. Play the Whistlegraph obby, or press H or tap Get a handle for items and other games.';
const guestLabels = {
  nopaint: 'Watching No Paint. Select or scan the QR code to sign in and paint. Click the world, press V or tap Y to step back.',
  title: 'Rax gold eye. Scan the code under raX to log in.',
  play: 'Rax gold eye. Tap Start to play as a guest or scan the code under raX to log in.',
  trial: 'Rax guest. Move with the left stick, look with the right stick and jump with A. You start in third person with the Pocket POVkite. Hold Y and move the left stick up for first person or down to fly the kite again. Hold Back and Start together for 1.5 seconds to return to the gold eye.',
  watch: 'Rax gold eye. Tap the gold eye, tap or click the world, press V, or tap Y on a controller to change view. Pinch to zoom. Tap the upper-left corner, press Escape or hold Start to ' + (window.raxSteam ? 'open the game menu.' : 'return to Prompt.'),
};
pagePointer.setAttribute('aria-hidden', 'true');
Object.assign(pagePointer.style, { position: 'fixed', left: '0', top: '0', width: '24px', height: '24px', pointerEvents: 'none', zIndex: '4', display: 'none' });
document.body.appendChild(pagePointer);
tellApp('cursor:hidden', true);
window.addEventListener('pageshow', e => { if (e.persisted) tellApp('cursor:hidden', true); });
window.addEventListener('pagehide', () => tellApp('cursor:hidden', false));
let pointerAt = null, pagePointerOn = false, pointerCentered = false, guestClick = null;
function tendPagePointer(painting = false, watching = false) {
  const badge = !watching && !sightDrag && !!mouseAt && !locked() && view.pairHit(mouseAt.x, mouseAt.y);
  const mouse = pointerSource === 'mouse' && !!pointerAt;
  // A spectator on glass taps anywhere. Only draw an actual mouse or
  // trackpad pointer there, including before the first touch.
  // Leave the shared picture unobstructed until a spectator moves the mouse.
  const centered = watching && !mouse && !COARSE && pointerSource !== 'touch' && mirroredScreen?.face !== paintWall.panel;
  const swimming = gibShop.open || (player?.midlife && player.midlife.phase !== 'hall');
  const on = !swimming && !painting && sheetOpen && !locked() && !document.hidden && (mouse || centered) && !badge;
  const cursor = badge ? 'pointer' : on || painting ? 'none' : '';
  if (canvas.style.cursor !== cursor) canvas.style.setProperty('cursor', cursor, cursor ? 'important' : '');
  if (on === pagePointerOn && centered === pointerCentered) return;
  pagePointerOn = on;
  pointerCentered = centered;
  if (on) positionPagePointer();
  pagePointer.style.display = on ? 'block' : 'none';
}
function positionPagePointer() {
  pagePointer.style.transform = pointerCentered
    ? 'translate(calc(50vw - 12px), calc(50vh - 12px))'
    : `translate(${pointerAt.x - 12}px, ${pointerAt.y - 12}px)`;
}
canvas.addEventListener('pointermove', e => {
  if (e.pointerType !== 'mouse' && !(e.pointerType === 'pen' && !handheld)) return;
  if (guestClick && Math.hypot(e.clientX - guestClick.x, e.clientY - guestClick.y) > TAP_PX) guestClick = null;
  if (!pointerAt || pointerAt.x !== e.clientX || pointerAt.y !== e.clientY || e.movementX || e.movementY) useControls('mouse');
  pointerAt = { x: e.clientX, y: e.clientY };
  if (pagePointerOn) positionPagePointer();
}, { passive: true });
function overSight(sight, x, y) {
  return sight && Math.hypot(x - sight.x, y - sight.y) <= 15;
}
function freeSight() {
  if (watchOnly || pointerSource === 'pad' || !freeCursor || canSpray() || !sheetOpen || typing() || down || downed() || radial.open || chalkMode ||
      deckOut() || dock || replay || fixedCamera() || !snapshot || !canvas.clientWidth) return null;
  return { x: sightX * canvas.clientWidth, y: sightY * canvas.clientHeight };
}
function setFreeCursor(on, { quiet = false } = {}) {
  if (freeCursor === on) return;
  freeCursor = on;
  sightX = sightY = 0.5; sightDrag = null; sightClick = false; lastSightTap = null;
  document.documentElement.classList.toggle('free-cursor', on);
  if (on) {
    touchBeforeCursor = touch.active;
    touch.active = true;
    keyboardMode = false;
    mouseFiring = aimMouse = false;
    releaseInput();
    if (!quiet) { escFlash = { color: 0xffe066, at: performance.now() }; sfx.escStep(1); } // (a landing is not a step of Escape: no flash, no note)
  } else {
    touch.active = touchBeforeCursor;
    touch.reset();
    tapWalk = tapShot = null;
  }
}
// (A prompt page loaded before the rename to rax listens for the old names
// until it reloads, so each message goes up under both.)
const toHost = (message) => {
  if (!hosted) return;
  window.parent.postMessage(message, location.origin);
  window.parent.postMessage({ ...message, type: message.type.replace(/^rax:/, 'dool:') }, location.origin);
};
// ⎋ The step of Escape just taken, { color, at }: the view flashes the screen border.
let escFlash = null;
function leave(words = null) { // (`words`: what the prompt opens with)
  if (!sheetOpen || blueprint) return;
  if (secondPlayer) return leaveSplit('https://aesthetic.computer/prompt?density=' + view.densityNow()); // (🔬 at the one density: rax/prompt-layer.mjs)
  if (hosted) toHost({ type:'rax:sheet:leave', ...(words && { words }) });
  else paper.show(true, words);
}
// Escape backs out of a world screen first. Keep the return flight
// inside Rax even if the same press also releases pointer lock.
function leaveScreen() {
  if (player?.rcDrive || performance.now()<rcEscUntil) {
    if (player?.rcDrive) pressRemote('back');
    return true;
  }
  if (!dock) return false;
  if (dock.way > 0) {
    pointScreen('lift');
    pressLock();
  }
  return true;
}
// Keep the device code off the world canvas, replays, agent API and chat log.
const loginDialog = document.querySelector('#codex-login');
let loginGesture = 0, loginExpiry;
function clearLogin() {
  loginGesture = 0;
  clearTimeout(loginExpiry);
  if (!loginDialog?.open) return;
  loginDialog.querySelector('code').textContent = '';
  loginDialog.close();
}
function showLogin(code) {
  if (!loginDialog || !sheetOpen) return;
  const auto = loginGesture > performance.now() && navigator.userActivation?.isActive;
  clearLogin();
  const url = loginDialog.querySelector('a').href;
  const label = loginDialog.querySelector('code');
  const [copy, close] = loginDialog.querySelectorAll('button');
  label.textContent = code;
  copy.textContent = 'Copy code';
  copy.onclick = async () => {
    try {
      await navigator.clipboard.writeText(label.textContent);
      copy.textContent = 'Copied';
    } catch {
      window.getSelection()?.selectAllChildren(label);
      copy.textContent = 'Select & copy';
    }
  };
  close.onclick = clearLogin;
  const qr = loginDialog.querySelector('canvas'), cells = joinCode(url);
  if (cells) {
    qr.width = qr.height = (cells.length + 8) * 4;
    const ctx = qr.getContext('2d');
    ctx.fillStyle = 'white';
    ctx.fillRect(0, 0, qr.width, qr.height);
    ctx.fillStyle = 'black';
    cells.forEach((row, y) => row.forEach((dark, x) => {
      if (dark) ctx.fillRect(16 + x * 4, 16 + y * 4, 4, 4);
    }));
  } else qr.style.display = 'none';
  releaseInput();
  if (locked()) document.exitPointerLock();
  loginDialog.showModal();
  loginExpiry = setTimeout(clearLogin, 15 * 60000);
  if (auto) window.open(url, '_blank', 'noopener,noreferrer');
}
loginDialog?.addEventListener('cancel', clearLogin);
window.addEventListener('pagehide', clearLogin);
window.addEventListener('keydown', e => {
  if (loginDialog?.open) {
    e.stopImmediatePropagation();
    if (e.key === 'Escape') { e.preventDefault(); clearLogin(); }
    return;
  }
  if (gibShop.key(e)) return;
  if (handleCue.opening && !e.metaKey && !e.ctrlKey && !e.altKey) {
    if (e.key === 'Escape') handleCue.clear();
    e.stopImmediatePropagation();
    e.preventDefault();
    return;
  }
  if (e.code === 'KeyH' && !handleButton.hidden && !typing() && !e.repeat && !e.altKey && !e.ctrlKey && !e.metaKey) {
    e.stopImmediatePropagation();
    e.preventDefault();
    handleButton.click();
    return;
  }
  if ((e.target === steamLink || e.target === steamSwitch || e.target === handleButton || e.target === facecamButton) &&
      (e.code === 'Enter' || e.code === 'NumpadEnter' || e.code === 'Space')) {
    e.stopImmediatePropagation();
    return;
  }
  if (!sheetOpen || inHeadset || (e.code !== 'Escape' && e.key !== 'Escape')) return;
  e.preventDefault();
  e.stopImmediatePropagation();
  if (!e.repeat) {
    if (leaveScreen()) return;
    if (window.raxSteam && prompt.open) {
      prompt.key(e);
      radial.close();
      releaseInput();
      return;
    }
    agentFlight.key('Escape');
    if (chat.open && !liftLine) clearSayDraft();
    leave();
  }
}, true);
// 🌍 rax is one persistent world: you come back where you last stood. This
// browser remembers the place so the right room is up before the socket is;
// the server, which keeps where every handle rests, has the last word. A
// `room` in the address wins, and so does anywhere travelled to since.
// (`home` is the handle's floor of the tower.)
let home = null, lastPlace = null;
try {
  const kept = localStorage.getItem('rax-place');
  if (kept && /^[a-z0-9-]{1,32}$/.test(kept)) lastPlace = kept;
} catch {}
try {
  const kept = JSON.parse(localStorage.getItem('rax-home') || 'null');
  if (kept && /^[a-z0-9-]{1,32}$/.test(kept.room)) home = { room: kept.room, floor: kept.floor };
} catch {}
let roamed = !!requestedRoom;
let addressVisit = null;
// (🏠 One room, world.mjs ONE_ROOM: any place in the world is the one room; a game or a named room is still itself.)
let room = placeFor(
  requestedRoom && /^[a-z0-9-]{1,32}$/.test(requestedRoom)
    ? requestedRoom
    : ONE_ROOM ? HOME_ROOM : (accountExpected() && lastPlace) || 'lobby');
let park = null, passage = null, walkAt = 0, walkEdge = null; // walkEdge: the side last walked off
const BACK = { east: 'west', west: 'east', north: 'south', south: 'north' };
// 🚶 The body between two rooms: where the passage sets it down, shown until
// the new room seats it (a moment; twenty seconds at most), so the eye never
// leaves the head for the watcher's camera.
let held = null;
// 🫧 The walk over a seam now under way, and when the last one ended: how
// long the body was between two rooms goes in the connection's log.
let crossing = null, crossedFrom = null, crossedAt = -Infinity;
// ⚽ The park's ball as last heard, in this room's metres, and when.
let balls = [];
const bowlPlayback = new BowlPlayback();
let ballPreview = null, ballStride = null;
// A correction can arrive before a full snapshot, including the end
// of a round. Use it for live controls without rewriting replay history.
let bowlCorrection;
function liveBowl() {
  return snapshot && bowlCorrection?.tick > snapshot.tick ? bowlCorrection : snapshot;
}
const focusedBowl = () => isBowl(room) && bowlFocused(liveBowl()?.bowlMode);
// ❄️ In the holiday bowl an empty hand makes snowballs (snowball.mjs): use on the snow makes one, use held draws it back, let go throws it.
const snowReady = () => focusedBowl() === 'holiday' && emptyHandsOnFoot() && !player.skyEntry && !player.midlife && !player.seaTicks && !player.highBar;
const snowHandOf = () => (seat >= 0 && snapshot?.snow?.hands?.[seat]) || null;
// The room says what the hand is doing. Its own changes are heard here.
let snowHandWas = 0, snowJoined = false;
function hearSnowHand() {
  const phase = snowHandOf()?.[0] || 0, was = snowHandWas;
  snowHandWas = phase;
  if (focusedBowl() !== 'holiday' || seat < 0) { snowJoined = false; return; }
  if (!snowJoined) {
    snowJoined = true;
    streakNote = {text:"you're in the snowball fight!", until:performance.now()+4500, color:0xdff0ff};
  }
  if (!sfx.ready || phase === was) return;
  if (was === HAND.pack && phase === HAND.hold) { sfx.voice(660, .09, {type:'sine', volume:.05}); sfx.voice(990, .16, {type:'sine', volume:.045, at:.07}); }
  if (phase === HAND.pull) sfx.noise(.6, {from:260, to:1500, volume:.02});
}
function snowNote(event) {
  if (seat < 0) return;
  const name = i => { const m = members.find(m => m.seat === i); return m?.handle ? '@' + m.handle : m?.name || 'someone'; };
  const note = (text, color, ms = 1600) => { streakNote = {text, until:performance.now()+ms, color}; };
  if (event.type === 'snowwin') note(event.seat === seat ? 'You win the snowball fight!' : name(event.seat) + ' wins the snowball fight!', 0xffe066, 5000);
  else if (event.score >= SNOW.goal) return;
  else if (event.attacker === seat && event.cat) note('You hit Raxbear!', 0xffb0d0);
  else if (event.attacker === seat && event.seat !== undefined) note((event.head ? 'Head! +2' : 'Hit! +1') + (event.score ? ' - ' + event.score + ' of ' + SNOW.goal : ''), 0xdff0ff);
  else if (event.seat === seat) note(name(event.attacker) + ' got you', 0xffb0a8);
}
const highBarOpen = () => room===STAGE && BARE_STAGE && PLAIN_ROOF && snapshot?.stageScheme==='practice' && !liveBowl()?.bowlScheme && !onIce();
let paintPoint; // Where the last aim met the No Paint glass, for its hand.
function pointedPaint(x,y) {
  // A tap lands where it was made. A jumper can also use the button underfoot.
  const aim=x==null ? view.aimForward() : view.aimRay(x,y), at={};
  paintPoint=null;
  const pad=aimPaintTarget(view.aimOrigin(),aim,at) ||
    (x==null && player.onGround && aim &&
      (paintScreen.x-player.x)*aim.x+(paintScreen.z-player.z)*aim.z>0 &&
      paintPads.find(p=>onPaintPad(p,player.x,player.z)));
  if (pad && at.x!==undefined) paintPoint=at;
  if (pad) return paintWall.panel.cover || pad===paintScreen || !canReachPad(player,pad) ? paintScreen : pad;
}
function approachPaint() {
  agentSurface.api.look(paintScreen.id);
  const now=performance.now();
  tapWalk={...paintApproach(seat,innerHeight>innerWidth),y:0,paint:true,until:now+15000,
    last:{x:player.x,z:player.z},stuckAt:now};
}
function choosePaint(pad) {
  if (focusedBowl() || !pad || seat<0 || !canReachPad(player,pad) || !practiceHere() || liveBowl()?.bowlScheme ||
      paintWall.panel.hidden || holding() || watchOnly || down || replay || deathShow || typing() ||
      deckOut() || radial.open || chalkMode || snapshot?.duel?.holders.includes(seat)) return;
  if (remindGuest('paint')) return;
  const input=paintWall.input();
  if (input && send({type:'no-paint-press',in:room,action:pad.action,...input,
      bowlTurn:liveBowl()?.bowlTurn || 0, ...(movementEpoch && {epoch:movementEpoch})})) {
    tapWalk=tapShot=null;
    if (!sfx.ready) void sfx.wake();
  }
}
function pointPaintChoice(index) {
  const {x,y,w,h}=paintPads[index].box;
  dock.cursor={x:x+w/2,y:y+h/2};
}
function paintShortcut(index) {
  pointPaintChoice(index);
  choosePaint(paintPads[index]);
}
function paintAct({event}) {
  if (event.device==='remote') return;
  if (event.is('touch')) {
    if (dock && (dock.way<0 || dock.face!==paintWall.panel)) return;
    const pad=paintPadAt(event.x,event.y);
    if (pad) choosePaint(pad);
    else if (!dock) selectTarget('panel:'+paintScreen.id);
    return;
  }
  if (!event.is('keyboard:down') || event.repeat || event.alt || dock?.face!==paintWall.panel) return;
  switch (event.code) {
    case 'ArrowLeft': case 'KeyA': return pointPaintChoice(0);
    case 'ArrowRight': case 'KeyD': return pointPaintChoice(1);
    case 'KeyN': return paintShortcut(0);
    case 'KeyP': return paintShortcut(1);
    case 'Enter': case 'NumpadEnter': case 'Space': case 'KeyF': case 'KeyE':
      choosePaint(paintPadAt(dock.cursor.x,dock.cursor.y));
  }
}
const facingStone = stone => facesStone(player,stone,view.aimForward());
let readyStone = null, flashlightOn = true, fieldCalls=null;
let zombieEars=null; // (zombie-voice.mjs)
function wakeStone(stone) {
  const hot = !dock && panels.hot?.panel;
  const screen = hot && (hot.jukebox || hot.id === 'pool-panel') ? 'screen:' + hot.id : null;
  const next = stone?.startsWith('paint-') ? 'no-paint' : stone || screen;
  if (next && next !== readyStone && sfx.ready) {
    sfx.ringMove(4);
    sfx.voice(880,.09,{volume:.01,type:'sine',at:.04});
  }
  readyStone = next;
}
function wallStone(x,y) {
  if (seat < 0 || windowStep || !player?.alive || player.remote!=null || typing() || dock || deckOut() ||
      radial.open || chalkMode || down || replay || deathShow) return null;
  const home=homeWindow(room);
  if (home) return aimsHome(player,home,x==null ? view.aimForward() : view.aimRay(x,y)) ? home.id : null;
  if (!practiceHere()) return null;
  const active = liveBowl()?.bowlScheme;
  // A trip changes only this player's room. The bowl's games stay put.
  if (BARE_STAGE && room===STAGE && snapshot?.stageScheme==='practice' && focusedBowl() !== 'holiday' && !onIce() &&
      !panels.hot?.panel && !snapshot.duel?.holders.includes(seat)) {
    const target=facingField(player,x==null ? view.aimForward() : view.aimRay(x,y));
    if (target) return target;
  }
  if (focusedBowl()) return null;
  if (BARE_STAGE && snapshot?.stageScheme === 'practice') {
    if (snapshot.duel?.holders.includes(seat)) return null;
    if (room === STAGE && !active && !paintWall.panel.hidden && !holding()) {
      const pad=pointedPaint(x,y);
      if (pad) return pad.id;
    }
    if (stoneEnabled(active, 'saber') && !holding() && snapshot.duel?.startedAt == null && atRack(player) && facingStone(RACK)) return 'saber';
    if (stoneEnabled(active, 'rocket') && !holding() && snapshot.duel?.startedAt == null && atRack(player,ROCKET_BUTTON) && facingStone(ROCKET_BUTTON)) return 'rocket';
    if (room === STAGE && !holding() && torchPrize(snapshot.items || [],player)) return 'torch';
    if (room === STAGE && wingPrize(snapshot.items || [],player)) return 'wings';
    if (!active && !holding() && atHeads(player) && facingStone(HEADS_BUTTON)) return 'flying-heads';
    if (room === STAGE && !fromJungle && atJungleStone(player) && facingStone(JUNGLE_STONE)) return 'jungle'; // 🚪
    if (room === STAGE && atDrawingStone(player) && facingStone(DRAWING_STONE)) return 'drawing'; // ✏️
    if (!active && !snapshot.obby && atObby(player,'fire') && facingStone(FIRE_BUTTON)) return campfireTarget(aimedDisplay());
    if (!active && !snapshot.obby && atObby(player) && facingStone(OBBY_BUTTON) && !snapshot.items?.some(it=>it.loot==='obby' && it.popAt!=null)) return 'obby';
    if (stoneEnabled(active, 'flower') && !holding() && (!snapshot.flower || flowerStage(snapshot.flower) !== 'down') && atFlower(player) && facingStone(FLOWER_BUTTON)) return 'flower';
  }
  if (!active && balls[0]?.panels?.phase === 'ready' && atServe(player) && facingStone(SERVE)) return 'soccer';
  return null;
}
function doorAt(stone) {
  const w=windowById(stone);
  if (!w) return null;
  const back=room===w.to;
  return {stone,label:back ? 'Raxbowl' : w.label,action:guestNeedsHandle() ? 'handle' :
    !back && stone!=='jungle' && holding() ? 'drop' : 'enter'};
}
const canPressStone=door=>door?.action!=='drop';
function faceGameTarget(from, target) {
  if (!target || inHeadset) return;
  const dx = target.x-from.x, dz = target.z-from.z;
  tapWalk = tapShot = null;
  if (lockOn) selectTarget(null);
  lockGlide = {y0:yaw, p0:pitch, y1:Math.atan2(dx,dz)*180/Math.PI,
    p1:Math.atan2(target.y-from.y,Math.hypot(dx,dz))*180/Math.PI,
    sx:canvas.clientWidth/2, sy:canvas.clientHeight/2, at:performance.now()-(reducedMotion.matches ? 280 : 0)};
}
let flowerPressUntil = 0, campfirePressUntil = 0;
function pressWallStone(x,y) {
  if (windowStep) return true;
  const stone = wallStone(x,y);
  if (!canPressStone(doorAt(stone))) return false;
  if (stone && stone!=='obby' && stone!=='campfire' && remindGuest(stone==='wings' || stone==='torch' ? 'items' :
      stone===paintScreen.id || stone.startsWith('paint-') ? 'paint' : 'games')) return true;
  if (stone===paintScreen.id) {
    selectTarget('panel:'+paintScreen.id);
    return true;
  }
  if (stone?.startsWith('paint-')) {
    choosePaint(paintPads.find(p=>p.id===stone));
    // A second tap during the release must not turn into a walk.
    return true;
  }
  const w=windowById(stone);
  if (w) {
    tapWalk=tapShot=lockGlide=null;
    if (!sfx.ready) void sfx.wake(); else sfx.ringMove(2);
    windowStep={window:w,back:room!==STAGE,room,life:player.life,at:performance.now(),t:0,
      request:{type:'window-step',id:stone,in:room,epoch:movementEpoch,bowlTurn:liveBowl()?.bowlTurn||0}};
    return true;
  }
  const sent = !!stone && send({type:stone==='wings' || stone==='torch' ? stone+'-take' : stone==='campfire' ? 'obby-open' : stone+'-open', in:room,
    bowlTurn:liveBowl()?.bowlTurn || 0, ...(movementEpoch && {epoch:movementEpoch})});
  // A touch on a stone can precede the usual input that wakes sound.
  if (sent && (stone==='obby' || stone==='campfire' || stone==='flower' || stone==='saber' || stone==='rocket' || stone==='flying-heads') && !sfx.ready) void sfx.wake();
  if (sent && (stone==='obby' || stone==='campfire')) padPlayback.press(performance.now(),stone==='campfire' ? 'fire' : undefined);
  if (sent && (stone==='saber' || stone==='rocket')) tapWalk = tapShot = null;
  if (sent && stone === 'campfire') campfirePressUntil=performance.now()+2500;
  if (sent && stone === 'flower') {
    flowerPressUntil = performance.now()+2500;
    sfx.flowerMusic.prepare();
  }
  return sent;
}
let sentSeq = 0; // The newest command handed to the socket.
// 🏢 The tower as the server tells it here ({ count, top, here, yours }), the
// ride in progress ({ from, to, handle, at }), and whether the top line is
// the elevator's (typed in the car) rather than chat.
let tower = null, ride = null, liftLine = false;
// 🔢 In the car the number keys are its buttons: press a floor's digits and,
// a moment after the last one, the car goes. Pressed while it runs, it
// stops where it is and goes to the new floor from there.
let shownAt = null; // when the paper was last put away, until the body is there
let liftWas = null; // the car's height a frame ago, for its speed
const DIAL_MS = 900;
let dial = { text: '', at: 0 };
// 🖼️ World panels (panel.mjs): pieces on screens in the room, worked with the
// crosshair as their mouse. The one there is: the pad at the back of the car
// (pieces/keypad.mjs). Its digits are the same `dial` the number keys press,
// but a key aimed at takes longer than a key under a finger, so the car waits
// PAD_MS after one of those (or goes at once on `go`).
const PAD_MS = 5000;
const panels = createPanels();
const acWin = acWindows(panels, { leave: () => comeOut(), density: view.densityNow }); // 🪟 ac-window.mjs: its own frames, told to nobody
const carPad = panels.mount({
  id: 'car-pad', label: 'elevator keypad', piece: keypad, ...CAR_PAD,
  host: {
    car: {
      typed: () => dial.text,
      key: (digit) => { dial = { text: (dial.text + digit).slice(-4), at: performance.now(), wait: PAD_MS }; sfx.ringMove(Number(digit)); },
      clear: () => { dial = { text: '', at: 0 }; sfx.ringBack(); },
      go: selectFloor,
      floor: () => floorName(ride && rideMoving(performance.now()) ? floorAt(altitude(ride.to) + liftAt(performance.now()) + 0.5, [ride.to, ride.from]) : tower?.here?.number ?? 0), // (a number, or 'roof')
      home: () => home?.floor || 0,
      moving: () => rideMoving(performance.now()),
    },
  },
});
// Stations belong to the room. Speaker levels belong to the listener.
function radioVolume(source) {
  try {
    const kept = localStorage.getItem(`rax:${source}-volume`);
    if (kept !== null && Number.isFinite(Number(kept))) return clamp(Number(kept), 0, 100);
  } catch {}
  return 100;
}
function saveRadioVolume(source, volume) {
  try { localStorage.setItem(`rax:${source}-volume`, String(volume)); } catch {}
}
let towerChannel = BARE_STAGE ? null : wristStations[0], towerSamples = null;
const roomRadio = {
  wallpaper: paintRozWallpaper,
  stations: () => wristStations,
  current: () => towerChannel,
  waveform: () => towerSamples,
  status: () => {
    if (!towerChannel) return 'off';
    const on = sfx.radios?.get('tower');
    if (on?.channel === towerChannel && on.playing) return towerChannel.label;
    return sfx.radioRetry?.get('tower' + towerChannel.id) > performance.now() ? 'retrying' : 'tuning';
  },
  tune: (id) => {
    if (remindGuest('radio')) return;
    send({ type: 'tower-station', station: id ?? 'off', in: room });
    sfx.ringBack?.();
  },
};
const towerDialPanel = panels.mount({
  id: 'tower-dial', label: 'rax radio', piece: towerDial,
  ...TOWER_DIAL, deep: .018, host: { radio: roomRadio },
});
const saver = stoneScreensaver(roomUTC);
const paintRest = stoneIdle(saver), gameRest = stoneIdle(saver);
let matSpeaker = null, matSpeakerEnabled = radioVolume('tramp-voice') > 0;
function toggleMatSpeaker() {
  matSpeaker?.toggle();
  matSpeakerEnabled = matSpeaker?.enabled ?? !matSpeakerEnabled;
  if (!matSpeakerEnabled) announceTower(null);
  saveRadioVolume('tramp-voice', matSpeakerEnabled ? 100 : 0);
}
const pool = poolPiece({
  announcer: () => matSpeakerEnabled, toggleAnnouncer: toggleMatSpeaker,
  ...roomRadio, clock: roomUTC, saver,
  focused: () => (dock?.face === poolPanel && dock.way > 0) || mirroredScreen?.face === poolPanel || attract?.panel === POOL_PANEL,
  visible: () => poolPanel.previewHz !== 0,
  initialVolume: radioVolume('pool'),
  saveVolume: volume => saveRadioVolume('pool', volume),
  signal(hz = 10) {
    const receiver = radioPreview(sfx.radios, null, towerChannel);
    const station = towerChannel?.id === 'ac' ? 'rax-radio' : towerChannel?.id;
    return { radioWave: sfx.radioWave(receiver, performance.now(), hz),
      radioMeter: sfx.ready ? receiver?.meter : null,
      radioNow: station && nowPlaying?.station === station ? nowPlaying : null };
  },
});
const poolPanel = panels.mount({ id:'pool-panel', label:'Pool Radio', piece:pool, ...POOL_PANEL, crisp:true });
const stoneGame = slug => oskiePiece({
  url:new URL('./oskie/examples/'+slug+'.oskie', import.meta.url), title:stoneGames.get(slug),
  viewport:slug==='island-crisis' ? wideScreen : undefined,
  face:OSKIE_PANEL, sound:() => sfx, renderer:canvas.dataset.engine,
  send:data => room === STAGE && send({...data,in:room}),
  writable:() => ws?.readyState === WebSocket.OPEN && ws.bufferedAmount < 8192,
  status:gardenStatus,
  // Keep the enlarged score and round text inside the clipped glass.
  safe:{left:.1,right:.8,top:.1,bottom:.9,scale:1.5},
});
let gardenSlug = stoneGames.has(visitTitle) ? visitTitle : 'cop';
let garden = stoneGame(gardenSlug);
const gardenPanel = panels.mount({id:'oskie-panel', label:garden.title, piece:garden, ...OSKIE_PANEL});
const paintWall=noPaintDisplay({panels,sound:()=>sfx,renderer:canvas.dataset.engine,act:paintAct});
const arcade=railArcade({panels,sound:()=>sfx,renderer:canvas.dataset.engine,
  send:data=>room===STAGE && send({...data,in:room})});
const drift=driftArcade({panels,sound:()=>sfx,renderer:canvas.dataset.engine,
  send:data=>room===STAGE && send({...data,in:room}), choose:chooseCart});
const gamePanel=p=>p===paintWall.panel || !!p?.jukebox;
const stationPanels = [gardenPanel,...arcade.panels,...drift.panels];
const gameFaces = new Map(stationPanels.map(p=>['panel:'+p.id,p]));
paintWall.panel.wake=paintRest.wake;
for (const p of stationPanels) {
  p.jukebox=true;
  p.wake=gameRest.wake;
}
let station = gardenPanel, resumeAt = 0;
const stationTitle = () => station.ride?.slug ?? gardenSlug;
const customGame = () => station===gardenPanel && garden.custom;
function showGame(slug,id=gameAddress(slug),carry=false) {
  const next = gameFaces.get('panel:'+id);
  if (!next || (next===station && (next!==gardenPanel || slug===gardenSlug))) return;
  const previous=station, playing=dock?.face===previous;
  if (!carry) {
    if (playing) {
      liftPieceKeys();
      padHolds=keyHolds=false;
    }
    for (const [pointer,f] of screenFingers) if (f.panel===previous) endScreenFinger(pointer,f);
    if (panels.hot?.panel===previous) { panels.release(); panels.point(null); }
  }
  if (next!==previous) {
    previous.leave();
    previous.hidden=true;
    previous.previewHz=0;
  }
  if (next===gardenPanel && slug!==gardenSlug) {
    gardenSlug=slug;
    garden=stoneGame(slug);
    gardenPanel.renew({piece:garden});
    gardenPanel.label=garden.title;
  }
  station=next;
  station.hidden=poolPanel.hidden;
  if (playing) {
    // The plane stays put. Keep the original approach and exit camera.
    dock.face=station;
    dock.id='panel:'+station.id;
  }
}
function stepGame(direction) {
  const slug=nextGame(stationTitle(),direction);
  automaticCart=slug==='drift-carts';
  showGame(slug,automaticCart ? drift.preferred(seat) : gameAddress(slug));
  const now=performance.now();
  gameRest.wake(now);
  resumeAt=now+rotationMs;
}
function gardenStatus(text) {
  scrollback.push({at:performance.now(),seat:-1,name:'Oskie',text});
}
async function openGame(file) {
  if (!file || !keyPanel()?.jukebox) return;
  if (station!==gardenPanel) showGame('cop');
  try {
    const name = await garden.load(file);
    gardenStatus('Playing '+name);
  } catch (error) {
    gardenStatus(error instanceof SyntaxError ? 'Invalid .oskie file' : error.message.slice(0,90));
  }
}
window.addEventListener('keydown', e => {
  if (keyPanel()?.jukebox && e.code === 'KeyO' && (e.ctrlKey || e.metaKey)) {
    e.preventDefault();
    e.stopPropagation();
    if (!e.repeat) {
      const picker=document.createElement('input');
      picker.type='file';
      picker.accept='.oskie';
      picker.hidden=true;
      document.body.append(picker);
      picker.oncancel=()=>picker.remove();
      picker.onchange=()=>{ void openGame(picker.files[0]); picker.remove(); };
      picker.showPicker ? picker.showPicker() : picker.click();
    }
    return;
  }
}, true);
window.addEventListener('dragover', e => {
  if (keyPanel()?.jukebox && e.dataTransfer?.types.includes('Files')) e.preventDefault();
});
window.addEventListener('drop', e => {
  const file=e.dataTransfer?.files[0];
  if (!keyPanel()?.jukebox || !file) return;
  e.preventDefault();
  if (/\.oskie$/i.test(file.name)) void openGame(file);
  else gardenStatus('Choose an .oskie file');
});
const bankPanels = [poolPanel,paintWall.panel,...stationPanels];
// 🎛️ The piano's voice, on the rail by the bells: a General MIDI number typed on the pad there, for the whole room.
const voicePanel = panels.mount({ id:'voice-panel', label:'piano voice', piece:midiPadPiece(), ...VOICE_PANEL, deep:.02,
  host:{ midi:{ names:GM_PROGRAM_NAMES, select:gmDigitSelection, program:() => pianoVoice,
    pick:program => !remindGuest('piano') && send({ type:'piano-voice', voice:program, in:room }), tick:n => sfx.ringMove?.(n) } } });
const bowlScreens = bowlFocusPanels(bankPanels, voicePanel);
voicePanel.hidden = true;
for (const p of bankPanels) p.hidden=true;
window.addEventListener('pagehide', () => { gardenPanel.leave(); paintWall.leave(); arcade.pause(); drift.pause(); });
const atPool = () => isBowl(room) && platformSlab()?.ship && !park?.neighbours && !(tower?.here?.number > 0);
// 🧩 Real AC pieces in the yard, to try them in the world: two `bleep`s side
// by side on the lobby's front, west of the door, each under a sign that says
// what it is. The disks are AC's own (ac-piece.mjs); they are kiosks: a
// press is told to the room (`panel`), so everyone there sees the pads go
// down and hears the tone from where the kiosk stands, and each piece rolls
// its dice from its place's name so the pads are the same on every page.
// Every held tone stops when the room is left.
// Inside, the song hall: the songs AC knows (disks/song.mjs), one to a kiosk in a row along the back of the lobby's front glass, under a sign that says `songs`: tap a song's big button through its syllables, or `play` it as a guide on the room's clock.
// 🗺️ Which kiosks stand where is the world's to say, not this page's: kiosks-plan.mjs works their places out from the tower's measurements, and the server takes a press only on one of them.
const yardPanels = [], yardVoices = new Set();
// 🧩 The server keeps what has been done to each piece (kiosks.mjs): `yardKept` is its last word, and each panel counts the presses and lets-go its own copy has had (`done`). The difference is done silently, so a page that comes later stands where everyone's stands.
let yardKept = null, yardMuted = false;
const QUIET = { kill() {}, update() {} };
// 🔇 A note cannot be left sounding. Every voice a kiosk's piece starts is kept with whose pointer it was started under, and that pointer's letting go ends it whatever the piece made of the event (a lift that came from outside the panel, or from someone who left the room, used to leave a pad droning: one did for eight minutes, 2026-11-20). And a kiosk nobody has touched for a quarter of a minute is hushed: a held note needs a hand on it.
let yardActing = null; // { id, pointer } while a panel's piece is being told of a pointer
const yardTouched = new Map(); // panel id → when it was last worked
const KIOSK_HUSH_MS = 15000;
const yardPointers = new Map();
function kioskAudible(id, duration) {
  return (Number.isFinite(duration) || yardPointers.get(id)?.size > 0) &&
    room === 'lobby' && sheetOpen && !document.hidden && !yardMuted &&
    performance.now() - (yardTouched.get(id) ?? -Infinity) < KIOSK_HUSH_MS;
}
function yardVoice(id, held, duration) {
  const hands = yardPointers.get(id);
  const pointer = yardActing?.id === id ? yardActing.pointer : hands?.size === 1 ? hands.values().next().value : null;
  const voice = { id, pointer, held: !Number.isFinite(duration), update: (to) => held.update?.(to), kill: (fade) => { yardVoices.delete(voice); held.kill(fade); } };
  yardVoices.add(voice);
  return voice;
}
function tendKiosk(panel) {
  const { id } = panel, act = panel.act, hear = panel.hear;
  const hands = new Set();
  yardPointers.set(id, hands);
  const under = (pointer, name, tell) => {
    if (!yardMuted && name === 'touch') hands.add(pointer);
    if (name === 'lift') hands.delete(pointer);
    yardActing = { id, pointer };
    if (!yardMuted && name !== 'move') yardTouched.set(id, performance.now());
    try { tell(); } finally { yardActing = null; }
    if (name === 'lift') for (const v of [...yardVoices]) if (v.id === id && v.held && (v.pointer === pointer || !hands.size)) v.kill(0.06);
  };
  panel.act = (name, px, py, device, pointer = 1) => under(pointer, name, () => act(name, px, py, device, pointer));
  panel.hear = (name, px, py, pointer) => under(pointer, name, () => hear(name, px, py, pointer));
  // ⌨️ A key held on it is a hand on it, as a pointer is: its note is heard while it is down and ended when it comes up.
  const key = panel.key;
  panel.key = (way, e) => under(`key:${e.code}`, way === 'down' ? 'touch' : 'lift', () => key.call(panel, way, e));
  return panel;
}
// ↻ A kiosk's piece begun again from nothing: a fresh load of its disk boots on the same screen, its voices are ended, and its count of what has been done to it starts over. Asked for by pressing its name (`tell`: the room is told, and the server forgets what was done to it), heard from someone else who did, or found on coming in (the server's `epoch` for it is past this page's).
async function resetKiosk(id, tell = false, epoch = null) {
  const panel = yardPanels.find((p) => p.id === id);
  if (!panel?.fresh || panel.renewing || (tell && seat < 0)) return;
  panel.renewing = true;
  yardPointers.get(id)?.clear();
  yardTouched.delete(id);
  for (const v of [...yardVoices]) if (v.id === id) v.kill(0.05);
  try {
    const next = await panel.fresh();
    panel.renew(next);
    await next.ready?.();
  } catch (e) { console.warn(`rax: ${id} did not begin again:`, e?.message || e); }
  panel.done = 0;
  panel.epoch = epoch ?? (panel.epoch || 0) + 1;
  panel.renewing = false;
  sfx.ringBack();
  if (tell && seat >= 0 && room === 'lobby') send({ type: 'panel', id, name: 'reset', x: 0, y: 0 });
  else catchUp(); // (what has been done to it since, if this page was behind)
}
function hushIdleKiosks(now) {
  for (const v of [...yardVoices]) if (now - (yardTouched.get(v.id) ?? -Infinity) > KIOSK_HUSH_MS) v.kill(0.4);
}
function catchUp() {
  if (!yardKept) return;
  yardMuted = true;
  try {
    for (const panel of yardPanels) {
      const kept = yardKept[panel.id];
      if (!kept || !panel.hear || panel.id === 'yard-notepat') continue;
      // (Begun again by someone while this page was away: begin it again here first, then do what has been done since.)
      if ((kept.epoch || 0) > (panel.epoch || 0)) { if (panel.fresh) { void resetKiosk(panel.id, false, kept.epoch); continue; } panel.epoch = kept.epoch; }
      const todo = kept.total > (panel.done || 0) ? kept.events.slice(-Math.min(kept.events.length, kept.total - (panel.done || 0))) : [];
      for (const [name, x, y, seat, finger] of todo) panel.hear(name, x, y, remotePointer(seat, finger));
      panel.done = Math.max(panel.done || 0, kept.total);
    }
  } finally { yardMuted = false; }
}
let yardAsked = false;
const yardQuiet = () => { yardTouched.clear(); for (const hands of yardPointers.values()) hands.clear(); for (const v of [...yardVoices]) v.kill(0.05); };
function sharePanel(panel) {
  const act = panel.act, toldAt = new Map();
  panel.act = (name, x, y, device, finger = 1) => {
    act(name, x, y, device, finger);
    if (name === 'move' || room !== 'lobby') return;
    const now = performance.now();
    if (name === 'draw' && now - (toldAt.get(finger) ?? -Infinity) < 50) return;
    if (name === 'draw') toldAt.set(finger, now);
    if (name === 'lift') toldAt.delete(finger);
    if (name !== 'draw') panel.done = (panel.done || 0) + 1;
    send({ type: 'panel', id: panel.id, name, finger, x: Math.floor(x), y: Math.floor(y) });
  };
}
const remotePointer = (seat, finger = 1) => 16 * (seat + 1) + finger;
async function mountYard() {
  if (yardAsked) return;
  yardAsked = true;
  try {
    const { acPiece, signPiece } = await import('./ac-piece.mjs');
    const plan = kioskPlan('lobby');
    for (const { id, piece: slug, x, y, z, yaw, sign, ...face } of plan) {
      if (id === 'yard-notepat') continue; // Its screen comes from the server.
      const sound = { synth: ({ type, tone, duration }) => {
        if (!kioskAudible(id, duration)) return QUIET;
        return yardVoice(id, sfx.hold(Number(tone), { type, at: { x, y, z } }), duration);
      } };
      const fresh = () => acPiece(slug, { sound, seed: id, clock: () => roomUTC() });
      const { piece, host } = await fresh();
      const panel = tendKiosk(panels.mount({ id, label: slug, completes: true, piece, host, x, y, z, yaw, ...face, deep: KIOSK_DEEP }));
      // 👥 What this page's pointer does on it is told to the room: a press, a slide while down (twenty a second at the most), a letting go.
      sharePanel(panel);
      panel.fresh = fresh;
      yardPanels.push(panel);
      if (sign) yardPanels.push(panels.mount({ id: `${id}-sign`, piece: signPiece(slug, () => void resetKiosk(id, true)), x, y: y + face.h / 2 + 0.17, z, yaw, w: face.w, h: 0.2, cols: 96, rows: 16, deep: 0.06 }));
    }
    // 🪧 And over a group of them, what they are (the song hall's `songs`).
    for (const { text, ...at } of kioskSigns('lobby')) yardPanels.push(panels.mount({ piece: signPiece(text), ...at, deep: 0.06 }));
    const boardSpec = plan.find(p => p.id === 'yard-notepat');
    const board = panels.mount({ ...boardSpec, label: 'notepat', piece: { keys: true }, completes: true });
    notepatScreen.mount(board);
    sharePanel(board);
    yardPanels.push(board);
    const reset = () => send({ type: 'panel', id: board.id, name: 'reset', x: 0, y: 0 });
    yardPanels.push(panels.mount({ id: board.id + '-sign', piece: signPiece('notepat', reset),
      x: board.x - (board.w / 2 - 0.6), y: board.y + board.h / 2 + 0.17, z: board.z,
      yaw: board.yaw, w: 1.2, h: 0.2, cols: 96, rows: 16, deep: 0.06 }));
    catchUp();
  } catch (e) { console.warn('rax: the yard\'s pieces did not load:', e?.message || e); }
}
const screenFingers = new Map(); // Browser pointer id → captured screen and piece pointer.
// 🤖 Agents linked to this handle (the presence relay AC's own pages join: lib/agent-presence.mjs). rax takes a place in the handle's room itself and draws the mark after the name, on its own grid: no page element over the picture.
const matClock = new MatClock();
let matSoundPhase = null;
function queueJump() {
  // Two taps can arrive before the next physics step. Send each on its own
  // tick and let the predicted takeoff decide whether the second one sounds.
  if (!jumpPresses && player?.airJump == null && !player?.trampolineBeat && !player?.obbyGrip)
    sfx.jump(player?.obbyRide?.[0]);
  const onFoot = player?.onGround && (!player.bike || (bikeQueued && skating())) && !flat();
  jumpPresses = Math.min(jumpPresses + 1, onFoot ? 2 : 1);
}
// A skateboard needs the dismount and jump edges in the same movement command.
function jumpFromFeet() {
  if (skating()) {
    tapWalk = null;
    bikeQueued = true;
  }
  queueJump();
}
let l3DownAt = 0; // 🦘 (when the left stick was last clicked in: a click jumps, a hold let go steps the camera)
const agentLink = { room: null, socket: null, agents: 0, tryAt: 0 };
function linkAgents(handle, now) {
  const room = String(handle || '').toLowerCase().replace(/^@/, '');
  const fits = /^[a-z0-9_-]{1,32}$/.test(room) && !/^(localhost|127\.)/.test(location.hostname);
  // 🤝 Under the prompt the page already holds this handle's link (lib/agent-presence.mjs): read its count and open no second socket.
  const shared = hosted && fits ? sameOriginHost()?.acAgentPresence : null;
  if (shared?.linked && shared.room === room) {
    try { agentLink.socket?.close(); } catch {}
    Object.assign(agentLink, { room, socket: null, agents: shared.agents, tryAt: 0 });
    return;
  }
  if (agentLink.room !== (fits ? room : null)) {
    try { agentLink.socket?.close(); } catch {}
    Object.assign(agentLink, { room: fits ? room : null, socket: null, agents: 0, tryAt: 0 });
  }
  if (!agentLink.room || agentLink.socket || now < agentLink.tryAt) return;
  agentLink.tryAt = now + 30000;
  let socket;
  try { socket = new WebSocket(`wss://session-server.aesthetic.computer/agent-presence?room=${agentLink.room}&role=surface`); } catch { return; }
  agentLink.socket = socket;
  socket.onmessage = (e) => {
    try { const said = JSON.parse(e.data); if (said.type === 'agent-presence:status' && agentLink.socket === socket) agentLink.agents = (said.content?.agents || []).length; } catch {}
  };
  socket.onclose = () => { if (agentLink.socket === socket) { agentLink.socket = null; agentLink.agents = 0; } };
  socket.onerror = () => { try { socket.close(); } catch {} };
}
// LT sets the optical zoom. A click of the left stick doubles it for this screen.
let focusZoom = 1, wristMagnification = 1, readingLastFrame = false;
const AIM_PACE = 0.45; // 🎯 how much of its pace a body keeps with the gun fully up
const AIM_FULL = 2.2; // 🎯 the zoom at which the gun is fully up (the pace eases from 1 at no zoom to AIM_PACE here)
// 🖱️ Scrolling is the zoom's pressure too (2026-11-28, @jeffrey: "scrolling in with trackpad be the same as 'z' … analog zoom … still tap to shoot and look"): two fingers pushed up the trackpad, or a pinch opened, close the lens as far as they are pushed; pulled back they open it. It stays where it is left (2026-11-29, @jeffrey: no timeout on the zoom): only the scroll back, or going behind the body, opens it, so the hand is free to tap and to look.
const zoomNotes = []; // 🎼 the notes the camera's line has just sung, for the bottom line to show (device.mjs scoreNote)
let wheelZoom = 0, ltCancelled = false, zoomKickHeld = false, fastKickHeld = false;
function releaseAim() {
  wheelCamera = null;
  wheelZoom = wheelPast = 0;
  aimMouse = false;
  keys.delete('KeyZ');
  ltCancelled = gamepad.lt > 0.06;
}
let wheelLatched = false, wheelClickAt = -Infinity;
let wheelLast = -Infinity, wheelPast = 0, wheelSpeed = 0; // (when the last of a scroll came, and how far it has gone past an end: a little way past, the view changes places)
function focusStep(elapsed) {
  const reading = wristControls();
  if (reading !== readingLastFrame) {
    if (!reading) releaseAim();
    wheelZoom = wheelPast = 0;
    focusZoom = wristMagnification = 1;
    readingLastFrame = reading;
  }
  const active = !typing() && !radial.open && !chalkMode;
  if (!reading && active && dock?.way > 0 && gamepad.zoomClick) dock.extended = !dock.extended;
  const lt = gamepad.lt > 0.06 ? gamepad.lt : 0;
  if (gamepad.lt <= .06) ltCancelled = false;
  // LT takes ownership of a zoom left by the wheel. Its release returns to 1x.
  if (lt && !ltCancelled) wheelZoom = 0;
  payBodyCamera(elapsed);
  if (wheelCamera && (!canLaunchFromWrist() || (!ltCancelled && lt) || keys.has('KeyZ') || aimMouse)) wheelCamera = null;
  if (wheelCamera?.settleTo != null && performance.now() - wheelCamera.at >= 320) {
    const goal = wheelCamera.settleTo;
    const gap = goal - wheelCamera.position;
    const step = goal === 0 && Math.abs(gap) <= 20 ? 17 : 3.6;
    wheelCamera.position += gap * (1 - Math.exp(-Math.min(.1, elapsed) * step));
    if (Math.abs(goal - wheelCamera.position) < .4) {
      wheelCamera.position = goal;
      wheelCamera.settleTo = null;
      if (goal === 0) eyeClick(performance.now());
    }
    wheelCamera.lift = clamp(-wheelCamera.position / WRIST_SCROLL, 0, 1);
    wheelZoom = clamp(wheelCamera.position / ADS_SCROLL, 0, 1);
    third = wheelCamera.lift > DEVICE.eye;
  }
  const aim = Math.max(ltCancelled ? 0 : lt, Number(keys.has('KeyZ') || aimMouse)); // (🖱️ the right button held is Z: aimMouse)
  const pressure = Math.max(aim, wheelZoom);
  const wide = !reading && seat < 0 && !dock && !aim ? Math.min(0, wheelZoom) : 0;
  const pullback = !reading && !dock && seat >= 0 && launchingDrone;
  const want = active && !pullback ? (1 + (MAX_FOCUS_ZOOM - 1) * pressure + 0.5 * wide) * (dock?.way > 0 && dock.extended ? 2 : 1) : 1;
  const was = reading ? wristMagnification : focusZoom;
  const next = wheelCamera ? want : was + (want - was) * (1 - Math.exp(-Math.min(0.1, elapsed) * 9));
  const zoom = Math.abs(next - want) < 0.002 ? want : next;
  if (active && pressure > 0.16 && !zoomKickHeld) { kick.zoom(); zoomKickHeld = true; }
  if (!active || pressure < 0.06) zoomKickHeld = false;
  if (reading) wristMagnification = zoom;
  else {
    if (active && !dock && seat >= 0 && zoom > was && Math.floor((zoom-1)*12) > Math.floor((was-1)*12)) // (🛸 behind the body too: it is the drone's lens that closes, the second zoom)
      sfx.focusPeering((zoom-1)/(MAX_FOCUS_ZOOM-1));
    focusZoom = zoom;
  }
  return elapsed > 0 ? Math.min(1, Math.abs(Math.log2(zoom / was)) / Math.min(0.1, elapsed)) : 0;
}
let padHolds = false, keyHolds = false; // a panel held by A or RT on a pad, or by Enter
let lastMotionLook = null;
let sticksMoving = false;
// The tower's height in floors, as last heard: it stands on every skyline.
let towerTop = 0;
try { towerTop = Number(localStorage.getItem('rax-tower-top')) || 0; } catch {}
// 🏗️ How many floors stand, for the car's sign and its pad: the storeys built, which while the tower is short is fewer than the numbers given out.
const standing = () => storeyOf(tower?.top || towerTop);
// 🏬 And which of its floors have a storey of their own (elevator.mjs SHORT),
// kept beside it so the skyline is the right height before the server speaks.
try { listFloors(JSON.parse(localStorage.getItem('rax-tower-listed') || '[]')); } catch {}
// 🛗 While the car runs, how far it still is from the floor it is going to
// (metres; below it going up, above it coming down), and whether it moves.
const rideMoving = (now) => !!ride && now - ride.at < ride.seconds * 1000;
const liftAt = (now) => (ride ? ride.span * (1 - rideEase((now - ride.at) / 1000 / ride.seconds)) : 0);
// 📟 Who lives on which floor, for the car's screen: asked of the directory
// when a car is first near and again whenever the ledger changes (a floor
// added, a number taken or traded). `pencilled` is the numbers set aside for
// a handle that has not come to rax yet: those can still be taken.
let directory = new Map(), pencilled = new Set(), directoryFor = -1;
async function readDirectory(revision) {
  if (directoryFor === revision) return;
  directoryFor = revision;
  try {
    const r = await fetch(new URL('./tower', import.meta.url), { cache: 'no-store' });
    const data = r.ok ? await r.json() : null;
    if (Array.isArray(data?.floors)) {
      directory = new Map(data.floors.map(([n, handle]) => [n, handle]));
      pencilled = new Set(data.floors.filter(([, , held]) => !held).map(([n]) => n));
    }
  } catch { directoryFor = -1; }
}
// A short pause commits a run of taps. Holding either arrow keeps changing
// this same destination until the rider lets go.
let padFloorRepeat = 0, padFloorStart = 0;
function selectFloor(direction, heldMs = 0) {
  if (seat < 0 || !inCar(player)) return;
  const floors = [-1, 0, ...directory.keys(), ...(towerTop ? [towerTop + 1] : [])].sort((a, b) => a - b);
  const here = Number((dial.text === 'roof' ? towerTop + 1 : dial.text) || ride?.to || tower?.here?.number || 0);
  const next = heldMs >= 2000 ? (direction === 'up' ? floors.at(-1) : -1) : direction === 'up' ? floors.find(n => n > here) : floors.findLast(n => n < here);
  if (next === undefined || next === here) {
    if (dial.text) dial.at = performance.now();
    return;
  }
  dial = { text: next === towerTop + 1 && towerTop ? 'roof' : String(next), at: performance.now(), wait: 360 };
  sfx.ringMove(direction === 'up' ? 6 : 3);
}
// What the typed line would reach, said on the screen before Enter.
function floorAsked(text) {
  const q = text.trim().toLowerCase().replace(/^(?:floor|go)\s+/, '');
  if (!q) return 'number, @handle or take N';
  if (/^(take|claim)\b/.test(q)) return /^(?:take|claim)\s+#?\d{1,4}$/.test(q) ? 'enter: make it yours' : 'take which number?';
  if (['g', '0', 'ground', 'plaza', 'lobby'].includes(q)) return 'the plaza';
  if (['top', 'roof', 'the top', 'the roof', 'penthouse'].includes(q)) return 'the roof';
  if (['b1', 'basement', '-1'].includes(q)) return 'the basement';
  if (q === 'home') return home?.floor ? `your floor, ${home.floor}` : 'sign in for a floor';
  if (/^#?\d{1,4}$/.test(q)) {
    const n = Number(q.replace('#', '')), who = directory.get(n);
    if (who && pencilled.has(n) && n !== home?.floor) return `@${who}, not here yet: take ${n}`;
    return who ? `@${who}` : `nobody lives there: take ${n}`;
  }
  const name = q.replace(/^@/, '');
  for (const [n, handle] of directory) if (handle === name) return `floor ${n}`;
  for (const [n, handle] of directory) if (name && handle.startsWith(name)) return `@${handle}? floor ${n}`;
  return 'nobody by that name';
}
// 🏙️ A floor's number as it is said: a number over the highest floor there is, is the roof's (elevator.mjs roofNumber).
const floorName = (n) => (n > 0 && tower?.top > 0 && n > tower.top ? 'roof' : n);
function carScreen(rideNow) {
  // Asked where to: the line being typed is on the screen itself.
  if (dial.text) return { number: dial.text, moving: true, handle: floorAsked(dial.text), note: 'going in a moment', entry: true };
  if (liftLine && chat.open) {
    const blink = Math.floor(performance.now() / 400) % 2 ? '_' : ' ';
    return { number: '?', moving: true, handle: `${chat.text.slice(0, 22)}${blink}`, note: floorAsked(chat.text), entry: true };
  }
  const moving = !!rideNow?.moving, n = moving ? rideNow.floor : tower?.here?.number ?? 0;
  // The floor you stand on is named by the server's last word, not the directory.
  const who = n ? (n === tower?.here?.number && tower.here.handle) || directory.get(n) : null, roof = floorName(n) === 'roof';
  return {
    number: n === -1 ? 'B1' : n ? `${floorName(n)}` : 'G',
    moving,
    handle: n === -1 ? 'basement' : roof ? 'open air' : n ? (who ? `@${who}` : 'empty') : 'plaza',
    note: moving ? `${rideNow.to > rideNow.from ? 'up' : 'down'} to ${floorName(rideNow.to) || 'G'}${rideNow.handle ? ` @${rideNow.handle}` : ''}`
      : n ? `${altitude(n)} m up` : standing() ? `${standing()} floors` : '',
  };
}
// Where the plaza (and the tower on it) stands from this room, in metres.
// 🌧️ What falls over Los Angeles falls here: asked of the server now and
// every five minutes (weather.mjs).
const placeOf = (id) => { const c = cellOf(id); return c ? { x: c.i * SPAN, z: c.j * SPAN } : null; };
let weather = null, localForecast = null, weatherSecond = -1, weatherRoom = null, weatherHoliday = false, weatherIce = false;
// 👀 The people in the rooms around this one (the server's `beyond`), eased
// from where each was last drawn to where they were last heard of.
// 🛫 The idle flyover (flyover.mjs): the tour, where on it this drone is, and when anyone last touched a control.
const IDLE_MS = 25000;
let tour = null, touring = null, inputAt = performance.now();
let droneIdleWeight = 0;
for (const event of ['keydown', 'pointerdown', 'pointermove', 'wheel', 'focus', 'visibilitychange'])
  window.addEventListener(event, () => { inputAt = performance.now(); }, { passive: true, capture: true });

const roofNow = () => { try { return roofOf(towerTop) || 33; } catch { return 33; } };
// 🔭 What is worth a look in this room now, for the tour to find: the pieces on the panels, the screens, what people built, the ball, and whoever is about (those that move are followed as they go).
function sightsNow() {
  const out = [];
  for (const p of yardPanels) if (p.label && !p.hidden) out.push({ x: p.x, y: p.y, z: p.z, r: Math.max(p.w, p.h) / 2 });
  for (const s of screens) out.push({ x: s.x, y: (s.y || 0) + 1.525, z: s.z, r: 2 });
  for (const o of objects) if (!o.item && Number.isFinite(o.x)) out.push({ x: o.x, y: 1, z: o.z, r: 1 });
  (snapshot?.players || []).forEach((p, i) => {
    if (p) out.push({ x: p.x, y: p.y + 1.2, z: p.z, r: 1, at: () => { const q = snapshot?.players?.[i]; return q ? { x: q.x, y: q.y + 1.2, z: q.z } : null; } });
  });
  for (const b of balls) out.push({ ...b, r: 0.6, at: () => balls.find(other => other.id === b.id) || null });
  return out;
}
// Where on the tour is nearest a place: it is joined there, not at its start.
function nearestOnTour(t, at) {
  let best = 0, least = Infinity;
  for (let s = 0; s < t.seconds; s += 0.5) { const p = t.at(s), d = Math.hypot(p.x - at.x, p.y - at.y, p.z - at.z); if (d < least) { least = d; best = s; } }
  return best;
}
let boostWasDown = false, debugStep = -1, debugLabel = '', fullLabel = '';
let boostPressure = 0, chaseMix = 0;
let droneRoll = 0; // radians your own drone is rolled over
let ownLostFans=0;
let tvEye = null;
// 📺 Signed out on the TV's title or in attract mode, the room sends this page
// the show's public chat and counts (stream-wall.mjs). The socket asked, and
// the socket that said yes: only a yes draws the wall.
const wall = streamWall();
let wallAsked = null, wallTold = null, countsAsked = null, signCounts = null;
let beyond = new Map(), drones = new Map(), myEye = null, droneView = false; // droneView: looking on, from behind your own drone
// The eye a little behind and above your own drone, along the way it looks.
let droneBoom = 1.6;
let droneFocus = 0; // 🚁 how far off what the free mouse is over is, eased: the drone's lens is in focus there (0: no focus asked)
function droneBack(mix) {
  const d = direction(yaw, pitch), boom = droneBoom * mix;
  const up = direction(yaw, pitch + 90), right = direction(yaw - 90);
  const rise = mix * Math.min(0.35, droneBoom * 0.22);
  const off = axis => (up[axis] * Math.cos(droneRoll) - right[axis] * Math.sin(droneRoll)) * rise;
  const y = freecam.y - d.y * boom + off('y');
  return { x: freecam.x - d.x * boom + off('x'), y: freecam.y < 0 ? Math.min(-0.2, y) : Math.max(0.2, y), z: freecam.z - d.z * boom + off('z') };
}
function droneAt(d, now) {
  const k = clamp((now - d.at) / 110, 0, 1), f = d.from;
  if (!f) return d;
  let turn = d.yaw - f.yaw;
  turn -= Math.round(turn / 360) * 360;
  return { ...d, x: f.x + (d.x - f.x) * k, y: f.y + (d.y - f.y) * k, z: f.z + (d.z - f.z) * k, yaw: f.yaw + turn * k, from: null };
}
function beyondAt(b, now) {
  const k = Math.min(1, (now - b.at) / 70), f = b.from;
  if (!f) return b;
  let turn = (b.yaw||0) - (f.yaw||0);
  turn -= Math.round(turn / 360) * 360;
  return { ...b, x: f.x + (b.x - f.x) * k, y: f.y + (b.y - f.y) * k, z: f.z + (b.z - f.z) * k, yaw: (f.yaw||0) + turn * k, pitch: (f.pitch||0) + ((b.pitch||0) - (f.pitch||0)) * k, from: null };
}
let filmWeather = false; // 🎬 a film that sets the sky itself (film/stage.mjs `weather`) is not overruled by the real one
const askWeather = () => filmWeather ? undefined : fetch(new URL('./weather', import.meta.url)).then((r) => (r.ok ? r.json() : null)).then((w) => { if (w && !filmWeather) { localForecast = w; weatherSecond = -1; sunTimes(w.rise, w.set); } }).catch(() => {});
void askWeather();
setInterval(askWeather, 5 * 60 * 1000);
function plazaFrom() {
  if (room === BASEMENT) return { dx: 0, dy: DEPTH, dz: 0 };
  if (room === 'lobby') return { dx: 0, dy: 0, dz: 0 };
  if (aloft(room)) return tower?.here?.number ? { dx: 0, dy: -altitude(tower.here.number), dz: 0 } : null; // (a floor, or the roof: its number is its height)
  const m = /^([ew])(\d{1,4})([ns])(\d{1,4})$/.exec(room);
  return m ? { dx: (m[1] === 'w' ? 1 : -1) * Number(m[2]) * SPAN, dy: 0, dz: (m[3] === 's' ? 1 : -1) * Number(m[4]) * SPAN } : null;
}
// 🎬 Filming (?film, served only by film/shoot.mjs): this page watches without
// a body and the director's camera is the view. Null everywhere else.
let film = null;
if (query.has('film'))
  void import('./film/stage.mjs').then((m) => {
    film = m.stage({ canvas, travel: (to, riding) => travel(to, true, null, riding || null),
      weather: (w) => { filmWeather = true; weather = { rain: 0, snow: 0, cloud: 0, wind: 0, gust: 0, from: 270, rise: 0.25, set: 0.75, ...weather, ...w, at: Date.now() }; sunTimes(weather.rise, weather.set); },
      world: () => ({ room, tick: snapshot?.tick ?? null, members, watchData, players: filmPlayers, cat: catOf(), connected: ws?.readyState === WebSocket.OPEN, ride: filmRide }) });
  }).catch(() => {});
let filmPlayers = [], filmRide = null;
// 📼 A page a video is made from (film/game.mjs) shows the game, and none of the machine's readings or key reminders.
const forTape = !!window.raxForTape;
const hasCar = () => room === BASEMENT || room === 'lobby' || aloft(room);
// 📐 This room's half-width (world.mjs): the same number the server moves us by.
const half = () => halfOf(room, snapshot?.survival?.space);
const CAR_BOXES = carWalls(), LOBBY_BOXES = [...lobbyWalls(), DISPENSER_WALL, atriumRoof()], ROOF_BOXES = roofWalls(), WINDOW_BOXES = storeyWindows();
// 🌍 The world around this block, streamed from the server and kept between
// visits: the last answer of /world for each block it was asked about.
let world = null, worldAt = 0;
const worlds = new Map();
try {
  for (const [id, w] of Object.entries(JSON.parse(localStorage.getItem('rax-world') || '{}')))
    if (Array.isArray(w?.blocks)) worlds.set(id, w);
} catch {}
// The room's own solid boxes: the car, and the lobby on the plaza.
let carBoxes = null, carBoxesFor = null;
// 🍄 In botbop's arena the view is side-on: left and right walk, the body
// faces the way it last went, and the ledges are the room's fixed boxes.
// 🎮 The room's scheme (schemes.mjs), or null in rax's own rooms.
let schemeOf = null, schemeRoom = null;
function scheme() {
  if (schemeRoom !== room) { schemeRoom = room; schemeOf = schemeFor(room); schemeCam = null; }
  return schemeOf;
}
const flat = () => !!scheme()?.flat;
const fixedCamera = () => seat >= 0 && (!!scheme()?.camera || !!player?.times);
let flatYaw = 90, flatJumpHeld = false;
let debugBoxes = false; // 🔲 ` in a game: hitboxes and numbers
// Its camera, eased toward where the game wants it so framing never snaps.
let schemeCam = null;
function schemeCamera(me, players, elapsed) {
  if (player?.times) return climb.lens.shot(me?.times ? me : player, climb.to, Math.min(0.1, elapsed), { yaw, pitch });
  const want = scheme().camera(me, players, canvas.width / Math.max(1, canvas.height));
  if (!schemeCam) return (schemeCam = want);
  const k = 1 - Math.exp(-Math.min(0.1, elapsed) * 5);
  for (const key of ['x', 'y', 'zoom']) schemeCam[key] += (want[key] - schemeCam[key]) * k;
  return (schemeCam = { ...want, x: schemeCam.x, y: schemeCam.y, zoom: schemeCam.zoom });
}
// ✖️ Times Tower (times.mjs), the origin's one scheme while its mode is `times`. A body is in it from the
// start tramp until it is down on the ice again (`player.times`), and walks as anywhere before and after. In it the screen
// never turns, and the whole of it is the control: a tap is the place to land, and a drag
// carries that place along under the finger. A typed number goes to the pad that holds it.
const climb = { lens: operator(matchMedia('(prefers-reduced-motion: reduce)').matches), to: null, finger: null, was: null, typed: '', typedAt: 0, pad: null, calls: -1, held: false, pressed: false, out: false };
const towerHands = () => seat >= 0 && !!player?.times && player.alive !== false && sheetOpen && !typing() && !radial.open && !dock && !deckOut();
// Where a point on the glass is in the world, at the height of the tramp the body is bound for. → [x, z]
function towerUnder(x, y) {
  const eye = view.aimOrigin(), ray = view.aimRay(x, y), t = player.times;
  if (!eye || !ray || ray.y > -0.05) return null;
  // Until the eye is over the tramp ahead, a touch falls on the one just left: the same place on the one ahead is meant.
  const on = eye.y > level(t.n) + 1 ? t.n : t.from, far = (level(on) - eye.y) / ray.y;
  if (!(far > 0)) return null;
  const a = centre(on), b = centre(t.n);
  return [eye.x + ray.x * far - a.x + b.x, eye.z + ray.z * far - a.z + b.z];
}
// A finger or a held mouse button on the canvas. → whether the tower took it
function towerPoint(e, phase) {
  if (phase === 'down') {
    if (!towerHands() || !e.isPrimary || e.button !== 0 || view.overHud(e.offsetX, e.offsetY)) return false;
    const at = towerUnder(e.offsetX, e.offsetY);
    e.preventDefault();
    sightClick = true; // (its click is spent here: nothing behind it locks the pointer or fires)
    useControls(e.pointerType);
    void sfx.wake();
    if (!at) return true;
    Object.assign(climb, { finger: e.pointerId, was: [e.offsetX, e.offsetY], to: settle(player.times.n, ...at), typed: '', pad: null });
    captureFinger(e.pointerId);
    return true;
  }
  if (climb.finger !== e.pointerId) return false;
  if (phase !== 'move') return (climb.finger = null, true);
  if (!player?.times) return (climb.finger = climb.to = null, true);
  const at = towerUnder(e.offsetX, e.offsetY), was = towerUnder(...climb.was);
  if (at && was && climb.to) {
    // The camera closes in all the while. A still finger keeps the place it chose; one that moves
    // carries it along, and has it back underneath within a small part of the screen.
    const back = 1 - Math.exp(-Math.hypot(e.offsetX - climb.was[0], e.offsetY - climb.was[1]) / Math.min(canvas.clientWidth, canvas.clientHeight) * 14);
    const x = climb.to[0] + at[0] - was[0], z = climb.to[1] + at[1] - was[1];
    climb.to = settle(player.times.n, x + (at[0] - x) * back, z + (at[1] - z) * back);
  } else if (at) climb.to = settle(player.times.n, ...at);
  climb.was = [e.offsetX, e.offsetY];
  return true;
}
// The pad a typed number is on, if it is whole: the body goes there.
function towerAim() {
  const ask = player?.times?.ask, pad = ask ? ask.answers.indexOf(Number(climb.typed)) + 1 : 0;
  climb.pad = pad || null;
  if (pad) { const at = padAt(player.times.n, pad); climb.to = [at.x, at.z]; }
}
function towerKey(e) {
  if (!towerHands() || e.metaKey || e.ctrlKey || e.altKey || e.isComposing) return false;
  const digit = /^(Digit|Numpad)\d$/.test(e.code) ? e.code.at(-1) : null;
  if (!digit && e.code !== 'Backspace') return false;
  e.preventDefault();
  if (e.repeat) return true;
  const now = performance.now();
  climb.typed = digit ? joined(climb.typed, digit, (now - climb.typedAt) / 1000, player.times.ask?.answers || []) : '';
  climb.typedAt = now;
  if (digit) towerAim(); else climb.pad = null;
  return true;
}
// 🔔 What a landing sounds like (the kit's Tones and Gongs): the cloth, then a chord for a right answer, one step
// on through four chords with each in a row; a low fall for a wrong one; a small bell for each bounce counted.
const TOWER_CHORDS = [[45, 57, 61, 64], [42, 57, 61, 66], [38, 57, 62, 66], [40, 59, 64, 68]], hertz = note => 440 * 2 ** ((note - 69) / 12);
function towerSound(t) {
  if (!sfx.ready || replay) return;
  const kind = t.said?.kind;
  sfx.matLoad((t.press?.depth || 0.6) * 14);
  if (kind === 'right' || kind === 'go' || kind === 'finish') {
    const chord = TOWER_CHORDS[(kind === 'go' ? 0 : t.streak) % TOWER_CHORDS.length];
    chord.forEach((note, k) => sfx.voice(hertz(note + 12), kind === 'finish' ? 2.4 : 1.1, { type: 'sine', volume: 0.034, at: 0.05 + k * (kind === 'finish' ? 0.11 : 0.028), attack: 0.004 }));
    if (kind !== 'go') sfx.voice(hertz(chord[3] + 24), 0.7, { type: 'triangle', volume: 0.02, at: 0.16 });
  } else if (kind === 'miss' || kind === 'fell') sfx.voice(196, 0.7, { type: 'sawtooth', volume: 0.03, slide: 0.42, at: 0.04 });
  else if (kind === 'count') sfx.voice(hertz(69 + Math.min(t.count, 10) * 2), 0.3, { type: 'sine', volume: 0.03, at: 0.05 });
}
// 🎥 The camera on its way back into the eye of a body just down on the ice (times.mjs operator handover), or null.
function towerOut(me, elapsed) {
  const shot = climb.out && player?.alive && !player.times && !player.midlife ? climb.lens.handover(me, { yaw, pitch }, Math.min(0.1, elapsed)) : null;
  if (!shot) climb.out = false;
  return shot;
}
// Once a frame: a landing spends the touch that chose it, and a launch sends a typed number on to its pad.
function towerStep() {
  const t = player?.times;
  announceTower(t && seat >= 0 && matSpeakerEnabled && sfx.ready && sheetOpen && !replay && !secondPlayer
    ? snapshot?.players?.[seat]?.times : null);
  if (!t || seat < 0) {
    if (climb.calls < 0) return;
    // Out of the tower (down on the ice, or gone to the shop): the body's own eye again, and the pointer it had.
    // (On the ice the picture is carried down into that eye: towerOut.)
    Object.assign(climb, { to: null, finger: null, typed: '', pad: null, calls: -1, pressed: false, out: seat >= 0 && !!player?.alive && !player.midlife && isBowl(room) });
    climb.lens.clear();
    if (climb.held && seat >= 0 && !touch.active) { try { Promise.resolve(canvas.requestPointerLock()).catch(() => {}); } catch {} }
    climb.held = false;
    return;
  }
  // (In the tower the pointer is free: a click is a place to land.)
  if (locked()) { climb.held = true; document.exitPointerLock(); }
  if (t.calls !== climb.calls) {
    if (climb.calls >= 0 && t.calls > climb.calls) {
      climb.lens.hit(Math.min(1, (t.press?.depth || 0.6) / 1.8));
      towerSound(t);
      if (t.said?.kind !== 'again' && t.said?.kind !== 'count' && t.said?.kind !== 'stray') climb.typed = '';
      if (!climb.finger) climb.to = null;
    }
    climb.calls = t.calls;
  }
  if (climb.pressed && !t.press && climb.typed) towerAim();
  climb.pressed = !!t.press;
  if (t.fall != null && !climb.finger) climb.to = null;
  if (player.alive === false) Object.assign(climb, { to: null, finger: null, typed: '', pad: null }); // 💥 (out on a wrong pad: nothing is aimed)
}
// The sides of this place that lead to a neighbour: no wall stands there.
let openFor = null, openSides = null;
function openEdges() {
  if (aloft(room)) return towerSides;
  if (openFor !== park) {
    openFor = park;
    openSides = park?.neighbours ? Object.keys(park.neighbours).filter((k) => park.neighbours[k]) : null;
  }
  return openSides;
}
const NO_BOXES = [];
// 🪐 The planets hung over this room (orbits.mjs), as the server has them: over the plaza and the blocks, what a body there meets.
let hungFor_ = null, hungKept = NO_BOXES;
function hungHere() {
  if (hungFor_ !== room) { hungFor_ = room; const cell = cellOf(room); hungKept = cell ? hungFor(cell) : NO_BOXES; if (!hungKept.length) hungKept = NO_BOXES; }
  return hungKept;
}
let slabFor = null, slabKept = NO_BOXES, slabRoom = null, slabGlassGone = false;
const practiceHere = () => stagePractice(room, snapshot?.stageScheme);
let pendingScheme = null;
function schemeScreenChoice(eye = player, ray = direction(yaw,pitch)) {
  if (BARE_STAGE || focusedBowl()) return null;
  if (room !== STAGE || seat < 0 || !player?.alive || player.bike || !sheetOpen || dock || typing() || radial.open || wristControls()) return null;
  const stage = snapshot?.stageScheme, screen = schemeSwitchFor(stage,BARE_STAGE);
  if (Math.hypot(player.x-screen.x,player.z-screen.z) > screen.reach + .6) return null;
  const row = schemeScreenRow(screen,eye,ray);
  if (!row || stage === TRAINING || (stage === 'practice' && liveBowl()?.bowlScheme)) return null;
  const turn = tapAngles(player,row.at,0,0), aim = direction(turn.yaw,turn.pitch);
  if (!reachesSchemeSwitch(player,aim,stage,BARE_STAGE)) return null;
  const distance=Math.hypot(row.at.x-player.x,row.at.y-player.y,row.at.z-player.z);
  if ([...fixedBoxes(),...objectBoxes(solids(),(snapshot?.tick || 0)/HZ)].some(b =>
    b.fixture !== 'schemeSwitch' && rayBox(player,aim,b,distance) < distance-.01)) return null;
  return {...row,...turn};
}
function selectSchemeRow(row) {
  if (!row) return false;
  if (remindGuest('games')) return true;
  pendingScheme=row;
  tapShot=tapWalk=null;
  return true;
}
const platformSlab = () => battlefield(room, snapshot?.survival?.space)?.slab ?? (!worldPlace(room) && !scheme() ? onIce() ? iceSlab : slabOf(half()) : null);
const onIce = () => focusedBowl() === ICE_BOWL;
const bowlVoyage = seconds => voyage(seconds,focusedBowl(),!!snapshot?.trampBowl);
const sideFloor = () => snapshot?.trampBowl ? trampFloor(bowlVoyage(roomUTC()/1000)) : null;
// 🏙️ The street stops a predicted fall where the server stops the body (match.mjs: under FALL_Y it dies there). The page runs a round trip ahead of the server's word, so without this the eye went on past the street, metres under it at speed, and was then thrown back up when the death came: the skip at the end of a fall.
const streetStop = (p) => {
  const stop = platformSlab()?.ship ? -Infinity : isBowl(room) ? STAGE_CLOUD_BOTTOM : FALL_Y;
  return p && p.alive !== false && p.y < stop ? { ...p, y: stop, vy: 0 } : p;
};
function fixedBoxes(worldTick = snapshot?.tick) {
  if (scheme()?.ledges) return scheme().ledges;
  // 🧱 A platform's block (world.mjs slabOf), as the server has it: the room's one solid.
  if (platformSlab()) {
    const roof = roofBoxes(half(), room, onIce() ? ICE_BOWL : snapshot?.stageScheme, snapshot?.survival?.space ?? snapshot?.wave, worldTick - (snapshot?.waveChangedAt ?? 0));
    const glassGone = snapshot?.glassBroken != null; // 🪞 (the glass by the mat, broken, is out of the walls, as on the server: match.mjs breakGlass)
    if (slabFor !== roof || slabRoom !== room || slabGlassGone !== glassGone) {
      slabFor = roof; slabRoom = room; slabGlassGone = glassGone; slabKept = [...hungHere(), ...(glassGone ? roof.filter((b) => !b.glass) : roof)];
    }
    // ✂️🧱 (Boxes cut out and put in while the room runs, cuts.mjs: as on the server, match.mjs walls.)
    const fixed = snapshot?.cuts?.length || snapshot?.adds?.length ? rebuilt(slabKept, cutsDone(snapshot.adds, worldTick), cutsDone(snapshot.cuts, worldTick)) : slabKept;
    const walls = snapshot?.flower ? flowerWalls(fixed, snapshot.flower) : fixed;
    if (!snapshot?.obby) return highBarOpen() ? highBarWalls(walls,!holding()) : walls;
    // Keep the foot on the same spring the player sees between snapshots.
    const run=!replay && !deathShow && padPlayback.run?.startedAt===snapshot.obby.startedAt
      ? padPlayback.run : snapshot.obby;
    return obbyWalls(walls,run,worldTick);
  }
  if (!hasCar()) return hungHere();
  // (Rebuilt when the room changes: only the plaza has the lobby, only the roof its parapet.)
  if (carBoxesFor !== room) { carBoxesFor = room; carBoxes = null; }
  return (carBoxes ||= [...hungHere(), ...CAR_BOXES, ...(room === BASEMENT ? cellarFixtures : []), ...(room === 'lobby' ? LOBBY_BOXES : room === ROOF ? ROOF_BOXES : aloft(room) ? WINDOW_BOXES : [])]);
}
// The blocks beside the one underfoot, placed in metres from its middle.
function around() {
  const sky = plazaFrom();
  if (!world || !sky) return [];
  const here = cellOf(room) || { i: 0, j: 0 };
  return world.blocks.filter(b => b.id !== room).map(b => {
    const cell = cellOf(b.id);
    const di = wrap(cell.i - here.i), dj = wrap(cell.j - here.j);
    return { ...b, dx: di * SPAN, dz: dj * SPAN, dy: sky.dy,
      sceneryOnly: b.sceneryOnly || Math.abs(di) > 1 || Math.abs(dj) > 1,
      home: home && home.room === b.id ? home.lot : null };
  }).concat(floorsAround(sky.dy).map(f => ({ ...f, dx: sky.dx, dz: sky.dz })));
}
// 🏢 What stands on the tower's floors near the eye, each where its floor is
// (the floor you are on is the room itself, and is not drawn twice).
function floorsAround(dy) {
  return (world?.floors || []).filter((f) => f.id !== room)
    .map((f) => ({ id: f.id, floor: true, dx: 0, dz: 0, dy: f.y + dy, objects: f.objects, screens: f.screens, tiles: f.tiles, neighbours: {}, plaza: false, home: null }));
}
// 🏢 How high the eye is in the world: on a floor of the tower, that floor's
// height; flying over the plaza, the drone's. The world is asked again when
// it has moved a storey, for the floors now beside it.
let worldY = 0, worldRequest = 0, worldZoomed = false;
function eyeHeight() {
  const up = -(plazaFrom()?.dy || 0);
  return up + (seat < 0 && !held ? freecam?.y || 0 : player?.y || 0);
}
async function streamWorld() {
  const asked = room, request = ++worldRequest;
  worldAt = performance.now();
  const about = aloft(asked) || asked === BASEMENT ? 'lobby' : asked;
  try {
    worldZoomed = focusZoom > 1;
    worldY = eyeHeight();
    const r = await fetch(new URL(`./world?room=${encodeURIComponent(about)}&y=${Math.round(worldY)}${worldZoomed ? '&detail=zoom' : ''}`, import.meta.url), { cache: 'no-store' });
    if (!r.ok || room !== asked) return;
    const data = await r.json();
    if (room !== asked || request !== worldRequest || !Array.isArray(data.blocks)) return;
    world = data;
    if (!sheetOpen) {
      const here = data.blocks.find(block => block.id === room);
      if (here) { park = { neighbours: here.neighbours, plaza: here.plaza }; objects = here.objects; tiles = here.tiles; setScreens(here.screens || []); }
    }
    worlds.delete(about);
    worlds.set(about, data);
    while (worlds.size > 6) worlds.delete(worlds.keys().next().value);
    try {
      localStorage.setItem('rax-world', JSON.stringify(Object.fromEntries(worlds)));
    } catch {}
  } catch {}
}
world = worlds.get(aloft(room) || room === BASEMENT ? 'lobby' : room) || null;
void streamWorld();
// Under the prompt the host may not have said who is signed in when this
// loads: look again shortly, so the room behind the curtain is theirs too.
if (!ONE_ROOM && !roamed && lastPlace && room !== lastPlace)
  for (const ms of [800, 2500, 6000])
    setTimeout(() => {
      if (!roamed && room !== lastPlace && accountExpected()) travel(lastPlace, false);
    }, ms);
let regional;
window.raxRoutes = () => regional?.status() || {};
let movement, movementEpoch = 0, predictionTick = -1, predictionLane = 'ws';
const bodyTracks = new BodyTracks(); // 📡 each other body's words from either lane (net.mjs), for shownBody
window.raxMovement = () => movement?.status() || { open: false, sent: 0, received: 0 };
window.raxWire = () => wire.reading(); // 📡 the last second of each lane (wire.mjs), for an agent or a test: numbers only
let ws,
  seat = -1,
  player,
  snapshot, predictedTrampoline, predictedTrampBowl,
  prediction = null,
  resetPrediction = false,
  history = [],
  pending = [],
  seq = 0;
const predictedSelfBops = new Set();
let yaw = 0,
  pitch = 0,
  third = false,
  preferKite = true,
  latestAt = 0,
  trainingCueAt = -Infinity,
  eventId = 0;
let takeoverAt = -Infinity, arrivalPitch = null;
let wheelCamera = null, launchingDrone = false, launchedEye = null, bodyRequest = null;
// A wearable belongs to a seat. Never inherit another body's camera on entry.
function hasWrist() {
  return seat >= 0 && (snapshot?.players?.[seat]?.wrist ?? !(isBowl(room) && BARE_STAGE && PLAIN_ROOF));
}
function roomForCamera() {
  return !(platformSlab() && (inOffice(player, half()) || (room === STAGE && inTowerOffice(player))));
}
// A seated guest has the same pocket camera as a player with a handle.
// The optional wrist takes its place. A protected court keeps its own view.
function hasPovkite() {
  const court = snapshot?.court;
  return seat >= 0 && !!player?.alive && !hasWrist() && !(court?.id && court.end == null) &&
    !player.midlife && !player.rcDrive && !fixedCamera() && roomForCamera();
}
function canLaunchFromWrist() {
  return hasWrist() && bodyCameraControls() && roomForCamera() && !deviceDownLeft(seat);
}
// 🛸 Training against your own drone (drone-training.mjs): the drone is what is attacking you, so it is not the camera behind you. (2026-12-12, @jeffrey: "when ur playing against ur own drone you obviously cant be in 3rd persin / cuz its attacking you...")
const droneIsOpponent = () => seat >= 0 && snapshot?.training?.seat === seat && snapshot.training.phase !== 'victory';
function chooseThird(value) {
  if (value && !hasWrist() && !(hasPovkite() && bodyCameraControls())) return;
  if (value && droneIsOpponent()) { streakNote = { text: 'your drone is attacking you', until: performance.now() + 1200, color: 0x65d9ff }; return; }
  // 🛸 Shot down, the device is the camera that is not there: behind the body is not to be had until it has rebuilt (net.mjs DEVICE_REBUILD_MS), and asking says how long.
  const left = value && hasWrist() ? deviceDownLeft(seat) : 0;
  if (left) { streakNote = { text: `device rebuilding ${Math.ceil(left / 1000)}`, until: performance.now() + 1200, color: 0x65d9ff }; return; }
  wheelCamera = null;
  if (value) releaseAim();
  if (hasPovkite()) preferKite = value;
  third = value;
}
const ribbons = new RibbonShape(); // 🪢 the maypole's, as the room has them
const shades = new Shades(); // 👻 the Roblox room's people, as the stage last told of them (ghosts.mjs)
let bowlPaint = null, platformPaint = null, bowlTransfer = null;
let paintClear = null;
function showPaintClear(at,socket) {
  paintClear = null;
  if (!Number.isFinite(at) || document.hidden || room !== STAGE || replay) return;
  const age = Math.max(0,roomUTC()-at);
  if (age >= 2800) return;
  const cue = paintClear = {start:performance.now()-age,old:!reducedMotion.matches && bowlPaint};
  if (!sfx.ready || secondPlayer || !listeningToWorld()) return;
  const clip = loadCall('clean');
  Promise.race([clip.ready,clip.decoding]).then(()=>{
    const buffer = clip.buffer || clip.decoded;
    if (!buffer || socket!==ws || cue!==paintClear || room!==STAGE || performance.now()-cue.start>1700 ||
        replay || secondPlayer || document.hidden || !listeningToWorld() || !sfx.masterVolume?.gain.value ||
        voxLine || updateVoice || sfx.scheduledSpeech.size) return;
    sfx.speech(buffer,null,{spatial:false,volume:.38});
  });
}
let chalkStrokes = [[], []],
  chalkVersion = 0,
  chalkLocal = [], chalkPointer = null, chalkEdges = [],
  // Draw mode inside a build: { text, target } while you chalk the shape.
  chalkMode = null,
  aimMouse = false; // 🖱️ the right button is down with the mouse taken: the lens closes as Z closes it (2026-11-29: it drew chalk, and every shooter read for INPUT.md aims on it; chalk keeps C, and the trigger in its own mode)
// ⏱️ The pad's buttons that are one thing tapped and another held, each with its own clock (controller.mjs holdTap), and whether any is being held this frame (the meter's notes start over only when none is).
const holds = { remove: {}, start: {} };
let holdBusy = false;
const firingKeys = new Set(); // Only presses consumed by the held item sustain automatic fire.
let punchQueued = 0;
let flipQueued = false;
const skating = () => seat >= 0 && player?.alive && player.monowheel?.type === 'skateboard';
const rtState = {}; // 🔫 the right trigger's break and reset (controller.mjs trigger)
function padHold(label, state, held, ms) {
  const now = performance.now(), h = holdTap(state, held, now, ms);
  if (h.since != null) { holdBusy = true; holdOn(label, h.since, ms, now); }
  return h;
}
let useQueued = false,
  dropQueued = false, barDropQueued = false,
  throwQueued = false, keyXPressed = false,
  bikeQueued = false; // Apply the ride action with the next command.
// Several duck taps can arrive between frames. Send one per movement command.
let posturePresses = 0;
let crouchToggled = false, sitPressAt = null, sitQueued = false, sitWasCrouched = false;
const ollie = ollieGesture();
let dashQueued = null, jumpPresses = 0,
  audio,
  notice = 'CONNECTING';
let last = performance.now(),
  debt = 0;
let resting = false; // The host window is in the background (lib/rax-sheet.mjs).
let away = false; // Another piece has the host's stage: nobody can see the room, so it draws nothing.
// 💧 With the host page's ?lcd, fade each background frame over the last.
const LCD = (() => { try { return window.parent !== window && window.parent.acLcd === true; } catch { return false; } })();
const lcd = LCD ? (() => {
  const show = document.createElement('canvas'); // the outgoing frame, fading away
  const saved = document.createElement('canvas'); // the frame on screen, kept for the next fade
  show.style.cssText = 'position:fixed;inset:0;width:100vw;height:100vh;pointer-events:none;opacity:0';
  let have = false, fading = false;
  const fit = (c) => { if (c.width !== canvas.width || c.height !== canvas.height) { c.width = canvas.width; c.height = canvas.height; } };
  return {
    // Right after a paced frame is drawn (same task, so the 3D canvas still holds it).
    frame() {
      if (!show.isConnected) canvas.after(show);
      fit(show); fit(saved);
      if (have) {
        const g = show.getContext('2d');
        g.clearRect(0, 0, show.width, show.height);
        g.drawImage(saved, 0, 0);
        show.style.transition = 'none';
        show.style.opacity = '1';
        void show.offsetWidth; // commit 1 before the fade
        show.style.transition = `opacity ${Math.round(1000 / BACKGROUND_PAPER_FPS)}ms linear`;
        show.style.opacity = '0';
        fading = true;
      }
      const s = saved.getContext('2d');
      s.clearRect(0, 0, saved.width, saved.height);
      s.drawImage(canvas, 0, 0);
      have = true;
    },
    // Full rate again: nothing held, nothing stale for the next rest.
    off() {
      have = false;
      if (!fading) return;
      show.style.transition = 'none';
      show.style.opacity = '0';
      fading = false;
    },
  };
})() : null;
const livePaperDue = livePaperPacer();
const presentation = new LocalPresentation(),
  playback = new SnapshotClock(),
  remoteEase = new RemoteEase(),
  creatures = new HeadPresentation(),
  bodies = new SeatClocks(); // ⏱️ each watched body's own clock (presentation.mjs): it is shown in its own steps, not the server's ticks
const prompt = new Prompt();
// 💬 Room chat: T opens a line (Quake's say key), Enter says it, Escape drops
// it. The same text entry as the build prompt, with a flat cursor.
const chat = new Prompt(CHAT_MAX);
const CHAT_SHOWN_MS = 14000;
// A release can close the socket and hide Say before the page reloads.
// Save edits as they happen, in this tab's player slot. Never save lift input.
const SAY_DRAFT = 'rax-say-draft';
let pendingSay = null;
try {
  const draft = JSON.parse(sessionStorage.getItem(SAY_DRAFT));
  if (typeof draft?.player === 'string' && draft.player && typeof draft.text === 'string' &&
      draft.text.length <= CHAT_MAX && /^[ -~]+$/.test(draft.text) &&
      Number.isInteger(draft.cursor) && draft.cursor >= 0 && draft.cursor <= draft.text.length)
    pendingSay = draft;
} catch {}
function sayPlayer() {
  return selfMember?.signedIn ? selfMember.handle && '@' + selfMember.handle : owner;
}
function canResumeSay() {
  return pendingSay && pendingSay.room === room && pendingSay.player === sayPlayer();
}
function clearSayDraft() {
  pendingSay = null;
  try { sessionStorage.removeItem(SAY_DRAFT); } catch {}
}
// An older room will ignore an unknown frame. It must never broadcast
// a private engineering request or build it as a public object.
const addressedToAesel = text => /^aesel\s+\S/i.test(typedChatText(text.trim()));
function submitLine(text) {
  const line = typedChatText(text.trim()).slice(0,CHAT_MAX);
  return send({type:addressedToAesel(line) ? 'aesel' : 'say',text:line});
}
function saveSay() {
  if (liftLine) return;
  if (!chat.open || !chat.text || addressedToAesel(chat.text)) return clearSayDraft();
  pendingSay = null;
  const player = sayPlayer();
  if (!player) return;
  try {
    sessionStorage.setItem(SAY_DRAFT, JSON.stringify({ room, player, text: chat.text, cursor: chat.cursor }));
  } catch {}
}
function openSay() {
  releaseInput();
  if (liftLine) chat.text = '';
  liftLine = false;
  scrollback.end();
  chat.begin();
  if (canResumeSay()) {
    chat.text = pendingSay.text;
    chat.cursor = pendingSay.cursor;
  }
  saveSay();
}
let departures = [];
function showDepartures(next) {
  if (departures.at(-1) !== next.at(-1)) {
    const status = document.getElementById('rax-departure'), last = next.at(-1);
    if (status) status.textContent = last ? last.label + ' ' + last.text : '';
  }
  departures = next;
}
const scrollback = new ChatScroll();
const chatLog = scrollback.recent; // Keep speech and the live room feed bound to the same eight lines.
let chatAccount, chatDrag;
// A busy room speaks in chat order. Manual replay still takes effect immediately.
let voxLine = null;
const voxQueue = [];
const liveComments = commentVoice(window);
let muteLiveComments = false, hearStudio = true;
document.addEventListener('visibilitychange', () => { if (document.hidden) voxLeave(); });
const voxBuffers = new Map(); // playback style + audio address → prepared take
let captionTail = null, voiceTiming = null;
function voxStop() { voxLine?.voice?.stop(); voxLine = captionTail = null; }
function voxLeave() {
  liveComments.stop();
  voxStop();
  voxQueue.length = 0;
}
const voxMouth = line => {
  if (line.seat < 0) return null;
  const at = line.seat, speaker = members.find(m => m.seat === at);
  if (line.room !== room || !speaker || (line.handle ? speaker.handle !== line.handle : speaker.handle || speaker.name !== line.name)) return null;
  const p = at === seat ? player : snapshot?.players?.[at];
  return p ? { x: p.x, y: p.y - 0.12, z: p.z } : null; // (the mouth, under the eyes)
};
async function voxPlay(line, saidAt = null) {
  liveComments.stop(false);
  if (!line?.vox) return;
  if (voxLine?.line === line) return voxStop();
  voxStop();
  const index = voxQueue.indexOf(line);
  if (index >= 0) voxQueue.splice(index, 1);
  const my = voxLine = { line, words: line.vox.words, wordIndex: -1, voice: null };
  const url = line.vox.audio;
  // Only a seated account sings. Another player may share Cheese's stock
  // recording, so cache the performance separately from the plain speech.
  const handle = line.seat >= 0 && !externalChat(line.source) && line.handle?.toLowerCase();
  const jeffrey = handle === 'jeffrey';
  const sings = jeffrey || handle === 'cheese';
  const fallbackHarmony = jeffrey && line.seat !== seat;
  const key = sings ? handle + (fallbackHarmony ? ':remote:' : ':') + url : url;
  try {
    if (!sfx.ready) throw new Error('no sound yet');
    if (!voxBuffers.has(key)) {
      const take = sings ? chatSong(sfx.audio, line.vox, line.ahead, handle)
        : decodeVoice(sfx.audio, url, line.ahead).then(buffer => ({ buffer }));
      voxBuffers.set(key, take.then(clip => {
        // Keep the old quiet harmony only when the singer is unavailable.
        if (fallbackHarmony && !clip.sourceTime) {
          const { buffer } = clip;
          for (let i = 0; i < buffer.numberOfChannels; i++) voxArp(buffer.getChannelData(i), buffer.sampleRate, null, .18);
        }
        return clip;
      }));
      if (voxBuffers.size > 12) voxBuffers.delete(voxBuffers.keys().next().value);
    }
    line.ahead = null;
    const { buffer, sourceTime } = await voxBuffers.get(key);
    if (voxLine !== my) return;
    my.sourceTime = sourceTime;
    my.duration = sourceTime ? sourceTime(buffer.duration) : buffer.duration;
    if (externalChat(line.source)) my.voice = sfx.speech(buffer, null, { spatial: false, volume: .65 });
    else my.voice = sfx.speech(buffer, voxMouth(line), { volume: jeffrey ? .56 : 1, stress: sourceTime && my.words[0].s });
    if (!my.voice) voxLine = null;
    else if (saidAt != null) voiceTiming = {
      waitForWordsMs: Math.round(line.at - saidAt),
      prepareAudioMs: Math.round(performance.now() - line.at),
    };
  } catch (error) {
    voxBuffers.delete(key);
    if (voxLine === my) voxLine = null;
  }
}
// (Each frame: the word being said, and the voice kept at the mouth as its body moves.)
function voxFrame(now) {
  if (captionTail && (now >= captionTail.until || !chatLog.includes(captionTail.line))) captionTail = null;
  const v = voxLine;
  if (!v) {
    while (voxQueue.length) {
      const next = voxQueue.shift();
      if (next.room === room && chatLog.includes(next)) return void voxPlay(next, next.saidAt);
    }
    if (sfx.ready && !document.hidden) liveComments.play();
    return;
  }
  if (!v.voice) return;
  const elapsed = v.voice.time();
  if (!chatLog.includes(v.line)) return voxStop();
  if (elapsed < 0) {
    // Only natural completion leaves a caption. Playback and replay controls
    // stay independent of the last word's reading time.
    voxStop();
    const word = voxWordAt(v.words, v.duration);
    const seconds = v.frameAt == null ? v.duration : Math.max(v.duration, v.seconds + (now - v.frameAt) / 1000);
    const until = now + 1000 * (v.words[word]?.e + SPEECH_HOLD - seconds);
    if (until > now) captionTail = { line: v.line, word, seconds, until };
    return;
  }
  const t = v.sourceTime ? v.sourceTime(sfx.speakerTime(now) - v.voice.began) : elapsed;
  v.frameAt = now;
  v.wordIndex = voxWordAt(v.words, t);
  v.seconds = t;
  const mouth = voxMouth(v.line);
  if (mouth) v.voice.at(mouth);
}
const SEAT_NOTICE_MS = 12000; let seatIdleAt = null, seatIdleForced = false; // 🪑 when the room last let this screen's idle seat go
let seatActiveAt = null; // 🪑 the wall time of the last thing sent that the room counts as a hand on this seat (net.mjs SEAT_IDLE_MS): the FF1's countdown runs to the room's own moment (2026-12-06, @jeffrey: "it should follow the server idle rules")
// 💬 partition-chat (partition-chat.mjs): in a partition with a chat, AC's room is heard in this buffer, and this page's own lines are said there too, as its own handle.
let laklok = laklokFeed();
function readIncoming(line) {
  if (!muteLiveComments && !document.hidden && sfx.ready)
    liveComments.say(line, sfx.masterVolume?.gain.value, !!voxLine || !!voxQueue.length);
}
const partChat = partitionChat({ token: () => (accountExpected() ? accountToken() : null),
  heard: (line, live) => {
    const text = line.text.slice(0, CHAT_MAX);
    scrollback.push({ at: performance.now(), receivedAt: live ? Date.now() : undefined,
      handle: line.handle, name: line.name, colors: null, seat: -1, text }, true);
    if (live) readIncoming({type:'said',source:'partition',seat:-1,name:line.handle || line.name,text});
    sfx.ringMove(8);
  } });
if (new URLSearchParams(location.search).has('debug')) window.raxPartitionChat = partChat;
const connection = new Connection();
let simulationRate = 1, debugClock = false;
const filmRate = (rate) => Number.isFinite(rate) && rate >= 0.05 && rate <= 1; // 🎞️ (a film's clock, server.mjs debugClock 'film': any rate, for a ramp into slow motion)
let rateChangedAt = 0, simulationAtChange = 0, timeWarpAt = -Infinity;
const simulationTime = now => simulationAtChange + (now - rateChangedAt) * simulationRate;
function setSimulationRate(rate, now) {
  simulationAtChange = simulationTime(now);
  rateChangedAt = now;
  simulationRate = rate;
}
let hop = null;
let selfMember = null;
let flowerRecord = null;
const myFlowers = () => selfMember?.signedIn && selfMember.handle && flowerRecord?.handle === selfMember.handle
  ? flowerRecord.progress : null;
let ownPadColour; // 🎨 the signed-in player's pad colour as the room keeps it (a number, null for none, undefined before it is told): it goes with the handle, not the pad (pad-colour.mjs)
const nearbyBike = (p, bikes = snapshot?.bikes) => mountTarget(bikes, p);
// 🏃 Walk onto a free skateboard and you are on it, with no key (bike.mjs steppedOn). Off one, the body must get clear of the boards before the next is stepped on, so getting off is not getting on again.
let stepArmed = true;
function stepsOnBoard() {
  if (seat < 0 || !player?.alive || player.remote!=null || player.balloon || room === BASEMENT) return false;
  if (player.bike) return (stepArmed = false);
  if (!stepArmed) { stepArmed = clearOfBoards(snapshot?.bikes, player); return false; }
  return !!steppedOn(snapshot?.bikes, player) && canBike();
}
// X drops carried gear first. With empty hands it leaves the board in place.
const ridingBoard = () => seat >= 0 && !!player?.alive && !!player.monowheel;
const dropsBoard = () => dropQueued && ridingBoard() && !holding() && !wearing();
// 🎯 The sights are up: the right button, Z, or the left trigger.
const sightsUp = () => aimMouse || keys.has('KeyZ') || (gamepad.lt > 0.06 && !ltCancelled);
// The handset is held separately from the parked vehicle rack. The room
// locates it again before granting a claim. Movement never carries ownership.
let rcEscUntil=0, lastFleet, fleet;
function rcCars() {
  if (!snapshot?.rc || focusedBowl() || liveBowl()?.bowlScheme || !isBowl(room)) return null;
  if (snapshot.rc!==lastFleet) {
    lastFleet=snapshot.rc;
    fleet=snapshot.rc.cars.map(unpackCar);
  }
  return fleet;
}
function rcReady() {
  return !!rcCars() && seat>=0 && player?.alive && !typing() && !dock && !replay &&
    !wristControls() && !radial.open && !chalkMode && !down && !holding() && !player.pole && !player.highBar;
}
function reachRemote() {
  const cars=rcCars();
  if (cars && player?.remote==null && rcReady())
    return nearbyRemote(cars,player,bowlVoyage(roomUTC()/1000));
}
// 🐻 Raxbear as a frame has her (raxbear.mjs), or null where she is not. The room moves her and decides what a hand gets.
let catRow, catNow = null, bearCall = null;
// 😺 Her mouth as she calls (the room's `cat` event): open quickly, held, and shut by the end of the sound.
function catVoice(cat, now = performance.now()) {
  const t = bearCall ? (now - bearCall.at) / bearCall.for : 2;
  return cat && t >= 0 && t < 1 ? { ...cat, voice: Math.min(1, 6 * t, 2.5 * (1 - t)) } : cat;
}
function catOf(frame = snapshot) {
  if (!frame?.cat || !isBowl(room)) return null;
  if (frame !== snapshot) return unpackCat(frame.cat);
  if (frame.cat !== catRow) catNow = unpackCat(catRow = frame.cat);
  return catNow;
}
// 🎆 A fuse this body's hand could light now (fireworks.mjs): the site, or -1.
function reachFuse() {
  if (seat < 0 || !snapshot?.fireworks || focusedBowl() || !player?.alive || holding() || player.remote != null || player.bell || reachCat()) return false;
  const n = fuseNear(player, actionRay(player).dir);
  return n >= 0 && fuseReady(snapshot.fireworks, n, snapshot.tick);
}
// Each sound of the show is made once, as late as it takes to cross the air to this ear.
let fireworkHeard = 0;
function fireworkSounds(ear) {
  const rows = snapshot?.fireworks, tick = snapshot?.tick;
  if (!rows?.length || !(tick > 0)) { fireworkHeard = tick || 0; return; }
  // (A page that has just come in hears what is in the air from now on, and none of what went before.)
  if (!(fireworkHeard > 0) || tick - fireworkHeard > 2 * HZ || tick < fireworkHeard) fireworkHeard = tick;
  for (const cue of fireworkCues(rows, fireworkHeard - 2 * HZ, tick)) {
    const late = Math.round(Math.min(1.5, Math.hypot(cue.at.x - ear.x, cue.at.y - ear.y, cue.at.z - ear.z) / 343) * HZ);
    if (cue.tick + late > fireworkHeard && cue.tick + late <= tick) sfx.firework(cue);
  }
  fireworkHeard = tick;
}
// (Focus puts her out of reach, and a hand with a snowball in it is busy.)
const reachCat = () => seat >= 0 && (!focusedBowl() || onIce() || (focusedBowl() === 'holiday' && !snowHandOf())) && !holding() && player?.remote == null && !player?.bell && nearCat(catOf(), player);
// Walk around the centre mat. The player takes the jump.
function approachHighBar(now) {
  if (player.highBar) return;
  if (!highBarOpen() || holding() || player.bike || player.boat || player.remote!=null) {
    streakNote={text:!highBarOpen() ? 'The high bar returns when the court is free' :
      'Free your hands to catch the high bar',until:now+4000};
    return;
  }
  const side=player.x<0 ? -1 : 1;
  const target=player.z<2 ? {x:side*6,z:2} : {x:HIGH_BAR.x,z:HIGH_BAR.z};
  tapWalk={...target,highBar:true,until:now+20000,last:{x:player.x,z:player.z}};
}
function trampBowlTarget() {
  return {id:'trampbowl',name:'KidLisp trampoline bowl',x:TRAMP_BOWL.x,z:TRAMP_BOWL.z,
    y:sideFloor()};
}
function approachTrampBowl(now) {
  if (!snapshot?.trampBowl || player.bike || player.boat || player.remote!=null ||
      player.seaTicks || player.highBar || liveBowl()?.bowlScheme || inTrampBowl(player.x,player.z)) return;
  const side = player.x<0 ? -1 : 1;
  const target = player.z > -2 ? {x:6*side,z:-2.5} : trampBowlStand(side);
  tapWalk={...target,side,trampBowl:true,until:now+20000,last:{x:player.x,z:player.z}};
}
// Take off from the south rail, on the line between the two bowls.
function trampBowlStand() {
  return {x:TRAMP_BOWL.x,z:-WALK.inner-.8};
}
// The address walks to the handset. Pickup still requires a press within reach.
function approachRemote(now) {
  if (!player || player.remote!=null) return;
  const car=rcCars()?.[0];
  if (!car || car.owner>=0 || holding() || player.bike || player.boat) {
    const text=!car ? 'The RC car returns when the court is free'
      : car.owner>=0 ? 'The RC car is in use' : 'Free your hands to take the RC remote';
    streakNote={text,until:now+4000};
    return;
  }
  tapWalk={x:car.rx,z:car.rz,y:0,remote:car.id,until:now+15000,last:{x:player.x,z:player.z}};
}
function pressRemote(action) {
  if (!rcReady()) return false;
  const id=player.remote ?? reachRemote()?.id;
  if (id==null) return false;
  if (player.remote==null) action='take';
  if (action==='drive' && player.rcDrive) return true;
  if (action==='back') {
    rcEscUntil=performance.now()+320;
    releaseInput();
    sfx.ringBack();
  }
  if (action==='take' || action==='drop') sfx.ringPick(id%4);
  if (action==='drive') { sfx.catchRim(); tapWalk=null; }
  send({type:'rc-control',in:room,epoch:movementEpoch,bowlTurn:liveBowl().bowlTurn ?? 0,action,id});
  return true;
}
// Only predict the driver's chassis. Gate results and times are
// always taken from the room. Each correction starts at the car's own ack.
function raceView(frame,course) {
  if (!frame?.rc || !course?.wash) return null;
  let cars=frame===snapshot ? rcCars() : frame.rc.cars.map(unpackCar);
  if (!cars) return null;
  const id=frame===snapshot ? player?.remote : frame.players?.[seat]?.remote;
  let mine=id!=null && cars[id]?.owner===seat ? cars[id] : null;
  const driving=!!(mine && (frame===snapshot ? player?.rcDrive : frame.players?.[seat]?.rcDrive));
  if (driving && frame===snapshot) {
    // Never replay a command into the cached server positions.
    cars=cars.slice();
    cars[id]=mine={...mine};
    let steps=0;
    for (const c of pending) if (c.rcDrive && c.seq>frame.acks[seat]) {
      driveCar(mine,c,course);
      if (++steps>=12) break;
    }
  }
  return {cars,mine,driving,canTake:frame===snapshot && !mine && rcReady(),record:frame.rc.record,tick:frame.tick};
}
function vehicleAction() {
  if (player?.skylight || focusedBowl() || seat < 0 || !player?.alive || player.remote!=null || player.balloon || snapshot?.duel?.holders.includes(seat)) return null;
  if (player.monowheel?.skates) return 'take off skates';
  if (player.monowheel) return 'leave ' + (player.monowheel.type || 'monowheel');
  if (room === BASEMENT) return canUseBoat(player) ? (player.boat ? 'leave boat' : 'board boat') : null;
  if (atPool() && (player.swimming || player.boat)) return player.boat ? 'leave skimboard' : 'ride skimboard';
  const bike = boardable(snapshot?.bikes, player);
  if (!bike || !canBike()) return null;
  return 'ride ' + boardType(bike);
}
// 🪞 A drone signed in as someone who walks here on another screen follows that body and looks where it looks, from just behind it. Its own stick, keys or look take it back; let go for a few seconds, it follows again.
const FOLLOW_AFTER_MS = 6000;
let following = false, followSaid = null, followLook = null, flownAt = -Infinity, followFlight = null, eyeCarried = false;
// ⏱️ Someone else's body as it is shown now: in its own steps when the server counts them (smooth whatever its link did), else on the snapshots' ticks.
// (`count`: false for a second reading in the same frame, so the wire's tally of delayed and guessed frames stays one a body a frame.)
function shownBody(i, tick, now, count = true) {
  if (snapshot?.court?.status === 'live' && !snapshot.players[i]) return {p:null, guessed:false};
  const own = bodies.sample(i, simulationTime(now), i===rival(duelPlayback.duel,seat));
  if (own && count) wire.body(own.delay, own.ahead > 0);
  return own ? { p: interpolate(bodyTracks.track(i) || history, own.tick, i, own.ahead, true), guessed: own.ahead > 0 }
    : { p: interpolate(history, tick, i, playback.ahead || 0), guessed: (playback.ahead || 0) > 0 };
}
const ownBodySeat = () => {
  const mine = selfMember?.handle?.toLowerCase();
  return mine && seat < 0 ? members.find((m) => m.seat >= 0 && m.handle?.toLowerCase() === mine)?.seat ?? -1 : -1;
};
const diagnostics = new ClientDiagnostics((sample) => {
  if (query.get('debug') === 'motion') Object.assign(sample, gyro.status());
  if (ws?.readyState === WebSocket.OPEN && ws.bufferedAmount < 2048) send(sample);
});
let longTaskObserver;
function configureDiagnostics(enabled) {
  diagnostics.enabled = enabled;
  diagnostics.reset();
  longTaskObserver?.disconnect();
  if (enabled && typeof PerformanceObserver !== 'undefined' && PerformanceObserver.supportedEntryTypes?.includes('longtask')) {
    longTaskObserver = new PerformanceObserver((list) => {
      if (!document.hidden && sheetOpen)
        for (const entry of list.getEntries()) diagnostics.longTask(entry.duration);
    });
    longTaskObserver.observe({ type: 'longtask' });
  }
}
// The connection's own log, for the offline panel: what the socket and the
// server's health said, when. Kept short.
const netLog = [];
function logNet(text, flags = {}) {
  const d = new Date();
  const when = [d.getHours(), d.getMinutes(), d.getSeconds()].map((n) => String(n).padStart(2, '0')).join(':');
  netLog.push({ when, text, ...flags });
  if (netLog.length > 40) netLog.shift();
}
const loadedPage = document.querySelector('meta[name="rax-build"]');
const bootRevision = loadedPage?.dataset.version || null;
const bootPageRevision = loadedPage?.dataset.revision || bootRevision;
const release = new ReleaseFollower(loadedPage?.content, sessionStorage);
const roomUpdate = new RejoinStatus();
let releaseNotice = initialNotice, updateStatus = null;
try { release.live = JSON.parse(loadedPage.dataset.live); } catch {}
let announcement = null, updateVoice = null, speakAfter = 0;
function updateCaption(now) {
  const v = updateVoice;
  if (!v) return null;
  // The source can finish before the limiter and output device have drained.
  const elapsed = v.words ? sfx.speakerTime(now) - v.began : 0;
  if (v.ended || (v.words && elapsed >= v.duration)) {
    updateVoice = null;
    return null;
  }
  if (elapsed < 0) return null;
  return { release:true, text:v.text, speaker:v.words ? '@jeffrey' : 'Rax',
    said:v.words ? voxWordAt(v.words, elapsed) : v.word };
}
let dingPending = release.updated || performance.getEntriesByType('navigation')[0]?.type === 'reload';
let serverStart = 0;
function installVisuals(modules) {
  const notices = modules['release-notice.mjs'];
  if (notices && typeof notices.releaseNotice !== 'function') return false;
  const sign = modules['laklok-marquee.mjs'];
  const feed = sign && sign.laklokFeed();
  if (sign && typeof feed?.tick !== 'function') return false;
  if (!view.replaceVisuals(modules)) return false;
  if (notices) releaseNotice = notices.releaseNotice;
  if (feed) {
    laklok.tick(false);
    laklok = feed;
  }
  return true;
}
let worldCues = new WorldCues(), cueHost = null;
function receiveTimeline(state) {
  if (state) worldCues.observe(state);
}
function roomUTC(now = performance.now()) {
  return connection.utcOffset === null ? Date.now() + (clockOffset || 0) : now + connection.utcOffset;
}
function trampRound() {
  return matCountdown(tide(roomUTC()/1000)).round;
}
let downSince = null; // when this outage began, for the picture's decay
// 📉 Going down, the picture comes apart: how far gone, 0 to 1, over the outage's first five seconds.
function decayOf(now) {
  if (!(sheetOpen && down)) { downSince = null; return 0; }
  if (worldCues.stopAt && roomUTC(now) >= worldCues.stopAt)
    return Math.min(1, (roomUTC(now) - worldCues.stopAt) / 5000);
  downSince ??= now;
  return Math.min(1, (now - downSince) / 5000);
}
// 📉 And with no word from the server the card breaks the picture by its depth (lens-host.mjs `lost`; 2026-12-06, @jeffrey: "when there is no word from the server / we should see visual spatial glitching on a post process shader using the depth of the scene"): 0 to 1 over six seconds, from the wire's first quiet (0.4 s, as the 'no word' line counts it) through a closed socket to the room's next welcome, and off at once then.
const roomDistortion = signalStrength();
let lostSince = null;
function lostOf(now) {
  const quiet = sheetOpen && (down || stale === room || (ws?.readyState === WebSocket.OPEN && connection.lastSnapshot !== null && now - connection.lastSnapshot > 400 && !held));
  if (!quiet) { lostSince = null; return 0; }
  if (worldCues.stopAt && roomUTC(now) >= worldCues.stopAt)
    return Math.min(1, (roomUTC(now) - worldCues.stopAt) / 6000) ** 1.3;
  lostSince ??= now;
  return Math.min(1, (now - lostSince) / 6000) ** 1.3;
}
// Hold the flight through the first snapshot and any outstanding account check.
const reducedMotion = matchMedia('(prefers-reduced-motion: reduce)');
let flightStarted = null, flightLanded = null;
function joinFlight(now) {
  if (flightStarted === null) return 0;
  if (!sheetOpen || held || down) { flightStarted = null; return 0; }
  const rise = smooth((now - flightStarted) / 230);
  if ((connection.lastSnapshot === null || signingIn()) && !gate && authState !== 'failed') return rise;
  flightLanded ??= Math.max(now, flightStarted + 230);
  const fade = smooth((now - flightLanded) / 420);
  if (fade >= 1) flightStarted = null;
  return rise * (1 - fade);
}
// 🛬 A split screen starts as one thing (2026-12-06, @jeffrey: "when split screen starts can the animation / initialization be uniform / not like one then the other"): the view already there flies in again beside the new one, and both land on the new one's first picture (pair-desk.mjs `splitFlight`).
function arrivalFlight(now) {
  const own = joinFlight(now);
  if (secondPlayer && (flightLanded !== null || (flightStarted === null && connection.lastSnapshot !== null))) splitLanded();
  return Math.max(own, splitFlight());
}
let statsShown = false, wiresSaid = false;
const chartKey = 'ac:fps-hud';
const debugLifetime = 60000;
let boxesUntil = 0;
// The chart is a shared user preference, even when Rax runs under the prompt.
// Only the local debug boxes time out.
function readStats() {
  try {
    statsShown = (window.localStorage.getItem(chartKey) ?? window.localStorage.getItem('rax-stats')) === '1';
  } catch {}
}
function setStats(on) {
  statsShown = on;
  try {
    window.localStorage.setItem(chartKey, on ? '1' : '0');
  } catch {}
}
readStats();
addEventListener('storage', event => {
  if (event.key === chartKey || event.key === null) readStats();
});
function toggleStats() { setStats(!statsShown); }
// 🧮 The host page keeps one record of its own frames (bios.mjs `acRuntime`), fresh twice a second while the meter is on.
function pageStats() {
  const record = sameOriginHost()?.acRuntime;
  return record && performance.now() - record.at < 2000 ? record.page : null;
}
function setDebugBoxes(on) {
  debugBoxes = on;
  boxesUntil = on ? Date.now() + debugLifetime : 0;
  if (ff1Player) tvWindow().raxBoxesUntil = boxesUntil;
}
let padSaid = null; // 🎮 { text, until }: the pad just touched, named for a few seconds
const padsTold = new Set(); // 🎮 the pads the server has been told of, each once a page
// Check the loaded page against the server, regardless of whether its socket survived the release.
let bootCover = document.documentElement.classList.contains('rax-boot');
let servedVersion = bootRevision?.slice(0, 7), servedCommit = null, deployPhase = 0, stageSince = null;
const releaseJSON = async (path) => {
  const response = await fetch(new URL(path, import.meta.url), { cache: 'no-store', signal: AbortSignal.timeout(4000) });
  return response.ok ? response.json() : null;
};
function playingThroughUpdate() {
  return roomUpdate.joining || !!worldCues.stopAt || !!(sheetOpen && (arcade.playing || drift.playing || scheme() || snapshot?.training ||
    snapshot?.obby || snapshot?.wave || snapshot?.schemeStartTick || snapshot?.officePatrol?.phase === 'active' ||
    balls[0]?.panels?.scheme || (snapshot?.flower && snapshot.items?.some(it=>isFlowerGun(it.id) && it.holder >= 0))));
}
let releaseTimer, releasePoll = 0;
async function installRelease(health) {
  if (!release.target || !await release.replace(health, installVisuals)) return;
  loadedPage.content = release.build;
  loadedPage.dataset.version = health.version;
  loadedPage.dataset.revision = health.pageRevision || health.version;
  loadedPage.dataset.live = JSON.stringify(release.live);
  announcement = null;
  dingPending = true;
}
async function pollRelease(pushed) {
  clearTimeout(releaseTimer);
  const poll = ++releasePoll;
  try {
    // A compatible visual starts loading directly from the room message.
    // A slower health response can supply the release notes afterwards.
    if (pushed?.pageLive) await installRelease(pushed);
    if (poll !== releasePoll) return;
    const health = await releaseJSON('./health');
    if (poll !== releasePoll) return;
    if (health) {
      if (!cueHost || cueHost === location.host) receiveTimeline(health.lifecycle);
      release.observe(health.pageBuild);
      if (release.target) await installRelease(health);
      if (poll !== releasePoll) return;
      if (health.pageBuild === release.build) {
        servedVersion = health.version?.slice(0, 7);
        servedCommit = health.commit;
        const news = release.arrive(health);
        if (news && !secondPlayer) announcement = prepareReleaseVoice(release.build, news, voice => { updateVoice = voice; });
      }
      deployPhase = health.phase || 0;
      stageSince = deployPhase && Number.isFinite(health.stageAgeMs) ? performance.now() - health.stageAgeMs : null;
      if (release.target) {
        const window = await releaseJSON('./release-window');
        // The socket can announce another build while this request is in flight.
        if (poll === releasePoll && release.target === health.pageBuild)
          release.window(window, roomUTC(), playingThroughUpdate());
      }
    }
  } catch { /* A dropped connection alone never schedules an update. */ }
  if (poll === releasePoll) {
    const watching = release.serverPlaying && release.pushed && cueHost === location.host && ws?.readyState === WebSocket.OPEN;
    const delay = release.target ? (watching ? 5000 : 800) : deployPhase ? 2000 : document.hidden ? 15000 : consoleMode || query.has('follow') ? 3000 : 5000;
    releaseTimer = setTimeout(pollRelease, delay);
  }
}
void pollRelease();
let parked = false; // The client closed the room's socket itself (back on the curtain).
let sentAway = false; // 🚪 Told to keep out (4003/4005), as an FF1 artwork copy is once its own game window joins: nothing is left to show, so no frame is drawn (2026-12-14: it kept drawing at full rate under the game, 150% CPU and the GPU pinned).
// 🧊 The picture is held through an outage (2026-12-06, @jeffrey: "when rax shuts down can my angle and such stay / like representationally so the image doesnt really change but it can go through its breakdown effects"). The socket closing under a body emptied the room at once and stood the eye at the seat's spawn, so the breakdown played over another picture. `stale`: the room whose last word is still drawn, from the close until that room's next welcome. `outageLook`: { room, x, y, z, yaw, pitch, at }, the view held on this tab, for the body set down after (kept for the tab, since a release loads the page again).
let stale = null, outageLook = (() => { try { const was = JSON.parse(sessionStorage.getItem('rax-look') || 'null'); return was && [was.yaw, was.pitch, was.at].every(Number.isFinite) ? was : null; } catch { return null; } })();
function keepLook() {
  if (seat < 0 || !player) return;
  outageLook = { room, yaw, pitch, at: Date.now(), wrist: wristOut && !replay?.held ? { tab: wristTab, page: wristPage, x: wristCursor.x, y: wristCursor.y, zoom: wristMagnification, wheel: wheelZoom } : null };
  if (player.alive && !player.skyEntry) {
    const {x, y, z} = player;
    Object.assign(outageLook, {x, y, z});
  }
  try { sessionStorage.setItem('rax-look', JSON.stringify(outageLook)); } catch {}
}
// ⌚ And the wrist with it (2026-12-06, @jeffrey: "if rax reboots when ur radio is on screen it should keep that view and mouse position etc"): up on its radio when the room went, it is up again for the body set down after, on the tab and page it was on, its pointer where it was on the face and its lens as close. (A tape being watched is not kept: the tape went with the room.) `outageLook.wrist`, kept with the look, so a release's reload has it too; a page going away mid-outage says where the pointer got to.
function raiseKeptWrist(kept) {
  if (!hasWrist() || !kept || wristXr || dock) return;
  wristOut = true; wristEntry = null;
  wristTab = ['clock', 'xyz', 'radio', 'history', ...(debugClock ? ['time'] : [])].includes(kept.tab) ? kept.tab : 'xyz';
  wristPage = Number.isInteger(kept.page) && kept.page >= 0 ? kept.page : 0;
  if (wristTab === 'scores') askScores();
  wristCursor = { x: clamp(Number(kept.x) || 0, -1, 1), y: clamp(Number(kept.y) || 0, -1, 1) }; wristCursorFor = true;
  wristMagnification = clamp(Number(kept.zoom) || 1, 1, MAX_FOCUS_ZOOM); wheelZoom = clamp(Number(kept.wheel) || 0, 0, 1); readingLastFrame = true; // (focusStep: no new reading, so nothing to put back to 1)
  skizzBackAt = performance.now();
}
addEventListener('pagehide', () => { if (outageLook || (player?.alive && !player.skyEntry)) keepLook(); });
// 📺 The wrist's own face loses its signal with the room (2026-12-06, @jeffrey: "ur radio screen should skizz out on connection / reload"; wrist.mjs wristSkizz, drawn by the view on the face's pixels): hardest as the socket goes and as the room answers again, a steady break-up between that grows with the quiet (`lost`, lostOf's), clean a second after the welcome.
let skizzCutAt = -Infinity, skizzBackAt = -Infinity, skizzNow = 0;
function skizzOf(now, lost) {
  const burst = (at, ms) => now < at ? 0 : Math.max(0, 1 - (now - at) / ms) ** 1.5;
  const waking = !lost && outageLook?.wrist && Date.now() - outageLook.at < 8000; // (the room has answered and the body is not yet set down)
  return Math.min(1, Math.max(lost > 0 ? .3 + .5 * lost : 0, waking ? .7 : 0, burst(skizzCutAt, 700), burst(skizzBackAt, 1000)));
}
let lastSeat = -1; // The seat held last time, for the next flight in.
let cornerScale = 1, shownCornerScale = 1; // The curtain crosshair's breadth, which the room follows.
let connectAttempts = 0,
  down = false,
  dustedAt = 0,
  mouseAt = null, // The free mouse's last place on the canvas (CSS px), and when.
  cursorAim = false;
// The browser can leave a broken socket OPEN across a Wi-Fi change.
const recovery = new RoomRecovery({
  health: new URL('./health', import.meta.url), log: logNet,
  paused: () => !!film || (roomUpdate.joining && ws?.readyState === WebSocket.OPEN && roomUTC() < roomUpdate.joinUntil + 500),
  restarting: () => roomUpdate.expected,
  async rejoin(health, current) {
    // An incompatible release still waits for a safe break. A network
    // interruption alone never reloads the page or loses the TV profile.
    if (health?.pageBuild) {
      // 🔁 The process that answers is a new one: its timeline replaces the old one's, whose announced stop otherwise still reads as
      // "playing through an update" here, so the page came back into the room for ten seconds and was then reloaded for the same release
      // (2026-12-19: two interruptions a deploy, measured on every page). Read first, a release's new page is taken while the room is still down.
      if (!cueHost || cueHost === location.host) receiveTimeline(health.lifecycle);
      release.observe(health.pageBuild);
      const looking = seat < 0 && lastSeat < 0, playing = playingThroughUpdate(); // 👀 (a page that never had a body here: release-follow.mjs reloadInOutage)
      if (release.target && (!release.live || health.pageLive?.base !== release.live.base) && (looking || !playing)) {
        const play = looking ? null : await releaseJSON('./release-window').catch(() => null);
        if (!current()) return;
        if (reloadInOutage({ looking, playing, window: play }) && release.take(health.pageBuild)) {
          leavingFor = 'release';
          keepLook();
          location.reload();
          return;
        }
      }
    }
    connect();
  },
});
const retryNow = () => recovery.wake();
addEventListener('online', retryNow);
addEventListener('pageshow', retryNow);
addEventListener('offline', () => { if (recovery.links) recovery.checkLinks(true); });
document.addEventListener('visibilitychange', () => { if (!document.hidden) retryNow(); });
let signal = { since: null, shown: false, cutAt: null };
const controller = new Controller({ doubleView: !!view.toggleWorldGlass });
// A kiosk can show the code before the browser exposes the first gamepad.
const tvMode = () => !!(consoleMode || controller.id);
const radial = new Radial();
// Use the touch HUD before the first gesture on a phone.
const {device:touchDevice, handheld, touchDefault} = touchProfile(iphoneDisplay, navigator,
  COARSE, window.matchMedia?.('(any-pointer: fine)').matches);
// First-person on glass. A free mouse keeps its click-to-walk controls.
const touch = new TouchPad(touchDefault || query.has('sticks') ? 'sticks' : 'tap');
touch.active = touchDefault;
// 🎮 Which hands were last on it, kept across a reload (2026-11-29, @jeffrey: "when rax restarts it doesn't remember I'm a controller user … when we do the live update"). A browser hides a pad from a page until a button is pressed on it after the page loads, so a reload showed the keys' controls and the mouse's pointer until then. 'pad' or 'keys'.
const keptHands = () => { try { return localStorage.getItem('rax-hands'); } catch { return null; } };
let padRemembered = !touchDefault && keptHands() === 'pad';
const keepHands = (hands) => { padRemembered = hands === 'pad'; try { if (keptHands() !== hands) localStorage.setItem('rax-hands', hands); } catch {} };
let pointerSource = padRemembered ? 'pad' : touch.active ? 'touch' : 'mouse';
if (padRemembered) touch.active = false;
const PAD_MEMORY_MS = 6000; let padSeenAt = null;
// Pen strokes and a free mouse share the gesture reader. Neither should
// switch the HUD, place a phone keyboard or steal WASD from a desktop.
const touchHUD = () => pointerSource === 'touch' && touch.active;
const controlMode = () => pointerSource === 'pad' ? 'pad' : touchHUD() ? 'touch' : 'keys';
function useControls(source) {
  // A stylus can draw on glass without changing the selected controls.
  if (source === 'pen' && handheld) return;
  if (source === 'pen' || (source === 'touch' && !handheld)) source = 'mouse';
  if (source !== 'mouse' && source !== 'pad' && source !== 'touch') return;
  if (pointerSource === source) {
    if (source === 'mouse' && !freeCursor) touch.active = false;
    return;
  }
  pointerSource = source;
  touch.scheme = source === 'touch' || query.has('sticks') ? 'sticks' : 'tap';
  if (source === 'touch') tapWalk = tapShot = null;
  keepHands(source === 'pad' ? 'pad' : 'keys');
  if (source === 'pad') {
    for (const button of touch.pressed.values()) if (button.code) pressKey('keyup', button.code, button.key);
    touch.reset();
    touch.active = false;
    tapWalk = tapShot = null;
    sightDrag = null;
    clearMouseHover();
  } else {
    touch.active = source === 'touch' || freeCursor;
  }
}
let lastPadButtons = 0;
const lastPadAxes = [0, 0, 0, 0, 0, 0];
for (const type of ['pointerdown', 'pointermove']) {
  canvas.addEventListener(type, e => {
    if (type === 'pointermove' && !e.movementX && !e.movementY) return;
    useControls(e.pointerType);
  });
}
// 💓 (Heard from the chest, so from a third-person camera, a drone or a death show it is further off and to a side: sfx.mjs heartHeard.)
const playFootfall = (strike,wetStep,snow) => {
  const slab = platformSlab();
  if (canSpray()) sfx.canRattle(strike.travel);
  if (snow) sfx.crunch(strike);
  else if (!wetStep) sfx.footfall(strike, slab && player ? slabOut(slab,player.x,player.z) : 0);
};
let swimChimed = false;
const playVitals = (beat, inhale, bpm, innerPulse, monitor, panic) => sfx.vitals(beat, inhale, bpm, player && !innerPulse ? { x: player.x, y: player.y - .55, z: player.z } : null, monitor, panic);
// 🪟 One window sounds (2026-12-05, @jeffrey: "resource sharing across multiple windows"): with four of the Mac app's open on one room, each ran the whole of the room's sound and the room was heard four times over. The windows of one origin share a lock (Web Locks); the one last focused takes it from whichever has it, and the rest are quiet with their sound's clock stopped. One that closes hands it to the next in line. (`?sound=all` or no Web Locks: every window sounds, as before.)
let soundsHere = true, soundTurn = 0, soundQueued = null;
function soundLost() {
  voxLeave();
  announceTower(null);
  soundsHere = false;
  sfx.quiet();
  sfx.audio?.suspend?.().catch(() => {});
}
function holdSound(take) {
  if (take && soundsHere && soundTurn) return; // (already this window's)
  const turn = ++soundTurn;
  soundQueued?.abort();
  soundQueued = take ? null : new AbortController();
  navigator.locks.request('rax-sound', take ? { steal: true } : { signal: soundQueued.signal }, () => {
    if (turn !== soundTurn) return;
    soundQueued = null;
    soundsHere = true;
    if (sfx.audio && sfx.audio.state === 'suspended' && listeningToWorld() && !document.hidden) sfx.audio.resume().catch(() => {});
    return new Promise(() => {}); // (kept until another window takes it, or this one closes)
  }).catch((error) => {
    if (turn !== soundTurn) return;
    soundLost();
    // (Taken by a window that was focused: wait in line for it back, on the next task.) 🔁 Only then, and never from inside the refusal itself (2026-12-09): a page going away, its frame reloaded for a new build while the one replacing it took the lock, is refused every request at once, and asking again from the refusal's own microtask asked forever, so the event loop never turned again. The Mac app's page process spun at 100% under the prompt and answered nothing. A gone page runs no timers, so that loop now ends.
    if (error?.name === 'AbortError') setTimeout(() => { if (turn === soundTurn) holdSound(false); }, 0);
  });
}
const sfx = new Sfx({ audible: () => listeningToWorld() && !document.hidden && soundsHere, clock: () => roomUTC(),
  musicClock: () => netClock ? Date.now()+clockOffset : roomUTC() });
const towerVoice = createVoice({ audio: () => sfx.audio, output: () => sfx.output, clock: roomUTC });
const announceTower = towerAnnouncer(towerVoice);
const padPlayback = new PadPlayback(sfx,kick.pad);
const duelPlayback = new DuelPlayback();
let saberPreview = null, readyMove = null;
function swingSound(name,at) {
  sfx.noise(.17,{place:at,from:4100,to:name==='parry'?1900:320,volume:.08});
}
function saberSound(event) {
  if (event.type==='saberMove') return swingSound(event.name,event.at);
  const hz=event.type==='hit' ? 932 : event.seat==null ? 1175 : 1568;
  for (const ratio of [1,1.011,2.71])
    sfx.voice(hz*ratio,.53/ratio,{place:event.at,type:'sine',attack:.002,volume:.095/ratio});
}
function receivePads(run,tick,ack,life,now) {
  padPlayback.receive(run,{tick,seat,ack,life,rate:simulationRate,now,roomTick:matClock.tick(now) ?? tick});
}
const stepChimes = windChimes();
const ringBell = (at, step, strength, hand) => sfx.windBell(at, step, strength, hand);
let pianoVoice = 0; // 🎛️ what the room has the walkway's piano voiced as: a General MIDI program, 0 to 127 (bell-grip.mjs)
const walkwayPiano = createWalkwayPiano(sfx);
const ringStone = (cell, strength, id) => sfx.stone(cell, strength, id === seat);
const stepPads = musicPads(), ringPad = (at, step, strength, place, id) => walkwayPiano.on(id, at, step, strength, place), releasePad = id => walkwayPiano.off(id);
sfx.onScore = (hz) => scoreNote(zoomNotes, hz, performance.now()); // 🎼 (what the camera's line sings is marked on the bottom line)
const mouseSound = new MouseSound(sfx, { locked: () => document.pointerLockElement === canvas }).attach(document);
if (globalThis.navigator?.locks?.request && !ff1Player && new URLSearchParams(location.search).get('sound') !== 'all') {
  soundsHere = false;
  holdSound(document.hasFocus());
  for (const type of ['focus', 'pointerdown', 'keydown']) addEventListener(type, () => holdSound(true), true);
}
// 🗣️ The game's calls, spoken in @jeffrey's own voice (voice.mjs): each goal is said once as it comes up, on the beat of the room's clock, and the last five seconds before a bell are counted on their seconds.
// 🔇 No spoken lines (2026-11-29, @jeffrey: "can we remove the jeffrey utterances … altogether other than the scream"): the voice is a quiet one with the same calls, so the goal is shown and nothing is said, and no caller's picture comes up. (createVoice, voice.mjs, is there to put back.)
const voice = { goal: (goal) => goal, say() {}, saying: () => null, drop() {}, warm: async () => {}, has: () => false, load: async () => null };
const notepatScreen = createNotepatScreen({
  at: kioskPlan('lobby').find(p => p.id === 'yard-notepat'), sfx,
  audible: () => room === 'lobby' && sheetOpen && !document.hidden && soundsHere,
  clock: () => roomUTC() + (connection.rtt || 0) / 2, send: message => send(message),
});
// 🍎 AC's native app starts a page's sound itself once the page has booted (it may play with no gesture), by the word AC's own pages answer to. Standing alone, rax answers to it too, so its sound comes back after the app loads it afresh. (Under the prompt the prompt's page has the word.)
try { if (window.parent === window && !window.AC) window.AC = { startAudio: () => { void sfx.wake(); return { state: sfx.audio?.state || 'suspended' }; } }; } catch {}
// Two walls run real KidLisp: $roz on the far wall, $bop on the left.
// The room says which $code is on each wall; a change loads the new one.
const walls = [];
const wallCodes = {};
let wallRes = { north: 64, west: 64 };
function setWalls(spec = {}, res = wallRes) {
  for (const [face, code] of Object.entries(spec)) {
    const cols = res[face] || 64;
    if (wallCodes[face] === `${code}@${cols}`) continue;
    wallCodes[face] = `${code}@${cols}`;
    kidlispWall(code, { width: cols, height: Math.round((cols * 9) / 16), logical: 192 }) // (a wall is far off and large: its program runs on 192 across, not 320)
      .then((w) => {
        if (wallCodes[face] !== `${code}@${cols}`) return;
        const i = walls.findIndex((x) => x.face === face);
        const entry = { ...w, code, face };
        if (i >= 0) walls[i] = entry;
        else walls.push(entry);
      })
      .catch((e) => console.info(`KidLisp wall $${code}:`, e.message));
  }
}
// The walls and the floating cube of KidLisp are retired for now: the room
// is bare, the walls stay plain, and the cube is gone. The wall machinery
// above stays for when a room asks for them again.
const cube = [];
// Standing KidLisp screens: a `$code` prompt stands that piece on the field.
// The room lists them. A screen's program runs here at the pixel grid the
// view asks for (`want`, from how far the eye is: screen-lod.mjs), one
// program per screen and grid so each screen receives its own input.
let screens = [];
const screenPrograms = new Map(); // per-screen grid → program, or null while it loads
const screenSources = new Map(); // code → source, fetched once
let screenLoads = 0;
const screenRetry = new Map();
function screenProgram(s) {
  const { code, want: cols } = s, key = `${s.programKey}@${cols}`;
  if (screenPrograms.has(key) || screenLoads >= 4 || performance.now() < (screenRetry.get(key) || 0)) return;
  screenLoads++;
  screenRetry.delete(key);
  screenPrograms.set(key, null);
  kidlispWall(code, { width: cols, height: screenRows(cols), source: screenSources.get(code) || null })
    .then((w) => {
      screenSources.set(code, w.source);
      // Start from the picture the coarser (or finer) grid was showing.
      const old = screenPrograms.get(`${s.programKey}@${s.cols}`);
      if (old) carryPixels(old.pixels, old.width, old.height, w.pixels, w.width, w.height);
      w.usedAt = performance.now();
      screenPrograms.set(key, w);
    })
    .catch((e) => {
      screenPrograms.delete(key);
      screenRetry.set(key, performance.now() + 15000);
      console.info(`KidLisp screen $${code}:`, e.message);
    }).finally(() => { screenLoads--; });
}
function setScreens(list) {
  // Keep the same objects for screens that stay, so their frame caches hold.
  // A screen stood on the car before 2026-11-18 is shown beside it.
  screens = list.map((s) => Object.assign(screens.find((o) => o.id === s.id) || {}, s, hasCar() ? clearOfCar(s.x, s.z) : null));
}
// Render instances keep their last grid when the same screen changes from
// local to neighbouring scenery. Simulation and input still use room-local positions.
const screenInstances = new Map();
function visibleScreens(blocks) {
  const list = [], seen = new Set();
  function place(id, source, dx, dy, dz) {
    for (const s of source || []) {
      const key = id + '/' + s.id;
      seen.add(key);
      let instance = screenInstances.get(key);
      if (!instance || instance.code !== s.code) {
        instance = { id: key, code: s.code, programKey: key + "/" + s.code };
        screenInstances.set(key, instance);
      }
      const at = id === 'lobby' || aloft(id) || id === BASEMENT ? clearOfCar(s.x, s.z) : s;
      Object.assign(instance, { x: at.x + dx, y: dy+(s.y||0), z: at.z + dz, yaw: s.yaw });
      list.push(instance);
    }
  }
  place(room, screens, 0, 0, 0);
  for (const b of blocks) place(b.id, b.screens, b.dx, b.dy || 0, b.dz);
  for (const id of screenInstances.keys()) if (!seen.has(id)) screenInstances.delete(id);
  return list;
}
function tendScreens(now, list) {
  for (const s of list) if (s.want) screenProgram(s);
  for (const [key, w] of screenPrograms) if (w && now - w.usedAt > 8000) screenPrograms.delete(key);
}
// What the face cam reacts to: when you were hurt and from which side, when
// to grin.
const face = { hurtAt: -1e9, hurtSide: 0, grinAt: -1e9 };
// The server's wall clock, learned from snapshots (the fastest arrival is the
// best estimate), so every player hears the beat land together.
let clockOffset = null;
// 🕰️ The clock everyone keeps is aesthetic.computer's own (/api/clock: the one a piece reads as clock.time), asked five
// times over and believed where the answer came back soonest, as the middle of that asking. Every page is then within a
// few milliseconds of every other, wherever it is and however far its room is from it. Asked again every five minutes;
// until it answers (or where it cannot be reached) the room's own word of the time stands in.
let netClock = false;
const CLOCK_URL = /(^|\.)aesthetic\.computer$/.test(location.hostname) ? '/api/clock' : 'https://aesthetic.computer/api/clock';
async function syncClock() {
  // 🕰️ Under the prompt the page already keeps the network's time (bios.mjs `acClock`): one clock for the window, and no asking twice.
  const shared = hosted && sameOriginHost()?.acClock;
  if (shared) { clockOffset = shared.now() - Date.now(); netClock = true; return; }
  let best = null;
  for (let n = 0; n < 5; n++) {
    try {
      const t0 = performance.now(), d0 = Date.now();
      const res = await fetch(CLOCK_URL, { cache: 'no-store' }), at = new Date(await res.text()).getTime(), took = performance.now() - t0;
      if (res.ok && Number.isFinite(at) && (!best || took < best.took)) best = { took, offset: at - (d0 + took / 2) };
    } catch { break; }
  }
  if (best) { clockOffset = best.offset; netClock = true; }
}
syncClock();
setInterval(syncClock, 5 * 60 * 1000);
const tones = new SpatialTones(sfx);
// Items are carried and run over, so only the rest collide.
let solidList = [],
  solidFrom = null;
function solids() {
  if (solidFrom !== objects) {
    solidFrom = objects;
    solidList = objects.filter((o) => !o.item);
  }
  return solidList;
}
// Every object's oscillators, placed in the room.
// 👹 Each flying head has a little voice of its own, placed where the head is (SpatialTones: HRTF), so they are heard coming: from behind, from above, from which side. A buzzing chatter in short bursts, each head at its own pitch and its own pace.
const headVoices = new Map();
// 🌫️ What the world is doing at the ear, for the bed under everything (sfx.mjs ambientMix; 2026-11-29, @jeffrey: "also we need more dynamic ambient tones"): the air there and which side it comes from, the weather, how high and how open the ear is (out over a roof's edge, or in the clock tower's lee), the sun, the body's going, and the danger.
function ambientState(at, f, ocean) {
  const place = placeOf(room) || { x: 0, z: 0 }, day = sun(skyPhase());
  const air = weather && at.y >= 0 && !scheme() ? airAt(weather, at.x + place.x, at.y, at.z + place.z, Date.now() / 1000, { day }) : null;
  const wind = air ? Math.hypot(air.x, air.y, air.z) : 0, roof = platformSlab();
  const lee = PLAIN_ROOF ? 0 : Math.max(0, Math.min(1, 1 - (Math.hypot(at.x - CLOCK.x, at.z - CLOCK.z) - CLOCK.r) / 8));
  const rail = roof?.ship ? (at.y > 0 ? edgeProximity(roof, at.x, at.z, !!snapshot?.trampBowl) : 0) : undefined;
  const rim = rail ?? (roof && at.y > 0 ? clamp(1 - slabEdge(roof, at.x, at.z) / 6, 0, 1) : 0);
  const exposure = (roof ? 0.25 + 0.4 * Math.min(1, Math.max(0, at.y) / 15) + 0.35 * rim : 0.15) * (1 - 0.7 * lee);
  const body = seat >= 0 ? (player?.alive !== false ? player : null) : freecam;
  let near = Infinity; for (const [, x, y, z] of snapshot?.heads || []) near = Math.min(near, Math.hypot(x - at.x, y - at.y, z - at.z));
  return { surf: ocean ? (ocean.iced ? 0 : surfAt(ocean,at)) : undefined, // (a frozen sea has no surf)
    time: performance.now() / 1000, wind, gust: weather?.gust, rain: weather?.rain, snow: weather?.snow, height: at.y, exposure, rail, day,
    side: wind > 0.05 ? (air.x * f.z - air.z * f.x) / wind : 0, // (from the ear's right, as the panners hear it: forward × up)
    speed: body ? Math.hypot(body.vx || 0, body.vz || 0) : 0, fall: body && !body.onGround ? Math.abs(body.vy || 0) : 0,
    near, heads: snapshot?.heads?.length || 0, waiting: snapshot?.heads && snapshot.armed && !snapshot.boss && !snapshot.left ? 1 : 0,
    health: seat >= 0 && player?.alive ? player.health : undefined };
}
const rotorFrequency = t => 132 + 6 * Math.sin(t * 39);
const rotorGain = t => .5 + .16 * Math.sin(t * 46);
function headTones(heads) {
  const out = [];
  const live = new Set();
  for (const [id, x, y, z, , kind = 'head', stage = 0] of heads) {
    live.add(id);
    let voice = headVoices.get(id);
    if (!voice || voice.kind !== kind || voice.stage !== stage) {
      const n = Number(String(id).replace(/\D/g, '')) || 0;
      const red = kind === 'head' && !String(id).startsWith('bot:');
      const rate = kind === 'gnat' ? 18 : kind === 'anvil' ? 3 : kind === 'brass-molar' ? [2, 5, 11][stage] || 2 : 2;
      const base = (kind === 'gnat' ? 200 : kind === 'bishop' ? 150 : 70) + (n * 11 % 35);
      const pulse = red ? t => munchEnvelope(jawPhase(t, n)) : t => (1 + Math.sin(t * rate)) / 2;
      voice = ENEMIES[kind]?.voice ? { kind, stage, ...ENEMIES[kind].voice } : { kind, stage, wave: kind === 'bishop' ? 'triangle' : 'sawtooth',
        frequency: t => base + (red ? 260 : base * 0.35) * pulse(t),
        gain: t => 0.45 + (red ? 2.1 : 0.9) * pulse(t) };
      headVoices.set(id, voice);
    }
    out.push({ key: 'head:' + id, x, y, z, ...voice });
  }
  for (const id of headVoices.keys()) if (!live.has(id)) headVoices.delete(id);
  return out;
}
let claimedAt = 0;

let holdTime = 0,
  holdSpent = false,
  devLog = [];
// Behind the curtain the camera looks into a corner, so two walls, the
// ceiling and the dotted floor all show and the room reads as a room.
const DRONE_HOME = { x: -3, y: 2.1, z: -WORLD + 2, yaw: 28, pitch: -7 };
let freecam = { ...DRONE_HOME };
// Passive cameras never publish a drone. Only the TV cycles through walkers.
const tvGuest = tvGuestDirector(), tvAttract = tvAttractDirector();
let attract = null;
let ghostOf = -1, watchOnly = false;
let guestMode = 'orbit', guestViewAt = -Infinity;
let guestPose = null, hopping = null, eyeZoom = 1;
let mirroredScreen = null, focusSaid = null, focusAt = -Infinity;
const liveSubject = m => m.seat >= 0 && !m.idle && snapshot?.players[m.seat]?.alive;
// A missing roster is normal while opening or reconnecting. Never infer
// permission to pilot a drone from the absence of a player or a handle.
const bowlEye = () => room === STAGE && seat < 0 && !inHeadset && !film && !held && !addressVisit &&
  !(myEye && snapshot?.training?.eye === myEye) &&
  !(selfMember?.drone && selfMember.handle && !selfMember.signedIn);
const guestInBowl = () => watchOnly && bowlEye() && !selfMember?.handle;
const guestControls = () => guestInBowl() && sheetOpen && sheetShown && !blueprint && !globalThis.liveSubjectSeat &&
  !titleControls() && !typing() && !radial.open && !down && !deckOut() && !dock && !guestPair?.checking && !guestPair?.userCode;
function nextGuestShot() {
  if (!guestControls()) return;
  hopping = guestPose && !reducedMotion.matches ? { from: guestPose, at: performance.now() } : null;
  if (guestMode === 'orbit') guestMode = ghostOf < 0 ? 'overview' : 'chase';
  else if (guestMode === 'chase') {
    const active = members.filter(liveSubject);
    const next = active[active.findIndex(m => m.seat === ghostOf) + 1];
    if (next) ghostOf = next.seat;
    else guestMode = 'overview';
  } else {
    guestMode = 'orbit';
    ghostOf = members.find(liveSubject)?.seat ?? -1;
  }
}
// B moves the requesting eye at the peak of the warp, beside a targeted drone or home.
const WARP_MS = 700;
let warp = null;
// 🛰️ Orbit (2026-11-30, @jeffrey: "after locking on can we have a 'orbit' button"): locked on, a drone's A (O on keys) circles what it is locked on to, at the distance and height it has now, looking at it the while. A stick touched, the lock let go, or A again, and it flies as it was.
let orbiting = null; // { id, angle, radius, height, at }
function toggleOrbit() {
  if (orbiting || seat >= 0 || !lockOn) return void (orbiting = null);
  const c = spotOf(lockOn.id);
  if (!c) return;
  orbiting = { id: lockOn.id, angle: Math.atan2(freecam.x - c.x, freecam.z - c.z), radius: Math.max(1.5, Math.hypot(freecam.x - c.x, freecam.z - c.z)), height: freecam.y - c.y, at: performance.now() };
}
function warpMessage(text) {
  scrollback.push({ at: performance.now(), name: 'warp', seat: -1, text });
}
const peerWarpHint = new PeerWarpHint();
let warpHintRoom = null;
function aimedWarpPeer() {
  const id = lockOn?.id || focusObject?.id;
  if (id) return id.startsWith('eye:') ? id : null;
  return warpHintRoom === room && peerWarpHint.retainedAt(performance.now()) &&
    aimTargets.get(peerWarpHint.id)?.peerWarp ? peerWarpHint.id : null;
}
function startWarp(peerId = null, respawning = false) {
  if (seat >= 0 || warp || crashed || (!respawning && scheme()) || !sheetOpen || ws?.readyState !== WebSocket.OPEN || !snapshot) return;
  warp = { at: performance.now(), moved: false, peerId, room };
  if (peerId) {
    orbiting = nearing = followFlight = touring = null;
    inputAt = flownAt = warp.at;
  }
  sfx.warp();
}
function stepWarp(now) {
  if (!warp) return 0;
  const t = (now - warp.at) / WARP_MS;
  if (t >= 0.5 && !warp.moved) {
    warp.moved = true;
    if (seat >= 0 || warp.room !== room || ws?.readyState !== WebSocket.OPEN || crashed || held) { warp = null; return 0; }
    let to = DRONE_HOME;
    if (warp.peerId) {
      const peer = drones.get(warp.peerId.slice(4));
      if (!peer || peer.room !== room || now - peer.at >= 1500 || reachableActorDistance(warp.peerId, peer) === null) {
        warpMessage('Drone is no longer in reach.');
        warp = null;
        return 0;
      }
      // Check and land at the same reported pose. Visual interpolation
      // can trail the peer by several frames during the warp.
      const pose = peer;
      const obstacles = [...droneObstacles(), ...(snapshot?.players || []).filter(p => p?.alive).map(bodyBox),
        ...[...drones.values()].filter(d => d.id !== peer.id && now - d.at < 1500).map(d => watcherBox(droneAt(d, now)))];
      to = peerWarpPose(pose, obstacles, DRONE_R);
      if (!to) { warpMessage('No room beside that drone.'); warp = null; return 0; }
    }
    selectTarget(null);
    freecam = { ...to, vx: 0, vy: 0, vz: 0 };
    yaw = to.yaw; pitch = to.pitch;
    droneRoll = 0;
    inputAt = flownAt = now;
  }
  if (t >= 1) return (warp = null), 0;
  return 0.9 * Math.sin(Math.PI * t);
}
// 💥 A drone that flies into something goes up (2026-11-30, @jeffrey: "if the drone contacts objects it explodes … and counts as a death"): the land, a building's or a room's solid, a thing lying about, a body or another drone. The room is told (server.mjs 'crash'): it bursts for everyone, is counted under the drone's name, and the eye waits where it hit for two seconds before it is warped home.
const DRONE_R = 0.35;
let crashed = null;
function watchDroneDeath(point, now, impact) {
  if (crashed || seat >= 0 || !point) return;
  // Detach every camera that could otherwise carry this eye past its own explosion.
  comeOut();
  pointScreen('lift');
  releaseInput();
  selectTarget(null);
  orbiting = nearing = followFlight = touring = warp = null;
  if (following) { following = false; followSaid = null; send({ type: 'follow', on: false }); }
  const heading = yaw;
  const out = direction(heading + 180, 22);
  const distance = Math.max(.15, airFrom(point, out, 2.4) - .05);
  crashed = { at: now, camera: { ...along(point, out, distance), yaw: heading, pitch: -22, roll: 0, zoom: 1 } };
  freecam = { ...freecam, x: point.x, y: point.y, z: point.z, vx: 0, vy: 0, vz: 0 };
  inputAt = flownAt = now;
  notice = impact ? 'CRASHED' : 'SHOT DOWN';
}
function droneObstacles() {
  const slab = platformSlab(), time = (snapshot?.tick || 0) / HZ;
  const boxes = [...fixedBoxes(), ...objectBoxes(solids(), time)];
  if (slab && !slab.fieldKey && room !== DIVE_ROOM) boxes.push(...cityBoxes(half())); // (🤿 no tower under the cliff: its basin is where the tower would be)
  else if (!slab) boxes.push(...wallsOf(half()).filter((_,i) => !openEdges()?.includes(SIDES[i])));
  return boxes;
}
function droneHit(from, to) {
  const dx = to.x - from.x, dy = to.y - from.y, dz = to.z - from.z, len = Math.hypot(dx, dy, dz);
  if (len < 1e-4) return null;
  // (The land, or a floor of the tower: the eye coming down on to it.)
  const land = platformSlab()?.ship ? -Infinity : platformSlab() ? -TOWER_DROP + 0.15 : FLOOR + 0.01; // (round a roof the land is the street, far down; elsewhere the floor)
  if (from.y > land && to.y <= land) return to;
  const hit = droneSolidHit(from, to, droneObstacles());
  if (hit) return { ...hit, solid: true };
  const now = performance.now();
  for (const d of drones.values()) {
    if (now - d.at > 1500) continue;
    const o = droneAt(d, now);
    if (o && Math.hypot(to.x - o.x, to.y - o.y, to.z - o.z) < 2 * DRONE_R && Math.hypot(from.x - o.x, from.y - o.y, from.z - o.z) >= 2 * DRONE_R) return to;
  }
  return null;
}
let freecamPlaced = false;
let lookAt = 0, lookSaid = ''; // When and what this eye last told the room of itself.
// 🛸 The devices out in this room, by their bodies' seats (server.mjs tellDevices; never this page's own), and when and what this page last said of its own.
const liveFollow = liveFollowDirector();
const liveGroup = liveGroupDirector(), liveWristShot = wristDirector(), zoomWristShot = wristDirector(), liveZoom = zoomDirector();
let devices = new Map(), deviceAt = 0, deviceSaid = '';
// (`devicesDown`: whose was shot down, this page's own too, and until when by this page's clock.)
const devicesDown = new Map(), deviceDownLeft = (who, now = performance.now()) => Math.max(0, (devicesDown.get(who) || 0) - now);
// Just arrived and not seated yet (the seat waits for a signed-in handle):
// that is joining, not watching, so none of the spectator's mode shows.
let joiningUntil = 0;
// 🔐 Signing in is a state of its own, not seven seconds on a clock: from the socket opening until the room gives this page its seat, shows it the gate, or says the check failed (`auth`). The room says when the check is slow (it has just restarted and knows nobody yet). Until one of those the page is neither a body nor a drone, and says which it is waiting for (the goal, below).
let authState = null, authTries = 0, joinAt = 0;
const signingIn = () => seat < 0 && !gate && authState !== 'failed' && accountExpected() && !selfMember?.canTakeBody && !query.has('film') && ws?.readyState === WebSocket.OPEN && performance.now() - joinAt < 40000;
const joining = () => !addressVisit && seat < 0 && (performance.now() < joiningUntil || signingIn());
// 🪪 What the seat waits for: 'account' (nobody is signed in) or 'handle'
// (signed in, no handle yet). Until then the visitor flies over and looks.
let gate = null;
// 📱 Signed out and looking on, a phone can sign this tab in (pair-desk.mjs).
const pairDesk = createPairDesk();
const pairVoice = createPairVoice(sfx);
document.addEventListener('visibilitychange', () => { if (document.hidden) pairVoice.clear(); });
addEventListener('pagehide', pairVoice.clear);
let gamepad;
// FF1 can lose persistent storage during a refresh. Keep the two halves
// together in the current seat's tab. Never combine two different owners.
function tvProfile() {
  let owner, grant;
  try {
    owner = localStorage.getItem('rax-owner');
    grant = localStorage.getItem('rax:tv-grant');
  } catch {}
  if (owner && grant) return {owner, grant};
  if (ff1Player) try {
    const saved = JSON.parse(sessionStorage.getItem('rax:tv-profile'));
    if (saved?.owner && (!owner || owner === saved.owner)) return saved;
  } catch {}
  return {owner, grant};
}
function keepTV(owner,grant) {
  if (!owner || !/^[a-f0-9]{64}$/.test(grant || '')) return;
  try { sessionStorage.setItem('rax:tv-profile',JSON.stringify({owner,grant})); } catch {}
  try {
    localStorage.setItem('rax-owner',owner);
    localStorage.setItem('rax:tv-grant',grant);
  } catch {}
}
function forgetTVHere(reload) {
  try { localStorage.removeItem('rax:tv-grant'); } catch {}
  try { sessionStorage.removeItem('rax:tv-profile'); } catch {}
  if (reload) location.reload();
}
// 🚪 Signing this view's player out from the pad: Back and Start held together (controller.mjs; 2026-12-19, @jeffrey: "so i can log out of rax on tvs / with controller"). A television forgets the sign-in a phone gave it, as `forget tv` at the prompt does. A page that holds an account signs it out. A screen a phone signed in for this visit alone only loads again, and is a guest.
let signingOut = false;
function signOut() {
  if (signingOut || !selfMember?.handle) return;
  signingOut = true;
  const { grant } = tvProfile();
  if (ff1Player && grant) {
    const home = ws?.readyState === WebSocket.OPEN && ws.url.startsWith('wss://') &&
      ['rax.ac', 'aesthetic.computer'].includes(new URL(ws.url).hostname.replace(/^p[2-4]\.rax\.ac$/, 'rax.ac'));
    if (home) send({ type: 'forget-tv', grant }); // (the server forgets it too and says so, and this view loads again on its word: 'forget-tv', below)
    setTimeout(forgetTVHere, 1500, true); // (a slow line is not waited for: the television's own copy goes, and it comes up signed out)
    return;
  }
  const host = sameOriginHost();
  if ((host?.acTOKEN || host?.acUSER) && typeof host.acLOGOUT === 'function') return void host.acLOGOUT(); // (under the prompt the sign-in is the host's)
  if (location.origin === 'https://rax.ac' && window === top && !secondPlayer && !window.raxSteam && accountExpected())
    return void promptAccount('logout');
  location.reload();
}
// The renderer owns placement and ink. The browser owns link semantics,
// keyboard focus and the actual tap target, including in a split screen.
const handleButton = document.getElementById('trial-handle');
const handleCue = handleAlert(sfx);
let trialBopped = false, guestPlay = false, accountUnlock = false;
// A choice belongs to this view, including through a reconnect or a trip
// to Prompt. A fresh TV always opens on the eye, even in split screen.
let tvTrial = null;
const trialPage = () => sheetOpen &&
  !query.has('film') && !addressVisit && !visitPaint && !visitGarden && (!visitRack || fieldDoor(visitRack)) &&
  !window.raxSteam && !globalThis.liveSubjectSeat &&
  (room === STAGE || room === GIB_ROOM);
// connect() can run before the first controller frame, or under Prompt.
const wantsTrial = () => trialPage() && (tvTrial ?? (!consoleMode && !ff1Player && !secondPlayer &&
  (room !== STAGE || !readGamepads(padBrowser()).some(p => p?.connected && p.id && p.axes.length >= 2))));
const tvGuestBody = () => tvMode() && selfMember?.trial && !selfMember.signedIn && !selfMember.handle;
function watchAsGuest() {
  if (room === GIB_ROOM) setTimeout(() => travel(STAGE, false), 0);
  else if (!send({type:'guest-watch'})) return;
  tvTrial = false;
  trialBopped = false;
  handleCue.clear();
  guestMode = 'orbit';
  eyeZoom = 1;
}
const guestNeedsHandle = () => selfMember?.trial && !selfMember.handle;
function remindGuest(reason) {
  if (!guestNeedsHandle()) return false;
  if (!document.hidden) handleCue.remind(reason, performance.now());
  return true;
}
document.addEventListener('visibilitychange', () => { if (document.hidden) handleCue.clear(); });
handleButton.onclick = () => { if (!handleButton.hidden) requestHandle(); };
function requestHandle() {
  if (!selfMember?.trial || selfMember.handle || handleCue.opening) return;
  handleCue.open();
  releaseInput();
}
function openHandleAccount() {
  if (!selfMember?.trial || selfMember.handle || !sheetOpen || document.hidden) return;
  if (locked()) {
    accountUnlock = true;
    document.exitPointerLock();
  }
  if (!selfMember.signedIn) return askAccount('account','signup',true);
  // The standard Prompt shares this game's session and offers Create
  // handle to verified users. Keep the body alive underneath it.
  if (paper) return paper.show();
  const host = sameOriginHost();
  if (hosted && host?.acSEND) {
    leave();
    host.acSEND({type:'jump',content:{piece:'prompt~handle '}});
    return;
  }
  askAccount('handle');
}
function showHandleControl(bounds) {
  handleButton.hidden = !bounds;
  handleButton.toggleAttribute('data-opening',handleCue.opening);
  if (!bounds) return;
  const {left,top,width,height,label} = bounds;
  if (handleButton.ariaLabel !== label) handleButton.ariaLabel=label;
  Object.assign(handleButton.style,{left:left+'px',top:top+'px',width:width+'px',height:height+'px'});
}
const facecamButton = document.getElementById('facecam-switch');
const facecamStatus = document.getElementById('facecam-status');
// A named preview borrows only a public haircut and palette. It never
// changes the player, session, seat or the character seen by the room.
let puppetLook = null;
function previewLook(handle) {
  const look = puppetLook = handle ? {handle} : null;
  if (look) handleColors(handle).then(colors => { look.colors = colors; });
}
if (visitFacecam) previewLook(visitFacecam.handle);
const puppets = livePuppets();
const facecam = createFacecam({
  preview:!!visitFacecam,
  available:() => sheetOpen && sheetShown && !document.hidden && !inHeadset && !film &&
    seat >= 0 && !down && ws?.readyState === WebSocket.OPEN,
  canShare:() => selfMember?.signedIn && selfMember.handle && selfMember.seat === seat && snapshot?.court?.status !== 'live',
  publish:pose => send({type:'facecam-pose', in:room, pose}),
  announce(text) {
    facecamStatus.textContent = text;
    streakNote = {text, until:performance.now()+3000, color:0x84ffcf};
  },
});
const puppetKey = () => !!visitFacecam || facecam.ownsKey;
function showFacecamControl(bounds) {
  if (!bounds) {
    if (!facecamButton.hidden) facecamButton.hidden = true;
    return;
  }
  if (facecamButton.hidden) facecamButton.hidden = false;
  const label = facecam.capturing ? 'Stop facecam' : facecam.publicK ? 'Start live puppet' : 'Start facecam';
  if (facecamButton.ariaLabel !== label) facecamButton.ariaLabel = label;
  const {left,top,width,height} = bounds;
  Object.assign(facecamButton.style,{left:left+'px',top:top+'px',width:width+'px',height:height+'px'});
}
facecamButton.onclick = e => {
  if (facecamButton.hidden || !e.isTrusted) return;
  facecam.command('/facecam', true);
  canvas.focus();
};
function closeFacecam() {
  facecam.stop();
  showFacecamControl(null);
  facecamStatus.textContent = '';
}
window.addEventListener('pagehide', closeFacecam);
const steamLink = document.getElementById('steam-link');
const steamSwitch = document.getElementById('steam-switch');
let steamQR = false, steamPressed = false;
steamSwitch.onclick = () => { steamQR = !steamQR; };
function showSteamControl(bounds) {
  const active = bounds && (bounds.mode === 'link' ? steamLink : steamSwitch);
  steamLink.hidden = active !== steamLink;
  steamSwitch.hidden = active !== steamSwitch;
  if (active !== steamSwitch) steamQR = steamPressed = false;
  if (!active) return;
  const {left,top,width,height,mode} = bounds;
  Object.assign(active.style,{left:left+'px',top:top+'px',width:width+'px',height:height+'px'});
  if (active === steamSwitch) {
    const label = mode === 'scan' ? 'Back to sign-in' : 'Show the raX Steam QR code';
    if (active.ariaLabel !== label) active.ariaLabel = label;
  }
}
let guestPair = null;
const titleControls = () => guestInBowl() && tvMode() && sheetOpen && !globalThis.liveSubjectSeat;
const canStartGuest = () => titleControls() && guestPlay && trialPage() && gate === 'account' &&
  !selfMember?.signedIn && !selfMember?.trial && !down && !typing() && !steamQR &&
  !guestPair?.userCode && !guestPair?.checking && !guestPair?.needsHandle;
let joinURL = null; // (set once the world's shape is known, below: addressOf)
let members = [], roomSpectators = 0;
const wristFrames = new Map();
// Start opens the room menu; Back opens the $code history.
// Short notices for finished or failed builds, newest last.
let notices = [];
let camFollow = false, camMovedAt = 0, camLostAt = 0; // 🎥 this page is a camera gone to the trail; when it last changed rooms; when the body it kept to left the bowl
let fromJungle=false, portalView=null, windowStep=null;
function advanceWindow(now) {
  const step=windowStep;
  if (!step) return;
  const instant=inHeadset || reducedMotion.matches;
  const age=now-step.at;
  // A first frame can include compiling a new world or uploading a court.
  // Keep enough of the stride to see the landing even on a slow device.
  const elapsed=clamp(now-(step.last??step.at),0,85);
  step.last=now;
  step.t=instant ? 1 : Math.min(1,step.t+elapsed/(step.arriving ? STEP_OUT_MS : STEP_IN_MS));
  if (step.arriving) {
    if (step.t>=1 || age>2000) windowStep=null;
    return;
  }
  if (room!==step.room || player?.life!==step.life || !player?.alive || replay || ws?.readyState!==WebSocket.OPEN || age>4000) {
    windowStep=null;
    return;
  }
  if (step.t>=1 && step.request) {
    if (!send(step.request)) windowStep=null;
    step.request=null;
  }
}
function receiveWindow(data,at) {
  if (data.back ? homeWindow(room)?.id!==data.id : room!==STAGE) return;
  const prior=portalView?.id===data.id && at-portalView.at<300 ? portalView : null;
  const smooth=(now,prev,key)=>{
    for (const p of now || []) {
      const old=prev?.find(q=>q[key]===p[key]);
      p.at=at;
      if (old && Math.hypot(p.x-old.x,p.y-old.y,p.z-old.z)<3) {
        p.from=beyondAt(old,at);
        p.speed=Math.hypot(p.x-old.x,p.z-old.z)*1000/Math.max(1,at-old.at);
      }
    }
  };
  smooth(data.players,prior?.players,'seat');
  smooth(data.survival?.foes,prior?.survival?.foes,'id');
  smooth(data.items,prior?.items,'id');
  smooth(data.rockets,prior?.rockets,'id');
  for (const p of data.players) p.alive=true;
  portalView={...data,at};
}
function showWindow(now) {
  const v=portalView;
  if (!v || now-v.at>=350) return null;
  const sample=p=>p.from ? beyondAt(p,now) : p;
  const tick=(v.tick || 0)+HZ*clamp((now-v.at)/1000,0,.12);
  return {...v,tick,players:v.players.map(sample),items:v.items?.map(sample),
    rockets:v.rockets?.map(sample),bursts:v.bursts?.map(b=>({...b,age:(tick-b.tick)/HZ})),
    survival:v.survival && {...v.survival,foes:v.survival.foes.map(sample)}};
}
let missionNoticeUntil = 0;
function jungleBiteNote(kind, gold) {
  streakNote = {text:kind+' bite · '+gold+' gold', until:performance.now()+2600, color:0xff936a};
}
// 🗺️ A real place is a room of its own (2026-11-30, @jeffrey: "a separate rax map from 'origin'"): its land, streets and buildings from open data (real-place.mjs, bin/osm-place.mjs), at ./places/<room>.json with its pictures in ./places/<room>/. Which rooms are places is said once by ./places/index.json (["name", …]); where there is none, no room is.
let realPlace = null, realPlaceRoom = null, placeNames = null;
fetch(new URL('./places/index.json', import.meta.url)).then((r) => (r.ok ? r.json() : [])).catch(() => []).then((names) => { placeNames = Array.isArray(names) ? names : []; });
function realPlaceHere() {
  if (realPlaceRoom === room) return realPlace;
  if (!placeNames) return null; // (not known yet)
  realPlaceRoom = room; realPlace = null;
  if (!placeNames.includes(room) || !/^[a-z0-9-]{1,32}$/.test(room)) return null;
  const want = room, base = new URL(`./places/${want}/`, import.meta.url);
  Promise.all([import('./real-place.mjs'), fetch(new URL(`./places/${want}.json`, import.meta.url)).then((r) => (r.ok ? r.json() : null))])
    .then(([{ placeModel }, data]) => { if (data?.grid && realPlaceRoom === want) realPlace = placeModel(data, base.href); })
    .catch(() => {});
  return null;
}
// 👋 A handle that has just signed in on this browser (not a reload): shown big for a few seconds with its braincells (view.mjs arrival). The browser keeps the last handle it welcomed, and forgets it once nobody is signed in, so signing in again is welcomed again.
const ARRIVED = 'rax-arrived', ARRIVAL_S = 5, ARRIVAL_OUT = 0.5, COUNT_UP_MS = 1400;
let arrival = null; // { handle, at, cellsAt }
if (!accountExpected()) try { localStorage.removeItem(ARRIVED); } catch {}
function arrive(handle) {
  if (arrival || !handle || query.has('film')) return;
  let last = null;
  try { last = localStorage.getItem(ARRIVED); } catch {}
  if (last?.toLowerCase() === handle.toLowerCase()) return;
  try { localStorage.setItem(ARRIVED, handle); } catch {}
  arrival = { handle: '@' + handle.replace(/^@/, ''), at: performance.now(), cellsAt: null };
}
function arrivalShown(now) {
  if (!arrival) return null;
  const t = (now - arrival.at) / 1000;
  if (t > ARRIVAL_S) return (arrival = null);
  if (arrival.cellsAt === null && braincells !== null) arrival.cellsAt = now;
  const up = arrival.cellsAt === null ? 0 : Math.min(1, (now - arrival.cellsAt) / COUNT_UP_MS);
  return { handle: arrival.handle, colors: selfMember?.colors || null, t, out: Math.max(0, (t - (ARRIVAL_S - ARRIVAL_OUT)) / ARRIVAL_OUT), // (🎨 its own letters' colours, as its tag has them)
    cells: braincells === null ? null : braincells * (1 - (1 - up) ** 3) };
}
let braincells = null,
  shownBraincells = null;
let tiles = {},
  floorAim = null;
let handleHistory = [],
  historyPending = false;
// Motion blur: a post layer that blends each frame over the last ones,
// more as the view turns faster. Off: its menu switch is retired (2026-11-18),
// and only a browser that turned it on before still has it.
let motionBlur = false;
try {
  motionBlur = localStorage.getItem('rax-blur') === 'on';
} catch {}
let post, postCtx, lastYaw = 0, lastPitch = 0, turnSpeed = 0;
function postProcess(elapsed) {
  const src = view.canvas;
  if (!motionBlur || orbitMix > 0) { // No smear while the camera flies in or out.
    if (post) post.style.display = 'none';
    return;
  }
  if (!post) {
    post = document.createElement('canvas');
    post.setAttribute('aria-hidden', 'true');
    Object.assign(post.style, { position: 'fixed', inset: '0', width: '100%', height: '100%', pointerEvents: 'none', imageRendering: 'pixelated', cursor: 'none' });
    document.body.appendChild(post);
    postCtx = post.getContext('2d');
  }
  post.style.display = 'block';
  if (post.width !== src.width || post.height !== src.height) {
    post.width = src.width;
    post.height = src.height;
  }
  // Degrees per second of view rotation, eased.
  const turned = Math.abs(((yaw - lastYaw + 540) % 360) - 180) + Math.abs(pitch - lastPitch);
  lastYaw = yaw;
  lastPitch = pitch;
  turnSpeed += ((turned / Math.max(1 / 240, elapsed)) - turnSpeed) * 0.3;
  const trail = Math.min(0.65, turnSpeed / 600);
  postCtx.globalAlpha = 1 - trail;
  postCtx.drawImage(src, 0, 0);
  postCtx.globalAlpha = 1;
}
// 🖥️ Fill the screen with the room, or give it back: the browser is asked, and
// a host (the Mac app, the prompt's page) is told so it can do it itself.
function fullScreen() {
  if (consoleMode) return;
  if (window.raxRig?.toggleFullscreen) return window.raxRig.toggleFullscreen();
  if (window.acElectron?.toggleRaxFullscreen) return window.acElectron.toggleRaxFullscreen();
  const full = document.fullscreenElement || document.webkitFullscreenElement;
  const done = full
    ? (document.exitFullscreen || document.webkitExitFullscreen)?.call(document)
    : (document.documentElement.requestFullscreen || document.documentElement.webkitRequestFullscreen)?.call(document.documentElement);
  // (A browser that will not take a pad's button for it says so in the log; a host is asked as well.)
  Promise.resolve(done).then(() => logNet(full ? 'left full screen' : 'full screen'), (error) => logNet(`full screen refused: ${error?.message || error}`, { bad: true }));
  toHost({ type: 'rax:sheet:fullscreen', on: !full });
  try { window.webkit?.messageHandlers?.fullscreen?.postMessage({ on: !full }); } catch {}
  }
// Lock-on: the view eases to keep this object centred, in third person;
// null when free. The d-pad moves the lock around you.
let keyboardLockEnabled = false, waitForCapsOff = false;
// 🎮 RB as caps lock (2026-12-02, @jeffrey: "the rb button on controller is the same functionality as capslock … auto locks lets you switch targets"): tapped, it turns auto-lock on or off for the pad.
let padLockMode = false, lockFought = false; // (lockFought: this lock mode has been on an enemy)
try { padLockMode = localStorage.getItem('rax:pad-lock') === 'on'; } catch {}
let clickLockMode = false; // 🖱️ (clickTrack, below: Caps Lock's mode, turned on by a click)
const keyTracking = () => keyboardLockEnabled || clickLockMode;
const autoLocking = () => canHunt() && ((keyTracking() && !padRemembered && pointerSource !== 'touch') || (padLockMode && padRemembered));
try { keyboardLockEnabled = localStorage.getItem('rax:caps-lock') === 'on'; } catch {}
function readCapsLock(event) {
  if (guestInBowl()) return;
  if (!event.isTrusted || typeof event.getModifierState !== 'function') return;
  const enabled = event.getModifierState('CapsLock');
  if (event.code === 'CapsLock' && !typing() && !keyPanel()) {
    useControls('mouse');
  }
  if (waitForCapsOff && enabled) return;
  waitForCapsOff = false;
  if (enabled === keyboardLockEnabled) return;
  keyboardLockEnabled = enabled;
  try { localStorage.setItem('rax:caps-lock', enabled ? 'on' : 'off'); } catch {}
  if (event.code === 'CapsLock') sfx.capsLock(enabled); // (only the key itself: a state first read off another key is not a change you made)
  if (!enabled) clickLockMode = false;
  if (!enabled && lockOn?.keyboard) selectTarget(null);
  // ⇪ Turned on, it snaps at once to the nearest, whatever was locked by hand before (2026-12-03, @jeffrey: "caps lock when u enter lock on mode should snap to nearest lock on / and always be available").
  if (enabled && !dock && event.code === 'CapsLock' && !typing() && !keyPanel()) {
    capsHeldUntil = 0;
    const nearest = nearestSelectable();
    if (!nearest && lockOn) selectTarget(null);
    if (nearest) { const was = !!lockOn; selectTarget(nearest.id, true, padRemembered, true); if (was) sfx.ringMove(0); else sfx.ringOpen(); }
  }
}
for (const type of ['keydown', 'keyup']) window.addEventListener(type, readCapsLock, true);
// Gun tracking leaves the keyboard’s saved state alone.
function clickTrack() {
  if (!canHunt() && !keyTracking()) return;
  useControls('mouse');
  capsHeldUntil = 0;
  if (keyTracking()) return void stopTracking();
  clickLockMode = true;
  sfx.capsLock(true);
  const nearest = nearestSelectable();
  if (!nearest && lockOn) selectTarget(null);
  if (nearest) { const was = !!lockOn; selectTarget(nearest.id, true, padRemembered, true); if (was) sfx.ringMove(0); else sfx.ringOpen(); }
}
// Tab lets a lock go (and that press is not the wrist's), and so does a click off a thing with the mouse free: the key's and the click's mode go with it, so the nearest does not take the lock straight back.
function stopTracking() {
  const mode = keyTracking();
  if (keyboardLockEnabled) { keyboardLockEnabled = false; waitForCapsOff = true; try { localStorage.setItem('rax:caps-lock', 'off'); } catch {} } // (the key's own light may stay on: it counts again once it has been turned off and on)
  clickLockMode = false; capsHeldUntil = 0;
  if (mode) sfx.capsLock(false); else sfx.ringBack();
  if (lockOn) selectTarget(null);
}
const clickTrackFree = () => !watchOnly && ws?.readyState === WebSocket.OPEN && snapshot && !typing() && !prompt.open && !chat.open && !radial.open && !dock && !chalkMode && !deckOut() && !watchingDeath() && (seat < 0 || player?.alive);
let facedDuel = null;
let lockOn = null,
  thirdBeforeLock = false;
// The same moving box supplies aim, lock tracking and the on-screen brackets.
function gunFocus(object) {
  if ((seat >= 0 && !isBowl(room)) || (object?.item !== 'shoot' && object?.item !== 'chalk' && !tableNade(object))) return null;
  const item = snapshot?.items?.find(it => it.id === object.id);
  if (!pickupAvailable(item)) return null;
  const pose = view.gunPose(object.id), at = pose || item;
  // 🎯 Its own parts, turned as it is drawn (pitch, then yaw: project.mjs draw), and the box round them a hand's breadth proud (2026-11-30, @jeffrey: "the $m6e feels like its bounding box is wrong"; it was a fixed 0.9 m block round where it lay).
  const parts = object.geometry?.boxes || [];
  if (parts.length) {
    const model = pose || { ...item, yaw:0, pitch:0 }, scale = object.item === 'chalk' ? .8 : 1, pad = 0.06;
    const box = { xMin: Infinity, xMax: -Infinity, yMin: Infinity, yMax: -Infinity, zMin: Infinity, zMax: -Infinity };
    for (const b of parts) for (const ox of [-1, 1]) for (const oy of [-1, 1]) for (const oz of [-1, 1]) {
      const lx = b.x + (ox * b.w) / 2, ly = b.y + (oy * b.h) / 2, lz = b.z + (oz * b.d) / 2;
      const [x,y,z] = gripPoint(model,[lx*scale,ly*scale,lz*scale]);
      box.xMin = Math.min(box.xMin, x); box.xMax = Math.max(box.xMax, x); box.yMin = Math.min(box.yMin, y); box.yMax = Math.max(box.yMax, y); box.zMin = Math.min(box.zMin, z); box.zMax = Math.max(box.zMax, z);
    }
    for (const k of ['x', 'y', 'z']) { box[`${k}Min`] -= pad; box[`${k}Max`] += pad; }
    if (Number.isFinite(box.xMin)) return { ...object, box };
  }
  return { ...object, box: {
    xMin: at.x - 0.45, xMax: at.x + 0.45, yMin: at.y - 0.18, yMax: at.y + 0.32,
    zMin: at.z - 0.45, zMax: at.z + 0.45,
  } };
}
// Namespaced separately from player builds. Positions follow the latest room snapshot.
const bowlMirrorHere = () => GLASS_STANDS && isBowl(room) && BARE_STAGE && PLAIN_ROOF && platformSlab()?.round && !park?.neighbours && !(tower?.here?.number > 0);
const aimTargets = new Map();
const soldierSteps = new Map();
function updateAimTargets(now, simNow, shownHeads, balloons, worldTime, officePatrol, flowerParts, survival) {
  aimTargets.clear();
  const add = (id, name, point, box) => aimTargets.set(id, {
    id, aimTarget: true, geometry: { name }, ...point, box,
  });
  if (bowlMirrorHere()) add(bowlMirror.id, bowlMirror.name, bowlMirror, bowlMirror.box);
  for (const part of flowerParts) if (part.exposed) add(part.id, part.name, part, part.box);
  // 🧍 Every other body in the room, to a drone and to a body alike (2026-12-12, @jeffrey: "make sure players can be locked on by other players").
  // Keep hit detection independent of whether the local player can lock on.
  {
    const own = seat < 0 ? ownBodySeat() : seat;
    (snapshot?.players || []).forEach((body, i) => {
      if (!body?.alive || i === own || survival) return;
      const member = members.find(m => m.seat === i);
      const box = bodyBounds(body);
      add('seat:' + i, member?.handle ? '@' + member.handle : member?.name || 'player',
        { ...boxMiddle(box), ...(seat < 0 ? { peer: true } : { body: true }) }, box);
    });
  }
  for (const row of snapshot?.bikes || []) {
    if (row[5] >= 0) continue;
    if (boardType(row) === 'skateboard' && !sightsUp()) continue; // 🛹 (a skateboard is not picked out by a look alone: only with the sights up. 2026-12-13, @jeffrey: "disable the object highlighting on it / unless right click / ads sights is enabled")
    const board = boardObject(row, boardType(row), CFG.eyeHeight);
    if (board) add(board.id, board.name, board, board.box);
  }
  if(room===BASEMENT) for(const boat of mooredBoats(snapshot?.players||[])) add(boat.id,boat.name,boat,boat.box);
  for (const b of balloons || []) {
    const { horizontal, vertical } = balloonRadii(b);
    const box = actorBox(b, horizontal);
    box.yMin = b.y - vertical;
    box.yMax = b.y + vertical;
    add('balloon:' + b.id, 'balloon', { x: b.x, y: b.y, z: b.z }, box);
  }
  for (const z of survival?.foes || []) {
    const box = bodyBox(z);
    add('zombie:' + z.id, z.kind, boxMiddle(box), box);
  }
  if (room === STAGE && inTowerOffice(seat < 0 ? freecam : player)) {
    for (const soldier of officePatrol?.soldiers || []) {
      const box = bodyBox(soldier);
      add('soldier:' + soldier.id, 'Office soldier', boxMiddle(box), box);
    }
  }
  for (const [id,x,y,z,yaw,kind,stage,age,,,,name,lostFans] of shownHeads) {
    if (isCat(kind) && player && (snapshot?.jungle?.runners[seat]?.opened ||
        Math.hypot(x-player.x, z-player.z) > JUNGLE.shot)) continue;
    const collider=bossCollider({x,y,z,yaw,kind,stage},worldTime,age);
    const at={x,y,z,kind, ...creatures.motion(id), ...(kind==='practice-drone' && {droneScale:1.4,yaw,lostFans}), ...(collider && {collider})};
    add('head:'+id,name || kind || 'head',at,isCat(kind) ? catBox({x,y,z,yaw}) : collider?.box || actorBox(at,headRadius(kind,stage)));
  }
  // Lab bays keep their building prompts when aimed at.
  if (room === HOME_ROOM && platformSlab() && player && inLab(player)) for (const b of LAB_BAYS) {
    const box = { xMin: b.x - b.w / 2, xMax: b.x + b.w / 2, yMin: LAB.floor, yMax: LAB.floor + 0.5, zMin: b.z - b.d / 2, zMax: b.z + b.d / 2 };
    aimTargets.set('bay:' + b.k, { id: 'bay:' + b.k, aimTarget: true, bay: b.k, bayOwner: b.owner, geometry: { name: `bay ${b.k + 1}${b.owner ? ` · @${b.owner}` : ''}` }, x: b.x, y: LAB.floor + 0.25, z: b.z, box });
  }
  for (const bot of snapshot?.drones || []) {
    const at = { x: bot.x, y: bot.y + DRONE.tall / 2, z: 0 };
    add('bot:' + bot.id, 'drone', at, actorBox(at, DRONE.tall / 2));
  }
  for (const zombie of beyond.values()) {
    if (!/^z[0-9]+$/.test(zombie.id) || simNow - zombie.at >= 1500) continue;
    const box = bodyBox(beyondAt(zombie, simNow));
    add('zombie:' + zombie.id, 'zombie', boxMiddle(box), box);
  }
  for (const drone of drones.values()) {
    if (now - drone.at >= 1500) continue;
    const { x, y, z, yaw:eyeYaw } = droneAt(drone, now);
    const peer = seat < 0 && drone.room === room;
    const peerWarp = peer && !scheme() &&
      Math.hypot(x - freecam.x, y - freecam.y, z - freecam.z) <= 30;
    add('eye:' + drone.id, drone.name || 'drone', { x, y, z, peer, peerWarp,droneScale:1,yaw:eyeYaw,lostFans:drone.lostFans }, watcherBox({ x, y, z }));
  }
}
function aimedActor(from, ray, reach, minCosine = 0.9986) {
  let best = null, closestAim = minCosine;
  for (const target of aimTargets.values()) {
    const hit = actorRay(from,ray,target,reach);
    if (hit < reach && airFrom(from, ray, hit) >= hit) {
      best = { target, distance: hit, direct: true };
      reach = hit;
      continue;
    }
    if (best?.direct) continue;
    const dx = target.x - from.x, dy = target.y - from.y, dz = target.z - from.z;
    const distance = Math.hypot(dx, dy, dz);
    if (!distance || distance >= reach) continue;
    const dir = { x: dx / distance, y: dy / distance, z: dz / distance };
    const cosine = ray.x * dir.x + ray.y * dir.y + ray.z * dir.z;
    if (cosine <= closestAim || airFrom(from, dir, distance) < distance) continue;
    best = { target, distance, direct: false };
    closestAim = cosine;
  }
  return best;
}
function wornTarget(id) {
  const item = snapshot?.items?.find(it => it.id === id);
  if (item && (item.wearer >= 0 || ((item.kind === 'shoot' || item.kind === 'chalk' || item.effect) && !pickupAvailable(item)))) return true;
  if(snapshot?.bikes?.some(row=>row[0]===id && row[5]>=0)) return true;
  return id?.startsWith('rowboat-') && !mooredBoats(snapshot?.players||[]).some(b=>b.id===id);
}
function spotOf(id) {
  if (aimTargets.has(id)) return aimTargets.get(id);
  const o = objects.find((x) => x.id === id);
  if (o) {
    if ((seat < 0 || isBowl(room)) && (o.item === 'shoot' || o.item === 'chalk' || tableNade(o))) {
      const gun = gunFocus(o);
      return gun ? boxMiddle(gun.box) : null;
    }
    const it = snapshot?.items?.find((x) => x.id === id);
    if (it?.wearer >= 0 || (seat >= 0 && it?.holder === seat)) return null;
    return { x: it ? it.x : o.x, y: (it ? it.y : o.y || 0) + 1, z: it ? it.z : o.z };
  }
  const w = walls.find((x) => `wall:${x.code}` === id);
  if (w) return w.face === 'north' ? { x: 0, y: 10, z: SCREEN } : { x: -SCREEN, y: 10, z: 0 };
  const s = screens.find((x) => `screen:${x.id}` === id);
  if (s) return { x: s.x, y: (s.y || 0) + 1.525, z: s.z };
  const panel = panelOf(id);
  if (panel) return { x: panel.x, y: panel.y, z: panel.z };
  const far = farThings.get(id)?.box;
  if (far) return { x: (far.xMin + far.xMax) / 2, y: (far.yMin + far.yMax) / 2, z: (far.zMin + far.zMax) / 2 };
  return null;
}
const screenBox = (s) => { const wide = direction((s.yaw || 0) - 90), hx = Math.abs(wide.x) * 2 + 0.08, hz = Math.abs(wide.z) * 2 + 0.08; return { xMin: s.x - hx, xMax: s.x + hx, yMin: (s.y||0)+.4, yMax: (s.y||0)+2.65, zMin: s.z - hz, zMax: s.z + hz }; };
const wallFocus = (w) => ({ id: `wall:${w.code}`, wall: true, screen: true, code: w.code, source: w.source, colored: w.colored, size: `${w.width}x${w.height}`, version: 0, owner: null, geometry: { name: `$${w.code}` } });
const screenFocus = (s) => ({ id: `screen:${s.id}`, wall: true, screen: true, code: s.code, version: 0, owner: null, geometry: { name: `$${s.code}` }, box: screenBox(s) });
// 🧩 A piece on a world panel is a thing in the world like any other: aimed at from any distance, named, and entered (within reach the aim is also its mouse). A label marks an enterable panel.
const panelOf = (id) => (id?.startsWith('panel:') ? panels.list.find((p) => !p.hidden && p.label && `panel:${p.id}` === id) || null : null);
const panelBox = (p) => {
  const {across, up} = panelAxes(p);
  const [hx, hy, hz] = across.map((v,i) => Math.abs(v)*p.w/2 + Math.abs(up[i])*p.h/2 + (i === 1 ? 0 : .08));
  return {xMin:p.x-hx, xMax:p.x+hx, yMin:p.y-hy, yMax:p.y+hy, zMin:p.z-hz, zMax:p.z+hz};
};
const panelFocus = (p) => ({ id: `panel:${p.id}`, wall: true, panel: true, jukebox:p.jukebox, version: 0, owner: null, geometry: { name: p.label }, box: panelBox(p), rider:p.rider });
// 🔭 Things that stand in the rooms around (another block, a floor of the tower): where each is in this room's metres, as last aimed at.
const farThings = new Map();
// Looking at something never makes it a combat target. In Flying Heads
// an open hatch offers a gun before the first enemy arrives.
function canHunt() {
  return seat >= 0 && player?.alive && (heldKind() === 'shoot' || rival(snapshot?.duel,seat) != null ||
    snapshot?.stageScheme === 'flying-heads' || snapshot?.training?.seat === seat || officeFists());
}
function canTarget(id) {
  if (!id || !canHunt()) return false;
  const actor = aimTargets.get(id);
  if (snapshot?.headsRound && !snapshot.headsRound.result && !holding()) {
    const item = snapshot.items?.find(it=>it.id===id);
    return item?.kind==='shoot' && pickupAvailable(item);
  }
  if (snapshot?.duel?.holders.includes(seat)) return !!actor?.body && id === 'seat:'+rival(snapshot.duel,seat);
  if (isFlowerGun(heldItem()?.id)) return actor?.flowerPart != null;
  if (room===BLACKOUT.key && actor && id.startsWith('zombie:')) {
    if (!flashlightOn) return false;
    const eye=view.aimOrigin(), f=view.aimForward();
    if (!eye || !f) return false;
    const x=actor.x-eye.x,y=actor.y+.4-eye.y,z=actor.z-eye.z,d=Math.hypot(x,y,z);
    if (d>22 || x*f.x+y*f.y+z*f.z<.91*d) return false;
  }
  if (actor) return enemyTarget(id) || (!!actor.body && heldKind() === 'shoot');
  if (snapshot?.stageScheme !== 'flying-heads' || holding() || combatLockPending()) return false;
  const item = snapshot.items?.find(it => it.id === id);
  return item?.kind === 'shoot' && item.stageSlot === seat && pickupAvailable(item);
}
function selectables() {
  if (!canHunt()) return [];
  const ids = [...aimTargets.keys()].filter(canTarget);
  if (!ids.length && snapshot?.stageScheme === 'flying-heads' && !holding()) {
    const gun = snapshot.headsRound ? nearestGun() : snapshot.items?.find(it => it.stageSlot === seat && canTarget(it.id));
    if (gun) ids.push(gun.id);
  }
  return ids;
}
function selectTarget(id, keyboard = false, pad = false, trackOnly = false) {
  if (id && (guestInBowl() || crashed || wornTarget(id))) return;
  const face = id && !trackOnly && faceOf(id);
  if (focusedBowl() && bowlScreens.includes(face)) return;
  if (id && !face && !canTarget(id)) return;
  if (gamePanel(face) && remindGuest(face===paintWall.panel ? 'paint' : 'games')) return false;
  if (face===paintWall.panel && seat>=0) {
    if (!player?.alive || player.bike || holding() || liveBowl()?.bowlScheme || !practiceHere()) return;
    if (!paintPads.every(p=>canReachPad(player,p))) return approachPaint();
    tapWalk=tapShot=null;
  }
  if (dock && (padHolds || keyHolds)) { padHolds = keyHolds = false; panels.release(); }
  if (id || lockOn) wheelCamera = null;
  if (face && !goIn(id, face)) return;
  if (!face) dock = null;
  if (id && !face && !lockOn) {
    thirdBeforeLock = third;
    if (hasWrist() && !aimTargets.has(id) && !emptyHandsOnFoot() && !deviceDownLeft(seat)) third = true;
  }
  if ((!id || face) && lockOn) third = thirdBeforeLock;
  lockOn = id && !face ? { id, keyboard, pad, wall: farThings.has(id), aimTarget: aimTargets.has(id), cursor: { x: 0.5, y: 0.5 } } : null;
  lockedAt = performance.now();
  nearing = lockOn && seat < 0 && !trackOnly ? approach(id) : null;
}
// A screen carries the eye square to its face. The body can walk independently.
let dock = null,
  nearing = null, // 🚁 { from, to, at, ms }: a drone on its way up to what it has just locked on to
  lockedAt = -Infinity,
  whirr = { lens: 0, travel: 0, turn: 0 }; // what the servos were last asked for (raxDebug)
const faceOf = (id) => {
  const s = screens.find((x) => `screen:${x.id}` === id);
  if (s) return { x: s.x, y: (s.y || 0) + 1.525, z: s.z, yaw: s.yaw || 0, w: 4, h: 2.25, cols: 160, rows: 90, fw: 4.3, fh: 2.55 }; // (fw, fh: its casing, view.mjs standingFrame: what must clear the HUD when gone in to)
  const wall = walls.find((w) => `wall:${w.code}` === id);
  if (wall) {
    const north = wall.face === 'north', d = SCREEN - 0.03, h = 32 * wall.height / wall.width;
    return { x: north ? 0 : -d, y: 1.5 + h / 2, z: north ? d : 0, yaw: north ? 0 : 270, w: 32, h, cols: wall.width, rows: wall.height };
  }
  return panelOf(id);
};
// (How far the air is open from a place along a way, to `most`: the room's walls, what is built in it but for `but`, and the tower.)
function airFrom(origin, dir, most, but = null) {
  let clear = wallDistance(origin, dir, most, but ? solids().filter((o) => o.id !== but) : solids(), (snapshot?.tick || 0) / HZ, half());
  for (const box of [...fixedBoxes(), ...(room === 'lobby' ? YARD_TREES : [])]) clear = Math.min(clear, rayBox(origin, dir, box, clear));
  return clear;
}
// 🌳 The courtyard's two trees (view.mjs draws them on their planters): nothing walks into one, but an eye is not stood behind one.
const YARD_TREES = PLANTERS.flatMap((p) => [
  { xMin: p.x - 0.14, xMax: p.x + 0.14, yMin: 0.55, yMax: 2.45, zMin: p.z - 0.14, zMax: p.z + 0.14 },
  { xMin: p.x - 0.95, xMax: p.x + 0.95, yMin: 2.35, yMax: 3.85, zMin: p.z - 0.95, zMax: p.z + 0.95 },
]);
// (Before a face: straight out from its middle and from a third of the way to either side, the least of the three.)
const airBefore = (face, most) => {
  const out = direction((face.yaw || 0) + 180, face.pitch || 0), side = direction((face.yaw || 0) + 90);
  // The rail stands beyond the old square room's wall. Check the actual
  // bowl and its solids on the way out from this face and on the way in.
  const clear = bowlScreens.includes(face)
    ? origin => surfaceHit(origin, out, most, solids(), (snapshot?.tick || 0) / HZ, half(), null, platformSlab(), fixedBoxes(), sideFloor())?.t ?? most
    : origin => airFrom(origin, out, most);
  return Math.min(...[-0.3, 0, 0.3].map((k) => clear({ x: face.x + out.x * 0.12 + side.x * face.w * k, y: face.y + out.y * .12, z: face.z + out.z * 0.12 + side.z * face.w * k }))) + 0.12;
};
// A spectator can borrow the lens without ever acquiring a dock, keyboard,
// pointer or gamepad. Fit the shared screen to this viewer's aspect ratio.
function screenFor(who, panel) {
  const focus = panel
    ? {id:'panel:'+panel.id,peekX:0,peekY:0,zoom:1}
    : members.find(m => m.seat === who && liveSubject(m))?.screenFocus;
  const face = focus && faceOf(focus.id), scale = face && view.scale();
  if (!scale) return null;
  const clear = mirroredScreen?.id === focus.id && mirroredScreen.room === room
    ? mirroredScreen.clear : airBefore(face,14);
  const to = dockPose(face,scale,{clear});
  if (!to) return null;
  const eye = peek({...to},face,to.back,focus.peekX,focus.peekY);
  return {id:focus.id,seat:who,room,clear,face,to,eye,t:1,zoom:focus.zoom};
}
function goIn(id, face) {
  const zoomFrom = dock?.eye.zoom || 1;
  const scale = view.scale(), at = view.aimOrigin(), f = view.aimForward();
  if (crashed || !scale || !at || !f || fixedCamera() || held) return false;
  const to = dockPose(face, scale, { clear: airBefore(face, 14) });
  if (!to) return false;
  const from = { x: at.x, y: at.y, z: at.z, yaw: ((Math.atan2(f.x, f.z) * 180) / Math.PI + 360) % 360, pitch: (Math.asin(clamp(f.y, -1, 1)) * 180) / Math.PI, zoom: zoomFrom };
  // (One of the mouse's pixels is one of the picture's: so many of the face's pixels to a degree of look.)
  const perDegree = (1 / 0.12) / (((face.h / face.rows) / to.back) * scale.sy * to.zoom * (canvas.clientHeight / 2));
  const bodyAt = dock?.bodyAt || (player && { x: player.x, y: player.y, z: player.z });
  dock = { id, face, from, to, eye: from, returnEye: dock?.returnEye || from, bodyAt,
    home: seat < 0 ? { x: freecam.x, y: freecam.y, z: freecam.z } : null, t: 0, way: 1,
    seconds: clamp(0.6 + Math.hypot(to.x - from.x, to.y - from.y, to.z - from.z) * 0.06, 0.8, 2.2),
    peekX: 0, peekY: 0, extended: false, cursor: { x: face.cols / 2, y: face.rows / 2 }, perDegree, headYaw: yaw, headPitch: pitch };
  nearing = null;
  return true;
}
// ⌨️ The panel this page has stepped in to, if its piece hears a keyboard; the keys it holds there (let go when the eye comes out, so no note is left sounding); and the keys rax keeps while inside.
const INSIDE_KEYS = new Set(['Escape', 'Tab']), pieceKeys = new Map();
const keyPanel = () => {
  if (!dock || dock.way < 0 || prompt.open || chat.open || radial.open || chalkMode || typing()) return null;
  const panel = panels.list.find((p) => !p.hidden && `panel:${p.id}` === dock.id);
  return panel?.takesKeys ? panel : null;
};
function liftPieceKeys() {
  for (const [code, held] of pieceKeys) held.panel.key('up', { key: held.key, code });
  pieceKeys.clear();
}
// Two people can arrive at the empty red seat before either presses
// gas. Carry the second driver's held inputs to blue, including their
// eventual release, only if the switch actually succeeded.
function chooseCart(id) {
  const from=keyPanel();
  if(from?.driftSide==null)return;
  showGame('drift-carts',id,true);
  const to=keyPanel();
  if(to?.id!==id || to.driftSide==null || to===from)return;
  for(const [code,held] of pieceKeys)if(held.panel===from) {
    from.key('up',{code,key:held.key});
    held.panel=to;
    to.key('down',{code,key:held.key});
  }
  for(const finger of screenFingers.values())if(finger.panel===from) {
    const point={x:finger.x,y:finger.y};
    tellScreenFinger(finger,'lift',point);
    finger.panel=finger.face=to;
    finger.id='panel:'+to.id;
    tellScreenFinger(finger,'touch',point);
  }
  if(from.pen.down && panels.hot?.panel===from) {
    const {x,y}=from.pen;
    panels.release();
    panels.point({panel:to,x,y,t:dock.to.back});
    panels.press();
  }
}
function comeOut() {
  if (!dock) return;
  liftPieceKeys();
  dock.way = -1;
  if (dock.face.jukebox) {
    for (const [id, finger] of screenFingers) if (finger.panel === dock.face) endScreenFinger(id, finger);
    if (panels.hot?.panel === dock.face) { panels.release(); panels.point(null); }
  }
  if (padHolds || keyHolds) { padHolds = keyHolds = false; panels.release(); }
}
// Release local holds without dropping the socket or the player's movement.
function leaveBowlActivities() {
  if (visitPaint || guestMode === 'nopaint' || dock?.face === paintWall.panel)
    streakNote = {text:'No Paint is closed while the bowl is focused', until:performance.now()+5000};
  campfirePressUntil = flowerPressUntil = 0;
  visitGarden = visitJukebox = visitPaint = automaticCart = false;
  if (!fieldDoor(visitRack)) visitRack=false;
  if (guestMode === 'nopaint' || guestMode === 'jukebox') guestMode = 'orbit';
  if (bowlScreens.includes(dock?.face)) { comeOut(); dock = null; }
  for (const [id,f] of screenFingers) if (bowlScreens.includes(f.panel)) endScreenFinger(id,f);
  if (bowlScreens.includes(panels.hot?.panel)) { panels.release(); panels.point(null); }
  paintWall.leave();
  garden.pause();
  arcade.pause();
  drift.pause();
  if ((tapWalk?.rack && !fieldDoor(tapWalk.rack)) || tapWalk?.paint || tapWalk?.trampBowl || tapWalk?.remote!=null) tapWalk = null;
  tapShot = readyStone = paintPoint = pendingScheme = chalkMode = trickEnd = null;
  useQueued = throwQueued = bikeQueued = false;
  chalkTrail.clear();
  pending = pending.map(c => bowlMovement(c, onIce()));
  stepPads(performance.now()/1000, new Map(), null, releasePad);
}
let screenPress = null;
function pressScreen() {
  if (!dock || dock.way < 0 || dock.id.startsWith('panel:')) return false;
  const instance = screenInstances.get(room + '/' + dock.id.slice(7));
  const program = instance?.program || walls.find(w => 'wall:' + w.code === dock.id);
  if (program) {
    if (instance) instance.pressed = program;
    screenPress = { dock, instance, program, x: -1, y: -1 };
    pointScreen('touch');
  }
  return true;
}
function pointScreen(name) {
  if (!screenPress) return;
  const p = screenPress, { cursor, face } = p.dock;
  const x = Math.floor(cursor.x * p.program.width / face.cols), y = Math.floor(cursor.y * p.program.height / face.rows);
  if (name !== 'draw' || p.x !== x || p.y !== y) p.program.point(name, x, y);
  p.x = x;
  p.y = y;
  if (name === 'lift') {
    if (p.instance && ![...screenFingers.values()].some(f => f.instance === p.instance)) p.instance.pressed = null;
    screenPress = null;
  }
}
// RB shares its tap and hold between the body and the drone.
let combatHoldAt = null, combatHeld = false, rbReturn = null;
const RB_DOUBLE_TAP_MS = 150;
function enemyTarget(id) {
  return /^(head|bot|zombie|soldier|flower):/.test(id) && isThreat(aimTargets.get(id)?.kind,snapshot?.training);
}
function reachableActorDistance(id, point = aimTargets.get(id)) {
  const from = seat < 0 ? freecam : player;
  if (!from || !point) return null;
  const aerialReach = id.startsWith('eye:') || point.body || isSchemeDrone(point.kind);
  const dx = point.x - from.x, dy = point.y - from.y, dz = point.z - from.z;
  const distance = Math.hypot(dx, dy, dz);
  if (!distance || distance > (aerialReach ? 30 : 18) || (!aerialReach && point.flowerPart == null && Math.abs(dy) > 4)) return null;
  const dir = { x: dx / distance, y: dy / distance, z: dz / distance };
  const slab = platformSlab();
  const obstruction = surfaceHit(from, dir, distance, solids().filter(o => o.id !== id),
    (snapshot?.tick || 0) / HZ, half(), openEdges(), slab, [], sideFloor());
  if (obstruction && obstruction.t < distance - 0.02) return null;
  for (const b of fixedBoxes()) {
    if (b.slab || b.water) continue;
    if (b.ball ? droneSolidHit(from, point, [b], 0) : rayBox(from, dir, b, distance) < distance - 0.02) return null;
  }
  if (slab && !slab.fieldKey && cityBoxes(half()).some(b => rayBox(from, dir, b, distance) < distance - 0.02)) return null;
  return distance;
}
function nearestEnemy(includePlayers = false) {
  let best = null, nearest = Infinity, peer = null, peerDistance = Infinity;
  for (const target of aimTargets.values()) {
    if (!canTarget(target.id)) continue;
    const d = lockScore(target.id, reachableActorDistance(target.id));
    if (d === null) continue;
    if (enemyTarget(target.id)) {
      if (d < nearest) { best = target; nearest = d; }
    } else if (includePlayers && target.body && d < peerDistance) {
      peer = target;
      peerDistance = d;
    }
  }
  return best || peer;
}
const aimedDisplay = () => !lockOn && focusObject && faceOf(focusObject.id);
function pressLock() {
  if (dock) comeOut();
  else if (selectTarget(lockOn ? null : focusObject?.id || null) === false) return;
  sfx[lockOn || dock?.way > 0 ? 'ringOpen' : 'ringBack']();
}
// A drone flies up to an object it locks onto.
function approach(id) {
  const o = objects.find((x) => x.id === id);
  let to = null;
  if (o) {
    const at = spotOf(id), boxes = o.item ? [] : objectBoxes([o], (snapshot?.tick || 0) / HZ);
    if (!at) return null;
    const box = gunFocus(o)?.box || boxes.reduce((w, q) => (w ? { xMin: Math.min(w.xMin, q.xMin), xMax: Math.max(w.xMax, q.xMax), yMin: Math.min(w.yMin, q.yMin), yMax: Math.max(w.yMax, q.yMax), zMin: Math.min(w.zMin, q.zMin), zMax: Math.max(w.zMax, q.zMax) } : { ...q }), null)
      || { xMin: at.x - 0.6, xMax: at.x + 0.6, yMin: at.y - 1, yMax: at.y + 0.2, zMin: at.z - 0.6, zMax: at.z + 0.6 };
    to = boxStandoff(box, freecam, airFrom(boxMiddle(box), bearingFrom(box, freecam), 60, id));
  }
  const far = to ? Math.hypot(to.x - freecam.x, to.y - freecam.y, to.z - freecam.z) : 0;
  return far > 0.3 ? { from: { x: freecam.x, y: freecam.y, z: freecam.z }, to, at: performance.now(), ms: clamp(500 + far * 70, 700, 2600) } : null;
}
// Mouse and arrow look become motion across a docked face. A stick supplies
// velocity, so releasing it leaves the reticle on its current pixel.
function moveTargetCursor(elapsed) {
  const dt = Math.min(0.1, elapsed);
  const sx = gamepad.lookX, sy = gamepad.lookY;
  if (dock) {
    const dx = ((yaw - dock.headYaw + 540) % 360) - 180, dy = pitch - dock.headPitch;
    yaw = dock.headYaw;
    pitch = dock.headPitch;
    if (dock.way < 0 || typing() || radial.open) return;
    const rate = Math.max(dock.face.cols, dock.face.rows) / 1.1;
    if (dx || dy || sx || sy) dock.cursor = cursorStep(dock.cursor, dock.face,
      -dx * dock.perDegree + sx * rate * dt, -dy * dock.perDegree + sy * rate * dt);
  } else if (lockOn && !typing() && !radial.open) {
    lockOn.cursor.x = clamp(lockOn.cursor.x + sx * dt / 1.1, 0, 1);
    lockOn.cursor.y = clamp(lockOn.cursor.y + sy * dt / 1.1, 0, 1);
  }
}
// And after it: the eye is carried along its glide (a drone with it), and a
// drone on its way up to a thing is flown there. What comes back is how fast
// the eye is changing each way (dock.mjs `rates`), for the servos' whirr; all
// nothing when it is not being carried.
function carry(elapsed, now, turned) {
  const dt = Math.min(0.1, Math.max(0, elapsed));
  let heard = { lens: 0, travel: 0, turn: 0 };
  const faceNow = dock && faceOf(dock.id);
  if (dock && !faceNow) selectTarget(null); // (the screen itself went)
  if (faceNow && dock.id.startsWith('screen:')) {
    dock.to.y += faceNow.y - dock.face.y;
    dock.face = faceNow;
  }
  if (dock) {
    const was = dock.eye;
    dock.t = clamp(dock.t + (dock.way * dt) / (dock.way > 0 ? dock.seconds : dock.seconds * 0.8), 0, 1);
    const e = smooth(dock.t);
    const returning = dock.way < 0 && dock.bodyAt && player;
    // After a respawn the old camera offset no longer belongs to this position.
    const moved = returning ? Math.hypot(player.x - dock.bodyAt.x, player.y - dock.bodyAt.y, player.z - dock.bodyAt.z) : 0;
    const from = moved > 8 ? { x: player.x, y: player.y, z: player.z, yaw: dock.headYaw, pitch: dock.headPitch, zoom: 1 }
      : returning ? { ...dock.returnEye,
      x: dock.returnEye.x + player.x - dock.bodyAt.x, y: dock.returnEye.y + player.y - dock.bodyAt.y,
      z: dock.returnEye.z + player.z - dock.bodyAt.z } : dock.from;
    dock.eye = glide(from, dock.to, e);
    const looking = !gamePanel(dock.face) && dock.way > 0 && !typing() && !radial.open && !chalkMode;
    const spring = 1 - Math.exp(-dt * 12);
    dock.peekX += ((looking ? gamepad.right : 0) - dock.peekX) * spring;
    dock.peekY += ((looking ? gamepad.fwd : 0) - dock.peekY) * spring;
    // Aim towards the edges of this face. Releasing the stick restores the square-on view.
    peek(dock.eye,dock.face,dock.to.back,e*dock.peekX,e*dock.peekY);
    if (dt) heard = rates(was, dock.eye, dt);
    if (seat < 0) {
      freecam = { ...freecam, x: dock.home.x + (dock.to.x - dock.home.x) * e, y: dock.home.y + (dock.to.y - dock.home.y) * e, z: dock.home.z + (dock.to.z - dock.home.z) * e, vx: 0, vy: 0, vz: 0 };
      yaw = dock.eye.yaw;
      pitch = dock.eye.pitch;
      droneRoll -= Math.round(droneRoll / (2 * Math.PI)) * 2 * Math.PI;
      droneRoll *= Math.exp(-dt * 6);
    }
    dock.headYaw = yaw;
    dock.headPitch = pitch;
    if (dock.way < 0 && dock.t <= 0) dock = null;
  } else if (nearing && seat < 0) {
    const e = smooth((now - nearing.at) / nearing.ms), mix = (k) => nearing.from[k] + (nearing.to[k] - nearing.from[k]) * e;
    const to = { x: mix('x'), y: mix('y'), z: mix('z') };
    if (dt) heard.travel = Math.min(1, Math.hypot(to.x - freecam.x, to.y - freecam.y, to.z - freecam.z) / dt / 8);
    freecam = { ...freecam, ...to, vx: 0, vy: 0, vz: 0 };
    if (now - nearing.at >= nearing.ms) nearing = null;
  } else nearing = null;
  // (The lock's own turn to its thing is heard as it swings round, for a moment after it is set: not for as long as the thing is walked about.)
  if (!dock && lockOn && now - lockedAt < 1500 && dt) heard.turn = Math.max(heard.turn, Math.min(1, turned / dt / 120));
  return heard;
}
// ⇪ (Caps lock's nearest-thing lock: how much nearer another must be to take it, and how long a step by hand holds.)
const CAPS_SWITCH = 0.75, CAPS_HOLD_MS = 4000;
let capsHeldUntil = 0;
function autoLockDistance(id) {
  if (id.startsWith('soldier:') || aimTargets.get(id)?.body) return reachableActorDistance(id);
  const from = seat < 0 ? freecam : player, point = from && spotOf(id);
  if (!point) return null;
  return Math.hypot(point.x - from.x, point.y - from.y, point.z - from.z);
}
// 🎯 Which enemy the lock goes to (2026-12-03, @jeffrey: "always auto swap to enemy closest to player or last enemy killed … in an intelligent algorithm"):
// metres away, plus a little for every degree the view would have to turn to face it, less a few for one near where the last locked enemy fell, so the lock
// works through a pack. Friendly drones remain manual targets.
let lockFell = null; // { x, z, at }: where the enemy last locked on went down
function lockScore(id, d) {
  if (d == null || !Number.isFinite(d) || !enemyTarget(id)) return d;
  const from = seat < 0 ? freecam : player, p = spotOf(id);
  if (!from || !p) return d;
  const turn = Math.abs((((Math.atan2(p.x - from.x, p.z - from.z) * 180) / Math.PI - yaw + 540) % 360) - 180);
  const near = lockFell && performance.now() - lockFell.at < 5000 && Math.hypot(p.x - lockFell.x, p.z - lockFell.z) < 6;
  return d + turn * 0.04 - (near ? 3 : 0);
}
// 🗣️ A trick done, said in @jeffrey's voice as it shows (2026-12-03, @jeffrey: "when trick is complete lets jeffrey eleven labs voice it"): rax/voice lines, matched by their words.
const trickHeard = {}, TRICK_WORDS = { '180': 'one eighty', '360': 'three sixty' };
function sayTrick(p) {
  const name = trickResult(trickHeard, p, seat, performance.now());
  // Prutti alone calls the self bop.
  if (name && name !== 'self bop' && trickHeard.seq !== trickHeard.saidSeq) voice.say(TRICK_WORDS[name] || String(name).toLowerCase(), { key: 'trick', priority: 2 });
  trickHeard.saidSeq = trickHeard.seq; // (each trick once, two backflips in a row both said)
}
function combatLockPending() {
  return seat >= 0 && (
    isFlowerGun(heldItem()?.id) ||
    (snapshot?.training?.seat === seat && snapshot.training.phase !== 'victory') ||
    (snapshot?.stageScheme === 'flying-heads' && (!snapshot.headsRound || heldKind()==='shoot') && snapshot.heads?.length > 0)
  );
}
function nearestSelectable() {
  let enemy = null, other = null;
  for (const id of selectables()) {
    const d = autoLockDistance(id);
    if (!Number.isFinite(d)) continue;
    if (enemyTarget(id)) {
      if (!enemy || d < enemy.d) enemy = { id, d };
    } else if (!other || d < other.d) other = { id, d };
  }
  return enemy || other;
}
function cycleTargets(fromPad) {
  const automatic = autoLocking();
  return selectables().filter(id =>
    !(aimTargets.get(id)?.body || (fromPad && !automatic)) || reachableActorDistance(id) !== null);
}
function cycleLock(dir, keyboard = false) {
  if (!player || !lockOn || dock) return;
  const from = player;
  const head = yaw;
  const bearing = (id) => {
    const p = spotOf(id);
    return p ? (((Math.atan2(p.x - from.x, p.z - from.z) * 180) / Math.PI - head + 540) % 360) - 180 : null;
  };
  const fromPad = !keyboard && seat >= 0;
  const automatic = autoLocking();
  const list = cycleTargets(fromPad)
    .map((id) => ({ id, b: bearing(id) }))
    .filter((x) => x.b !== null)
    .sort((a, b) => a.b - b.b);
  const at = list.findIndex((x) => x.id === lockOn.id);
  if (list.length < 2 || at < 0) return;
  if (automatic) capsHeldUntil = performance.now() + CAPS_HOLD_MS;
  selectTarget(list[(at - dir + list.length) % list.length].id, automatic || keyboard, fromPad, automatic);
  sfx.ringMove(at);
}
// Removing takes two presses: the first arms it for two seconds.
let removeArmed = null;
function removeAimed() {
  if (!focusObject || focusObject.aimTarget || focusObject.wall) return;
  const now = performance.now();
  if (removeArmed?.id === focusObject.id && now - removeArmed.at < 2000) {
    send({ type: 'remove', objectId: focusObject.id });
    removeArmed = null;
    sfx.ringBack();
  } else {
    removeArmed = { id: focusObject.id, at: now };
    sfx.refuse();
  }
}
let codeHistory = [];
let objects = [],
  owner = null,
  builder = false,
  builderNames = [],
  jobs = [],
  focusObject = null;
const locked = () => document.pointerLockElement === canvas;
// Keyboard-only play: the first control key engages the keys without a pointer
// capture, and the arrows turn and tilt; no mouse is needed.
let keyboardMode = false;
const engaged = () => locked() || keyboardMode;
const CONTROL_KEYS = [
  'KeyW', 'KeyA', 'KeyS', 'KeyD', 'Space', 'ControlLeft', 'ShiftLeft', 'ShiftRight', 'AltLeft', 'AltRight', 'KeyC', 'KeyV', 'KeyX', 'KeyY',
  'ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight',
  'KeyB', 'KeyE', 'KeyF', 'KeyQ', 'KeyZ', 'KeyO', 'Slash', 'BracketLeft', 'BracketRight', 'Delete', 'Backspace',
];
let lastStamp, stampAt = -Infinity;
// The renderer samples its own ink at most eight times a second. Send only changes.
function shareReticle(stamp) {
  const key = [room, seat, player?.life, stamp].join(':');
  if (key !== lastStamp && send({ type: 'reticle', in: room, stamp })) lastStamp = key;
}
let activeSeconds = 0; // Seconds of play this visit.
// The controls stay up whenever you are in the room, pad or keys
// (2026-11-08: jeffrey wants every action always in view; no hide key).
const legendShown = () => seat >= 0;
const send = (data) => {
  if (data.type === 'say' && facecamCommand(data.text)) return false;
  if (data.type === 'say') {
    const second = snapshot?.trampBowl && player && inTrampBowl(player.x,player.z);
    if (focusedBowl() && /^\s*\/(dome|tramp)\b/i.test(data.text)) {
      streakNote = {text:'The bowl is focused', until:performance.now()+2200};
      return true;
    }
    const text = (second ? view.bigTramp : view.tramp).command(data.text, trampRound());
    if (text) {
      streakNote = {text,until:performance.now()+3200,color:0x65ffda};
      scrollback.push({at:performance.now(),seat:-1,name:'Videotramp',text});
      return true;
    }
  }
  if (data.type === 'say' && /^\s*\/dome\b/i.test(data.text)) {
    view.domeDisplay.command(data.text,text=>{
      streakNote = {text,until:performance.now()+3200,color:0x65ffda};
      scrollback.push({at:performance.now(),seat:-1,name:'Raxball',text});
    });
    return true;
  }
  // A report must never be sent as public chat, even to an older server.
  if (data.type === 'say' && /^\s*\/(report|standings)\b/i.test(data.text)) {
    return send({type:/^\s*\/report\b/i.test(data.text) ? 'court-report' : 'court-standings',
      in:room, id:snapshot?.court?.id});
  }
  // 🧵 What is said of the body is said of a room: the socket stays when the body goes to the next, and a word for the room left is not the next one's.
  if (data.type === 'notepat-watch' || data.type === 'notepat-key' || data.type === 'input' || data.type === 'walk' || data.type === 'elevator' || data.type === 'panel') data = { ...data, in: room };
  if (
    ws?.readyState === WebSocket.OPEN &&
    (ws.bufferedAmount < (data.type === 'input' ? 65536 : 32768) || data.type === 'notepat-watch' || data.type === 'oskie-end' ||
      (data.type === 'facecam-pose' && data.pose === null) ||
      data.type==='rail-stop' || (data.type==='rail-watch' && !data.on) ||
      data.type==='drift-stop' || (data.type==='drift-watch' && !data.on) ||
      (data.type === 'notepat-key' && data.way === 'up') || (data.type === 'panel' && data.name === 'lift'))
  ) {
    ws.send(JSON.stringify(data));
    return true;
  }
  return false;
};
// The sign combines the signed camera with the station's public readings.
const publicLive = (now = performance.now()) => room === STAGE && ws?.readyState === WebSocket.OPEN
  ? liveChannels(tvEye && now-tvEye.at<1200 ? tvEye.platforms : null,
      countsAsked===ws || wallTold===ws ? signCounts : null) : null;
// Existing camera overlays have 160 pixels beside the QR margin. Use the
// compact marks if the four channel names would hide the entire sign.
if (globalThis.liveBadge) globalThis.raxLiveSign = (width = 160) => {
  const live = publicLive();
  return live && (live.row.w <= width ? live.row : live.compact);
};
const broadcast = tiktokPanel({
  viewer: () => !!(selfMember?.signedIn && selfMember.handle && ws?.readyState === WebSocket.OPEN),
  camera: () => tvEye && performance.now() - tvEye.at < 1200 ? tvEye.platforms : undefined,
  eligible: () => room === STAGE && seat >= 0 && selfMember?.signedIn && selfMember.seat === seat &&
    selfMember.handle?.toLowerCase() === 'jeffrey' && ws?.readyState === WebSocket.OPEN,
  send,
  announce: text => {
    const node = document.getElementById('rax-broadcast');
    if (node) node.textContent = text;
  },
  openCenter: () => window.open('https://livecenter.tiktok.com/producer', '_blank', 'noopener,noreferrer'),
  connect: liveConnect,
});
// The next animation frame may be minutes away when a tab goes to sleep.
document.addEventListener('visibilitychange', () => {
  if (!document.hidden) return;
  if (facecam.capturing) closeFacecam();
  if (!gardenPanel.hidden) garden.pause();
  paintWall.quiet();
  arcade.pause();
  drift.pause();
  if (focusSaid) {
    send({type:'screen-focus',in:room,id:null});
    focusSaid = null;
    focusAt = -Infinity;
  }
});
// 🧱 What this page has asked Aesel for, each with its one state from the press to the end (build-line.mjs): the view draws them as a line at the top of the screen, wherever you look. An asking that cannot be sent is put there too with its reason: no control here is ever simply dead.
const builds = createBuilds({
  send,
  ready: (askedRoom) => !!owner && askedRoom === room,
  // (An asking not yet answered outlives the page loading itself again after a dropped socket: the tab's own storage.)
  kept: { read: () => { try { return sessionStorage.getItem('rax-asked'); } catch { return null; } }, write: (text) => { try { sessionStorage.setItem('rax-asked', text); } catch {} } },
});
const mineJob = (j) => !!owner && (j.asker || j.owner) === owner;
// 🧩 The view keeps each object's model under its geometry (view.mjs), so an
// object the room sends again at the same version keeps the geometry it
// already had: a build starting or ending re-made every model in the room,
// a stop for each, where only the new one needs making.
// The server sends each shape once per version to a page that keeps them
// (`shapes-kept`); later sends mark it `kept`, without geometry. One this page
// no longer has is asked for again, and stays out of the room till it comes.
const shapes = new Map(); // `id@version` → geometry
function keepShapes(before, after) {
  let lost = false;
  const list = [];
  for (const o of after) {
    const key = `${o.id}@${o.version}`;
    if (o.kept) {
      const geometry = shapes.get(key);
      if (geometry) list.push({ ...o, geometry });
      else lost = true;
      continue;
    }
    if (o.geometry) {
      if (shapes.has(key)) o.geometry = shapes.get(key);
      else {
        if (shapes.size > 4000) shapes.clear();
        shapes.set(key, o.geometry);
      }
    }
    list.push(o);
  }
  if (lost) send({ type: 'shapes-lost' });
  return list;
}
function heardJobs(list) {
  diagnostics.jobs(list.map((j) => j.id));
  for (const job of list) sfx.buildProgress(job.id, job.preview?.boxes?.length || 0);
  jobs = list;
  prompt.busy = seat >= 0 && jobs.filter((j) => j.owner === owner).length >= 3;
  // 🧱 The line follows the room's word; a build of ours moving on a step (generating, validating…) is a small tick, each higher.
  for (const b of builds.room(room, jobs, objects, mineJob)) {
    const step = ['generating', 'correcting', 'validating', 'waiting'].indexOf(b.phase);
    if (step >= 0) sfx.ringMove(5 + step);
  }
}
let heardRoom = null; // the room whose `objects` this socket last said (the line is only checked against a room that has spoken)
function refuseBuild(text, why) {
  builds.refuse(text, why);
  prompt.message = why.toUpperCase();
}
// The line's rows with what the room knows of each: a finished thing's name and where it stands from here.
function buildRows() {
  return builds.rows().map((b) => {
    const o = b.state === 'done' && b.objectId ? objects.find((x) => x.id === b.objectId) : null;
    if (!o) return b;
    let where = '';
    if (player) {
      const dx = o.x - player.x, dz = o.z - player.z, turn = ((((Math.atan2(dx, dz) * 180) / Math.PI - yaw) % 360) + 540) % 360 - 180;
      where = `${Math.round(Math.hypot(dx, dz))} m ${Math.abs(turn) < 45 ? 'ahead' : Math.abs(turn) > 135 ? 'behind you' : turn > 0 ? 'to your left' : 'to your right'}`;
    }
    return { ...b, name: o.geometry?.name || '', code: o.code || '', where };
  });
}

function tone(frequency, duration, volume = 0.04) {
  sfx.voice(frequency, duration, { volume });
}

function resumeKeyboard() {
  setFreeCursor(false);
  keyboardMode = true;
  touch.active = false;
  keepHands('keys');
}

async function capture(fromTapButton = false) {
  if (prompt.open) return;
  if (locked()) return;
  const resumeAudio = sfx.wake();
  if (!ws || ws.readyState === WebSocket.CLOSED) connect();
  if (guestInBowl() || (touch.active && !fromTapButton)) {
    await resumeAudio.catch(() => {});
    notice = '';
    return;
  }
  try {
    await canvas.requestPointerLock();
    if (fromTapButton) resumeKeyboard();
    await resumeAudio;
    notice = '';
  } catch (error) {
    console.info('Pointer capture:', error.message);
    notice = 'CLICK TO CAPTURE MOUSE';
  }
}

// Behind the curtain nothing is connected yet, but the room is persistent:
// fetch what stands in it so the world shows it from the first frame
// (2026-11-03). The socket's state replaces this when it joins.
async function peekRoom() {
  // Origin changes continuously. Its first picture comes from /play.
  if (isBowl(room)) return;
  try {
    const peeking = room;
    const r = await fetch(new URL(`./room?room=${encodeURIComponent(room)}`, import.meta.url), { cache: 'no-store' });
    if (!r.ok) return;
    const data = await r.json();
    if (ws && ws.readyState !== WebSocket.CLOSED) return; // Joined meanwhile: the live state wins.
    if (room !== peeking) return;
    park = data.park || null;
    if (data.tower) { towerTop = data.tower.top; listFloors(data.tower.listed); }
    if (Array.isArray(data.objects)) objects = data.objects;
    if (data.tiles && typeof data.tiles === 'object') tiles = data.tiles;
    if (Array.isArray(data.screens)) setScreens(data.screens);
    if (Array.isArray(data.chalk)) {
      chalkStrokes = data.chalk;
      chalkVersion++;
    }
  } catch {}
}
if (hosted) void peekRoom();

// A read-only window into the aim, for end-to-end checks (?debug only).
// (…and a way to set an effect off by hand, as the wire would bring it: raxEffect({ type: 'headpop', at, dir, off }). ?debug only.)
const raxDebug = query.has('debug');
if (raxDebug) window.raxSfx = sfx; // (?debug: the sounds, for a test to stop their clock and see it start again)
if (query.has('debug')) window.raxEffect = (e) => { view.effect(e); return true; };
if (raxDebug) window.raxSound = () => soundsHere; // (?debug: is this the window that sounds)
if (raxDebug) window.raxMouseSound = mouseSound; // (?debug: the mouse's sounds, for test/mouse-sound-browser.mjs)
if (raxDebug) window.raxOskie = () => {
  const sources=view.textures.sources();
  const uploads=id=>sources.find(s=>s.name==='fn:pool-'+id+':256')?.frames ?? 0;
  return {draws:view.textures.stats().frame, panel:station.frame, uploads:uploads('oskie'),
    slug:stationTitle(), id:station.id, sleeping:!!station.cover, drift:drift.stats(), rails:arcade.stats()};
};
if (raxDebug) window.raxSeatIdle = () => { seatIdleAt = performance.now(); seatIdleForced = true; return true; }; // (?debug: the idle seat's notice, for a test to look at)
if (raxDebug) window.raxSeatQuiet = (ms) => { seatActiveAt = Date.now() - ms; return true; }; // (?debug: the seat as if untouched for so long, for a test to see the countdown; the room's own clock is the test's to set)
if (query.has('debug'))
  window.raxDebug = () => ({
    dome:view.domeDisplay.status(),
    tramp:{ code:view.tramp.code, ...view.textures.sources().find(s => s.name === trampTexture(view.tramp.code, reducedMotion.matches)) },
    trampBowl:snapshot?.trampBowl && {code:view.bigTramp.code, active:!!snapshot.trampBowl.length,ink:view.trampInk.status(),
      ...view.textures.sources().find(s => s.name === trampTexture(view.bigTramp.code,reducedMotion.matches))},
    noPaint:paintWall.stats(),
    heldControls: CONTROL_KEYS.filter(code => keys.has(code)),
    episode: snapshot?.episode?.take, episodeWatching: showDeck.watching, episodePlayback: showDeck.playingTape, episodeSeconds: showDeck.elapsed == null ? null : showDeck.elapsed / HZ,
    gyro: gyro.status(),
    holding: heldItem()?.id,
    sunglasses: snapshot?.players?.[seat]?.sunglasses,
    seat,
    builds: builds.rows(),
    rc: snapshot?.rc && {cars:rcCars(),remote:player?.remote,driving:!!player?.rcDrive,near:reachRemote()?.id},
    cat: catOf() && {...catOf(),near:reachCat()},
    highBar:player?.highBar, barReach:canReachBar(player) && highBarOpen() && !holding(), barLayout:!!player?.flipOpen?.bar,
    room, park, home, tower, ride, bowlMode: liveBowl()?.bowlMode, bowlScheme: liveBowl()?.bowlScheme, bowlTurn: liveBowl()?.bowlTurn || 0, stageScheme: snapshot?.stageScheme, soccer: balls[0]?.panels, obby: snapshot?.obby, flower: snapshot?.flower, duel: snapshot?.duel,
    player: player ? { x: player.x, y: player.y, z: player.z, yaw: player.yaw, freeWalk: !!player.freeWalk, spinRate: player.spinRate, spinTurn: player.spinTurn } : null,
    sheetOpen, blueprint, orbitMix, audio:sfx.audio?.state, audible:sfx.ready,
    ownHeadDrawn: view.ownHeadDrawn(), towerCall: towerVoice.saying(), announcer: matSpeakerEnabled,
    times: player?.times ? { ...player.times, to: climb.to, typed: climb.typed, y: player.y, vy: player.vy } : null, // ✖️ the run in the tower, and the touch (times.mjs)
    third, droneView, boomLength, tabFit:snapshot?.players?.[seat]?.tabFit, paxPull:snapshot?.players?.[seat]?.paxPull, wristEquipped:hasWrist(), povkite:hasPovkite(), deviceProgress: view.deviceProgress(), sprinting:!!gamepad?.sprinting,
    yaw,
    pitch,
    locked: locked(),
    touchPad: touchHUD() ? touch.state(movePad(shownButtons())) : null, walkingToPoint: !!tapWalk,
    freeCursor, controlMode:controlMode(), pointerSource, touchButtons: shownButtons().map(({ name, x, y, w, h }) => ({ name, x, y, w, h })),
    origin: view.aimOrigin(),
    forward: view.aimForward(),
    up: view.cameraUp(),
    floorAim,
    corrections: { ...corrections },
    bodies: snapshot?.players?.flatMap((p,i)=>p?.alive?[i]:[]) || [],
    wristBounds: view.wristBounds(), wristButtons: deckOut() ? wristMenuPiece.buttons : [], wristVideo: replay?.held && !replay.whole ? reel.state : null, alive: player?.alive,
    simulationRate, hop, ballPreview, saberPreview, wristOpen: deckOut(), wristTab, wristPage, wristPoint: wristCursor, wristZoom: wristMagnification, wristSkizz: skizzNow, wristSnapshots: replay?.log?.length || 0, tick: snapshot?.tick,
    pending: pending.length,
    rtt: connection.rtt, voiceTiming,
    route: ws?.raxRoute?.name, checkingRoute: ws?.raxRoute?.checking, snapshotLag: connection.snapshotLag,
    attract: attract?.kind ?? null, streamWall: !!wallTold && wallTold === ws,
    trial:!!selfMember?.trial, ghostOf, guestMode, guestHopping: !!hopping, eyeZoom, guestLogin: !attract && titleControls() ? 'title' : null, startProgress, guestCodeReady:!!guestPair, watchOnly, focus: focusObject?.id || null, warpPeer: warp?.peerId || null, warpHint:peerWarpHint.amount, warping: !!warp,
    droneDeathAt: crashed?.at ?? null, pendingDeathTapes: pendingDeaths.size, hasDeathTape: !!lastTape,
    lock: lockOn?.id || null,
    keyboardLockEnabled, clickLockMode,
    nadeDrawing: nadeGrip?.since != null,
    lockCursor: lockOn?.cursor || null,
    dock: dock ? { id: dock.id, pixel: screenInstances.get(room + '/' + dock.id.slice(7))?.program?.pixels?.slice(0, 3), t: dock.t, way: dock.way, cursor: dock.cursor, to: dock.to, hot: panels.hot ? { id: panels.hot.panel.id, x: panels.hot.x, y: panels.hot.y } : null } : null,
    mirroredScreen: mirroredScreen && {id:mirroredScreen.id,seat:mirroredScreen.seat,eye:mirroredScreen.eye,zoom:mirroredScreen.zoom},
    fov: mirroredScreen ? mirroredScreen.eye.zoom * mirroredScreen.zoom * eyeZoom : (dock?.eye.zoom || 1) * focusZoom,
    nearing: !!nearing,
    inside: (() => { const p = keyPanel(); return p ? { id: p.id, keys: [...pieceKeys.keys()], ink: p.pixels.reduce((sum, v, i) => (sum + v * ((i % 251) + 1)) % 1000003, 0) } : null; })(), // ⌨️ the piece that has the keyboard, the keys it holds, and a sum of its picture
    whirr: { ...whirr, gains: sfx.servos ? sfx.servos.map((s) => s.out.gain.value) : null }, // (the servos' rates asked for, and how loud each stands)
    eye: seat < 0 ? { x: freecam.x, y: freecam.y, z: freecam.z } : null,
    myEye, lookers: [...drones.values()].filter((d) => performance.now() - d.at < 1500).map((d) => ({ id: d.id, name: d.name, room: d.room })), // (the drones drawn of others: test/ghost-drone-browser.mjs)
    notepatVoices: notepatScreen.voices,
    episodeTick: showDeck.elapsed,
    cameraMonitor: studioMonitor.diagnostics(),
    panels: panels.list.filter((p) => !p.hidden).map((p) => p.id),
    poolSurface: poolPanel.hidden ? null : pool.surface,
    poolFrame: poolPanel.frame,
    poolCursor: poolPanel.cursor,
    cursorAim, sight: freeSight(),
    canvas: { w: canvas.width, h: canvas.height, cw: canvas.clientWidth, ch: canvas.clientHeight },
  });
// 🎥 And a way to set the eye down for a picture (?debug only): where a drone hovers, and which way anyone looks.
if (query.has('debug'))
  window.raxLook = (at = {}) => {
    if (seat < 0) freecam = { ...freecam, ...Object.fromEntries(['x', 'y', 'z'].filter((k) => Number.isFinite(at[k])).map((k) => [k, at[k]])), vx: 0, vy: 0, vz: 0 };
    if (Number.isFinite(at.yaw)) yaw = at.yaw;
    if (Number.isFinite(at.pitch)) pitch = at.pitch;
    inputAt = performance.now(); // (not left to the idle tour)
  };

// 🚪 To another room of the one world: the same page, a new socket. What
// stood in the old room is put away first so it never shows in the new one.
// A place in the one world (the plaza, a block of the park, a floor of the
// tower), as against an instance: a game's arena or a named room.
const inWorld = (id) => id === HOME_ROOM || id === BASEMENT || id === 'lobby' || aloft(id) || /^[ew]\d{1,4}[ns]\d{1,4}$/.test(id);
// 🧭 This place's AC address, for the host's address bar: a game's own word
// (botbop, botbop~name), else rax~room; the lobby and your home are rax.
// 🏷️ This page's own address for a room. The world has one: the plaza, a
// block and a floor are all the bare address, and where you stand is kept for
// you, not written in it. Only a room outside the world has a word, `~room`.
// (🧭 While home is `origin`, the old plaza is a place asked for by its word, and keeps it.)
const addressOf = (id) => new URL(ONE_ROOM && id === PLAZA ? `./~${PLAZA_WORD}` : inWorld(id) ? './' :
  `./~${fieldWord(id) ?? (cubeFromKey(id) ? cubeWord(cubeFromKey(id)) : id)}`, import.meta.url);
// A link shared from the painting should put the next visitor at the same glass.
let showingPaint = visitPaint;
function tidyAddress() {
  const address = addressOf(room === STAGE && showingPaint ? paintAddress : room);
  if (!['localhost', '127.0.0.1', '[::1]'].includes(location.hostname)) joinURL = address.href;
  if (window.parent !== window) return; // (under the prompt the host keeps the address)
  if (history.state?.raxPrompt || location.pathname === '/prompt') return; // (🔁 the prompt is laid over the game: its address stands, for a reload: prompt-layer.mjs `restore`)
  try {
    address.search = location.search.replace(/([?&])room=[^&]*&?/, '$1').replace(/[?&]$/, ''); // (the rest as written: ?debug stays ?debug)
    window.history.replaceState(window.history.state, '', address);
  } catch {}
}
tidyAddress();
// 🦾 rax in words and calls (agent.mjs): a screen reader, a keyboard and an
// agent read the same state the eye does, and press the same inputs.
const placeName = (id) =>
  id === HOME_ROOM ? `The origin, cube ${cubeFull(ORIGIN)}, an open platform`
  : id===BLACKOUT.key ? 'Blackout, flashlight zombie survival'
  : zombieField(id) ? (zombieField(id) === FOUNDRY ? 'Foundry' : 'Silt') + ', cooperative zombie survival'
  : id === FOUNDRY.key ? 'Foundry, steel galleries around a trampoline'
  : id === SILT.key ? 'Silt, a market above a dry watercourse'
  : id === 'lobby' ? 'The plaza, at the foot of the tower'
  : id === BASEMENT ? 'The basement'
  : aloft(id) ? (tower?.here?.number ? `Floor ${tower.here.number} of the tower${tower.here.handle ? `, @${tower.here.handle}'s` : ''}` : 'Up the tower')
  : inWorld(id) ? `Block ${id} of the park`
  : `The room ${id}`;
let completedDraws = 0;
const agentSurface = createAgentSurface({
  canvas,
  sampleState: () => ({
    scene: sheetOpen ? 'rax' : blueprint ? 'prompt-over-rax' : 'prompt',
    hidden: document.hidden, away: away || sentAway || (sheetOpen && !sheetShown),
    focused: windowFocused(), resting, draws: completedDraws,
    renderer: canvas.raxStats?.backend ?? null,
    revision: loadedPage?.dataset.revision || loadedPage?.dataset.version || null, bootRevision: bootPageRevision,
    width: canvas.width, height: canvas.height, dpr: window.devicePixelRatio,
  }),
  read: () => {
    const me = selfMember || members.find((m) => (seat >= 0 ? m.seat === seat : false)) || null;
    const named = (m) => (m?.handle ? `@${m.handle}` : m?.name || 'someone');
    return {
      ...(snapshot?.jungle && {jungle:snapshot.jungle}),
      room, lifecycle: { startAt: worldCues.startAt, stopAt: worldCues.stopAt, updateAt: worldCues.updateAt, utc: roomUTC() }, voyage: platformSlab()?.ship && isBowl(room) ? bowlVoyage(roomUTC()/1000) : null, place: placeName(room), cube: room === HOME_ROOM ? ORIGIN : cubeFromKey(room), connected: !recovery.down && ws?.readyState === WebSocket.OPEN && !!snapshot && stale !== room,
      seat, player, eye: seat < 0 ? freecam : null, yaw, pitch, balloons: snapshot?.balloons,
      officePatrol: snapshot?.officePatrol?.participants.includes(seat) ? snapshot.officePatrol : null,
      ...(snapshot?.flower && {flower:snapshot.flower, flowerParts:flowerTargets(snapshot.flower, snapshot.tick/HZ)}),
      bowlMode: liveBowl()?.bowlMode, bowlScheme: liveBowl()?.bowlScheme, court:snapshot?.court, soccer:balls[0]?.panels,
      flowerProgress: myFlowers(),
      ...(snapshot?.survival && {survival:snapshot.survival,gates:battlefield(room,snapshot.survival.space)?.gates}),
      ...(snapshot?.headsRound && {
        headsRound:{
          lineup:snapshot.headsRound.lineup.map((kind,i)=>snapshot.tick-snapshot.headsRound.start>=REEL_STOPS[i] ? ENEMIES[kind]?.name || kind : null),
          left:snapshot.left ?? 0, result:snapshot.headsRound.result,
        },
        heads:snapshot.heads, gun:!holding() && !snapshot.headsRound.result && nearestGun(),
      }),
      ...(snapshot?.duel && {duel:duelState(snapshot.duel,snapshot.tick,snapshot.players,seat)}),
      holding: player?.remote!=null ? 'rc-remote-'+player.remote : heldItem()?.id,
      name: me ? named(me) : null, handle: me?.handle || null,
      people: (snapshot?.players || []).flatMap((p, i) => {
        if (!p || i === seat) return [];
        const m = members.find((x) => x.seat === i);
        return [{ id: `seat:${i}`, x: p.x, z: p.z, name: named(m), handle: m?.handle || null }];
      }),
      objects: objects.filter((o) => Number.isFinite(o.x) &&
        (!snapshot?.jungle || !o.item || snapshot.items?.some(it=>it.id===o.id && it.holder<0 && !it.away)) &&
        (snapshot?.court?.status !== 'live' || !o.item || snapshot?.items?.some(it => it.id === o.id)) &&
        !(snapshot?.headsRound && !snapshot.headsRound.result && o.item==='shoot')).map((o) => {
        const it = snapshot?.items?.find((x) => x.id === o.id);
        return { id: o.id, code: o.code, x: it ? it.x : o.x, z: it ? it.z : o.z, y: it ? it.y + 0.18 : undefined, name: o.geometry?.name || o.name || (o.item ? 'something to pick up' : 'a made thing') };
      }).concat(bowlMirrorHere() ? [bowlMirror] : [],
        homeWindow(room) ? [{...homeWindow(room).home,id:'bowl-window',name:'window to Raxbowl'}] : [],
        highBarOpen() ? [{id:'highbar',name:'high bar',x:HIGH_BAR.x,y:HIGH_BAR.y,z:HIGH_BAR.z}] : [],
        snapshot?.trampBowl ? [trampBowlTarget()] : [],
        (rcCars() || []).filter(c=>c.owner<0).map(c=>({
          id:'rc-remote-'+c.id, name:'RC remote', x:c.rx, z:c.rz,
        })),
        catOf() ? [{id:'raxbear', name:['Raxbear, asleep','Raxbear, sitting','Raxbear, walking','Raxbear, running','Raxbear, content under a hand','Raxbear, swatting','Raxbear, going to lie down','Raxbear, playing in the snow','Raxbear, tumbling through the air'][catOf().mood] || 'Raxbear', x:catOf().x, y:catOf().y, z:catOf().z}] : [],
        BARE_STAGE && room===STAGE && !onIce() && snapshot?.stageScheme==='practice'
          ? fieldDoors.map(({id,label,site:{x,y,z}})=>({id:stoneTarget(id),name:label+' window',x,y,z})) : [],
        BARE_STAGE && isBowl(room) && !focusedBowl() && snapshot?.stageScheme === 'practice' ?
          [...(room === STAGE ? paintPads.map(p=>({id:p.id,name:p.text+' button',x:p.x,y:p.y,z:p.z})) : []),
           !liveBowl()?.bowlScheme && {id:'soccer-stone',name:'Raxball serve',x:SERVE.x,y:SERVE.y,z:SERVE.z},
           !liveBowl()?.bowlScheme && {id:'campfire-stone',name:'Sad Campfire',x:FIRE_BUTTON.x,y:FIRE_BUTTON.y,z:FIRE_BUTTON.z},
           !liveBowl()?.bowlScheme && {id:'obby-stone',name:'Obby stone',x:OBBY_BUTTON.x,y:OBBY_BUTTON.y,z:OBBY_BUTTON.z},
           stoneEnabled(liveBowl()?.bowlScheme, 'flower') &&
             {id:'flower-stone',name:'flower stone',x:FLOWER_BUTTON.x,y:FLOWER_BUTTON.y,z:FLOWER_BUTTON.z},
           room === STAGE && {id:'jungle-stone',name:'Jungle window',x:JUNGLE_STONE.x,y:JUNGLE_STONE.y,z:JUNGLE_STONE.z},
           room === STAGE && {id:'drawing-stone',name:"Fungushead's window",x:DRAWING_STONE.x,y:DRAWING_STONE.y,z:DRAWING_STONE.z},
           !liveBowl()?.bowlScheme &&
             {id:'heads-stone',name:'Flying Heads stone',x:HEADS_BUTTON.x,y:HEADS_BUTTON.y,z:HEADS_BUTTON.z},
           stoneEnabled(liveBowl()?.bowlScheme, 'saber') &&
             {id:'saber-rack',name:'Raxette saber rack',x:RACK.x,y:RACK.y+.25,z:RACK.z},
           stoneEnabled(liveBowl()?.bowlScheme, 'rocket') &&
             {id:'rocket-rack',name:'Rocket Fight panel',x:ROCKET_BUTTON.x,y:ROCKET_BUTTON.y+.25,z:ROCKET_BUTTON.z}].filter(Boolean) : [],
        (snapshot?.bikes || []).map(row => boardObject(row, boardType(row), CFG.eyeHeight)).filter(Boolean)),
      screens: [
        ...screens.map((s) => ({ id: `screen:${s.id}`, x: s.x, y: (s.y || 0) + 1.525, z: s.z, name: `the screen showing $${s.code}` })),
        ...panels.list.filter((p) => !p.hidden && p.label).map(p => p===paintWall.panel
          ? {id:p.id,name:'No Paint wall',x:p.x,y:p.y,z:p.z}
          : {id:`panel:${p.id}`,x:p.x,z:p.z,name:`${p.label}, a piece to step into`}),
      ],
      half: half(), edges: aloft(room) ? [] : openEdges() || [], neighbours: park?.neighbours || null,
      said: chatLog.slice(-8).map((c) => ({ at: c.at, name: c.handle ? `@${c.handle}` : c.name || 'someone', text: c.text })),
      notice: updateStatus?.spoken || updateStatus?.text || reconnectNotice(recovery.links) || notice || courtNote(),
      voice: voiceAsk?.on && !voiceAsk.captionsOnly ? { level: voiceAsk.level, words: voiceAsk.interim(performance.now()) } : null,
    };
  },
  act: {
    look: (at) => { noteSeatControl(); if (Number.isFinite(at.yaw)) yaw = at.yaw; if (Number.isFinite(at.pitch)) pitch = at.pitch; inputAt = performance.now(); },
    press: (what) => {
      if (what==='use' && pressRemote('drive')) return;
      if (what==='drop' && player?.remote!=null && pressRemote('drop')) return;
      if (what === 'use' && !pressWallStone()) useQueued = true;
      else if (what === 'drop') dropQueued = true;
      else if (what === 'jump') queueJump();
    },
    say: (text) => !/^\s*\/(?:tiktok|live)(?:\s|$)/i.test(text) && (mapCommand(text) || soundCommand(text) || episodeCommand(text) || voiceCommand(text) || send({ type: 'say', text: text.slice(0, CHAT_MAX) })),
    elevator: (to) => send({ type: 'elevator', to }),
    signIn: () => askAccount('account'),
    drone: () => takeDrone(),
    // 🎥 The view stepped back behind the body by so many metres (the wrist's camera), or 0 for the eyes again.
    behind: (metres) => { chooseThird(metres > 0); if (third) { boomLength = clamp(metres, BOOM_MIN, BOOM_MAX); keepBoom(); } return third; },
    body: () => (seat < 0 && selfMember?.canTakeBody ? (takeBody(), true) : false),
  },
});
// The room pairs a signed-in agent with this account's tab.
let missionBoard = null;
function setMissionBoard(board) {
  if (!board) clearLogin();
  missionBoard = board;
  pool.receive(board, performance.now());
}
const agentFlight = createAgentFlight({ api: agentSurface.api, send });
function placePath() {
  if (room === STAGE && showingPaint) return '/rax~nopaint';
  const g = scheme();
  if (g?.at(room)) return room.startsWith(`${g.name}-`) ? `/${g.name}~${room.slice(g.name.length + 1)}` : `/${g.name}`;
  // The world has one address: the plaza, a block and a floor of the tower
  // are all rax. Only a room outside the world has a word of its own.
  return ONE_ROOM && room === PLAZA ? `/rax~${PLAZA_WORD}` : inWorld(room) ? '/rax/' : `/rax~${fieldWord(room) ?? room}`;
}
let enteringPrint = null, shopCrossing = false;
function travel(to, chosen = true, receipt = null, riding = null, at = null, ack = null, here = false, gib = null, windowId = null) {
  if (to!==room) flashlightOn=true;
  visitJukebox = to==='jukebox';
  visitTitle = visitJukebox ? jukeboxAt(roomUTC()) : to;
  visitGarden = gameAddress(visitTitle);
  automaticCart=visitTitle==='drift-carts';
  visitRack = rackVisit(to);
  visitPractice = practiceAddress(to);
  visitPaint = to === paintAddress;
  const trampVisit = trampAddress(to);
  if (trampVisit) {
    if (!focusedBowl()) view.tramp.select(trampVisit, trampRound());
    to = STAGE;
  }
  visitFacecam = facecamAddress(to);
  if (visitFacecam) {
    previewLook(visitFacecam.handle);
    if (!facecam.capturing) facecam.showPreview();
    to = STAGE;
  }
  if (visitGarden || visitRack || visitPractice || visitPaint) to = STAGE;
  if (typeof to === 'string') to = placeFor(to); // (🏠 one room: nowhere else in the world to go)
  if (to === room && focusedBowl() && !fieldDoor(visitRack)) visitGarden = visitJukebox = visitRack = visitPaint = automaticCart = false;
  if (!/^[a-z0-9-]{1,32}$/.test(to) || to === room) return;
  if (facecam.sharing) closeFacecam();
  puppets.clear();
  // 🚶 The body goes on between the two rooms (held): it keeps walking by its
  // own commands, which the next room runs when it seats it. A walk across
  // a block's edge keeps its motion and the commands the old room never ran.
  inputAt = performance.now();
  const walk = Number.isInteger(ack), from = room;
  const link=windowById(windowId), back=from!==STAGE;
  windowStep=null;
  if (link) {
    if (streakNote?.window) streakNote=null;
    yaw=portalYaw(link,yaw,back);
    if (inHeadset) headset.turn(portalTurn(link,back));
    tapWalk = tapShot = lockGlide = null;
    fromJungle = false;
  }
  if (walk) crossing = { from, to, at: performance.now() };
  // The ball stays where it is in the world: over a seam it is a block
  // away in the new room's metres; by any other way it is out of sight.
  const leavingTower = walk && aloft(from) && !!cellOf(to);
  const oldCell = walk && cellOf(leavingTower ? 'lobby' : from), newCell = walk && cellOf(to);
  const floorHeight = leavingTower ? altitude(tower?.here?.number || 0) : 0;
  const continuous = here && player && oldCell && newCell;
  const dx = oldCell && newCell ? wrap(oldCell.i - newCell.i) * SPAN : 0;
  const dz = oldCell && newCell ? wrap(oldCell.j - newCell.j) * SPAN : 0;
  balls = walk && !link ? balls.map(b => ({ ...b, x: b.x + dx, z: b.z + dz })) : [];
  // 🪞 A drone brought after its body over a block's line is where it was in the world: it flies on from there, it is not set down again.
  if (seat < 0 && here) {
    const a = cellOf(from), b = cellOf(to);
    if (a && b) { freecam = { ...freecam, x: freecam.x + wrap(a.i - b.i) * SPAN, z: freecam.z + wrap(a.j - b.j) * SPAN }; eyeCarried = true; followFlight = null; }
  }
  if (continuous) presentation.translate(dx, dz, floorHeight);
  held = from !== GIB_ROOM && to !== GIB_ROOM && (receipt || here) && at && player && seat >= 0
    ? { ...(link ? spawn(seat,player.life,halfOf(to)) : player), vx: 0, vz: 0, ...(walk ? at : { x: at.x, z: at.z }), walk, until: performance.now() + 20000 } : null;
  const owed = held && walk ? pending.filter((c) => c.seq > ack).slice(-HORIZON) : [];
  if (chosen) roamed = true;
  selectTarget(null);
  yardQuiet(); // (a tone held on a piece in the yard does not follow into the next room)
  // The live room may have changed since the neighbourhood was fetched.
  if (cellOf(from) && heardRoom === from) {
    world ||= { blocks: [], floors: [] };
    let departing = world.blocks.find(b => b.id === from);
    if (!departing) {
      departing = { id: from, plaza: from === 'lobby', neighbours: park?.neighbours || {} };
      world.blocks.push(departing);
    }
    const poses = new Map((snapshot?.items || []).map(it => [it.id, it]));
    departing.objects = objects.map(o => {
      const it = poses.get(o.id);
      return it ? { ...o, x: it.x, y: it.y, z: it.z } : o;
    });
    departing.screens = screens.map(({ id, x, z, yaw, code }) => ({ id, x, z, yaw, code }));
    departing.tiles = tiles;
  }
  for (const id of screenFingers.keys()) endScreenFinger(id, null);
  liftPieceKeys();
  notepatScreen.leave();
  voxLeave();
  room = to;
  if (riding) {
    // 🛗 The car leaves at once and the next floor is already known: the
    // ride is the distance between the two, travelled for real.
    // Asked while the car ran: it starts from where it is, not from the
    // floor it was on its way to.
    const now = performance.now(), running = rideMoving(now) ? liftAt(now) : 0;
    const span = altitude(riding.from) - altitude(riding.to) + running;
    ride = { ...riding, ...(running ? { from: floorAt(altitude(riding.from) + running + 0.5, [riding.from, ride?.from]) } : {}), at: now, span, seconds: rideSeconds(span), rung: false };
    tower = { ...(tower || {}), here: riding.to ? { number: riding.to, handle: riding.handle, colors: null, ...(to === ROOF ? { room: ROOF, roof: true } : {}) } : { room: 'lobby', number: 0 }, owner: false };
    // 🚪 The door is shut while it runs: the rider walks about inside (world.mjs `shut`); the next room says the same when it seats them.
    if (held) held.shut = shutTicks(ride.seconds, HZ);
    sfx.ringMove(ride.to > ride.from ? 9 : 4);
  } else {
    tower = null;
    ride = null;
  }
  passage = receipt;
  beyond = new Map(); // (the next room tells them in its own metres)
  tvEye = null;
  farShots = [];
  drones = new Map();
  crashed = null; warp = null;
  park = null;
  walkAt = walk ? 0 : performance.now() + 1000;
  objects = [];
  tiles = {};
  // What the world stream already knows of the place stands there at once:
  // the ground and things were on screen a block away a moment ago.
  const known = world?.blocks.find(b => b.id === to) || world?.floors?.find(f => f.id === to);
  if (known) {
    park = known.neighbours ? { neighbours: known.neighbours, plaza: known.plaza } : null;
    objects = known.objects || [];
    tiles = known.tiles || {};
  } else if (walk && walkEdge && oldCell && newCell) {
    // Nothing known of the place yet but the way in: that side leads back.
    park = { neighbours: { [BACK[walkEdge]]: from }, plaza: false };
  }
  setScreens(known?.screens || []);
  void streamWorld();
  wristFrames.clear();
  watches.clear();
  deckSaid = null;
  chalkStrokes = [];
  chalkVersion++;
  tidyAddress();
  toHost({ type: 'rax:sheet:place', path: placePath() });
  if (inWorld(room)) {
    lastPlace = room;
    try { localStorage.setItem('rax-place', room); } catch {}
  }
  if (here && ws?.readyState === WebSocket.OPEN) {
    // 🧵 The socket stays: the server has moved the body, and the next room's
    // words are next on this wire. Only what was known of the room left goes.
    coolDown();
    const print = view.gib.frame;
    const carry = here && to === GIB_ROOM && gib && print && print.room === from &&
      print.seat === seat && print.life === gib.life && (print.kind === 'air') === (gib.kind === 'air');
    unseat(continuous || !!link);
    shopCrossing = !!(gib || (from === GIB_ROOM && at?.midlife));
    if (carry) enteringPrint = print;
  } else if (ws && ws.readyState !== WebSocket.CLOSED) {
    const old = ws;
    ws = null; // its close is ours, not an outage
    old.close();
    // 🚪 The next room's door is already open: step through it.
    const door = warm.get(to);
    if (door) warm.delete(to);
    coolDown(walk ? from : null); // (the room just left keeps its door: the way straight back)
    if (walk && door?.ready && door.socket.readyState === WebSocket.OPEN) connect(door);
    else {
      if (door) { door.socket.onclose = door.socket.onerror = door.socket.onmessage = null; try { door.socket.close(); } catch {} }
      connect();
    }
  } else void peekRoom();
  if (held && owed.length) {
    // Unacknowledged movement belongs on the far side. Don't replay a
    // bowl interaction against the runner's newly equipped shotgun.
    pending = owed.map((c, i) => link
      ? {...portalCommand(link,c,back), seq:i+1}
      : {...c, seq:i+1});
    seq = pending.length;
    for (const c of pending) held = { ...move(held, c, solids(), 0, fixedBoxes(), flat(), openEdges(), half()), walk, until: held.until };
  }
  if (continuous && held) presentation.correct(held);
  if (link && held) {
    presentation.reset(held);
    windowStep={window:link,back:!back,arriving:true,rim:at?.raxball===false,at:performance.now(),t:0};
  }
}
// 🚪 The rooms next door, held open while you are near their seam: each
// has answered and knows who you are, and waits (wait=1). Stepping over,
// the passage is handed to the one already open, so there is no new
// connection to make. Its room's words are kept to be heard on stepping in.
const STAY = true;
const WARM_NEAR = 6, WARM_FAR = 7; // metres from a block's line: open within, let go beyond
const warm = new Map(); // room → { socket, words, ready }
function warmUp(to) {
  if (warm.has(to) || warm.size >= 3) return;
  const url = playURL(to, import.meta.url);
  url.search = new URLSearchParams({ room: to, protocol: PROTOCOL, paint: 'surface', wait: '1', ...(accountExpected() ? { account: '1' } : {}) });
  const entry = { socket: gameSocket(url), words: [], ready: false };
  warm.set(to, entry);
  entry.socket.onmessage = (e) => {
    if (typeof e.data !== 'string' || e.data.startsWith('{"type":"snapshot"')) return; // the room's motion is not kept
    let type = '';
    try { type = JSON.parse(e.data).type; } catch { return; }
    // (What only happened once is not heard again: a line said, a pong, an answer to an asking.)
    if (['whereabouts', 'ball', 'balls-away', 'gate', 'said', 'pong', 'dev-log', 'input', 'travel', 'jobs', 'build-result', 'build-accepted', 'elevator-result'].includes(type)) return;
    if (entry.words.length < 256) entry.words.push(e.data);
    if (type === 'welcome') {
      // Say who is at the door now, so the step in has nothing to wait for.
      entry.ready = true;
      const token = tvProfile().owner;
      if (token) entry.socket.send(JSON.stringify({ type: 'identity', token, ...(ff1Player && { surface: 'ff1', where: secondPlayer ? 'pad' : window.top !== window ? 'framed' : 'top' }) }));
      if (accountExpected()) void accountToken().then((accessToken) => {
        if (accessToken && warm.get(to) === entry && entry.socket.readyState === WebSocket.OPEN) entry.socket.send(JSON.stringify({ type: 'account', accessToken }));
      });
    }
  };
  entry.socket.onclose = entry.socket.onerror = () => { if (warm.get(to) === entry) warm.delete(to); };
}
function coolDown(keep = null) {
  for (const [to, entry] of warm) {
    if (to === keep) continue;
    warm.delete(to);
    entry.socket.onclose = entry.socket.onerror = entry.socket.onmessage = null;
    try { entry.socket.close(1000, 'walked away'); } catch {}
  }
}
// Each frame: which neighbours' lines are you near?
function tendWarm() {
  // 🧵 The socket stays from room to room, so no door is held open ahead of a step. (STAY off: the doors again, for a server that hands out passages.)
  if (STAY) return;
  if (!(park?.neighbours && player && seat >= 0 && sheetOpen && !held)) { if (!held) coolDown(); return; }
  const h = half(), near = [];
  for (const [side, d] of [['east', h - player.x], ['west', h + player.x], ['north', h - player.z], ['south', h + player.z]]) {
    const to = park.neighbours[side];
    if (!to) continue;
    if (d < (warm.has(to) ? WARM_FAR : WARM_NEAR)) near.push([d, to]);
  }
  near.sort((a, b) => a[0] - b[0]);
  const wanted = near.slice(0, 2).map(([, to]) => to);
  // 🔙 And this room's own door, for turning straight back once over the line.
  if (wanted.length) wanted.push(room);
  for (const to of [...warm.keys()]) if (!wanted.includes(to)) { const e = warm.get(to); warm.delete(to); e.socket.onclose = e.socket.onerror = e.socket.onmessage = null; try { e.socket.close(1000, 'walked away'); } catch {} }
  for (const to of wanted) warmUp(to);
}
// 🧊 What is drawn of a room's match: its snapshots, the bodies eased between them, the tape. (Apart from `unseat`, so that an outage can keep it: `stale`.)
let courtReply = null;
function courtNote() {
  const c = snapshot?.court;
  if (!c || !isBowl(room)) return '';
  if (courtReply?.until > performance.now()) return courtReply.text;
  if (focusedBowl() || (player?.remote!=null && !c.review)) return '';
  if (seat < 0 && c.status === 'live') return 'Spectating resumes after this round';
  if (c.status === 'verified') return 'Result verified · T /standings';
  if (c.status === 'interrupted') return 'Players changed · Round cancelled';
  if (c.status === 'practice') return 'Practice · No wins recorded';
  if (c.status === 'live') return c.review ? 'Competitive · T /report last 12s' : 'Competitive · T /standings';
  if (c.status === 'ended') return 'Round ended · T /standings';
  return '';
}
function episodeStatus(text) {
  scrollback.push({at:performance.now(), seat:-1, name:'VHS', text});
}
const showDeck = episodeDeck(episodeStatus, sfx);
const announceEpisode = episodeAnnouncer(canvas);
const camera = cameraRecorder(canvas, sfx);
const studioMonitor = cameraMonitor(panels, canvas, line => episodeCommand('/episode ' + line));
let monitorAsked = false; // 📺 (Camera OS stands in the bowl only when asked for: `/episode monitor` or the wrist's Camera OS; `/episode off` or leaving the room puts it away. It stood there always, dark, 2026-12-09, @jeffrey: "remove the tvs screen from the bowl".)
let cameraBusy = false, currentTake = null, pendingPost = null;
const cameraClips = [];
function cameraStatus(text) {
  episodeStatus(text);
  studioMonitor.status(text);
}
async function editEpisode(action, args) {
  if (cameraBusy) return cameraStatus('Camera busy');
  cameraBusy = true;
  const returnToMonitor = action === 'clip' && dock?.id === 'panel:episode-monitor' && !showDeck.watching;
  try {
    const token = await accountToken();
    if (!token) throw Error('Sign in as @jeffrey to post camera tapes');
    const account = await verifyAccount(token);
    if (account.handle.toLowerCase() !== 'jeffrey') throw Error('Sign in as @jeffrey to direct');
    if (action === 'retry') {
      if (!pendingPost) throw Error('No pending upload');
    } else {
      if (pendingPost) throw Error('Use /episode retry to finish the pending upload');
      if (action === 'clip') {
        const seconds = Number(args[0] || 4);
        if (!currentTake) {
          if (snapshot?.episode) showDeck.follow();
          else await showDeck.play(room);
          await new Promise(resolve => requestAnimationFrame(()=>requestAnimationFrame(resolve)));
        }
        if (!currentTake) throw Error('Watch an episode before recording');
        cameraStatus('Recording ' + seconds + 's');
        const file = await camera.record(seconds,currentTake,account.handle);
        pendingPost = {file,seconds,sourceClip:true};
        if (returnToMonitor) showDeck.stop();
      } else {
        const codes = args.length ? args : cameraClips;
        await import('./jszip.js');
        const edit = await spliceCameraTapes(window.JSZip,codes,async code => {
          const response = await fetch('https://aesthetic.computer/media/tapes/' + code.slice(1) + '.zip');
          if (!response.ok) throw Error('Could not load ' + code);
          return response.arrayBuffer();
        },account.handle);
        pendingPost = {...edit,sourceClip:false};
      }
    }
    const {code} = await postTape(pendingPost,{token,seconds:pendingPost.seconds,source:'rax-camera'});
    const address = '!' + code;
    if (pendingPost.sourceClip) cameraClips.push(address);
    else {
      cameraClips.length = 0;
      studioMonitor.setTape(address);
    }
    pendingPost = null;
    cameraStatus('Posted ' + address);
  } catch(error) { cameraStatus(error.message); }
  finally {
    if (returnToMonitor) showDeck.stop();
    cameraBusy = false;
  }
}

let cleanEpisode = false;
function toggleEpisode() {
  cleanEpisode = false;
  if (showDeck.watching) showDeck.stop();
  else if (snapshot?.episode) showDeck.follow();
  else void showDeck.play(room);
}
// Last-mile failures can be audible to a player even when the browser's
// graph and clock look healthy. Mark the next sample without posting chat.
function soundCommand(text) {
  if (text.trim().toLowerCase() !== '/nosound') return false;
  sfx.health.report();
  streakNote = { text:'audio report queued', until:performance.now()+1800, color:0x65d9ff };
  return true;
}
// These commands never enter public chat.
function mapCommand(text) {
  const body = snapshot?.players?.[seat];
  const choice = bowlSunglasses(text, body?.sunglasses);
  if (choice) {
    let message = choice.message;
    if (!body || !(isBowl(room) || room===GIB_ROOM)) message = 'Wear sunglasses in the bowl';
    else if (!body.sunglasses) message = 'Sunglasses in the Gib Shop · '+SUNGLASSES_COST+' bops';
    else if (body.sunglasses !== choice.lens.name &&
        !send({type:'wear-sunglasses',in:room,life:body.life,lens:choice.lens.name})) message = 'Game offline. Retry.';
    streakNote = {text:message, until:performance.now()+3200};
    return true;
  }
  const to = fieldCommand(text,room,HOME_ROOM);
  if (to) {
    if (to!==HOME_ROOM && remindGuest('games')) return true;
    if (to !== room) travel(to);
    return true;
  }
  if (!/^\/(?:maps|zombies)(?:\s|$)/i.test(text)) return false;
  streakNote = {text:'/zombies  /foundry  /silt  /blackout  /bowl', until:performance.now()+6500};
  return true;
}

function episodeCommand(text) {
  if (!/^\/episode(?:\s|$)/i.test(text)) return false;
  const [,action,...args] = text.trim().toLowerCase().split(/\s+/);
  const take = args[0];
  if (['clip','splice','retry'].includes(action)) { void editEpisode(action,args); return true; }
  if (action === 'screen' || action === 'monitor') {
    try {
      if (room !== STAGE) throw Error('Camera OS is in Origin');
      if (take) studioMonitor.setTape(take === 'live' ? '' : take);
      showDeck.stop();
      monitorAsked = true;
      studioMonitor.show(true);
      selectTarget('panel:episode-monitor');
    } catch(error) { cameraStatus(error.message); }
    return true;
  }
  if (action === 'premiere') {
    send({type:'episode-screen',code:take});
    return true;
  }
  if (action === 'clean' || action === 'watch' || action === 'slow' || action === 'replay') cleanEpisode = action === 'clean' || (action === 'slow' && take === 'clean');
  if (action === 'clean') {
    if (snapshot?.episode && !take) showDeck.follow();
    else void showDeck.play(room,take);
  }
  else if (action === 'roll') send({type:'episode-start'});
  else if (action === 'replay' || action === 'slow') void showDeck.play(room, action === 'slow' && take === 'clean' ? args[1] : take, action === 'slow');
  else if (action === 'watch') { if (snapshot?.episode) showDeck.follow(); else void showDeck.play(room); }
  else if (action === 'off') { showDeck.stop(); monitorAsked = false; }
  else episodeStatus('Origin VHS: /episode watch, clean, replay, slow, roll, monitor, clip, splice, premiere or off');
  return true;
}
function dropPicture(keepMotion = false) {
  portalView = null;
  windowStep = null;
  pausedView = null;
  bowlTransfer?.abort();
  bowlPlayback.reset();
  duelPlayback.reset();
  saberPreview = readyMove = null;
  ballPreview = ballStride = null;
  if (balls[0]?.panels) balls = [];
  showDepartures([]);
  showDeck.stop();
  camera.stop(Error('Left the recording room'));
  studioMonitor.setTape('');
  monitorAsked = false;
  enteringPrint = null;
  shopCrossing = false;
  view.gib.clear();
  gibShop.show(null);
  replayLog = []; pendingDeaths.clear(); replay = null; deathShow = null; lastTape = null; stains = []; waveScore = null; wristOut = false; wristEntry = null; wristTab = 'xyz';
  history = [];
  player = null;
  snapshot = null;
  matSpeaker?.setMat(null);
  rounds.clear();
  view.clearGore?.();
  if (!keepMotion) presentation.reset(null);
  playback.reset();
  remoteEase.reset();
  creatures.reset();
  bodies.reset();
  bodyTracks.reset();
}
function setSeat(next) {
  // A phone can sign the spectator in without a navigation. Walk the new
  // player up to the painting they were watching, without casting a vote.
  if (seat < 0 && next >= 0 && guestMode === 'nopaint' && !focusedBowl()) visitPaint = true;
  if (next !== seat) {
    broadcast.clear();
    puppets.clear();
    predictedSelfBops.clear();
    third = thirdBeforeLock = false;
    deviceSaid = '';
  }
  if ((next < 0 || next !== seat) && facecam.capturing) closeFacecam();
  // A screen entered on foot has no drone home. End the old camera's
  // glide and release its controls before the new seat can draw a frame.
  if (next !== seat && dock) {
    comeOut();
    pointScreen('lift');
    dock = null;
  }
  seat = next;
}
// What was known of a room's match goes when the body leaves it: its
// snapshots, its count of commands, what was predicted in it.
function unseat(keepMotion = false, keepPicture = false) {
  fieldCalls=null;
  broadcast.clear();
  puppets.clear();
  sfx.quiet();
  padPlayback.clear();
  hop = null;
  pending = [];
  prediction = null;
  resetPrediction = false;
  seq = sentSeq = 0;
  eventId = 0;
  if (!keepMotion) debt = 0;
  if (!keepPicture) dropPicture(keepMotion);
  freecamPlaced = false;
  gate = null;
  authState = null; joinAt = performance.now();
  joiningUntil = performance.now() + 7000;
}
// Hold the last view during a reload. On a first visit, look down from
// the sky until the server supplies the first pose.
let entryView = null, pausedView = null;
const coldBowl = () => !connectAttempts && room === STAGE && BARE_STAGE && !held && !passage &&
  !visitGarden && !visitRack && !visitPractice && !visitPaint && !addressVisit && !query.has('film') && !secondPlayer && !consoleMode && !reducedMotion.matches;
function connect(adopt = null, replacing = null) {
  bowlTransfer?.abort();
  setMediaIdentity(null);
  bootMark('connect');
  const url = playURL(room, import.meta.url); // (a room kept on another box opens there: world.mjs ROOM_HOSTS)
  // 🔐 Signed in on this page: fetch the token while the socket opens, and
  // ask the server to keep the seat for the handle (no guest name first).
  const account = accountExpected() ? accountToken() : null;
  url.search = new URLSearchParams({ room, protocol: PROTOCOL, mirror: '1', stay: '1', ...(passage ? { passage } : {}), ...(account ? { account: '1' } : {}), ...(query.has('film') || camFollow === 'signed' || (!account && addressVisit) ? { watch: '1' } : {}) }); // (stay: one socket from room to room)
  if (!query.has('film')) url.searchParams.set('puppets','1');
  guestPlay = false;
  // Let the server match a returning guest by its existing owner token
  // before asking for a trial seat. Otherwise it spawns a second body.
  let returningTrial = !!(replacing && selfMember?.trial);
  if (!returningTrial && wantsTrial()) url.searchParams.set('trial','1');
  if (!adopt && coldBowl()) {
    url.searchParams.set('entry','sky');
    // This tab's last view is only a camera while the server verifies
    // the player. It is never sent as a requested player position.
    const last = outageLook?.room === room && Date.now() - outageLook.at < 10 * 60000 ? outageLook : null;
    entryView = last && [last.x,last.y,last.z].every(Number.isFinite)
      ? {x:last.x, y:last.y, z:last.z, yaw:last.yaw, pitch:last.pitch}
      : skyEntry(spawn(0,1,half()));
  } else entryView = null;
  url.searchParams.set('paint', 'surface');
  unseat(false, stale === room); // 🧊 (back after an outage: the last picture stays until the room's welcome)
  const returning = stale === room && room === STAGE && seat >= 0 && player?.alive;
  flightStarted = !entryView && !returning && sheetOpen && !held && (!hosted || sheetShown) ? performance.now() : null;
  flightLanded = null;
  notice = held ? '' : 'CONNECTING';
  // 🚶 Walking over a seam you are still you and the line is still the line:
  // your face, your ping and the roster stay up until the next room speaks.
  if (held?.walk) { connection.pending.clear(); connection.next = 0; }
  else {
    connection.reset(); matClock.reset(); matSoundPhase=null;
    if (stale !== room) { members = []; selfMember = null; }
  }
  connectAttempts++;
  logNet(adopt ? `stepping into room ${room} (its door was open)` : `connecting to room ${room} (try ${connectAttempts})`);
  ws = adopt ? adopt.socket : gameSocket(url);
  const socket = ws;
  // Keep the old body until the new socket proves its identity. The
  // previous eye only identifies which of this account's screens moved.
  const previousEye = replacing ? myEye : undefined;
  const retire = () => {
    if (!replacing) return;
    clearTimeout(retirement);
    replacing.close();
    replacing = null;
  };
  const reclaimTrial = () => {
    if (!returningTrial || socket !== ws || !guestPlay || !wantsTrial() || selfMember?.handle) return;
    if (send({type:'guest-play'})) returningTrial = false;
  };
  const retirement = replacing && setTimeout(() => {
    reclaimTrial(); // An unavailable identity service shouldn't strand a guest in the lobby.
    retire();
  }, 4500);
  flowerRecord = null;
  movement?.close();
  regional?.close();
  const race = regional = routeRace(socket, (state, host, epoch, at) => {
    if (socket === ws && socket.readyState === WebSocket.OPEN && epoch === movementEpoch &&
        room === STAGE && seat >= 0 && state.players[seat] && !passage && !held)
      socket.onmessage?.({ parsed:state, route:host, at });
  }, { limitStalledReplay: ff1Artwork });
  movementEpoch = 0;
  predictionTick = -1;
  bowlCorrection = null;
  wire.reset();
  let ballClock = new BallClock();
  const calls = ballCalls(sfx, undefined, () => socket === ws && !replay && !deathShow && !voxLine && !updateVoice && !secondPlayer);
  // The mat has its own spatial voice. Other tricks follow their riders.
  const trickOptions = {
    prepare: (key, call) => bounceClip(call, key, loadCall(key), sfx),
    available: () => socket === ws && !replay && !deathShow && !voxLine && !updateVoice && !secondPlayer,
  };
  const tricks = trickVoice(sfx, trickOptions);
  matSpeaker?.setMat(null);
  const matVoice = trickVoice(sfx, { ...trickOptions, localSeat: () => seat,
    available: () => trickOptions.available() && sfx.audible() });
  const speaker = trampolineSpeaker(matVoice, matSpeakerEnabled, () => sfx.ear);
  matSpeaker = speaker;
  function receiveBalls(data, fast = false, repeated = false) {
    const now = performance.now(), sim = simulationTime(now);
    const at = ballClock.sample(data.tick, sim);
    if (at === null) {
      if (data.panels?.phase === 'play') bowlPlayback.wire?.ballPacket(false,fast);
      return;
    }
    data.at = at;
    const tick = matClock.tick(now) ?? data.roomTick ?? snapshot?.tick;
    const sound = bowlPlayback.receive(balls[0], data, sim, tick, seat, fast, repeated);
    if (sound && data.panels?.cue && !replay && !deathShow) sfx.soccer(data.panels.cue, data);
    calls(replay || deathShow || secondPlayer ? null : data.panels, now, tick, simulationRate);
    balls = data.type === 'balls-away' ? [] : [data, ...(data.others || []).map(b => ({ ...b, at }))];
  }
  const lane = movement = movementChannel(socket, (state, source) => {
    if (state.blades) {
      if (socket!==ws || socket.readyState!==WebSocket.OPEN || state.epoch!==movementEpoch ||
          state.room!==room || held || passage || replay || deathShow || !canPlayDuel(state,snapshot,seat,seq)) return false;
      if (duelPlayback.receive(state.duel,{...state,now:simulationTime(performance.now())})) {
        for (const event of state.blades) if (saberEvent(event) && duelPlayback.audible(event)) {
          saberSound(event);
          if (event.type==='saberClash') view.effect(event);
        }
      }
      return false;
    }
    if (state.pads) {
      if (socket!==ws || socket.readyState!==WebSocket.OPEN || state.epoch!==movementEpoch ||
          state.room!==room || !snapshot?.obby || state.pads.startedAt!==snapshot.obby.startedAt ||
          !Number.isSafeInteger(state.tick) || state.tick<=snapshot.tick || !Number.isSafeInteger(state.ack) ||
          state.ack<0 || state.ack>seq || state.seat!==seat || held || passage || replay || deathShow) return false;
      receivePads(state.pads,state.tick,state.ack,snapshot.players[seat]?.life,performance.now());
      return false;
    }
    // 📦 A whole snapshot off the datagram lane, ahead of the socket: the same handler takes it, and its copy on the
    // socket, coming later, is dropped there as not newer (so a backlog after a Wi-Fi stall is only parsed, not applied).
    if (state.snapshot) {
      if (socket !== ws || socket.readyState !== WebSocket.OPEN || state.epoch !== movementEpoch || state.room !== room ||
          state.snapshot.type !== 'snapshot' || !Number.isSafeInteger(state.snapshot.tick)) return false;
      socket.onmessage({ parsed: state.snapshot });
      return true; // (it carries this body's correction too, the 'fix' a lagging socket used to need)
    }
    if (state.ball || state.flight) {
      const ball = state.ball || state.flight;
      if (socket === ws && socket.readyState === WebSocket.OPEN && state.epoch === movementEpoch &&
          state.room === room && ball.type === 'ball' && Number.isSafeInteger(ball.tick)) {
        wire.datagram('ball');
        if (state.ball || canPlayFlight(balls[0],ball,state.after))
          receiveBalls(ball,true,!!state.flight && ball.panels?.cue==='kick');
      }
      return false; // the movement diagnostic counts player corrections
    }
    // 📡 The others' bodies, ahead of the socket (net.mjs BodyTracks): each carries its track on, and its clock.
    if (state.bodies) {
      if (socket !== ws || socket.readyState !== WebSocket.OPEN || state.epoch !== movementEpoch || state.room !== room || held || passage) return false;
      const at = performance.now(), sim = simulationTime(at);
      for (const [s, step] of bodyTracks.datagram(state.tick, state.bodies, seat)) bodies.hear(s, step, sim, bodyTracks.track(s).at(-1).players[s]);
      if (source === 'udp') {
        wire.datagram('bodies', state.tick, at);
        return false;
      }
      // A backup frame carries the local correction with the nearby poses.
    }
    if (socket !== ws || socket.readyState !== WebSocket.OPEN || !player || !snapshot || held || passage ||
        seat < 0 || state.epoch !== movementEpoch || state.phase !== snapshot.phase ||
        state.players?.[seat]?.life !== player.life || !Number.isSafeInteger(state.acks?.[seat]) ||
        state.acks[seat] > seq || !Number.isSafeInteger(state.tick) || state.tick <= predictionTick) return false;
    predictionTick = state.tick;
    if (state.bowlScheme || state.bowlTurn !== undefined) {
      const { tick, bowlScheme, bowlTurn, bowlMode } = state;
      bowlCorrection = { tick, bowlScheme, bowlTurn, bowlMode };
    }
    prediction = movementCorrection(state, snapshot);
    predictionLane = source;
    if (source === 'udp') wire.datagram('fix', state.tick);
    return true;
  }, globalThis.RTCPeerConnection, { singleProbe: ff1Artwork,
    // 🕰️ The room's clock, set by the datagram lane's own round trip when it is open (2026-12-19, @jeffrey: "use udp for the music and great timing … so things can sync across screens"): the beat, the radio and the mat are all played by it.
    onEcho: (echo, at) => {
      if (socket === ws && connection.echo(echo.at, at, echo.utc))
        matClock.hear(echo.tick, at, at - echo.at, HZ*simulationRate, true);
    } });
  socket.onclose = socket.onerror = null;
  // The door was open: hear what the room said while it waited, then hand
  // in the passage (after this function has set the socket's ears).
  if (adopt) queueMicrotask(() => {
    if (socket !== ws) return;
    for (const word of adopt.words) socket.onmessage({ data: word });
    if (socket === ws && socket.readyState === WebSocket.OPEN) socket.send(JSON.stringify({ type: 'arrive', passage }));
  });
  socket.onopen = () => {
    if (socket === ws) { bootMark('open'); logNet(socket.straight ? 'socket open, straight to california' : 'socket open', { good: true }); }
  };
  socket.onmessage = (e) => {
    if (socket !== ws || socket.left) return;
    const messageAt = performance.now();
    const data = e.parsed ?? JSON.parse(e.data); // (parsed: a snapshot off the datagram lane)
    if (data.type === 'facecam-pose') {
      if (seat < 0 && !film && !document.hidden) puppets.receive(data, members, messageAt);
      return;
    }
    if (data.type === 'aesel-board') { setMissionBoard(data.board); return; }
    if (data.type === 'ask-tape') { postAskTape(data); return; }
    if (agentFlight.hear(data)) return;
    if (data.type === 'movement-ticket') { lane.ticket(data); return; }
    if (data.type === 'movement-offer') { void lane.offer(data.sdp, data.attempt); return; }
    if (data.type === 'movement-unavailable') { lane.unavailable(data.attempt, data.reason); return; }
    if (data.movementEpoch && ['welcome', 'role', 'arrival'].includes(data.type)) {
      movementEpoch = data.movementEpoch || 0;
      race.start(data.raceHosts, movementEpoch);
      ballClock = new BallClock();
      bowlPlayback.reset();
      duelPlayback.reset();
      saberPreview = readyMove = null;
      ballPreview = ballStride = null;
      calls(null);
      predictionTick = -1;
      bowlCorrection = null;
      prediction = null;
      if (data.seat >= 0) lane.start(true, data.movementRecovery === 1 ? movementEpoch : 0);
      else lane.waitForSeat();
    }
    if (data.type === 'court-reply' && typeof data.text === 'string') {
      courtReply = {text:data.text, until:performance.now()+5000};
      scrollback.push({at:performance.now(), seat:-1, name:'Court', text:data.text});
      return;
    }
    if (data.type==='training-reply') {
      if (data.message === 'Training started' && wristTab === 'train') stowDeck();
      if (seat >= 0) streakNote = {text:data.message,until:performance.now()+2200,color:0xffd069};
      if (data.body) takeBody();
      return;
    }
    if ((data.type === 'panels' || data.type === 'piano-voice') && Number.isInteger(data.pianoVoice)) walkwayPiano.voice(pianoVoice = data.pianoVoice);
    if ((data.type === 'panels' || data.type === 'tower-station') && typeof data.towerStation === 'string')
      towerChannel = wristStations.find(s => s.id === data.towerStation) || null;
    if (data.lifecycle) {
      if (data.type === 'welcome' && data.lifecycle.startAt) {
        if (serverStart && data.lifecycle.startAt > serverStart && cueHost === new URL(socket.url).host)
          dingPending = true;
        serverStart = data.lifecycle.startAt;
      }
      if (data.type === 'welcome' && cueHost !== new URL(socket.url).host) {
        if (cueHost || new URL(socket.url).host !== location.host) worldCues = new WorldCues();
        cueHost = new URL(socket.url).host;
      }
      if (data.type === 'welcome' && Number.isFinite(data.epoch) && !netClock) clockOffset = data.epoch - Date.now();
      receiveTimeline(data.lifecycle);
      if (data.type === 'restart') roomUpdate.restart(data.keepingGame);
      if (data.type === 'lifecycle' && data.lifecycle.build && new URL(socket.url).host === location.host) {
        const target = release.target;
        release.observe(data.lifecycle.build);
        if (target !== release.target)
          void pollRelease({pageBuild:data.lifecycle.build,pageLive:data.pageLive,version:data.version});
      }
    }
    if (data.type === 'release-window' && release.pushed && release.target === data.build &&
        new URL(socket.url).host === location.host) {
      release.window(data,roomUTC(messageAt),playingThroughUpdate());
      // Supersede an older HTTP response, then verify the deadline once
      // more before navigating. The clock keeps ticking in the meantime.
      void pollRelease();
    }
    if (data.type === 'scheme-resumed' || data.type === 'scheme-ready') {
      roomUpdate.finish(data.type === 'scheme-resumed',roomUTC(messageAt));
      if (stale === room) {
        dropPicture();
        stale = null;
        skizzBackAt = messageAt;
      }
    }
    if (data.type === 'welcome') {
      if (socket.raxRoute) socket.raxRoute.enabled = data.routeProbe === 1;
      roomUpdate.welcome(data,roomUTC(messageAt));
      if (release.target && cueHost === location.host) void pollRelease();
      wristFrames.clear();
      watches.clear();
      deckSaid = null;
      debugClock = DEBUG_RATES.includes(data.simulationRate) || filmRate(data.simulationRate);
      setSimulationRate(debugClock ? data.simulationRate : 1, messageAt);
    }
    if (data.type === 'debug-rate' && debugClock && (DEBUG_RATES.includes(data.rate) || filmRate(data.rate)) && data.rate !== simulationRate) {
      setSimulationRate(data.rate, messageAt);
      if (!reducedMotion.matches && DEBUG_RATES.includes(data.rate)) timeWarpAt = messageAt; // (a film's ramp steps many times a second: no lurch for each)
    }
    if (data.type === 'seat-idle') {
      seatIdleAt = performance.now(); // (said on its own plate at the foot of the screen: view.mjs seatNotice)
      if (tvGuestBody()) watchAsGuest();
      // Only an actual server expiry can release a shared bowl seat. Keep
      // the first pad's right to rejoin with A while another pad plays.
      if (ff1Player && !secondPlayer && room===STAGE && tvWindow().raxLocalSlots?.length>1)
        localIdleBody=room;
      if (ff1Player) (tvWindow().raxSeatLetGo ??= {})[localSeat] = true; // (🪑 and its half of a split screen closes: pair-desk.mjs)
    }
    if (data.type === 'welcome' && stale) {
      // 🧊 The room is back: what was held of it goes. (Signing in again the page looks on for a moment first: from the eye the body had.)
      if (stale === room) {
        if (data.seat < 0 && seat >= 0 && player && !held) {
          freecam = { x: player.x, y: player.y, z: player.z, yaw, pitch };
          eyeCarried = true;
          if (roomUpdate.joining && player.alive) {
            // Only the renderer retains this seat. The new connection
            // has to prove ownership before it can control a body.
            pausedView = {seat, me:{...player,yaw,pitch}, members, third, camera:null,
              spectator:false, trigger:null, droneBody:-1, gauge:null, idleEffect:0};
          } else if (room === STAGE && player.alive && !player.skyEntry) entryView = {...freecam};
        }
        keepLook(); // (⌚ where the wrist's pointer got to while the room was gone)
        if (!roomUpdate.joining) {
          objects = []; members = []; selfMember = null;
          dropPicture();
        }
        if (data.seat >= 0) raiseKeptWrist(outageLook?.wrist); // ⌚ (seated at once: up already when the body is set down)
      }
      if (!roomUpdate.joining || stale !== room) stale = null;
      skizzBackAt = worldCues.startAt ? messageAt - (roomUTC(messageAt) - worldCues.startAt) : messageAt;
    }
    if (data.type === 'welcome' || data.type === 'role') {
      lastStamp = undefined;
      if (!appTold) { appTold = true; tellApp('boot:ready'); } // 🍎 in the room: the native app stops watching the load
      if (data.eye) {if (data.eye!==myEye) ownLostFans=0;myEye=data.eye;}
      const old = player;
      const launchEye = data.type === 'role' && data.seat < 0 && launchedEye?.seat === seat && launchedEye.room === room ? launchedEye.pose : null;
      launchedEye = null;
      if (data.seat < 0) seatActiveAt = null;
      else if (data.type === 'welcome' || data.seat !== seat || seatActiveAt === null) seatActiveAt = Date.now(); // (🪑 a seat newly given starts its time afresh, as room.mjs `assign` has it)
      const returning = data.type === 'role' && seat < 0 && data.seat >= 0 && bodyRequest === socket;
      view.returnToWrist(returning);
      if (returning) {
        chooseThird(false);
        takeoverAt = performance.now();
      }
      bodyRequest = null;
      launchingDrone = false;
      wheelCamera = null;
      setSeat(data.seat);
      if (data.seat >= 0) retire();
      seatControlPending = false;
      if (seat >= 0) {
        lastSeat = seat;
        crashed = null;
        gate = null;
      }
      if (seat < 0 && !held) {
        freecam = launchEye || (old && !eyeCarried
          ? { x: old.x + 2, y: old.y + 2, z: old.z - 3, yaw, pitch }
          : freecam);
        yaw = freecam.yaw;
        pitch = freecam.pitch;
        freecamPlaced = !!launchEye || eyeCarried || !!addressVisit?.placed;
        eyeCarried = false;
        followLook = null;
      }
      player = null;
      prediction = null;
      resetPrediction = false;
      sentSeq = 0;
      // Between two rooms the body is still walking: its keys stay down and
      // its commands wait for the seat.
      if (!held) {
        pending = [];
        seq = 0;
        predictedSelfBops.clear();
        debt = 0;
        prompt.open = false;
        prompt.busy = false;
        radial.close();
        releaseInput({ keepKeys:shopCrossing && seat>=0 });
        presentation.reset(null);
      }
    }
    // 🔐 The room's word on the sign-in: slow (still asking), or failed (it asked three times). Failed, the page asks again on a new socket twice, a few seconds apart, before it says so for good.
    if (data.type === 'auth') {
      if (data.state === 'failed') socket.canResume = false;
      authState = data.state === 'failed' ? 'failed' : data.state === 'slow' ? 'slow' : null;
      if (authState === 'failed' && seat < 0 && authTries < 2) { authTries++; setTimeout(() => { if (socket === ws && seat < 0 && authState === 'failed') { authState = 'again'; socket.close(4000, 'SIGNING IN AGAIN'); connect(); } }, 3500); }
    }
    if ((data.type === 'welcome' || data.type === 'role') && data.seat >= 0) { authState = null; authTries = 0; }
    if (data.type === 'pair') {
      pairDesk.hear(socket, data);
      if (data.code) warmSignIn();
      return;
    }
    if (data.type === 'gate' || (data.type === 'auth' && data.state === 'failed')) setMediaIdentity(null);
    if (data.type === 'gib-full')
      warpMessage(data.entering ? 'Shop full. Try the ring again later.' : 'Room full. Stay in the hole to wait for a place.');
    if (data.type === 'handle-needed') remindGuest(data.reason || 'items');
    if (data.type === 'gate' && seat < 0) {
      gate = data.needs === 'handle' ? 'handle' : 'account';
      joiningUntil = 0; // Not joining: looking.
    }
    if (data.type === 'welcome') {
      bootMark('welcome');
      guestPlay = !!data.guestPlay;
      if (!returningTrial && guestPlay && wantsTrial() && !url.searchParams.has('trial')) send({type:'guest-play'});
      send({ type: 'shapes-kept' });
      // Nobody signed in on this page and the room seats handles only.
      if (data.guests === false && seat < 0 && !account && !query.has('film')) {
        gate = 'account';
        joiningUntil = 0;
      }
      configureDiagnostics(data.diagnostics === true);
      logNet(seat >= 0 ? `joined as player ${seat + 1}` : account ? 'signing in' : 'joined as a spectator', { good: true });
      if (data.joinURL) joinURL = data.joinURL;
      const token = tvProfile().owner;
      send({ type: 'identity', token, ...(ff1Player && { surface: 'ff1', where: secondPlayer ? 'pad' : window.top !== window ? 'framed' : 'top' }) });
      void (async () => {
        let accessToken = await (account || accountToken());
        // A host can still be refreshing the token after a restart. Let the
        // server keep its bounded sign-in hold through the first retry.
        for (let i = 0; !accessToken && account && i < 4 && ws === socket; i++) {
          await new Promise((r) => setTimeout(r, 2500 * (i + 1)));
          if (ws === socket) accessToken = await accountToken();
        }
        if (ws !== socket) return;
        if (accessToken) socket.canResume = send({ type: 'account', accessToken, previousEye });
        else if (account) send({ type: 'account-none' }); // Nobody after all: seat the guest now.
      })();
    }
    if (data.type === 'ball' || data.type === 'balls-away') {
      receiveBalls(data);
      return;
    }
    if (data.type==='no-paint') {
      if (room===STAGE && !focusedBowl()) paintWall.receive(data);
      return;
    }
    if (data.type==='drift-state') {
      if (room===STAGE && !poolPanel.hidden && !document.hidden) drift.receive(data);
      return;
    }
    if (data.type?.startsWith('rail-')) {
      if (room===STAGE && !poolPanel.hidden && !document.hidden) arcade.receive(data);
      return;
    }
    // 👥 Someone else's hand on a kiosk: its piece hears their pointer, numbered by their seat.
    if (data.type === 'oskie-frame' || data.type === 'oskie-end' || data.type === 'oskie-demand') {
      if (room === STAGE && !gardenPanel.hidden && !document.hidden) garden.receive(data);
      return;
    }
    if (data.type === 'notepat-sound' || data.type === 'notepat-frame') {
      if (room === 'lobby') notepatScreen.receive(data);
      return;
    }
    if (data.type === 'panel') {
      if (data.id === 'yard-notepat') return;
      const panel = yardPanels.find((p) => p.id === data.id);
      if (data.name === 'reset') { if (yardKept?.[data.id]) yardKept[data.id] = { total: 0, events: [], epoch: (panel?.epoch || 0) + 1 }; return void resetKiosk(data.id); }
      panel?.hear?.(data.name, data.x, data.y, remotePointer(data.actor ?? data.seat, data.finger));
      if (panel && data.name !== 'draw') panel.done = (panel.done || 0) + 1;
      return;
    }
    // 🧩 Where the room's pieces stand: what this page's copies have not had done to them is done now, silently.
    if (data.type === 'panels') { if (room === 'lobby') { yardKept = data.kept || {}; catchUp(); send({ type: 'notepat-watch' }); } return; }
    // 👀 Who walks the rooms around this one, in this room's metres.
    if (data.type==='window-view') {
      receiveWindow(data,simulationTime(performance.now()));
      return;
    }
    if (data.type === 'beyond') {
      const now = performance.now(), simNow = simulationTime(now), next = new Map();
      if (data.tvEye) {
        const [x, y, z, yaw, pitch] = data.tvEye;
        tvEye = { x, y, z, yaw, pitch, platforms: data.tvPlatforms, at: now, from: tvEye ? droneAt(tvEye, now) : null };
      } else tvEye = null;
      // 🌐 Rounds flying in the rooms around (a shot carried on over a seam), flown on here between words.
      farShots = (data.shots || []).map(([id, x, y, z, vx, vy, vz]) => ({ id: `far-${id}`, x, y, z, vx, vy, vz, at: simNow }));
      for (const [id, name, seat, x, y, z, yaw, pitch, vx, vz, boat, bike, colors, monowheel] of data.people) {
        const was = beyond.get(id), from = was ? beyondAt(was, simNow) : null;
        next.set(id, { id, name, seat, x, y, z, yaw, pitch, vx, vz, boat, bike, colors, monowheel, alive: true, from, at: simNow });
      }
      beyond = next;
      // 🚁 And who looks on from the air, each a drone (your own is not drawn).
      const eyes = new Map();
      // 🪞 (2026-12-06, @jeffrey: "my own drone shouldnt be around me unless i enter drone mode"): your handle's drone on another screen, while it only follows your body, is not drawn or heard where you walk. Flown by hand there, it is.
      const mine = seat >= 0 && selfMember?.handle ? '@' + selfMember.handle.toLowerCase() : null;
      for (const [id, name, x, y, z, yaw, country, pitch, peerRoom,lostFans=0,following=0] of data.drones || []) {
        if (id === myEye) { ownLostFans=lostFans; continue; }
        if (following && mine && name.toLowerCase().endsWith(mine)) continue;
        const was = drones.get(id), from = was ? droneAt(was, now) : null;
        // (How fast it goes, eased: what its lean is drawn from.)
        const vx = was ? (was.vx || 0) * 0.6 + ((x - was.x) / Math.max(0.03, (now - was.at) / 1000)) * 0.4 : 0;
        const vz = was ? (was.vz || 0) * 0.6 + ((z - was.z) / Math.max(0.03, (now - was.at) / 1000)) * 0.4 : 0;
        eyes.set(id, { id, name, x, y, z, yaw, pitch, room: peerRoom, lostFans, following, vx, vz, country, from, at: now });
      }
      drones = eyes;
      return;
    }
    // 🛸 Whose device is out behind them here, and where (device.mjs): drawn off that body's arm by the view, hummed by drone-sfx. Not a drone: it is in no list a sight, a lock or a round reads.
    if (data.type === 'tv-zoom') {
      if (globalThis.liveSubjectSeat) liveZoom.update(data.list, performance.now());
      return;
    }
    if (data.type === 'screen-focus') {
      if (data.in !== room) return;
      const active = new Map(data.list);
      for (const m of members) m.screenFocus = active.get(m.seat);
      return;
    }
    if (data.type === 'devices') {
      const now = performance.now(), next = new Map();
      for (const [who, x, y, z, yaw, pitch, kite] of data.list || []) if (who !== seat && [who, x, y, z, yaw, pitch].every(Number.isFinite)) next.set(who, { seat: who, x, y, z, yaw, pitch, kite:kite === 1, at: now });
      devices = next;
      return;
    }
    if (data.type === 'park') park = { neighbours: data.neighbours, plaza: data.plaza };
    if (data.type === 'travel') {
      travel(data.room, true, data.passage, data.ride || null, data.at || null, data.ack, data.here === true, data.gib, data.window);
      if (data.jungleBite) {
        fromJungle = performance.now()+2500;
        jungleBiteNote(data.jungleBite, data.gold);
      }
    }
    if (data.type === 'teleported' && !data.ok) warpMessage('no room for you there just now');
    if (data.type==='window-blocked' && windowStep?.window.id===data.id) {
      windowStep=null;
      streakNote={text:data.full ? 'Room full' : 'Move closer to the window',
        window:data.id,until:performance.now()+1800,color:0xffd069};
    }
    if (data.type === 'tower') {
      tower = data;
      if (Array.isArray(data.listed)) {
        listFloors(data.listed);
        try { localStorage.setItem('rax-tower-listed', JSON.stringify(data.listed)); } catch {}
      }
      if (hasCar()) void readDirectory(data.revision ?? data.count);
      if (data.top) {
        towerTop = data.top;
        try { localStorage.setItem('rax-tower-top', String(towerTop)); } catch {}
      }
      toHost({ type: 'rax:sheet:place', path: placePath() });
    }
    // The elevator answers in the room's own lines.
    if (data.type === 'elevator-result')
      scrollback.push({ at: performance.now(), handle: null, name: 'elevator', colors: null, seat: -1,
        text: String(data.error || data.note || '').slice(0, CHAT_MAX) });
    if (data.type === 'arrival') {
      shopCrossing = false;
      // A walker looks where they were looking; a door or the car sets the facing.
      if (!held?.walk && Number.isFinite(data.yaw)) { yaw = data.yaw; pitch = data.pitch || 0; } followLook = null; // (a rider is given none: they look where they looked)
      passage = null;
    }
    if (data.type === 'home' && /^[a-z0-9-]{1,32}$/.test(data.room || '')) {
      home = { room: data.room, floor: data.floor };
      try {
        localStorage.setItem('rax-home', JSON.stringify(home));
      } catch {}
    }
    // 🌍 Where this handle last stood in the world: go there, unless this
    // visit has already gone somewhere of its own. Heard once a visit: the
    // room it leads to says so again, and following that too never ends.
    if (data.type === 'whereabouts' && /^[a-z0-9-]{1,32}$/.test(data.room || '') && !roamed) {
      roamed = true;
      if (data.room !== room) travel(data.room, false);
    }
    if (data.type === 'reticle') {
      const member = members.find(m => m.seat === data.seat);
      if (member) member.reticle = data.stamp;
    }
    if (data.type === 'tv-status') return broadcast.receive(data);
    if (data.type === 'tv-show') return broadcast.answer(data);
    if (data.type === 'stream-audience') {
      // The room says yes with the counts, and again whenever they change.
      if (wallAsked === ws || countsAsked === ws) signCounts = wallCounts(data.studio);
      if (wallAsked === ws) { wallTold = ws; wall.audience(data.studio); }
      broadcast.audience(data.studio);
      return;
    }
    if (data.type === 'presence') {
      members = data.members; roomSpectators=data.spectators || 0; seatStats = new Map(); statsAskedAt = -Infinity;
      puppets.prune(members,messageAt);
      if (departures.length) showDepartures(departures.filter(d => !d.handle || !members.some(m => m.handle?.toLowerCase() === d.handle.toLowerCase())));
      for (const [index,frame] of wristFrames) {
        const wearer=members.find(m=>m.seat===index);
        if (!wearer || (frame.name && wearer.name && frame.name!==wearer.name)) wristFrames.delete(index);
      }
      // A different account on a shared screen starts with an empty chat.
      if (data.self) {
        const account = data.self.signedIn ? data.self.handle : null;
        if (chatAccount !== undefined && account !== chatAccount) {
          voxLeave();
          scrollback.clear();
          showDepartures([]);
        }
        chatAccount = account;
      }
      setMediaIdentity(data.self);
      selfMember = data.self ? {...data.self} : null;
      // Only a ready connection gets self. A fresh socket (or a new room
      // on the same socket) may join with the prompt already up.
      if (selfMember && socket.acRoom !== room) {
        socket.acRoom = room;
        socket.acView = selfMember.acView ?? null;
        shareACView();
      }
      broadcast.audience(data.studio);
      broadcast.read();
      if (selfMember) delete selfMember.micGrant;
      // Only a ready member gets self. A signed-in drone can use movement
      // without a seat. Anonymous watchers and the TV camera never need it.
      if (movementEpoch && selfMember?.seat < 0 && selfMember.handle) lane.start(false);
      if (selfMember?.signedIn && takeHandleRequest() && selfMember.trial && !selfMember.handle && wantsTrial())
        paper?.show();
      if (seat >= 0 && selfMember?.handle) arrive(selfMember.handle);
      if (selfMember?.canTakeBody) joiningUntil = 0; // 🪞 its body walks on another screen: this one looks on, it is not waiting for a seat (so a drone brought to the next room flies on at once)
    }
    if (data.type === 'handle-history' && Array.isArray(data.items)) {
      handleHistory = data.items;
      historyPending = false;

    }
    if (data.type === 'hands' && typeof data.id === 'string' && handsValid(data.hands) && headValid(data.head)) farHands.set(data.id, { seat: data.seat, hands: handsUnpacked(data.hands), head: data.head || null, ride: Number.isInteger(data.ride) ? data.ride : null, at: performance.now() });
    if (data.type === 'wrist-face' && data.room===room && Number.isInteger(data.seat)) wristFrames.set(data.seat,data);
    if ((data.type === 'deck' || data.type === 'deck-down') && Number.isInteger(data.seat))
      watches.update(data.seat, data.type === 'deck', messageAt);
    if (data.type === 'flower-progress') flowerRecord = data;
    if (data.type === 'pad-colour') {
      // 🎨 What this handle's pad is drawn in. A colour chosen on this machine before colours went with the handle is handed up once, where the room has none.
      const local = controller.id ? padColour({ id: controller.id, index: controller.index }) : null;
      if (data.colour === null && ownPadColour === undefined && local !== null) send({ type: 'pad-colour', colour: local });
      ownPadColour = Number.isInteger(data.colour) ? data.colour : null;
    }
    if (data.type === 'stats' && Array.isArray(data.rows)) seatStats = new Map(data.rows.map(([at, since, bops, kills, deaths]) => [at, { since, bops, kills, deaths }]));
    if (data.type === 'scores' && Array.isArray(data.rows)) scoreRoster = data.rows; // 📋 everyone who has been in rax (scores.mjs)
    if (data.type === 'gib-t') gibShop.ticket(data);
    if (data.type === 'deaths' && Number.isFinite(data.deaths)) deathCount = data.deaths; // ☠️ this handle's deaths in rax, from the database (deaths.mjs)
    if (data.type === 'braincells' && Number.isFinite(data.remaining)) {
      braincells = data.remaining;
      if (shownBraincells === null) shownBraincells = braincells;
    }
    if (data.type === 'chalk' && Array.isArray(data.strokes)) {
      // Whole: both seats on join, or one seat after a clear or trim.
      if (Number.isInteger(data.seat)) chalkStrokes[data.seat] = data.strokes;
      else chalkStrokes = data.strokes;
      chalkVersion++;
      if (data.seat === seat || !Number.isInteger(data.seat)) chalkLocal = [];
    }
    if (data.type === 'paint-stroke') {
      (data.platform ? platformPaint : bowlPaint)?.applyStroke(data);
    }
    // The new page can be served just before the old room goes down.
    // Its top-down tiles would land in the wrong part of this texture.
    if (data.type === 'bowl-paint' && !data.surface) return;
    if ((data.type === 'bowl-paint' || data.type === 'platform-paint') && Array.isArray(data.tiles)) {
      if (data.type === 'platform-paint') {
        if (!platformPaint || data.reset) platformPaint = new BowlPaint(true);
        for (const row of data.tiles) if (Array.isArray(row)) platformPaint.apply(row);
      } else {
        if (data.reset) {
          bowlTransfer?.abort();
          bowlTransfer = new AbortController();
          showPaintClear(data.clearAt, socket);
          bowlPaint = openBowl(bowlPaint, data.snapshot);
          const eye = player || entryView;
          if (eye) bowlPaint.focus = bowlFocus(eye, direction(eye.yaw, eye.pitch));
        }
        bowlPaint ??= new LocalBowlPaint();
        if (data.wash) bowlPaint.applyWash(data.wash);
        for (const row of data.tiles) if (Array.isArray(row)) bowlPaint.apply(row, data.ack);
        if (data.reset) {
          void loadBowl(socket, bowlPaint, data, bowlTransfer.signal, !BARE_STAGE, cachedBowl);
          cachedBowl = null;
        }
      }
    }
    if (data.type === 'ribbons') ribbons.take(data, performance.now()); // 🪢
    if (data.type === 'ghosts') shades.take(data.rows, performance.now()); // 👻
    if (data.type === 'chalk-ops' && Array.isArray(data.ops)) {
      for (const [s, k, x, y, z, color, platform] of data.ops) {
        const strokes = (chalkStrokes[s] ||= []);
        (strokes[k] ||= []).push({ x, y, z, ...(Number.isInteger(color) && {color}), ...(platform && {platform}) });
        if (s === seat) chalkLocal = [];
      }
      chalkVersion++;
    }
    if (data.type === 'dev-log')
      for (const d of data.entries) {
        // A finished step updates the line it belongs to rather than adding one.
        if (d.kind === 'done') {
          const running = devLog.findLast((x) => x.kind === 'do' && !x.done);
          if (running) running.done = true;
          continue;
        }
        devLog = [...devLog, { ...d, at: performance.now() }].slice(-8);
      }
    if (data.type === 'dev-log')
      for (const d of data.entries.slice(-1)) if (d.kind !== 'done') sfx.dev(d.kind);
    if (data.type === 'pong' && connection.reply(data.at,messageAt,data.epoch))
      matClock.hear(data.tick,messageAt,messageAt-data.at,HZ*simulationRate,true);
    if ((data.type === 'welcome' || data.type === 'episode-screen') && data.episodeScreen) studioMonitor.setTape(data.episodeScreen);
    if (data.type === 'episode-status') episodeStatus(data.text);
    if (data.type === 'departure' && data.room === room && sheetOpen && [data.x, data.y, data.z].every(Number.isFinite)) {
      // The chat renderer draws this local status. It never enters the speech or message history.
      const label = data.handle ? '@' + data.handle : data.name;
      const line = { ...data, label, at: messageAt, seat: -1, text: 'left Rax' };
      showDepartures([...departures, line].slice(-8));
    }
    const shownOnly = data.studio && seat < 0;
    if (data.type === 'said' && typeof data.text === 'string' &&
        !(externalChat(data.source) && (muteLiveComments || (shownOnly && wallTold !== ws)))) {
      if (data.name === 'Aesel' && data.seat === -1 && !data.source && !data.handle) {
        const login = /^auth\.openai\.com\/codex\/device · ([A-Z0-9]{4,6}-[A-Z0-9]{4,6})$/.exec(data.text);
        if (login) { showLogin(login[1]); return; }
        if (/^(Codex connected|Sign-in ended\.|Codex worker offline)/.test(data.text)) clearLogin();
      }
      scrollback.push({ at: performance.now(), receivedAt: Date.now(), room, handle: data.handle || null, name: data.name || null,
        lineId: data.lineId, voiceId: data.voiceId, ahead: sfx.ready && data.voiceId && (hearStudio || !externalChat(data.source)) ? voiceAhead(socket.url, data.voiceId) : null,
        source: data.source, colors: data.colors || null, seat: data.seat, text: data.text.slice(0, CHAT_MAX) }, true);
      if (externalChat(data.source) && hearStudio && !data.lineId && !shownOnly) readIncoming(data);
      if (seat >= 0 && data.seat === seat) liveComments.stop(false);
      sfx.ringMove(data.seat === seat ? 5 : 8);
      // 💬 (this page's own line, taken by the room: said in the partition's chat too, with where its body stands in the lattice)
      if (data.seat === seat && seat >= 0 && partition(room)?.chat && player) {
        const mid = cubeMiddle(cubeFromKey(room));
        void partChat.say(data.text, { x: player.x + mid.x, y: player.y + mid.y, z: player.z + mid.z });
      }
    }
    if (data.type === 'voiced' && typeof data.text === 'string' && Array.isArray(data.words)) {
      const line = chatLog.findLast(l => l.room === room && l.seat === data.seat && l.text === data.text.slice(0, CHAT_MAX) &&
        l.lineId === data.lineId && l.voiceId === data.voiceId && !l.vox);
      const audio = voiceURL(data.audio, socket.url);
      const words = data.words.filter(w => Number.isFinite(w?.s) && Number.isFinite(w?.e)).slice(0, 80);
      if (line && audio && words.length) {
        line.vox = { audio, words };
        // An older room can still send an earlier clip after a later one.
        if (sfx.ready && !document.hidden && (hearStudio || !externalChat(line.source)) && !chatLog.slice(chatLog.indexOf(line) + 1).some(l => l.room === room && l.seat === line.seat && l.vox)) {
          line.saidAt = line.at;
          line.at = performance.now();
          if (!voxLine && !voxQueue.length) void voxPlay(line, line.saidAt);
          else {
            if (voxQueue.length >= 8) voxQueue.shift();
            voxQueue.push(line);
          }
        }
      }
    }
    const tvSocket = ff1Player && socket === ws && socket.url.startsWith('wss://') &&
      ['rax.ac', 'aesthetic.computer'].includes(new URL(socket.url).hostname.replace(/^p[2-4]\.rax\.ac$/, 'rax.ac')); // (🧵 a view apart is at p2, p3 or p4.rax.ac)
    if (tvSocket && data.type === 'remember-tv' && /^[a-f0-9]{64}$/.test(data.grant)) {
      keepTV(socket.tvOwner, data.grant);
      socket.canResume = tvProfile().grant === data.grant;
    }
    if (tvSocket && data.type === 'forget-tv') {
      socket.canResume = false;
      forgetTVHere(data.reload);
    }
    if (data.type === 'identity') {
      if (tvSocket) {
        socket.tvOwner = data.token;
        const profile = tvProfile();
        if (profile.owner === data.token && profile.grant) {
          keepTV(data.token,profile.grant);
          socket.canResume = send({ type: 'resume-tv', grant:profile.grant, previousEye });
        }
      }
      socket.audienceIdentified = true;
      owner = data.owner;
      reclaimTrial();
      prompt.busy = seat >= 0 && jobs.filter((j) => j.owner === owner).length >= 3;
      // 🧱 Known to the room again (a new socket): a build of ours it already spoke of joins the line, and an asking it never answered is said again under its own name.
      if (heardRoom === room) builds.room(room, jobs, objects, mineJob);
      builds.rejoined();
      // Older satellites issued local identities. New ones ask home for this token.
      if (data.homeIdentity || playURL(room, import.meta.url).host === location.host || /^(localhost|127\.)/.test(location.hostname))
        try {
          localStorage.setItem('rax-owner', data.token);
        } catch {}
    }
    // 🧵 A build's progress alone (builders.broadcastJobs): the line of jobs, no room.
    if (data.type === 'jobs' && heardRoom === room) heardJobs(data.jobs);
    if (data.type === 'objects') {
      objects = keepShapes(objects, data.objects);
      builder = data.builder;
      builderNames = Array.isArray(data.builders) ? data.builders : [];
      if (Array.isArray(data.history)) codeHistory = data.history;
      if (data.tiles && typeof data.tiles === 'object') tiles = data.tiles;
      if (data.wallRes && typeof data.wallRes === 'object') wallRes = data.wallRes;
      // Room wall specs are ignored while the walls are plain (setWalls above).
      if (Array.isArray(data.screens)) setScreens(data.screens);
      heardRoom = room;
      heardJobs(data.jobs);
    }
    if (data.type === 'build-accepted') {
      builds.hear(data);
      sfx.buildStart();
      if (player) view.effect({ type: 'think', at: { x: player.x, y: player.y + 0.35, z: player.z } });
      prompt.busy = true;
      prompt.message = 'AESEL IS BUILDING';
      prompt.open = false;
    }
    if (data.type === 'build-result') {
      builds.hear(data);
      if (data.error) sfx.buildFail(data.id);
      else if (data.cancelled) sfx.ringBack();
      else sfx.buildDone(data.id);
      prompt.busy = false;
      prompt.message = data.cancelled
        ? 'CANCELLED'
        : data.error || (data.kidlisp ? (data.parent ? `$${data.kidlisp} STANDS HERE, MADE FROM $${data.parent}` : `$${data.kidlisp} IS ON THE WALL`) : `V${data.version} READY`);
      // Several builds can run: a result is a notice, never a takeover.
      notices = [
        ...notices,
        {
          at: performance.now(),
          ok: !data.error && !data.cancelled,
          text: data.cancelled ? 'cancelled' : data.error ? data.error : data.kidlisp ? (data.parent ? `$${data.kidlisp} stands here, made from $${data.parent}` : `$${data.kidlisp} is on the wall`) : `v${data.version} ready`,
        },
      ].slice(-3);
      if (!data.error) prompt.text = '';
      canvas.setAttribute(
        'aria-label',
        data.cancelled
          ? 'Build cancelled. Enter to prompt Aesel.'
          : data.error ||
              `Object version ${data.version} ready. Enter to prompt Aesel.`,
      );
    }
    // The new process has an empty room until visits are verified. Hold
    // the last picture instead of showing an unrelated spawn for a frame.
    if (data.type === 'snapshot' && roomUpdate.joining && stale === room) return;
    if (data.type === 'snapshot') {
      // Count arrivals before the monotonic tick check discards late copies.
      race.heard(e.route ?? (e.parsed ? 'udp' : 'ws'), data.tick, e.at ?? messageAt);
      if (!document.hidden && !e.route) wire.snapshot(data.tick, messageAt, HZ * simulationRate, data.players.some((p, i) => p && i !== seat), !!e.parsed);
      stalls.heard((1 / simulationRate - 1) * 1000 / HZ);
    }
    if (data.type === 'snapshot' && !document.hidden && sheetOpen) diagnostics.snapshot();
    if (data.type !== 'snapshot' || (snapshot && data.tick <= snapshot.tick)) {
      diagnostics.max('messageMaxMs', performance.now() - messageAt);
      stalls.handled(data.type, performance.now() - messageAt);
      return;
    }
    const own = data.players[seat];
    if (addressVisit && seat < 0 && !addressVisit.placed && sheetOpen) {
      const sky = plazaFrom(), point = addressVisit.point;
      freecam = { x: point.x + (sky?.dx || 0), y: point.y + (sky?.dy || 0), z: point.z + (sky?.dz || 0), yaw, pitch, vx: 0, vy: 0, vz: 0 };
      freecamPlaced = addressVisit.placed = true;
      inputAt = flownAt = performance.now();
    }
    // 📍 A page loaded again (a restart of the server, a reload) puts a drone back where it was, looking where it looked.
    if (seat < 0 && !freecamPlaced && !held && !bowlEye()) {
      try {
        const was = JSON.parse(sessionStorage.getItem('rax-eye') || 'null');
        if (was && was.room === room && Date.now() - was.at < 30 * 60000 && [was.x, was.y, was.z, was.yaw, was.pitch].every(Number.isFinite)) {
          freecam = { x: was.x, y: was.y, z: was.z };
          yaw = was.yaw; pitch = was.pitch;
          freecamPlaced = true;
        }
      } catch {}
    }
    if (seat < 0 && !freecamPlaced && !held && !bowlEye()) {
      const target = data.players.find(Boolean);
      if (target) {
        freecam = {
          x: clamp(target.x + 4, -half() + 1, half() - 1),
          y: target.y + 3,
          z: clamp(target.z - 5, -half() + 1, half() - 1),
        };
        yaw =
          (Math.atan2(target.x - freecam.x, target.z - freecam.z) * 180) /
          Math.PI;
        pitch =
          (Math.atan2(
            target.y - freecam.y,
            Math.hypot(target.x - freecam.x, target.z - freecam.z),
          ) *
            180) /
          Math.PI;
        freecamPlaced = true;
      }
    }
    if (seat >= 0 && !own) return;
    if ((snapshot?.phase === 'finished' && data.phase === 'countdown') ||
        (snapshot?.wave > 0 && data.wave === 0)) dingPending = true;
    // Socket callbacks only retain the newest authority. Replaying prediction
    // for every queued snapshot can starve input, rendering and even pongs.
    // (With a passage in hand the seat's first place is not ours: wait to be set down.)
    if (own && !(passage && held) && data.tick >= predictionTick) {
      if (movementEpoch) predictionTick = data.tick;
      if (prediction && diagnostics.enabled) diagnostics.values.snapshotsCoalesced++;
      resetPrediction ||= !!snapshot && predictsMovement(data.phase) !== predictsMovement(snapshot.phase);
      prediction = data;
      predictionLane = e.route ?? (e.parsed ? 'udp' : 'ws');
    }
    if (!netClock && Number.isFinite(data.epoch)) { // (until aesthetic.computer's own clock has answered: syncClock)
      const offset = data.epoch - Date.now();
      clockOffset = clockOffset === null ? offset : Math.max(offset, clockOffset - 2);
    }
    if (data.training?.seat===seat && data.training.kills>(snapshot?.training?.kills ?? 0) && snapshot &&
        sheetOpen && !document.hidden && seat>=0 && own?.alive) {
      trainingCueAt=performance.now();
      sfx.ringPick(data.training.phase==='victory' ? 7 : 3);
    }
    if (data.headsRound) {
      if (sheetOpen && !document.hidden && seat>=0 && !replay && (own?.alive || data.headsRound.result)) {
        const cue = headsCues(snapshot,data,data.items?.some(it=>it.holder===seat && it.kind==='shoot'));
        if (cue) sfx.headsAnnounce(cue);
      }
    } else if (data.waveCount > 0 && data.waveCount !== snapshot?.waveCount) {
      if (sheetOpen && !document.hidden && seat >= 0 && own?.alive) sfx.waveDing(data.waveCount);
    }
    if (snapshot?.duel?.kind==='rocket' && data.duel?.kind!=='rocket') sfx.stopRocketCalls();
    if (data.duel?.kind==='rocket' || snapshot?.duel?.kind==='rocket' || data.rockets?.length || snapshot?.rockets?.length) {
      const audible=sheetOpen && !document.hidden && !replay && !deathShow && !secondPlayer;
      sfx.rocketFlight(audible ? data.rockets || [] : []);
      const cue=audible && data.duel?.kind==='rocket' && rocketDoorCue(snapshot,data);
      if (cue) sfx.soccer(cue,ROCKET_BUTTON);
    }
    if (sheetOpen && !document.hidden && !replay && !deathShow && data.duel?.startedAt!=null &&
        (data.duel.holders.includes(seat) || (seat<0 && data.duel.kind==='rocket')) && snapshot) {
      const count=duelCount(data.duel,data.tick);
      const before=duelCount(snapshot.duel,snapshot.tick);
      if (count!==before) {
        sfx.voice(count ? 523 : 1046,count ? .15 : .43,{type:'sine',volume:.09});
        if (data.duel.kind==='rocket' && !secondPlayer && !voxLine && !updateVoice) {
          if (count===3) sfx.rocketAnnounce({call:'ready'});
          else if (count===0 && before===1) sfx.rocketAnnounce({call:'go'});
        }
      }
    }
    if (snapshot?.decalEpoch !== data.decalEpoch) {
      stains = [];
      waveScore = null;
      view.clearGore(room === GIB_ROOM);
    }
    if (enteringPrint) {
      if (room === GIB_ROOM && seat >= 0 && data.players?.[seat]?.life === enteringPrint.life)
        view.gib.enter(enteringPrint,seat,room);
      enteringPrint = null;
    }
    // Recover a death transition when its short-lived event did not arrive in time.
    if (snapshot) for (const [i, p] of data.players.entries()) {
      if (!p?.cloudFall || snapshot.players[i]?.cloudFall || data.events.some(e =>
        e.type === 'frag' && e.seat === i && data.tick - e.tick <= 15 && e.id > eventId)) continue;
      view.effect({type:'frag', seat:i, cloudFall:true, at:p});
    }
    // The spin places teammates around the Flying Heads opening.
    // Only turn with that move, never on a reconnect or between shots.
    if (snapshot && player && own?.alive && seat>=0 && !dock && !replay && !deathShow &&
        data.headsRound && !data.headsRound.result && data.headsRound.start!==snapshot.headsRound?.start &&
        data.tick-data.headsRound.start<HZ*.5) {
      const gun = HATCH_HOMES[0];
      if (Math.hypot(own.x-gun.x,own.z-gun.z)<5) faceGameTarget(own,gun);
    }
    if (data.flower && snapshot && !replay && !deathShow) {
      if (data.flower.startedAt !== snapshot.flower?.startedAt && data.tick/HZ-data.flower.startedAt < .5)
        sfx.obby('press', FLOWER_BUTTON);
      // Everyone gets a loan at launch. Only turn the player who pressed.
      if (player && seat >= 0 && performance.now()<flowerPressUntil && !isFlowerGun(heldItem()?.id) &&
          data.items?.some(it => it.holder === seat && isFlowerGun(it.id))) {
        flowerPressUntil = 0;
        const parts = flowerTargets(data.flower, Math.max(data.tick/HZ,data.flower.startedAt+1));
        const target = parts.find(p => p.exposed && p.id === 'flower:top') || parts.find(p => p.exposed);
        faceGameTarget(player,target);
      }
    }
    if (!data.obby || replay || deathShow) {
      if (padPlayback.run) padPlayback.clear();
    } else {
      receivePads(data.obby,data.tick,data.acks[seat],own?.life,messageAt);
      if (data.obby.song==='fire' && player && performance.now()<campfirePressUntil) {
        campfirePressUntil=0;
        faceGameTarget(player,stoneAt(stonesFor(data.obby)[0],data.obby,data.tick));
      }
    }
    if (data.duel || duelPlayback.duel)
      duelPlayback.receive(replay || deathShow ? null : data.duel,
        {tick:data.tick,seat,ack:data.acks[seat],life:own?.life,now:simulationTime(messageAt)});
    if (bowlFocused(data.bowlMode) && !bowlFocused(snapshot?.bowlMode)) leaveBowlActivities();
    const field=battlefield(room);
    if (field && sheetOpen && !document.hidden && !secondPlayer && sfx.ready && seat>=0) {
      const cue=(fieldCalls??=new FieldCalls()).read(field.name,data,seat);
      if (cue) sfx.fieldAnnounce(cue);
    }
    if (data.survival && !replay && !deathShow && sfx.ready && !document.hidden) {
      if (data.survival.phase==='break' && data.survival.space>snapshot?.survival?.space) sfx.waveDing(0);
      const ears=zombieEars??=new ZombieEars();
      for (const heard of ears.read(data.survival,player && {x:player.x,y:player.y,z:player.z},performance.now()/1000,snapshot?.tick ?? 0))
        zombieSound(sfx,heard);
    } else zombieEars=null;
    snapshot = data;
    if (!replay && !deathShow) hearSnowHand();
    speaker.setMat(room === STAGE && data.trampoline != null && (practiceHere() || data.stageScheme === 'tower-trampoline')
      ? trampolineGeometry(data.stageScheme, BARE_STAGE) : null, data.trampBowl ? TRAMP_BED : null);
    if (lockOn && wornTarget(lockOn.id)) selectTarget(null);
    if (isBowl(room) && !practiceHere()) {
      towerDialPanel.hidden = true;
      if (dock?.id === 'panel:tower-dial') { comeOut(); dock = null; }
      if (lockOn?.id === 'panel:tower-dial' || lockOn?.id.startsWith('balloon:')) selectTarget(null);
    }
    latestAt = performance.now();
    matClock.hear(data.tick,messageAt,connection.rtt,HZ*simulationRate);
    const simAt = simulationTime(latestAt);
    rounds.heard(data.bullets, seat, simAt);
    connection.snapshot(data.tick, latestAt, HZ * simulationRate, socket.raxRoute?.enabled && !film ? data.epoch : undefined);
    recovery.picture(latestAt, canReroute(data, seat, selfMember, socket.canResume) ? connection.snapshotLag : 0);
    history.push(data);
    history = history.slice(-64);
    // 🎞️ The last six seconds are kept, to be shown again (the replay, below); and 🩸 the floor's stains as the room has them.
    if (seat >= 0 || pendingDeaths.size) {
      const eye = view.aimOrigin(), ray = view.aimForward();
      const pov = seat >= 0 && eye && ray ? { eye: { ...eye }, ray, up: view.cameraUp().slice(), look: view.replayLook(), first: !third && !fixedCamera() && !!player?.alive } : null;
      const previousFrame = replayLog.at(-1);
      if (previousFrame && data.tick <= previousFrame.tick) replayLog = [];
      const tapeFrame = { ...data, pov, members, objects, visual: replayLog.at(-1)?.visual, balls: balls.filter(b => visibleBall(b, simAt)).map(b => ({ ...b, ...ballAt(b, (simAt - b.at) / 1000) })) };
      replayLog.push(tapeFrame);
      while (replayLog.length > 1 && replayLog[1].tick < data.tick - (REPLAY_BACK + .5) * HZ) replayLog.shift();
      // 🎞️ (The replay keeps its own: what the room said up to the death and a moment past it, and nothing after. The log goes on forgetting its oldest, and a replay read from it lost its beginning a little more each time round, then stopped being shown at all: 2026-11-28.)
      for (const tape of pendingDeaths) {
        if (!tape.full) tape.log.push(tapeFrame);
        if (data.tick >= tape.tick + REPLAY_ON * HZ + 2) tape.full = true;
      }
    } else if (replayLog.length) replayLog = [];
    if (Array.isArray(data.stains)) stains = data.stains;
    creatures.receive(data.jungle?.cats || trainerRows(data), data.tick, simAt);
    playback.receive(data.tick, simAt);
    bodies.receive(data.moves, data.players, simAt);
    bodyTracks.snapshot(data, seat);
    if (notice === 'CONNECTING' || notice === 'SWITCHING ROUTE') notice = '';
    const dealt = []; // (🔔 this message's fresh events, for one hit ding after them: hitDing)
    for (const event of data.events) {
      if (event.id <= eventId) continue;
      eventId = event.id;
      if ((event.type === 'throw' || event.type === 'drop') && event.seat === seat && seat >= 0 &&
          data.items?.some(it => it.id === event.item && it.kind === 'shoot')) {
        waitForCapsOff ||= keyboardLockEnabled;
        keyboardLockEnabled = padLockMode = clickLockMode = false;
        rbReturn=null;
        capsHeldUntil = 0;
        try {
          localStorage.setItem('rax:caps-lock', 'off');
          localStorage.setItem('rax:pad-lock', 'off');
        } catch {}
        if (lockOn) selectTarget(null);
      }
      if (data.tick - event.tick > EVENT_TICKS) continue;
      dealt.push(event);
      const currentDecals = event.id > (data.decalStartId || 0);
      if (event.type === 'frag' && (event.cloudFall || data.players[event.seat]?.cloudFall)) {
        // A wipe may already have replaced the deck and cleared the decal epoch.
        const at = event.at || data.players[event.seat];
        if (at) {
          view.effect({...event, cloudFall:true, at});
          sfx.cloudFall(at);
        }
        if (event.seat === seat && seat>=0) openDeathWrist(event,data);
        continue;
      }
      if (event.type === 'downed') {drones.delete(event.eye);if (event.eye===myEye) ownLostFans=0;}
      // 🛸 A body's device shot down (2026-12-06, @jeffrey: "if you shoot another players drone / destroy it can it knock you back to 1st person"): it is gone from the air at once, and if it was this body's the picture is back in its own eye, with a jolt, until it has rebuilt.
      if (event.type === 'downed' && Number.isInteger(event.device)) {
        devices.delete(event.device);
        devicesDown.set(event.device, performance.now() + DEVICE_REBUILD_MS);
        if (event.device === seat && seat >= 0 && hasWrist()) {
          third = thirdBeforeLock = false; // (on a board too: "yeah on the board")
          face.hurtAt = performance.now(); kick.death?.();
          streakNote = { text: 'device down', until: performance.now() + 1500, color: 0xff6b6b };
        }
      }
      const blade=saberEvent(event) && duelPlayback.audible(event);
      if (currentDecals) {
        if (event.type!=='saberClash' || blade) view.effect(event);
        // Some impacts (including a drone collision) only announce the frag.
        const body = event.type === 'frag' && data.players[event.seat];
        if (body && !body.alive && !data.events.some(e => e.type === 'gib' && e.seat === event.seat && e.tick === event.tick)) {
          view.effect({ type: 'gib', kind: 'impact', tick: event.tick, seat: event.seat,
            at: { x: body.x, y: body.y - .8, z: body.z }, dir: { x: body.vx, y: body.vy, z: body.vz } });
        }
      }
      if (currentDecals && event.type === 'wave') waveScore = event;
      if (event.type === 'safety' && event.seat === seat) safetyClick(performance.now());
      if (event.type === 'launch') {
        const at=event.seat!==seat ? event.at : null;
        if (event.launcher) sfx.rocketLaunch(at);
        else sfx.launch(at,!!event.rox);
      }
      // 🚀 (A rox going off is a shot to the hand and the eye as any gun's is: the trigger's kick, the card's cooling, the flash at its mouth.)
      if (event.type === 'launch' && event.rox) {
        if (event.seat === seat && seat >= 0) { kick.shot(false); ownShotAt = performance.now(); }
        shotFlashes = [...shotFlashes.filter((f) => performance.now() - f.at < 400), { at: performance.now(), own: event.seat === seat, seat: event.seat, x: event.at?.x, y: event.at?.y, z: event.at?.z, scatter: false, auto: false }].slice(-12);
      }
      if (event.type === 'nade') sfx.nade(event.effect, event.at);
      if (event.type === 'punch') sfx.noise(.09, {from:1450, to:370, volume:.045, place:event.at});
      if (event.type === 'kick') sfx.noise(.15, {from:780, to:180, volume:.055, place:event.at});
      if (event.type === 'kickHit') sfx.voice(84, .14, {type:'triangle', slide:.32, volume:.21, place:event.at});
      if (event.type==='saberDraw') sfx.voice(event.blade ? 660 : 494,.38,{place:RACK,type:'triangle',slide:2.04,volume:.08});
      if (blade) saberSound(event);
      if (event.type==='duelWon' && event.seat===seat)
        [659,784,988,1318].forEach((hz,i)=>sfx.voice(hz,.38,{at:i*.08,volume:.063}));
      if (event.type === 'punchHit') sfx.voice(112, .09, {type:'triangle', slide:.35, volume:.16, place:event.at});
      if (event.type === 'balloonpop') sfx.balloonPop(event.at);
      // 💥 (A drone's own burst is heard as one, below: its blast is not heard twice.)
      if (event.type==='blast' && event.rocket) sfx.rocketBlast(event.at);
      else if (event.type === 'blast' && !data.events.some((o) => o.type === 'downed' && o.at && event.at && Math.hypot(o.at.x - event.at.x, o.at.y - event.at.y, o.at.z - event.at.z) < 0.5)) sfx.blast();
      if (event.type === 'downed' && event.at) {
        const ear = seat < 0 ? freecam : player, far = ear ? Math.hypot(ear.x - event.at.x, ear.y - event.at.y, ear.z - event.at.z) : 20;
        sfx.droneBurst(event.at, Math.max(0, 1 - far / 40), !!event.solid);
      }
      if (event.type === 'frag') sfx.frag(event.attacker === seat);
      // 🫨 Felt as well as heard (rumble.mjs): your own death, and one you made.
      if (event.type === 'frag' && seat >= 0) { if (event.seat === seat) kick.death(); else if (event.attacker === seat) kick.frag(); }
      if (event.type === 'streak' && event.seat === seat && seat >= 0) {
        const text = STREAKS[Math.min(STREAKS.length - 1, event.n - 2)] + '!';
        streakNote = { text, until: performance.now() + 1800, color: 0xffe066 };
        voice.say(text, { key: 'streak', priority: 2 });
      }
      if (event.type === 'frag' && event.seat === seat && seat >= 0 && !data.jungle?.runners[seat]?.bitten) {
        openDeathWrist(event,data);
      }
      if (currentDecals && !Array.isArray(data.stains) && event.type === 'stain' && Array.isArray(event.stain)) stains = [...stains, event.stain].slice(-300);
      // 🔊 (Your own shot, heard already as the trigger broke: the room's word of it is not played again.)
      let heardHere = false;
      if (event.type === 'shot' && event.seat === seat && seat >= 0) {
        const now = performance.now();
        while (heardShots.length && now - heardShots[0] > 900) heardShots.shift();
        heardHere = !event.beam && heardShots.length > 0;
        if (heardHere) heardShots.shift();
      }
      if (event.type === 'shot' && event.seat === seat && seat >= 0 && !heardHere) kick.shot(Number.isFinite(event.arp)); // 🫨 your own shot, in the right trigger
      if (event.type === 'shot' && event.seat === seat) ownShotAt = performance.now(); // 🔥 (when this body's gun last went off, by the room: its cooling starts there)
      if (event.type === 'shot' && !(heardHere && event.beretta)) shotFlashes = [...shotFlashes.filter((f) => performance.now() - f.at < 400), { at: performance.now(), own: event.seat === seat, seat: event.seat, beretta: !!event.beretta, x: event.at?.x, y: event.at?.y, z: event.at?.z, beam: event.beam, scatter: !!event.scatter, auto: Number.isFinite(event.arp) }].slice(-12); // 💥 (seen as well as heard: view.mjs)
      if (event.type === 'shot' && !heardHere) {
        const at = event.seat !== seat ? event.at : null, dynamics = event.seat === seat ? shotDynamics() : null;
        if (event.rack && !event.beam) sfx.rackShot(event.arp, !!event.scatter, at, dynamics);
        else if (event.revolver) sfx.revolverShot(at,dynamics);
        else if (event.beretta) sfx.berettaShot(at,dynamics);
        else sfx.shot(event.arp, !!event.scatter, at, dynamics, !!event.beam);
      }
      if (event.type === 'reload' && event.beretta) sfx.berettaReload(event.seat === seat ? null : event.at);
      if (event.type === 'slughit') sfx.slugHit(event.at);
      if (event.type === 'slugbump') { sfx.slugBump(event.seat === seat ? null : event.at); }
      if (event.type === 'catgib') {
        sfx.cat('wail', event.at); sfx.gibBurst(event.at, 1);
        if (event.attacker === seat && seat >= 0) streakNote = { text: 'Raxbear! She will be back', until: performance.now() + 2600, color: 0xffb0d0 };
      }
      if (event.type==='reload' && room===BLACKOUT.key)
        sfx.revolverReload(event.seat===seat ? null : event.at);
      if (event.type === 'bitewarn' && event.seat === seat) {
        sfx.voice(420, 0.11, { place: event.at, type: 'triangle', slide: 1.8, volume: 0.085 });
      }
      if (event.type === 'poke') { if (event.noodle) sfx.noodleSwing(event.at); else sfx.poke(); }
      if (event.type === 'noodleBop') { // 🍝 (noodle.mjs)
        sfx.noodleBop(event.at, event.attacker === seat);
        if (event.attacker === seat) face.grinAt = performance.now();
        if (event.seat === seat) { face.hurtAt = performance.now(); face.hurtSide = 0; }
      }
      if (event.type === 'throw' || event.type === 'snowtoss') sfx.toss();
      if (event.type === 'snowpack') {
        // Five squeezes, each tighter and higher than the last.
        for (let k = 0; k < 5; k++) {
          sfx.noise(.1, {at:k*.16, from:1500+520*k, to:420+160*k, volume:event.seat === seat ? .06 : .03, place:event.seat === seat ? undefined : event.at});
          if (event.seat === seat) sfx.voice(196*2**(k*3/12), .07, {type:'triangle', at:k*.16+.02, volume:.022});
        }
      }
      if (event.type === 'snowsplat') {
        snowSplats = [...snowSplats.slice(-15), {id:event.id, tick:event.tick, ball:event.ball, at:event.at, seat:event.seat, cat:event.cat, power:event.seat === undefined ? .6 : 1}];
        // (A soft slap and the powder after it.)
        sfx.noise(.07, {from:event.seat === undefined ? 900 : 1500, to:240, volume:event.seat === undefined ? .05 : .085, place:event.at});
        sfx.noise(.22, {at:.03, from:3800, to:1600, volume:.022, place:event.at});
        if (event.seat === seat) face.hurtAt = performance.now();
        snowNote(event);
      }
      if (event.type === 'snowwin') { snowNote(event); sfx.obby('prize'); if (event.seat === seat) face.grinAt = performance.now(); }
      if (event.type === 'hit') soundHit(event, data.events);
      const splash=event.type==='blast' && event.rocket?.hits.some(h=>h.seat===seat && !h.ko);
      if (((event.type==='hit' && event.seat===seat) || splash) && player) {
        face.hurtAt = performance.now();
        const from = splash ? event.at : data.players[event.attacker];
        if (from && (splash || event.attacker !== seat)) {
          // Which side the hit came from, relative to where you face.
          const to = (Math.atan2(from.x - player.x, from.z - player.z) * 180) / Math.PI;
          const rel = ((to - yaw + 540) % 360) - 180;
          face.hurtSide = Math.abs(rel) < 30 ? 0 : rel > 0 ? -1 : 1;
        } else face.hurtSide = 0;
        kick.hit(face.hurtSide); // 🫨 in the handles, heavier on the side it came from
      }
      if ((event.type === 'pickup' && event.seat === seat) || (event.type === 'frag' && event.attacker === seat && event.seat !== seat))
        face.grinAt = performance.now();
      if (event.type === 'pickup') sfx.pickup(event.seat === seat);
      if (event.type === 'wings-pop') sfx.obby('prize',event.at);
      if (event.type === 'drop') sfx.ringBack();
      if (event.type === 'bounce') sfx.bounce();
      if (event.type === 'removed') sfx.ringBack();
      if (event.type === 'ricochet') sfx.ricochet(1, event.at);
      if (event.type === 'cancel') sfx.ricochet(1.5);
      if (event.type === 'headshot') sfx.headshot();
      if (event.type === 'headshot' && event.attacker === seat && seat >= 0) kick.headshot(); // 🫨 one you made
      // Other bodies already sound through goreEvents when they come apart.
      if (event.type === 'gib' && event.fell && !event.ice) sfx.streetHit(event.seat === seat ? null : event.at, event.impactSpeed);
      // The glass rings and a falling note follows the body through.
      if (event.type === 'glass') {
        sfx.ricochet(1.6, event.at);
        if (event.by != null) {
          const key = 'glass-' + event.id, at = event.by === seat ? null : event.at;
          sfx.fallScream(.2, key, at, 22);
          setTimeout(() => sfx.stopScream(key), 1500);
        }
      }
      if (event.type === 'trickcall' && !focusedBowl()) {
        const body = event.seat, now = performance.now();
        if (!speaker.hear(event, now, data.players[body]) &&
            !(event.kind === 'count' && speaker.enabled && player?.trampolineBeat?.rebounds))
          tricks.hear(event, now, () => (body === seat ? player : snapshot?.players?.[body]) || null);
        // 🏅 A run of yours that ended: how many, where it placed and who leads, for a few seconds (view.mjs).
        if (event.kind === 'end' && body === seat) trickEnd = { game: event.game, count: event.count, cleanOnly: event.cleanOnly, rank: event.rank ?? null,
          best: !!event.best, record: !!event.record, top: Array.isArray(event.top) ? event.top.slice(0, 3) : [], roblox: Array.isArray(event.roblox) ? event.roblox.slice(0, 3) : [], at: performance.now() };
      }
      if (event.type === 'headpop') sfx.duckEnvironment();
      if (event.type === 'headbump' && event.at) sfx.headBump(event.at);
      if (event.type === 'soldierHit') sfx.creatureDink({...event, target:'soldier:'+event.soldier,material:'iron'});
      if (event.type === 'soldierStrike' && event.at) sfx.headBump(event.at);
      if (event.type === 'soldierStrike' && event.seat === seat) face.hurtAt = performance.now();
      if (event.type === 'flowercharge' && event.seat === seat) sfx.flowerInhale(event.windup);
      if (event.type === 'flowerspit') sfx.flowerSpit(event.at);
      if (event.type === 'flowerpop') sfx.flowerPop(event.at);
      if (event.type === 'bosshit' && event.hp > 0) sfx.creatureDink(event);
      if (event.type === 'bossstage' || event.type === 'boss') sfx.blast();
      if (event.type === 'bossdown') sfx.blast();
      if (event.type === 'mission' && event.name === 'drawings') { notice = 'FUNGUSHEAD IS DOWN — THE PAPER DOOR BEHIND YOU LEADS HOME'; missionNoticeUntil = performance.now() + 9000; }
      if (data.jungle && event.type.startsWith('jungle-')) {
        if (sfx.ready) jungleSound(sfx, event, seat);
        if (event.seat === seat && event.type === 'jungle-hit') kick.frag();
        if (event.seat === seat && event.type === 'jungle-chest') face.grinAt = performance.now();
      }
      if (event.type === 'downed' && event.eye === myEye) watchDroneDeath(event.at, performance.now(), !!event.crash);
      if (event.type === 'bop') {
        if (selfMember?.trial && !trialBopped && (event.attacker === seat || event.seat === seat)) {
          trialBopped = true;
          remindGuest('bops');
        }
        if (event.self) {
          if (event.attacker !== seat) sfx.selfBop(event.surface, event.at);
          else if (!predictedSelfBops.delete(event.seq)) sfx.selfBop(event.surface);
        } else sfx.bop(event.attacker === seat, event.combo);
        if (event.attacker === seat) face.grinAt = performance.now();
        if (event.drone !== undefined && event.attacker === seat) sfx.ricochet(0.6);
        if (event.seat === seat) { face.hurtAt = performance.now(); face.hurtSide = 0; }
      }
    }
    hitDing(dealt, seat);
    if (dealt.length && sheetOpen && !document.hidden && !replay && !secondPlayer && !voxLine && !updateVoice) {
      const report=rocketReport(dealt,data.duel,seat);
      if (report) sfx.rocketAnnounce(report);
    }
    tricks.frame(performance.now());
    speaker.frame(performance.now());
    diagnostics.max('messageMaxMs', performance.now() - messageAt);
    stalls.handled(data.type, performance.now() - messageAt);
  };
  // A dead route may never finish the WebSocket close handshake. Run the
  // normal room cleanup once, without waiting for a close event.
  recovery.watch((reroute = false) => {
    if (!reroute && !worldCues.stopAt && !roomUpdate.expected && !socket.left && !parked)
      socket.raxRoute?.timeout();
    socket.onmessage = socket.onopen = socket.onerror = socket.onclose = null;
    if (!reroute) {
      try { socket.close(); } catch {}
    }
    disconnected(null, reroute);
  });
  socket.onclose = disconnected;
  function disconnected(e, reroute = false) {
    retire();
    socket.raxRoute?.reset();
    speaker.setMat(null);
    if (matSpeaker === speaker) matSpeaker = null;
    calls(null);
    lane.close();
    race.close();
    if (socket !== ws) return;
    broadcast.clear();
    bowlTransfer?.abort();
    setMissionBoard(null);
    garden.disconnected();
    arcade.pause();
    drift.pause();
    voxLeave();
    agentFlight.reset(); // (the room ends an agent's lane with the socket)
    setMediaIdentity(null);
    if (e?.code === 4003 || e?.code === 4005) { recovery.stop(); sfx.quiet(); document.title = 'rax · closed'; ws = null; sentAway = true; return; } // (🚪 sent away by the keeper: no coming back on its own)
    sfx.quiet();
    notepatScreen.leave();
    if (parked || socket.left) {
      recovery.stop();
      // Our own leave: drop the seat quietly; the room stays as it was seen.
      setSeat(-1);
      player = null;
      snapshot = null;
      rounds.clear();
      view.clearGore?.();
      prediction = null;
      resetPrediction = false;
      members = [];
      selfMember = null;
      prompt.busy = false;
      void peekRoom();
      return;
    }
    if (e) logNet(`socket closed ${e.code}${e.reason ? ' ' + e.reason : ''}${e.wasClean ? '' : ' (not clean)'}`, { bad: true });
    endedWas = worldCues.stopAt ? 'restart' : reroute ? 'rerouted' : !e ? 'timed-out' : e.wasClean ? 'closed' : 'dropped';
    // Rejoin as soon as the room answers. The release poll handles changed pages independently.
    if (!reroute) recovery.lost(!e || !!worldCues.stopAt);
    if (!reroute && locked() && !(snapshot && wristOut)) document.exitPointerLock(); // (⌚ reading the wrist, the mouse stays its pointer through the outage: let go, the lock's end would read as Escape and put it away)
    notice = e?.reason || 'DISCONNECTED — CLICK TO REJOIN';
    heardRoom = null;
    prompt.busy = false;
    owner = null;
    builder = false;
    jobs = [];
    prediction = null;
    resetPrediction = false;
    pending = [];
    // 🧊 The room as last seen stays up, and the body in it, for the breakdown to play over (`stale`).
    keepLook();
    if (snapshot) {
      stale = room;
      skizzCutAt = performance.now() - (worldCues.stopAt ? roomUTC() - worldCues.stopAt : 0);
      if (reroute) {
        // Both echoes already came back. Don't wait for HTTP through the
        // old route. Keep the camera and let the new socket prove identity.
        recovery.stop();
        connect(null, socket);
        notice = 'SWITCHING ROUTE';
      }
      return;
    }
    objects = [];
    members = [];
    selfMember = null;
    dropPicture();
  }
  socket.onerror = () => {
    if (socket !== ws) return;
    logNet('socket error', { bad: true });
    notice = 'SERVER UNAVAILABLE — CLICK TO RETRY';
  };
}

let headsetTap = null, headsetTappedAt = -Infinity, micTap = null;
let broadcastTap = null;
canvas.addEventListener('click', (e) => {
  if (sightClick) {
    sightClick = false;
    return;
  }
  if (performance.now() - headsetTappedAt < 450) return;
  if (performance.now() < softHeldUntil) return; // (the click of a tap that began on the Talk cap's input)
  if (!locked() && view.pairHit(e.offsetX, e.offsetY)) {
    if (secondPlayer) {
      const pair = pairDesk.want(ws, true);
      if (pair) window.open(pair.url, '_blank', 'noopener');
    } else askAccount('account', 'login');
    return;
  }
  if (freeCursor && touch.buttonAt(shownButtons(), e.offsetX, e.offsetY)?.mouseLook) {
    canvas.focus();
    return void capture(true);
  }
  const voxHit = !locked() && view.chatVoxAt(e.offsetX, e.offsetY); // 🗣️ (the speaker chip after a voiced chat line: say it again, or stop it)
  if (voxHit) return void voxPlay(voxHit);
  const mode = !locked() && view.headsetHit(e.offsetX, e.offsetY);
  if (mode) return void headset.enter(mode);
  if (!locked() && view.cornerHit(e.offsetX, e.offsetY)) return leaveScreen() || leave();
  if (!touchy(e) && !locked() && selfMember?.canTakeBody && view.handleHit(e.offsetX, e.offsetY)) return takeBody();
  // The invite and object code each open their own destination.
  const link = !locked() && view.linkAt(e.offsetX, e.offsetY);
  if (link) return void window.open(link, '_blank', 'noopener');
  if (guestInBowl()) {
    if (!touchy(e) && (guestClick || e.detail === 0)) nextGuestShot();
    guestClick = null;
    return;
  }
  if (!locked() && (canSpray() || gamePanel(keyPanel()))) return;
  if (!locked() && !touchy(e) && e.button === 0 && pressWallStone(e.offsetX,e.offsetY)) return;
  // Taking the weapon can leave the mouse unlocked until the next click.
  // That click still belongs to the duel.
  if (!locked() && !touchy(e) && e.button === 0 && !typing() && !dock && snapshot?.duel?.holders.includes(seat)) useQueued = true;
  if (!locked() && !touchy(e) && e.button === 0 && !typing() && !dock && !wristControls() && !radial.open && snowReady()) { useQueued = true; if (freeCursor) return; }
  if (!locked() && !freeCursor && !touchy(e) && isBowl(room) && !holding() && !wristControls() &&
      !typing() && !dock && !radial.open && player?.alive && !player.bike) {
    tapOrder(e.offsetX, e.offsetY, performance.now(), true);
  }
  if (!freeCursor) void capture();
});
function lockMouseAt(x, y) {
  if (!freeCursor || locked()) return;
  const ray = !dock && view.aimRay(x, y);
  if (ray) {
    lockGlide = { y0: yaw, p0: pitch, y1: (Math.atan2(ray.x, ray.z) * 180 / Math.PI + 360) % 360,
      p1: clamp(Math.asin(clamp(ray.y, -1, 1)) * 180 / Math.PI, -85, 85), sx: x, sy: y, at: performance.now() };
  }
  tapWalk = tapShot = null;
  canvas.focus();
  void capture(true);
}
canvas.addEventListener('dblclick', (e) => {
  if (watchOnly || !freeCursor || !sheetOpen || typing() || e.button !== 0 || (e.pointerType && e.pointerType !== 'mouse')) return;
  e.preventDefault();
  if (!canSpray()) lockMouseAt(e.offsetX, e.offsetY);
});
canvas.addEventListener('paste', (e) => {
  if (chat.open) {
    e.preventDefault();
    chat.insert(e.clipboardData?.getData('text') || '');
    saveSay();
    return;
  }
  if (!prompt.open) return;
  e.preventDefault();
  prompt.insert(e.clipboardData?.getData('text') || '');
});
// Keyboard Enter, the controller's X and the ring's centre all land here.
const drawingReach = () => heldKind()==='spraypaint' ? SPRAY_REACH : BOWL_CHALK_REACH;
function canMarkBowl() {
  return !focusedBowl() && room === STAGE && (heldKind() === 'chalk' || heldKind()==='spraypaint') && seat >= 0 && player?.alive && canRideAndPaint(player) &&
    sheetOpen && !down && !away && !typing() && !radial.open && !wristControls() && !dock && !replay;
}
const sprayWalk = walls => heldKind() === 'spraypaint' && walls.some(b => b.walk === 'deck') ? WALK : null;
// Capture a surface point while the pointer and camera still describe the same frame.
function chalkSurface(pointer, distant = false) {
  const eye = view.aimOrigin(), ray = pointer ? view.aimRay(pointer.x,pointer.y) : view.aimForward();
  if (!eye || !ray) return null;
  const origin = actionOrigin(player);
  const reach = Math.hypot(eye.x-origin.x,eye.y-origin.y,eye.z-origin.z) +
    (distant ? half()*2 : drawingReach());
  const walls = fixedBoxes(), marble = bowlPaintRay(eye,ray,reach,half(),sprayWalk(walls));
  const stone = platformTopRay(walls,eye,ray,marble?.t ?? reach);
  const hit = stone || marble;
  if (!hit || (!stone && hit.normal.y<=0)) return null;
  const blockers = [...walls,...objectBoxes(solids(),(snapshot?.tick || 0)/HZ)];
  if (blockers.some(b=>!b.slab && rayBox(eye,ray,b,hit.t)<hit.t-.03)) return null;
  return {at:along(eye,ray,hit.t),stone};
}
const canSpray = () => heldKind()==='spraypaint' && canMarkBowl();
const sprayCap={size:0,fan:0};
let capWheel=0, capTime=0, capDrag=null;
function adjustCap(size,fan) {
  sprayCap.size=clamp(sprayCap.size+size,-2,2);
  sprayCap.fan=(sprayCap.fan+fan+5)%5;
  sfx.ringMove(fan ? sprayCap.fan : sprayCap.size+2);
}
const sprayPointer = () => !locked() && pointerSource==='mouse' ? mouseAt : null;
function markOnBowl(pointer) {
  const surface = chalkSurface(pointer);
  if (heldKind()!=='spraypaint') return surface && chalkContact(surface.at,surface.stone);
  const marble = surface && !surface.stone && chalkContact(surface.at,null);
  if (marble) return marble;
  // Keep aiming along the actual sight line when no paintable surface is in reach.
  const eye=view.aimOrigin(), ray=pointer ? view.aimRay(pointer.x,pointer.y) : view.aimForward();
  if (!eye || !ray) return null;
  const origin = actionOrigin(player), target=sprayTarget(eye,ray,origin,SPRAY_REACH);
  return airSprayPoint(origin,target,half(),[...fixedBoxes(),...objectBoxes(solids(),(snapshot?.tick || 0)/HZ)]);
}
function chalkContact(at,stone) {
  const origin = actionOrigin(player);
  const dx=at.x-origin.x, dy=at.y-origin.y, dz=at.z-origin.z, distance=Math.hypot(dx,dy,dz);
  if (distance < .01 || distance > drawingReach()) return null;
  const dir={x:dx/distance,y:dy/distance,z:dz/distance};
  const walls=fixedBoxes();
  const reachable=stone ? platformTopRay(walls,origin,dir,drawingReach()) : bowlChalkPoint(origin,dir,half(),drawingReach(),sprayWalk(walls));
  if (!reachable || Math.hypot(reachable.x-at.x,reachable.z-at.z) > .06) return null;
  const blockers=[...walls, ...objectBoxes(solids(),(snapshot?.tick || 0)/HZ)];
  if (blockers.some(b => !b.slab && (rayBox(origin,dir,b,distance) < distance-.03))) return null;
  return {x:reachable.x,y:reachable.y,z:reachable.z};
}
function releaseChalkPointer(id, cancel = false) {
  if (!chalkPointer || chalkPointer.id !== id) return false;
  if (cancel) chalkTrail.clear();
  if (!chalkPointer.follow) chalkEdges.push(null);
  chalkPointer = null;
  return true;
}
// The build tool can also sketch freely in space when enabled.
function chalkPoint() {
  if (canMarkBowl()) {
    if (chalkPointer?.follow) return null;
    if (chalkEdges.length) return chalkEdges.shift();
    if (chalkPointer || mouseFiring) return markOnBowl(chalkPointer || sprayPointer());
    if (firingKeys.size && canSpray()) return markOnBowl(sprayPointer());
    if (gamepad?.rt > .03 && pointerSource === 'pad') {
      const at = markOnBowl(null);
      return at && { ...at, pressure: gamepad.rt };
    }
    return null;
  }
  chalkPointer=null; chalkEdges.length=0;
  if (!CHALK || heldKind() === 'shoot') return null;
  const held = ((chalkMode && gamepad?.triggerHeld) || keys.has('KeyC')) && seat >= 0 && !prompt.open;
  if (!held || !player) return null;
  const {origin,dir} = actionRay({...player,yaw,pitch});
  const reach = Math.min(3, wallDistance(origin, dir, 3, solids(), 0, half()) - 0.05);
  return along(origin, dir, Math.max(0.6, reach));
}
// Send the drawing as this build's turn.
function submitChalk() {
  if (!chalkMode || prompt.busy || !buildBodyReady()) return;
  if (!owner || !builder) {
    prompt.message = !owner ? 'CONNECTING' : 'AESEL IS OFFLINE';
    return;
  }
  prompt.busy = true;
  send({ type: 'prompt', prompt: chalkMode.text, objectId: chalkMode.target?.id, baseVersion: chalkMode.target?.version, chalk: true });
  chalkMode = null;
}
// The $ menu is one list: what your handle has made (2026-11-18). Its go
// and view tabs are retired: places are walked and ridden to, V and [Y]
// switch the camera, and chalk is erased from the build ring.
function menuItems() {
  // Everything your handle has made that fits the space, from any session,
  // with what this room remembers for you; newest first, a code once.
  const time = (at) => (typeof at === 'number' ? at : Date.parse(at) || 0);
  const seen = new Set();
  const list = [
    ...codeHistory.map((h) => ({ code: h.code, at: time(h.at), label: `$${h.code} ${h.name.toLowerCase()} v${h.version}${h.kind && h.kind !== 'object' ? ' · ' + h.kind : ''}` })),
    ...handleHistory.map((h) => ({ code: h.code, at: time(h.at), label: `$${h.code} ${h.name.toLowerCase()}` })),
  ]
    .sort((a, b) => b.at - a.at)
    .filter((h) => !seen.has(h.code) && seen.add(h.code));
  return list.length
    ? list.map((h) => ({ ...h, act: () => { builds.ask({ type: 'restore', code: h.code }, `$${h.code}`, room); sfx.buildAsk(); } }))
    : [{ label: historyPending ? 'loading' : 'nothing made yet', act: () => {} }];
}
function emptyHandsOnFoot() {
  return seat >= 0 && player?.alive && player.remote==null && !player.bike && !player.monowheel && !holding();
}
function officeFists() {
  return room === STAGE && emptyHandsOnFoot() && inTowerOffice(player);
}
function holding() {
  return !!heldItem();
}
// 🦋 Wings on this body's back (wings.mjs): X drops them once the hand is empty (match.mjs useItem).
const wearing = (includeWrist = true) => seat >= 0 && !!snapshot?.items?.some(it => it.wearer === seat && (includeWrist || it.kind !== 'wrist'));
// What the held item is: 'shoot', 'poke', 'throw' (or null).
// 🚁 What a drone has locked on to (or looks at), shown where a held gun's card is: a gun drawn as held, greyed, that a drone cannot fire; a thing with a $code, its code. (view.mjs triggerBox.)
function droneCard() {
  const target = lockOn && objects.find((o) => o.id === lockOn.id); // (only once locked on: aiming over a thing is the crosshair's to say, 2026-11-30)
  if (!target || (target.item !== 'shoot' && !target.code)) return null;
  const it = target.item === 'shoot' ? snapshot?.items?.find((i) => i.id === target.id) : null;
  return { scan: true, geometry: target.geometry, code: target.code,
    kind: target.item !== 'shoot' ? 'none' : (it?.rocket || target.rocket) ? 'rocket' : (it?.rail || target.rail) ? 'railgun' : (it?.scatter || target.scatter) ? 'shotgun' : (it?.auto || target.auto) ? 'smg' : 'pistol' };
}
function heldItem() {
  return seat >= 0 ? saberFor(snapshot?.duel,seat) || snapshot?.items?.find(it => it.holder === seat) : null;
}
function heldKind() {
  return heldItem()?.kind ?? null;
}
function rocketFight() {
  const duel=snapshot?.duel;
  return duel?.kind==='rocket' && duel.holders.includes(seat) ? duel.startedAt==null ? 'solo' : 'fight' : null;
}
// 🔫 The held gun fires for as long as its trigger is held (an SMG: match.mjs `auto`).
const heldAuto = () => seat >= 0 && !!snapshot?.items?.find((it) => it.holder === seat)?.auto;
const heldRail = () => seat >= 0 && !!snapshot?.items?.find((it) => it.holder === seat)?.rail;
const heldRocket = () => seat >= 0 && !!snapshot?.items?.find((it) => it.holder === seat)?.rocket; // 🚀 (a rox: its rocket is the room's to fly, its safety never on, match.mjs fireGun)
const heldScatter = () => seat >= 0 && !!snapshot?.items?.find((it) => it.holder === seat)?.scatter; // 🔫 (a shotgun: slow to be ready again, match.mjs SCATTER_SECONDS)
// 🔫 The held gun's barrel end (world.mjs muzzleOf), found once for each thing.
let muzzleFor = null, muzzleKept = null;
function heldMuzzle() {
  const id = seat >= 0 ? snapshot?.items?.find((it) => it.holder === seat)?.id : null;
  if (id !== muzzleFor) { muzzleFor = id; muzzleKept = muzzleOf(objects.find((o) => o.id === id)?.geometry); }
  return muzzleKept;
}
// 🎯 Where the stage's goals are: the nearest gun lying loose, the nearest head to this body.
function nearestGun() {
  let best=null, range=Infinity;
  for (const it of snapshot?.items || []) {
    if (it.kind!=='shoot' || !pickupAvailable(it)) continue;
    if (!snapshot.headsRound || !player) return it;
    const d=Math.hypot(it.x-player.x,it.y-player.y,it.z-player.z);
    if (d<range) { best=it; range=d; }
  }
  return best;
}
function goalGun() {
  const it = nearestGun();
  return it ? { x: it.x, y: it.y + (it.onHatch ? .18 : .6), z: it.z } : null;
}
// 🔫 (Which gun it is, for its own mark: symbols.mjs pistol, smg, shotgun.)
function goalGunKind() {
  const it = nearestGun();
  return it?.rocket ? 'rocket' : it?.rail ? 'railgun' : it?.scatter ? 'shotgun' : it?.auto ? 'smg' : 'pistol';
}
// (The gun by its own name: the $code it was made as, said as code is.)
function goalGunCode() {
  const it = nearestGun(), o = it && objects.find((x) => x.id === it.id);
  // (Always by its code: the one lying loose, or else any gun the room has, as while the only one is away being loaded again.)
  if (it?.rail && !o?.code) return 'railgun';
  const code = o?.code || objects.find((x) => x.item === 'shoot' && x.code)?.code;
  return code ? `$${code}` : 'gun';
}
function submitPrompt(gesture = true) {
  if (addressedToAesel(prompt.text)) {
    if (!submitLine(prompt.text)) return false;
    prompt.text = '';
    closeBuild();
    if (gesture) void capture();
    return true;
  }
  // 🎨 `pad blue`, `pad robot white`, `pad off`: the colour of the pad in this view's hand, said once and kept (pad-colour.mjs; 2026-12-06, @jeffrey: a pad does not say its own).
  { const colour = controller.id ? padCommand(prompt.text) : null; if (colour) { if (selfMember?.handle && ws?.readyState === WebSocket.OPEN) { ownPadColour = colourOf(colour.said); send({ type: 'pad-colour', colour: ownPadColour }); } else setPadColour({ id: controller.id, index: controller.index }, colour.said); prompt.text = ''; sfx.ringPick(3); return true; } }
  if (ff1Player && prompt.text.trim().toLowerCase() === 'forget tv') {
    const grant = tvProfile().grant;
    if (grant && ws?.readyState === WebSocket.OPEN && ['rax.ac', 'aesthetic.computer'].includes(new URL(ws.url).hostname.replace(/^p[2-4]\.rax\.ac$/, 'rax.ac'))) {
      send({ type: 'forget-tv', grant });
      prompt.text = '';
      return true;
    }
  }
  if (!buildBodyReady() || !prompt.text.trim()) return false;
  if (prompt.busy) {
    refuseBuild(prompt.text, builds.live >= 3 ? 'aesel is already making three things for you' : 'still waiting for word of the last one');
    return false;
  }
  // A bare $code stands that KidLisp piece on the field, a few steps ahead
  // and facing you. The room keeps it; Aesel is not involved.
  const code = /^\$([a-z0-9]{2,16})$/i.exec(prompt.text.trim());
  if (code && seat >= 0 && player && !radial.open) {
    const dir = direction(yaw, 0);
    send({ type: 'screen', code: code[1], x: player.x + dir.x * 3.5, z: player.z + dir.z * 3.5, yaw });
    prompt.text = '';
    closeBuild();
    if (gesture) void capture();
    return true;
  }
  const item = radial.open ? radial.item : null;
  const chalk = radial.open && radial.chalk;
  if (radial.open && radial.target?.wall) {
    const face = walls.find((w) => w.code === radial.target.code)?.face;
    if (/^(sharper|chunkier)$/.test(prompt.text.trim())) {
      send({ type: 'wall-res', face, dir: prompt.text.trim() === 'sharper' ? 1 : -1 });
      closeBuild();
      return true;
    }
    builds.ask({ type: 'kidlisp-mod', face, prompt: prompt.text }, prompt.text, room);
    sfx.buildAsk();
    prompt.busy = true;
    closeBuild();
    return true;
  }
  if (chalk && /erase my chalk/.test(prompt.text)) {
    send({ type: 'chalk-clear' });
    closeBuild();
    return true;
  }
  if (!owner || !builder) {
    // Not sent, and said so on the build line (the prompt's own message is one small row, top left, gone when the ring closes).
    refuseBuild(prompt.text, !owner ? 'the room does not know you yet: try again in a moment' : 'aesel is offline: nothing can be built just now');
    return false;
  }
  prompt.busy = true;
  prompt.open = false;
  radial.close();
  releaseInput();
  // Pointer capture must start inside the gesture, not the later server reply.
  if (gesture) void capture();
  // 🌱 2026-11-29: a sentence that names a $code ("make $6q8 more detailed")
  // asks for a variation of that piece, not for an object. It was built as an
  // object with that sentence for a name, and the piece was never read. The
  // new piece gets its own $code (its parent is the named one) and stands
  // where a bare $code would.
  const named = !prompt.target && !item && !chalk && seat >= 0 && player && /(?:^|[^\w$])\$((?=[a-z0-9]*[a-z])[a-z0-9]{2,16})(?![a-z0-9])/i.exec(prompt.text); // (a code has a letter in it: "$20" in a sentence is a price)
  const ahead = named && direction(yaw, 0);
  // 🧱 Asked through the build line: it names the asking, says it again if no answer comes, and shows where it stands until it ends.
  builds.ask(named ? { type: 'kidlisp-mod', code: named[1], prompt: prompt.text, x: player.x + ahead.x * 3.5, z: player.z + ahead.z * 3.5, yaw } : {
    type: 'prompt',
    prompt: prompt.text,
    objectId: prompt.target?.id,
    baseVersion: prompt.target?.version,
    ...(!prompt.target && buildBay !== null ? { bay: buildBay } : {}), // 🤖 (a new build, on the lab bay it was asked at)
    item,
    chalk,
  }, prompt.text, room);
  sfx.buildAsk();
  return true;
}
// 🧱 Only a KidLisp wall of this room is changed as one. A standing screen, a piece on a panel and a thing in a room beside this one are marked `wall` as well (looked at, never removed), and used to take this ring for themselves: it offered a wall's changes, its [X] asked for a change to a wall that is not there, and no build was asked for at all. Aimed at one of those, the ring is for a new thing.
const wallOf = (o) => (o?.wall && walls.some((w) => `wall:${w.code}` === o.id) ? o : null);
function buildBodyReady() {
  return heldKind() !== 'shoot' && player?.remote == null && !player?.pole && !player?.highBar && !player?.flipOpen?.bar && standingBodyReady();
}
function standingBodyReady() {
  return seat >= 0 && player?.alive && snapshot?.players?.[seat]?.alive !== false &&
    !(player.onGround === false && player.vy < -0.1 && !player.bike && !player.swimming);
}
let buildBay = null; // 🤖 the lab bay the build ring was opened at (world.mjs LAB_BAYS), or null
function openRadial(wall = null) {
  if (!buildBodyReady() || radial.open) return;
  if (prompt.busy) {
    refuseBuild('', builds.live >= 3 ? 'aesel is already making three things for you' : 'still waiting for word of the last one');
    sfx.refuse();
    return;
  }
  const target = wallOf(wall) || (focusObject?.owner === owner && !focusObject?.wall ? focusObject : null);
  buildBay = focusObject?.bay !== undefined ? focusObject.bay : null; // 🤖 (aimed at a lab bay: the build goes on it)
  releaseInput();
  document.exitPointerLock();
  canvas.focus();
  prompt.text = '';
  prompt.begin(target);
  radial.begin(target,room===STAGE && BARE_STAGE && !target,!builder);
  sfx.ringOpen();
}
function closeBuild() {
  prompt.open = false;
  radial.close();
  releaseInput();
}
function pickRadial(index) {
  if (radial.bowl && (radial.offline || radial.category==='kidlisp')) {
    const chosen=radial.items[index];
    if (!chosen) return;
    sfx.ringPick(index);
    radial.close();
    prompt.text=chosen.startsWith('$') ? chosen : '$';
    prompt.cursor=prompt.text.length;
    if (chosen.startsWith('$')) submitPrompt(false);
    else if (pointerSource==='touch') raiseSoftKeys();
    return;
  }
  if (!radial.pick(index)) return;
  // Chalk category: erase, or step out of the ring to draw the shape.
  if (radial.chalk && radial.picks.length === 1) {
    const thing = radial.picks[0];
    if (thing === 'erase my chalk') send({ type: 'chalk-clear' });
    else {
      chalkMode = { text: thing, target: radial.target };
      send({ type: 'chalk-clear' });
    }
    sfx.ringPick(index);
    closeBuild();
    return;
  }
  prompt.text = radial.text();
  prompt.cursor = prompt.text.length;
  prompt.message = '';
  sfx.ringPick(index);
}
// B or a tap outside the ring: undo the last choice, then close.
function backRadial() {
  sfx.ringBack();
  if (radial.back()) {
    prompt.text = radial.text();
    prompt.cursor = prompt.text.length;
  } else closeBuild();
}
function touchRing() {
  const width = canvas.clientWidth,
    height = canvas.clientHeight;
  const { cy, r, ry } = ringGeometry(width, height, radial.bowl ? radial.items.length : 0);
  return { cx: width / 2, cy: height / 2 - cy, r, ry };
}
function pointRing(x,y,choose=false) {
  const ring = touchRing(), dx = (x-ring.cx)/ring.r, dy = (ring.cy-y)/ring.ry;
  const d = Math.hypot(dx,dy), before = radial.selected;
  if (d < .4 || d >= 1.6) radial.selected = -1;
  else radial.point(dx,dy,0);
  if (choose) {
    if (d < .4) {
      if (!submitPrompt(false)) sfx.refuse();
    } else if (radial.selected>=0) pickRadial(radial.selected);
    else backRadial();
  } else if (before!==radial.selected && radial.selected>=0) sfx.ringMove(radial.selected);
}
const touchy = (e) => e.pointerType === 'touch' || e.pointerType === 'pen' ||
  (freeCursor && e.pointerType === 'mouse');
function captureFinger(id) {
  // Touch already has implicit capture while the mouse owns pointer lock.
  if (!locked()) canvas.setPointerCapture(id);
}
// 📱 The phone's buttons (touch.mjs) press the keys: one path for every
// action, and a held button is a held key. A hidden field raises the phone's
// keyboard for the build prompt and chat; what it types arrives as keys too.
const synthetic = new WeakSet();
const softSubmits = new WeakSet();
function pressKey(type, code, key, source) {
  const e = new KeyboardEvent(type, { code, key, bubbles: true, cancelable: true });
  synthetic.add(e);
  if (source?.isTrusted && code === 'Enter') softSubmits.add(e);
  document.dispatchEvent(e);
}
const typing = () => prompt.open || chat.open;
let cribOpen = false; // ❓ The whole key list, up while walking: ? (Shift + /) puts it up and takes it down, Escape takes it down (view.mjs `crib`).
// UI and look controls can be active even while the physics command is neutral.
let seatControlPending = false, lastSeatReport = -Infinity;
// A second tab mirrors the same eyes. Only deliberate play in that
// focused tab asks the server for control. Hover never hands it over.
function watchingOwnBody() {
  return seat < 0 && selfMember?.canTakeBody && !film && !inHeadset && !held && ownBodySeat() >= 0;
}
function playHere() {
  if (room === STAGE && !ff1Player && watchingOwnBody() && !selfMember.drone &&
      sheetOpen && document.hasFocus() && !typing() && !radial.open &&
      !dock && !down && !away && bodyRequest!==ws) takeBody();
}
function noteSeatControl() {
  if (sheetOpen && document.visibilityState === "visible" && document.hasFocus()) seatControlPending = true;
}
for (const type of ['keydown', 'pointerdown', 'pointerup', 'pointermove', 'touchmove', 'wheel'])
  window.addEventListener(type, e => {
    if (e.isTrusted && (type !== 'pointermove' || e.movementX || e.movementY)) noteSeatControl();
    // The explicit handoff button waits for release and honors pointercancel.
    if (type === 'pointerdown' && e.target === canvas && watchingOwnBody() &&
        (view.micHit(e.offsetX, e.offsetY) ||
         touch.buttonAt(shownButtons(), e.offsetX, e.offsetY)?.act === 'play-here')) return;
    if (e.isTrusted && ((type==='pointerdown' && e.target===canvas && e.button===0) ||
        (type==='keydown' && !e.repeat && !e.metaKey && !e.ctrlKey &&
         ['KeyW','KeyA','KeyS','KeyD','Space','ArrowUp','ArrowDown','ArrowLeft','ArrowRight'].includes(e.code)))) playHere();
  }, { capture: true, passive: true });
const sampleAudience = openingAudience(window, startRaxAudience, {
  open: () => sheetOpen && sheetShown && !typing(),
  socket: () => ws && !ws.left && ws.readyState <= WebSocket.OPEN ? ws : null,
  send: message => ws?.audienceIdentified && send(message),
});
const touchMode = () => (down || radial.open ? null : chalkMode ? 'chalk' : chat.open && !liftLine && !prompt.open ? 'saying' : typing() ? 'typing' : 'play'); // (💬 the elevator's line keeps cancel: a tap there is the car's)
// 👆 A tap on the play surface is an order, as in a game of units: a place on the ground, and the body walks there; a gun lying loose, and it walks on to it (which takes it up); a head, with a gun in hand, and it turns to the head and fires. A stick moved, or a second tap, replaces the order.
let tapWalk = null, tapShot = null, railFocus = null, manualLookUntil = 0;
// A selected enemy takes priority. Keep the current wave target until another is clearly closer.
function railTarget() {
  if (lockOn) return lockOn.aimTarget ? aimTargets.get(lockOn.id) : null;
  let best = null, distance = Infinity;
  for (const target of aimTargets.values()) {
    if (!enemyTarget(target.id) || !canTarget(target.id) || target.id.startsWith('bot:')) continue;
    const d = Math.hypot(target.x - player.x, target.y - player.y, target.z - player.z);
    const score = target.id === railFocus ? d * 0.75 : d;
    if (score < distance) { best = target; distance = score; }
  }
  railFocus = best?.id;
  return best;
}
function railStep(target, elapsed) {
  const turn = tapAngles(player, target, yaw, pitch);
  if (!lockOn) {
    yaw = (yaw + tapTurn(turn.yaw, elapsed, 8) + 360) % 360;
    pitch = clamp(pitch + tapTurn(turn.pitch, elapsed, 5, 35), -85, 85);
  }
  const dx = target.x - player.x, dz = target.z - player.z, distance = Math.hypot(dx, dz);
  // The south stone already has a clear shot. On touch, aim without
  // walking the player into the trampoline as the targets change.
  if (target.flowerPart != null) return null;
  const gap = distance - 7;
  if (gap <= 0 || Math.abs(turn.yaw) > 60 || !player.onGround) return null;
  const slab = platformSlab();
  if (!slab || player.y < 0 || slabEdge(slab, player.x + dx / distance, player.z + dz / distance) < 1) return null;
  const direction = tapSteer(player, yaw, target), pace = Math.min(0.42, gap);
  return { fwd: direction.fwd * pace, right: direction.right * pace };
}
function tapOrder(x, y, now, pickupOnly = false) {
  if (watchOnly || down || dock || typing() || chalkMode) return;
  const ray = view.aimRay(x, y), from = view.aimOrigin() || player;
  if (!ray || !from) return;
  const near = (to) => { const d = [to.x - from.x, to.y - from.y, to.z - from.z], n = Math.hypot(...d) || 1; return (d[0] * ray.x + d[1] * ray.y + d[2] * ray.z) / n; }; // (the cosine of how far off the tap a thing is)
  tapShot = null;
  const throwable = heldKind() === 'throw';
  const actor = !pickupOnly && aimedActor(from, ray, 60, 0.992)?.target;
  if (actor && canTarget(actor.id)) {
    if (actor.id.startsWith('soldier:') && officeFists()) {
      const facing = tapAngles(player, actor, 0, 0);
      yaw = (facing.yaw + 360) % 360;
      pitch = clamp(facing.pitch,-85,85);
      punchQueued |= 2;
    }
    if (lockOn?.id !== actor.id) selectTarget(actor.id);
    if (seat >= 0 && player && (heldKind() === 'shoot' || throwable)) {
      tapShot = { id: actor.id, until: now + 2300 };
    }
    tapWalk = null;
    inputAt = now;
    return;
  }
  if (!pickupOnly && freeCursor && pointerSource === 'mouse' && (lockOn || clickLockMode)) stopTracking(); // 🖱️ (with the mouse free, a click off a thing lets any lock go)
  else if (!pickupOnly && lockOn?.aimTarget) selectTarget(null);
  if (seat < 0 || !player) return;
  if (heldKind() === 'shoot' || throwable) {
    // 🔫 No head there, and the tap above the ground (or on it far off): a shot where it was tapped (2026-12-01, @jeffrey: "tap anywhere in space to shoot"). The ground near the body is still a walk.
    const groundAt = ray.y < -0.03 ? (player.y - eyeHeight() - from.y) / ray.y : Infinity;
    if (!(groundAt < 25) && !(goalGun() && near(goalGun()) > 0.985)) {
      const to = { x: from.x + ray.x * 30, y: from.y + ray.y * 30, z: from.z + ray.z * 30 };
      tapShot = { point: to, until: now + 2300 };
      tapWalk = null; inputAt = now;
      return;
    }
  }
  // Walk to a tapped board.
  for (const b of snapshot?.bikes || []) if (!pickupOnly && b[5] < 0 && isRideBoard(b) && !player.bike && near({ x: b[1], y: b[2] - 1.42, z: b[3] }) > 0.99) {
    tapWalk = { x: b[1], z: b[3], y: b[2] - eyeHeight(), grab: true, board: b[0], until: now + 15000, last: { x: player.x, z: player.z }, stuckAt: now };
    inputAt = now; return;
  }
  let gun = goalGun();
  if (isBowl(room)) {
    gun = null;
    let closest = 0.985;
    for (const it of snapshot?.items || []) {
      if ((it.kind !== 'shoot' && !tableNade(it)) || !pickupAvailable(it)) continue;
      const point = { x: it.x, y: it.y + 0.16, z: it.z, onHatch:it.onHatch };
      const cosine = near(point);
      if (cosine > closest) { closest = cosine; gun = point; }
    }
  }
  if (gun && isBowl(room) && !holding() && !player.bike &&
      Math.hypot(gun.x - player.x, gun.y - player.y, gun.z - player.z) <= pickupReach(gun)) {
    const facing = tapAngles(player, gun, yaw, pitch);
    yaw += facing.yaw;
    pitch = clamp(pitch + facing.pitch, -85, 85);
    useQueued = true;
    tapWalk = null;
    inputAt = now;
    return;
  }
  if (pickupOnly) return;
  const feet = player.y - eyeHeight();
  if (gun && near(gun) > 0.985) tapWalk = { x: gun.x, z: gun.z, y: feet, grab: true };
  else if (ray.y < -0.03) {
    const t = Math.min(40, (feet - from.y) / ray.y);
    tapWalk = { x: from.x + ray.x * t, z: from.z + ray.z * t, y: feet, grab: false };
  } else return;
  Object.assign(tapWalk, { until: now + 15000, last: { x: player.x, z: player.z }, stuckAt: now });
  inputAt = now;
}
// 🏃 A finger held still on the glass (touch.mjs HOLD_MS): the body runs toward the ground under it, and the finger slid steers it. Over the horizon, it runs along the way the finger points. Asked each frame while the finger is down; let go, and it stops.
function runToward(x, y, now) {
  if (seat < 0 || !player || down || dock || typing() || chalkMode) return;
  const ray = view.aimRay(x, y), from = view.aimOrigin() || player, feet = player.y - eyeHeight();
  if (!ray) return;
  const t = ray.y < -0.03 ? Math.min(40, (feet - from.y) / ray.y) : Infinity;
  const flat = Math.hypot(ray.x, ray.z) || 1;
  const to = Number.isFinite(t) ? { x: from.x + ray.x * t, z: from.z + ray.z * t } : { x: player.x + (ray.x / flat) * 12, z: player.z + (ray.z / flat) * 12 };
  tapWalk = { ...to, y: feet, grab: false, run: true, until: now + 250, last: { x: player.x, z: player.z }, stuckAt: now };
  inputAt = now;
}
// (Each frame: the stick the order holds, or null. It ends on arriving, on a thumb taking the stick, when the body has not moved for a second, or after a quarter minute. With no finger looking round, the body turns to face where it is going.)
function tapWalkStep(now, elapsed, stick) {
  if (!tapWalk) return null;
  if (tapWalk.trampBowl) {
    if (!player || !snapshot?.trampBowl || player.seaTicks || liveBowl()?.bowlScheme) return (tapWalk=null);
    tapWalk.stuckAt ??= now;
    if (player.z < -1) Object.assign(tapWalk,trampBowlStand(tapWalk.side));
  }
  if (tapWalk.highBar) {
    if (!player || player.highBar || !highBarOpen()) return (tapWalk=null);
    tapWalk.stuckAt ??= now;
    if (tapWalk.z!==HIGH_BAR.z && player.z>1) {
      tapWalk.x=HIGH_BAR.x;
      tapWalk.z=HIGH_BAR.z;
    }
    if (!stick && canReachBar(player) && Math.abs(player.z-HIGH_BAR.z)<.38) {
      if (!touch.look && now>=manualLookUntil) faceGameTarget(player,{x:player.x,y:HIGH_BAR.y,z:HIGH_BAR.z+.14});
      return (tapWalk=null);
    }
  }
  if (tapWalk.via && player && Math.hypot(tapWalk.x-player.x,tapWalk.z-player.z)<.95)
    Object.assign(tapWalk,tapWalk.via,{via:null});
  const far = player ? Math.hypot(tapWalk.x - player.x, tapWalk.z - player.z) : 0;
  if (tapWalk.trampBowl && player && !stick && far<.35 && !touch.look && now>=manualLookUntil) {
    faceGameTarget(player,trampBowlTarget());
    streakNote={crossing:true,text:player.wings ? 'Hold jump to glide' : 'Jump again at the top',until:now+3200,color:0x65ffda};
    return (tapWalk=null);
  }
  if (tapWalk.remote!=null) {
    const car=rcCars()?.[tapWalk.remote];
    if (player?.remote!=null) return (tapWalk=null);
    if (!car || car.owner>=0) {
      approachRemote(now);
      return (tapWalk=null);
    }
    if (player && !stick && far<1.6 && !touch.look && now>=manualLookUntil) {
      const {rx:x,rz:z}=car;
      faceGameTarget(player,{x,z,y:rcHandset(bowlVoyage(roomUTC()/1000),x,z)});
      return (tapWalk=null);
    }
  }
  if (tapWalk.paint && player && !stick && far<.35 && !touch.look && !lockOn && now>=manualLookUntil) {
    agentSurface.api.look(paintScreen.id);
    selectTarget('panel:'+paintScreen.id);
    return (tapWalk=null);
  }
  if (tapWalk.rack && !fieldDoor(tapWalk.rack) && !stoneEnabled(liveBowl()?.bowlScheme, tapWalk.rack)) return (tapWalk = null);
  if (tapWalk.rack && player && !stick && far<.35 && !touch.look && !lockOn)
    agentSurface.api.look(stoneTarget(tapWalk.rack));
  if (tapWalk.board && player) {
    if (boardType(tapWalk.board) === 'skateboard') {
      if (player.bike) return (tapWalk = null);
    } else if (far < 1.6) { bikeQueued = true; return (tapWalk = null); }
  }
  if (!player || down || stick || now > tapWalk.until || far < (tapWalk.grab ? 0.15 : 0.35) || (tapWalk.grab && !tapWalk.board && !goalGun())) return (tapWalk = null);
  // Count a cold start from the first frame that can actually move the body.
  tapWalk.stuckAt ??= now;
  if (Math.hypot(player.x - tapWalk.last.x, player.z - tapWalk.last.z) > (tapWalk.remote!=null || tapWalk.highBar || tapWalk.trampBowl ? .04 : .25)) { tapWalk.last = { x: player.x, z: player.z }; tapWalk.stuckAt = now; }
  else if (now - tapWalk.stuckAt > 1000) return (tapWalk = null);
  if (!touch.look && !lockOn && now >= manualLookUntil && far > 1) {
    const to = tapWalk.rack ? stoneSites[tapWalk.rack] : tapWalk.paint ? paintScreen : tapWalk;
    const want = (Math.atan2(to.x - player.x, to.z - player.z) * 180) / Math.PI, turn = ((want - yaw + 540) % 360) - 180;
    yaw = (yaw + tapTurn(turn, elapsed, 5) + 360) % 360;
  }
  inputAt = now;
  // Leave braking distance on the way to the painting's narrow jump pads.
  const s = tapSteer(player, yaw, tapWalk), ease = Math.min(1, tapWalk.remote!=null
    ? Math.max(.15,(far-1.45)/2.75) : tapWalk.paint || tapWalk.highBar || tapWalk.trampBowl ? far/1.8 : far / 0.8 + 0.35);
  return { fwd: s.fwd * ease, right: s.right * ease };
}
// Board mounts also respect the room and duel rules.
const canBike = () => !!player && !player.highBar && !snapshot?.duel?.holders.includes(seat) && rideable(fixedBoxes(), flat(), player);
// The home bar's inset, measured once from a probe (env() has no script API).
const insetProbe = Object.assign(document.createElement('div'), { ariaHidden: 'true' });
insetProbe.style.cssText = 'position:fixed;left:0;bottom:0;width:0;height:env(safe-area-inset-bottom,0px);padding:env(safe-area-inset-top,0px) env(safe-area-inset-right,0px) 0 env(safe-area-inset-left,0px);visibility:hidden;pointer-events:none;';
document.body.append(insetProbe);
let fullscreenInsets = null, homeInset = 0, leftInset = 0, rightInset = 0;
const fullscreenDisplay = matchMedia('(display-mode: fullscreen)');
function readDisplayInsets() {
  const css = getComputedStyle(insetProbe);
  homeInset = parseFloat(css.height) || 0;
  rightInset = parseFloat(css.paddingRight) || 0;
  leftInset = parseFloat(css.paddingLeft) || 0;
  let host = window;
  try { if (window.top.document) host = window.top; } catch {}
  // The native Mac window can go borderless without entering DOM fullscreen.
  const borderless = window.webkit?.messageHandlers?.fullscreen &&
    Math.abs(host.innerWidth - screen.width) <= 1 && Math.abs(host.innerHeight - screen.height) <= 1;
  const full = ff1Player || fullscreenDisplay.matches || document.fullscreenElement || document.webkitFullscreenElement ||
    host.document.fullscreenElement || host.document.webkitFullscreenElement || borderless;
  fullscreenInsets = full || iphoneDisplay ? {
    x: Math.max(leftInset, rightInset),
    y: Math.max(parseFloat(css.paddingTop) || 0, homeInset),
  } : null;
}
readDisplayInsets();
window.addEventListener('resize',readDisplayInsets);
window.visualViewport?.addEventListener('resize',readDisplayInsets);
document.addEventListener('fullscreenchange',readDisplayInsets);
document.addEventListener('webkitfullscreenchange',readDisplayInsets);
fullscreenDisplay.addEventListener('change',readDisplayInsets);
const bottomInset = () => homeInset;
// What the phone's keyboard leaves in view.
const visibleHeight = () => {
  const v = window.visualViewport;
  return v ? Math.min(canvas.clientHeight, v.height + v.offsetTop) : canvas.clientHeight;
};
const ringCap = { name: 'ring', color: 0x9be7a0, act: () => { softKeys.blur(); openRadial(); } };
const activeTouchMode = () => touchHUD() && touchMode();
const showMouseLookShortcut = () => false; // (no 'click to look' button: the sight is double-clicked to lock in, 2026-12-03, @jeffrey: "the whole click to look on bottom right we can disable now")
function playCaps() {
  if (pointerSource !== 'touch' || !sheetOpen || down || radial.open || deckOut() || fixedCamera() || inHeadset) return [];
  if (guestInBowl()) return guestControls() ? playButtons({ guest:true }) : [];
  if (watchingOwnBody() && !dock) return playButtons({ mirror:true });
  const body = seat >= 0 && player?.alive;
  if (seat >= 0 && !body) return [];
  return playButtons({ body, highBar:!!player?.highBar, barLayout:!!player?.flipOpen?.bar, skate: skating(), held: body && holding(), face: aimedDisplay(),
    remote: player?.remote!=null ? (player.rcDrive?'driving':'held') : reachRemote() ? 'near' : null,
    build: BUILD_CAP && room===STAGE && BARE_STAGE && !liveBowl()?.bowlScheme && !holding() && buildBodyReady(),
    cat: reachCat(), snow: snowReady() && (snowHandOf() ? 'throw' : 'snowball'),
    fuse: reachFuse(),
    shot: heldKind() === 'shoot', ride: !!vehicleAction(),
    fencing: body && heldKind()==='saber' && (snapshot.duel.startedAt == null ? 'wait' : 'fight'),
    launcher: body && rocketFight(),
    docked: dock?.way > 0, extended: dock?.extended });
}
const movePad = caps => pointerSource === 'touch' &&
  (caps.some(b => b.code === 'Space' || b.name === 'duck') || (seat>=0 && player?.midlife && !typing() && !radial.open))
  ? stickHome(canvas.clientWidth, canvas.clientHeight, leftInset, bottomInset()) : null;
const shownButtons = (includeShortcut = true) => {
  const mode = activeTouchMode();
  if (!mode) return [];
  const keyboardUp = mode === 'typing' || mode === 'saying';
  const caps = touchButtons(mode, canvas.clientWidth - rightInset, keyboardUp ? visibleHeight() : canvas.clientHeight, {
    context: mode === 'typing' && prompt.open && !prompt.busy ? [ringCap] : mode === 'play' ? playCaps() : [],
    device: touchDevice, rightInset, leftInset,
    inset: keyboardUp && visibleHeight() < canvas.clientHeight ? 0 : bottomInset(),
  });
  if (room === GIB_ROOM && mode === 'play') {
    if (gibShop.open && canvas.clientHeight > canvas.clientWidth) return [];
    return caps.filter(b => b.code === 'Space' || (!gibShop.open && b.name === 'duck'));
  }
  if (caps[0]?.act === 'hop') caps[0].y = view.guestHopY() ?? caps[0].y;
  const shortcut = includeShortcut && showMouseLookShortcut() && view.mouseLookBounds();
  if (shortcut) caps.push({ name: 'use [wasd]', mouseLook: true, ...shortcut });
  return caps;
};
const softKeys = Object.assign(document.createElement('input'), {
  type: 'text', autocomplete: 'off', autocapitalize: 'off', spellcheck: false, enterKeyHint: 'send', tabIndex: -1,
});
softKeys.setAttribute('autocorrect', 'off');
softKeys.setAttribute('aria-label', 'Say something');
// 📱 The phone's keyboard (2026-12-19, @jeffrey: "fix mobile rax chat it doesnt open mobile keyboard … look into prompt.mjs and how it opens ios keyboard"). Two things are the prompt's (bios.mjs, its software keyboard input): the input rests at the page's top corner, so the keyboard coming up has nowhere to push the page (it was at the foot, and the typed line is the top one), and any lift on the open line asks for it again. One is this page's own: while the Talk cap shows, the input lies over it, unseen, so the finger that presses Talk is a finger on a text input, which a phone answers with its keyboard whatever it makes of a focus asked for from a script.
// Sixteen pixels so iOS never zooms to it.
const SOFT_REST = 'position:fixed;left:0;top:0;width:1px;height:1px;opacity:0;font-size:16px;border:0;margin:0;padding:0;pointer-events:none;';
softKeys.style.cssText = SOFT_REST;
document.body.append(softKeys);
const SOFT_FILL = '  '; // Something for backspace to delete.
const syncSoftKeys = () => {
  softKeys.value = SOFT_FILL;
  if (!typing() && document.activeElement === softKeys) softKeys.blur();
};
const raiseSoftKeys = () => { softKeys.value = SOFT_FILL; softKeys.focus({ preventScroll: true }); };
// Where the input lies: over `cap` (the Talk cap, in the canvas's own pixels), or at rest. (Left where it is for a moment after a finger came down on it: the tap's click is still to come, and belongs to the input, not to the world behind it.)
let softOver = '', softPressed = false, softHeldUntil = 0;
function placeSoftKeys(cap) {
  if (performance.now() < softHeldUntil) return;
  const at = cap ? [cap.x, cap.y, cap.w, cap.h].join() : '';
  if (at === softOver) return;
  softOver = at;
  const box = cap && canvas.getBoundingClientRect();
  softKeys.style.cssText = SOFT_REST + (cap ? `left:${box.left + cap.x}px;top:${box.top + cap.y}px;width:${cap.w}px;height:${cap.h}px;pointer-events:auto;touch-action:manipulation;-webkit-touch-callout:none;cursor:pointer;` : '');
}
const canSay = () => seat >= 0 && !prompt.open && !chalkMode && !radial.open;
softKeys.addEventListener('pointerdown', () => { softPressed = true; softHeldUntil = performance.now() + 600; });
softKeys.addEventListener('pointercancel', () => { softPressed = false; softHeldUntil = 0; });
softKeys.addEventListener('pointerup', () => {
  softPressed = false;
  if (softOver) raiseSoftKeys(); // (a second finger's tap, the other thumb being on the stick, makes no click of its own: asked for here, inside the lift, as the prompt does)
});
softKeys.addEventListener('click', () => { softHeldUntil = 0; });
softKeys.addEventListener('focus', () => {
  if (!typing()) {
    if (!canSay()) return softKeys.blur();
    openSay();
  }
  softKeys.value = SOFT_FILL;
});
// A keyboard that pushed the page up anyway is answered: the typed line is the top one.
window.visualViewport?.addEventListener('scroll', () => { if (typing() && window.visualViewport.offsetTop > 0 && document.activeElement === softKeys) window.scrollTo(0, 0); });
softKeys.addEventListener('keydown', (e) => {
  e.stopPropagation(); // Letters and backspace come by `input`, where every phone agrees.
  if (['Enter', 'Escape', 'ArrowLeft', 'ArrowRight', 'Home', 'End'].includes(e.key)) {
    e.preventDefault();
    pressKey('keydown', e.key, e.key, e);
    syncSoftKeys();
  }
});
softKeys.addEventListener('keyup', (e) => e.stopPropagation());
softKeys.addEventListener('input', (e) => {
  if (e.inputType === 'deleteContentBackward') pressKey('keydown', 'Backspace', 'Backspace');
  else if (e.inputType === 'insertLineBreak') pressKey('keydown', 'Enter', 'Enter', e);
  else for (const ch of e.data || '') pressKey('keydown', '', ch);
  syncSoftKeys();
});
// ☝️ A finger takes the walk or the look, or lets it go: a small click each way, the walk's lower than the look's, a taking brighter than a letting go.
let gunFinger = null;
function fingerSound([stick, look]) {
  if (!!touch.stick !== stick) sfx.voice(touch.stick ? 660 : 440, 0.045, { volume: 0.03, type: 'square' });
  if (!!touch.look !== look) sfx.voice(touch.look ? 990 : 660, 0.045, { volume: 0.03, type: 'square' });
}
// 🧱 The phone's build cap is put away for now (2026-12-31, @jeffrey: "rm the build btn / option for now"). True brings it back.
const BUILD_CAP = false;
// 🦆 The phone's duck is a switch (2026-12-31, @jeffrey: "make duck toggle"): a tap goes down and the next comes up, so the thumb is free for the jump while the body is low. It was held. The key itself is what is down: whatever lets the keys go (a blur, a pad taken up) lets the duck up with them.
let duckLatch = false;
const ducked = () => duckLatch && keys.has('ShiftLeft');
function touchButton(button, isDown, source) {
  if (!button || button.mouseLook) return; // Mouse capture belongs to the canvas click.
  if (button.name === 'duck') {
    if (!isDown) return;
    duckLatch = !ducked();
    return pressKey(duckLatch ? 'keydown' : 'keyup', button.code, button.key, source);
  }
  if (button.act === 'clear') { // 🧽 (the whole line, erased; it stays open, and the keyboard up)
    if (isDown) return;
    chat.text = ''; chat.cursor = 0;
    saveSay();
    return raiseSoftKeys();
  }
  if (typeof button.act === 'string') {
    if (isDown || !playCaps().some(b => b.act === button.act)) return;
    // A touch in the app's iframe need not have keyboard focus.
    if (button.act === 'hop') nextGuestShot();
    if (button.act === 'play-here' && !away && !document.hidden) takeBody();
    if (button.act === 'rc-take') pressRemote('take');
    if (button.act === 'leave') comeOut();
    if (button.act === 'zoom') dock.extended = !dock.extended;
    if (button.act === 'focus') pressLock();
    if (button.act === 'ollie') queueJump();
    // 💬 The line to say something, and on the lift, inside the gesture, the phone's keyboard with it.
    if (button.act === 'talk' && canSay()) { openSay(); raiseSoftKeys(); } // (a mouse or a pen on the cap; a finger lands on the input over it: placeSoftKeys)
    return;
  }
  if (button.act) return void (isDown || button.act());
  pressKey(isDown ? 'keydown' : 'keyup', button.code, button.key, source);
  if (isDown) return;
  // On the lift, inside the gesture, so the phone lets its keyboard up.
  if (typing()) raiseSoftKeys();
  else syncSoftKeys();
}
function screenTargets(only = null) {
  const targets = [];
  for (const panel of panels.list) {
    if (!panel.hidden && (!only || only === 'panel:' + panel.id)) targets.push({ id: 'panel:' + panel.id, panel, face: panel });
  }
  for (const id of only ? [only] : [...screens.map(s => 'screen:' + s.id), ...walls.map(w => 'wall:' + w.code)]) {
    if (id.startsWith('panel:')) continue;
    const face = faceOf(id);
    const instance = id.startsWith('screen:') ? screenInstances.get(room + '/' + id.slice(7)) : null;
    const program = instance?.pressed || instance?.program || walls.find(w => 'wall:' + w.code === id);
    if (face && program?.point) targets.push({ id, face, program, instance });
  }
  return targets;
}
function nearestScreen(targets, intersect) {
  let best = null;
  for (const target of targets) {
    const hit = intersect(target.face);
    if (hit && (!best || hit.t < best.hit.t)) best = { target, hit };
  }
  return best;
}
function startScreenContact(id, { target, hit }) {
  const used = new Set([...screenFingers.values()].map(f => f.pointer));
  let pointer = padHolds || keyHolds || screenPress ? 2 : 1;
  while (used.has(pointer)) pointer++;
  if (pointer > 16) return;
  const finger = { ...target, pointer, x: hit.x, y: hit.y };
  if (target.instance) target.instance.pressed = target.program;
  screenFingers.set(id, finger);
  tellScreenFinger(finger, 'touch', hit);
}
// A cabinet needs focus to receive game controls. The first press enters
// it, without also firing into the game. An awake radio keeps its local
// controls within arm's reach. No Paint has its own two direct buttons.
const bankDisplay = face => face?.jukebox || face === poolPanel;
function focusBank(face, far) {
  if (dock || seat < 0 || !bankDisplay(face) || (face === poolPanel && !far && pool.surface !== 'stone')) return false;
  tapWalk = tapShot = null;
  selectTarget('panel:' + face.id);
  return true;
}
function panelInReach() {
  if (panels.hot) return true;
  return !dock && seat >= 0 && bankDisplay(aimedDisplay());
}
function pressPanel() {
  const face = panels.hot?.panel;
  if (focusBank(face || aimedDisplay(), !face)) return false;
  if (face === paintWall.panel && !dock && pressWallStone()) return false;
  return panels.press();
}
function beginScreenFinger(e) {
  if (wristControls() || (dock && view.overHud(e.offsetX, e.offsetY))) return false;
  const eye = view.aimOrigin(), ray = view.aimRay(e.offsetX, e.offsetY);
  if (!eye || !ray || dock?.way < 0) return false;
  const target = nearestScreen(screenTargets(dock?.id), face => panelHit(face, eye, ray,
    dock ? Infinity : seat >= 0 && bankDisplay(face) ? BOWL_SCREEN_REACH : PANEL_REACH));
  if (!target) return false;
  const {panel} = target.target;
  if (focusBank(panel, target.hit.t > PANEL_REACH)) return true;
  if (panel === paintWall.panel && !dock && pressWallStone(e.offsetX,e.offsetY)) return true;
  startScreenContact(e.pointerId, target);
  captureFinger(e.pointerId);
  return true;
}
const xrTriggers = new Set();
function releaseXRContacts() {
  for (const [id, f] of screenFingers) if (typeof id === 'string') endScreenFinger(id, f);
  xrTriggers.clear();
}
function updateXRContacts(xr, base) {
  if (!xr.hands.length && !xr.rays.length) { releaseXRContacts(); return; }
  const eye = { x: base.x + xr.offset[0], y: base.y + xr.offset[1], z: base.z + xr.offset[2] };
  const world = p => ({ x: eye.x + p.x, y: eye.y + p.y, z: eye.z + p.z, radius: p.radius });
  const targets = screenTargets(), seen = new Set();
  const currentTargets = was => was ? targets.filter(t => t.id === was.id && t.program === was.program && t.panel === was.panel) : targets;
  const update = (id, was, hit) => {
    if (!hit) { if (was) endScreenFinger(id, was); return; }
    if (!was) startScreenContact(id, hit);
    else if (Math.floor(was.x) !== Math.floor(hit.hit.x) || Math.floor(was.y) !== Math.floor(hit.hit.y)) tellScreenFinger(was, 'draw', hit.hit);
  };
  for (const hand of xr.hands) hand.fingers.forEach((chain, i) => {
    const tip = chain.at(-1);
    if (!tip) return;
    const id = hand.side + i, was = screenFingers.get(id);
    seen.add(id);
    const at = world(tip);
    const hit = nearestScreen(currentTargets(was), face => fingertipHit(face, at, eye, !!was));
    update(id, was, hit);
  });
  for (const ray of xr.rays) {
    const id = ray.side + '-trigger', was = screenFingers.get(id);
    seen.add(id);
    const at = world(ray.origin);
    const hit = nearestScreen(currentTargets(was), face => panelHit(face, at, ray.dir, PANEL_REACH));
    if (hit) ray.distance = hit.hit.t;
    if (was || !xrTriggers.has(id)) update(id, was, ray.down ? hit : null);
    if (ray.down) xrTriggers.add(id); else xrTriggers.delete(id);
  }
  for (const [id, f] of screenFingers) if (typeof id === 'string' && !seen.has(id)) endScreenFinger(id, f);
  for (const id of xrTriggers) if (!seen.has(id)) xrTriggers.delete(id);
}
function tellScreenFinger(f, name, hit) {
  f.x = hit?.x ?? -1; f.y = hit?.y ?? -1;
  if (f.panel) {
    if ((f.panel.texturedFace || gamePanel(f.panel)) && hit) {
      const point = {x:hit.x, y:hit.y};
      if (dock?.face === f.panel) dock.cursor = point;
      f.panel.cursor = {...point, down:name!=='lift'};
    }
    f.panel.act(name, f.x, f.y, 'touch', f.pointer);
  } else {
    const x = Math.floor(f.x * f.program.width / f.face.cols), y = Math.floor(f.y * f.program.height / f.face.rows);
    f.program.point(name, x, y, f.pointer, 'touch');
  }
}
function endScreenFinger(id, hit) {
  const f = screenFingers.get(id);
  if (!f) return;
  screenFingers.delete(id);
  tellScreenFinger(f, 'lift', hit);
  if (f.instance && screenPress?.instance !== f.instance && ![...screenFingers.values()].some(other => other.instance === f.instance))
    f.instance.pressed = null;
}
function trackScreenFinger(e, lift = false) {
  const f = screenFingers.get(e.pointerId);
  if (!f) return false;
  const eye = view.aimOrigin(), ray = view.aimRay(e.offsetX, e.offsetY);
  const hit = eye && ray && panelHit(f.face, eye, ray, Infinity, !!f.panel?.texturedFace);
  if (lift) endScreenFinger(e.pointerId, hit);
  else if (Math.floor(f.x) !== Math.floor(hit?.x ?? -1) || Math.floor(f.y) !== Math.floor(hit?.y ?? -1)) tellScreenFinger(f, 'draw', hit);
  return true;
}
canvas.addEventListener('pointerdown', (e) => {
  if (e.isPrimary && e.button === 0) sightClick = false;
  if (towerPoint(e, 'down')) return;
  if (radial.open && radial.bowl && e.isPrimary && e.button===0) {
    // Keep the gesture for a phone that needs its keyboard at “type $code”.
    e.preventDefault();
    sightClick=true;
    useControls(e.pointerType);
    pointRing(e.offsetX,e.offsetY,true);
    return;
  }
  if (handleCue.opening) {
    e.preventDefault();
    sightClick = true;
    return;
  }
  if (locked() && e.pointerType==='mouse' && e.button===0 && gibShop.inspect()) {
    e.preventDefault();
    return;
  }
  if (e.isTrusted && e.isPrimary && e.button === 0 && !locked() && !typing() && !radial.open) {
    const choice = view.broadcastHit(e.offsetX,e.offsetY);
    if (choice && broadcast.read()) {
      e.preventDefault();
      broadcastTap = { id:e.pointerId, x:e.clientX, y:e.clientY, choice };
      captureFinger(e.pointerId);
      return;
    }
    if (!station.hidden && !watchOnly && !held && !wristControls() && !view.overHud(e.offsetX,e.offsetY) &&
        (!dock || keyPanel()===station)) {
      const eye=view.aimOrigin(), ray=view.aimRay(e.offsetX,e.offsetY);
      const direction=eye && ray && jukeboxStepAt(eye,ray,dock ? Infinity : seat >= 0 ? BOWL_SCREEN_REACH : PANEL_REACH);
      if (direction) {
        e.preventDefault();
        sightClick = true;
        stepGame(direction);
        return;
      }
    }
  }
  if (!locked() && !freeCursor && e.pointerType==='mouse' && e.button===0 &&
      !typing() && !radial.open && !chalkMode && !watchOnly && !guestInBowl() && !canSpray() &&
      !view.overHud(e.offsetX,e.offsetY) && !view.linkAt(e.offsetX,e.offsetY) &&
      beginScreenFinger(e)) {
    e.preventDefault();
    sightClick = true;
    void sfx.wake();
    return;
  }
  if (chalkPointer && canSpray() && e.pointerType==='touch' && !capDrag) {
    capDrag={id:e.pointerId,x:e.clientX,y:e.clientY};
    captureFinger(e.pointerId);
    return;
  }
  // (💬 A finger on Send or Clear presses it: it is not the start of a scroll through what was said, nor a tap to put the line away.)
  if (chat.open && !liftLine && e.pointerType === 'touch' && e.isPrimary && !touch.buttonAt(shownButtons(), e.offsetX, e.offsetY) &&
      !view.cornerHit(e.offsetX,e.offsetY) && !view.micHit(e.offsetX,e.offsetY)) {
    chatDrag = {id:e.pointerId, start:e.clientY, last:e.clientY, moved:false, y:e.offsetY};
    captureFinger(e.pointerId);
    return;
  }
  const watching = guestControls();
  guestClick = watching && e.pointerType === 'mouse' && e.button === 0 ? { x: e.clientX, y: e.clientY } : null;
  if (watching && !e.isPrimary) {
    // Only a world contact can start a pinch. Cancel a pending Hop instead.
    if (e.pointerType === 'touch' && touch.look && !touch.pressed.size) {
      e.preventDefault();
      captureFinger(e.pointerId);
      touch.down(e, canvas.clientWidth, canvas.clientHeight, performance.now(), false, [], false, 'tap');
    } else touch.reset();
    return;
  }
  if (!touchy(e) || (e.pointerType === 'mouse' && e.button !== 0)) return;
  if (e.isTrusted && e.button === 0 && !locked() && micAvailable() && view.micHit(e.offsetX, e.offsetY)) {
    e.preventDefault();
    if (micTap !== null) return;
    micTap = e.pointerId;
    captureFinger(e.pointerId);
    return;
  }
  if (!locked() && view.pairHit(e.offsetX, e.offsetY)) return; // Activate on click for both mouse and touch.
  if (e.pointerType === 'mouse' && !typing() && !dock && !wristControls() && !radial.open &&
      heldKind()==='saber' && !view.cornerHit(e.offsetX,e.offsetY) && !view.linkAt(e.offsetX,e.offsetY)) {
    e.preventDefault();
    useQueued = sightClick = true;
    return;
  }
  const sight = e.pointerType === 'mouse' && freeSight();
  if (overSight(sight, e.offsetX, e.offsetY)) {
    // (Taken hold of, the sight comes under the pointer: it was held by wherever in its fifteen pixels the press fell, so the page's cursor stood beside it through the drag and it came back a jump away, 2026-12-05.)
    sightDrag = { id: e.pointerId, startX: e.offsetX, startY: e.offsetY, moved: false, dx: 0, dy: 0 };
    sightX = clamp(e.offsetX / canvas.clientWidth, 0, 1); sightY = clamp(e.offsetY / canvas.clientHeight, 0, 1);
    e.preventDefault(); captureFinger(e.pointerId);
    if (lockOn) selectTarget(null);
    tapShot = tapWalk = null;
    return;
  }
  lastSightTap = null;
  const caps = shownButtons();
  const cap = touch.buttonAt(caps, e.offsetX, e.offsetY);
  if (cap) {
    e.preventDefault(); captureFinger(e.pointerId);
    touchButton(touch.down(e, canvas.clientWidth, canvas.clientHeight, performance.now(), false, caps), true, e);
    return;
  }
  // ⌚ The wrist out (a death's tape, or tapped open): a tap on its face presses there, anywhere else puts it away.
  if ((replay?.held && !replay.whole) || deckOut()) {
    e.preventDefault();
    const point = view.wristPoint(e.offsetX, e.offsetY);
    if (reelPointer !== null) return;
    if (!point) {
      captureFinger(e.pointerId);
      touch.down(e, canvas.clientWidth, canvas.clientHeight, performance.now(), false, [], false, 'tap');
      return;
    }
    wristCursor = point;
    if (watchingDeath()) {
      reelPointer = e.pointerId; captureFinger(e.pointerId);
      reel.pointer('touch', point);
    } else pressWrist();
    return;
  }
  if (downed() && !typing()) { e.preventDefault(); return; }
  const mode = view.headsetHit(e.offsetX, e.offsetY);
  if (mode) { headsetTap = { id: e.pointerId, mode }; captureFinger(e.pointerId); return; }
  e.preventDefault();
  if (view.cornerHit(e.offsetX, e.offsetY)) return leaveScreen() || leave();
  if (view.linkAt(e.offsetX, e.offsetY)) return; // the click opens the link
  if (selfMember?.canTakeBody && view.handleHit(e.offsetX, e.offsetY)) return takeBody();
  // The resting stick always wins over a stone, instrument or canvas
  // behind it. Keep the rest of those surfaces directly playable.
  const home = movePad(caps);
  const walking = home && moveZone(e.clientX, e.clientY, canvas.clientWidth, canvas.clientHeight);
  if (walking && Math.hypot(e.clientX-home.x,e.clientY-home.y) <= home.r + 12) {
    captureFinger(e.pointerId);
    const had = [!!touch.stick, !!touch.look];
    touch.down(e, canvas.clientWidth, canvas.clientHeight, performance.now());
    fingerSound(had);
    return;
  }
  if (!view.chatVoxAt(e.offsetX,e.offsetY) && pressWallStone(e.offsetX,e.offsetY)) { sightClick = true; return; }
  if (guestInBowl()) {
    if (watching && !view.chatVoxAt(e.offsetX,e.offsetY)) {
      captureFinger(e.pointerId);
      touch.down(e, canvas.clientWidth, canvas.clientHeight, performance.now(), false, [], false, 'tap');
    }
    return;
  }
  // ⌚ In first person, a finger on your own watch opens it (2026-12-01, @jeffrey: "tap / touch the users wrist when in first person … not an actual button").
  if (!third && seat >= 0 && !typing() && !radial.open && !chalkMode && view.wornWristHit?.(e.offsetX, e.offsetY)) {
    touch.active = true; toggleWristPage(); return;
  }
  if (!typing() && !chalkMode && !radial.open && beginScreenFinger(e)) {
    touch.active = true;
    void sfx.wake();
    return;
  }
  if (selectSchemeRow(schemeScreenChoice(view.aimOrigin(),view.aimRay(e.offsetX,e.offsetY)))) {
    void sfx.wake();
    return;
  }
  if (canMarkBowl() && !chalkPointer) {
    chalkPointer = {id:e.pointerId,x:e.offsetX,y:e.offsetY};
    chalkTrail.clear();
    const surface = e.pointerType==='mouse' && third && freeCursor && heldKind()==='chalk' && chalkSurface(chalkPointer,true);
    if (surface && !surface.stone) {
      chalkPointer.follow = true;
      chalkEdges.length = 0;
      chalkTrail.add(surface.at);
    } else chalkEdges.push(markOnBowl(chalkPointer));
    captureFinger(e.pointerId);
    tapWalk = tapShot = null;
    return;
  }
  captureFinger(e.pointerId);
  const first = !touch.active;
  // The trigger card and spare-finger shortcut are for layouts without
  // a Use button. In thumbstick play, aiming or pinching must never fire.
  if (!home && !wristControls() && !dock && seat >= 0 && holding() && !typing() && !radial.open &&
      ((touch.stick && touch.look) || touch.pinch || (heldKind() === 'shoot' && view.triggerHit?.(e.offsetX, e.offsetY)))) {
    touch.active = true; gunFinger = e.pointerId; mouseFiring = holding(); useQueued = true;
    if (first) void capture();
    return;
  }
  const had = [!!touch.stick, !!touch.look];
  const flight = e.pointerType === 'touch' && (seat < 0 || (player?.midlife && touch.scheme === 'tap')) && !typing() && !radial.open && !dock && !deckOut();
  touchButton(touch.down(e, canvas.clientWidth, canvas.clientHeight, performance.now(), radial.open, caps, flight), true, e);
  // In stick mode a short, stationary tap can still take a wall gun.
  // TouchPad cancels the tap on a drag, hold or pinch. Never fire here.
  if (touch.scheme==='sticks' && !holding() && snapshot?.headsRound && !snapshot.headsRound.result) {
    const finger = touch.look?.id===e.pointerId ? touch.look : touch.stick;
    if (finger?.id===e.pointerId && !finger.button) finger.orders=true;
  }
  fingerSound(had);
  if (first) void capture();
});
canvas.addEventListener('pointermove', (e) => {
  if (towerPoint(e, 'move')) return;
  if (radial.open && radial.bowl && e.pointerType==='mouse') {
    useControls('mouse');
    pointRing(e.offsetX,e.offsetY);
    return;
  }
  if (capDrag?.id === e.pointerId) {
    const x=e.clientX-capDrag.x, y=capDrag.y-e.clientY;
    if (canSpray() && Math.max(Math.abs(x),Math.abs(y))>=36) {
      if (Math.abs(y)>Math.abs(x)) adjustCap(Math.sign(y),0);
      else adjustCap(0,Math.sign(x));
      capDrag.x=e.clientX;
      capDrag.y=e.clientY;
    }
    return;
  }
  if (chatDrag?.id === e.pointerId) {
    if (Math.abs(e.clientY-chatDrag.start)>5) chatDrag.moved=true;
    if (chatDrag.moved && chat.open) {
      scrollback.scroll(chatDrag.last-e.clientY);
      chatDrag.last=e.clientY;
    }
    return;
  }
  if (chalkPointer?.id === e.pointerId) {
    chalkPointer.x=e.offsetX; chalkPointer.y=e.offsetY;
    if (chalkPointer.follow) {
      const surface=chalkSurface(chalkPointer,true);
      chalkTrail.add(surface && !surface.stone ? surface.at : null);
    }
    inputAt=performance.now(); return;
  }
  if (sightDrag?.id === e.pointerId) {
    if (Math.hypot(e.offsetX - sightDrag.startX, e.offsetY - sightDrag.startY) > 4) sightDrag.moved = true;
    sightX = clamp((e.offsetX + sightDrag.dx) / canvas.clientWidth, 0, 1);
    sightY = clamp((e.offsetY + sightDrag.dy) / canvas.clientHeight, 0, 1);
    inputAt = performance.now();
    return;
  }
  if (e.pointerId === reelPointer) {
    wristCursor = view.wristPoint(e.offsetX, e.offsetY, true) || wristCursor;
    reel.pointer('draw', wristCursor); return;
  }
  if (!trackScreenFinger(e) && touchy(e)) touch.move(e, canvas.clientWidth, canvas.clientHeight);
});
// The prompt and its room share an origin. Subscribe in the visible top-level page on phones.
const motionHost = hosted && document.referrer && new URL(document.referrer).origin === location.origin ? window.parent : window;
const gyro = gyroLook(motionHost,
  () => touchHUD() && sheetOpen && !document.hidden && !down &&
    !typing() && !radial.open && !dock && !lockOn && !screenFingers.size && !fixedCamera() && !away && !resting,
  (dx, dy) => {
    yaw = (yaw + dx / focusZoom + 360) % 360;
    pitch = clamp(pitch + dy / focusZoom, -85, 85);
    if (Math.hypot(dx, dy) > 0.08) inputAt = performance.now();
  });
window.addEventListener('pagehide', e => { if (!e.persisted) gyro.dispose(); else gyro.reset(); });
// 📵 Motion control is off on phones for now (2026-11-28, @jeffrey, while the touch controls are worked on): turning the phone no longer turns the look, and the motion permission is not asked for. ?motion brings it back to try.
const MOTION_LOOK = query.has('motion');
function enablePhoneLook() {
  if (MOTION_LOOK && sheetOpen && !typing() && !radial.open) void gyro.enable();
}
canvas.addEventListener('touchend', enablePhoneLook, { passive: true });
canvas.addEventListener('pointerup', (e) => {
  if (towerPoint(e, 'up')) return;
  if (broadcastTap?.id === e.pointerId) {
    const { choice, x, y } = broadcastTap;
    broadcastTap = null;
    sightClick = true;
    if (e.isTrusted && !locked() && !typing() && !radial.open && Math.hypot(e.clientX-x,e.clientY-y) < 8 &&
        choice === view.broadcastHit(e.offsetX,e.offsetY)) broadcast.tap(choice);
    return;
  }
  if (capDrag?.id === e.pointerId) { capDrag=null; sightClick=true; return; }
  if (chatDrag?.id === e.pointerId) {
    // 💬 A tap puts the line away, its words kept for the next time it is opened (2026-12-20, @jeffrey: "why not just tap anywhere to close message"). It was the cancel cap, which is Escape, and Escape also leaves for the prompt. A tap on the line's own row, between Clear and Send, is a tap on what is being typed: the keyboard again, if it was put away.
    if (!chatDrag.moved && chat.open) {
      const send = shownButtons().find(b => b.name === 'send');
      if (send && chatDrag.y >= send.y && chatDrag.y <= send.y + send.h) { if (document.activeElement !== softKeys) raiseSoftKeys(); } // (where the finger came down: WebKit gives a lift no place of its own)
      else { chat.open = false; saveSay(); releaseInput(); syncSoftKeys(); }
    }
    sightClick=true;
    chatDrag=null;
    return;
  }
  if (micTap === e.pointerId) {
    micTap = null;
    sightClick = true;
    if (e.isTrusted && !locked() && view.micHit(e.offsetX, e.offsetY)) toggleMic();
    return;
  }
  if (releaseChalkPointer(e.pointerId)) return;
  if (sightDrag?.id === e.pointerId) {
    const tap = !sightDrag.moved && freeSight(), previous = lastSightTap;
    sightDrag = null;
    lastSightTap = tap && { ...tap, at: e.timeStamp };
    if (tap && previous && e.timeStamp - previous.at <= 500 && Math.hypot(tap.x - previous.x, tap.y - previous.y) <= 5) {
      lockMouseAt(tap.x, tap.y);
    } else if (tap && isBowl(room) && player?.alive && !holding() && !player.bike) {
      tapOrder(tap.x, tap.y, performance.now());
    } else if (tap && heldKind() === 'shoot' && player?.alive) {
      // 🔫 Once: a shot where the sight is (the second of a double click locks in, above).
      const ray = view.aimRay(tap.x, tap.y), from = view.aimOrigin();
      if (ray && from) { tapShot = { point: { x: from.x + ray.x * 30, y: from.y + ray.y * 30, z: from.z + ray.z * 30 }, until: performance.now() + 2300 }; tapWalk = null; inputAt = performance.now(); }
    }
    sightClick = true;
    return;
  }
  if (e.pointerId === reelPointer) { endReelPointer(); return; }
  if (headsetTap?.id === e.pointerId) {
    const { mode } = headsetTap;
    headsetTap = null; headsetTappedAt = performance.now();
    if (view.headsetHit(e.offsetX, e.offsetY) === mode) void headset.enter(mode);
    return;
  }
  if (e.pointerType === 'touch') enablePhoneLook();
  if (trackScreenFinger(e, true)) return;
  if (!touchy(e)) return;
  if (gunFinger === e.pointerId) { gunFinger = null; mouseFiring = false; return; }
  const had = [!!touch.stick, !!touch.look];
  touchButton(touch.up(e, performance.now()), false, e);
  fingerSound(had);
});
canvas.addEventListener('pointercancel', (e) => {
  if (towerPoint(e, 'cancel')) return;
  if (broadcastTap?.id === e.pointerId) { broadcastTap = null; return; }
  if (capDrag?.id === e.pointerId) { capDrag=null; return; }
  if (chatDrag?.id === e.pointerId) { chatDrag=null; return; }
  guestClick = null;
  if (micTap === e.pointerId) { micTap = null; return; }
  if (releaseChalkPointer(e.pointerId,true)) return;
  if (e.pointerId === reelPointer) { endReelPointer('ui:cancel-interactions'); return; }
  if (headsetTap?.id === e.pointerId) headsetTap = null;
  endScreenFinger(e.pointerId, null);
  if (!touchy(e)) return;
  const had = [!!touch.stick, !!touch.look];
  cancelTouch(e);
  fingerSound(had);
});
function cancelTouch(e) {
  if (gunFinger === e.pointerId) { gunFinger = null; mouseFiring = false; }
  const held = touch.cancel(e);
  if (held?.code && held.name !== 'duck') pressKey('keyup', held.code, held.key); // (🦆 the duck is a switch: a finger lost is not a second tap)
}
canvas.addEventListener('lostpointercapture', e => { if (capDrag?.id===e.pointerId) capDrag=null; cancelTouch(e); releaseChalkPointer(e.pointerId,true); if (sightDrag?.id === e.pointerId) sightDrag = null; if (e.pointerId === reelPointer) endReelPointer('ui:cancel-interactions'); endScreenFinger(e.pointerId, null); });
function releaseInput({ keepKeys = false } = {}) {
  broadcastTap = null;
  guestClick = null;
  wheelCamera = null;
  if (touch.look?.flight) touch.cancel({ pointerId: touch.look.id });
  pendingScheme = null;
  chalkTrail.clear();
  chalkPointer = null; chalkEdges.length = 0; chalkLocal = [];
  nadeGrip = null;
  sightDrag = null; sightClick = false; lastSightTap = null;
  endReelPointer('ui:cancel-interactions');
  headsetTap = null;
  releaseXRContacts();
  for (const id of screenFingers.keys()) endScreenFinger(id, null);
  gyro.reset();
  lastMotionLook = null;
  sfx.motion();
  panels.release();
  yardQuiet();
  if (keepKeys) return;
  touch.reset();
  liftPieceKeys();
  keys.clear();
  posturePresses = 0;
  crouchToggled = false;
  firingKeys.clear();
  ollie.reset();
  dashQueued = null;
  jumpPresses = 0;
  mouseFiring = aimMouse = false;
}
// 🖱️ The mouse taken again (a build asked for re-captures it) keeps the keys
// already held: a walk begun on Enter goes on. Only letting go clears them.
// The first moves after taking it can carry the cursor's whole jump to the
// centre, so the view stays put for a moment instead of snapping round.
let mouseTakenAt = -1e9;
// ⎋ A browser says how to let the mouse go when it takes it; the Mac app does
// not, so the first hold there shows it for a few seconds.
const appHoldsMouse = /\bAestheticMac\b/.test(navigator.userAgent);
let unlockCheck;

document.addEventListener('pointerlockchange', () => {
  clearTimeout(unlockCheck);
  releaseInput({ keepKeys: locked() });
  // Exiting for signup is intentional. An Escape during the animation
  // may surface only as an unlock, without a key event.
  if (accountUnlock) {
    accountUnlock = false;
    if (!locked()) return;
  }
  if (handleCue.opening && !locked()) return handleCue.clear();
  if (gibShop.open) return;
  // The sheet can request capture before the server tells us we are a guest.
  // Releasing it for the gold eye is not an Escape back to Prompt.
  if (guestInBowl()) {
    if (locked()) document.exitPointerLock();
    return;
  }
  if (locked()) {
    if (freeCursor) resumeKeyboard();
    mouseTakenAt = performance.now(); firstLockedMove = true;
    return;
  }
  // 🪟 A lock lost to ⌘-Tab, another tab or another window is not Escape (2026-12-03, @jeffrey: "when tabbing in and out our mouse cursor doesnt snap"). The page can still say it has focus as the lock ends (the Mac app lets go on resigning active, before WebKit tells the page), and read as Escape it went to the free cursor with Escape's flash and note, or asked for the lock again and the app froze the pointer over the app just switched to. So what the unlock meant is decided a moment later, once focus has settled: gone away, nothing, and the click that comes back takes the mouse again.
  const at = performance.now();
  // 🖱️ The Mac app holds the mouse in the middle of the page and lets it go there (PointerLock.lock), and sends the page no pointer moves while it holds it: so the page's own cursor came back where the mouse was before it was taken, or not at all, until the mouse next moved (2026-12-05, @jeffrey: "the svg cursor / crosshair disappears").
  if (appHoldsMouse) {
    const r = canvas.getBoundingClientRect();
    pointerAt = { x: r.left + r.width / 2, y: r.top + r.height / 2 };
    mouseAt = { x: r.width / 2, y: r.height / 2, at };
    if (pagePointerOn) positionPagePointer();
  }
  // Browsers can reserve Escape for pointer unlock without delivering a key.
  // Opening Prompt also releases the lock. That event isn't another Escape.
  if (!sheetOpen) return;
  // Capture the screen before the focus delay: the camera may already
  // be back in the world by the time the timer runs.
  const screenAtUnlock = dock;
  // Ignore intentional unlocks for text entry, a tab switch, XR or an outage.
  unlockCheck = setTimeout(() => {
    // (✖️ Nor the tower's: stepping on to it lets the pointer go, to be a place to land. Read as Escape, the first bounce went to the prompt; 2026-12-28, @jeffrey: "why does it leave to prompt when i jump on the platform".)
    if (sheetOpen && ws?.readyState === WebSocket.OPEN && !locked() && !freeCursor && !typing() && !loginDialog?.open && !radial.open && !inHeadset && !player?.times &&
        !down && document.hasFocus() && !document.hidden && dock === screenAtUnlock) {
      if (!leaveScreen()) leave();
    }
  }, 100);
});
let firstLockedMove = false;
function moveWristPointer(dx, dy, width, height) {
  const gain = trackpadActive() ? TRACKPAD_GAIN : 1;
  wristCursor = {
    x: clamp(wristCursor.x + dx * gain / (width * 0.32), -1, 1),
    y: clamp(wristCursor.y - dy * gain / (height * 0.22), -1, 1),
  };
  if (reelPointer === 'mouse') reel.pointer('draw', wristCursor);
}
function clearMouseHover() {
  mouseAt = null;
}
function leaveMouseCanvas() {
  clearMouseHover();
  if (!locked() && mouseFiring && canSpray() && pointerSource==='mouse') {
    mouseFiring=false;
    chalkEdges.push(null);
  }
  pointerAt = null;
  if (pagePointerOn) tendPagePointer();
}
canvas.addEventListener('pointerleave', leaveMouseCanvas);
window.addEventListener('blur', leaveMouseCanvas);
document.addEventListener('pointerlockchange', () => { if (locked() || !appHoldsMouse) clearMouseHover(); }); // (let go by the Mac app the mouse is in the middle, said above)
document.addEventListener('mousemove', (e) => {
  if (locked() && (e.movementX || e.movementY)) useControls('mouse');
  if (e.movementX || e.movementY) inputAt = performance.now(); // (a hand on the mouse: not idle)
  if (!locked()) {
    // A free mouse: remember where it is; the aim ray goes through it.
    const r = canvas.getBoundingClientRect();
    if (watchingDeath()) {
      const point = view.wristPoint(e.clientX - r.left, e.clientY - r.top, reelPointer === 'mouse');
      if (point) { wristCursor = point; if (reelPointer === 'mouse') reel.pointer('draw', point); }
    } else if (!freeCursor && deckOut() && mouseAt) moveWristPointer(e.clientX - r.left - mouseAt.x, e.clientY - r.top - mouseAt.y, r.width, r.height);
    mouseAt = e.target === canvas ? { x: e.clientX - r.left, y: e.clientY - r.top, at: performance.now() } : null;
    if (mouseAt && dock?.way>0 && panelOf(dock.id) && !screenFingers.size) {
      const eye=view.aimOrigin(), ray=view.aimRay(mouseAt.x,mouseAt.y);
      const hit=eye && ray && panelHit(dock.face,eye,ray,Infinity);
      if (hit) dock.cursor={x:hit.x,y:hit.y};
    }
    return;
  }
  if (prompt.open) return;
  if (downed() && !deckOut()) return;
  if (performance.now() - mouseTakenAt < 120 || Math.abs(e.movementX) > 400 || Math.abs(e.movementY) > 400) return;
  // (And the first move after taking it, however late it comes: Chrome can put in it the cursor's whole way from where it last stood.)
  if (firstLockedMove && (firstLockedMove = false, Math.abs(e.movementX) > 80 || Math.abs(e.movementY) > 80)) return;
  if (deckOut()) { moveWristPointer(e.movementX, e.movementY, canvas.clientWidth, canvas.clientHeight); return; }
  // 🎯 The lens closed, the mouse turns the eye as much less as the stick does (2026-11-29: it did not, so at 2.5x a mouse was two and a half times as quick as the picture). Not at a screen gone in to, where the mouse is that screen's pointer.
  const turn = lookGain(e) / (dock ? 1 : focusZoom);
  if (player?.monowheel && (e.movementX || e.movementY)) manualOrbitUntil = performance.now() + 900;
  yaw = (yaw - e.movementX * turn + 360) % 360;
  pitch = clamp(pitch - e.movementY * turn, -85, 85);
});
// Prefer the host's device hint. Otherwise use the most recent scroll gesture.
const TRACKPAD_GAIN = 1.125;
function pointerHint() {
  const kind = window.raxPointerKind;
  return kind === 'mouse' || kind === 'trackpad' ? kind : null;
}
function trackpadActive() {
  return (pointerHint() ?? pointerKind) === 'trackpad';
}
// Pixel deltas can grow from a few pixels to a full wheel notch and
// shrink again in one swipe. Switching devices halfway reverses the cable.
const WHEEL_GAP_MS = 180, MIN_WHEEL_NOTCH_PX = 48;
let pointerKind = 'mouse', lookWas = 0, lastPixelWheel = -Infinity;
const notePointerKind = (e) => {
  const hint = pointerHint();
  if (hint) {
    pointerKind = hint;
    lastPixelWheel = -Infinity;
    return;
  }
  if (e.type !== 'wheel') {
    pointerKind = 'trackpad';
    lastPixelWheel = e.timeStamp;
    return;
  }
  if (e.deltaMode !== 0) {
    pointerKind = 'mouse';
    lastPixelWheel = -Infinity;
    return;
  }
  if (!e.deltaX && !e.deltaY) return;
  const continuing = e.timeStamp - lastPixelWheel <= WHEEL_GAP_MS;
  lastPixelWheel = e.timeStamp;
  if (continuing) return;
  const fine = !Number.isInteger(e.deltaY) || !Number.isInteger(e.deltaX)
    || (e.deltaX !== 0 && !e.shiftKey) || (e.deltaY !== 0 && Math.abs(e.deltaY) < MIN_WHEEL_NOTCH_PX);
  pointerKind = fine ? 'trackpad' : 'mouse';
};
addEventListener('wheel', notePointerKind, { passive: true, capture: true });
addEventListener('gesturestart', notePointerKind, { passive: true, capture: true });
function lookGain(e) {
  const dt = clamp(e.timeStamp - lookWas, 4, 40); lookWas = e.timeStamp;
  if (!trackpadActive()) return LOOK.mouse;
  const speed = Math.hypot(e.movementX, e.movementY) / dt; // counts a millisecond
  return TRACKPAD_GAIN * 0.14 * (1 + 0.9 * smooth(speed / 2.5));
}
if (raxDebug) window.raxPointer = () => pointerHint() ?? pointerKind;
// One step here means larger pixels, matching the AC View menu.
function changeDensity(step) {
  if (hosted) {
    view.showDensity(); // Also acknowledge reset and steps at a limit.
    toHost({ type: 'rax:sheet:density', step });
  } else {
    view.density(-step);
    sfx.shutter?.(-step);
    retunePaper(); // (the prompt over this page is drawn at it too: rax/prompt-layer.mjs)
  }
}
let retunePaper = () => {};
if (!hosted && nativePane) window.acChangeDensity = changeDensity;

// Take app shortcuts before chat, focused controls, and the movement keys.
if (hosted || nativePane) window.addEventListener('keydown', e => {
  if (!(e.ctrlKey || e.metaKey) || e.altKey || e.isComposing) return;
  const step = e.key === '=' || e.key === '+' ? 1 : e.key === '-' ? -1 : e.key === '0' ? 0 : null;
  if (step === null) return;
  e.preventDefault();
  e.stopPropagation();
  void sfx.wake();
  changeDensity(step);
}, true);

document.addEventListener('keydown', (e) => {
  if (towerKey(e)) return;
  if (player?.rcDrive && !typing() && !e.metaKey && !e.ctrlKey &&
      (['KeyB','Backspace','BrowserBack','GoBack'].includes(e.code) || e.key==='BrowserBack')) {
    e.preventDefault();
    if (!e.repeat) pressRemote('back');
    return;
  }
  const glassShortcut = view.toggleWorldGlass && e.code === 'KeyP' && e.shiftKey;
  if (!glassShortcut && titleControls() && !typing() && !e.ctrlKey && !e.metaKey && !e.altKey && e.code !== 'Escape') {
    if (!steamSwitch.hidden && e.code === 'Tab') return;
    if (!e.repeat && (!steamSwitch.hidden || attract)) {
      if (e.code === 'KeyX') steamQR = !steamQR;
      else if (e.code === 'KeyB') steamQR = false;
    }
    if ((announcement || dingPending) && !sfx.ready) void sfx.wake();
    e.preventDefault();
    return;
  }
  // Ctrl arrives before +/−/0. Don't send a duck tap or show its hint.
  if ((hosted || nativePane) && (e.key === 'Control' || ((e.ctrlKey || e.metaKey) && e.key === 'Shift'))) return;
  if (e.isTrusted && !e.repeat && CONTROL_KEYS.includes(e.code)) useControls('mouse');
  const enter = e.code === 'Enter' || e.code === 'NumpadEnter';
  // ❓ ? is the crib sheet (2026-12-06, @jeffrey: "entering '?' … could bring up a responsive cribsheet"): every key, as the wrist lists them, without going in to the wrist. Escape, spent on it, puts it away.
  if (e.key === '?' && !typing() && !e.metaKey && !e.ctrlKey && !e.altKey && !e.isComposing) { e.preventDefault(); if (!e.repeat) cribOpen = !cribOpen; return; }
  if (e.code === 'KeyK' && !puppetKey() && (towerHands() || (matSpeaker?.near(player) && bodyCameraControls())) && !cribOpen &&
      !e.shiftKey && !e.altKey && !e.ctrlKey && !e.metaKey && !e.defaultPrevented && !e.isComposing &&
      !e.target?.isContentEditable && !e.target?.matches?.('input, textarea, select')) {
    e.preventDefault();
    if (!e.repeat) toggleMatSpeaker();
    return;
  }
  const cameraKey = e.code === 'KeyK' && sheetOpen && seat >= 0 && !wristControls() && !cribOpen && !inHeadset;
  if ((cameraKey || (e.code === 'KeyM' && micAvailable())) && !typing() && !dock && !radial.open && !chalkMode &&
      !e.shiftKey && !e.altKey && !e.ctrlKey && !e.metaKey) {
    if (e.defaultPrevented || e.isComposing || e.target?.isContentEditable || e.target?.matches?.('input, textarea, select')) return;
    e.preventDefault();
    if (e.isTrusted && !e.repeat) {
      if (cameraKey) facecam.command('/facecam', true);
      else toggleMic();
    }
    return;
  }
  if (watchingDeath() && e.code === 'Space' && !typing()) {
    if (!e.repeat) reel.key(e);
    e.preventDefault(); return;
  }
  if (!typing() && !e.repeat && (enter || ['Space', 'KeyF', 'KeyE'].includes(e.code)) && downed()) { e.preventDefault(); return; }
  if (!typing() && !e.repeat && e.shiftKey && !e.metaKey && !e.ctrlKey && !e.altKey && (e.code === 'KeyV' || e.code === 'KeyM')) {
    const mode = e.code === 'KeyV' ? 'immersive-vr' : 'immersive-ar';
    if (headset.controls?.modes.includes(mode)) { e.preventDefault(); void headset.enter(mode); return; }
  }
  void sfx.wake();
  if (down && e.code !== 'Escape') {
    e.preventDefault();
    return;
  }
  if (!chat.open && !prompt.open && !radial.open && seat >= 0 && player && hasCar() && inCar(player)
    && /^(Digit|Numpad)\d$/.test(e.code) && !e.metaKey && !e.ctrlKey && !e.altKey) {
    if (!e.repeat) dial = { text: (dial.text + e.code.slice(-1)).slice(-4), at: performance.now() };
    e.preventDefault();
    return;
  }
  // 💬 Chat takes the keys while its line is open.
  if (chat.open) {
    // 🛗 In the car the line is the elevator's: a number, a handle, home, g,
    // or "take 89" to make a number yours; up and down ride one floor.
    const step = liftLine && !chat.text && !e.repeat && (e.code === 'ArrowUp' ? 'up' : e.code === 'ArrowDown' ? 'down' : null);
    if (!liftLine && !(e.isComposing || e.ctrlKey || e.metaKey || e.altKey) && scrollback.key(e.code, !!chat.text)) {
      e.preventDefault();
      return;
    }
    if (step) {
      send({ type: 'elevator', to: step });
      chat.open = false;
    } else if (enter && !e.repeat) {
      const text = chat.text.trim();
      const taking = liftLine && /^(?:take|claim)\s+#?(\d{1,6})$/i.exec(text);
      if (taking) send({ type: 'take-floor', number: Number(taking[1]) });
      else if (text && (liftLine || !mapCommand(text)) && !facecam.command(text, e.isTrusted || softSubmits.has(e)) &&
          !broadcast.command(text) && !soundCommand(text) && !episodeCommand(text) && !voiceCommand(text)) {
        const sent = liftLine ? send({ type: 'elevator', to: text.replace(/^(?:floor|go)\s+/i, '') }) : submitLine(text);
        if (sent && !liftLine && /^aesel\s+(?:codex\s+)?login$/i.test(text) && navigator.userActivation?.isActive)
          loginGesture = performance.now() + 5000;
      }
      chat.text = '';
      chat.cursor = 0;
      chat.open = false;
    } else {
      chat.key(e);
    }
    saveSay();
    if (!(e.metaKey || e.ctrlKey)) e.preventDefault();
    releaseInput();
    return;
  }
  // (Leave modified Z to the browser's undo shortcut.)
  if (e.code === 'KeyZ' && (e.metaKey || e.ctrlKey || e.altKey)) return;
  // The focused piece receives the other keys. Escape leaves and Tab opens the prompt.
  const inside = keyPanel();
  if (arcadeExitKey(inside, e)) {
    e.preventDefault();
    if (!e.repeat) leaveScreen();
    return;
  }
  if (inside?.jukebox && !customGame() && !e.metaKey && !e.ctrlKey && !e.altKey &&
      (e.code==='BracketLeft' || e.code==='BracketRight')) {
    e.preventDefault();
    if (!e.repeat) stepGame(e.code==='BracketRight' ? 1 : -1);
    return;
  }
  if (inside && !INSIDE_KEYS.has(e.code) && !e.metaKey && !e.ctrlKey) {
    e.preventDefault();
    pieceKeys.set(e.code, { panel: inside, key: e.key });
    inside.key('down', e);
    return;
  }
  if (!typing() && !e.metaKey && !e.ctrlKey && !e.altKey) {
    if (e.shiftKey && e.code === 'KeyV' && !e.repeat) {
      e.preventDefault();
      toggleEpisode();
      return;
    }
    if (showDeck.playingTape && ['Space','ArrowLeft','ArrowRight'].includes(e.code)) {
      e.preventDefault();
      if (!e.repeat) {
        if (e.code === 'Space') showDeck.pause();
        else showDeck.seek((e.code === 'ArrowRight' ? 5 : -5)*HZ);
      }
      return;
    }
  }
  if (e.code === 'KeyR' && e.shiftKey && !e.repeat && !e.metaKey && !e.ctrlKey && !e.altKey && seat >= 0 && !prompt.open && !typing()) { e.preventDefault(); void watchGame(); return; }
  if (e.code === 'KeyR' && !e.repeat && !e.metaKey && !e.ctrlKey && !e.altKey && seat >= 0 && !prompt.open && !typing() && watchTape('key')) { e.preventDefault(); return; }
  if (e.code === 'KeyT' && !e.repeat && !e.metaKey && !e.ctrlKey && !e.altKey && seat >= 0 &&
    !prompt.open && !radial.open && !chalkMode) {
    e.preventDefault();
    openSay();
    return;
  }
  // G writes a prompt. A short Y opens the same builder with the choice ring.
  if (e.code === 'KeyG' && !e.repeat && !e.metaKey && !e.ctrlKey && !e.altKey && seat >= 0 &&
    !prompt.open && !radial.open && !chalkMode && (!snapshot?.heads && !snapshot?.jungle || (player && inLab(player)))) { // (🤖 in the lab a wave outside does not stop its builders)
    e.preventDefault();
    beginBuild();
    return;
  }
  if (e.code === 'Tab') {
    e.preventDefault();
    if (!e.repeat && !prompt.open && !radial.open) {
      // ⇥ A lock is a layer over the wrist: Tab lets it go first. With a gun out Tab is the lock's own key, on and off, as the left button is the trigger and the wrist does not come up over a gun (2026-12-12, @jeffrey: "tab cancels lock … when you have a gun out you can't open wrist"). R still raises the wrist.
      if ((lockOn || clickLockMode) && !dock && !deckOut()) stopTracking();
      else if (seat >= 0 && heldKind() === 'shoot' && !deckOut() && clickTrackFree()) clickTrack();
      else toggleWristPage();
    }
    return;
  }
  if (radial.open && radial.bowl && !e.altKey && !e.ctrlKey && !e.metaKey) {
    if (['ArrowUp','ArrowDown','ArrowLeft','ArrowRight'].includes(e.code)) {
      e.preventDefault();
      const n=radial.items.length, i=radial.selected;
      radial.selected = i<0 ? (e.code==='ArrowDown'? Math.floor(n/2) : 0)
        : (i+n+(['ArrowLeft','ArrowUp'].includes(e.code)?-1:1))%n;
      sfx.ringMove(radial.selected);
      return;
    }
    if (enter && !e.repeat && radial.selected>=0) {
      e.preventDefault();
      pickRadial(radial.selected);
      return;
    }
    if (e.code==='Backspace') {
      e.preventDefault();
      if (!e.repeat) backRadial();
      return;
    }
  }
  const dollar = e.key === '$' && !prompt.open;
  if (!e.repeat && dollar) {
    e.preventDefault();
    toggleWristPage('history');
    return;
  }
  if (chalkMode && !e.repeat && enter) {
    e.preventDefault();
    submitChalk();
    return;
  }
  if (enter) {
    e.preventDefault();
    if (e.repeat) return;
    // (Enter never fires: with a gun in hand it chats as it does empty-handed. F, E and the left mouse button fire. 2026-12-06, @jeffrey: "enter to fire gun instead of chat is weird".)
    // 🖼️ Aimed at a world panel, Enter presses it.
    if (!prompt.open && !radial.open && !chalkMode && panelInReach()) return void (keyHolds = pressPanel());
    // (The build prompt open, Enter sends it.)
    if (prompt.open) { if (!submitPrompt() && prompt.text.trim()) sfx.refuse(); return; }
    if (seat < 0) return; // Looking on: Enter asks for nothing.
    // 🛗 Standing in the car, Enter asks where to.
    if (!prompt.open && hasCar() && inCar(player) && !radial.open && !chalkMode) {
      releaseInput();
      liftLine = true;
      chat.text = '';
      chat.begin();
      // Turn to the pad on the back wall: that is where the floor shows (the typed line is on the page's top line too).
      yaw = 0;
      pitch = -3;
      return;
    }
    // 💬 Anywhere else Enter opens the chat line, as T does (2026-11-29: it opened the build prompt, which is G now).
    if (!radial.open && !chalkMode) openSay();
    return;
  }
  if (room===BLACKOUT.key && e.code==='KeyL' && seat>=0 && !e.repeat && !typing() && !radial.open &&
      !e.metaKey && !e.ctrlKey && !e.altKey && !deckOut() && !dock) {
    flashlightOn=!flashlightOn;
    if (sfx.ready) sfx.ringMove(flashlightOn ? 4 : 2);
    if (!flashlightOn) {
      if (lockOn?.id?.startsWith('zombie:')) selectTarget(null);
      streakNote={text:'L  flashlight on',until:performance.now()+1800};
    }
    e.preventDefault();
    return;
  }
  if ((e.key === '/' || e.code === 'KeyO' || e.code === 'KeyF') && !e.repeat && !e.altKey && !e.metaKey &&
      !e.ctrlKey && !e.isComposing && pressWallStone()) { e.preventDefault(); return; }
  if (prompt.open && radial.open && e.key.length === 1) radial.close();
  if (prompt.key(e)) {
    if (!prompt.open) radial.close();
    if (!(e.metaKey || e.ctrlKey)) e.preventDefault();
    releaseInput();
    return;
  }
  if (glassShortcut && !typing() && !dock && !radial.open && !chalkMode &&
      !e.isComposing && !e.metaKey && !e.ctrlKey && !e.altKey) {
    e.preventDefault();
    if (!e.repeat) sfx.shutter(view.toggleWorldGlass() ? 1 : -1);
    return;
  }
  if (e.code === 'Backslash' && !e.shiftKey && !typing() && !dock && !radial.open && !chalkMode &&
      !e.isComposing && !e.metaKey && !e.ctrlKey && !e.altKey) {
    e.preventDefault();
    if (!e.repeat) sfx.shutter(view.toggleDaylight() ? 1 : -1);
    return;
  }
  // 🔲 ` in a game shows its hitboxes, whether or not the keys are engaged.
  if (scheme() && e.code === 'Backquote' && !e.repeat) {
    setDebugBoxes(!debugBoxes);
    e.preventDefault();
    return;
  }
  // 🔬 Standing alone, [ and ] make the picture chunkier or sharper (View held with the d-pad's up and down does it on a pad: up is the larger number).
  if (!hosted && !dock && !lockOn && (e.code === 'BracketLeft' || e.code === 'BracketRight') && !typing() && !e.metaKey && !e.ctrlKey) {
    changeDensity(e.code === 'BracketRight' ? -1 : 1);
    e.preventDefault();
    return;
  }
  // 🧰 ` anywhere else toggles the shared frame chart (not while typing).
  if (e.code === 'Backslash' && e.shiftKey && debugClock && statsShown && !typing() && !e.metaKey && !e.ctrlKey && !e.altKey) {
    if (!e.repeat) send({ type: 'debug-rate', rate: DEBUG_RATES[(DEBUG_RATES.indexOf(simulationRate) + 1) % DEBUG_RATES.length] });
    e.preventDefault();
    return;
  }
  if (e.code === 'Backquote' && !e.repeat && !typing()) {
    toggleStats();
    e.preventDefault();
    return;
  }
  if (!locked() && !keyboardMode && !synthetic.has(e)) {
    if ((touchHUD() && !freeCursor && !deckOut()) || !CONTROL_KEYS.includes(e.code)) return;
    keyboardMode = true;
    if (!ws || ws.readyState === WebSocket.CLOSED) connect();
    notice = '';
  }
  // (A letter is rax's too — C's lens, F, Q — and one left to the page is an error ding on every repeat in AC's Mac app.)
  if (CONTROL_KEYS.includes(e.code) || (e.key.length === 1 && !e.metaKey && !e.ctrlKey)) e.preventDefault();
  if (!e.repeat && ['KeyC','ControlLeft','ShiftLeft','ShiftRight'].includes(e.code) && !typing() && !chalkMode && !dock && player?.alive && !player.bike && !flat()) {
    // A held key (including touch Duck) takes over a latched pad crouch.
    posturePresses++;
    crouchToggled = false; sitPressAt = null; sitQueued = false;
  }
  if (e.code.startsWith('Arrow') && sightsUp() && canSpray()) {
    e.preventDefault();
    if (!e.repeat) adjustCap(Number(e.code==='ArrowUp')-Number(e.code==='ArrowDown'),
      Number(e.code==='ArrowRight')-Number(e.code==='ArrowLeft'));
    return;
  }
  if (e.code !== 'KeyZ' || !e.repeat) keys.add(e.code);
  // Keep short taps even when both edges arrive between simulation frames.
  if (!e.repeat && skating() && player.onGround && (e.code === 'KeyS' || e.code === 'KeyW') &&
      ollie.tap(e.code === 'KeyS' ? -1 : 1, performance.now())) queueJump();
  if (seat >= 0 && e.code === 'Space' && !e.repeat && !dock && !wristControls()) jumpFromFeet();
  if (guestInBowl() && e.code === 'KeyV' && !e.repeat && !e.shiftKey && !e.ctrlKey && !e.metaKey && !e.altKey) nextGuestShot();
  if (e.code === 'KeyY' && !e.repeat && !typing() && !e.metaKey && !e.ctrlKey && !e.altKey && !dock) keyY.down = keyY.pressed = true;
  // 🚁 Looking on, F fills the screen (as VIEW does on a pad) and B warps.
  if (seat < 0 && e.code === 'KeyF' && !e.repeat && !typing()) { if (dock || (focusObject && faceOf(focusObject.id))) pressLock(); else fullScreen(); }
  if (seat < 0 && e.code === 'KeyB' && !e.repeat && !typing() && !e.metaKey && !e.ctrlKey && !deckOut() && !dock) startWarp(aimedWarpPeer()); // 🌀 (as B does on a pad)
  if (seat < 0 && lockOn && e.code === 'KeyO' && !e.repeat && !typing() && !e.metaKey && !e.ctrlKey) toggleOrbit(); // 🛰️ (as A does on a pad, locked on)
  if (seat < 0 && selfMember?.canTakeBody && e.code === 'KeyQ' && !e.repeat && !typing() && !dock) takeBody();
  else if (canChooseDrone() && e.code === 'KeyQ' && !e.repeat && !typing() && !dock) takeDrone();
  // F and E interact with the wrist, a piece, or the held item. Caps Lock controls targeting.
  if (seat >= 0 && (e.code === 'KeyF' || e.code === 'KeyE') && !e.repeat) {
    if (pressRemote('drive')) { e.preventDefault(); return; }
    if (wristControls()) { if (deckOut()) pressWrist(); }
    else if (!dock && heldKind()==='saber') useQueued = true;
    else if (selectSchemeRow(schemeScreenChoice())) e.preventDefault();
    else if (dock || aimedDisplay()) pressLock();
    else if (focusObject?.wall && !holding()) openRadial(focusObject);
    else if (officeFists()) punchQueued |= 2;
    else if (canSpray()) {
      if (!firingKeys.size) chalkEdges.push(markOnBowl(sprayPointer()));
      firingKeys.add(e.code);
    } else { if (holding() || snowReady()) firingKeys.add(e.code); useQueued = true; }
  }
  // B and D-pad left share the ride action.
  if (seat >= 0 && e.code === 'KeyB' && !e.repeat && !typing() && !e.metaKey && !e.ctrlKey) bikeQueued = true;
  // Focused screens keep their own navigation. Only a combat lock cycles.
  if (lockOn && !deckOut() && !e.repeat && !typing() &&
      ['BracketLeft', 'BracketRight', 'ArrowLeft', 'ArrowRight'].includes(e.code))
    cycleLock(e.code === 'BracketRight' || e.code === 'ArrowRight' ? 1 : -1, true);
  if (seat >= 0 && (e.code === 'Delete' || e.code === 'Backspace') && !e.repeat) {
    if (!lockOn && focusObject && !focusObject.wall) { removeAimed(); return; }
  }
  // ⌫ As in any AC piece: back to the prompt with where you are typed there, to change and Enter.
  if (e.code === 'Backspace' && !e.repeat && !typing() && !dock && !lockOn && !radial.open && !chalkMode && !wristControls() &&
      !e.metaKey && !e.ctrlKey && !e.altKey) { leave(placeWords()); return; }
  if (e.code === 'KeyX' && !e.repeat && !typing() && !chalkMode) keyXPressed = true;
  if (e.code === 'KeyC' && !e.repeat && !typing() && !chalkMode && skating()) flipQueued = true;
});
document.addEventListener('keyup', (e) => {
  // ⌨️ A key the piece was given goes up in the piece (wherever the eye is by then).
  const given = pieceKeys.get(e.code);
  if (given) { pieceKeys.delete(e.code); given.panel.key('up', e); return; }
  if (e.code === 'KeyR' && wristEntry) finishWristHold(performance.now());
  if (e.code === 'KeyY' && keyY.down) { keyY.down = false; keyY.released = true; }
  keys.delete(e.code);
  if (firingKeys.delete(e.code) && !firingKeys.size && canSpray() && !mouseFiring && !chalkPointer) chalkEdges.push(null);
  // (⌘ let go: every key is let go with it. macOS sends no keyup for a key released while ⌘ is down, so a W held through ⌘+ walked on for ever.)
  if (e.code === 'MetaLeft' || e.code === 'MetaRight') { keys.clear(); firingKeys.clear(); }
  if (keyHolds && (e.code === 'Enter' || e.code === 'NumpadEnter')) { keyHolds = false; panels.release(); }
});
document.addEventListener('mousedown', (e) => {
  if (e.button===0 && locked() && pressRemote('drive')) {
    e.preventDefault();
    mouseFiring=true;
    return;
  }
  if (freeCursor) return;
  if (wristControls()) {
    if (e.button === 0 && watchingDeath()) {
      if (!locked()) {
        const r = canvas.getBoundingClientRect(), point = view.wristPoint(e.clientX-r.left, e.clientY-r.top);
        if (!point) { stowDeck(); return; }
        wristCursor = point;
      }
      reelPointer = 'mouse'; reel.pointer('touch', wristCursor);
    } else if (e.button === 0 && deckOut() && !pressWrist()) stowDeck();
    e.preventDefault();
    return;
  } // 📋 (on a wrist button it is that button) // 📟 (a click puts the deck away, and is not a shot)
  // 🖼️ A click on a world panel is that panel's (panel.mjs): down now, up on the mouse's release.
  if (locked() && e.button === 0 && panelInReach() && !radial.open && !prompt.open) {
    e.preventDefault();
    pressPanel();
    return;
  }
  if (locked() && e.button === 0 && selectSchemeRow(schemeScreenChoice())) {
    e.preventDefault();
    return;
  }
  if (locked() && e.button === 0 && pressWallStone()) { e.preventDefault(); return; }
  if (seat >= 0 && locked() && e.button === 0 && (holding() || isBowl(room))) {
    e.preventDefault();
    if (officeFists()) { punchQueued |= 2; return; }
    mouseFiring = !!holding() || snowReady();
    if (canMarkBowl()) chalkEdges.push(markOnBowl(null));
    else useQueued = true;
    return;
  }
});
document.addEventListener('mousedown', (e) => {
  if (e.button !== 1 || !(locked() || freeCursor) || wristControls() || !clickTrackFree()) return;
  e.preventDefault(); // (no autoscroll)
  if (heldKind() === 'shoot') clickTrack();
});
document.addEventListener('mouseup', (e) => {
  if (e.button === 0 && reelPointer === 'mouse') { endReelPointer(); return; }
  if (e.button === 0 && !panels.pinned) panels.release();
  if (e.button === 2) aimMouse = false;
});
document.addEventListener('mousedown', (e) => {
  if (e.button === 2 && (locked() || (e.target===canvas && canSpray()))) {
    aimMouse=true;
    capWheel=0;
  }
  // Primary and secondary can be held in either order. Pointerdown only
  // reports the first pressed mouse button, mousedown reports them both.
  if (e.button===0 && !freeCursor && !locked() && e.target===canvas && canSpray()) {
    const x=e.offsetX, y=e.offsetY;
    if (view.cornerHit(x,y) || view.linkAt(x,y) || view.pairHit(x,y) || view.chatVoxAt(x,y) ||
        view.headsetHit(x,y) || view.broadcastHit(x,y) || (micAvailable() && view.micHit(x,y)) || pressWallStone(x,y)) return;
    e.preventDefault();
    useControls('mouse');
    mouseAt={x,y,at:performance.now()};
    mouseFiring=true;
    chalkEdges.push(markOnBowl(mouseAt));
  }
});
canvas.addEventListener('contextmenu', (e) => e.preventDefault());
// 🖲️ Trackpad fingers (the AC Mac app only): each finger on the pad is a
// soft shadow at the same place in the window, the pad's edges being the
// window's. Drawn each frame: a shadow glides after its finger, swells in as
// it lands and fades after it lifts, smears along its motion with a short
// wake, and breathes in a slow violet. Multiplied into the picture, so it
// darkens the world rather than sitting on it. Only while the mouse looks
// (the pointer is held), and only shown for now.
{
  const bridge = window.webkit?.messageHandlers?.acTrackpad;
  if (bridge) {
    const shade = document.createElement('canvas');
    shade.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none;z-index:2147483000;mix-blend-mode:multiply';
    document.body.append(shade);
    const ctx = shade.getContext('2d');
    const fingers = new Map(); // id → { x, y, tx, ty, on, resting, show, wake: [] }
    let drawing = false;
    window.__acTrackpadFingers = (list) => {
      const seen = new Set();
      for (const { id, x, y, resting } of list) {
        seen.add(id);
        const f = fingers.get(id);
        if (f && f.on) Object.assign(f, { tx: x, ty: y, resting });
        else fingers.set(id, { x, y, tx: x, ty: y, on: true, resting, show: 0, wake: [] });
      }
      for (const [id, f] of fingers) if (!seen.has(id)) f.on = false;
      if (!drawing) { drawing = true; requestAnimationFrame(draw); }
    };
    function draw(time) {
      const dpr = devicePixelRatio || 1, w = innerWidth, h = innerHeight;
      if (shade.width !== Math.round(w * dpr) || shade.height !== Math.round(h * dpr)) {
        shade.width = Math.round(w * dpr);
        shade.height = Math.round(h * dpr);
      }
      ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
      ctx.clearRect(0, 0, w, h);
      const blot = (x, y, r, stretch, angle, alpha, hue) => {
        ctx.save();
        ctx.translate(x, y);
        ctx.rotate(angle);
        ctx.scale(stretch, 1 / Math.sqrt(stretch));
        const g = ctx.createRadialGradient(0, 0, 0, 0, 0, r);
        g.addColorStop(0, `hsla(${hue},45%,18%,${alpha})`);
        g.addColorStop(0.5, `hsla(${hue + 12},40%,30%,${alpha * 0.45})`);
        g.addColorStop(1, `hsla(${hue + 20},40%,40%,0)`);
        ctx.fillStyle = g;
        ctx.beginPath();
        ctx.arc(0, 0, r, 0, Math.PI * 2);
        ctx.fill();
        ctx.restore();
      };
      const looking = locked();
      for (const [id, f] of fingers) {
        const want = f.on && looking ? (f.resting ? 0.45 : 1) : 0;
        f.show += (want - f.show) * (want > f.show ? 0.25 : 0.12);
        const px = f.x, py = f.y;
        f.x += (f.tx - f.x) * 0.45;
        f.y += (f.ty - f.y) * 0.45;
        const vx = (f.x - px) * w, vy = (f.y - py) * h, speed = Math.hypot(vx, vy);
        f.wake.unshift([f.x * w, f.y * h]);
        f.wake.length = Math.min(f.wake.length, 7);
        if (!f.on && f.show < 0.01) { fingers.delete(id); continue; }
        if (f.show < 0.01) continue;
        const breathe = 1 + 0.06 * Math.sin(time / 420 + id * 1.7);
        const hue = 265 + 15 * Math.sin(time / 1300 + id);
        const r = 13 * breathe * (0.6 + 0.4 * f.show) * (f.resting ? 0.85 : 1);
        for (let i = f.wake.length - 1; i > 0; i--) {
          const [wx, wy] = f.wake[i], k = 1 - i / f.wake.length;
          blot(wx, wy, r * (0.5 + 0.4 * k), 1, 0, 0.16 * f.show * k, hue);
        }
        blot(f.x * w, f.y * h, r, 1 + Math.min(1.2, speed / 30), Math.atan2(vy, vx), 0.42 * f.show, hue);
      }
      if (fingers.size) requestAnimationFrame(draw);
      else { drawing = false; ctx.clearRect(0, 0, w, h); }
    }
    bridge.postMessage({ on: true });
  }
}
// 🎥 In third person the wheel (or two fingers on a trackpad) moves the camera
// in and out along its boom: up is closer. The distance is kept for next time.
const BOOM_MIN = 1.5, BOOM_MAX = 14, BOOM_NEAR = 0.45; // (BOOM_NEAR: the nearest a scroll brings it, just behind the head: a pad's steps and what is kept for next time stop at BOOM_MIN)
let boomLength = POVKITE.near;
// 🎮 L3 held, the right stick moves the third-person camera in and out (up is closer);
// L3 clicked alone steps it out through these distances and round again.
const BOOM_STEPS = [2, 4, 7, 11];
let boomSticked = false; // a camera drag consumes the click on release
let stickEyeUntil = 0, stickOwnsAim = false;
function bodyCameraControls() {
  return seat >= 0 && player?.alive && sheetOpen && !down && !away && !resting && !document.hidden &&
    !typing() && !radial.open && !chalkMode && !wristControls() && !dock && !replay && !fixedCamera() && !inHeadset;
}
// Signed wheel distance, in CSS pixels. The boom, wrist flight and lens share
// their endpoints, so a wheel event can spend its remainder across either join.
const WRIST_SCROLL = 120 / .33, ADS_SCROLL = 1 / .0045, BOOM_SCROLL = 250;
// 🖱️ A notched wheel sends its whole step in one event, and the step is 48, 53, 100 or 120 pixels by browser and system, so the lens, the wrist and the launch jumped by thirds where two fingers on a trackpad glide (2026-12-12, @jeffrey: "too skippy and doesnt show all the steps nicely"). A notch is one size here whatever the hardware (three close the lens), and it is owed, not spent: focusStep pays it out over the next frames.
const WHEEL_NOTCH = ADS_SCROLL / 3, WHEEL_EASE = 12, WHEEL_CREEP = 120; // (pixels a notch; the share of what is owed paid a second; the least paid a second, so the end of it arrives)
let wheelOwed = 0, wheelOwedCamera = null, wheelOwedToEye = false; // (`wheelOwedCamera`: the scroll camera it is owed to: taken away by a key, a stick or a lock, the rest is dropped; `wheelOwedToEye`: what is owed ends in the eye, exactly)
// Where on the scroll's one line the camera is: the lens closed is +ADS_SCROLL, the eye 0, the device out -WRIST_SCROLL, and the boom beyond.
function bodyCameraPosition() {
  if (wheelCamera) return wheelCamera.position;
  const out = view.deviceProgress();
  const boom = out === 1 && third ? BOOM_SCROLL * Math.log(Math.max(1, boomLength / BOOM_NEAR)) : 0;
  return out ? -out * WRIST_SCROLL - boom : (focusZoom - 1) / (MAX_FOCUS_ZOOM - 1) * ADS_SCROLL;
}
function wheelNotches(e, pixels) {
  if (e.ctrlKey || (e.deltaMode === 0 && (trackpadActive() || Math.abs(pixels) < MIN_WHEEL_NOTCH_PX))) return 0;
  return Math.sign(pixels) * clamp(Math.round(Math.abs(pixels) / 100), 1, 4);
}
function oweBodyCamera(notches) {
  if (wheelOwedCamera !== wheelCamera || wheelOwed * notches < 0) wheelOwed = 0; // (turned back, what was still to come is let go)
  // 👁️ The eye is a stop no click goes past (2026-12-12, @jeffrey: "one click always hits at 0"): a click that would cross it, from the lens or from the wrist, ends in it, and the next one goes on from there.
  const at = bodyCameraPosition(), from = at + wheelOwed, to = from + notches * WHEEL_NOTCH;
  wheelOwedToEye = Math.abs(from) > .5 && from * to <= 0 || Math.abs(to) < .5;
  wheelOwed = wheelOwedToEye ? -at : to - at;
  wheelOwedCamera = wheelCamera;
  // 🎚️ Each notch of the wrist's travel sings its note (drone-sfx.mjs NOTCHES): the first four out, and the same four home.
  const notchOf = p => clamp(Math.round(-p / WHEEL_NOTCH), 0, 5), a = notchOf(from), b = notchOf(wheelOwedToEye ? 0 : to);
  for (let k = a + 1; k <= Math.min(b, 4); k++) sfx.wristNotch(k - 1, false, view.deviceAt?.());
  for (let k = Math.min(a - 1, 4); k >= Math.max(b, 1); k--) sfx.wristNotch(4 - k, true, view.deviceAt?.());
}
function payBodyCamera(elapsed) {
  if (!wheelOwed) return;
  if (wheelOwedCamera !== wheelCamera || launchingDrone || !canLaunchFromWrist() || typing()) { wheelOwed = 0; return; }
  const left = Math.abs(wheelOwed), dt = Math.min(.1, elapsed);
  const last = left < .5;
  const pay = last ? (wheelOwedToEye ? -bodyCameraPosition() : wheelOwed) : Math.sign(wheelOwed) * Math.min(left, Math.max(left * (1 - Math.exp(-dt * WHEEL_EASE)), WHEEL_CREEP * dt));
  wheelOwed = last ? 0 : wheelOwed - pay;
  if (pay) scrollBodyCamera(pay);
  if (last && wheelOwedToEye && wheelCamera) { wheelCamera.position = 0; wheelCamera.settleTo = null; wheelZoom = 0; eyeClick(performance.now()); } // (in the eye to the pixel, with its click)
  wheelOwedCamera = wheelCamera;
}
function scrollBodyCamera(delta) {
  if (!Number.isFinite(delta) || !delta) return;
  if (!wheelCamera) {
    const out = view.deviceProgress();
    const boom = out === 1 && third ? BOOM_SCROLL * Math.log(Math.max(1, boomLength / BOOM_NEAR)) : 0;
    const position = out ? -out * WRIST_SCROLL - boom : (focusZoom - 1) / (MAX_FOCUS_ZOOM - 1) * ADS_SCROLL;
    releaseAim();
    wheelCamera = { position, lift: out, at: 0 };
  }
  const outer = -WRIST_SCROLL - BOOM_SCROLL * Math.log(BOOM_MAX / BOOM_NEAR);
  const position = clamp(wheelCamera.position + delta, outer, ADS_SCROLL);
  const now = performance.now(), dockSpan = WRIST_SCROLL * DEVICE.bare;
  const before = clamp(-wheelCamera.position/dockSpan, 0, 1), after = clamp(-position/dockSpan, 0, 1);
  if (after !== before) {
    const elapsed = clamp((now - (wheelCamera.at || now-32))/1000, .012, .10);
    sfx.dockScrub(after, (after-before)/elapsed);
  }
  // 🎣 Past the wrist the wheel pays the cable out and reels it in, a note a notch (2026-12-12, @jeffrey: "can the zooming out and in wheel with cable retracting in and out / be arpeggiated?"): where it arrives is the lowest, and each notch further out the next of the chord, so out climbs and in comes down.
  const cableOf = p => Math.round(-p / WHEEL_NOTCH) - 5, was = cableOf(wheelCamera.position), is = cableOf(position);
  for (let n = was; n !== is;) { n += Math.sign(is - was); if (n >= 0) sfx.cable(n, is > was); }
  wheelCamera.position = position;
  // Release at the first-person notch to center the lens. At the balance
  // point let momentum finish the trip. Every other partial pose can idle.
  const halfway = Math.abs(position / WRIST_SCROLL + .5) <= .035;
  wheelCamera.settleTo = halfway ? (delta < 0 ? -WRIST_SCROLL : 0) : position !== 0 && Math.abs(position) <= 20 ? 0 : null;
  wheelCamera.at = performance.now();
  wheelCamera.lift = clamp(-position / WRIST_SCROLL, 0, 1);
  wheelZoom = clamp(position / ADS_SCROLL, 0, 1);
  third = wheelCamera.lift > DEVICE.eye;
  if (position < 0) {
    const boom = BOOM_NEAR * Math.exp(Math.max(0, -position - WRIST_SCROLL) / BOOM_SCROLL);
    if (boom !== boomLength) { boomLength = boom; keepBoom(); }
  }
}
function eyeClick(at) {
  wheelZoom = wheelPast = 0;
  wheelClickAt = at;
  sfx.ringMove(0);
}
function stickCameraZoom(axis, dt, at, gun) {
  wheelCamera = null;
  if (at < stickEyeUntil) return;
  const near = hasPovkite() ? POVKITE.near : BOOM_NEAR;
  if (third) {
    const next = clamp(boomLength * Math.exp(axis * 2.6 * dt), near, BOOM_MAX);
    if (next !== boomLength) { boomLength = next; keepBoom(); }
    if (axis < 0 && next <= near + .001) {
      chooseThird(false);
      boomLength = BOOM_MIN;
      eyeClick(at);
      stickEyeUntil = at + 140;
    }
  } else if ((hasWrist() || hasPovkite()) && axis > 0 && wheelZoom === 0) {
    chooseThird(true);
    boomLength = near;
    keepBoom();
  } else if (gun || (axis > 0 && wheelZoom > 0)) {
    const was = wheelZoom;
    wheelZoom = clamp(was - axis * 1.55 * dt, 0, 1);
    stickOwnsAim = wheelZoom > 0;
    if (was > 0 && wheelZoom === 0) { eyeClick(at); stickEyeUntil = at + 140; }
  }
}
// 🎠 …and left and right swing the camera round the body, which keeps facing where it faced: a free look. Let go of L3 and the camera comes back behind.
let lastSkateHeading = null;
let skateOrbitX = 0, skateOrbitY = 0, manualOrbitUntil = 0, landingFollowUntil = 0;
let boomOrbit = 0; // degrees round the body from straight behind
const keepBoom = () => {
  clearTimeout(boomSaveTimer);
  boomSaveTimer = setTimeout(() => { try { localStorage.setItem('rax-boom', boomLength.toFixed(2)); } catch {} }, 400);
};
// 🤏 Two camera fingers pinched move the third-person camera along its boom, as the wheel does: apart is closer, and closer than BOOM_NEAR is the eye itself; together from the eye steps back out behind the body. `amount`: the log of how much further apart the fingers went.
// (A pinch that crosses between the eye and behind is caught there until its fingers lift, as a scroll is: the rest of it does not go on to close the lens or pull the camera out.)
let pinchCaught = false;
function pinchBoom(amount) {
  wheelCamera = null;
  stickOwnsAim = false;
  if (!bodyCameraControls() || pinchCaught) return;
  const kite = hasPovkite();
  if (!third) {
    if (amount < 0) {
      if (wheelZoom > 0) { wheelZoom = clamp(wheelZoom + amount * 1.2, 0, 1); return; } // (a closed lens opens first)
      if (!hasWrist() && !kite) return;
      chooseThird(true); boomLength = kite ? POVKITE.near : BOOM_MIN; keepBoom(); sfx.ringMove(0); pinchCaught = true;
    } else wheelZoom = clamp(wheelZoom + amount * 1.2, 0, 1); // (pinched apart in the eye: the lens closes, as a scroll does)
    return;
  }
  const near = kite ? POVKITE.near : BOOM_NEAR;
  boomLength = clamp(boomLength * Math.exp(-amount * 2.2), near, BOOM_MAX);
  if (amount > 0 && boomLength <= near + 0.001) { chooseThird(false); boomLength = BOOM_MIN; sfx.ringMove(0); pinchCaught = true; }
  keepBoom();
}
const trainingSettings = { weapon: 'SMG', goal: 3 };
function wristCanTrain() {
  return !focusedBowl() && selfMember?.signedIn && room === STAGE && seat >= 0 && player?.alive &&
    ['practice', TRAINING].includes(snapshot?.stageScheme) && stoneEnabled(liveBowl()?.bowlScheme, TRAINING);
}
let cameraHeldAt = null, cameraAdjusted = false;
const keyY = { down: false, pressed: false, released: false }; // 🅨 (Y on the keys is Y on the pad: tap for a vehicle, held for the drone)
// ⏳ A button that does its thing only when held shows how far along the hold is, and sounds it: a meter under the crosshair that fills, a note that climbs as it does, and a pick when it is done. `holdOn(label, since, ms)` is asked each frame the button is down; nothing asked, the meter is gone.
// 🪑 In a headset: the room on a table (immersive.mjs tableEye), or null for life size. B or Y on a controller, or a poke at the wrist slate, changes it.
let xrTable = null, slateArmed = true;
// 🧭 Where a poke goes next. The stops in turn: full size where you are, the room on a table, and (looking on, with no body of your own to move) beside each body in the room, a step and a half behind it at its eye's height. So a headset with hands only is not left in the middle of the room.
let xrStop = 0;
function xrStops() {
  // (🧍 The third: in your own body, its hands yours. Offered when this handle has a body to be in.)
  const stops = [{ label: 'full size' }, { label: 'on a table', table: true }, ...(selfMember?.handle ? [{ label: 'in your body', own: true }] : [])];
  if (seat < 0) (snapshot?.players || []).forEach((p, i) => {
    if (!p || p.alive === false) return;
    const m = members.find((x) => x.seat === i);
    stops.push({ label: `to ${m?.handle ? `@${m.handle}` : m?.name || `player ${i + 1}`}`.slice(0, 22), body: i });
  });
  return stops;
}
// ✋ Everyone's hands: this headset's are told to the room, and the room's are drawn here (by the id of the screen they are on; gone when not heard of for a moment).
const farHands = new Map();
let handsSaidAt = 0;
function tellHands(xr, now) {
  if (now - handsSaidAt < 11) return; // (every frame the headset draws, up to ninety a second: hands are watched as closely as anything in the room)
  const body = seat >= 0 ? player : freecam;
  if (!body) return;
  const eye = xrTable ? tableEye(xrTable, xr.offset) : { x: body.x + xr.offset[0], y: body.y + xr.offset[1] + (seat >= 0 ? liftAt(now) : 0), z: body.z + xr.offset[2] };
  const k = xrTable ? 1 / xrTable.scale : 1, hands = handsPacked(xr, eye, k);
  handsSaidAt = now;
  // (👻 The head goes with them, hands seen or not: a ghost is a head and two hands. In the body the body is the head.)
  if (send({ type: 'hands', hands, ...(seat < 0 && !(xr.rideSeat >= 0) ? { head: headPacked(eye, xr.forward, k) } : {}), ...(xr.rideSeat >= 0 ? { ride: xr.rideSeat } : seat >= 0 ? { ride: seat } : {}) })) handsSent++;
}
// 👻 A headset is its own kind in the room: not a body and not a drone, a pair of hands (a god's, when the room is on its table). It gives its handle's body up as it goes in, never takes one while it is in, and says no eye for the room to draw a drone at.
let handsSent = 0, ghostAskedAt = -Infinity, inHeadset = false;
function stepGhost(xr, now) {
  xr.handsSent = handsSent;
  if (!xrBody && hasWrist() && selfMember?.handle && now - ghostAskedAt > 1500) { ghostAskedAt = now; send({ type: 'take-drone' }); }
}
// ✊ Two fists hold the world (immersive.mjs grabStep): what they held as they closed, or null.
let xrRide0 = [0, 0, 0]; // (where the head was as it got in: from there it leans about in the body's own head)
// 👆 A body tapped twice with an index finger (immersive.mjs tapStep): your own, and you are in it (the stop `in your body`); another's, and you are stood just behind it at its eye's height, life size. Reached in the room at any size: on the table a fingertip is as big as a head, and the bodies are easy to touch.
const xrTaps = {};
function stepXRTap(xr, now) {
  if (seat >= 0 && !xrBody) return;
  const k = xrTable ? 1 / xrTable.scale : 1;
  const base = seat >= 0 ? player : freecam;
  if (!base || !snapshot) return;
  const eye = xrTable ? tableEye(xrTable, xr.offset) : { x: base.x + xr.offset[0], y: base.y + xr.offset[1], z: base.z + xr.offset[2] };
  const reach = 0.45 + 0.03 * k, touching = {};
  for (const hand of xr.hands) {
    const tip = hand.fingers?.[1]?.at(-1);
    if (!tip) continue;
    const at = { x: eye.x + tip.x * k, y: eye.y + tip.y * k, z: eye.z + tip.z * k };
    touching[hand.side] = (snapshot.players || []).findIndex((p, i) => p && p.alive !== false && i !== (xr.rideSeat ?? -1) && i !== seat &&
      Math.abs(at.x - p.x) < reach && Math.abs(at.z - p.z) < reach && at.y > p.y - 1.9 - 0.02 * k && at.y < p.y + 0.5 + 0.03 * k);
  }
  const { tap, double } = tapStep(xrTaps, touching, now);
  if (tap >= 0) sfx.ringMove(5);
  if (double < 0) return;
  const mine = double === ownBodySeat(), p = snapshot.players[double], stops = xrStops();
  xrTable = null; xrGrab = null;
  if (mine) { xrBody = true; xrRide0 = [...xr.offset]; xrStop = Math.max(0, stops.findIndex((s) => s.own)); }
  else {
    xrBody = false;
    const back = direction(p.yaw);
    freecam = { ...freecam, x: p.x - back.x * 1.5 - xr.offset[0], y: p.y - xr.offset[1], z: p.z - back.z * 1.5 - xr.offset[2], vx: 0, vy: 0, vz: 0 };
    inputAt = flownAt = performance.now();
    xrStop = Math.max(0, stops.findIndex((s) => s.body === double));
  }
  xr.table = null;
  sfx.ringPick(mine ? 7 : 3);
}
// 🧍 Riding: each frame the eye is put at its own body's eye, wherever the other screen's controller has taken it.
function stepXRRide(xr, now) {
  xr.rideSeat = -1;
  if (!xrBody || seat >= 0 || !snapshot) return;
  const i = ownBodySeat(), p = i >= 0 ? shownBody(i, playback.tick ?? snapshot.tick, now).p : null;
  if (!p?.alive) return;
  xr.rideSeat = i;
  freecam = { ...freecam, x: p.x - xrRide0[0], y: p.y - xrRide0[1], z: p.z - xrRide0[2], vx: 0, vy: 0, vz: 0 };
  inputAt = flownAt = performance.now();
}
let xrGrab = null, xrBody = false; // (xrBody: the stop `in your body`: the headset holds its handle's body, and its right hand is the body's)
const fistWas = { left: false, right: false };
function stepXRGrab(xr) {
  const fists = ['left', 'right'].map((side) => fistOf(xr.hands.find((h) => h.side === side)));
  // ✊ Each hand says so as it closes and as it opens, in its own ear.
  ['left', 'right'].forEach((side, i) => { if (!!fists[i] !== fistWas[side]) { fistWas[side] = !!fists[i]; sfx.fist(side, !!fists[i]); } });
  if (xrBody) { xrGrab = null; return; } // (in the body the hands hold what the body holds, not the world)
  if (!fists[0] || !fists[1]) { if (xrGrab) sfx.ringBack(); xrGrab = null; return; }
  const [q1, q2] = fists.map((f) => [xr.offset[0] + f.x, xr.offset[1] + f.y, xr.offset[2] + f.z]);
  if (!xrGrab) {
    // (Held at life size, the room is first a table of its own size where it already is: the eye's own place taken off.)
    xrTable ||= { scale: 1, rot: 0, pivot: { x: 0, y: 0, z: 0 }, at: [-freecam.x, -freecam.y, -freecam.z] };
    xrGrab = grabStart(xrTable, q1, q2);
    sfx.hold();
    return;
  }
  xrTable = grabStep(xrTable, xrGrab, q1, q2);
}
function stepXRView(xr) {
  stepXRGrab(xr);
  if (seat < 0 || hasWrist()) stepXRStops(xr);
  // (Last: the stops above read the headset as it is; from here on it is turned as the room is.)
  turnHeadset(xr, xrTable?.rot || 0);
  xr.grabbing = !!xrGrab;
}
function stepXRStops(xr) {
  const wrist = wristOf(xr), tip = pokerOf(xr);
  const far = wrist && tip ? Math.hypot(tip.x - wrist.x, tip.y - wrist.y - SLATE_LIFT, tip.z - wrist.z) : Infinity;
  const poke = slateArmed && far < SLATE_REACH && !xrGrab;
  if (far < SLATE_REACH) slateArmed = false; else if (far > SLATE_REACH + 0.04) slateArmed = true; // (one poke, one change: the tip comes away before it counts again)
  const stops = xrStops();
  if (xr.viewPress || poke) {
    xrStop = (xrStop + 1) % stops.length;
    const stop = stops[xrStop], at = Number.isInteger(stop.body) ? snapshot?.players?.[stop.body] : null;
    // 🧍 Into the body, or out of it to a ghost again (stepGhost gives the body up).
    // (A body that walks on another screen stays that screen's: its controller goes on moving it, and the headset rides in its head. Only a handle with no body anywhere is given one here.)
    xrBody = !!stop.own;
    xrRide0 = [...xr.offset];
    if (xrBody && seat < 0 && ownBodySeat() < 0) { send({ type: 'take-body' }); }
    if (!stop.table) xrTable = null;
    if (at) {
      // (The head's own offset is taken off, so the eye itself is where it is meant to be.)
      const back = direction(at.yaw);
      freecam = { ...freecam, x: at.x - back.x * 1.5 - xr.offset[0], y: at.y - xr.offset[1], z: at.z - back.z * 1.5 - xr.offset[2], vx: 0, vy: 0, vz: 0 };
      inputAt = flownAt = performance.now(); // (in hand: not left to the idle tour, nor taken off after its own body)
    }
    if (stop.table) {
      // The room's floor, its middle an arm's reach before the head and just under the eye, eighty centimetres across: looked across, at the bodies' own height, not down on from above (it was under the chest, 45 cm down, until 2026-11-27).
      const flat = Math.hypot(xr.forward[0], xr.forward[2]) || 1;
      xrTable = { scale: 0.4 / half(), pivot: { x: 0, y: 0, z: 0 },
        at: [xr.offset[0] + (xr.forward[0] / flat) * 0.6, xr.offset[1] - 0.12, xr.offset[2] + (xr.forward[2] / flat) * 0.6] };
    }
    sfx.ringPick(xrTable ? 4 : 0);
  }
  xr.table = xrTable;
  xr.nextView = stops[(Math.min(xrStop, stops.length - 1) + 1) % stops.length].label; // (the slate's foot says it: view.mjs)
}
let windAt = 0, windYaw = 0, windPitch = 0, windTurn = 0; // 🌬️ (the head's turning, lately, for the air's sound)
addEventListener('mouseup', (e) => {
  if (e.button !== 0) return;
  if (mouseFiring && canMarkBowl()) chalkEdges.push(null);
  mouseFiring = false;
});
addEventListener('blur', () => { keyY.down = keyY.pressed = keyY.released = false; keyXPressed = false; keys.delete('KeyX'); wristEntry = null; firingKeys.clear(); mouseFiring = aimMouse = false; });
let phonesEars = null, wristBlare = null;
let heardShotAt = -Infinity, heardRun = 0, heardShots = []; // 🔊 (own shots already heard here, waiting for the room's word of them)
let mouseFiring = false, lastShotAt = -Infinity; // (for the gun's picture on the keys and mouse: whether the button is down, and when this page last fired)
let safetyAt = -Infinity, safetyHeld = false;
function safetyClick(now) {
  if (now - safetyAt < 140) return;
  safetyAt = now;
  sfx.safetyClick();
}
let nadeGrip = null;
let rtArmed = true, rtFiredAt = -Infinity, rtCurve = [];
let shotFlashes = [], ownShotAt = -Infinity; // 💥 the shots of the last moments, to be seen at the screen's edges: { at, own, x, y, z, scatter, auto }
// 🎚️ How the trigger was pulled for the shot now going, where a trigger has a travel (2026-11-29, @jeffrey: "can the pressure curve of the shooting of the guns affect the envelope / adsr of the shot … lovely dynamics on shots from all the guns"). `speed`: 1 for a snatch (the pressure up from nothing in a couple of frames), 0 for a squeeze of a third of a second or more; held down, as an SMG's is, it is how hard it is held. `press`: how far past its break the trigger is. Null where there is no travel (a click, a key): the shot is then as it is made.
function shotDynamics() {
  if (!controller.id || rtCurve.length < 2) return null;
  let rise = 0;
  for (let i = rtCurve.length - 1; i >= 0 && rtCurve[i] > 0.06; i--) rise++;
  const now = rtCurve.at(-1), press = Math.max(0, Math.min(1, (now - TRIGGER_BREAK) / (1 - TRIGGER_BREAK)));
  return { speed: Math.max(press, Math.max(0, Math.min(1, 1 - (rise - 2) / 20))), press };
}
// 🫳 A click or a key has no travel, but the gun's picture shows one all the same (2026-11-29, @jeffrey: "even when tap firing can we show the pressure curve … sawtooth"): each shot is drawn as a tooth, straight up to the full and down again over a fifth of a second, so the line is there to be seen and a pad's squeeze is known to exist.
let clickCurve = [];
const clickTooth = (now) => { clickCurve.push(Math.max(0, 1 - (now - lastShotAt) / 200)); if (clickCurve.length > 64) clickCurve.shift(); return clickCurve; };
// Recorded seconds on either side of a death.
const REPLAY_BACK = 2.6, REPLAY_ON = 1.5;
let replayPass = null, replayHeard = null; // (the pass now showing and its speed; the sounds already replayed in it)
let replayLog = [], replay = null, stains = [], waveScore = null;
// (A body in the replay is shown on its own steps, as it is live: the room takes a body's moves in bursts, several in one tick and none in the next, so by the room's ticks it stands and jumps, and a fall, a metre a tick, was seen to skip. Counted back from the step it died on, one step a tick, it goes as it went.)
function replayBody(i, again, tape = replay) {
  let end = null;
  const log = tape.log;
  if (tape.whole) return interpolate(log, again, i);
  for (let k = log.length - 1; k >= 0; k--) if (log[k].tick <= tape.tick) { end = log[k]; break; }
  const last = end?.moves?.[i];
  return Number.isFinite(last) ? interpolate(log, last + (again - tape.tick), i, 0, true, true) : interpolate(log, again, i, 0, false, true);
}
// Raising the wrist brings the display into the forward view. The world keeps
// running while its face shows the front camera, menus or a recorded tape.
let lastTape = null, wristOut = false, wristEntry = null;
// 🖱️ With the wrist up the mouse and the right stick are its pointer, not the eye (2026-11-29, @jeffrey: "when using r to check screen shouldnt there be a mouse cursor … the stick / mouse becomes software cursor"). Where it is on the face, -1 to 1 each way across the face as it is seen (x right, y up); it comes back to the middle each time the wrist comes up.
let wristCursor = { x: 0, y: 0 }, wristCursorFor = false;
// 📋 The wrist's menu: what its buttons are now. Up with a tape kept (a death's, after standing again), its replay and the last whole game; with none, the game; while one plays, a way back to the menu.
// 📑 They are tabs (2026-11-29, @jeffrey: "the scores etc can all be tabs after respawn, which can start in that screen"): replay (the death's tape, played when pressed again), scores (the room's kills and deaths, on the face) and game (the room's last whole game). Standing again after a death, the wrist comes up by itself on replay.
let wristTab = 'xyz', wristPage = 0;
// 📋 Everyone who has been in rax, as the server keeps them (scores.mjs): asked for when the scores tab opens, and again every few seconds while it is open.
let scoreRoster = null, scoresAskedAt = -Infinity;
let trickEnd = null; // 🏅 your last finished run of bounces or flips, and its place (trick-calls.mjs)
// 🔎 Who the bodies here are (scores.mjs statsOf), asked for while the lens is closed and somebody else is in the room.
let seatStats = new Map(), statsAskedAt = -Infinity;
const askStats = (now = performance.now()) => { if (focusZoom > 1.25 && members.length > 1 && now - statsAskedAt >= 2000) { statsAskedAt = now; send({ type: 'stats' }); } return seatStats; };
const askScores = (now = performance.now()) => { if (now - scoresAskedAt >= 5000) { scoresAskedAt = now; send({ type: 'scores' }); } };
const pendingDeaths = new Set();
const reel = wristVideo(sfx);
const watchingDeath = () => !!replay?.held && !replay.whole;
let reelPointer = null;
function endReelPointer(name = 'lift') {
  if (reelPointer === null) return;
  reelPointer = null;
  reel.pointer(name, wristCursor);
}
async function saveReelTape(tape) {
  if (!accountExpected() || tape.saving || tape.posted) return;
  tape.saving = true;
  tape.postError = null;
  try {
    tape.file ||= await prepareDeathTape(tape, HZ, (tick, draw) => {
      const live = wornTape(tick, tape, null)?.live;
      if (!live?.shot && !live?.me) throw Error('Replay camera unavailable');
      return view.exportTapeScene(live, draw);
    }, bootRevision);
    const token = await accountToken();
    tape.posted = await postTape(tape, { token, seconds: tape.cuts.reduce((n, c) => n + (c.end - c.start) / HZ / c.rate, 0) });
    tape.file = null;
  } catch (error) {
    tape.postError = error.message || 'Could not post tape';
    console.warn('Rax replay upload:', tape.postError);
  } finally { tape.saving = false; }
}
// 💬 RAX RADIO's DJ lines, as subtitles (server.mjs listenToCaptions): followed only while that station is heard, from the tower or the wrist, each line shown from when the audio it came beside plays.
// 🇩🇰 r8Dio's talk comes the same way, in English (server.mjs translateSlice), about twelve seconds behind the voice.
const captionedStations = { ac: 'rax-radio', r8dio: 'r8dio' };
// They are followed only while the radio face can be read: the wrist raised on its radio tab (2026-12-06, @jeffrey: "pause the
// caption rendering when screen is not readable"), and for eight seconds after, so a glance away does not start them over. r8Dio is translated only while followed.
let captionSource = null, captionCues = [], captionFor = null, captionReadAt = -Infinity;
function tendCaptions() {
  const now = performance.now();
  if (deckOut() && wristTab === 'radio') captionReadAt = now;
  const heard = now - captionReadAt < 8000 ? captionedStations[radioPreview(sfx.radios, radioChannel, towerChannel)?.channel?.id] || null : null;
  if (heard !== captionFor && captionSource) {
    captionSource.close();
    captionSource = null;
    captionCues = [];
  }
  captionFor = heard;
  if (heard && !captionSource) {
    captionSource = new EventSource(new URL('./radio-captions/' + heard, import.meta.url));
    captionSource.onmessage = (e) => {
      try {
        const cue = JSON.parse(e.data);
        if (typeof cue.text === 'string' && Number.isFinite(cue.utc) && Number.isFinite(cue.ms)) captionCues = [...captionCues.slice(-23), cue].sort((a, b) => a.utc - b.utc);
      } catch {}
    };
  }
}
// Keep the tuned station's metadata across audio gaps. Only one request for
// the current tuning may publish a result, even after switching away and back.
let nowPlaying = null, nowAskedAt = -Infinity, nowFor = null, nowRequest = null;
function tendNowPlaying(channel) {
  const key = channel?.id === 'ac' ? 'rax-radio' : channel?.id;
  if (nowFor !== key) {
    nowRequest?.abort();
    nowRequest = null;
    nowPlaying = null;
    nowAskedAt = -Infinity;
    nowFor = key;
  }
  const now = performance.now();
  if (!key || nowRequest || now - nowAskedAt < 6000) return;
  nowAskedAt = now;
  const request = nowRequest = new AbortController();
  const timeout = setTimeout(() => request.abort(), 8000);
  fetch(new URL('./radio-now/' + key, import.meta.url), { signal: request.signal, cache: 'no-store' })
    .then(async res => {
      if (!res.ok) return;
      const track = await res.json();
      if (nowRequest !== request || request.signal.aborted) return;
      if (!nowPlaying || (track.title || '') !== nowPlaying.title || (track.artist || '') !== nowPlaying.artist)
        nowPlaying = { station: key, title: track.title || '', artist: track.artist || '', at: performance.now() };
    }).catch(() => {}).finally(() => {
      clearTimeout(timeout);
      if (nowRequest === request) nowRequest = null;
    });
}
function subtitleNow() {
  if (!captionSource) return null;
  const now = roomUTC();
  for (let i = captionCues.length - 1; i >= 0; i--) {
    const c = captionCues[i];
    if (c.utc <= now) return now < c.utc + c.ms ? c.text : null;
  }
  return null;
}
let radioChannel = null, wristVolume = radioVolume('wrist');
try { radioChannel = wristStations.find(s => s.id === localStorage.getItem('rax:wrist-radio')) || null; } catch {}
function wristButtons() {
  if (!deckOut()) return [];
  if (watchingDeath()) return [];
  if (replay?.held) return [
    ...(!replay.whole && replay.cuts?.length ? [{ id: 'download', label: replay.saving ? 'saving tape...' : replay.posted ? `!${replay.posted.code}` : 'save tape' }] : []),
    { id: 'back', label: replay.whole ? 'wrist menu' : 'back to play' }
  ];
  return wristCanTrain() ? [...wristApps, {id:'train', label:'Train'}] : wristApps;
}
// 🧩 The menu is a piece of its own, painted on the wrist's face (wrist.mjs wristPiece; 2026-11-29, @jeffrey: "the wrist can run an ac piece dedicated for the in wrist menus"). The page tells it what to show and hears its presses (wristAction); the view paints it on the face's grid.
let wristPresses = 0, wornMenuAt = -Infinity;
const wristMenuPiece = wristPiece({ hover: slot => sfx.ringMove(slot), press: (id) => { wristPresses++; wristAction(id); } });
wristMenuPiece.boot();
// What it shows now, and where the pointer is on it. → the piece, for the view
function hudPosition(p, lift = 0, sky = plazaFrom()) {
  if (!p) return null;
  const cube = cubeFromKey(room), mid = cube && cubeMiddle(cube), scale = cube ? PER ** cube.level : 1;
  return { x:p.x*scale + (mid?.x ?? -(sky?.dx || 0)), y:(p.y+lift)*scale + (mid?.y ?? -(sky?.dy || 0)), z:p.z*scale + (mid?.z ?? -(sky?.dz || 0)) };
}
// 📍 And back: a place as the corner says it, in this room's own metres.
function roomPoint(at) {
  const zero = hudPosition({ x: 0, y: 0, z: 0 }), scale = hudPosition({ x: 1, y: 0, z: 0 }).x - zero.x;
  return { x: (at.x - zero.x) / scale, y: (at.y - zero.y) / scale, z: (at.z - zero.z) / scale };
}
// The place as the prompt reads it (lib/rax-address.mjs): a bare point is in the bowl, any other room is named.
function placeWords() {
  const at = hudPosition(seat >= 0 ? player : freecam);
  if (!at) return null;
  return (room === STAGE ? '' : room + ' @ ') + [at.x, at.y, at.z].map(v => v.toFixed(1)).join(',');
}
// A place typed at the prompt: your body goes there if it is in that room, or else you look on from there.
function visitPoint({ room: to, point }) {
  roamed = true;
  if (placeFor(to) === room && seat >= 0 && !selfMember?.trial && ws?.readyState === WebSocket.OPEN && !ws.left) {
    send({ type: 'teleport', in: room, point: roomPoint(point) });
    return;
  }
  addressVisit = { point, placed: false };
  if (placeFor(to) !== room) travel(to);
  else if (sheetOpen && ws && !ws.left) { ws.close(); connect(); }
}
const pointOf = destination => !!destination?.point && /^[a-z0-9-]{1,32}$/.test(destination.room) &&
  ['x', 'y', 'z'].every(axis => Number.isFinite(destination.point[axis]));
function watchData(p) {
  const phase = query.has('sun') ? Number(query.get('sun')) : skyPhase();
  return { xyz:wristXYZ(hudPosition(p, liftAt(performance.now()))), theme:wristTheme(sun(phase), weather?.cloud, p?.y < (p && platformSlab()?.ship ? waterSurface(bowlVoyage(roomUTC()/1000),p.x,p.z,p.y) : waterLevelIn(room))) };
}
function wristMenuNow() {
  if (watchingDeath() && reel.active) return reel;
  if (deckOut()) wornMenuAt = -Infinity;
  else {
    const now = performance.now();
    if (now - wornMenuAt < 100) return wristMenuPiece;
    wornMenuAt = now;
  }
  const tab = replay?.held ? null : wristTab;
  const rows = [], history = tab === 'history' ? menuItems() : [];
  if (history.length) {
    const last = Math.floor((history.length - 1) / 3);
    wristPage = Math.min(wristPage, last);
    for (const [i, row] of history.slice(wristPage * 3, wristPage * 3 + 3).entries())
      rows.push({ id: row.code ? 'restore:' + row.code : 'empty', label: row.label, x0: -0.92, x1: 0.92, y1: 0.96 - i * 0.34, y0: 0.64 - i * 0.34 });
    if (wristPage > 0) rows.push({ id: 'prev', label: 'previous', x0: -0.92, x1: -0.05, y1: -0.09, y0: -0.43 });
    if (wristPage < last) rows.push({ id: 'next', label: 'next', x0: 0.05, x1: 0.92, y1: -0.09, y0: -0.43 });
  }
  if (tab === 'train' && wristCanTrain()) {
    const {weapon, goal} = trainingSettings;
    rows.push(
      {id:'train-weapon', label:weapon, x0:-.92, x1:.92, y0:.51, y1:.9},
      {id:'train-less', label:'−', x0:-.92, x1:-.51, y0:.05, y1:.45},
      {id:'train-more', label:'Goal ' + goal + ' +', x0:-.46, x1:.92, y0:.05, y1:.45},
      {id:'train-start', label:snapshot.training?.seat === seat ? 'Restart' : 'Start', x0:-.92, x1:-.02, y0:-.42, y1:0},
    );
    if (snapshot.training?.seat === seat || snapshot.trainingResults?.[seat])
      rows.push({id:'train-finish', label:'Finish', x0:.02, x1:.92, y0:-.42, y1:0});
  }
  if (tab === 'radio') rows.push(...wristRadioRows(wristStations, radioChannel));
  if (tab === 'clock') {
    const tools = [...(lastTape?.log?.length ? [{ id:'replay', label:'replay' }] : []), ...(debugClock ? [{ id:'time', label:'time' }] : [])];
    const width = 1.84 / tools.length;
    tools.forEach((tool, i) => rows.push({ ...tool, x0: -.92 + i * width, x1: -.94 + (i + 1) * width, y0: -.42, y1: -.04 }));
  }
  if (tab === 'time' && debugClock) {
    for (const [i, rate] of DEBUG_RATES.entries()) {
      const x0 = i % 2 ? 0.03 : -0.92, y1 = i < 2 ? 0.55 : 0.04;
      rows.push({ id: 'rate:' + rate, label: rate === 1 ? '1x' : `1/${1 / rate}x`,
        selected: rate === simulationRate, x0, x1: x0 + 0.89, y1, y0: y1 - 0.43 });
    }
  }
  const preview = tab === 'radio' ? radioPreview(sfx.radios, radioChannel, towerChannel) : null;
  const selected = radioChannel || (nowFor ? towerChannel : null);
  const fromTower = selected && !radioChannel;
  const station = selected?.id === 'ac' ? 'rax-radio' : selected?.id;
  const status = fromTower ? 'tower ' + selected.label : preview ? preview.channel.label : !radioChannel ? 'off' : !wristVolume ? radioChannel.label
    : sfx.radioRetry?.get('wrist' + radioChannel.id) > performance.now() ? 'retrying' : 'tuning';
  wristMenuPiece.set({ items: wristButtons(), rows, tab, ...watchData(player),
    radioStatus: tab === 'radio' ? status + (fromTower ? '' : ' ' + wristVolume + '%') : '',
    radioWave: sfx.radioWave(preview, performance.now(), deckOut() && !ff1Player ? 20 : 10),
    radioNow: selected ? (nowPlaying?.station === station ? nowPlaying : { loading: !!nowRequest }) : null,
    caption: captionedStations[preview?.channel?.id] ? subtitleNow() : null });
  wristPointer(wristMenuPiece, 'move', deckOut() ? wristCursor : null);
  return wristMenuPiece;
}
// A button pressed (a click, or the use button on a pad): it does its thing and says it did. → true when the pointer was on one.
function pressWrist() {
  if (watchingDeath()) { reel.pointer('touch', wristCursor); reel.pointer('lift', wristCursor); return true; }
  const was = wristPresses;
  wristMenuNow();
  wristPointer(wristMenuPiece, 'touch', wristCursor);
  wristPointer(wristMenuPiece, 'lift', wristCursor);
  return wristPresses !== was;
}
// What a button of it does, by its id (the piece says which was pressed).
function wristAction(id) {
  const hit = { id };
  if (id === 'volume-up' || id === 'volume-down') sfx.voice(wristBlipHz(wristVolume + (id === 'volume-up' ? 10 : -10)), .13, { volume: .048, type: 'sine', place: view.wristSpeaker() });
  else if (id.startsWith('tune:')) sfx.ringPick(wristStations.findIndex(s => id === 'tune:' + s.id));
  else sfx.ringBack?.();
  if (id === 'train' || id.startsWith('train-')) {
    if (!deckOut() || !wristCanTrain()) return false;
    if (id === 'train') {
      wristTab = 'train';
      const previous = snapshot.training?.seat === seat ? snapshot.training : snapshot.trainingResults?.[seat];
      if (previous) Object.assign(trainingSettings, {weapon:previous.weapon, goal:previous.goal});
    } else if (id === 'train-weapon') {
      const weapons = Object.keys(WEAPONS);
      trainingSettings.weapon = weapons[(weapons.indexOf(trainingSettings.weapon) + 1) % weapons.length];
    } else if (id === 'train-less' || id === 'train-more') {
      trainingSettings.goal = clamp(trainingSettings.goal + (id === 'train-more' ? 1 : -1), 1, 99);
    } else if (id === 'train-start' || id === 'train-finish') {
      send({type:'drone-training', action:id === 'train-start' ? 'start' : 'finish', bowlTurn:liveBowl()?.bowlTurn || 0, ...trainingSettings});
    }
    return true;
  }
  if (id === 'camera-os') { stowDeck(); return episodeCommand('/episode monitor'); }
  if (id === 'episode') {
    stowDeck();
    toggleEpisode();
    return true;
  }
  if (id === 'download') { void saveReelTape(replay); return true; }
  if (id === 'back' && replay?.held && !replay.whole) { stowDeck(); return true; }
  if (hit.id === 'replay' && wristTab !== 'replay') wristTab = 'replay'; // (a tab is chosen first, and its tape played on the next press)
  else if (hit.id === 'replay' && lastTape) { wristOut = false; replay = lastTape; replay.held = true; replay.autoClose = false; if (!replay.posted && accountExpected()) void saveReelTape(replay); }
  else if (id === 'volume-up' || id === 'volume-down') {
    wristVolume = clamp(wristVolume + (id === 'volume-up' ? 10 : -10), 0, 100);
    saveRadioVolume('wrist', wristVolume);
  }
  else if (id.startsWith('tune:')) {
    const station = wristStations.find(s => s.id === id.slice(5));
    if (!station) return false;
    radioChannel = radioChannel === station ? null : station;
    try { localStorage.setItem('rax:wrist-radio', radioChannel?.id || ''); } catch {}
  }
  else if (id === 'scores') { wristPage = wristTab === 'scores' ? wristPage + 1 : 0; wristTab = 'scores'; askScores(); } // 📋 (pressed again: the next page of them, wrist.mjs)
  else if (id === 'xyz' || id === 'clock' || id === 'radio' || id === 'front' || id === 'orbit' || (debugClock && id === 'time')) wristTab = id;
  else if (debugClock && id.startsWith('rate:')) send({ type: 'debug-rate', rate: Number(id.slice(5)) });
  else if (id === 'history') { wristPage = 0; wristTab = 'history'; historyPending = !handleHistory.length; send({ type: 'handle-history' }); }
  else if (id === 'prev') wristPage = Math.max(0, wristPage - 1);
  else if (id === 'next') wristPage++;
  else if (id.startsWith('restore:') && buildBodyReady()) {
    const item = menuItems().find(row => row.code === id.slice(8));
    if (item) { stowDeck(); item.act(); }
  }
  else if (hit.id === 'back') { replay = null; wristOut = true; }
  return true;
}
const deckOut = () => wristOut || !!replay?.held;
const wristControls = () => !!wristEntry || deckOut();
let wristXr = false; // (this frame is a headset's: step says)
let wristHintUntil = 0;
function stowDeck() { endReelPointer('ui:cancel-interactions'); sfx.stopClip(); wristEntry = null; if (replay?.held) replay = null; wristOut = false; wristHintUntil = 0; }
function finishWristHold(now) {
  if (!wristEntry) return;
  if (now - wristEntry.at >= HOLD_MS.wrist) wristOut = true;
  else sfx.sleeve(true);
  wristEntry = null;
}
function toggleWristPage(tab = null) {
  if (!hasWrist() || !standingBodyReady() || dock || player.bike || wristXr || typing() || radial.open) return;
  if (deckOut() && (tab === null || (!replay?.held && wristTab === tab))) { stowDeck(); return; }
  if (replay?.held) replay = null;
  wristEntry = null;
  wristOut = true;
  if (tab !== null) wristAction(tab);
}
function watchTape(source) {
  if (!hasWrist()) return false;
  if (deckOut()) { stowDeck(); return true; }
  if (player?.bike || wristXr) { sfx.refuse(); logNet(player?.bike ? 'no wrist while riding' : 'no wrist in a headset'); return true; }
  if (replay || seat < 0 || player?.alive === false || dock || typing()) return false;
  // ⌚ The wrist comes up on a hold, from the keys and from a pad alike, with the same bar filling as it is held (HOLD_MS.wrist); let go early and it goes back down (2026-12-06, @jeffrey: "why does wrist come up on toggle on controller as opposed to hold"; earlier the same day R had been made a tap to match LB, the wrong way round).
  wristEntry = { at: performance.now(), pad: source === 'pad' }; sfx.sleeve();
  return true;
}
// ⌚ What this body's wrist shows while its tape is not being watched: the tape, over and over at half its speed, as a map from above with the place it fell in the middle (wrist.mjs tapeDots). Made about fifteen times a second, as fast as the finest wrist grid steps. With no tape: nothing, and the wrist shows the time.
let wristFaceAt = -1, wristFaceKept = null;
// 📼 A worn tape at the moment it has come to (`again`, replayTick's), for the view to draw on the wrist: everyone as they were then and the heads, whom its camera follows (this body; in a whole game whoever is alive), where that camera stands (the pass's, as a death's own tape has them), and the same moment as the map's dots for a face too far off to be drawn as the room.
function wornTape(again, tape = replay, pass = replayPass) {
  const log = tape.log;
  const recordedSeat = tape.seat ?? seat;
  const frame = tapeFrame(log, again, !!tape.whole);
  if (!frame) return null;
  const { snap, next } = frame;
  const players = frame.players || Array.from({ length: snap.players?.length || 0 }, (_, i) => replayBody(i, again, tape));
  const follow = tape.whole ? players.find((p) => p?.alive) : players[recordedSeat] || snap.players?.[recordedSeat] || tape.impact, first = tape.whole ? tape.from : tape.tick - REPLAY_BACK * HZ, last = tape.whole ? tape.tick : tape.tick + REPLAY_ON * HZ;
  const fraction = next ? clamp((again - snap.tick) / Math.max(1, next.tick - snap.tick), 0, 1) : 0;
  let shot = null;
  const pov = snap.visual?.pov || snap.pov;
  const nextPov = next?.visual?.pov || next?.pov;
  let firstPerson = !!pov?.first;
  if (tape.impact && again >= tape.tick) {
    const impact = tape.impact;
    const torso = snap.visual?.targets.find(g => g.seat === recordedSeat && g.tick === tape.tick);
    const facing = direction(impact.yaw - 35);
    const aim = torso ? { x: torso.x, y: torso.y, z: torso.z } : { x: impact.x, y: impact.y - .8, z: impact.z };
    shot = { eye: { x: aim.x - facing.x * 2.6, y: aim.y + 1.35, z: aim.z - facing.z * 2.6 }, aim, look: pov?.look };
    firstPerson = false;
  } else if (pov && !tape.whole) {
    const a = pov, b = nextPov?.first === a.first ? nextPov : a;
    const eye = {}, aim = {};
    for (const k of ['x', 'y', 'z']) {
      eye[k] = a.eye[k] + (b.eye[k] - a.eye[k]) * fraction;
      aim[k] = eye[k] + a.ray[k] + (b.ray[k] - a.ray[k]) * fraction;
    }
    const up = a.up?.map((v,k) => v + ((b.up?.[k] ?? v) - v) * fraction);
    shot = { eye, aim, up, look: a.look };
  }
  function moving(key) {
    const after = new Map((next?.[key] || []).map(o => [o.id, o]));
    return (snap[key] || []).map(o => {
      const n = after.get(o.id);
      if (!n || o.holder !== n.holder) return o;
      return { ...o, x: o.x + (n.x-o.x)*fraction, y: o.y + (n.y-o.y)*fraction, z: o.z + (n.z-o.z)*fraction };
    });
  }
  const nextHeads = new Map((next?.heads || []).map(h => [h[0], h]));
  const heads = (snap.heads || []).map(h => {
    const n = nextHeads.get(h[0]);
    if (!n || n[5] !== h[5]) return h;
    const pose = h.slice();
    for (let i = 1; i <= 3; i++) pose[i] += (n[i] - h[i]) * fraction;
    pose[4] += ((n[4] - h[4] + 540) % 360 - 180) * fraction;
    return pose;
  });
  return { kind: 'tape', dots: tapeDots({ ...snap, players }, follow || player, { colorOf: seatColor, seat }), progress: clamp((again - first) / Math.max(1, last - first), 0, 1),
    live: { recording: tape.at, hud: { health: tape.impact && again >= tape.tick ? 0 : snap.players?.[tape.whole ? players.indexOf(follow) : recordedSeat]?.health, first: !!shot && firstPerson }, players, shot, forward: !!shot && firstPerson, zoom: pass?.zoom || 1, scenery: tape.scenery, members: snap.members, time: again / HZ, actors: snap.visual?.actors, roomParts: snap.visual?.room, parts: snap.parts || [], objects: snap.objects || objects.filter(o => o.item), items: moving('items'),
      rockets: moving('rockets'), bullets: moving('bullets'), balls: moving('balls'), bikes: snap.bikes || [], drones: snap.drones || [],
      effects: (snap.events || []).filter(e => e.at && e.tick <= again && again - e.tick < 0.18 * HZ).map(e => ({ ...e, age: (again-e.tick) / HZ })),
      as: follow ? players.indexOf(follow) : -1, me: follow ? { ...follow, alive: true } : null, heads, orbit: pass?.orbit || 0, boom: pass?.boom ?? 3.2, rate: pass?.rate ?? 1, pass: pass?.n || 0, whole: !!tape.whole } };
}
function wristTape(now) {
  if (!lastTape?.log?.length) return null;
  const step = Math.floor(now / 66);
  if (step === wristFaceAt) return wristFaceKept;
  wristFaceAt = step;
  const log = lastTape.log, length = REPLAY_BACK + REPLAY_ON, share = ((now / 2000) % length) / length, tick = lastTape.tick + (share * length - REPLAY_BACK) * HZ;
  let end = null;
  for (let k = log.length - 1; k >= 0; k--) if (log[k].tick <= lastTape.tick) { end = log[k]; break; }
  const centre = end?.players?.[seat] || log.at(-1).players?.[seat] || player;
  return (wristFaceKept = { kind: 'tape', dots: tapeDots(log.find((s) => s.tick >= tick) || log.at(-1), centre, { colorOf: seatColor, seat }), progress: share });
}
// 📼 The deck plays a whole game too (shift R): the last one this room kept (tapes.mjs, asked of the room over HTTP), from its first wave to its end and round again, seen from over whoever is alive in it. The newest five minutes of a long one.
let gameAsked = false;
async function watchGame() {
  if (deckOut()) { stowDeck(); return; }
  if (gameAsked || replay || seat < 0 || player?.alive === false || dock || typing() || typeof DecompressionStream === 'undefined') return;
  gameAsked = true;
  try {
    const { tapes } = await (await fetch(new URL('tapes?episodes=0', import.meta.url), { signal: AbortSignal.timeout(8000) })).json();
    const games = (tapes || []).filter(t => !t.episode);
    const tape = games.find(t => t.room === room) || games[0];
    if (!tape) { sfx.refuse(); return; }
    const got = await fetch(new URL(`tapes/${encodeURIComponent(tape.file)}`, import.meta.url), { signal: AbortSignal.timeout(20000) });
    if (!got.ok) throw Error(`tape ${got.status}`);
    const text = await new Response(got.body.pipeThrough(new DecompressionStream('gzip'))).text();
    // Geometry changes infrequently. Carry the last recorded version into
    // the playback window, even when the beginning of a long game is trimmed.
    let geometry = null;
    const log = [];
    for (const line of text.trimEnd().split('\n').slice(1)) {
      let s; try { s = JSON.parse(line); } catch { continue; }
      if (!Number.isFinite(s.tick) || !Array.isArray(s.players)) continue;
      if (s.objects) geometry = s.objects;
      if (geometry) s.objects = geometry;
      log.push(s);
      if (log.length >= 10000) log.splice(0, 1000);
    }
    if (log.length > 9000) log.splice(0, log.length - 9000);
    if (log.length < 30 || replay || seat < 0 || player?.alive === false) { if (log.length < 30) { sfx.refuse(); } return; }
    wristOut = false;
    replay = { at: performance.now(), tick: log.at(-1).tick, log, full: true, held: true, whole: true, from: log[0].tick };
  } catch (e) { console.warn('rax: the game did not come:', e?.message || e); sfx.refuse(); } finally { gameAsked = false; }
}
let deckSaid = null;
const watches = raisedWatches();
// 🪽 This body's death, seen from heaven and then again (death-show.mjs): { at, spot, from, cuts, lap, leave }, while it is down.
let deathShow = null;
function endDeathShow(stand) {
  if (!deathShow) return;
  if (stand) send({ type: 'rise' });
  deathShow = null;
  if (replay?.show) replay = null;
}
function deathTick(now) {
  if (!deathShow) return;
  if (seat < 0 || (player?.alive && now - deathShow.at > 1500)) { endDeathShow(false); return; } // (stood up all the same: the most was reached, or the room moved it)
  deathShow.cuts = !!(replay?.cuts || replay?.initialCuts)?.length;
  // ⏳ No button: eight seconds after the eye lands the body stands by itself (death-show.mjs SHOW.watch).
  dashQueued = null;
  jumpPresses = 0;
  if (now - deathShow.at >= SHOW.fall + SHOW.watch) { endDeathShow(true); return; }
  if (deathShow) gamepad = { ...gamepad, select: false, jump: false, hold: false, use: false };
}
function openDeathWrist(event,data) {
  wristOut = false; wristEntry = null;
  // 🚫 No replay of a death (2026-12-06, @jeffrey: "can we not have replay anymore"): the body is down a moment, then drops from the sky at its spawn (match.mjs deathWatched). ?deathreplay brings the watching back.
  // 🪞 (But a crash through the glass is shown, and slowly: 2026-12-12, @jeffrey: "and i wish it shuled the replay in slow mo??"; glass.mjs.)
  const mirrorCrash = data.events.some(e => e.type === 'gib' && e.mirror && e.seat === seat && e.tick === event.tick);
  const falling = data.players[seat]?.midlife?.kind==='air' && !query.has('deathreplay');
  if (!hasWrist() || (!query.has('deathreplay') && !mirrorCrash)) { send({ type: 'linger' }); send({ type: 'rise' }); return; }
  replay = { at: performance.now(), tick: event.tick, impact: data.players[seat], life: data.players[seat]?.life, seat, scenery: view.keepDeathScenery(weather), sound: simulationRate === 1 ? sfx.captureClip(REPLAY_BACK + .25, REPLAY_ON + .15) : null, log: replayLog.filter(frame => frame.players[seat]?.life === data.players[seat]?.life), full: false };
  replay.held = true; replay.slow = mirrorCrash;
  replay.initialCuts = deathCuts(replay.log, replay.tick, HZ, REPLAY_BACK, REPLAY_ON, replay.slow);
  wristTab = 'replay';
  pendingDeaths.add(replay);
  // Keep the crash on the wrist without taking control of the falling player.
  if (falling) {
    replay.held = false;
    replay = null;
    send({type:'linger'});
    send({type:'rise'});
    return;
  }
  const fell = data.players[seat];
  if (!wristXr && fell && !query.has('nodeathshow')) {
    replay.show = true;
    deathShow = { at: performance.now(), spot: { x: fell.x, y: fell.y - 1.6, z: fell.z }, from: { x: fell.x, y: fell.y, z: fell.z, yaw: fell.yaw ?? yaw, pitch: fell.pitch ?? pitch }, lap: 0 };
    send({ type: 'linger' });
  }
}
function replayTick(now) {
  replayPass = null;
  for (const tape of pendingDeaths) {
    if ((!tape.full || (tape.sound && !tape.sound.buffer)) && now - tape.at <= (REPLAY_ON + .85) * 1000 / simulationRate) continue;
    pendingDeaths.delete(tape);
    tape.cuts = deathCuts(tape.log, tape.tick, HZ, REPLAY_BACK, REPLAY_ON, tape.slow);
    if (tape.cuts.length) { lastTape = tape; void saveReelTape(tape); }
  }
  if (seat < 0) replay = null;
  if (!watchingDeath() && reel.active) { endReelPointer('ui:cancel-interactions'); reel.stop(); }
  if (wristOut && (seat < 0 || player?.alive === false || dock)) wristOut = false; // ⌚ (a wrist is not read by a body that is down, nor from in at another screen)
  // Announce both edges. Heartbeats also catch spectators who just joined.
  if (seat < 0) deckSaid = null;
  else if (deckOut()) {
    if ((deckSaid === null || now - deckSaid > 900) && send({ type: 'deck' })) deckSaid = now;
  } else if (deckSaid !== null && send({ type: 'deck-down' })) deckSaid = null;
  if (!replay?.held || seat < 0) return null;
  if (replay.show) {
    if (!deathShow || showPhase(deathShow, now) !== 'watch') return null;
    const c = cutAt(replay.cuts || replay.initialCuts, HZ, (now - deathShow.at - SHOW.fall) / 1000);
    if (!c) return null;
    deathShow.lap = c.lap;
    replayPass = c;
    return c.tick;
  }
  if (!replay.whole) {
    const cuts = replay.cuts || replay.initialCuts;
    if (!cuts?.length) return null;
    replayPass = reel.sample(replay, cuts, HZ, now);
    return replayPass.tick;
  }
  const since = now - replay.at;
  // 📼 (A whole game goes straight through at its own speed, and round again, the camera going slowly round whoever it follows.)
  const length = Math.max(1, replay.tick - replay.from), ticks = (since / 1000) * HZ;
  replayPass = { n: 0, lap: Math.floor(ticks / length), rate: 1, orbit: 35 * Math.sin(since / 9000), boom: 7 };
  return replay.from + (ticks % length);
}
// 🐌 What was heard then is heard again, as slow as the pass (2026-11-29, @jeffrey: "replay sounds in slow motion that were playing"): each shot, hit, ricochet and kill the room told of is made again as the replay comes to its tick, lower and longer by the pass's speed (sfx.mjs `rate`).
function replaySounds(again) {
  if (again === null || !replayPass || !replay) { replayHeard = null; sfx.stopClip(); return; }
  const key = `${replay.at}:${replayPass.lap}:${replayPass.n}`;
  if (replay.sound?.buffer && sfx.playClip(replay.sound, (again - replay.tick) / HZ, replayPass.rate, key)) return;
  if (replayPass.rate <= 0) { replayHeard = null; return; }
  if (replayHeard?.key !== key || again < replayHeard.tick) {
    const events = new Map();
    for (const s of replay.log || replayLog) for (const e of s.events || []) {
      if (e.tick >= again) events.set(e.id, e);
    }
    replayHeard = { key, index: 0, events: [...events.values()].sort((a, b) => a.tick - b.tick) };
  }
  replayHeard.tick = again;
  sfx.rate = Math.max(0.12, replayPass.rate);
  const dealt = [];
  while (replayHeard.index < replayHeard.events.length && replayHeard.events[replayHeard.index].tick <= again) {
    const e = replayHeard.events[replayHeard.index++];
    dealt.push(e);
    if (e.type === 'shot' && e.rack && !e.beam) sfx.rackShot(e.arp, !!e.scatter, view.wristSpeaker());
    else if (e.type === 'shot') sfx.shot(e.arp, !!e.scatter, view.wristSpeaker(), null, !!e.beam);
    else if (e.type === 'nade') sfx.nade(e.effect, view.wristSpeaker());
    else if (e.type === 'balloonpop') sfx.balloonPop(view.wristSpeaker());
    else if (e.type === 'practiceHit') sfx.hit(false);
    else if (e.type === 'hit') soundHit(e, replayHeard.events, replayHeard.index);
    else if (e.type === 'frag') {
      if (e.cloudFall) sfx.cloudFall(view.wristSpeaker());
      else sfx.frag(e.attacker === seat);
    }
    else if (e.type === 'headshot') sfx.headshot();
    else if (e.type === 'soldierHit') sfx.creatureDink({...e,target:'soldier:'+e.soldier,material:'iron'},view.wristSpeaker());
    else if (e.type === 'bosshit' && e.hp > 0) sfx.creatureDink(e, view.wristSpeaker());
    else if (e.type === 'ricochet') sfx.ricochet(1, view.wristSpeaker());
    else if (e.type === 'gib') {
      if (e.fell) sfx.streetHit(view.wristSpeaker(), e.impactSpeed);
      else sfx.gibBurst(view.wristSpeaker(), e.kind === 'blast' ? 1.5 : .8);
    }
    else if (e.type==='blast' && e.rocket) sfx.rocketBlast(view.wristSpeaker());
    else if (e.type === 'blast' || e.type === 'bossdown') sfx.blast();
    else if (e.type === 'headpop') sfx.gibBurst(view.wristSpeaker(), 1);
    else if (e.type === 'pickup') sfx.pickup(e.seat === seat);
    else if (e.type === 'cat') bearCall = { at: performance.now(), for: 1000 * (sfx.cat(e.say, e.at) || .4) };
    else if (e.type === 'pet') {
      sfx.cat(e.took, e.at);
      if (e.took === 'swat' && e.seat === seat) streakNote = { text: 'Raxbear has had enough', until: performance.now() + 2600, color: 0xffb0d0 };
    }
    else if (e.type === 'wings-pop') sfx.obby('prize',e.at);
    else if (e.type==='launch' && e.launcher) sfx.rocketLaunch(view.wristSpeaker());
    else if (e.type === 'launch') sfx.launch(e.rox ? view.wristSpeaker() : null, !!e.rox);
    else if (e.type === 'bounce') sfx.bounce();
  }
  hitDing(dealt, replay.seat ?? seat); // (🔔 its dings, slowed with it)
  sfx.rate = 1;
}
// 🔔 What one of the room's events dealt from this page's seat, for the hit ding (sfx.mjs hitDing): { dmg, kill }, or null when it is not this seat's own. A body, a target, a head, an elite, a boss, a drone.
function dealtBy(e, me) {
  if (!(me >= 0) || e.attacker !== me) return null;
  if (e.type === 'hit') return e.seat === me ? null : { dmg: e.dmg ?? 34 };
  if (e.type === 'dealt' || e.type === 'bosshit' || e.type === 'soldierHit') return { dmg: e.dmg ?? 34 };
  if (e.type === 'damage') return { dmg: e.amount };
  if (e.type === 'practiceDown' || e.type === 'soldierDown' || e.type === 'headpop' || e.type === 'bossdown' || e.type === 'downed') return { kill: true };
  if (e.type === 'gib' || e.type === 'frag') return e.seat === me && !e.zombie ? null : { kill: true };
  return null;
}
// (Of a tick's events, one ding: the hardest, a kill over all.)
function hitDing(events, me) {
  let most = null;
  for (const e of events) {
    const d = dealtBy(e, me);
    if (d && (!most || d.kill || (!most.kill && (d.dmg || 0) > (most.dmg || 0)))) most = d;
  }
  if (most) sfx.hitDing(most.dmg, !!most.kill);
}
// A fatal hit already has a death cue. Both event lists are in tick order.
function soundHit(event, events, start = 0) {
  for (let i = start; i < events.length && events[i].tick <= event.tick; i++) {
    const e = events[i];
    if (e.tick === event.tick && e.type === 'frag' && e.seat === event.seat) return;
  }
  sfx.hit(event.seat === seat);
}
const downed = () => seat >= 0 && player?.alive === false && !player.midlife && !!snapshot?.heads;
// 🔥 More than one ended by one shot, in the upper-left status line (match.mjs streak): two is a double kill, and on.
const STREAKS = ['double kill', 'multi kill', 'mega kill', 'giga kill', 'tera kill', 'rax kill'];
let streakNote = null, snowSplats = [];
let turnHeld = 0; // 🎯 seconds the look stick has been hard across (the turn boost)
const BILLBOARD_RES = { north: 64, west: 96 }; // 🪧 (ninety-six squares across its thirty-two metres, a third of a metre each. A hundred and sixty read finer but every square is two triangles turned in JavaScript each frame it is in view: 28,800 of them took the frame rate to fifteen. The finer picture wants the billboard as one texture: not yet.)
let billboardCodes = [], billboardShown = -1; // 🪧 the pieces it turns through, and which is up
let billboardAsked = false;
let titleBumpAt = -Infinity, gardenReleasing = false, changingGame = 0;
let startProgress = 0, holdMeter = null, holdStep = -1, throwHint = null;
// 🧱 The build prompt, from the keys (G): for a thing of yours that is aimed at, or for a new one.
function beginBuild() {
  if (!buildBodyReady()) return;
  releaseInput();
  document.exitPointerLock();
  canvas.focus();
  prompt.begin(focusObject?.owner === owner && !focusObject.wall ? focusObject : null); // (a thing of yours seen in the room beside this one is not changed from here: a new thing is asked for)
  buildBay = focusObject?.bay !== undefined ? focusObject.bay : null; // 🤖 (aimed at a lab bay: the build goes on it)
}
let deathCount = null;
function holdOn(label, since, ms, now = performance.now()) {
  const progress = Math.min(1, (now - since) / ms);
  if (now - since < 110) return false; // (a tap is not a hold: nothing shows or sounds for it)
  if (label !== 'drone') holdMeter = { label, progress };
  const step = Math.floor(progress * 5);
  if (step !== holdStep) { holdStep = step; if (step < 5) sfx.ringMove(step * 2); else sfx.ringPick(4); }
  return progress >= 1;
}
let localIdleBody = null;
if (ff1Player && !secondPlayer) {
  window.addEventListener('rax-local-idle', () => {
    if (room === STAGE) return;
    localIdleBody = room;
    if (hasWrist()) send({type:'take-drone'});
  });
  window.addEventListener('rax-local-return', () => {
    if (localIdleBody===room) takeBody();
    localIdleBody = null;
  });
}
function canChooseDrone() {
  return hasWrist() && !selfMember?.signedIn && !!(selfMember?.handle || snapshot?.stowedDrones?.includes(seat));
}
function takeDrone() {
  if (!canChooseDrone()) return false;
  if (canLaunchFromWrist() && view.deviceProgress() < 1) {
    releaseAim();
    launchingDrone = true;
    return true;
  }
  return enterDrone();
}
function enterDrone() {
  launchingDrone = false;
  if (!canChooseDrone()) return false;
  if (selfMember?.handle) {
    if (view.deviceProgress() === 1) launchedEye = { pose: view.device(), seat, room, at: performance.now() };
  }
  send({ type: 'take-drone' });
  return true;
}
function takeBody() {
  if (inHeadset && !xrBody) return; // (👻 a headset holds no body, but at its stop `in your body`)
  addressVisit = null;
  bodyRequest = ws;
  send({ type: 'take-body' });
}
// 🔋 The machine's battery, where the browser tells it (Chrome does; Safari and the Mac app's web view do not): shown on your line of the HUD.
let battery = null;
const volumeHud = new VolumeHud();
let micGrant = null, micEvents = null, micLevel = null, micPageHidden = false;
// Private captions and hands-free requests share one explicit mic switch.
const aeselNote = text => { scrollback.push({ at: performance.now(), room, handle: null, name: 'Aesel', seat: -1, text }); };
let voiceCaption = null, askTape = null;
const liveSpeech = new LiveSpeech();
let ff1Listening = false;
function submitVoiceAsk(ask, tape) {
  if (!micVisible()) return;
  send({ type: 'aesel', text: ('aesel ' + ask).slice(0, 140), voice: true, ...(tape && { tape }) });
}
if (ff1Player && !secondPlayer) Object.defineProperty(window, 'raxFF1Voice', {
  value: options => connectFF1Voice(options, {
    reserveR3(ms) { controller.r3VoiceMs = ms; },
    update(data) {
      ff1Listening = !!data;
      micLevel = data?.level ?? null;
      if (!data) liveSpeech.clear();
      else if (data.text) liveSpeech.hear(data.text);
    },
    cue(which) {
      if (which === 'heard') sfx.aeselHeard();
      else if (which === 'taken') sfx.aeselTaken();
      else if (which === 'sleep') sfx.aeselSleep();
      else sfx.aeselLetGo();
    },
    ask: ask => submitVoiceAsk(ask),
  }),
});
let voiceTape = null;
const voiceAsk = ff1Player ? null : new VoiceAsk({
  onWords: text => liveSpeech.hear(text),
  onSamples: (samples, rate) => (voiceTape ??= new VoiceTape()).write(samples, rate),
  onStop: () => {
    voiceTape?.close(); voiceTape = null;
    if (liveSpeech.line) announceEpisode(null);
    liveSpeech.clear(); voiceCaption = null;
  },
  onIdle: () => { sfx.aeselSleep(); aeselNote('Voice off (idle)'); },
  listener: new WakeListener({
    onWake: () => { voiceAsk.heard(); sfx.aeselHeard(); (voiceTape ??= new VoiceTape()).mark(); voiceCaption = { text: 'aesel', until: performance.now() + 8000 }; },
    onHeard: ask => { voiceCaption = { text: 'aesel ' + ask, until: performance.now() + 8000 }; },
    onAsk: ask => {
      voiceAsk.heard();
      sfx.aeselTaken();
      voiceCaption = { text: 'aesel ' + ask, until: performance.now() + 3000 };
      const taken = voiceTape?.take();
      askTape = taken && { ...taken, tape: Math.random().toString(36).slice(2, 12), until: performance.now() + 20000 };
      submitVoiceAsk(ask, askTape?.tape);
    },
    onCancel: () => { sfx.aeselLetGo(); voiceTape?.take(); voiceCaption = null; },
  }),
});
function postAskTape({ tape, id, grant }) {
  if (!askTape || askTape.tape !== tape || performance.now() > askTape.until || !/^[a-f0-9]{16}$/.test(id)) return;
  const { wav } = askTape;
  askTape = null;
  void fetch(new URL('./aesel/ask-audio/' + id, import.meta.url), {
    method: 'POST', headers: { Authorization: 'Grant ' + grant, 'Content-Type': 'audio/wav' }, body: wav,
  }).catch(() => {});
}
function voiceCommand(text) {
  const live = /^\/livevoice(?:\s+(on|off))?$/i.exec(text.trim());
  if (live) {
    hearStudio = live[1] ? live[1].toLowerCase() === 'on' : !hearStudio;
    if (!hearStudio) {
      liveComments.stop();
      if (externalChat(voxLine?.line?.source)) voxStop();
      for (let i=voxQueue.length-1; i>=0; i--) if (externalChat(voxQueue[i].source)) voxQueue.splice(i,1);
    }
    aeselNote('LIVE voices ' + (hearStudio ? 'on' : 'off'));
    return true;
  }
  const asked = /^\/voice(?:\s+(.*))?$/i.exec(text.trim());
  if (!asked || !voiceAsk) return false;
  void sfx.wake();
  aeselNote(voiceAsk.command(asked[1] || ''));
  return true;
}
function setMediaIdentity(member) {
  if (facecam.capturing && (!member || member.handle !== selfMember?.handle || (facecam.sharing && !member.signedIn))) closeFacecam();
  facecam.identify(member);
  if (!member?.signedIn || member.handle !== selfMember?.handle) clearLogin();
  // A handle alone isn't proof. The private grant belongs to this connection.
  const grant = member?.signedIn === true && member.handle?.toLowerCase() === 'jeffrey'
    && typeof member.micGrant === 'string' && member.micGrant || null;
  if (micGrant === grant) return;
  micGrant = null;
  syncMic();
  askTape = null;
  micGrant = grant;
  syncMic();
}
const micVisible = () => !!micGrant && sheetOpen && sheetShown && !document.hidden && !micPageHidden;
const micAvailable = () => micVisible() && !!(voiceAsk || ff1Mixer);
const micOn = () => !!(voiceAsk?.on || micEvents);
// The app checks this grant before allowing the page to use its audio input.
// FF1's separately operated headset helper verifies its own session.
Object.defineProperty(window, 'raxMicrophoneGrant', {value: () => micVisible() && (ff1Player || micOn()) ? micGrant : null});
window.addEventListener('storage', e => {
  facecam.preferenceChanged(e);
  if (e.key !== null && e.key !== 'session-aesthetic' && !e.key.startsWith('@@auth0spajs@@')) return;
  if (e.oldValue === e.newValue && e.key !== null) return;
  if (facecam.capturing) closeFacecam();
  if (!micGrant) return;
  setMediaIdentity(null);
  ws?.close(4000, 'account changed');
});
function toggleMic() {
  if (!micAvailable()) return;
  if (voiceAsk) return voiceAsk.toggle();
  if (micEvents) {
    micEvents.close(); micEvents = null;
    micLevel = null; liveSpeech.clear();
  } else {
    micEvents = openFF1Mic(micGrant, level => { micLevel = level; }, ({ text }) => liveSpeech.hear(text));
  }
}
function syncMic() {
  const visible = micVisible();
  voiceAsk?.allow(!!micGrant);
  voiceAsk?.show(visible);
  if (micAvailable()) {
    canvas.setAttribute('aria-keyshortcuts', 'M');
    canvas.setAttribute('aria-description', 'Press M or tap the microphone to toggle live captions.');
  } else {
    canvas.removeAttribute('aria-keyshortcuts');
    canvas.removeAttribute('aria-description');
  }
  if (!visible) {
    micTap = null;
    micEvents?.close(); micEvents = null;
    micLevel = null; liveSpeech.clear(); ff1Listening = false;
  }
}
window.addEventListener('pagehide', () => { micPageHidden = true; syncMic(); });
window.addEventListener('pageshow', () => { micPageHidden = false; syncMic(); });
document.addEventListener('visibilitychange', syncMic);
// The optional FF1 mixer talks to loopback. Opening its streams can trigger a
// browser permission dialog, so start them only on a configured installation.
let ff1Mixer = false;
if (ff1Player && !secondPlayer) {
  try { ff1Mixer = localStorage.getItem('rax:ff1-mixer') === '1'; } catch {}
}
if (ff1Mixer) {
  // Identical Xbox pads expose the same browser ID. Match their live buttons
  // before assigning a Linux battery reading to a browser slot.
  const bindings = new Map();
  window.addEventListener('gamepaddisconnected', e => {
    bindings.delete(e.gamepad.index);
    delete window.raxPadLevels?.[e.gamepad.index];
    delete window.raxPadKeys?.[e.gamepad.index];
  });
  const pollPads = async () => {
    let next = 4000;
    try {
      const response = await fetch('http://127.0.0.1:18789/pads', { signal: AbortSignal.timeout(1800) });
      if (!response.ok) throw Error('pad bridge offline');
      const rows = await response.json();
      const pads = Array.from(readGamepads(navigator)).filter(p => p?.connected && /xbox/i.test(p.id));
      for (const [index, key] of bindings)
        if (!pads.some(p => p.index === index) || !rows.some(row => row.key === key)) bindings.delete(index);
      const levels = {};
      if (pads.length === rows.length) {
        const mask = p => [0, 1, 2, 3, 4, 5, 8, 9].reduce((m, b, i) => m | (Number(!!p.buttons[b]?.pressed) << i), 0);
        for (const pad of pads) {
          if (bindings.has(pad.index)) continue;
          const remaining = rows.filter(row => ![...bindings.values()].includes(row.key));
          const matches = remaining.filter(row => row.mask === mask(pad));
          if (remaining.length === 1) bindings.set(pad.index, remaining[0].key);
          else if (mask(pad) && matches.length === 1 && pads.filter(p => mask(p) === mask(pad)).length === 1)
            bindings.set(pad.index, matches[0].key);
        }
        for (const [index, key] of bindings) levels[index] = rows.find(row => row.key === key)?.level;
        if (bindings.size < pads.length) next = 200;
      }
      window.raxPadLevels = levels;
      // 🎨 The pad itself, not the order it woke in (pad-colour.mjs, 2026-12-06): the bridge's name for each bound pad is what its colour is kept by. (A bridge that fails a poll leaves the names: the pads are still the pads.)
      const names = padNames(bindings, rows);
      for (const pad of pads) if (names[pad.index]) adoptPadColour(pad, names[pad.index]);
      window.raxPadKeys = names;
    } catch { window.raxPadLevels = {}; }
    if (!window.closed) setTimeout(pollPads, next);
  };
  void pollPads();
  const changes = new EventSource('http://127.0.0.1:18789/volume/events');
  changes.onmessage = ({ data }) => {
    try { volumeHud.update(JSON.parse(data), performance.now()); } catch {}
  };
  changes.onerror = () => volumeHud.reset();

}
// (The Mac app tells it itself, the web view having no word for it: window.acBattery = { level, charging }, and an `ac:battery` event when it changes. ContentView.swift.)
{ const told = () => { const b = window.acBattery; if (b && Number.isFinite(b.level)) battery = { level: b.level, charging: !!b.charging }; }; told(); window.addEventListener('ac:battery', told); }
// (A console is on mains: the FF1 says it has a full, charging battery it does not have. No battery is shown there. 2026-11-30, @jeffrey.)
if (!consoleMode) try { navigator.getBattery?.().then((b) => { const read = () => (battery = { level: b.level, charging: b.charging }); read(); b.addEventListener('levelchange', read); b.addEventListener('chargingchange', read); }).catch(() => {}); } catch {}
try {
  const kept = parseFloat(localStorage.getItem('rax-boom'));
  if (Number.isFinite(kept)) boomLength = Math.min(BOOM_MAX, Math.max(BOOM_MIN, kept));
} catch {}
let boomSaveTimer = 0;
addEventListener('wheel', (e) => {
  if (!sheetOpen) return;
  e.preventDefault(); // The page never scrolls or zooms under the world.
  if (chat.open && !liftLine && !e.ctrlKey) scrollback.scroll(e.deltaY,e.deltaMode);
  if (typing() || titleControls()) return;
  if (sightsUp() && canSpray() && !e.ctrlKey) {
    const at=performance.now(), delta=e.deltaY || e.deltaX;
    if (at-capTime>200 || Math.sign(capWheel)!==Math.sign(delta)) capWheel=0;
    capTime=at;
    capWheel+=delta*(e.deltaMode===2 ? canvas.clientHeight : e.deltaMode===1 ? 20 : 1);
    if (Math.abs(capWheel)>=36) {
      const step=-Math.sign(capWheel);
      if (e.shiftKey || !e.deltaY) adjustCap(0,step);
      else adjustCap(step,0);
      capWheel=0;
    }
    return;
  }
  stickOwnsAim = false;
  if (watchingDeath() && !e.ctrlKey) { reel.scroll(e.deltaX, e.deltaY); return; }
  // Wheel up moves toward the subject. Keep pinch, continuous trackpad
  // gestures, the free-flight camera and scrolling a page on their own axes.
  const wheel = !e.ctrlKey && (e.deltaMode !== 0 || !trackpadActive());
  const reverse = wheel && seat >= 0 && !wristControls() && !dock;
  const lines = (e.deltaMode === 1 ? e.deltaY * 16 : e.deltaY) * (reverse ? -1 : 1);
  if (!e.ctrlKey && !launchingDrone && canLaunchFromWrist()) {
    const notches = wheelNotches(e, lines);
    if (notches) oweBodyCamera(notches);
    else { wheelOwed = 0; scrollBodyCamera(e.deltaMode === 2 ? lines * canvas.clientHeight : lines); }
    return;
  }
  wheelCamera = null;
  const drone = seat < 0;
  const reading = wristControls();
  // In flight, wheel up moves closer, like Ctrl+wheel and trackpad pinch.
  const flightWheel = drone && !dock && !reading;
  const at = performance.now(), push = clamp(flightWheel && !e.ctrlKey ? -lines : lines, -120, 120);
  if (at - wheelLast > WHEEL_GAP_MS) { wheelPast = 0; wheelLatched = false; }
  // 🖱️ How fast the hand goes, eased over the gesture: a flick catches in the eye's notch and stops there; a slow scroll goes through it (2026-11-30, @jeffrey: "snap in then quick scroll out … slow wouldnt really catch the notch so much as fast").
  wheelSpeed = at - wheelLast > WHEEL_GAP_MS ? Math.abs(push) : wheelSpeed * 0.6 + Math.abs(push) * 0.4;
  const flick = wheelSpeed >= 24;
  wheelLast = at;
  if (reading) {
    wheelZoom = clamp(wheelZoom + push * (e.ctrlKey ? -0.02 : 0.0045), 0, 1);
    return;
  }
  if (drone && (held || inHeadset || film)) return;
  if (drone && !dock && (!droneView || e.ctrlKey)) {
    // The free camera can widen its lens past 1x without moving the drone.
    wheelZoom = clamp(wheelZoom + push * (e.ctrlKey ? -0.02 : 0.0045), -1, 1);
    return;
  }
  // (Caught in the eye, the same way on is held there; the other way lets go at once, so a snap in can be scrolled straight back out.)
  if (wheelLatched && push < 0) { wheelLatched = false; wheelPast = 0; }
  if (wheelLatched) return;
  const clickIntoFirst = () => {
    eyeClick(at);
    wheelLatched = flick;
  };
  const behind = drone ? droneView : third;
  // One pull unfolds the kite at a useful distance. More wheel travel
  // lets out the wire. The wrist has its own continuous takeoff above.
  const kite = hasPovkite() && bodyCameraControls();
  const clicks = kite ? wheelNotches(e, lines) : 0;
  if (!behind || e.ctrlKey || (drone && dock)) {
    const was = wheelZoom;
    wheelZoom = clamp(wheelZoom + push * (e.ctrlKey ? -0.02 : 0.0045), 0, 1);
    if (!behind && !dock && was > 0 && wheelZoom === 0) { clickIntoFirst(); return; }
    if (!e.ctrlKey && !behind && kite && push < 0 && was < 0.001) {
      wheelPast -= push;
      if (clicks || wheelPast >= (flick ? 60 : 14)) {
        chooseThird(true);
        boomLength = POVKITE.near;
        keepBoom();
        wheelPast = 0;
      }
    } else wheelPast = 0;
    return;
  }
  if (!drone && !kite) return;
  const hung = drone ? droneBoom : boomLength;
  const near = kite ? POVKITE.near : BOOM_NEAR;
  const next = clamp(hung * Math.exp(-(clicks * WHEEL_NOTCH || push) / BOOM_SCROLL), near, BOOM_MAX);
  if (drone) droneBoom = next;
  else boomLength = next;
  // A click from farther out stops at the launch distance. The next
  // click folds the kite. A continuous trackpad gesture can flow through.
  if (push > 0 && next <= near + .001 && (!clicks || hung <= near + .001)) {
    if (drone) { droneView = false; droneBoom = 1.6; }
    else { chooseThird(false); boomLength = BOOM_MIN; }
    clickIntoFirst();
  }
  if (!drone) keepBoom();
}, { passive: false });
// A held thumb is a control, never a selection: iOS starts its loupe and
// selection from touchstart whatever the CSS says, so the touch is refused
// there (pointer events still arrive) and nothing can be selected (2026-11-10).
canvas.addEventListener('touchstart', (e) => { e.preventDefault(); if (!typing()) canvas.focus({ preventScroll: true }); }, { passive: false });
for (const type of ['selectstart', 'dragstart', 'gesturestart'])
  document.addEventListener(type, (e) => e.preventDefault());
window.addEventListener('blur', () => { stalls.begin(performance.now(), false); releaseInput(); liftPieceKeys(); if (freeCursor) touch.reset(); }); // (a mouse held down on the free cursor, its look or its run, is let go: its release lands in the other app)
document.addEventListener('visibilitychange', () => {
  if (document.hidden) {
    stalls.begin(performance.now(), false);
    bowlPlayback.watch(null);
  }
  notepatScreen.visibility();
  diagnostics.reset();
  releaseInput();
  debt = 0;
  last = performance.now();
  presentation.reset(player);
});

// The cold preview orbits. A live Prompt keeps the current camera.
let bareAt = 0, sheetShown = !hosted;
let lastBody = null;
let orbitMix = hosted ? 1 : 0;
function orbitStep() {
  if (!hosted || blueprint || reducedMotion.matches) return orbitMix = 0;
  return orbitMix = sameOriginHost()?.acRaxSheet?.cornerWeight ?? (sheetOpen ? 0 : 1);
}
// 🧊 Stalls (stalls.mjs): gaps in the picture and what filled them, reported
// as numbers to /rax/stalls and shown beside the fps readout.
const AGENT = window.webkit?.messageHandlers?.iOSApp || sameOriginHost()?.webkit?.messageHandlers?.iOSApp ? 'app'
  : browserFamily(navigator.userAgent);
// 🎞️ The last few seconds of frames, summed (stalls.mjs frames): for measuring from outside, as a test or an agent does. Reading it costs only the call.
window.raxFrames = (n, slow) => stalls.frames(n, slow);
// 🔭 What decides whether a frame is watched at all (the test in frame(), said apart), and the ` panel put up or away from outside: for the agent's perf and stats (agent.mjs).
// 👀 Whether someone is at this window. Inside AC's prompt the room is a frame within the page, and on a phone a touch never gives that frame the keyboard's focus: its frames were never watched, so its pace was never counted and its picture never made smaller when slow (2026-12-12, fixa, an Android web view at 30 fps and full size). The page around it having the focus is as good.
function windowFocused() {
  if (document.hasFocus()) return true;
  if (!hosted) return false;
  try { return sameOriginHost()?.document?.hasFocus?.() === true; } catch { return false; }
}
// 📱 (An Android web view says neither has it, whoever is touching it. A device with touch alone has no other window to be behind: there, shown is watched, and `document.hidden` says when the app is put away.)
const TOUCH_ALONE = (() => { try { return matchMedia('(hover: none) and (pointer: coarse)').matches; } catch { return false; } })();
window.raxWatch = () => ({ watched: stalls.watched, hidden: document.hidden, focus: document.hasFocus(), hostFocus: windowFocused(), touchAlone: TOUCH_ALONE, hosted, sheetShown, sheetOpen, resting, away });
window.raxStatsPanel = (on) => (setStats(!!on), statsShown);
// ⏱️ Where a few seconds of the main thread went (profiler.mjs): the browser's own sampler where it has one (Chrome on a `?profile` page), else every rax class method timed. For an agent or a test: test/profile-app.mjs.
if (/^(localhost|127\.0\.0\.1)$/.test(location.hostname)) { window.raxDie = () => send({ type: 'debug-die' }); window.raxDeathShow = () => ({ show: deathShow, replay: !!replay, flagged: !!replay?.show }); } // 🪽 (local only, and the server must allow it)
window.raxProfile = (options = {}) => profile({ ...(typeof options === 'number' ? { ms: options } : options), sections: globalThis.raxSections, frames: window.raxFrames });
const corrections = { count: 0, sum: 0, max: 0 };
function applyPrediction() {
  if (!prediction) return;
  const began = performance.now(), data = prediction, own = data.players[seat];
  prediction = null;
  bowlPlayback.acknowledge(data.acks[seat],data.tick);
  const carried = !player && !!held;
  const changedLife = !player || own.life !== player.life;
  const wasSwimming = !!player?.midlife;
  if (changedLife) {
    arrivalPitch = null;
    fastKickHeld = false;

  }
  const bed = battlefield(room)?.key === FOUNDRY.key ? FOUNDRY_MAT : trampolineGeometry(data.stageScheme, BARE_STAGE);
  predictedTrampoline = data.trampoline && bed ? new Trampoline(data.trampoline, bed) : null;
  predictedTrampBowl = data.trampBowl && new Trampoline(data.trampBowl, TRAMP_BED);
  const result = reconcile(own, pending, data.acks[seat], solids(), data.tick, fixedBoxes, flat(), openEdges(), half(), (p) => nearbyBike(p, data.bikes), predictedTrampoline, data.players, data.epoch, bowlFocused(data.bowlMode), predictedTrampBowl);
  // How far the server's word moved us from where we thought we were: zero
  // when prediction holds (?debug reads it).
  if (player && !changedLife) {
    const d = Math.hypot(result.player.x - player.x, result.player.y - player.y, result.player.z - player.z);
    if (d > 0.002) {
      corrections.count++;
      corrections.sum += d;
      corrections.max = Math.max(corrections.max, d);
      wire.fix(d, predictionLane);
    }
  }
  pending = result.pending;
  player = predictsMovement(data.phase) && !own.balloon ? streetStop(result.player) : { ...own };
  presentation.correct(player, (changedLife && !held?.walk) || resetPrediction);
  resetPrediction = false;
  // 👀 A body set down where it was left looks where it was looking (the eye is this page's own; the server's word on facing is for a body it has put somewhere new).
  const woke = changedLife && !carried && lastBody?.room === room && Math.hypot(own.x - lastBody.x, own.z - lastBody.z) < 1.5;
  const back = changedLife && !carried && outageLook?.room === room && Date.now() - outageLook.at < 10 * 60000 ? outageLook : null; // 🧊 (set down again after an outage, wherever the room puts it: looking where it looked)
  if (changedLife && outageLook) { outageLook = null; try { sessionStorage.removeItem('rax-look'); } catch {} }
  if (back?.wrist && own.alive && !own.bike) raiseKeptWrist(back.wrist); // ⌚ (and its wrist up as it was)
  // Wait for the body's equipment and camera rules. Enter with the sail
  // already out, and respect a player who reeled it in before respawning.
  if (changedLife && !carried && preferKite && hasPovkite() && !inHeadset &&
      !own.tabFit && !own.paxPull && !droneIsOpponent()) {
    third = thirdBeforeLock = true;
    boomLength = Math.max(POVKITE.near, boomLength);
  }
  if (player.midlife && !wasSwimming) {
    // Face the entrance on arrival, independent of the direction of the fall.
    if (lockOn) selectTarget(null);
    yaw = pitch = 0;
  } else if (changedLife && own.skyEntry) {
    if (lockOn) selectTarget(null);
    yaw = own.yaw;
    pitch = SKY_ENTRY_PITCH;
    if (isBowl(room) && (third || (pointerSource === 'touch' && !own.reborn))) {
      if (reducedMotion.matches) pitch = -9;
      else arrivalPitch = pitch;
    }
  } else if (back) { yaw = back.yaw; pitch = back.pitch; }
  else if (woke) { yaw = lastBody.yaw; pitch = lastBody.pitch; }
  else if (changedLife && !carried) { yaw = own.yaw; pitch = own.pitch; }
  if (player) lastBody = { room, x: player.x, y: player.y, z: player.z, yaw, pitch };
  diagnostics.max('reconcileMaxMs', performance.now() - began);
  diagnostics.max('pendingCommandsMax', pending.length);
}
let toldDrewAt = 0;
const sleep = (window.raxSleep = idleSleep()); // (window.raxSleep.slept, for checking from a console)
let sleepObjects = -1;
// 🩹 Frames that throw one after another (frame-guard.mjs): first the optional
// layers are put down, and kept down across a reload, since a setting that
// breaks the frame would break the next page too. If the frame still fails the
// person is told, in the page and not in the picture (the picture is what has
// stopped), and offered a reload: a click, Enter, or A on a pad.
let troubleBar = null, troublePoll = 0, troubleTimer = 0;
function troubleDown() {
  clearInterval(troublePoll); clearTimeout(troubleTimer);
  troubleBar?.remove(); troubleBar = null;
  removeEventListener('keydown', troubleKey, true);
}
function troubleKey(event) { if (event.key === 'Enter') { event.preventDefault(); location.reload(); } }
function trouble(text, { reload = false, forMs = 0 } = {}) {
  troubleDown();
  troubleBar = document.createElement(reload ? 'button' : 'div');
  troubleBar.setAttribute('role', reload ? 'alertdialog' : 'status');
  const retryKey = 'rax:frame-reload';
  let automatic = false;
  if (reload && consoleMode) {
    try { automatic = Date.now() - Number(sessionStorage.getItem(retryKey)) > 30000; } catch {}
  }
  const hint = reload ? (automatic ? 'reloading in 3s' : 'A / Enter to reload') : '';
  const pixel = view.hudPixel();
  // (Half the screen wide, wrapped, in the middle of it: a thin bar along the top of a television was missed. 2026-11-30, @jeffrey.)
  const panel = errorPanel(text, hint, Math.floor(innerWidth * 0.5 / pixel));
  const picture = document.createElement('canvas');
  picture.width = panel.width; picture.height = panel.height;
  picture.getContext('2d').putImageData(new ImageData(panel.pixels, panel.width, panel.height), 0, 0);
  picture.setAttribute('aria-hidden', 'true');
  const accessible = document.createElement('span');
  accessible.textContent = [text, hint].filter(Boolean).join('. ');
  accessible.style.cssText = 'position:absolute;clip-path:inset(50%);width:1px;height:1px;overflow:hidden';
  troubleBar.setAttribute('aria-label', accessible.textContent);
  troubleBar.append(picture, accessible);
  const left = Math.round((innerWidth / pixel - panel.width) / 2) * pixel;
  troubleBar.style.cssText = `position:fixed;left:${left}px;top:${Math.max(0, Math.round((innerHeight / pixel - panel.height) / 2)) * pixel}px;z-index:99;width:${panel.width * pixel}px;height:${panel.height * pixel}px;border:0;padding:0;background:#15171f;box-shadow:${pixel}px ${pixel}px #080a10`;
  if (automatic) troubleTimer = setTimeout(() => {
    try { sessionStorage.setItem(retryKey, String(Date.now())); } catch {}
    location.reload();
  }, 3000);
  document.body.append(troubleBar);
  if (reload) {
    troubleBar.onclick = () => location.reload();
    addEventListener('keydown', troubleKey, true);
    troublePoll = setInterval(() => { for (const pad of playerPads(readGamepads(padBrowser()))) if (pad?.buttons[0]?.pressed) location.reload(); }, 100);
  }
  if (forMs) troubleTimer = setTimeout(troubleDown, forMs);
}
const said = (error) => String(error?.message || error).slice(0, 140);
const frames = frameGuard({
  shed() {
    const down = [];
    if (statsShown) { toggleStats(); down.push('the debugging layer'); }
    if (debugBoxes) { setDebugBoxes(false); down.push('the hitboxes'); }
    return down.join(' and ');
  },
  recovered({ what, error }) { if (what) trouble(`Rax turned off ${what}: it stopped the picture (${said(error)})`, { forMs: 9000 }); },
  alert(error) {
    if (consoleMode) {
      const site = String(error?.stack || '').match(/\/([a-z][a-z0-9-]*\.mjs)(?:\?[^):\s]*)?:(\d+):\d+/);
      void fetch(new URL('./frame-error', import.meta.url), {method: 'POST', keepalive: true,
        headers: {'Content-Type': 'application/json'}, body: JSON.stringify({
          kind: error?.name, module: site?.[1], line: Number(site?.[2]) || 0,
        })}).catch(() => {});
    }
    trouble(`Rax has stopped drawing: ${said(error)}`, { reload: true });
  },
  clear: troubleDown,
});
function frame(now, xr) {
  if (ff1Player && tvWindow().raxBoxesUntil !== undefined) boxesUntil = tvWindow().raxBoxesUntil;
  debugBoxes = boxesUntil > Date.now();
  bootMark('frame');
  // 🧊 A gap since the last frame, while someone is in the room looking.
  stalls.begin(now, !document.hidden && (windowFocused() || TOUCH_ALONE || (ff1Player && canvas.clientWidth > 1)) && (hosted ? sheetShown : true) && !resting && !away, {
    building: jobs.length, objects: objects.length, pending: pending.length,
    rtt: Number.isFinite(connection.rtt) ? connection.rtt : undefined,
    backend: canvas.raxStats?.backend, qualityLevel: canvas.raxStats?.qualityLevel, agent: AGENT, hosted,
  });
  // 📡 (The wire is watched whenever the room is drawn, behind another window too: a pad plays it there.)
  const wireWatched = !document.hidden && !away && (!hosted || sheetShown || blueprint);
  bowlPlayback.watch(wireWatched && !replay && !deathShow && simulationRate === 1 ? wire : null);
  if (wireWatched && wireFrameAt !== null) wire.frame(now - wireFrameAt, wireWork, now);
  wireFrameAt = wireWatched ? now : null;
  if (away && !sheetOpen) return; // Unseen under another piece: no step, no draw.
  if (sentAway) return; // Sent away: no step, no draw.
  // A visible app preview keeps moving even before the first visit.
  // Hidden windows and browser previews retain their idle power savings.
  const visibleApp = appPaper && !document.hidden;
  if (objects.length !== sleepObjects) { sleepObjects = objects.length; sleep.wake(now); }
  if (sleep.asleep(now, { parked: hosted && !sheetOpen && !blueprint && !visibleApp, busy: gridAwaited || jobs.length > 0 })) {
    if (now - toldDrewAt > 1000) { toldDrewAt = now; toHost({ type: 'rax:sheet:drew' }); }
    return;
  }
  // Keyboard focus still controls sound and input independently of drawing.
  const background = !sheetOpen && (resting || document.hidden || (!TOUCH_ALONE && !windowFocused()));
  if (background && !livePaperDue(now, visibleApp ? APP_PAPER_FPS : BACKGROUND_PAPER_FPS)) return;
  const fading = !sheetOpen && resting && !visibleApp; // ?lcd bridges the slow frames only.
  if (!fading) lcd?.off();
  const began = performance.now(), previousDraw = canvas.raxStats;
  let predicted = 0;
  try {
    applyPrediction();
    predicted = performance.now() - began;
    step(now, xr);
    if (snapshot && ws?.readyState === WebSocket.OPEN) sfx.frame();
    frames.ok();
  } catch (error) {
    if (diagnostics.enabled) diagnostics.values.frameErrors++;
    if (frames.failed(error)) console.error('rax frame', error);
  }
  if (fading) lcd?.frame();
  // 🥀 Under the prompt, say about once a second that the room drew: the
  // host's page wears away when nothing on it draws (lib/decay.mjs).
  if (hosted && now - toldDrewAt > 1000) { toldDrewAt = now; toHost({ type: 'rax:sheet:drew' }); }
  const drawStats = canvas.raxStats !== previousDraw ? canvas.raxStats : null;
  if (drawStats) completedDraws++;
  stalls.end({ work: performance.now() - began, render: drawStats?.cpuMs || 0, predict: predicted,
    sections: drawStats?.sectionMs, triangles: drawStats?.triangles, gpuMax: drawStats?.gpu?.max,
    presentMs: drawStats?.presentMs, gpuPending: drawStats?.gpu?.queued });
  wireWork = performance.now() - began;
  if (movement) wire.lane(movement.status());
  const wireRow = wire.tick(now, regional);
  if (wireRow && wireWatched && ws?.readyState === WebSocket.OPEN && ws.bufferedAmount < 2048)
    send({ type: 'wire-pace', ...wireRow, agent: AGENT, route: ws.raxRoute?.name, ...(Number.isFinite(connection.rtt) && { rtt: connection.rtt }),
      ...(wireRow.udp && Number.isFinite(connection.udpRtt) && { rttUdp: connection.udpRtt }), ...(endedWas && { ended: endedWas }), ...(AGENT === 'other' && { engine: engineNames(navigator.userAgent) }) }) && (endedWas = null);
  if (ws?.raxRoute?.enabled) {
    const active = wireWatched && sheetOpen && !parked && !ws.left && !stale &&
      canReroute(snapshot, seat, selfMember, ws.canResume) &&
      !held && !passage && !film && !replay && !worldCues.stopAt && !roomUpdate.expected && !recovery.paused();
    if (ws.raxRoute.switchIfSlow(active ? connection.routeDelay(now) : 0)) {
      logNet('switching game route after two faster echoes');
      recovery.expire?.(true);
    }
  }
  const gpu = canvas.raxStats?.gpu;
  view.sampleQuality(now, !xr && stalls.watched && sheetShown && sheetOpen, drawStats?.cpuMs || 0,
    gpu?.max || 0, gpu?.queued || 0);
  if (gpu?.max) {
    stalls.gpu(gpu.max, gpu.queued);
    gpu.max = 0;
  }
  if (diagnostics.enabled) diagnostics.frame({ visible: !document.hidden && sheetOpen,
    workMs: performance.now() - began, renderMs: canvas.raxStats?.cpuMs,
    backend: canvas.raxStats?.backend, objects: objects.length, triangles: canvas.raxStats?.triangles,
    rttMs: connection.rtt, jitterMs: connection.jitter, queuedBytes: ws?.bufferedAmount || 0,
    buildIds: jobs.map((j) => j.id) });
}
function step(now, xr) {
  const heading = skating() ? player.yaw : null;
  if (heading !== null && !xr && !lockOn && !replay) {
    if (lastSkateHeading === null) { yaw = heading; boomOrbit = 0; }
    else if (!third) yaw = (yaw + heading - lastSkateHeading + 720) % 360;
  }
  lastSkateHeading = heading;
  const simNow = simulationTime(now);
  const padFocused = !document.hidden && (document.hasFocus() || ff1Player);
  const asleep = !padFocused && !document.hidden && sheetOpen && !touch.active && !COARSE && !xr;
  const elapsed = Math.max(0, (now - last) / 1000);
  const worldClock = roomUTC(now);
  // Resolve the art, the eye inside it and its hit box on the same tide.
  const ocean = platformSlab()?.ship && bowlVoyage(worldClock/1000);
  if (ocean) for (const s of screens) s.y = bowlBuildHeight(ocean,s.x,s.z);
  if (!recovery.down && release.reloadAt && (!release.pushed || parked || ws?.readyState === WebSocket.OPEN) &&
      release.due(worldClock, playingThroughUpdate()) && release.take() && (leavingFor = 'release')) {
    keepLook();
    location.reload();
    return;
  }
  const second = Math.floor(worldClock / 1000);
  if (!filmWeather && (second !== weatherSecond || weatherRoom !== room || weatherHoliday !== (focusedBowl() === 'holiday') || weatherIce !== onIce())) {
    weather = battlefield(room,snapshot?.survival?.space)?.weather ?? (focusedBowl() === 'holiday' ? holidayWeather(localForecast, second) : localForecast && weatherAt(localForecast, second));
    weatherIce = onIce();
    if (weatherIce) weather = iceWeather(localForecast, second);
    weatherRoom = room;
    weatherSecond = second;
    // ⛲ The blast: a thump, the rush of it going up, and the hush of it coming down as snow.
    if (weatherHoliday && focusedBowl() === 'holiday' && second % GEYSER.every === 0) {
      const place = { x: 0, y: 1, z: 0 };
      sfx.noise(.3, { from: 240, to: 60, volume: .11, place });
      sfx.noise(2.6, { at: .04, from: 900, to: 3000, volume: .05, place });
      sfx.noise(3.6, { at: 2.4, from: 5200, to: 2600, volume: .012, place: { x: 0, y: 9, z: 0 } });
    }
    weatherHoliday = focusedBowl() === 'holiday';
  }
  stepLifts(worldClock); // 🛗 the annex's lift, where the room's clock has it (world.mjs): the body is moved over the same boxes the room moves it over
  const connectedPads = readGamepads(padBrowser());
  updateSplit(connectedPads, room);
  const pads = playerPads(connectedPads);
  // 🎮 A pad remembered from before the reload (rax-hands) counts only while one may still show itself: a browser hides a pad until it is pressed. With none there after PAD_MEMORY_MS the keys' words are shown, and a pad pressed later takes them back (2026-12-05, @jeffrey: "the hold start to prompt if controller isnt connect shouldnt be there").
  if (pads.length) padSeenAt = now;
  else if (pointerSource === 'pad' && !ff1Player && now - (padSeenAt ?? 0) > PAD_MEMORY_MS) useControls(touchDefault ? 'touch' : 'mouse');
  // A controller should just work: if it's touched while the game is in the
  // background, ask the rig to bring the game to the front.
  if (!document.hasFocus() && window.raxRig?.claimFocus && now - claimedAt > 1000) {
    const touched = Array.from(pads || []).some(
      (p) => p?.connected && (p.buttons.some((b) => b.pressed) || p.axes.some((a) => Math.abs(a) > 0.5)),
    );
    if (touched) {
      claimedAt = now;
      window.raxRig.claimFocus();
    }
  }
  // Down (socket dead or the server silent): every menu closes, the pad is
  // ignored and the HUD rests; only the way back to the paper stays open.
  down = recovery.down && !recovery.paused();
  try { (tvWindow().raxPadTints ??= {})[localSeat] = selfMember?.handle ? ownPadColour : undefined; } catch {} // 🎨 this view's player's pad colour, for the strip that names every pad (view.mjs)
  // Hold the last view on a dropout. Without a first picture, keep the
  // no-signal screen up until the room actually sends one.
  signal = signalStep(signal, { now, wanted: sheetOpen && !!ws && !parked && !ws.left && !held && !xr && !film,
    open: !!snapshot && ws?.readyState === WebSocket.OPEN, closed: ws?.readyState === WebSocket.CLOSED,
    pictured: !!snapshot, online: navigator.onLine !== false });
  if (signal.shown !== (canvas.dataset.signal === 'none')) canvas.dataset.signal = signal.shown ? 'none' : 'found';
  if (signal.shown) {
    flightStarted = null;
    recovery.checkLinks();
  }
  const reconnect = (down || signal.shown) && recovery.links ? {
    ...recovery.links, seconds: recovery.retryAt ? Math.max(0, Math.ceil((recovery.retryAt - now) / 1000)) : 0,
  } : null;
  if (down || signal.shown) {
    if (radial.open) radial.close();
    if (prompt.open) prompt.open = false;
    chat.open = false;
    chalkMode = null;
    releaseInput();
  } else if (pendingSay && sheetOpen && seat >= 0 && selfMember && snapshot && heardRoom === room &&
      !typing() && !radial.open && !chalkMode && canResumeSay()) {
    openSay();
  }
  sampleAudience(pads, xr);
  // 🏃 An L3 click holds the sprint only for a body on foot seen through its own eyes (behind it, L3 is the camera's distance; at a screen it is the 2x).
  controller.latchable = false; // The rim sprints. L3 dashes.
  gamepad = controller.sample((down && !signal.shown) || xr || !sheetOpen ? [] : pads, padFocused);
  // A shop sample or cabinet can own the sticks, but the guest can still
  // give up the body with the same two-button hold.
  const guestPad = tvGuestBody() ? gamepad : null;
  if (gibShop.pad(gamepad)) {
    // The D-pad operates the sample. Both sticks still belong to the room.
    const {fwd,right,lookX,lookY,density,densityHeld}=gamepad;
    gamepad = gibShop.watching ? neutralPad() : { ...neutralPad(), fwd,right,lookX,lookY,density,densityHeld };
  }
  if (gamepad.lt>.06 && !gamepad.densityHeld && canSpray()) {
    const size=Number(gamepad.dup)-Number(gamepad.ddown);
    const fan=Number(gamepad.dright)-Number(gamepad.dleft);
    if (size || fan) adjustCap(size,fan);
    gamepad.dup=gamepad.ddown=gamepad.dleft=gamepad.dright=false;
  }
  // The guest title owns the pad before world input, including held triggers.
  const titlePad = titleControls() && !xr && !film;
  const padButtons = controller.previous.reduce((mask, down, i) => down ? mask | (1 << i) : mask, 0);
  const pressed = padFocused ? padButtons & ~lastPadButtons : 0;
  changingGame &= padButtons;
  const analog = gamepad.analog;
  const titleInput = titlePad && analog ? {
    ...analog, buttons:padButtons, bump:0, id:controller.id,
    colour:padColour({ id:controller.id, index:Number(controller.index) }),
  } : null;
  const gardenActive = !titlePad && gamePanel(dock?.face);
  let cartridgePad = null;
  if (titlePad) {
    // The title consumes the sticks before the usual activity check below.
    if (gamepad.fwd || gamepad.right || gamepad.lookX || gamepad.lookY || gamepad.lt > .06 || gamepad.rt > .06) inputAt = now;
    // X on release, so the four-button fullscreen chord keeps its meaning.
    if ((!steamSwitch.hidden || attract) && padFocused && analog) {
      const x = 1 << BUTTON.X;
      if (pressed & x) steamPressed = true;
      if (padButtons & ~x) steamPressed = false;
      if (pressed & (1 << BUTTON.B)) steamQR = false;
      if (steamPressed && !(padButtons & x)) { steamQR = !steamQR; steamPressed = false; }
    } else steamPressed = false;
    if (titleInput) {
      if (pressed) {
        titleBumpAt = now;
        if (sfx.ready) sfx.titleBump();
        else void sfx.wake().then(() => sfx.titleBump());
      }
      titleInput.bump = Math.max(0, 1 - (now-titleBumpAt)/320);
    }
    const {start,startHeld,worldGlass,debug,debugProgress,fullscreen,fullProgress,density,densityHeld} = gamepad;
    // Some browsers expose a pad for the first time on this press. Count
    // even a single frame of Start, while keeping Back + Start consumed.
    const firstStart = pressed === (1 << BUTTON.START) && !(padButtons & (1 << BUTTON.VIEW)) && !controller.both;
    gamepad = {...neutralPad(),start,startHeld:startHeld || firstStart,worldGlass,debug,debugProgress,fullscreen,fullProgress,density,densityHeld};
  } else if (gardenActive || gardenReleasing) {
    // The cartridge owns both sticks. Consume View and the jukebox buttons here,
    // including its delayed release, before Rax can see a tap or double tap.
    controller.viewDownAt = controller.viewTapAt = null;
    if (gardenActive && dock.way > 0 && keyPanel() === dock.face && analog) {
      if (pressed & (1 << BUTTON.VIEW)) comeOut();
      else if (dock.face===paintWall.panel) {
        const tilt=analog.LS[0] || analog.RS[0];
        if (gamepad.dleft || tilt<-.5) pointPaintChoice(0);
        else if (gamepad.dright || tilt>.5) pointPaintChoice(1);
        if (pressed & (1 << BUTTON.B)) paintShortcut(0);
        else if (pressed & (1 << BUTTON.A)) paintShortcut(1);
        else if (gamepad.use) choosePaint(paintPadAt(dock.cursor.x,dock.cursor.y));
      }
      // A bumper tapped alone changes cartridges. Chords and imported
      // games keep their own bindings. Swallow the tap until release.
      else if (!customGame() && pressed===padButtons &&
          (pressed===1<<BUTTON.LB || pressed===1<<BUTTON.RB)) {
        changingGame=pressed;
        stepGame(pressed===1<<BUTTON.LB ? -1 : 1);
      } else cartridgePad = oskiePad(analog, changingGame
        ? controller.previous.map((down,i)=>down && !(changingGame & (1<<i))) : controller.previous);
    }
    gardenReleasing = !!padButtons || !!(analog && (analog.LT > .06 || analog.RT > .06));
    gamepad = neutralPad();
  }
  let keyboardXTap = keyXPressed && !down && !xr && sheetOpen && !typing() && !chalkMode;
  keyXPressed = false;
  if (rcReady()) {
    if (player.rcDrive && (gamepad.cancel || gamepad.swap)) {
      pressRemote('back');
      gamepad.cancel=gamepad.swap=false;
    } else if ((keyboardXTap || gamepad.prompt) && (player.remote!=null || !wearing()) && pressRemote('drop')) {
      keyboardXTap=gamepad.prompt=false;
    } else if (gamepad.use && pressRemote('drive')) gamepad.use=false;
  }

  if (gamepad.zoomClick || (!gamepad.zoomHeld && !gamepad.zoomRelease)) boomSticked = false;
  // Capture the control's meaning before it acts (B may warp and X may leave a screen this frame).
  advanceWindow(now);
  const stone = wallStone(), door = doorAt(stone);
  wakeStone(canPressStone(door) ? stone : null);
  const fencing = heldKind()==='saber';
  const launcher = rocketFight();
  const hintContext = { drone: seat < 0, locked: !!lockOn, docked: !!dock, peer: !!aimedWarpPeer(),
    screen: !!aimedDisplay(), panel: !!panels.hot, gun: heldKind() === 'shoot', throwable: heldKind() === 'throw', nade: seat >= 0 && !!snapshot?.items?.some(it => it.holder === seat && tableNade(it)),
    swimming: !!player?.swimming, disabled: !!(player?.seaTicks || player?.frozen || player?.limp),
    noPaint: !dock && !liveBowl()?.bowlScheme && !paintWall.panel.hidden && !holding() && player?.alive &&
      paintWall.offer(player,view.aimForward(),stone),
    soccer: stone === 'soccer', obby: stone === 'wings' || stone === 'torch' ? stone : stone === 'campfire' ? 'fire' : stone === 'obby',
    flyingHeads: stone === 'flying-heads',
    cat: !stone && reachCat(), snowball: snowReady(),
    fuse: !stone && reachFuse(),
    // ❄️ (Said until this body has landed one.)
    snow: snowReady() && !snapshot?.snow?.scores?.[seat] ? (snowHandOf()?.[0] === HAND.hold ? 'throw' : !snowHandOf() && onSnow(player) ? 'make' : null) : null,
    door,
    saber: stone === 'saber' ? snapshot.duel?.holders.some(id=>id!=null) ? 'join' : 'take' :
      fencing ? snapshot.duel.startedAt == null ? 'wait' : 'fight' : null,
    rocketFight: stone === 'rocket' ? snapshot.duel?.holders.some(id=>id!=null) ? 'join' : 'take' :
      launcher,
    flower: stone === 'flower' ? snapshot.flower ? 'join' : 'wake' : null,
    spray: canSpray(), noodle: seat >= 0 && objects.some((o) => o.noodle && snapshot?.items?.some((it) => it.id === o.id && it.holder === seat)), item: !!holding(), stage: isBowl(room), third, bike: !!player?.bike, boat: !!player?.boat,
    board: player?.monowheel ? player.monowheel.type || 'monowheel' : null, air: player?.onGround === false,
    pipeAir: !!player?.monowheel?.pipe?.air, carryingGear: holding() || wearing(),
    cameraStick: false, fists: emptyHandsOnFoot() && !player.balloon && !wristControls(),
    vehicle: vehicleAction(), wrist:hasWrist(), povkite:hasPovkite(), canChooseDrone: canChooseDrone(), signedIn: !!selfMember?.handle, canTake: !isBowl(room) && !!selfMember?.canTakeBody,
    rope: player?.balloonGrip > 0, crown: !!player?.balloon && player.balloonGrip === 0, layout: controller.layout };
  const heldPadControls = ['A', 'B', 'X', 'Y', 'LB', 'RB', 'LT', 'RT', 'BACK', 'START', 'L3', 'R3', 'D^', 'Dv', 'D<', 'D>']
    .filter((_, i) => (i === 10 || i === 11) && controller.sticksChord ? false : i === 6 ? gamepad.lt > 0.06 : i === 7 ? gamepad.rt > 0.06 : controller.previous[i]);
  if (gamepad.fwd || gamepad.right) heldPadControls.push('LS');
  if (gamepad.lookX || gamepad.lookY) heldPadControls.push('RS');
  if (heldPadControls.length || (xr && (xr.jump || xr.walkPinch || xr.fwd || xr.right || xr.rays.some(ray => ray.down)))) noteSeatControl();
  if (gamepad.jump || Math.hypot(gamepad.fwd,gamepad.right)>.25) playHere();
  if (seatControlPending && now - lastSeatReport >= 1000 && send({type:'seat-active'})) {
    seatControlPending = false;
    lastSeatReport = now;
    if (seat >= 0) seatActiveAt = Date.now();
  }
  if (ff1Player) (tvWindow().raxSeatActive ??= {})[localSeat] = seat >= 0 ? seatActiveAt : null;
  // 🔀 With the wrist up (LB), the sticks change places (2026-11-29, @jeffrey: "the right stick becomes world movement and left stick becomes mouse movement … more intuitive"): the left stick, under the thumb that brought the wrist up, is its pointer, and the right one walks. Everything after this reads them as swapped.
  if (deckOut() && !xr) { const { fwd, right, lookX, lookY } = gamepad; Object.assign(gamepad, { fwd: -(lookY || 0), right: lookX || 0, lookX: right || 0, lookY: -(fwd || 0) }); }
  holdMeter = null; holdBusy = false; throwHint = null;
  // 🎮 A pad touched for the first time is named, bottom right over the controls, and what kind it is taken for (again if that changes: a pad with no sticks is known by its d-pad). The server is told once what it says of itself, so a kind not met before can be given its drawing (pad-art.mjs).
  if (controller.fresh) {
    padSaid = { text: controller.fresh.name, until: now + 5000 };
    const { id, layout, buttons, axes, mapping } = controller.fresh;
    if (!padsTold.has(`${id}|${layout}`)) {
      padsTold.add(`${id}|${layout}`);
      send({ type: 'pad', id, layout, buttons, axes, mapping });
    }
  }
  if (!xr) { xrTable = null; xrBody = false; }
  inHeadset = !!xr;
  if (xr) {
    stepXRView(xr);
    stepXRTap(xr, now);
    stepXRRide(xr, now);
    if (ws?.readyState === WebSocket.OPEN && snapshot) { stepGhost(xr, now); tellHands(xr, now); }
    yaw = xr.yaw; pitch = xr.pitch;
    // 🔫 In the body with something in hand, the right hand aims it and its curled index finger is the trigger (held: it fires as fast as the thing can).
    const aim = xrBody && seat >= 0 && holding() ? handAim(xr) : null;
    if (aim) { yaw = aim.yaw; pitch = clamp(aim.pitch, -85, 85); if (aim.pulled && !down) useQueued = true; }
    xr.heldAt = aim ? aim.hold : null; // (where the view draws the thing: in the real hand)
    inputAt = flownAt = now;
    if (!down) Object.assign(gamepad, { right: xr.right, fwd: xr.fwd || (xr.walkPinch && !screenFingers.size ? 0.42 : 0), jump: xr.jump });
  }
  // A held button or a resting stick must not take control back from a moving mouse.
  let padMoved = false;
  [gamepad.right, gamepad.fwd, gamepad.lookX, gamepad.lookY, gamepad.lt, gamepad.rt].forEach((axis, i) => {
    if (!axis) lastPadAxes[i] = 0;
    else if (Math.abs(axis - lastPadAxes[i]) > (i >= 4 ? .03 : .08)) {
      lastPadAxes[i] = axis;
      padMoved = true;
    }
  });
  if (padFocused && (padMoved || (padButtons & ~lastPadButtons))) useControls('pad');
  lastPadButtons = padButtons;
  if (padButtons || gamepad.fwd || gamepad.right || gamepad.lookX || gamepad.lookY || keys.size) inputAt = now;
  const buildReady = buildBodyReady();
  if (seat >= 0 && !buildReady) {
    if (prompt.open || radial.open) closeBuild();
    if (heldKind() === 'shoot') chalkMode = null;
  }
  if (gamepad.wrist && sheetOpen && !down && !joining() && !typing() && !radial.open && !chalkMode && !dock && seat >= 0 && player?.alive)
    watchTape('pad');
  // 🧱 The build line's clock: an asking unheard is said once more (the same note, lower), then given up with the failing two notes and its row saying so.
  for (const e of builds.tick()) {
    if (e.type === 'again') sfx.buildAsk(true);
    else {
      sfx.buildFail(e.build.id);
      prompt.busy = seat >= 0 && jobs.filter((j) => j.owner === owner).length >= 3;
    }
  }
  // Walking through chalk dusts it: the points within reach fall as motes
  // here at once, and the server cuts the strokes for everyone.
  if (CHALK && !practiceHere() && player && seat >= 0 && now - dustedAt > 120 && Math.hypot(player.vx || 0, player.vz || 0) > 0.5) {
    let fell = 0;
    chalkStrokes.forEach((strokes, s) => {
      (strokes || []).forEach((stroke) => {
        for (const p of stroke) {
          if (p.y < 2.2 && Math.hypot(p.x - player.x, p.z - player.z) < 0.5) {
            if (fell++ < 6) view.effect({ type: 'dust', at: p });
          }
        }
      });
    });
    if (fell) {
      dustedAt = now;
      send({ type: 'chalk-dust' });
    }
  }
  const sticksNow = sheetOpen && !!(gamepad.fwd || gamepad.right || gamepad.lookX || gamepad.lookY);
  if ((!sfx.ready && ((sticksNow && !sticksMoving) || (gamepad.startHeld && holds.start.since == null))) || gamepad.focus || gamepad.zoomClick || gamepad.use || gamepad.select || gamepad.jump || gamepad.prompt || gamepad.cancel || gamepad.start) void sfx.wake();
  sticksMoving = sticksNow;
  // ➡️ Right on the d-pad opens the $ (not while locked on, where it steps the lock, nor while typing); once open the d-pad moves in it.
  // Resolve Start on release so holding it never also takes a guest seat.
  {
    const h = holdTap(holds.start, gamepad.startHeld, now, HOLD_MS.leave);
    startProgress = h.since == null ? +h.fired : (now-h.since)/HOLD_MS.leave;
    if (h.fired) {
      if (sheetOpen && !blueprint) sfx.promptDing();
      leave();
    }
    else if (gamepad.start && h.tap && !dock && !prompt.open && !radial.open) {
      if (!titlePad) toggleWristPage('history');
      else if (canStartGuest() && send({type:'guest-play'})) tvTrial = true;
    }
  }
  const riding = seat >= 0 && hasCar() && inCar(player);
  if (gamepad.dright && !dock && !lockOn && !prompt.open && !radial.open) { toggleWristPage('history'); }
  if (gamepad.dleft && seat >= 0 && !dock && !lockOn && !prompt.open && !radial.open) bikeQueued = true;
  // A short Y gesture is resolved on release. A held gesture is consumed even
  // if a frame spans the threshold, the seat changes, or the pad disconnects.
  // Only the physical pad has a tap-to-camera shortcut.
  const padCameraRelease = gamepad.cameraRelease;
  if (keyY.down || keyY.pressed || keyY.released) gamepad = { ...gamepad, camera: gamepad.camera || keyY.pressed, cameraHeld: gamepad.cameraHeld || keyY.down, cameraRelease: gamepad.cameraRelease || keyY.released };
  keyY.pressed = keyY.released = false;
  if (gamepad.camera && !typing() && !radial.open) {
    cameraHeldAt = now;
    cameraAdjusted = false;
  }
  if (cameraHeldAt !== null) {
    if (typing() || radial.open || !(gamepad.cameraHeld || gamepad.cameraRelease)) cameraHeldAt = null;
    else {
      const canSwitch = seat >= 0 ? canChooseDrone() : !!selfMember?.canTakeBody;
      const held = now - cameraHeldAt >= HOLD_MS.drone;
      const cameraOpen = seat >= 0 ? bodyCameraControls() : !guestInBowl() && !dock && !replay && !xr && !down && !prompt.open && !wristControls();
      if (!keyY.down && gamepad.cameraHeld && cameraOpen && (cameraAdjusted || Math.abs(gamepad.fwd) > 0.15)) {
        cameraAdjusted = true;
        const dt = Math.min(.1, elapsed);
        if (seat >= 0) stickCameraZoom(-gamepad.fwd, dt, now, heldKind() === 'shoot');
        else wheelZoom = clamp(wheelZoom + gamepad.fwd * 1.55 * dt, 0, 1);
        gamepad = { ...gamepad, fwd: 0, right: 0 };
      }
      if (!cameraAdjusted && canSwitch && (gamepad.cameraHeld || held)) {
        holdBusy = true;
        holdOn(seat >= 0 ? 'drone' : 'body', cameraHeldAt, HOLD_MS.drone, now);
      }
      if (cameraAdjusted) {
        if (gamepad.cameraRelease) cameraHeldAt = null;
      } else if (held && gamepad.cameraRelease && !guestInBowl()) {
        cameraHeldAt = null;
        if (canSwitch) { if (seat >= 0) takeDrone(); else takeBody(); }
      } else if (gamepad.cameraRelease) {
        cameraHeldAt = null;
        if (guestControls() && padCameraRelease) {
          nextGuestShot();
        } else if (seat < 0) {} // (🚁 no view from behind a drone, 2026-12-10, @jeffrey: "make sure drones can't go into third person anymore")
        else if (reachRemote()) pressRemote('take');
        else if (vehicleAction()) bikeQueued = true;
        else if (player?.remote!=null) {}
        else if (room===STAGE && BARE_STAGE && !liveBowl()?.bowlScheme && !dock && !replay && !wristControls() && !holding() && buildReady)
          openRadial();
        else if (padCameraRelease) chooseThird(!third);
      }
    }
  }
  // 🔬 View held, up on the d-pad brings the density's number up (larger pixels, as ⌘+ does) and down brings it down, live (2026-12-31, @jeffrey: "can dpad up bring densite up"; up was sharper, the number falling. 2026-11-29: they did it bare; controller.mjs `density`. Bare, in the car they ride a floor, and in the $ they move): under the prompt the density is the page's (lib/rax-sheet.mjs), which clicks like a shutter as it changes.
  if (gamepad.density && !prompt.open && !radial.open) {
    changeDensity(gamepad.density);
  }
  if (gamepad.worldGlass) sfx.shutter(view.toggleWorldGlass('pad') ? 1 : -1);
  // 📏 View tapped behind a body steps the camera's distance (2026-12-06: L3 was that, and is the jump now); anywhere else it fills the screen, as it did.
  if (gamepad.swap && seat >= 0 && third && player?.alive && !dock && !wristControls() && !typing()) {
    boomLength = BOOM_STEPS.find(d => d > boomLength + .05) ?? (hasPovkite() ? POVKITE.near : BOOM_STEPS[0]);
    keepBoom();
  }
  else if (gamepad.fullscreen || gamepad.swap) fullScreen();
  // 🧰 Holding L3 and R3 toggles the debugging layer: the frame meter, where you stand in metres, the hitboxes (hitboxes.mjs), and the fences on the lines between rooms.
  if (debugStep < 0) debugLabel = statsShown ? 'hide debug' : 'show debug';
  // 🖥️ A + B + X + Y held is full screen (controller.mjs), on the same meter and clicks.
  if (debugStep < 0) fullLabel = document.fullscreenElement || document.webkitFullscreenElement ? 'leave full screen' : 'full screen';
  const exitPad = guestPad || gamepad;
  const debugHold = exitPad.signOutProgress != null && (guestPad || selfMember?.handle) ? { label: guestPad ? 'title' : 'log out', progress: exitPad.signOutProgress, chord: '([BACK] + [START])' }
    : gamepad.debugProgress != null ? { label: debugLabel, progress: gamepad.debugProgress }
    : gamepad.fullProgress != null ? { label: fullLabel, progress: gamepad.fullProgress } : null;
  const nextDebugStep = debugHold ? Math.floor(debugHold.progress * 5) : -1;
  if (nextDebugStep !== debugStep && nextDebugStep >= 0) {
    if (nextDebugStep === 0 && !sfx.ready) void sfx.wake();
    if (nextDebugStep === 5) sfx.ringPick(4);
    else sfx.ringMove(nextDebugStep * 2);
  }
  debugStep = nextDebugStep;
  if (gamepad.debug) toggleStats();
  if (exitPad.signOut) {
    if (guestPad) watchAsGuest();
    else signOut();
  }
  if (wristEntry) {
    if (down || xr || dock || radial.open || typing() || !player?.alive || player.bike || !sheetOpen || !padFocused) wristEntry = null;
    else if (gamepad.cancel) { wristEntry = null; gamepad.cancel = false; }
    else if (now - wristEntry.at >= HOLD_MS.wrist || (wristEntry.pad && !gamepad.wristHeld)) finishWristHold(now);
  }
  deathTick(now);
  const wristInput = !deathShow && deckOut() && !xr && !radial.open && !typing();
  if (wristInput) {
    if (gamepad.jump) wristHintUntil = now + 1250;
    if (watchingDeath()) {
      if ((gamepad.jump || gamepad.use) && reelPointer === null) {
        reelPointer = 'pad'; reel.pointer('touch', wristCursor);
      } else if (reelPointer === 'pad' && !gamepad.hold && !gamepad.triggerHeld) endReelPointer();
    } else if (gamepad.jump || gamepad.use) { if (gamepad.use) wristHintUntil = 0; pressWrist(); }
    gamepad = { ...gamepad, select: false, jump: false, hold: false, use: false };
  }
  if (dock?.id === 'panel:tower-dial' && dock.way > 0 && !typing() && !radial.open && (gamepad.dup || gamepad.ddown)) {
    dock.cursor = towerDial.stepCursor(dock.cursor.y, gamepad.dup ? -1 : 1, wristStations.length);
    panels.point({ panel: towerDialPanel, ...dock.cursor, t: dock.to.back });
  }
  // A mouse can leave a focused screen with no hover. A pad press owns the
  // dock cursor immediately, including its first frame after mouse input.
  if (dock?.way > 0 && !radial.open && !typing() && (gamepad.select || gamepad.use)) {
    const panel = panelOf(dock.id);
    if (panel) panels.point({panel,...dock.cursor,t:dock.to.back});
  }
  if (gamepad.use && pressWallStone()) gamepad = { ...gamepad, use: false };
  // A and RT both hold a panel at its cursor until the last button lifts.
  if (!radial.open && !typing() && !chalkMode && panelInReach() && (gamepad.select || gamepad.use)) {
    if (!padHolds) padHolds = pressPanel();
    gamepad = { ...gamepad, select: false, use: false, jump: false };
  }
  if (!radial.open && !typing() && (gamepad.select || gamepad.use) && (screenPress || pressScreen()))
    gamepad = { ...gamepad, select: false, use: false, jump: false };
  if (screenPress && (dock !== screenPress.dock || dock.way < 0 || !(gamepad.hold || gamepad.triggerHeld))) pointScreen('lift');
  if (padHolds && !gamepad.hold && !gamepad.triggerHeld) { padHolds = false; panels.release(); }
  // 🛗 In the car the d-pad rides a floor up or down.
  if (riding && gamepad.floorDirection && (gamepad.dup || gamepad.ddown || (padFloorRepeat && now >= padFloorRepeat))) {
    if (!padFloorRepeat || gamepad.dup || gamepad.ddown) padFloorStart = now;
    selectFloor(gamepad.floorDirection > 0 ? 'up' : 'down', now - padFloorStart);
    padFloorRepeat = now + (gamepad.dup || gamepad.ddown ? 300 : 140);
  } else if (!gamepad.floorDirection || !riding) padFloorRepeat = 0;
  const pad = touch.sample(canvas.clientWidth, canvas.clientHeight, now, !deckOut() && !guestInBowl());
  if (touch.look?.flight && (seat < 0 || player?.midlife) && sheetOpen && !down && !away && !resting && !document.hidden && !typing() && !radial.open && !dock && !deckOut()) pad.fwd = 1;
  if (pad.run && !radial.open) runToward(pad.run.x, pad.run.y, now);
  if (!touch.pinch) pinchCaught = false;
  if (pad.zoom && guestControls()) eyeZoom = guestZoom(eyeZoom * Math.exp(pad.zoom));
  else if (touch.pinch && pad.zoom) pinchBoom(pad.zoom);
  for (const event of pad.events) {
    if (event.type === 'run-end' && tapWalk?.run) tapWalk = null;
    if (event.type === 'tap' && !event.menu && !radial.open) {
      if (deckOut()) stowDeck();
      else if (guestInBowl() && !typing()) nextGuestShot();
      else if (touch.scheme === 'tap') tapOrder(event.x, event.y, now);
      else if (!holding() && snapshot?.headsRound && !snapshot.headsRound.result) tapOrder(event.x,event.y,now,true);
    }
    if (event.type === 'tap' && radial.open && event.menu) {
      pointRing(event.x,event.y,true);
    }
  }
  if (gamepad.cancel && !radial.open && !typing() && !chalkMode && !dock && !deckOut() && !lockOn &&
      (wheelZoom || aimMouse || keys.has('KeyZ') || (gamepad.lt > 0.06 && !ltCancelled))) {
    releaseAim();
    gamepad.cancel = false;
  }
  if (dock && gamepad.cancel && !radial.open && !prompt.open && !chalkMode) {
    releaseAim();
    comeOut();
    gamepad.cancel = false;
    sfx.ringBack();
  }
  if (seat < 0 && lockOn && gamepad.jump && !radial.open && !prompt.open && !chalkMode) { toggleOrbit(); gamepad.jump = false; } // 🛰️
  if (seat < 0 && gamepad.cancel && !radial.open && !prompt.open && !chalkMode) {
    if (!deckOut() && !dock) {
      const peer = aimedWarpPeer();
      if (peer || !lockOn) startWarp(peer);
      else selectTarget(null);
      gamepad.cancel = false;
    }
  }
  // ⎋ (B is the first step back, as Escape is: gone in to the wrist it only comes out, and is spent.)
  if (deckOut() && gamepad.cancel) { stowDeck(); releaseAim(); sfx.ringBack(); gamepad.cancel = false; }
  // 🚶 (With the wrist up the sticks are swapped where they are read: the right walks, the left is the wrist's pointer.)
  const canLock = !guestInBowl() && !typing() && !radial.open && !wristControls();
  const lockEye = seat < 0 ? freecam : player?.alive ? player : null;
  // Start the deliberate remove chord over your own build. Looking away
  // cancels it, even if the reticle lands on a different build.
  const ownBuild = canLock && seat >= 0 && player?.alive && padFocused && sheetOpen &&
    !down && !dock && !lockOn && !prompt.open && !prompt.busy && !chalkMode &&
    !player.bike && !player.monowheel && !holding() && owner && focusObject?.owner === owner &&
    !focusObject.wall && !focusObject.aimTarget && !focusObject.item ? focusObject.id : null;
  const removeChord = gamepad.backHeld && gamepad.focusHeld;
  if (removeChord && gamepad.cancel && ownBuild) {
    holds.remove.id = ownBuild;
    gamepad.cancel = false;
  }
  if (!removeChord || holds.remove.id !== ownBuild) holds.remove.id = null;
  const removing = padHold('remove', holds.remove, !!holds.remove.id, HOLD_MS.remove);
  if (removing.fired) send({ type: 'remove', objectId: holds.remove.id });
  if (lockEye && canLock && padFocused && controller.id && !down && sheetOpen && !holds.remove.id) {
    if (gamepad.focus) { combatHoldAt = now; combatHeld = false; }
    if (gamepad.focusHeld && combatHoldAt !== null && now - combatHoldAt >= 180 && !dock) {
      const target = nearestEnemy(true);
      if (target && lockOn?.id !== target.id) {
        selectTarget(target.id, false, true);
        const dx = target.x-lockEye.x, dy = target.y-lockEye.y, dz = target.z-lockEye.z;
        yaw = (Math.atan2(dx,dz)*180/Math.PI + 360) % 360;
        pitch = clamp(Math.atan2(dy,Math.hypot(dx,dz))*180/Math.PI,-85,85);
      }
      if (target) combatHeld = true;
    }
    if (!gamepad.focusHeld && combatHoldAt !== null) {
      if (!combatHeld && padFocused) {
        // Aimed displays take the tap. Hold still targets an enemy. A drone uses X.
        if (dock || (seat >= 0 && aimedDisplay())) pressLock();
        else if (canHunt() || padLockMode) {
          padLockMode = !padLockMode;
          try { localStorage.setItem('rax:pad-lock', padLockMode ? 'on' : 'off'); } catch {}
          sfx.capsLock(padLockMode);
          if (padLockMode) {
            rbReturn = {yaw,pitch,seat,room,life:player?.life,expires:now+RB_DOUBLE_TAP_MS};
            capsHeldUntil = 0;
            const target = nearestSelectable();
            if (target || lockOn) selectTarget(target?.id || null, true, true, true);
          }
          if (!padLockMode) {
            if (lockOn) selectTarget(null);
            if (rbReturn && combatHoldAt<=rbReturn.expires && now-combatHoldAt<180 &&
                rbReturn.seat===seat && rbReturn.room===room && rbReturn.life===player?.life) {
              yaw=rbReturn.yaw;pitch=rbReturn.pitch;
              if (seat<0) Object.assign(freecam,{yaw,pitch});
            }
            rbReturn=null;
          }
        }
      }
      combatHoldAt = null;
    }
  } else {
    combatHoldAt = null;
  }
  if (keyboardXTap) gamepad.prompt = true;
  // X in a drone operates a screen. General targeting belongs to RB.
  if (seat < 0 && gamepad.prompt && canLock && !prompt.open && !chalkMode) {
    if (dock) comeOut();
    else if (focusObject && faceOf(focusObject.id)) selectTarget(focusObject.id);
  }
  if (lockOn && (gamepad.dright || gamepad.dleft)) cycleLock(gamepad.dright ? 1 : -1);
  {
    const lockedOn = !!lockOn && seat >= 0 && !prompt.open && !radial.open && !prompt.busy;
    if (fencing && !dock && !radial.open && !typing()) gamepad.cancel = false;
    if (lockedOn && gamepad.cancel) {
      selectTarget(null);
      sfx.ringBack();
      gamepad.cancel = false;
    }
  }
  if (radial.open) {
    const left = Math.hypot(gamepad.right, gamepad.fwd),
      right = Math.hypot(gamepad.lookX, gamepad.lookY);
    if (controller.id && (pointerSource==='pad' || Math.max(left,right)>.5)) {
      const before = radial.selected;
      if (controller.layout !== 'standard') radial.point(gamepad.lookX || gamepad.right, gamepad.fwd || -gamepad.lookY); // (a pad with no sticks: its d-pad is half of each)
      else if (left >= right) radial.point(gamepad.right, gamepad.fwd);
      else radial.point(gamepad.lookX, -gamepad.lookY);
      if (radial.selected !== before && radial.selected >= 0) sfx.ringMove(radial.selected);
    }
    if (gamepad.select && radial.selected >= 0) pickRadial(radial.selected);
    if (gamepad.prompt && !submitPrompt(false)) sfx.refuse();
    if (gamepad.cancel) backRadial();
    gamepad.jump = gamepad.select = gamepad.prompt = gamepad.cancel = false;
  }
  if (gamepad.cancel && player?.monowheel && !prompt.open && !radial.open && !chalkMode && !typing() && !dock && !wristInput) gamepad.cancel = false; // 🛹 (B on the board is the held crouch, below; tricks are the stick flicked in the air: skateboard.mjs)
  if (gamepad.cancel) {
    // B cancels your build while its square or object is highlighted.
    const highlighted = jobs.some((j) => j.owner === owner && ((focusObject && focusObject.id === j.objectId) || (floorAim && Math.hypot(-18 + floorAim.i * 2 + 1 - j.x, -18 + floorAim.j * 2 + 1 - j.z) < 2.5)));
    // (Only where there was something to cancel, 2026-11-29: a B that cancelled nothing still closed the build and let the mouse go, so a hand with a mouse in it lost its look.)
    const building = seat >= 0 && (prompt.busy || highlighted), asking = prompt.open || radial.open;
    if (building) send({ type: 'cancel-build' });
    if (building || asking) { closeBuild(); document.exitPointerLock(); }
    else if (!chalkMode && !typing() && !dock && !flat() && !wristInput && seat >= 0 && player?.alive && !player.bike) {
      posturePresses++;
      sitPressAt = now;
      if (player.trampoline || player.swimming || player.layout || player.prone) {
        crouchToggled = sitWasCrouched = false;
      } else if (!player.onGround) sitWasCrouched = false;
      else if (!crouchToggled) { crouchToggled = true; sitWasCrouched = false; }
      else sitWasCrouched = true;
    }
  }
  if (chalkMode) {
    if (gamepad.prompt) {
      submitChalk();
      gamepad.prompt = false;
    }
    if (gamepad.cancel) {
      chalkMode = null;
      gamepad.cancel = false;
      sfx.ringBack();
    }
  }
  // 🔫 With a gun in hand the right trigger is a trigger: it has a travel, a point where it breaks (TRIGGER_BREAK) and the shot goes, and it must be let back past TRIGGER_RESET before it will break again. No shot from a trigger rested on, none from one held. Its pressure over the last second is kept for the view to draw.
  if (platformSlab() && sheetOpen) {
    // 🪧 …and the billboard runs its KidLisp (the west wall's machinery, stood on a building's side): asked for once, the handle's newest piece if the site will say, else the one named.
    if (room === STAGE && !billboardAsked && !PLAIN_ROOF) { // (no billboard and no clock's face on a plain roof: its piece is not run)
      billboardAsked = true;
      billboardCodes = BILLBOARD.codes; billboardShown = -1; // (one a minute, in turn, by the room's clock, so everyone sees the same one)
    }
    if (room === STAGE && billboardCodes.length) {
      const turn = Math.floor((roomUTC()) / 60000) % billboardCodes.length;
      if (turn !== billboardShown) { billboardShown = turn; setWalls({ west: billboardCodes[turn] }, BILLBOARD_RES); }
    }
  }
  const fallSlab = platformSlab();
  const fallsHere = fallSlab?.ship || (!isBowl(room) && (room === DIVE_ROOM || fallSlab));
  const depth = seat >= 0 && fallsHere ? fallDepth(player, TOWER_DROP, fallSlab?.ship, !!snapshot?.trampBowl) : null;
  if (depth !== null) sfx.fallScream(depth, 'own', null, -player.vy, !!player.swimming);
  else if (!sfx.waterCry('own', player)) sfx.fallScream(null);
  const swim = seat >= 0 && player?.midlife;
  if (!swim) swimChimed = false;
  if (swim?.phase === 'sink' && swim.elapsed >= swimWarning && !swimChimed) {
    swimChimed = true;
    sfx.midlifeChime();
  }
  // ⏱️ What a body sets off is heard when its picture gets there, not when the wire says so (2026-12-19, @jeffrey: "make sure things like the pads and triggerables dont get ahead of the player smoothing and movement"): the others are drawn a few steps behind their newest word, and more on a link that clumps, so a hop or a fall read off the newest snapshot sounded before the body left the ground.
  const soundCast = sheetOpen && snapshot && (fallsHere || !isBowl(room))
    ? shownCast(snapshot.players, seat, i => shownBody(i, playback.tick ?? snapshot.tick, now, false).p) : null;
  sfx.otherFalls(fallsHere ? soundCast : null, seat, TOWER_DROP, fallSlab?.ship, !!snapshot?.trampBowl);
  sfx.otherHops(!isBowl(room) ? soundCast : null, seat); // 🐇 (everyone else's jumps, where they jump)
  voxFrame(now);
  const gunHeld = seat >= 0 && heldKind() === 'shoot', rt = gamepad.rt || 0;
  if (snapshot?.balloons && sfx.ready) sfx.prepareRack();
  if (snapshot?.jungle && sfx.ready) sfx.prepareJungle();
  if (sfx.ready && isBowl(room) && !focusedBowl() && !liveBowl()?.bowlScheme && !snapshot?.flower && atFlower(player)) sfx.flowerMusic.prepare();
  const firearm = gunHeld ? snapshot?.items?.find(it=>it.holder===seat) : null;
  const gunAmmo = firearm?.ammo;
  const revolver = revolverId(firearm?.id), beretta = berettaId(firearm?.id), sidearm = sidearmOf(firearm?.id);
  const emptyGun = gunAmmo===0 || !!firearm?.reloadUntil;
  const officeCombat = room === STAGE && inTowerOffice(player) && snapshot?.officePatrol?.phase === 'active';
  const flowerGun = gunHeld && isFlowerGun(heldItem()?.id);
  const safety = gunHeld && !beretta && !flowerGun && !emptyGun && !officeCombat && !heldRocket() && (!snapshot?.glassSafeOff?.includes(seat) && ((snapshot?.training && snapshot.training.seat!==seat) || (snapshot?.gunSafe ?? (snapshot?.heads?.length === 0))));
  if (!firingKeys.size && !mouseFiring && rt <= TRIGGER_RESET) safetyHeld = false;
  // An RT press on a window must be released before a new SMG can fire.
  if (windowStep && rt > TRIGGER_RESET) safetyHeld = true;
  const screenHasControls = wristControls() || wristInput || !!dock || !!screenPress || padHolds;
  if (screenHasControls) {
    firingKeys.clear();
    useQueued = mouseFiring = false;
    if (rt > TRIGGER_RESET) safetyHeld = true;
  }
  const schemeAtHand = pointerSource === 'mouse' && freeCursor && mouseAt
    ? schemeScreenChoice(view.aimOrigin(),view.aimRay(mouseAt.x,mouseAt.y)) || schemeScreenChoice()
    : schemeScreenChoice();
  const canReach = player?.remote==null && (!!schemeAtHand || (!focusedBowl() && practiceHere() && seat >= 0 && !holding() && player?.alive && !player.bike));
  const canPunch = !focusedBowl() && emptyHandsOnFoot() && !player.balloon && (controller.id || officeFists()) && sheetOpen && !down && !away &&
    !resting && !document.hidden && !screenHasControls && !typing() && !radial.open && !chalkMode && !replay && !xr;
  if (!canPunch) punchQueued = 0; // 👊 (One punch, the right hand's, on RT: LT threw a left until 2026-12-06, @jeffrey: "no need for a left handed punch".)
  const snowHand = snowReady() && sheetOpen && !down && !away && !document.hidden && !screenHasControls && !typing() && !radial.open && !chalkMode && !replay && !deathShow;
  if ((gunHeld || canReach || canPunch || snowHand) && controller.id && !screenHasControls) {
    if (trigger(rtState, rt).fired && !safetyHeld && !typing() && !radial.open && !chalkMode) {
      if (schemeAtHand) selectSchemeRow(schemeAtHand);
      else useQueued = true;
      if (canPunch && !schemeAtHand) punchQueued |= 2;
      if (canReach || canPunch) safetyHeld = true;
      else if (!safety) rtFiredAt = now;
    }
    rtArmed = !rtState.down;
    rtCurve.push(rt); if (rtCurve.length > 64) rtCurve.shift();
    // 🔊 The squeeze is heard: a thin tone that climbs with the pressure, tight as the break comes, and gone as the trigger is let back.
    sfx.squeeze(!gunHeld || safety ? 0 : rt, TRIGGER_BREAK, rtArmed);
  } else { rtState.down = rt > TRIGGER_RESET; rtArmed = !rtState.down; if (rtCurve.length) rtCurve = []; sfx.squeeze(0, TRIGGER_BREAK, true); }
  if (gamepad.use && !screenHasControls && seat >= 0 && !typing() && !radial.open && !chalkMode && holding() && !(gunHeld && controller.id))
    useQueued = true;
  // 🔫 An SMG goes on firing while the trigger, the key or the button is down (the server paces it: match.mjs AUTO_SECONDS). The trigger is down from its break until it is back under its reset, the same two points as a single shot's (2026-11-29: it also went on from 0.5, the browser's "pressed"); the key only if its press was a use and not a lock.
  const nade = !schemeAtHand && seat >= 0 && player?.alive && snapshot?.items?.find(it => it.holder === seat && tableNade(it));
  if (!nade || screenHasControls || typing() || radial.open || chalkMode || down || dropQueued || !sheetOpen) nadeGrip = null;
  else {
    const pulling = !!(firingKeys.size || mouseFiring || rt > TRIGGER_BREAK);
    const released = !firingKeys.size && !mouseFiring && rt <= TRIGGER_RESET;
    if (nadeGrip?.id !== nade.id) nadeGrip = {id:nade.id, armed:released, since:null, released:false};
    if (released) {
      if (nadeGrip.since !== null) nadeGrip.released = true;
      nadeGrip.since = null;
      nadeGrip.armed = true;
    } else if (pulling && nadeGrip.armed && nadeGrip.since === null && !nadeGrip.released) {
      nadeGrip.since = now;
      nadeGrip.armed = false;
    }
  }
  const pullingNade = nadeGrip?.since != null;
  const drawPower = pullingNade ? nadePower(now - nadeGrip.since) : 0;
  const continuingFire = gunHeld && !emptyGun && !safety && !safetyHeld && !screenHasControls && heldAuto() &&
    !typing() && !radial.open && !chalkMode && !dock && (firingKeys.size || mouseFiring || (controller.id && rtState.down));
  const throwingSnow = snowHand && (firingKeys.size || mouseFiring || (controller.id && rtState.down));
  if (safety) {
    if (useQueued && player?.alive && !wristInput) safetyClick(now);
    if (firingKeys.size || mouseFiring || rtState.down) safetyHeld = true;
    useQueued = false;
  }
  // Keyboard and pad X share a press edge. Holding it through a drop
  // must not also drop the next item or step off the board.
  if (seat >= 0 && !prompt.open && !chalkMode && !radial.open && !screenHasControls && !typing()) {
    const carried = holding() || wearing();
    if (gamepad.prompt && player?.highBar) {
      // A late dismount must never drop worn gear after landing.
      gamepad.prompt=false;
      barDropQueued=true;
    } else if (gamepad.prompt && (carried || ridingBoard())) {
      gamepad.prompt = false;
      dropQueued = true;
      if (carried && !fencing && !launcher && (rtState.down || firingKeys.size || mouseFiring || useQueued)) {
        throwQueued = true;
        useQueued = false;
        nadeGrip = null;
      }
    } else if (carried && !fencing && !launcher && (firingKeys.size || mouseFiring || (controller.id && rtState.down))) {
      throwHint = firingKeys.size || mouseFiring ? '{x}' : '[X]';
    }
  }
  const meleeLock = third && lockOn && emptyHandsOnFoot() && !dock;
  // Bring the horizon up on the way down. Looking or aiming takes over.
  if (arrivalPitch !== null) {
    if (!player?.alive || dock || lockOn || typing() || sightsUp() ||
        touch.look || touch.pinch || pad.dx || pad.dy || pitch !== arrivalPitch) arrivalPitch = null;
    else {
      const t = player.skyEntry ? clamp((player.y - CFG.eyeHeight) / 18, 0, 1) : 0;
      pitch = -9 + (SKY_ENTRY_PITCH + 9) * t*t*(3-2*t);
      arrivalPitch = t > 0 ? pitch : null;
    }
  }
  const cameraStick = false; // (🦘 the left stick held in no longer moves the camera: 2026-12-06, @jeffrey: "we need to remove L3 as camera distance function now too". It is the jump. The wheel, a pinch and Y are the camera's.)
  if (!prompt.open) {
    const dragScale = touch.fingerInput && !wristInput ? TOUCH_LOOK_GAIN : touch.scheme === 'tap' && !wristInput ? LOOK.tap : LOOK.drag;
    yaw = (yaw - pad.dx * dragScale + 360) % 360;
    pitch = clamp(pitch - pad.dy * dragScale, -85, 85);
    if (stickOwnsAim && !gunHeld) { wheelZoom = 0; stickOwnsAim = false; }
    if (cameraStick && gamepad.lookY) {
      stickCameraZoom(gamepad.lookY, Math.min(.1, elapsed), now, gunHeld);
      boomSticked = true;
    }
    if (cameraStick && third && gamepad.lookX) {
      boomOrbit = ((boomOrbit - gamepad.lookX * 160 * Math.min(0.1, elapsed) + 540) % 360) - 180;
      boomSticked = true;
    } else if (!meleeLock && (!cameraStick || !third) && boomOrbit) {
      boomOrbit *= Math.exp(-Math.min(0.1, elapsed) * 7);
      if (Math.abs(boomOrbit) < 0.2) boomOrbit = 0;
    }
    if (deckOut()) {
      const dt = Math.min(0.1, elapsed);
      wristCursor = { x: clamp(wristCursor.x + gamepad.lookX * 1.6 * dt, -1, 1), y: clamp(wristCursor.y - gamepad.lookY * 1.6 * dt, -1, 1) };
      if (reelPointer === 'pad' && (gamepad.lookX || gamepad.lookY)) reel.pointer('draw', wristCursor);
    }
    else if (!dock && (!lockOn || meleeLock) && !cameraStick) {
      const dt = Math.min(0.1, elapsed) / focusZoom;
      // 🎯 Turning far: with the stick held hard across (past TURN_RIM) the turn grows over a quarter of a second to twice, and falls back the moment the stick comes in. Inside the rim nothing is added or smoothed: the stick's place is the turn's speed, at once. Up and down are slower than across, and never boosted.
      if (player?.monowheel && third) {
        const blend = 1 - Math.exp(-12 * dt);
        skateOrbitX += (gamepad.lookX - skateOrbitX) * blend;
        skateOrbitY += (gamepad.lookY - skateOrbitY) * blend;
        yaw = (yaw - skateOrbitX * 165 * dt + 360) % 360;
        pitch = clamp(pitch - skateOrbitY * 90 * dt, -76, 70);
      } else {
        turnHeld = (gamepad.lookRim || 0) > TURN_RIM ? Math.min(TURN_RAMP, turnHeld + Math.min(0.1, elapsed)) : 0;
        const ramp = turnHeld / TURN_RAMP, boost = 1 + TURN_BOOST * ramp * ramp * (3 - 2 * ramp);
        yaw = (yaw - gamepad.lookX * LOOK.stickYaw * boost * dt + 360) % 360;
        pitch = clamp(pitch - gamepad.lookY * LOOK.stickPitch * dt, -85, 85);
      }
    }
    // Arrow keys turn and tilt at a steady rate for mouse-free play.
    const turnX = Number(keys.has('ArrowRight')) - Number(keys.has('ArrowLeft')),
      turnY = Number(keys.has('ArrowDown')) - Number(keys.has('ArrowUp'));
    // (Slower with the lens closed, as the stick and the mouse are; not at a screen, where the arrows are its pointer.)
    const arrowDt = (swim || room === GIB_ROOM) && !dock ? 0 : Math.min(0.1, elapsed) / (dock ? 1 : focusZoom);
    yaw = (yaw - turnX * LOOK.arrowYaw * arrowDt + 360) % 360;
    pitch = clamp(pitch - turnY * LOOK.arrowPitch * arrowDt, -85, 85);
    if (player?.monowheel?.type === 'skateboard' && player.alive && !xr && !dock && !lockOn && !deckOut() && !radial.open && !replay && !lockGlide && !reducedMotion.matches) {
      // 🎥 The camera follows the board (skateboard.mjs skateCamera); a look given by hand is kept for a moment, then it comes round behind again.
      if (gamepad.lookX || gamepad.lookY || pad.dx || pad.dy || turnX || turnY || cameraStick) manualOrbitUntil = now + 1400;
      if (!third && now > manualOrbitUntil && (gamepad.fwd > .48 || keys.has('KeyW'))) {
        yaw += ((player.yaw - yaw + 540) % 360 - 180) * (1 - Math.exp(-5 * Math.min(.1, elapsed)));
      }
      if (third && now > manualOrbitUntil) { const cam = skateCamera(player, yaw, pitch, Math.min(.1, elapsed)); yaw = cam.yaw; pitch = clamp(cam.pitch, -76, 70); }
    }
    // Capture the direction at the click, even if the stick recentres
    // before the next input tick. Displays and boards keep their own L3.
    if (gamepad.zoomClick) l3DownAt = now;
    const l3 = gamepad.zoomClick && bodyCameraControls() && !screenHasControls;
    const onFoot = !player?.bike && !player?.boat && !player?.balloon && !player?.swimming && !flat();
    if (l3 && onFoot && player.onGround && (gamepad.fwd || gamepad.right)) {
      dashQueued = { fwd: gamepad.fwd, right: gamepad.right };
    }
    if (l3 && skating()) jumpFromFeet();
    else if (seat >= 0 && (gamepad.jump || (l3 && !onFoot)) && !screenHasControls && !radial.open) {
      queueJump();
    }
    if (gamepad.zoomRelease && (now - l3DownAt >= 500 || !bodyCameraControls() || screenHasControls)) {
      boomSticked = false;
    }
  }
  if (!cameraStick && !meleeLock) moveTargetCursor(elapsed);
  if (screenPress) pointScreen('draw');
  const yawBefore = yaw, pitchBefore = pitch;
  const tick = playback.sample(simNow);
  const renderedBalloons = practiceHere() ? sampleBalloons(history, tick) : null;
  const renderedHeads = creatures.sample(simNow);
  const officePatrol = sampleOfficePatrol(history,tick);
  const survival = sampleSurvival(history,tick);
  if (officeCombat && !replay && sheetOpen && !document.hidden && sfx.ready) {
    for (const soldier of officePatrol?.soldiers || []) {
      const beat = Math.floor((soldierStride(soldier,tick/HZ)+Math.PI/2)/Math.PI);
      const previous = soldierSteps.get(soldier.id);
      if (previous !== undefined && beat !== previous && soldier.speed > .3)
        sfx.noise(.065,{place:{x:soldier.x,y:soldier.y-CFG.eyeHeight,z:soldier.z},volume:.035,from:430,to:95});
      soldierSteps.set(soldier.id,beat);
    }
  } else soldierSteps.clear();
  const flowerPaint = snapshot?.flower ? {} : null;
  const flowerParts = flowerPaint ? flowerTargets(snapshot.flower, tick/HZ, flowerPaint) : [];
  updateAimTargets(now, simNow, renderedHeads, renderedBalloons,tick/HZ,officePatrol,flowerParts,survival);
  const opponent = rival(snapshot?.duel,seat);
  if (opponent == null) facedDuel = null;
  else if (facedDuel !== snapshot.duel.startedAt && !dock && !typing() && aimTargets.has('seat:'+opponent)) {
    tapWalk = tapShot = null;
    selectTarget('seat:'+opponent,false,false,true);
    facedDuel = snapshot.duel.startedAt;
  }
  const offlineEyes = snapshot?.offlineEyes && new Set(snapshot.offlineEyes);
  const shotActors = flowerGun ? flowerParts : gunHeld && !launcher ? [...aimTargets.values()].filter(a => !a.vehicle && !a.body) : [];
  if (gunHeld && !flowerGun && !launcher && isBowl(room)) {
    const tv = tvEye && now-tvEye.at<1200 ? droneAt(tvEye,now) : null;
    for (const lens of cameraLenses(members,i=>i===seat ? player : snapshot?.players[i],worldClock/1000,half(),offlineEyes,tv))
      shotActors.push({id:'lens:'+lens.key,lens});
  }
  sightGlide = null;
  if (lockGlide) {
    const t = Math.min(1, (now - lockGlide.at) / 280), e = 1 - (1 - t) ** 3, turn = ((lockGlide.y1 - lockGlide.y0 + 540) % 360) - 180;
    yaw = (lockGlide.y0 + turn * e + 360) % 360;
    pitch = lockGlide.p0 + (lockGlide.p1 - lockGlide.p0) * e;
    if (t < 1) sightGlide = { x: lockGlide.sx + (canvas.clientWidth / 2 - lockGlide.sx) * e, y: lockGlide.sy + (canvas.clientHeight / 2 - lockGlide.sy) * e };
    else lockGlide = null;
  }
  const sight = freeSight();
  cursorAim = !!sight;
  let sightTarget = null, aimedBoss = null;
  if (gunHeld && (sight || (!lockOn && snapshot?.boss && player?.alive))) {
    const {origin, dir:ray} = sight ? {origin:view.aimOrigin(), dir:view.aimRay(sight.x, sight.y, true)}
      : actionRay({...player,yaw,pitch});
    if (origin && ray) {
      const players = flowerGun || survival ? [] : launcher ? snapshot.players.map((p,i)=>i===opponent ? p : null) : snapshot.players;
      const contact = shotContact(origin, ray, { objects:solids(), time:snapshot.tick/HZ, half:half(), open:openEdges(),
        slab:platformSlab(), actors:shotActors, players, seat, identify:true });
      if (sight) sightTarget = contact || along(origin,ray,160);
      aimedBoss = contact?.actorId;
    }
  }
  const shotHeads = shotActors.filter(actor => actor.id.startsWith('head:') || (survival && actor.id.startsWith('zombie:')) || actor.flowerPart != null);
  if (lockOn && (!canTarget(lockOn.id) || (lockOn.pad && !lockOn.keyboard && reachableActorDistance(lockOn.id) === null))) {
    if (lockOn.lastSpot && !aimTargets.has(lockOn.id)) {
      lockFell = { ...lockOn.lastSpot, at: now };
      capsHeldUntil = 0;
    }
    const next = lockOn.lastSpot && !autoLocking() && nearestEnemy();
    selectTarget(next?.id || null, false, true);
  }
  if (lockOn && (player || seat < 0)) {
    const target = spotOf(lockOn.id), from = player || freecam; // (a drone turns its eye to it)
    if (!target) selectTarget(null);
    // 🎮 (2026-12-02, @jeffrey: "rb sort of goes wild … when no enemies are on screen … spinning in air"): an auto-lock (Caps Lock, or RB on
    // a pad) does not turn the eye of a rider steering a board; and no lock turns it round a thing nearly straight
    // under or over them, whose bearing swings right round at every small move.
    else if (!deckOut() && !tapShot && !(lockOn.keyboard && player?.bike)) {
      const dx = target.x - from.x, dz = target.z - from.z, dy = target.y - from.y;
      const level = fencing ? clamp((Math.hypot(dx,dz)-.1)*3,0,1) : clamp((Math.hypot(dx,dz)-.6)/2.4,0,1);
      const wantYaw = (Math.atan2(dx, dz) * 180) / Math.PI;
      const wantPitch = fencing ? clamp(Math.atan2(dy+.46,Math.hypot(dx,dz))*180/Math.PI,-28,28) :
        (Math.atan2(dy, Math.hypot(dx, dz)) * 180) / Math.PI;
      const cameraYaw = yaw + (meleeLock ? boomOrbit : 0);
      const bearingError = ((wantYaw - cameraYaw + 540) % 360) - 180;
      const dyaw = meleeLock ? Math.sign(bearingError) * Math.max(0, Math.abs(bearingError)-20) : bearingError;
      const k = 1 - Math.exp(-elapsed * (meleeLock ? 3 * (1 - Math.min(1,Math.hypot(gamepad.lookX,gamepad.lookY))) : lockOn.aimTarget && combatHeld ? 32 : 8));
      const glass = touch.active && touch.scheme === 'tap';
      yaw = (yaw + (glass ? tapTurn(dyaw, elapsed) : dyaw * k) * level + 360) % 360;
      pitch = clamp(pitch + (glass ? tapTurn(wantPitch - pitch, elapsed) : (wantPitch - pitch) * k), -85, 85);
    }
  }
  // 🎥 The eye carried to a screen and back, and a drone up to what it locked on to; its servos are heard only while it is.
  {
    const heard = carry(elapsed, now, Math.abs(((yaw - yawBefore + 540) % 360) - 180) + Math.abs(pitch - pitchBefore));
    sfx.servo(Math.max(heard.lens, focusStep(elapsed)), heard.travel, heard.turn);
    sfx.rcMotor(!replay && player?.rcDrive ? rcCars()?.[player.remote] : null,now);
    whirr = heard;
  }
  if (elapsed > 0.25) presentation.reset(player);
  debt += Math.min(0.1, elapsed) * simulationRate;
  last = now;
  if (seat >= 0 && (keys.size || gamepad.fwd || gamepad.right || gamepad.lookX || gamepad.lookY || pad.fwd || pad.right || pad.dx || pad.dy))
    activeSeconds += Math.min(0.1, elapsed);
  const connected = ws?.readyState === WebSocket.OPEN && snapshot && stale !== room;
  const pictured = connected || (snapshot && stale === room); // 🧊 (an outage: the room as last seen is still drawn)
  let spectatorShot = null;
  let droneThrust = 0, manualFlight = false;
  // A provisional spectator seat during an update must not move the
  // camera to the guest overview or another player's eyes.
  const keepView = roomUpdate.joining && stale === room && pausedView;
  const ownMirror = !keepView && !xr && !film && !held && selfMember?.canTakeBody ? ownBodySeat() : -1;
  // 👻 (A ghost keeps to the body it rides in while that body lives, then takes the first living one.)
  const ghost = !keepView && ownMirror < 0 && !xr && (bowlEye() ||
    (room !== STAGE && seat < 0 && connected && !joining() && !!selfMember && (!selfMember.handle || (camFollow && room === JUNGLE_ROOM)) &&
      !film && !held && !addressVisit && !(myEye && snapshot?.training?.eye === myEye)));
  const trailGuest = !!camFollow && room === JUNGLE_ROOM && seat < 0 && connected && !xr; // 🎥 (a camera on the trail: trail-cam.mjs. It does not lean on `ghost`, which the LIVE operator rewrites for the bowl alone.)
  watchOnly = ghost || ownMirror >= 0;
  if (!ghost || !snapshot) ghostOf = -1;
  else if (!members.some(m => m.seat === ghostOf && liveSubject(m))) {
    if (ghostOf >= 0 && room === STAGE) camLostAt = now;
    ghostOf = members.find(liveSubject)?.seat ?? -1;
  }
  // 🎥 A page that only looks on goes where the game is: to the trail when bodies are on it, and home when they are gone.
  // (The TikTok LIVE operator goes only when it says it can: window.liveTrail, toolchain/tv/rax-live RAX_TV_TRAIL=1.)
  if ((ghost || trailGuest) && !focusedBowl() && connected && !joining() && !query.has('film') && !xr && !visitPaint && !visitJukebox &&
      (camFollow || (globalThis.liveSubjectSeat ? !!globalThis.liveTrail : !selfMember?.handle)) &&
      guestMode !== 'nopaint' && guestMode !== 'jukebox' && !guestPair?.userCode && !guestPair?.checking) {
    const to = cameraRoom({ room, home: HOME_ROOM, here: members.filter(liveSubject).length, there: snapshot.away?.bodies || 0,
      sinceMoved: now - camMovedAt, followedLeft: now - camLostAt < 2500 });
    if (to !== room && (room === JUNGLE_ROOM ? camFollow : HOME_ROOM === STAGE && room === STAGE)) {
      camFollow = to === JUNGLE_ROOM && (selfMember?.handle || globalThis.liveSubjectSeat ? 'signed' : true); camMovedAt = now; camLostAt = 0; // (signed in, it asks only to watch there: a handle would be given a body)
      setTimeout(() => travel(to, false), 0); // (after this frame: the room's last picture is still being drawn)
    }
  }
  // Keep the entry camera until the room resolves a cold entry.
  const bowlGuest = ghost && room === STAGE && (!entryView || !!gate || (connected && selfMember && !joining()));
  if (!bowlGuest || globalThis.liveSubjectSeat) guestPose = hopping = null;
  if (!bowlGuest || globalThis.liveSubjectSeat) eyeZoom = 1;
  if (bowlGuest && locked()) document.exitPointerLock();
  if (watchOnly && (lockOn || dock)) selectTarget(null);
  if (!bowlGuest || (ghostOf < 0 && guestMode === 'chase')) guestMode = 'orbit';
  if (bowlGuest && !focusedBowl() && (visitPaint || visitJukebox) && connected && !joining() && !globalThis.liveSubjectSeat &&
      snapshot?.stageScheme==='practice' && atPool() && !liveBowl()?.bowlScheme) {
    guestMode=visitPaint ? 'nopaint' : 'jukebox';
    visitPaint=visitJukebox=visitGarden=false;
    hopping=null;
  }
  if (guestMode==='nopaint' || guestMode==='jukebox') ghostOf=-1;
  // A trial waiting for a seat has already given up its QR. Once the
  // guest returns to the eye we know this isn't a gate between rooms.
  const needsPair = seat < 0 && !selfMember?.trial && gate === 'account' && !held && !film && sheetOpen;
  guestPair = pairDesk.want(ws, needsPair, now, tvTrial === false && room === STAGE);
  const tvOrbit = bowlGuest && guestMode === 'orbit' && titleControls() && !steamQR && !guestPair?.userCode && !guestPair?.checking;
  const walker = tvGuest(now, tvOrbit ? ghostOf : -1, members, snapshot?.players);
  if (walker >= 0 && walker !== ghostOf) {
    hopping = guestPose && !reducedMotion.matches ? { from: guestPose, at: now } : null;
    ghostOf = walker;
  }
  // Keep the code alive behind the film. Give it a full interval on screen
  // after any input, pairing request, change of viewer or render stall.
  const canTour = tvOrbit && guestPair && !guestPair.needsHandle && connected && !joining() && elapsed < 1 &&
    sheetShown && !document.hidden && !reducedMotion.matches && !down && !signal.shown &&
    !typing() && !radial.open && !deckOut() && !dock && !replay && !xr;
  attract = tvAttract(now, inputAt, canTour && {
    eye: tvEye && droneAt(tvEye, now), seat: ghostOf, cast: members.filter(liveSubject),
    body: i => shownBody(i, tick, now).p ?? snapshot.players[i], state: snapshot,
    walk: WALK, aspect: canvas.width / Math.max(1, canvas.height), heads: renderedHeads, ocean,
  });
  if (attract) hopping = guestPose = null;
  // Ask each socket when this page starts or stops being a signed-out TV
  // title. A new socket starts without it, so it is asked again.
  const wallWs = connected && titleControls() && room === STAGE && !guestPair?.userCode && !guestPair?.checking ? ws : null;
  if (wallWs !== wallAsked) {
    if (wallWs) { if (send({ type: 'stream-wall', on: true })) wallAsked = wallWs; }
    else {
      if (wallAsked === ws) send({ type: 'stream-wall', on: false });
      wallAsked = wallTold = null;
      wall.clear();
    }
  }
  const countsWs = connected && !wallWs && room === STAGE && seat < 0 &&
    (globalThis.liveBadge || (guestPair && !selfMember?.signedIn && !guestPair.userCode && !guestPair.checking)) ? ws : null;
  if (countsAsked !== countsWs) {
    if (countsAsked === ws) send({type:'stream-counts',on:false});
    countsAsked = countsWs && send({type:'stream-counts',on:true}) ? countsWs : null;
    signCounts = null;
  }
  const mirrorSeat = bowlGuest ? -1 : ownMirror >= 0 ? ownMirror : ghostOf;
  // The TikTok operator installs its subject picker and mirror cuts above.
  // Override both during a wrist shot, including the spatial audio subject.
  let wristShot = null, zoomShot = null, groupShot = null;
  if (globalThis.liveSubjectSeat && !members.some(m => m.seat === ghostOf && m.screenFocus && liveSubject(m))) {
    const host = globalThis.station?.host;
    const onAir = bowlGuest && !globalThis.liveStandby;
    const active = onAir && host >= 0 && !deviceDownLeft(host, now) &&
      members.some(m => m.seat === host && m.handle === 'jeffrey' && liveSubject(m));
    wristShot = liveWristShot(active && devices.get(host), snapshot?.players[host], now);
    zoomShot = liveZoom.shot(now, i => onAir && members.some(m => m.seat === i && liveSubject(m)));
    if (zoomShot) {
      const i = zoomShot.seat;
      wristShot = zoomWristShot(zoomShot.outside && !deviceDownLeft(i, now) && devices.get(i), snapshot.players[i], now, true);
    } else if (onAir && !wristShot) {
      wristShot = watches.shot(now, i => {
        if (devices.has(i) || deviceDownLeft(i, now) || !members.some(m => m.seat === i && liveSubject(m))) return null;
        return shownBody(i, tick, now).p;
      });
    }
    const pick = zoomShot?.seat ?? wristShot?.wristSeat ?? ghostOf;
    const follow = liveFollow(now, onAir ? pick : -1, bowlGuest ? members : [],
      snapshot?.players, i => shownBody(i, tick, now).p, WALK);
    if (follow?.locked) {
      wristShot = zoomShot = null;
      ghostOf = follow.seat;
      if (globalThis.station) globalThis.station.subject = ghostOf;
      globalThis.livePOV = globalThis.liveStandby = false;
      groupShot = follow.shot;
    } else if (zoomShot || wristShot) {
      ghostOf = globalThis.station.subject = zoomShot?.seat ?? wristShot.wristSeat;
      globalThis.livePOV = !wristShot;
    } else if (onAir && ghostOf >= 0) {
      const cast = members.filter(liveSubject);
      groupShot = liveGroup(now, cast, i => shownBody(i, tick, now).p ?? snapshot.players[i],
        snapshot.items, WALK, canvas.width / Math.max(1, canvas.height), renderedHeads, snapshot.training);
      groupShot ??= follow?.shot;
      if (groupShot) globalThis.livePOV = false;
    }
  }
  const mirrorBody = trailGuest ? -1 : attract?.seat ?? zoomShot?.seat ?? (groupShot ? -1 : mirrorSeat);
  const useMirror = !wristShot && mirrorBody >= 0;
  if (player || useMirror || bowlGuest || gate || room !== STAGE) entryView = null;
  document.body.classList.toggle('body-mirror', ownMirror >= 0);
  if (useMirror) {
    following = ownMirror >= 0;
    if (ownMirror >= 0 && (followSaid?.ws !== ws || !followSaid.on)) {
      followSaid = { ws, on: true, auto: true };
      send({ type: 'follow', on: true, auto: true });
    }
    const body = snapshot && shownBody(mirrorBody, playback.tick ?? snapshot.tick, now).p;
    if (body) {
      freecam = { ...freecam, x: body.x, y: body.y, z: body.z, vx: 0, vy: 0, vz: 0 };
      yaw = body.yaw;
      pitch = body.pitch;
    }
  } else if (trailGuest) {
    const lead = trailLead(members.filter(liveSubject).map(m => shownBody(m.seat, tick, now).p ?? snapshot.players[m.seat]));
    spectatorShot = trailShot(lead, worldClock / 1000);
    ({ yaw, pitch } = spectatorShot);
    Object.assign(freecam, { x: spectatorShot.x, y: spectatorShot.y, z: spectatorShot.z, yaw, pitch, vx: 0, vy: 0, vz: 0 });
  } else if (bowlGuest) {
    const subject = ghostOf >= 0 ? shownBody(ghostOf, tick, now).p : null;
    const target = attract?.shot ?? wristShot ?? groupShot ?? guestShot(guestMode, subject, worldClock / 1000, half(), ghostOf);
    spectatorShot = hopping && !reducedMotion.matches ? guestHop(hopping.from, target, now - hopping.at, guestPose.yaw) : target;
    if (spectatorShot === target) hopping = null;
    if (!attract && !globalThis.liveSubjectSeat) guestPose = spectatorShot;
    ({ yaw, pitch } = spectatorShot);
    Object.assign(freecam, { x: spectatorShot.x, y: spectatorShot.y, z: spectatorShot.z, yaw, pitch, vx: 0, vy: 0, vz: 0 });
    const shared = selfMember?.guestView, zoom = sharedZoom(eyeZoom);
    if (connected && selfMember && !selfMember.handle && !joining() &&
        (shared?.mode !== guestMode || shared.subject !== ghostOf || (shared.zoom ?? 1) !== zoom) && now - guestViewAt >= 200) {
      if (send({ type: 'guest-view', in: room, mode: guestMode, subject: ghostOf, zoom })) guestViewAt = now;
    }
    droneRoll = 0;
    touring = null;
    following = false;
  } else if (seat < 0 && !watchOnly && !crashed && connected && !joining()) {
    // 🛫 Nobody at the stick for a while, over the plaza: the drone takes itself on its tour (flyover.mjs). Any key, stick or look gives it back.
    const flown = !dock && !nearing && !warp && !orbiting ? agentSurface.drive(freecam, now, room) : null;
    const moving = flown || keys.size || gamepad.fwd || gamepad.right || gamepad.lookX || gamepad.lookY || gamepad.focusHeld || gamepad.lt > 0.06 || gamepad.rt > 0.06 || gamepad.hold || pad.fwd || pad.right || pad.dx || pad.dy;
    if (moving) inputAt = now;
    // (A look given by hand, mouse or finger, shows as a turn the follow did not make.)
    if (moving || (followLook && (Math.abs(yaw - followLook.yaw) > 0.01 || Math.abs(pitch - followLook.pitch) > 0.01))) flownAt = now;
    followLook = null;
    // 🚫 A drone left alone no longer goes after its own handle's body (2026-12-06, @jeffrey: "lets not have the drone auto follow the player … players shouldn't have drones following them all the time"). ?follow asks for it.
    following = query.has('follow') && !addressVisit && !!selfMember?.canTakeBody && !dock && !lockOn && !nearing && !query.has('film') && !held && !warp && now - flownAt > FOLLOW_AFTER_MS;
    // The room is told, so the drone is brought along when the body goes to another room (server.mjs `follow`).
    const followSeat = following ? ownBodySeat() : -1;
    const followed = followSeat >= 0 ? shownBody(followSeat, playback.tick ?? snapshot.tick, now).p : null;
    if (!followed?.alive) followFlight = null;
    const handsOff = !addressVisit && sheetOpen && !dock && !lockOn && !nearing && !film && !held && !typing() && !radial.open && !inHeadset && !warp;
    const idle = handsOff && !following && now - inputAt > IDLE_MS;
    const homeIdle = room === HOME_ROOM && myEye && handsOff && !deckOut() &&
      !followed?.alive && !ownLostFans && now - inputAt > FOLLOW_AFTER_MS;
    // (🪞 … and whether it flies itself at all, following or idle: a drone nobody is flying is not drawn on the screen its own handle walks on. 2026-12-06, @jeffrey: "my drone shouldnt be always following me".)
    const auto = following || idle || homeIdle || !!flown;
    if (followSaid?.ws !== ws || followSaid.on !== following || followSaid.auto !== auto) { followSaid = { ws, on: following, auto }; send({ type: 'follow', on: following, auto }); }
    let formation = false;
    if (((idle || ghost) && selfMember && !selfMember.handle) || homeIdle) {
      const inPlay = balls.filter(b => simNow - b.at < 4000 && Math.hypot(b.vx || 0, b.vy || 0, b.vz || 0) > 0.3);
      const action = actionShot(snapshot, inPlay, canvas.width / Math.max(1, canvas.height));
      if (homeIdle) {
        const peers = [...drones.values()].filter(d => d.room === room && now - d.at < 2000);
        spectatorShot = homeDroneShot(myEye, peers, worldClock / 1000);
        formation = true;
        // Keep the flight over the tower; when play starts, turn the cameras to it.
        if (action && (snapshot.players.some(p => p?.alive) || snapshot.heads?.length || inPlay.length || snapshot.rockets?.length)) {
          Object.assign(spectatorShot, {lx: action.lx, ly: action.ly, lz: action.lz});
        }
      } else spectatorShot = action;
    }
    if (ghost && !spectatorShot) {
      const a = worldClock / 9000;
      spectatorShot = { x: 15 * Math.sin(a), y: 6.5, z: 15 * Math.cos(a), lx: 0, ly: 1.2, lz: 0 };
    }

    const trainingEye=snapshot?.training?.eye===myEye && myEye && snapshot?.practiceDrone;
    if (trainingEye && !dock && !xr) {
      const [,x,y,z,heading]=trainingEye, f=direction(heading,0);
      freecam={...freecam,x:x-f.x*1.8,y:y+.65,z:z-f.z*1.8,vx:0,vy:0,vz:0};
      yaw=heading;pitch=-12;
    } else if (followed?.alive) {
      touring = null;
      // 🚁 It flies after the body as a drone does, never set down beside it: behind it and a little over it while it walks, looking where it looks; and when it has stood a moment, round it in a slow circle, looking at it.
      const dt = Math.min(0.1, elapsed), was = followFlight;
      const pace = was && dt ? Math.hypot(followed.x - was.x, followed.z - was.z) / dt : 0;
      const stoodAt = pace > 0.4 || !was ? now : was.stoodAt;
      const round = smooth((now - stoodAt - 1500) / 2500); // 0 walking → 1 circling
      const behind = ((followed.yaw + 180) * Math.PI) / 180;
      // (The circle is taken up from wherever the drone already is about the body.)
      let angle = round > 0 ? (was?.round > 0 ? was.angle + dt * 0.3 : Math.atan2(freecam.x - followed.x, freecam.z - followed.z)) : behind;
      const rise = 0.32 + 0.1 * round, len = Math.hypot(1, rise);
      const out = { x: Math.sin(angle) / len, y: rise / len, z: Math.cos(angle) / len };
      const origin = { x: followed.x, y: followed.y + 0.15, z: followed.z };
      const far = Math.max(0.5, Math.min(3.4 + 0.8 * round, airFrom(origin, out, 4.5) - 0.3)); // (never the far side of a wall)
      const to = { x: origin.x + out.x * far, y: origin.y + out.y * far, z: origin.z + out.z * far };
      followFlight = { x: followed.x, z: followed.z, stoodAt, round, angle };
      // Flown there: it leans into the way it must go and takes a moment to get up to speed, faster the further it has to come.
      const gx = to.x - freecam.x, gy = to.y - freecam.y, gz = to.z - freecam.z, gap = Math.hypot(gx, gy, gz);
      // (Lazily, 2026-11-27: it closes the gap at twice the gap a second, not three and a half, and comes up to that speed over most of a second, so a body's quick steps and turns are followed in one long line and not in jerks.)
      const top = clamp(gap * 1.5, 8, 70), want = Math.min(top, gap * 2) / (gap || 1), kv = 1 - Math.exp(-dt * 2.4);
      const vx = (freecam.vx || 0) + (gx * want - (freecam.vx || 0)) * kv, vy = (freecam.vy || 0) + (gy * want - (freecam.vy || 0)) * kv, vz = (freecam.vz || 0) + (gz * want - (freecam.vz || 0)) * kv;
      // The eye: where the body looks while it walks, at the body while circling (and while still a way off).
      const head = { x: followed.x - freecam.x, y: followed.y - freecam.y, z: followed.z - freecam.z };
      const at = Math.max(round, smooth((gap - 4) / 6));
      const atYaw = (Math.atan2(head.x, head.z) * 180) / Math.PI, atPitch = (Math.atan2(head.y, Math.hypot(head.x, head.z)) * 180) / Math.PI;
      const wantYaw = followed.yaw + ((((atYaw - followed.yaw + 540) % 360) - 180) * at);
      const wantPitch = clamp(followed.pitch - 8 + (atPitch - (followed.pitch - 8)) * at, -85, 85);
      const turn = ((wantYaw - yaw + 540) % 360) - 180, kl = 1 - Math.exp(-dt * 2.6); // (the eye comes round after the body's, unhurried)
      yaw = (yaw + turn * kl + 360) % 360;
      pitch = clamp(pitch + (wantPitch - pitch) * kl, -85, 85);
      freecam = { ...freecam, x: freecam.x + vx * dt, y: freecam.y + vy * dt, z: freecam.z + vz * dt, vx, vy, vz, yaw, pitch };
      droneRoll -= Math.round(droneRoll / (2 * Math.PI)) * 2 * Math.PI;
      droneRoll += (clamp(-turn * 0.012, -0.3, 0.3) - droneRoll) * (1 - Math.exp(-dt * 3));
      followLook = { yaw, pitch };
    } else if (orbiting && (orbiting.id !== lockOn?.id || keys.has('KeyW') || keys.has('KeyA') || keys.has('KeyS') || keys.has('KeyD') || Math.abs(gamepad.fwd) > 0.2 || Math.abs(gamepad.right) > 0.2 || Math.abs(gamepad.lookX) > 0.2 || Math.abs(gamepad.lookY) > 0.2)) {
      orbiting = null; // 🛰️ (let go: the next frame flies as before)
    } else if (orbiting) {
      touring = null;
      const c = spotOf(orbiting.id), dt = Math.min(0.1, elapsed);
      if (c) {
        orbiting.angle += dt * Math.min(0.9, 4 / orbiting.radius); // (a lap in about half a minute close in, slower far out)
        const ease = Math.min(1, (now - orbiting.at) / 900), k = 1 - Math.exp(-dt * (2 + 6 * ease));
        const to = { x: c.x + Math.sin(orbiting.angle) * orbiting.radius, y: c.y + orbiting.height, z: c.z + Math.cos(orbiting.angle) * orbiting.radius };
        for (const axis of ['x', 'y', 'z']) freecam[axis] += (to[axis] - freecam[axis]) * k;
        const dx = c.x - freecam.x, dz = c.z - freecam.z;
        yaw += (((Math.atan2(dx, dz) * 180 / Math.PI - yaw) % 360 + 540) % 360 - 180) * k;
        pitch += (Math.atan2(c.y - freecam.y, Math.hypot(dx, dz)) * 180 / Math.PI - pitch) * k;
        droneRoll *= 1 - k;
        Object.assign(freecam, { yaw, pitch, vx: 0, vy: 0, vz: 0 });
        inputAt = now; // (not left to the idle tour)
      } else orbiting = null;
    } else if (warp?.peerId && !warp.moved) {
      freecam.vx = freecam.vy = freecam.vz = 0; // hold here until the peer’s new view is known
    } else if (spectatorShot) {
      touring = null;
      const dt = Math.min(0.1, elapsed), k = 1 - Math.exp(-dt * 3);
      const to = spectatorShot;
      const gap = Math.hypot(to.x - freecam.x, to.y - freecam.y, to.z - freecam.z);
      const travel = formation && gap > 0 ? Math.min(k, 12 * dt / gap) : k;
      for (const axis of ['x', 'y', 'z']) {
        const step = (to[axis] - freecam[axis]) * travel;
        freecam[axis] += step;
        freecam['v' + axis] = formation && dt > 0 ? step / dt : 0;
      }
      const dx = to.lx - freecam.x, dz = to.lz - freecam.z;
      yaw += (((Math.atan2(dx, dz) * 180 / Math.PI - yaw) % 360 + 540) % 360 - 180) * k;
      pitch += (Math.atan2(to.ly - freecam.y, Math.hypot(dx, dz)) * 180 / Math.PI - pitch) * k;
      droneRoll *= 1 - k;
      Object.assign(freecam, { yaw, pitch });
    } else if (idle && room === 'lobby') {
      // The tour is worked out from what there is to see now (flyover.mjs), when the drone is let go and again at the end of each lap: what was built, or who came in, since is on the next one.
      if (!touring || now > touring.until) {
        const again = !!touring;
        tour = flyover(roofNow(), { sights: sightsNow(), planet: PLANET });
        // (Taken up gently: for four seconds it eases from where it was to where the tour is. A new lap begins where the last one ended.)
        const clock = again ? 0 : nearestOnTour(tour, freecam);
        touring = { at: now, from: { ...freecam }, clock, until: now + (tour.seconds - clock) * 1000 };
      }
      const dt = Math.min(0.1, elapsed), t = touring.clock + (now - touring.at) / 1000, to = tour.at(t);
      const ease = Math.min(1, (now - touring.at) / 4000), e = ease * ease * (3 - 2 * ease);
      const x = touring.from.x + (to.x - touring.from.x) * e, y = touring.from.y + (to.y - touring.from.y) * e, z = touring.from.z + (to.z - touring.from.z) * e;
      const vx = dt ? (x - freecam.x) / dt : 0, vy = dt ? (y - freecam.y) / dt : 0, vz = dt ? (z - freecam.z) / dt : 0;
      freecam = { ...freecam, x, y, z, vx: (freecam.vx || 0) * 0.8 + vx * 0.2, vy: (freecam.vy || 0) * 0.8 + vy * 0.2, vz: (freecam.vz || 0) * 0.8 + vz * 0.2 };
      // The eye turns to what the tour looks at, the short way, unhurried; and banks a little into its turn.
      const wantYaw = (Math.atan2(to.lx - x, to.lz - z) * 180) / Math.PI, wantPitch = (Math.atan2(to.ly - y, Math.hypot(to.lx - x, to.lz - z)) * 180) / Math.PI;
      const dyaw = ((wantYaw - yaw + 540) % 360) - 180, k = 1 - Math.exp(-dt * 2.2);
      const glass = touch.active && touch.scheme === 'tap';
      yaw = (yaw + (glass ? tapTurn(dyaw, elapsed) : dyaw * k) + 360) % 360;
      pitch = clamp(pitch + (glass ? tapTurn(wantPitch - pitch, elapsed) : (wantPitch - pitch) * k), -85, 85);
      droneRoll += (clamp(-dyaw * 0.012, -0.35, 0.35) - droneRoll) * (1 - Math.exp(-dt * 2));
    } else if (dock || (nearing && !(keys.has('KeyW') || keys.has('KeyA') || keys.has('KeyS') || keys.has('KeyD') || gamepad.fwd || gamepad.right || pad.fwd || pad.right))) {
      touring = null; // 🖥️ carried (`carry`): in to a screen, or up to what it has locked on to, until its own stick asks otherwise
    } else {
      touring = nearing = null;
      manualFlight = true;
      // Level out any banking left by the automatic tour.
      droneRoll *= Math.exp(-Math.min(0.1, elapsed) * 1.2);
      // 🦾 Looking on, the words-and-calls surface flies the drone as it would walk a body (agent.mjs).
      if (Number.isFinite(flown?.yaw)) yaw = flown.yaw;
      if (!typing() && !radial.open && !panels.hot && !screenHasControls && !xr && !down) {
        const pressure = clamp(((gamepad.rt || 0) - 0.025) / 0.975, 0, 1); // (no pad, no trigger: 0, not NaN — a NaN here put every padless drone nowhere, 2026-11-30)
        droneThrust = pressure ** 1.35;
      }
      if (droneThrust > 0 && !boostWasDown) sfx.boostPulse();
      const demand = keys.has('KeyE') ? 1 : droneThrust; // RT is the drone boost.
      boostPressure += (demand - boostPressure) * (1 - Math.exp(-Math.min(0.1, elapsed) * (demand > boostPressure ? 9 : 5)));
      const { forward, right } = droneAxes(keys, gamepad.fwd + pad.fwd + (flown?.fwd || 0), gamepad.right + pad.right + (flown?.right || 0));
      const was = freecam;
      if (!crashed) freecam = moveFreecam(
        { ...freecam, yaw, pitch },
        {
          fwd: clamp(forward || right || flown ? forward : droneThrust, -1, 1),
          right: clamp(right, -1, 1),
          up: 0,
          boost: boostPressure, lostFans:ownLostFans, time:now/1000,
        },
        elapsed * simulationRate,
        // 🌬️ The air where the eye is, in the world's metres at this moment.
        !addressVisit && weather && freecam.y >= 0 ? airAt(weather, freecam.x + (placeOf(room)?.x || 0), freecam.y, freecam.z + (placeOf(room)?.z || 0), Date.now() / 1000, { day: sun(skyPhase()) }) : null, // (no wind inside the planet)
        // 🕳️ Under the land the planet is hollow (freecam.mjs); a floor of the tower, and a game's arena, are only floors.
        !aloft(room) && !scheme(),
      );
      // A walking player can brush a hovering drone aside, even when its pilot is still.
      if (!crashed && !warp && !dock && !xr) for (const body of snapshot?.players || []) {
        if (!body?.alive || freecam.y < body.y - 1.8 || freecam.y > body.y + .35) continue;
        const dx = freecam.x - body.x, dz = freecam.z - body.z, distance = Math.hypot(dx, dz);
        if (distance >= .8) continue;
        const nx = distance > .001 ? dx / distance : 1, nz = distance > .001 ? dz / distance : 0;
        freecam.x += nx * (.8 - distance); freecam.z += nz * (.8 - distance);
        freecam.vx += nx * 0.7; freecam.vz += nz * 0.7;
      }
      // 💥 (Only a drone flown: not on its way home, docked, warping, in a headset or a game's own screen.)
      const hit = !crashed && !warp && !dock && !xr && !scheme() && !film && connected && droneHit(was, freecam); // (🎬 a film's camera is no drone: put in a body's eyes it would crash into that body, and the crash camera would take the shot for the respawn)
      if (hit) {
        watchDroneDeath(hit, now, true);
        send({ type: 'crash', x: hit.x, y: hit.y, z: hit.z, solid: !!hit.solid });
      }

    }
  }
  if (!manualFlight) boostPressure = 0;
  chaseMix += (Number(droneView && seat < 0) - chaseMix) * (1 - Math.exp(-Math.min(0.1, elapsed) * 9));
  boostWasDown = droneThrust > 0;
  // 👀 Someone looking on tells the room where their eye is, a few times a
  // second and only when it has moved, so maps can show who is overhead.
  if (seat < 0 && !watchOnly && !crashed && !(warp && !warp.moved) && connected && !joining() && sheetOpen && !inHeadset && now - lookAt > 100) { // (👻 nor does a ghost: it is nobody's drone) // (👻 a headset says no eye: it is its hands, not a drone) // (ten times a second: the room draws it as a drone)
    // 🥽 In a headset the eye is the head: where it has moved to from the drone's own place (immersive.mjs offset), not the place alone.
    const eyeAt = xr?.offset ? { x: freecam.x + xr.offset[0], y: freecam.y + xr.offset[1], z: freecam.z + xr.offset[2] } : freecam;
    const flight = manualFlight && !warp && !xr && !held && !film
      ? (keys.has('KeyE') || droneThrust > 0.08 ? 'boost' : 'fly') : null;
    const said = `${flight || ''} ${eyeAt.x.toFixed(1)} ${eyeAt.y.toFixed(1)} ${eyeAt.z.toFixed(1)} ${Math.round(yaw / 5)}`;
    // (Said again every second though nothing moved: the room forgets an eye it has not heard of for four, and a drone that hangs still, or a head that only turns a little, was gone from everyone's picture.)
    const nearBalloon = flight && snapshot?.balloons?.some(b =>
      Math.hypot(eyeAt.x - b.x, eyeAt.y - b.y, eyeAt.z - b.z) < b.r + 2);
    if (nearBalloon || said !== lookSaid || now - lookAt > 1000) {
      lookSaid = said;
      lookAt = now;
      send({ type: 'look', x: eyeAt.x, y: eyeAt.y, z: eyeAt.z, yaw, pitch, ...(flight && { flight }) });
      try { sessionStorage.setItem('rax-eye', JSON.stringify({ room, x: freecam.x, y: freecam.y, z: freecam.z, yaw, pitch, at: Date.now() })); } catch {}
    }
  }
  // 🛸 A body tells the room where its device is while it is out behind it (view.device(): the camera's own place), ten times a second as it moves and twice a second still; and once that it has docked.
  if (launchedEye && (!connected || now - launchedEye.at > 2000)) launchedEye = null;

  if (launchingDrone) {
    if (seat < 0 || !connected || joining()) launchingDrone = false;
    else if (!canLaunchFromWrist() || view.deviceProgress() >= 1) enterDrone();
  }
  const povkite = hasPovkite();
  const wearer = snapshot?.players?.[seat];
  const wristReady = hasWrist() && !wearer?.tabFit && !wearer?.paxPull;
  if (seat >= 0 && !wristReady) {
    launchingDrone = false;
    launchedEye = null;
    wheelCamera = null;
    wheelOwed = 0;
    if (!povkite) third = thirdBeforeLock = false;
    if (wristControls()) stowDeck();
  }
  if (third && droneIsOpponent()) { third = false; wheelCamera = null; } // 🛸 (it is attacking you: through your own eyes until the training is over)
  if (third && wristReady && deviceDownLeft(seat, now)) third = false;
  if (seat >= 0 && connected && !joining() && now - deviceAt > 100) {
    const at = (wristReady || (povkite && third)) && sheetOpen && !replay && !document.hidden && !inHeadset ? view.device() : null;
    const said = at ? `${povkite} ${at.x.toFixed(1)} ${at.y.toFixed(1)} ${at.z.toFixed(1)} ${Math.round(at.yaw / 5)} ${Math.round(at.pitch / 5)}` : '';
    if (said !== deviceSaid || (at && now - deviceAt > 500)) {
      deviceSaid = said; deviceAt = now;
      const r = (n) => Math.round(n * 100) / 100;
      send(at ? { type: 'device', ...(povkite && {kite:true}), x: r(at.x), y: r(at.y), z: r(at.z), yaw: Math.round(at.yaw), pitch: Math.round(at.pitch) } : { type: 'device', out: false });
    }
  } else if (seat < 0) deviceSaid = '';
  if (seat >= 0 && connected && !joining() && !selfMember?.trial) {
    // Share only public room displays, never a private window or wrist.
    const visible = player?.alive && dock?.way > 0 && sheetOpen && !document.hidden && !down && !replay && !xr &&
      (bankPanels.includes(dock.face) || dock.face === towerDialPanel || yardPanels.includes(dock.face) || dock.id.startsWith('screen:'));
    const id = visible ? dock.id : null;
    if ((id || focusSaid) && (!id || now-focusAt >= 100)) {
      const round = n => Math.round(n*32)/32;
      const focus = id && {id,zoom:round(focusZoom),peekX:round(dock.peekX),peekY:round(dock.peekY)};
      if (!focus || now-focusAt >= 500 || focusSaid?.id !== id || focusSaid.zoom !== focus.zoom ||
          focusSaid.peekX !== focus.peekX || focusSaid.peekY !== focus.peekY) {
        if (send({type:'screen-focus',in:room,id,...focus})) { focusSaid=focus; focusAt=now; }
      }
    }
  } else focusSaid=null;
  const probe = connection.probe(
    performance.now(),
    ws?.readyState === WebSocket.OPEN && ws.bufferedAmount < 2048,
  );
  if (probe) send(probe);
  // 🦾 What the words-and-calls surface holds (agent.mjs): a stick, and a yaw while it walks somewhere.
  const driven = agentSurface.drive(player, performance.now(), room);
  if (Number.isFinite(driven?.yaw)) { yaw = driven.yaw; inputAt = performance.now(); }
  const manualMove = !!(keys.size || pad.fwd || pad.right || gamepad.fwd || gamepad.right || driven);
  const gesture = touch.look || touch.run || touch.pinch || touch.pressed.size || screenFingers.size;
  if (gesture || pad.dx || pad.dy || manualMove || gamepad.lookX || gamepad.lookY) manualLookUntil = now + 850;
  const playing = player?.alive && seat >= 0 && sheetOpen && !down && !away && !resting && !document.hidden &&
    !typing() && !radial.open && !chalkMode && !deckOut() && !wristEntry && !replay && !dock && !xr;
  if (!playing || manualMove || pad.dx || pad.dy || now > tapShot?.until) tapShot = null;
  if (tapShot) {
    const target = tapShot.point || aimTargets.get(tapShot.id);
    if (!target || (!gunHeld && heldKind() !== 'throw')) tapShot = null;
    else {
      const turn = tapAngles(player, target, yaw, pitch);
      const aim = error => Math.sign(error) * Math.min(Math.abs(error), 150 * Math.min(elapsed, 0.1));
      yaw = (yaw + aim(turn.yaw) + 360) % 360;
      pitch = clamp(pitch + aim(turn.pitch), -85, 85);
      if (Math.max(Math.abs(turn.yaw), Math.abs(turn.pitch)) < 1) {
        if (nade && nadeGrip) nadeGrip.released = true;
        else useQueued = true;
        tapShot = null;
      }
    }
  }
  if (player?.highBar && !third && !xr && !replay) yaw=barLookYaw(yaw,player.highBar.facing);
  let tapped = tapWalkStep(now, elapsed, manualMove || !playing);
  if (!sight && !tapped && !tapShot && playing && gunHeld && pointerSource !== 'pad' && touch.active && touch.scheme === 'tap' && isBowl(room) &&
      !fixedCamera() && !player.bike && !flat() && !riding && now >= manualLookUntil && document.hasFocus()) {
    const target = railTarget();
    if (target) tapped = railStep(target, elapsed);
  }
  // 🎯 The gun brought up is a slower walk (2026-11-29, @jeffrey: "when aiming down 'ads' can we not have bob / force a slower walk speed"): with the lens closed to AIM_FULL the body goes at AIM_PACE of its pace, eased in as the lens closes. Riding and using screens keep their usual speed. Nor is a lens closed over empty hands, or a thing that is not a gun: that is reading a far screen, and the walk is the walk (2026-11-29: any zoom slowed it).
  const aimRaise = player?.bike || dock || heldKind() !== 'shoot' ? 0 : clamp((focusZoom - 1) / (AIM_FULL - 1), 0, 1);
  const aimPace = 1 - (1 - AIM_PACE) * aimRaise;
  const shiftHeld = keys.has('ShiftLeft') || keys.has('ShiftRight');
  const walkFwd = prompt.open ? 0 : (dock ? 0 : gamepad.fwd) + pad.fwd + (driven?.fwd || 0) + (tapped?.fwd || 0);
  if (!skating() || !player.onGround || dock || typing() || radial.open) ollie.reset();
  else if (ollie.sample(gamepad.fwd + pad.fwd, performance.now())) queueJump();
  const walkRight = prompt.open ? 0 : (dock ? 0 : gamepad.right) + pad.right + (driven?.right || 0) + (tapped?.right || 0);
  if (!player?.alive || player.bike || flat() || dock || typing()) {
    posturePresses = 0; crouchToggled = false; sitPressAt = null; sitQueued = false;
  }
  if (sitPressAt !== null) {
    if (!gamepad.backHeld) {
      if (sitWasCrouched && sitPressAt !== Infinity) crouchToggled = false;
      sitPressAt = null;
    } else if (now - sitPressAt >= 550 && player?.onGround && !player.trampoline && !player.swimming && !player.prone && !walkFwd && !walkRight) {
      sitQueued = true;
      sitPressAt = Infinity;
    }
  }
  if (player?.sitting && (walkFwd || walkRight || jumpPresses || ['KeyW','KeyA','KeyS','KeyD','Space'].some(k => keys.has(k)))) {
    posturePresses = 0; crouchToggled = false; sitPressAt = null; sitQueued = false;
  }
  const padCrouch = fencing || player?.highBar ? gamepad.backHeld : player?.onGround && !player.trampoline && !player.swimming ? crouchToggled : sitPressAt !== null && gamepad.backHeld;
  const crouching = seat >= 0 && player?.alive && !player.bike && !flat() && !dock && !typing() && (padCrouch || shiftHeld || keys.has('ControlLeft') || (!chalkMode && keys.has('KeyC')));
  // A held stroke should carry straight on through the gallery door.
  const shopArrows = room === GIB_ROOM && !gibShop.open;
  const keyFwd = Number(keys.has('KeyW') || (shopArrows && keys.has('ArrowUp'))) -
    Number(keys.has('KeyS') || (shopArrows && keys.has('ArrowDown')));
  const keyRight = Number(keys.has('KeyD') || (shopArrows && keys.has('ArrowRight'))) -
    Number(keys.has('KeyA') || (shopArrows && keys.has('ArrowLeft')));
  const walking = !player?.bike && !dock && (keys.has('AltLeft') || keys.has('AltRight'));
  const keyPace = walking ? CFG.walkSpeed / CFG.runSpeed / Math.max(1, Math.hypot(keyFwd, keyRight)) : 1;
  const unarmedWalk = playing && (pointerSource !== 'touch' || keyFwd || keyRight) && !heldKind() && (!lockOn || third) &&
    !player.highBar && !player.bike && !player.balloon && !player.swimming && !player.boat && !player.skyEntry &&
    !flat() && !fixedCamera() && !(platformSlab() && (inOffice(player, half()) || (room === STAGE && inTowerOffice(player)))) &&
    !driven && !tapped && !pad.fwd && !pad.right;
  if (chalkTrail.points.length && (!playing || !third || !freeCursor || manualMove || !canMarkBowl())) chalkTrail.clear();
  const freeWalk = third && (unarmedWalk || chalkTrail.points.length>0);
  const firstSequence = seq;
  // The first command starts the seat's input clock. A slow first paint can
  // otherwise queue six ticks of pre-join time ahead of every real input.
  if (!seq && player && seat >= 0 && !held && debt >= 2*DT) debt = DT + debt % DT;
  while (debt >= DT) {
    debt -= DT;
    // 🏃 The body answers its own keys at once, whatever the link is doing:
    // it runs ahead of the server's word by up to HORIZON commands, through
    // a quiet link and between two rooms (carrying), and stops only there.
    const carrying = !!held && !player;
    if (carrying ? pending.length >= HORIZON : !connected || seat < 0 || !player || pending.length >= HORIZON) {
      if (player) presentation.step(player);
      continue;
    }
    const trailStep = chalkTrail.step(player,yaw+boomOrbit,now,point=>
      chalkContact({...point,y:bowlHeight(point.x,point.z,half())},false));
    const jumpQueued = jumpPresses > 0;
    const washing = canSpray() && keys.has('KeyL') && !dropQueued && !pendingScheme && !screenHasControls;
    let c = {
      seq: ++seq,
      ...(isBowl(room) && {bowlTurn:liveBowl()?.bowlTurn || 0}),
      yaw: freeWalk || player?.monowheel ? (yaw + boomOrbit + 360) % 360 : yaw,
      ...(freeWalk && { freeWalk: true }),
      ...(isBowl(room) && focusZoom > 1.05 && sheetOpen && !document.hidden && !dock && !xr && !replay &&
        !wristControls() && { focusZoom: Math.round(focusZoom * 100) / 100 }),
      ...(third && !xr && { outside: true }), // 🧭 (seen from the drone behind: a push made mid-spin goes the way the drone points, not the way the body has turned: spin.mjs)
      ...(!third && !xr && !wristControls() && aimRaise > 0 && { aimRaise: Math.round(aimRaise * 100) / 100 }),
      pitch,
      fwd: clamp(
        keyFwd * keyPace + walkFwd + (trailStep?.fwd || 0),
        -1,
        1,
      ) * aimPace,
      right: clamp(
        keyRight * keyPace + walkRight + (trailStep?.right || 0),
        -1,
        1,
      ) * aimPace,
      // Holding jump also controls a ride, a trampoline bounce or an airborne climb.
      buttons: jumpQueued || (!screenHasControls && ((!skating() && keys.has('Space')) || gamepad.hold) && (!!player?.bike || !!player?.trampoline || player?.onGround === false)) ? 1 : 0,
      use: (throwQueued || ((nade ? !!nadeGrip?.released : useQueued || !!continuingFire) && !safety)) && !screenHasControls,
      ...(snowHand && (useQueued || throwingSnow || gamepad.use) ? {snow:true} : {}),
      ...(canPunch && punchQueued && !dropQueued && !pendingScheme ? {punch:punchQueued} : {}),
      ...(pullingNade ? {nadePull:true} : {}),
      ...(nadeGrip?.released ? {nadeThrow:true} : {}),
      ...(continuingFire && !useQueued ? { repeatUse: true } : {}),
      ...((useQueued || continuingFire || (dropQueued && gunHeld)) && lockOn?.aimTarget ? { lock: lockOn.id } : {}),
      drop: dropQueued && !dropsBoard(),
      ...(barDropQueued && {barDrop:true}),
      chalk: (() => {
        const at = trailStep ? trailStep.mark : chalkPoint();
        const can = at && heldItem();
        if (can?.kind==='spraypaint') {
          const origin = actionOrigin(player);
          const hit=sprayEye(origin,at,members,i=>i===seat ? player : snapshot?.players[i],worldClock/1000,half(),offlineEyes);
          const tip=sprayShape(origin,hit?.tip ?? at,sprayCap);
          if (tip.air && !hit && !washing) {
            tip.arc=activeLaunch(tip,seq+seat,can.sprayTip,chalkLocal.at(-1));
            if (!tip.arc) {
              const walls=fixedBoxes();
              tip.arc=sprayFlight(origin,tip,half(),[...walls,...objectBoxes(solids(),(snapshot?.tick||0)/HZ)],sprayWalk(walls),seq+seat);
            }
          }
          if (washing) {
            // Only the room has the complete source pixels for a pressure pass.
            if (bowlPaint) bowlPaint.last=null;
          } else if (!tip.air) {
            const range=Math.hypot(at.x-origin.x,at.y-origin.y,at.z-origin.z);
            bowlPaint ??= new LocalBowlPaint();
            if (!chalkLocal.length || chalkLocal.at(-1).air) bowlPaint.last=null;
            bowlPaint.preview(now,tip,sprayInk(can.sprayColor,seq),sentSeq+seat,range,seq);
          }
          const stroke=Number.isInteger(tip.arc?.seed) ? tip.arc.seed-seat : seq;
          chalkLocal = [{...tip,ink:washing ? washNozzle(can.id).ink : sprayInk(can.sprayColor,stroke), ...(washing ? {washing:true} : {})}];
          sfx.spray(at.pressure ?? 1);
          return {...at,...spraySettings(sprayCap)};
        }
        if (at) {
          const last = chalkLocal.at(-1);
          const gap = last ? Math.hypot(at.x-last.x, at.y-last.y, at.z-last.z) : 0;
          if (practiceHere() && gap > 1) chalkLocal = [];
          if (!last || gap >= .04) chalkLocal.push(at);
          if (chalkLocal.length > 800) chalkLocal.shift();
        } else if (chalkLocal.length) chalkLocal = [];
        return at;
      })(),
      bike: (bikeQueued && !!vehicleAction()) || stepsOnBoard() || dropsBoard(),
      duck: !!player?.bike && (shiftHeld || gamepad.backHeld),
      ...(flipQueued && skating() ? { flip: true } : {}),
    };
    if (washing && c.chalk) {
      c.use = true;
      c.repeatUse = true;
    }
    if (dashQueued) {
      if (playing && bodyCameraControls() && !pendingScheme && !c.bike && !player.bike && !jumpQueued)
        Object.assign(c, dashQueued, { dashPressed: true });
      dashQueued = null;
    }
    if (pendingScheme && !c.drop) {
      c.use = true;
      c.stageScheme = pendingScheme.mode;
      c.yaw = pendingScheme.yaw;
      c.pitch = pendingScheme.pitch;
      delete c.freeWalk;
      delete c.repeatUse;
      delete c.lock;
    }
    pendingScheme = null;
    // Holding jump in the air climbs ledges. Only a new press triggers a trick.
    if ((c.buttons & 1) && (!player?.bike || (skating() && c.bike)) && !flat()) c.jumpPressed = jumpQueued;
    if (keys.has('KeyJ') && !typing() && !selfMember?.trial && room !== GIB_ROOM) c.rag = true;
    if (posturePresses) { c.posturePress = true; posturePresses--; }
    // 🎧 (No more than every PHONES.every ms, and only while the room has it otherwise.)
    const onAir = hasWrist() && radioChannel?.id === 'ac' && !player?.phones ? wristVolume : 0;
    if (onAir !== (player?.raxRadio ?? 0)) c.raxRadio = onAir;
    if (player?.phones) { const loud = Math.round(phonesLoud * 100); if (loud !== (player.loud ?? -1) && now - loudAt >= PHONES.every) { c.loud = loud; loudAt = now; } }
    if (crouching) c.buttons |= 2;
    if (sitQueued) { c.sit = true; c.buttons |= 2; sitQueued = false; }
    if (flat()) {
      // Side-on: A/D (or the stick) walk along the stage; the body turns to face its way.
      // Up jumps and down ducks (the arrows as well as WASD; the stick too).
      const typingNow = prompt.open || chat.open;
      const arrows = typingNow ? 0 : Number(keys.has('ArrowRight')) - Number(keys.has('ArrowLeft'));
      const along = clamp((c.right || 0) + arrows, -1, 1), lift = c.fwd || 0;
      if (along) flatYaw = along > 0 ? 90 : 270;
      yaw = flatYaw;
      pitch = 0;
      const up = !typingNow && (keys.has('ArrowUp') || keys.has('KeyW')), down = !typingNow && (shiftHeld || keys.has('ArrowDown') || keys.has('KeyS'));
      // A held key jumps once: it must come up before it jumps again, as space does.
      const jump = (up || lift > 0.6) && !flatJumpHeld;
      flatJumpHeld = up || lift > 0.6;
      Object.assign(c, { yaw, pitch, fwd: Math.abs(along), right: 0, buttons: c.buttons || jump ? 1 : 0, duck: down || lift < -0.6 });
    }
    if (nadeGrip) nadeGrip.released = false;
    punchQueued = 0;
    // Keep one held press through a jump over the rail. The first stroke
    // after splashdown can then catch the wave before the swimmer sinks.
    bikeQueued = bikeQueued && !c.bike && keys.has('KeyB') && atPool() &&
      !player.onGround && !player.boat && !player.bike && !player.swimming;
    if (jumpQueued) jumpPresses--;
    useQueued = dropQueued = barDropQueued = throwQueued = flipQueued = false;
    // 🫳 A shot goes where the gun bears: the look, and the walk's wander in the hand this frame (view.mjs sway).
    if (!c.stageScheme && (c.use || (c.drop && gunHeld)) && sightTarget && !c.lock) c.sight = sightTarget;
    else if (c.use && !c.stageScheme && !third && heldKind() === 'shoot') { const off = view.sway(); c.yaw = (c.yaw + off.yaw + 360) % 360; c.pitch = Math.max(-89, Math.min(89, c.pitch + off.pitch)); }
    if (snapshot?.court?.status === 'live' && gunHeld && c.sight) {
      const aim = tapAngles(player,c.sight,0,0);
      c.yaw = aim.yaw;
      c.pitch = clamp(aim.pitch,-85,85);
      delete c.sight;
    }
    if (dock && seat >= 0 && sheetOpen && !down && !away && !resting && !document.hidden &&
        !held && !replay && !xr && !flat() && !c.stageScheme) {
      const stroke = dockSwim(dock, player, c);
      if (stroke) Object.assign(c, stroke);
    }
    if (player?.midlife || (player?.seaTicks >= SWIM_TICKS && !player.leapt)) {
      // Only direct strokes count here. In particular, discard any tap path
      // or chalk trail still heading across the bowl.
      const steering = !typing() && !dock && !xr && sheetOpen && !document.hidden && !radial.open && !deckOut();
      const rise = keys.has('Space') || gamepad.hold;
      const dive = shiftHeld || keys.has('ControlLeft') || keys.has('KeyC') || gamepad.backHeld;
      c.buttons = steering ? Number(rise) | (Number(dive) << 1) : 0;
      c.yaw = player.midlife ? yaw : 0;
      c.pitch = player.midlife ? pitch : 0;
      c.fwd = steering ? clamp(keyFwd + Number(keys.has('ArrowUp')) - Number(keys.has('ArrowDown')) + gamepad.fwd + pad.fwd,-1,1) : 0;
      c.right = steering ? clamp(keyRight + Number(keys.has('ArrowRight')) - Number(keys.has('ArrowLeft')) + gamepad.right + pad.right,-1,1) : 0;
    }
    if (windowStep) c={...bowlMovement(c),drop:false};
    else if (focusedBowl()) c = bowlMovement(c, onIce());
    if (player?.rcDrive && rcCars()) {
      const boost=shiftHeld || mouseFiring || rt>.4 || keys.has('KeyF') || keys.has('KeyE');
      c={seq:c.seq,rcDrive:true,bowlTurn:liveBowl().bowlTurn ?? 0,yaw:player.yaw,pitch:player.pitch,
        fwd:playing?clamp(keyFwd+Number(keys.has('ArrowUp'))-Number(keys.has('ArrowDown'))+gamepad.fwd+pad.fwd+(driven?.fwd||0),-1,1):0,
        right:playing?clamp(keyRight+Number(keys.has('ArrowRight'))-Number(keys.has('ArrowLeft'))+gamepad.right+pad.right+(driven?.right||0),-1,1):0,
        buttons:playing?(Number(jumpQueued)|(boost?2:0)):0,jumpPressed:playing && jumpQueued};
    }
    // ✖️ In the tower the keys, the stick and a touch steer by the screen, which never turns (times.mjs fly).
    if (player?.times) {
      const hands = towerHands() && !document.hidden;
      c = { seq: c.seq, ...(c.bowlTurn !== undefined && { bowlTurn: c.bowlTurn }), yaw: 180, pitch: 0, buttons: 0,
        fwd: hands ? clamp(keyFwd + Number(keys.has('ArrowUp')) - Number(keys.has('ArrowDown')) + gamepad.fwd, -1, 1) : 0,
        right: hands ? clamp(keyRight + Number(keys.has('ArrowRight')) - Number(keys.has('ArrowLeft')) + gamepad.right, -1, 1) : 0,
        ...(climb.to && { to: climb.to }) };
    }
    pending.push(c);
    if (carrying) {
      held = { ...move(held, c, solids(), 0, fixedBoxes(), flat(), openEdges(), half()), walk: held.walk, until: held.until };
      presentation.step(held);
      continue;
    }
    if (predictsMovement(snapshot.phase) && !player.balloon) {
      const before = player;
      const worldTick = Math.max(snapshot.tick, predictionTick) + pending.length;
      const obstacles = solids(), fixed = fixedBoxes(worldTick);
      const seaSeconds = roomTimeAtTick(snapshot, worldTick)/1000;
      player = player.times ? fly(player, c) : streetStop(move(player, c, obstacles, worldTick / HZ, fixed, flat(), openEdges(), half(), c.bike && !player.bike ? nearbyBike(player) : undefined, predictedTrampoline, focusedBowl() ? voyage(seaSeconds,focusedBowl()) : seaSeconds, predictedTrampBowl));
      // Sound the impact on this step and suppress its echo from the room.
      if (player.flipBop && !before.flipBop && sfx.ready && !replay && !deathShow) {
        for (const start of predictedSelfBops) if (start < c.seq - HORIZON) predictedSelfBops.delete(start);
        if (!predictedSelfBops.has(player.footStartSeq)) {
          predictedSelfBops.add(player.footStartSeq);
          sfx.selfBop(player.flipBop);
        }
      }
      if (((!before.pole && player.pole) || (!before.ribbon && player.ribbon) || (!before.pole?.top && player.pole?.top)) && !replay) sfx.catchRim();
      // 🎀 Swinging on a ribbon the look goes round with the swing, so ahead stays ahead.
      if (before.ribbon && player.ribbon && !player.onGround && !replay && !inHeadset) {
        const turn = Math.atan2(player.x, player.z) - Math.atan2(before.x, before.z);
        yaw += Math.atan2(Math.sin(turn), Math.cos(turn)) * 180 / Math.PI;
      }
      if (player.highBar && !replay) {
        const g=player.highBar, prev=before.highBar;
        if (!prev) {
          tapWalk=tapShot=null;
          // The reach has centred the bar. Let the player look around
          // from there without changing which way the swing is driven.
          if (!inHeadset && !third) {
            yaw=g.facing>0 ? 0 : 180;
            pitch=0;
            lockGlide=null;
          } else if (pitch>45) { pitch=0; lockGlide=null; }
          sfx.catchRim();
        } else {
          if (prev.angle*g.angle<=0 && Math.abs(g.angle)<.2 && Math.abs(g.speed)>2)
            sfx.noise(.19,{from:2250,to:280,volume:.006*Math.abs(g.speed)});
          if (g.giants>prev.giants) sfx.voice(880,.21,{type:'sine',volume:.045});
        }
      }
      if (padPlayback.run && !replay && !deathShow && (before.obbyRide || player.obbyRide || padPlayback.pending))
        padPlayback.predict(before,player,c.seq,worldTick);
      readyMove = statsShown && duelPlayback.duel ? saberMove(player,c) : null;
      if (c.use && duelPlayback.duel && !replay && !deathShow) {
        const swing=duelPlayback.predict(player,c,simNow-debt*1000);
        if (swing) {
          swingSound(swing,player);
          // Record the same body clock the view samples. A clumped frame
          // may have more movement steps left before the picture is drawn.
          const shown=bodies.sample(rival(duelPlayback.duel,seat),simNow,true);
          if (shown && swing!=='parry')
            c.saberStep=Math.max(0,Math.round(shown.tick+shown.ahead-debt*HZ));
        }
      }
      if (balls[0]?.panels && !replay && !deathShow && !player.midlife && !player.skyEntry) {
        // The unacknowledged movement steps can reveal a stall before a
        // ping comes back. They are already counted in simulation time.
        const trip = Math.max(connection.rtt || 0, connection.timeSamples.at(-1)?.trip || 0);
        // Several movement steps can share a frame. Meet the ball where
        // it was at each step, then let the shot travel for the remainder.
        const shot = bowlPlayback.touch(balls[0], player, seat, simNow-debt*1000, (matClock.tick(now) ?? snapshot.tick)-debt*HZ,
          Math.max(trip * simulationRate, pending.length*1000/HZ),c.seq);
        if (shot) sfx.soccer('kick', shot);
      }
      if (player.midlife && !before.midlife) {
        if (lockOn) selectTarget(null);
        yaw = pitch = 0;
      }
      predictedTrampoline?.step(snapshot.players, 1/HZ, player);
      predictedTrampBowl?.step(snapshot.players, 1/HZ, player);
      if (player.monowheel && !before.monowheel) {
        // 🛸 On a board the picture is what it was (2026-12-06, @jeffrey: "first person on vehicles should be the default / unless ur drones out"): through the rider's own eye with the device docked, from behind with it out. Getting on no longer lets it out.
        if (third || skating()) { yaw = player.yaw; boomOrbit = 0; }
        if (third) pitch = -8;
        skateOrbitX = skateOrbitY = 0; landingFollowUntil = manualOrbitUntil = 0;
      }
      const tookOff = before.onGround && !player.onGround && (c.buttons & 1) && player.vy > 0;
      if (player.alive && tookOff) { kick.jump(); sampleAudience.jump?.(); }
      if (player.alive && before.airJump && player.airJump === false) sfx.doubleJump();
      if (player.obbyGrip && !before.obbyGrip) sfx.catchRim();
      if (player.obbyGrip?.vault===1 && !before.obbyGrip?.vault) sfx.hop();
      if (player.alive && !player.monowheel && !player.bike && !!player.duck !== !!before.duck) sfx.crouch(!!player.duck); // (knees down, knees up: 2026-12-06, @jeffrey: "and can we make sure jump has a sound too / and crouch")
      const speed = Math.hypot(player.vx, player.vz);
      if (player.alive && speed >= 9 && !fastKickHeld) { kick.speed(); fastKickHeld = true; }
      if (speed < 6.5 || !player.alive) fastKickHeld = false;
      hop = statsShown && player.alive && (skating() || (!player.bike && !wearing(false)))
        ? trackMotion(hop, before, player, c, worldTick, obstacles, fixed, flat(), openEdges(), half(), seaSeconds)
        : null;
      ballStride = statsShown && balls[0]?.panels?.phase === 'play' && player.alive && !player.midlife && !player.skyEntry
        ? trackStride(ballStride, { player, input:c, tick:worldTick, objects:obstacles, fixed, flat:flat(), open:openEdges(), half:half(), seaSeconds })
        : null;
    }
    if (c.use && !c.drop && !c.stageScheme && !emptyGun && player?.alive && gunHeld) {
      lastShotAt = performance.now();
      // 🔊 Your own shot is heard as the trigger breaks, not a round trip later when the room says it went off (2026-12-04, @jeffrey: "why do bullet sounds feel delayed when i shoot"). Not a coded gun's (the room picks its note) nor the rail's; the room's echo of it is then not played again.
      const cool = sidearm ? sidearm.interval*1000 : heldScatter() ? 800 : heldAuto() ? 90 : 300, coded = objects.find((o) => o.id === snapshot?.items?.find((it) => it.holder === seat)?.id)?.code;
      // (Not with the safety on, where the room only clicks. An SMG's note is the room's count of its run, counted here the same way: match.mjs it.run.)
      const safe = safety;
      if (!heldRail() && !coded && !safe && lastShotAt - heardShotAt >= cool - 8) {
        const arp = heldAuto() ? (heardRun = lastShotAt - heardShotAt > 400 ? 0 : heardRun + 1) : null;
        heardShotAt = lastShotAt;
        heardShots.push(lastShotAt);
        if (snapshot?.balloons) sfx.rackShot(arp, heldScatter(), null, shotDynamics());
        else if (revolver) sfx.revolverShot(null,shotDynamics());
        else if (beretta) {
          sfx.berettaShot(null,shotDynamics());
          ownShotAt = lastShotAt;
          shotFlashes = [...shotFlashes.slice(-11), { at: lastShotAt, own: true, seat, beretta: true }]; // (seen as the trigger breaks, too)
        }
        else sfx.shot(arp, heldScatter(), null, shotDynamics(), false);
        kick.shot(arp !== null);
      }
      if (!heldRail() && !heldRocket()) rounds.fire({ ...player, yaw: c.yaw, pitch: c.pitch }, simNow, heldMuzzle(),
        sidearm ? sidearm.interval*1000 : heldAuto() ? 90 : heldScatter() ? 800 : undefined, shotHeads, c.lock && aimTargets.get(c.lock), c.sight, platformSlab(), beretta ? BERETTA : null);
    }
    presentation.step(player);
  }
  // A blocked game socket must not block a working movement path. The
  // server deduplicates all copies under the same simulation budget.
  if (seat >= 0 && player && movementEpoch && pending.length) {
    movement?.flush(movementEpoch, room, pending, snapshot?.tick, connection);
    if (room === STAGE) regional?.flush(movementEpoch, room, pending, compactCommand, connection);
  }
  // Keep the ordered copy going in batches of twelve (match.mjs INPUT_BATCH).
  if (seat >= 0 && player && pending.length && pending.at(-1).seq > sentSeq) {
    const due = pending.filter((c) => c.seq > sentSeq);
    for (let i = 0; i < due.length; i += 12) {
      const part = due.slice(i, i + 12).map(compactCommand);
      if (!send({ type: 'input', commands: part, ...(movementEpoch && { epoch: movementEpoch }) })) break;
      if (part.some(c => commandActive(wireCommand(c)))) seatActiveAt = Date.now();
      sentSeq = part.at(-1).seq;
    }
  }
  const worldAge = now - worldAt;
  const needZoomModels = focusZoom > 1 && !worldZoomed;
  if (!document.hidden && (needZoomModels || worldAge > 6000 || (worldAge > 700 && Math.abs(eyeHeight() - worldY) > 7))) void streamWorld();
  tendWarm();
  if (park?.neighbours && player && seq !== firstSequence) {
    // A home is its lot: walking over a front is only walking. Off a side
    // with a neighbour, the next block takes the walker.
    if (now > walkAt) {
      const edge = edgeAt(player);
      if (edge && park.neighbours[edge]) { walkEdge = edge; send({ type: 'walk', edge }); walkAt = now + 2500; } // (the server keeps the request and answers when the body is there)
    }
  }
  const seconds = snapshot
    ? Math.max(1, Math.ceil((snapshot.until - snapshot.tick) / HZ))
    : 0;
  const status = !connected || now - latestAt > 1000
    ? notice
    : notice ||
        (snapshot.phase === 'countdown'
          ? `${seconds}`
          : snapshot.phase === 'finished'
            ? `${snapshot.winner === seat ? 'YOU WIN' : 'OPPONENT WINS'} · ${battlefield(room) ? 'BOWL IN ' : ''}${seconds}`
            : snapshot.survival?.phase==='lost' ? ''
            : player && !player.alive
              ? 'RESPAWNING'
              : !engaged() && !touch.active && !controller.id
                ? 'CLICK OR PRESS A KEY TO PLAY'
                : snapshot.phase === 'waiting'
                  ? 'WAITING FOR OPPONENT'
                  : '');
  // Animate objects on the smoothed playback clock, not the raw snapshot tick:
  // snapshots land unevenly, and snapping to each one made motion stutter.
  const worldTime = tick / HZ;
  // The ordinary remote playback buffer trails the feet by at least six
  // ticks. Drive the active pad and the pen with the movement clock instead.
  const livePads = !replay && !deathShow && snapshot?.obby && padPlayback.run;
  if (connected && livePads) padPlayback.schedule(now);
  const padTick = !livePads ? tick :
    player?.obbyRide && livePads.summitAt==null
    ? Math.max(padPlayback.tick,Math.max(snapshot.tick,predictionTick)+pending.length)
    : Math.max(padPlayback.tick,Math.min(padPlayback.tick+6,matClock.tick(now) ?? tick));
  const shownHeads = renderedHeads;
  focusObject = null;
  // 🚁 Looking on with the mouse free, the lens is in focus on what the mouse is over, not where the sight is, coming to it as an eye does; over nothing, far off (2026-12-10, @jeffrey: "in drone / spectator mode, hovering should adjust focal depth of field").
  const focusRay = seat < 0 && !held && sheetOpen && freeCursor && pointerSource === 'mouse' && mouseAt && !dock && snapshot ? view.aimRay(mouseAt.x, mouseAt.y) : null, focusFrom = focusRay && view.aimOrigin();
  if (focusFrom) {
    const want = Math.max(0.8, Math.min(60, surfaceHit(focusFrom, focusRay, 60, solids(), worldTime, half(), openEdges(), platformSlab(), [], sideFloor())?.t ?? 60));
    droneFocus = droneFocus ? 1 / (1 / droneFocus + (1 / want - 1 / droneFocus) * (1 - Math.exp(-Math.min(0.1, elapsed) * 7))) : want;
  } else droneFocus = 0;
  // 🚁 Someone looking on aims too (their drone's eye): to scan what stands there and lock on to it.
  // Watching through another camera gives no targets or interaction prompts.
  const aimer = player || (seat < 0 && !watchOnly && !held && snapshot && sheetOpen ? freecam : null), hand = seat >= 0 ? seat : -2;
  if (!aimer && !screenFingers.size) panels.point(null);
  if (aimer) {
    // The aim ray: from the camera, through the free mouse or along the
    // camera's own centre (the crosshair's normal), never from the player's
    // position with the raw yaw and pitch.
    const ray = sight ? view.aimRay(sight.x, sight.y, true) : view.aimForward();
    const origin = ray ? view.aimOrigin() || aimer : aimer;
    const dir = ray || direction(yaw, pitch);
    let nearest = bowlScreens.aimed(origin, dir, 60)
      ? surfaceHit(origin, dir, 60, [], 0, half(), null, platformSlab(), [], sideFloor())?.t ?? 60
      : wallDistance(origin, dir, 60, [], 0, half());
    for (const box of objectBoxes(solids(), worldTime)) {
      const distance = rayBox(origin, dir, box, nearest);
      if (distance < nearest) {
        nearest = distance;
        focusObject = objects.find((o) => o.id === box.objectId);
      }
    }
    const actorHit = aimedActor(origin, dir, nearest);
    if (actorHit) { nearest = actorHit.distance; focusObject = actorHit.target; }
    if (seat < 0 || isBowl(room)) {
      for (const object of objects) {
        const gun = gunFocus(object);
        if (!gun) continue;
        const distance = rayBox(origin, dir, gun.box, nearest);
        if (distance < nearest) { nearest = distance; focusObject = gun; }
      }
    }
    // The KidLisp walls are objects too: aim at one to see its code.
    for (const w of walls) {
      if (PLAIN_ROOF && platformSlab() && w.face === 'west') continue; // (on a plain roof that piece is the clock's face, forty metres off: nothing to aim at where the billboard stood)
      const along = w.face === 'north' ? dir.z : -dir.x;
      if (along <= 0.01) continue;
      const t = w.face === 'north' ? (SCREEN - 0.03 - origin.z) / dir.z : (-SCREEN + 0.03 - origin.x) / dir.x;
      if (!(t > 0) || t >= nearest) continue;
      const hit = { x: origin.x + dir.x * t, y: origin.y + dir.y * t, z: origin.z + dir.z * t };
      const u = w.face === 'north' ? hit.x : hit.z;
      if (Math.abs(u) <= 16 && hit.y >= 1.5 && hit.y <= 1.5 + 18) {
        nearest = t;
        focusObject = wallFocus(w);
      }
    }
    // 🔭 What stands in the rooms around is aimed at too, where it is seen.
    for (const b of around()) {
      if (b.sceneryOnly) continue;
      const things = (b.objects || []).filter((o) => !o.item && o.geometry);
      if (!things.length) continue;
      const dy = b.dy || 0;
      for (const box of objectBoxes(things, worldTime)) {
        const shifted = { xMin: box.xMin + b.dx, xMax: box.xMax + b.dx, yMin: box.yMin + dy, yMax: box.yMax + dy, zMin: box.zMin + b.dz, zMax: box.zMax + b.dz };
        const distance = rayBox(origin, dir, shifted, nearest);
        if (distance >= nearest) continue;
        nearest = distance;
        const o = things.find((x) => x.id === box.objectId);
        if (!o) continue;
        // (Its whole box, for the lock's corners.)
        const whole = objectBoxes([o], worldTime).reduce((w, q) => (w ? { xMin: Math.min(w.xMin, q.xMin), xMax: Math.max(w.xMax, q.xMax), yMin: Math.min(w.yMin, q.yMin), yMax: Math.max(w.yMax, q.yMax), zMin: Math.min(w.zMin, q.zMin), zMax: Math.max(w.zMax, q.zMax) } : { ...q }), null);
        focusObject = { ...o, far: true, wall: true, box: { xMin: whole.xMin + b.dx, xMax: whole.xMax + b.dx, yMin: whole.yMin + dy, yMax: whole.yMax + dy, zMin: whole.zMin + b.dz, zMax: whole.zMax + b.dz } };
        farThings.set(o.id, focusObject);
        if (farThings.size > 64) farThings.delete(farThings.keys().next().value);
      }
    }
    // 📺 A standing KidLisp screen is aimed at too (four metres wide, facing its yaw).
    for (const s of screens) {
      const distance = rayBox(origin, dir, screenBox(s), nearest);
      if (distance < nearest) { nearest = distance; focusObject = screenFocus(s); }
    }
    // 🖼️ A world panel within reach, with nothing before it, takes the aim
    // as its mouse (panel.mjs): the primary action presses there.
    const seen = panels.aim(origin, dir, nearest), onPanel = seen && seen.t <= PANEL_REACH ? seen : null;
    // 🖥️ Gone in to one, its mouse is the one moved over its whole face (`dockLook`), however far off the eye stands.
    const inside = dock?.cursor && dock.way > 0 ? panelOf(dock.id) : null;
    if (!screenFingers.size) {
      panels.point(inside ? {panel:inside,...dock.cursor,t:dock.to.back} : dock || lockOn ? null : onPanel);
    }
    if (seen) {
      nearest = seen.t;
      // Spectators can still enter a game from across the bowl.
      if (!bowlScreens.inReach(seen, seat)) focusObject = null;
      else if (seen.panel.label) focusObject = panelFocus(seen.panel);
      else if (onPanel) focusObject = null;
    }
    // The floor square under the crosshair, within reach, if nothing nearer.
    floorAim = null;
    if (dir.y < -0.02 && player) {
      const t = -origin.y / dir.y;
      // The floor is one of the walls the ray can meet: when nothing stands
      // before it, the two distances are the same, so the floor must not
      // lose to itself (2026-11-03: this is why no square ever lit).
      if (t > 0 && t < Math.min(60, nearest + 0.05)) {
        const x = origin.x + dir.x * t, z = origin.z + dir.z * t;
        const i = Math.floor((x + 18) / 2), j = Math.floor((z + 18) / 2);
        // (Only a square there is floor under: the grid is the old plaza's, wider than a small room's platform, and squares out in the open air used to light and take paint.)
        const inside = (n) => Math.abs(-18 + n * 2 + 1) < half();
        if (i >= 0 && i < 18 && j >= 0 && j < 18 && inside(i) && inside(j)) floorAim = { i, j };
      }
    }
    if (lockOn && enemyTarget(lockOn.id)) {
      const t = aimTargets.get(lockOn.id);
      if (t) lockOn.lastSpot = { x: t.x, z: t.z };
    }
    // Keep the nearest eligible target. It moves on only when another is clearly nearer (by CAPS_SWITCH metres), so two at about the same distance do not trade it back and forth; a step with [ or ] holds where it was put for CAPS_HOLD_MS.
    if (autoLocking() && sheetOpen && // (with the mouse free too: caps is always lock on)
        connected && !document.hidden && (seat < 0 || player?.alive) && !down && !replay && !watchingDeath() && !typing() && !deckOut() && !radial.open &&
        !chalkMode && !dock && (!lockOn || lockOn.keyboard || combatLockPending())) {
      const nearest = nearestSelectable(), current = lockOn && autoLockDistance(lockOn.id);
      // 🔓 Lock mode that was on an enemy lets go of itself when the last of them is gone, and does not go on to the things standing round (2026-12-06, @jeffrey: "when a scheme ends if ur in lock mode and all enemies go away lock mode should quit rather than hopping to local objects"). Caps Lock or RB turns it on again.
      if (lockOn && enemyTarget(lockOn.id)) lockFought = true;
      if (lockFought && !combatLockPending() && !(nearest && enemyTarget(nearest.id)) && !(lockOn && enemyTarget(lockOn.id) && aimTargets.has(lockOn.id))) {
        lockFought = false;
        if (padLockMode && padRemembered) { padLockMode = false; try { localStorage.setItem('rax:pad-lock', 'off'); } catch {} }
        else { waitForCapsOff ||= keyboardLockEnabled; keyboardLockEnabled = clickLockMode = false; try { localStorage.setItem('rax:caps-lock', 'off'); } catch {} } // (the key's own light may stay on: it counts again once it has been turned off and on)
        sfx.capsLock(false);
        selectTarget(null);
      } else {
        const hostileWins = nearest && enemyTarget(nearest.id) && !enemyTarget(lockOn?.id);
        if (!nearest && lockOn) selectTarget(null);
        if (nearest && nearest.id !== lockOn?.id &&
            (current == null || (now >= capsHeldUntil && (hostileWins || nearest.d < current - CAPS_SWITCH)))) {
          const was = !!lockOn;
          selectTarget(nearest.id, true, padRemembered, true);
          if (was) sfx.ringMove(0); else sfx.ringOpen();
        }
      }
    }
    if (dock || lockOn) {
      const id = (dock || lockOn).id;
      const panel = panelOf(id);
      const screen = screens.find((x) => `screen:${x.id}` === id);
      if (panel) focusObject = panelFocus(panel);
      else if (screen) focusObject = screenFocus(screen);
      else if (lockOn) {
        const object = objects.find(o => o.id === id);
        focusObject = aimTargets.get(id) || gunFocus(object) || object || farThings.get(id) || null;
      }
      else {
        const w = walls.find((x) => `wall:${x.code}` === id);
        if (w) focusObject = wallFocus(w);
      }
    }
  }
  const canOfferWarp = seat < 0 && !watchOnly && connected && sheetOpen && !held && !crashed && !warp && !scheme() &&
    !dock && !deckOut() && !radial.open && !prompt.open && !replay;
  if (warpHintRoom !== room) peerWarpHint.update(null,false,now);
  warpHintRoom = room;
  const hoverPeer = canOfferWarp && focusObject?.peerWarp ? focusObject.id : null;
  const retainPeer = canOfferWarp && !focusObject && !lockOn && aimTargets.get(peerWarpHint.id)?.peerWarp;
  peerWarpHint.update(hoverPeer,retainPeer,now,!!lockOn);
  const displayed = presentation.sample(debt / DT, elapsed);
  towerStep();
  if (raxDebug) window.raxShown = displayed ? [displayed.x, displayed.y, displayed.z] : null; // (?debug: where the body is drawn this frame, for a test to read: test/fall-browser.mjs)
  if (raxDebug) window.raxReplayDbg = { has: !!replay, alive: player?.alive, seat, log: replayLog.length, first: replayLog[0]?.tick, last: replayLog.at(-1)?.tick, died: replay?.tick, since: replay ? Math.round(now - replay.at) : null };
  // 👂 A drone with its lens held sees where the sounds are (sound-sight.mjs): asked for here, before each sound below is set, so each can say its place.
  const droneLens = (seat < 0 || (third && player?.alive)) && sheetOpen && focusZoom > 1.05 &&
    !wristControls() && !spectatorShot && !touring && !dock && !nearing && !held && !film && !typing() && !replay;
  if (sightFrame(droneLens && connected, i => { const m = members.find(m => m.seat === i); return m?.handle ? '@' + m.handle : m?.name || null; })) heardBodies(snapshot?.players, seat);
  const episodePicture = showDeck.sample(snapshot, now, HZ, sheetOpen && !document.hidden && !down && !replay && !!sfx.ready);
  const crew = episodePicture?.show;
  const shownBikes = crew ? episodePicture.frame.bikes : snapshot && sampleSkateboards(history, tick);
  const feedCamera = !xr && episodePicture?.camera;
  const captionsVisible = crew && !xr && sheetOpen && sheetShown && !down && !(feedCamera && cleanEpisode);
  // 🗣️ (No episode playing: a line being said aloud is subtitled as an episode's are, low under the arms, its words lit one by one as they are said.)
  const micVox = micVisible() && !voxLine && !captionsVisible && !xr && !down
    ? liveSpeech.frame(now, room, seat, selfMember?.handle) : null;
  const speaking = voxLine?.voice ? { line: voxLine.line, word: voxLine.wordIndex } : micVox;
  if (paintClear && (now-paintClear.start >= 2800 || room!==STAGE || replay)) paintClear = null;
  const update = updateCaption(now) || (paintClear && {release:true,text:'Squeaky clean!',speaker:'PruttiVox',
    said:now-paintClear.start<680 ? 0 : 1});
  const episodeHud = captionsVisible ? episodeGraphics(crew, episodePicture.tick, HZ, feedCamera ? crew.filmedAt : undefined)
    : xr || !sheetOpen || !sheetShown || down ? null
    : speaking ? { text: speaking.line.text, speaker: speaking.line.handle ? '@' + speaking.line.handle : speaking.line.name || (speaking.line.seat >= 0 ? 'guest ' + (speaking.line.seat + 1) : 'someone'), said: speaking.word }
    : !prompt.open && !film && !replay ? update : null;
  announceEpisode(episodeHud);
  currentTake = feedCamera ? crew?.take : null;
  // 🛹 The wheels stay with the board when its rider jumps off.
  if (connected && !down && sheetOpen && !document.hidden && !dock && !replay && !deckOut() && !episodePicture?.paused) {
    const riders = crew ? [...(episodePicture.players || snapshot.players), ...crew.cast] : snapshot?.players || [];
    try {
      skateRoom(sfx, shownBikes, riders, seat,
        episodePicture?.playback ? null : player, CFG.eyeHeight, episodePicture?.microphone, episodePicture?.rate);
    } catch (error) { console.warn('🛹 skate sound', error); }
  }
  skateRollEnd(sfx);
  // 🚁 Every drone in the room hums where it is, and says what it is doing (drone-sfx.mjs).
  try { droneSound(sfx, connected && !down && sheetOpen && !document.hidden && !dock && !replay && !deckOut() ? { eyes: drones, devices: [...devices.values()].filter(d => !d.kite && now - d.at < 1500), heads: shownHeads, training: snapshot?.training, results: snapshot?.trainingResults, now } : null); } catch (error) { console.warn('🚁 drone sound', error); } // (a sound never stops the frame)
  // Sound the local player's motion. Docking has its own servos and the
  // unattended tour has its own flight path.
  let chimes;
  const movingBody = seat < 0 ? freecam : player?.alive ? player : null;
  if (movingBody && connected && !down && sheetOpen && !document.hidden && document.hasFocus() &&
      !typing() && !radial.open && !dock && !nearing && !touring && !warp && !held && !joining()) {
    const motor = !deckOut() && !replay && seat >= 0 && movingBody.monowheel?.type !== 'skateboard' ? movingBody.monowheel : null;
    sfx.wheelMotor(motor, movingBody.onGround, beatAt(worldClock));
    sfx.boardRev(motor, movingBody.onGround);
    const flyingInput = gamepad.fwd || gamepad.right || pad.fwd || pad.right ||
      ['KeyW', 'KeyA', 'KeyS', 'KeyD'].some(key => keys.has(key));
    const speed = seat < 0 ? (flyingInput ? Math.hypot(movingBody.vx, movingBody.vy, movingBody.vz) : 0)
      : movingBody.onGround && !movingBody.swimming && !movingBody.boat ? Math.hypot(movingBody.vx, movingBody.vz) : 0;
    const prev = lastMotionLook;
    const continuous = prev && prev.room === room && prev.seat === seat && prev.life === movingBody.life && elapsed > 0 && elapsed < 0.2;
    const angle = continuous && !lockOn ? Math.hypot(((yaw - prev.yaw + 540) % 360) - 180, pitch - prev.pitch) : 0;
    const travel = clamp((speed - 0.1) / 10, 0, 1);
    const turn = clamp(angle / Math.max(elapsed, 1 / 240) / 145, 0, 1);
    const roofUnder = seat >= 0 ? platformSlab() : null;
    const wetFeet = seat >= 0 && !movingBody.boat && !movingBody.bike &&
      feetWet(movingBody,contactLevelAt(ocean,room,movingBody));
    sfx.motion(wetFeet ? 0 : travel, turn, seat >= 0 && movingBody.onGround && !movingBody.bike && !movingBody.boat,
      movingBody.prone ? 'crawl' : movingBody.footTrick === 'slide' ? 'slide' : 'step');
    if (turn > .45 && canSpray()) sfx.canRattle(turn);
    const edge = roofUnder && movingBody.y > 0 && !movingBody.bike ? edgeProximity(roofUnder, movingBody.x, movingBody.z, !!snapshot?.trampBowl) : 0;
    sfx.edge(edge * (0.35 + 0.65 * Math.min(1, speed / 6 + (movingBody.onGround ? 0 : 0.6))));
    // 🦶 A landing is heard: off the ground for a moment and falling, then on it (a step off a kerb is not one).
    const aloft = seat >= 0 && !movingBody.onGround && !movingBody.swimming && !movingBody.boat;
    // The mat has its own downstroke and release. Keep the shoe scuff and
    // voiced hop off those two strokes.
    const matStroke = movingBody.trampolineBeat?.phase;
    if (continuous && matStroke !== 'rise' && !prev.wetFeet && prev.aloftAt == null && aloft && (movingBody.vy || 0) > 4 && !movingBody.bike)
      sfx.hop(null,prev.pad);
    if (continuous && !prev.skyDrop && matStroke !== 'compress' && !wetFeet && prev.aloftAt != null && !aloft && movingBody.onGround && !movingBody.obbyRide && performance.now() - prev.aloftAt > 180 && prev.vy < -1.5) sfx.land(clamp(-prev.vy / 14, 0, 1));
    // 🦋 A flap is a whoosh; gliding, the wings flutter for as long as it lasts (wings.mjs).
    if (continuous && (movingBody.flaps || 0) > (prev.flaps || 0)) sfx.flap(movingBody.flaps);
    const flutterNow = seat >= 0 ? flutterLevel(movingBody) : 0; // (🎚️ as loud as the flutter's envelope pushes, over the glide's own hum)
    sfx.flutter(seat >= 0 && (!!movingBody.glide || flutterNow > 0), flutterNow);
    lastMotionLook = { room, seat, wetFeet, life: movingBody.life, pad: movingBody.obbyRide?.[0], skyDrop: roofUnder?.ship && movingBody.skyEntry,
      flaps: movingBody.flaps || 0, yaw, pitch, vy: movingBody.vy || 0, aloftAt: aloft ? (continuous && prev.aloftAt != null ? prev.aloftAt : performance.now()) : null };
  } else if (lastMotionLook) {
    lastMotionLook = null;
    sfx.wheelMotor();
    sfx.boardRev();
    sfx.motion();
    sfx.flutter(false);
  }
  let flowerBeat;
  {
    const at = view.aimOrigin() || (seat < 0 ? freecam : displayed || player);
    if (ocean && listeningToWorld() && !document.hidden) sfx.breaker(ocean.wash);
    sfx.waterAt(at && listeningToWorld() ? immersion((ocean ? waterSurface(ocean,at.x,at.z,at.y) : waterLevelIn(room)), at.y) : 0);
    const listening = at && listeningToWorld() && connected && !down && !replay && !watchingDeath() && !document.hidden;
    if (ocean && BARE_STAGE && atPool() && !focusedBowl())
    {
      // 🎐 Whose hands are on which bells (bell-grip.mjs): this body's own as it is predicted here, the others' as they are drawn (presentation.mjs shownCast), so a key lights and sounds under the foot that is seen on it and a bell swings with the hand that is seen to pull it.
      const held = new Map(), bodies = new Map();
      const cast = shownCast(snapshot?.players, seat, i => shownBody(i, tick, now, false).p);
      for (const [i,q] of cast.entries()) {
        const bell = (i === seat ? player : q)?.bell;
        if (bell && q?.alive !== false) held.set(bell.n, bell);
        if (q && q.alive !== false) bodies.set(i, i === seat && player ? player : q);
      }
      chimes = stepChimes(worldClock/1000, weather, ocean, placeOf(room), listening ? ringBell : null, held);
      // 🐻 (Raxbear's feet play the floor piano as anybody's do: she is given a standing body's height while she is down on the deck.)
      const puss = catOf();
      if (puss && puss.y < WALK.y + .3) bodies.set('raxbear', { x: puss.x, y: WALK.y + 1.2, z: puss.z, onGround: puss.mood !== MOOD.hop && puss.mood !== MOOD.tumble });
      chimes.pads = stepPads(worldClock/1000, bodies, listening ? ringPad : null, releasePad);
      chimes.stones = view.stoneSong.step(worldClock/1000, bodies, listening ? ringStone : null);
    } else view.stoneSong.reset();
    if (listening && ocean) {
      if (!ocean.wash.pool && !ocean.flat) sfx.poolClock(ocean.wash);
      sfx.drain(ocean.wash);
      sfx.meteors(ocean);
    }
    // 🛰️ (A drone signed in as you, over your body on another screen, hears your radio from that body: before, a drone had no wrist, so the radio stopped. 2026-12-05, @jeffrey: "how come when i go into drone mode on jeffrey also i can no longer hear his radio?")
    const ownBody = seat < 0 ? ownBodySeat() : -1, ownAt = ownBody >= 0 ? snapshot?.players?.[ownBody] : null;
    // 📶 Headphones hear the watch over Bluetooth (phones.mjs phonesLink): worn on the arm it is there; out as the drone it reaches so far, and shot down it is gone until it has rebuilt. Looking on as a drone over your own body, the drone is the watch. With the link dropped the pair are silent, and the screen says so (view.mjs phonesLink).
    const phonesBody = seat >= 0 ? (player?.alive && player.phones ? player : null) : (ownAt?.alive && ownAt.phones ? ownAt : null);
    const phonesHead = phonesBody && actionOrigin(phonesBody);
    phonesNow = !phonesHead ? null : seat >= 0
      ? phonesLink({ watch: view.deviceAt() || phonesHead, head: phonesHead, down: deviceDownLeft(seat) > 0 })
      : phonesLink({ watch: crashed ? null : view.aimOrigin() || freecam, head: phonesHead, down: !!crashed });
    if (phonesNow && !phonesNow.linked) { if (!phonesLostAt) phonesLostAt = now; } else phonesLostAt = 0;
    const linkedNow = phonesNow ? phonesNow.linked : null; // (heard as it changes, not as the pair go on or come off)
    if (linkedNow !== null && phonesWereLinked !== null && linkedNow !== phonesWereLinked) sfx.phonesLinkTone(linkedNow);
    phonesWereLinked = linkedNow;
    const inPhones = !!phonesNow?.linked;
    const wrist = (seat >= 0 && !hasWrist()) || feedCamera || !listening || !radioChannel || (phonesBody && !inPhones) ? null : seat >= 0 ? (player?.alive ? (inPhones ? phonesHead : view.wristSpeaker()) : null) : inPhones ? phonesHead : ownAt?.alive ? actionOrigin(ownAt,.55) : null;
    const speaker = BARE_STAGE ? POOL_SPEAKER : STAGE_SPEAKER;
    const nearTower = !focusedBowl() && !feedCamera && listening && (BARE_STAGE ? atPool() : practiceHere()) &&
      Math.hypot(at.x - speaker.x, at.y - speaker.y, at.z - speaker.z) < (sfx.radios?.has('tower') ? 35 : 30);
    const volume = BARE_STAGE ? pool.volume : 1;
    // 🎧 In headphones the wrist radio is in both ears, louder and wider (sfx.mjs phones), and how loud it is there throws the head about (phones.mjs): told to the room with the commands.
    sfx.phones(inPhones);
    if (globalThis.liveQR && watchOnly && room === STAGE) {
      liveRadios(sfx, snapshot?.players || [], listening ? at : null, nearTower ? speaker : null, towerChannel, volume);
    } else {
      sfx.roomRadio('tower', nearTower && volume ? speaker : null, towerChannel, volume);
      sfx.roomRadio('wrist', wristVolume ? wrist : null, radioChannel, wristVolume / 100);
    }
    // Share the band between the panes of one TV, even if the first seat
    // drops its loan. Each player's local dodge warning stays independent.
    const bloom = listening && snapshot?.flower;
    const hearFlower = bloom && (flowerGun || seat<0 || bloom.clearedBy?.includes(seat));
    if (hearFlower || sfx.flowerMusic.run) {
      const panes = hearFlower && ff1Player ? tvWindow().raxHudSeats : null;
      const lead = panes && secondPlayer ? tvWindow().raxLocalSlots?.find(i =>
        i<localSeat && panes[i]?.flower===bloom.startedAt) : undefined;
      // A silent pane follows the same lights. Carry the beat across a
      // local handoff so taking the lead never restarts the phrase.
      const prior = panes?.[localSeat];
      const handoff = prior && prior.flower===bloom.startedAt ? prior.flowerBeat : undefined;
      flowerBeat = sfx.flowerMusic.sync(hearFlower && lead==null ? bloom : null,worldTime,
        () => flowerMouth(bloom,worldTime,flowerPaint),
        !!(wrist && wristVolume || nearTower && volume && towerChannel || voxLine || updateVoice),
        seat>=0 ? view.heartRate(seat) : undefined,handoff,flowerParts.at(-1));
      if (lead!=null) flowerBeat=panes[lead].flowerBeat;
    }
    phonesLoud = easeLoud(phonesLoud, inPhones ? sfx.phonesLevel() : 0, elapsed);
    phonesEars = inPhones ? sfx.phonesEars() : null; // 🌊 (each ear and the bass: the air warbles by them, view.mjs)
    wristBlare = !inPhones && hasWrist() && player?.alive ? sfx.wristBlare() : null; // 🌊 (…and the watch, blaring)
    tendCaptions();
    tendNowPlaying(listening ? (hasWrist() && radioChannel) || (nearTower ? towerChannel : null) : null);
    if (at) {
      const f = view.aimForward() || direction(yaw, pitch);
      const beat = beatAt(roomUTC());
      const enemies = shownHeads.filter(h=>!isCat(h[5]) && isThreat(h[5],snapshot?.training));
      for (const z of survival?.foes || []) enemies.push([z.id,z.x,z.y,z.z,0,z.kind]);
      for (const d of snapshot?.drones || []) enemies.push(['bot:' + d.id, d.x, d.y, 0]);
      for (const b of beyond.values()) {
        if (/^z\d+$/.test(b.id) && now - b.at < 1500) enemies.push([b.id, b.x, b.y, b.z]);
      }
      const sources = headTones(enemies);
      if (listening && livePads?.steps?.length) sources.push(...obbyTones(livePads,padTick,sfx.obbySpeakers));
      for (const [id, d] of drones) if (now - d.at < 1500) {
        sources.push({ key: 'rotor:' + id, x: d.x, y: d.y, z: d.z, wave: 'triangle', frequency: rotorFrequency, gain: rotorGain });
      }
      tones.update(sources, { x: at.x, y: at.y, z: at.z, fx: f.x, fy: f.y, fz: f.z, up: view.cameraUp() }, worldTime, beat);
      // 🌬️ The air: how fast the body goes over the ground, how fast the head turns (eased, so a flick is a gust and not a click), and how fast it rises or falls off the ground.
      {
        const nowMs = performance.now(), dt = Math.max(0.004, Math.min(0.1, (nowMs - windAt) / 1000));
        let dy = yaw - windYaw; dy -= Math.round(dy / 360) * 360;
        const rate = (dy / dt) / 300 + ((pitch - windPitch) / dt) / 600 * Math.sign(dy || 1);
        windTurn += (Math.max(-1, Math.min(1, rate)) - windTurn) * Math.min(1, dt * 10);
        windAt = nowMs; windYaw = yaw; windPitch = pitch;
        const body = seat >= 0 && player?.alive !== false ? player : null;
        sfx.air(body ? Math.hypot(body.vx || 0, body.vz || 0) / 9 : 0, windTurn, body && !body.onGround ? Math.min(1, Math.abs(body.vy || 0) / 22 + 0.15) : 0,
          body?.spinRate ? body.spinRate / SPIN.top : 0, (body?.spinTurn || 0) * Math.PI / 180); // 🌀 (a spin's own air: sfx.mjs air)
      }
      if (!document.hidden) sfx.ambient(ambientState(at, f, ocean)); // 🌫️ the bed under everything (sfx.mjs ambient)
      if (at) fireworkSounds(at); // 🎆
    }
  }
  // (Everyone but this page's own body is carried on through a quiet wire and eased back: presentation.mjs.)
  wristXr = !!xr;
  const again = replayTick(now);
  const plan = deathShow ? { replaying: true, worn: false, deckIn: false } : tapePlan(again, !!replay?.held, wristOut), worn = plan.worn;
  const shown = deathShow && again !== null ? again : null; // 🪽 (watching the death: everyone as they were)
  const playingTape = worn && seat >= 0 ? wornTape(again) : null;
  if (raxDebug) {
    const p = playingTape?.live ? playingTape.live.players[seat] : replay && again !== null ? replayBody(seat, again) : null;
    window.raxReplayAt = p ? [again, p.x, p.y, p.z] : null;
  }
  replaySounds(replay?.held && !replay.whole ? again : null);
  const archived = episodePicture?.playback ? episodePicture.frame : null;
  const inReplay = !!(plan.replaying || episodePicture?.playback);
  if (inReplay && !muteLiveComments) {
    liveComments.stop();
    if (voxLine?.line.source === 'tiktok') voxStop();
    scrollback.muteComments();
  }
  muteLiveComments = inReplay;
  const then = archived || (shown === null ? null : (replay?.log || replayLog).find((s) => s.tick >= shown) || (replay?.log || replayLog).at(-1));
  const shownPlayers = pictured ? Array.from({ length: snapshot?.players?.length || 0 }, (_, i) => {
    if (shown !== null) return replayBody(i, shown); // 🎞️ (everyone as they were)
    if (i === seat) return interpolate(history, tick, i);
    const { p, guessed } = shownBody(i, tick, now);
    return remoteEase.sample(i,p,guessed,elapsed);
  }) : [];
  if (raxDebug) window.raxOthersShown = shownPlayers.map((p, i) => (i !== seat && p ? [p.x, p.z, p.yaw] : null)); // 📡 (?debug: where the others are drawn this frame, for a test to measure how evenly they move)
  // 🤖 Drones glide between the two snapshots around the playback tick.
  const shownDrones = (() => {
    if (!pictured || !snapshot.drones?.length) return [];
    let a = history[0], b = history.at(-1);
    for (const snap of history) {
      if (snap.tick <= tick) a = snap;
      if (snap.tick >= tick) { b = snap; break; }
    }
    const t = a.tick === b.tick ? 0 : clamp((tick - a.tick) / (b.tick - a.tick), 0, 1);
    return (b.drones || []).map((d) => {
      const p = a.drones?.find((o) => o.id === d.id);
      return p && Math.abs(p.x - d.x) < 1 ? { ...d, x: p.x + (d.x - p.x) * t } : d;
    });
  })();
  // 🛗 The car's height over (or under) its floor this frame; a bell on arrival.
  if (seat >= 0 && player && !('seat' in boot)) {
    bootMark('seat');
    const line = `way in: module ${boot.module}, view +${boot.view - boot.module}, connect ${boot.connect}, open +${boot.open - boot.connect}, welcome +${boot.welcome - boot.open}, seat +${boot.seat - boot.welcome} (ms)`;
    logNet(line, { good: true });
    console.info(`⏱️ rax ${line}`);
  }
  if (shownAt !== null && seat >= 0 && player) {
    const ms = Math.round(now - shownAt);
    shownAt = null;
    logNet(`paper away → body there in ${ms} ms`, { good: true });
    console.info(`⏱️ rax tab in: ${ms} ms`);
  }
  const identity = selfMember || members.find(m => seat >= 0 ? m.seat === seat : owner && m.owner === owner);
  linkAgents(identity?.handle || (identity?.name && seat < 0 ? 'rax-drone-' + identity.name : null), now);
  const lift = liftAt(now), sky = plazaFrom();
  // 🖼️ The car's pad rides with the car; every panel's piece steps and paints.
  carPad.hidden = !hasCar() || !!scheme()?.ledges;
  towerDialPanel.hidden = BARE_STAGE || !practiceHere() || !!scheme()?.ledges; // (🪨 no radio on the bare roof)
  // 🧩 The yard's pieces stand on the plaza only, and are asked for when it is first seen: by a body standing there or by a drone over it.
  const yardDistance = sky ? Math.hypot(sky.dx - (displayed || freecam).x, sky.dy - (displayed || freecam).y, sky.dz - (displayed || freecam).z) / focusZoom : Infinity;
  if (sky) void mountYard();
  for (const p of yardPanels) p.hidden = room !== 'lobby';
  hushIdleKiosks(now);
  carPad.y = CAR_PAD.y + lift;
  const orbit = orbitStep();
  const miniature = orbit >= 0.94;
  const hideBank = focusedBowl() || miniature || !atPool() || snapshot?.court?.status === 'live';
  if (visitPaint && connected && !joining() && sheetShown && room===STAGE && liveBowl()?.bowlScheme) {
    visitPaint=false;
    streakNote={text:'No Paint opens after the game',until:now+5000};
  }
  if (hideBank || !sheetOpen || down) paintWall.quiet();
  if (hideBank && !poolPanel.hidden) { station.leave(); arcade.pause(); drift.pause(); }
  for (const p of bankPanels) p.hidden=hideBank || (!!p.jukebox && p!==station);
  voicePanel.hidden = focusedBowl() || snapshot?.court?.status === 'live' || !atPool();
  const followedSeat = useMirror ? mirrorBody : bowlGuest && guestMode !== 'overview' && !wristShot && !attract ? ghostOf : -1;
  if (!hideBank && !document.hidden) {
    // A local player owns their selection. Otherwise follow a borrowed lens,
    // then a player at the glass, then the room's idle carousel.
    if (dock?.face===station || station.pen.down) resumeAt=now+rotationMs;
    else if (visitGarden && !watchOnly) showGame(visitTitle,visitGarden);
    else {
      const watching=watchOnly && followedSeat>=0;
      const other=members.find(m=>m.seat!==seat && (!watching || m.seat===followedSeat) &&
        gameFaces.has(m.screenFocus?.id));
      const face=gameFaces.get(other?.screenFocus?.id);
      if (face && (watching || now>=resumeAt)) showGame(face.ride?.slug ?? gardenSlug,face.id);
      else if (now>=resumeAt) showGame(jukeboxAt(roomUTC(now)));
    }
  }
  // Follow the glass as the cartridge changes, without taking a player's seat.
  const guestPanel = bowlGuest && !hideBank &&
    (guestMode==='nopaint' ? paintScreen : guestMode==='jukebox' ? station : null);
  mirroredScreen = watchOnly && connected && (followedSeat >= 0 || guestPanel) && !feedCamera && !globalThis.liveStandby &&
    !replay && !xr && !held && !down && !miniature ? screenFor(followedSeat,guestPanel) : null;
  if (mirroredScreen) {
    // The broadcast eye reports this position back to the room.
    const eye = mirroredScreen.eye;
    ({yaw,pitch} = eye);
    Object.assign(freecam,{x:eye.x,y:eye.y,z:eye.z,yaw,pitch});
  }
  if (visitPractice && room===STAGE && sheetOpen && sheetShown && !document.hidden && !down &&
      connected && !joining() && !held && !typing() && !watchOnly && !dock && player?.alive && !player.skyEntry && !miniature) {
    if (visitPractice==='highbar') approachHighBar(now);
    else if (visitPractice==='trampbowl' && snapshot?.trampBowl) approachTrampBowl(now);
    else if (visitPractice==='rc' && snapshot?.rc) approachRemote(now);
    visitPractice=null;
  }
  if (visitRack && isBowl(room) && (!focusedBowl() || fieldDoor(visitRack)) && sheetOpen && sheetShown && !document.hidden && !down &&
      connected && !joining() && !held && !typing() && !watchOnly && snapshot.stageScheme==='practice' &&
      player?.alive && !player.skyEntry && !miniature) {
    const rack = visitRack;
    visitRack = false;
    if ((fieldDoor(rack) || stoneEnabled(liveBowl()?.bowlScheme,rack)) && player.raxball == null && !holding() && !player.bike && !dock) {
      agentSurface.api.look(stoneTarget(rack));
      const near = doorReach[rack]?.(player) ?? atRack(player,stoneSites[rack]);
      if (!near) {
        const to=stoneApproach(seat,rack);
        // Approach the north bank around the centre mat.
        const route=rack===BLACKOUT.key && player.z<0
          ? {x:player.x<0 ? -5.8 : 5.8,z:0,via:to} : to;
        tapWalk = {...route, y:0, until:now+15000, last:{x:player.x,z:player.z}, rack};
      }
    }
  }
  if (!hideBank && sheetOpen && !document.hidden && !down) {
    if (visitPaint && sheetShown && connected && !joining() && !held && !typing() &&
        !watchOnly && room===STAGE && snapshot?.stageScheme==='practice' && player?.alive && !player.skyEntry) {
      visitPaint=false;
      if (!dock) selectTarget('panel:'+paintScreen.id);
    }
    if (visitGarden && sheetShown && connected && snapshot && !joining() && !watchOnly && !held && !typing()) {
      if (automaticCart) visitGarden=drift.preferred(seat);
      showGame(visitTitle,visitGarden);
      if (dock?.face!==station) selectTarget('panel:'+visitGarden);
      if (dock?.face?.id === visitGarden) visitGarden = visitJukebox = false;
    }
    const at = displayed || freecam;
    const near = mirroredScreen?.face === gardenPanel || Math.hypot(at.x-gardenPanel.x, at.y-gardenPanel.y, at.z-gardenPanel.z) < 7;
    const dockedPanel=!watchOnly && keyPanel();
    // One timer per physical screen. A carousel change alone never wakes it.
    // Let walkers see the two choices before their feet can make one.
    const reading=(mirroredScreen || dock)?.face;
    const readingPaint=reading===paintWall.panel;
    const atPads=seat>=0 && paintPads.some(p=>canReachPad(player,p) && Math.hypot(player.x-p.x,player.z-p.z)<1.8);
    const inUse=id=>members.some(m=>m.seat!==seat && m.screenFocus?.id===id);
    // A TV close-up wakes only this display. Never dock or send it input.
    paintRest.display(paintWall.panel,now,readingPaint || atPads || attract?.panel === paintScreen || inUse('panel:no-paint'));
    const wasCovered=!!station.cover;
    gameRest.display(station,now,reading===station || attract?.panel === OSKIE_PANEL || inUse('panel:'+station.id));
    // A docked or mirrored screen owns the render budget. Keep the shared
    // painting ticking in either view, even when the body faces away.
    if (readingPaint || (!mirroredScreen && !dock))
      paintWall.tick(now,at,view.aimForward(),readingPaint,!!liveBowl()?.bowlScheme);
    else paintWall.quiet();
    const pointer=!locked() && mouseAt && now-mouseAt.at<1500 && mouseAt;
    const target=pointer ? wallStone(pointer.x,pointer.y) : stone;
    paintWall.panel.aim=dockedPanel===paintWall.panel ? paintPadAt(dock.cursor.x,dock.cursor.y)?.action :
      target?.startsWith('paint-') ? target.slice(6) : undefined;
    paintWall.panel.hand=dockedPanel===paintWall.panel ? dock.cursor : paintPoint;
    if (station===gardenPanel && !station.cover) garden.tick(now,near,padFocused && dockedPanel===gardenPanel,gardenPanel.pen,cartridgePad,watchOnly);
    else if (station===gardenPanel && !wasCovered) garden.pause();
    // Blur releases keys and the pointer. While the window is still visible,
    // keep the ride running and release the pad too.
    if (!station.cover && station.ride && station.driftSide==null) arcade.tick(now,dockedPanel,padFocused ? cartridgePad : null,mirroredScreen?.face);
    else arcade.pause();
    if (!visitGarden && dock?.face?.driftSide==null) automaticCart=false;
    if (!station.cover && station.driftSide!=null) drift.tick(now,dockedPanel,padFocused ? cartridgePad : null,mirroredScreen?.face,seat,automaticCart);
    else drift.pause();
  } else if (!hideBank) { garden.pause(); arcade.pause(); drift.pause(); }
  const watchingPaint = guestMode==='nopaint' && mirroredScreen?.face===paintWall.panel;
  const atPainting = room===STAGE && !!(visitPaint || tapWalk?.paint || dock?.face===paintWall.panel || watchingPaint);
  if (showingPaint!==atPainting) {
    showingPaint=atPainting;
    tidyAddress();
    toHost({type:'rax:sheet:place',path:placePath()});
  }
  towerSamples = (!towerDialPanel.hidden || !poolPanel.hidden) && sfx.radios?.get('tower')?.channel === towerChannel ? sfx.towerWave() : null;
  studioMonitor.show(monitorAsked && room === STAGE && !feedCamera && !miniature);
  if (xr && !xrTable && sheetOpen && !down && !held && !typing() && !radial.open) { // (🪑 on a table the hands are giants over the room: they touch nothing in it)
    const body = seat >= 0 ? displayed : freecam;
    if (body) updateXRContacts(xr, { ...body, y: body.y + (seat >= 0 ? lift : 0) });
    else releaseXRContacts();
  } else if (xr) releaseXRContacts();
  acWin.tick({ room, at: displayed || freecam, inside: dock?.way > 0 ? dock.id : null, now }); // 🪟
  partChat.tick(connected ? partition(room)?.chat : null); // 💬
  // A bite normally moves this socket straight back to the bowl. A full
  // court or a different host can require a fresh connection instead.
  const run = snapshot?.jungle?.runners[seat];
  if (connected && room === JUNGLE_ROOM && run?.bitten && snapshot.tick >= run.returnAt + HZ/2) {
    fromJungle = true;
    travel(HOME_ROOM);
    jungleBiteNote(run.bitten, run.gold);
  }
  // The treasure hole remains the runner's earned exit.
  if (connected && seat>=0 && player?.alive && !held && !query.has('film')) {
    if (room===JUNGLE_ROOM && run?.opened && inHole(player)) { fromJungle=true; travel(HOME_ROOM); }
    else if (fromJungle && atPool()) {
      if (fromJungle===true) { send({type:'jungle-return',in:room}); fromJungle=now+2500; }
      else if (now>fromJungle) fromJungle=false;
    }
  }
  if (missionNoticeUntil && now > missionNoticeUntil) { if (notice.startsWith('FUNGUSHEAD IS DOWN')) notice = ''; missionNoticeUntil = 0; }
  // 🧭 An eye that flies into a partition's cube is in it, and one that flies out of it is home, at the same place in the lattice (partitions.mjs crossing).
  if (connected && seat < 0 && !dock && !held && !addressVisit && !query.has('film')) {
    const over = partitionCrossing(room, HOME_ROOM, freecam);
    if (over) { freecam = { ...freecam, ...over.at }; eyeCarried = true; followFlight = null; travel(over.to); }
  }
  if (!miniature) panels.frame(now);
  // Away from the plaza the kiosks are scenery. Their pixels and frame cache
  // survive the crossing, while their input and sound stay in the plaza.
  const sceneryPanels = [];
  if (sky && room !== 'lobby') {
    for (const p of yardPanels) {
      if (!p.frame || (!miniature && yardDistance < 90 && now >= (p.nextSceneryFrame || 0))) {
        p.step();
        p.nextSceneryFrame = now + (yardDistance < 28 ? 80 : 400);
      }
      sceneryPanels.push({ ...p, x: p.x + sky.dx, y: p.y + sky.dy, z: p.z + sky.dz, cursor: null });
    }
    if (!hasCar()) {
      if (!carPad.frame) carPad.step();
      sceneryPanels.push({ ...carPad, x: CAR_PAD.x + sky.dx, y: CAR_PAD.y + sky.dy, z: CAR_PAD.z + sky.dz, cursor: null });
    }
  }
  // 🛗 The car is heard: its hum and the shaft's wind follow how fast it goes.
  sfx.lift(ride && liftWas ? Math.min(1, Math.abs(lift - liftWas.lift) / Math.max(0.001, (now - liftWas.at) / 1000) / 14) : 0);
  liftWas = { lift, at: now };
  // 🚁 Your own drone is heard while you look on; anyone else's when it is near.
  {
    const audible = sheetOpen && snapshot && !held && !down && !replay && !document.hidden && !dock;
    const flying = audible && seat < 0;
    const blades = audible && hasWrist() ? deviceUnfold(view.deviceProgress()) : 0;
    const speed = flying ? Math.hypot(freecam.vx || 0, freecam.vy || 0, freecam.vz || 0) : 0;
    sfx.drone(flying ? 1 : blades * .8, flying ? Math.max(Math.min(1, speed / 16), boostPressure) : blades * .3, flying ? droneRoll : 0);
  }
  if (held && ((seat >= 0 && player) || now > held.until)) {
    if (crossing) {
      const ms = Math.round(now - crossing.at);
      logNet(player ? `crossed ${crossing.from} → ${crossing.to} in ${ms} ms` : `crossing ${crossing.from} → ${crossing.to} gave up after ${ms} ms`, player ? { good: true } : { bad: true });
      console.info(`🫧 rax seam ${crossing.from} → ${crossing.to}: ${ms} ms${player ? '' : ' (no seat)'}`);
      if (player) send({ type: 'seam', from: crossing.from, ms });
      crossedFrom = player ? crossing.from : null;
      crossing = null;
      crossedAt = now;
    }
    if (!player) passage = null;
    held = null;
  }
  if (ride && !ride.rung && !rideMoving(now)) { ride.rung = true; sfx.ringMove(12); }
  // (Between two rooms the digits wait for the body to be set down.)
  if (dial.text && now - dial.at > (dial.wait || DIAL_MS) && !held) {
    if (seat >= 0 && player && hasCar() && inCar(player)) send({ type: 'elevator', to: dial.text });
    dial = { text: '', at: 0 };
  }
  const rideNow = ride && now - ride.at < ride.seconds * 1000 + 2500
    ? { ...ride, moving: rideMoving(now), floor: floorAt(altitude(ride.to) + lift + 0.5, [ride.to, ride.from]) } : null;
  // 🎬 The director's camera, when a film is being shot. A shot that `rides`
  // is in the car's frame: it goes up and down with it.
  filmPlayers = shownPlayers;
  filmRide = rideNow;
  const droneTour = seat < 0 && touring && sheetOpen && !film && !held;
  const fadeStep = Math.min(0.1, elapsed) / (droneTour ? 4 : 0.85);
  droneIdleWeight = droneTour ? Math.min(1, droneIdleWeight + fadeStep) : Math.max(0, droneIdleWeight - fadeStep);
  const filmShot = film?.camera(now) || null;
  if (filmShot) { freecam = { ...freecam, x: filmShot.x, y: filmShot.y + (filmShot.rides ? lift : 0), z: filmShot.z }; yaw = filmShot.yaw; pitch = filmShot.pitch; }
  const blocks = around(), sceneScreens = visibleScreens(blocks);
  if (!miniature) tendScreens(now, sceneScreens);
  // 🩸🔊 What gore did in the last frame is heard (gore.mjs hears, the view hands it over, sfx.mjs makes the sounds): a body or a head coming apart, each piece that lands or bounces, blood spraying and its drops landing. Six a frame at most (pickGoreSounds); sfx.mjs keeps its own count of how many sound at once.
  {
    const heard = view.goreEvents?.() || [];
    if (sfx.ready) sfx.bloodRain(view.goreRain?.(), Math.min(.05, elapsed));
    if (heard.length && sfx.ready) for (const e of pickGoreSounds(heard, 9)) {
      if (e.kind === 'slam') { sfx.bloodSlam(e.seat === seat ? null : e.at, e.speed); continue; }
      if (e.kind === 'burst') { if (e.at.y > -TOWER_DROP / 2) sfx.gibBurst(e.at, e.size); } // (at the street the blow itself brings it: streetHit)
      else if (e.kind === 'land') sfx.gibLand(e.at, e);
      else if (e.kind === 'bonk') sfx.gooBonk(e.at, e);
      else if (e.kind === 'stick') sfx.gooStick(e.at, e.size);
      else if (e.kind === 'snap') sfx.gooSnap(e.at, e.size);
      else if (e.kind === 'pop') sfx.bloodPop(e.at, e.size);
      else if (e.kind === 'balloon') sfx.bloodBalloon(e.at, e.size, e.speed);
      else if (e.kind === 'spurt') sfx.bloodSpurt(e.at, e.size);
      else if (e.kind === 'patter') sfx.bloodPatter(e.at, e.size);
    }
  }
  const outputVolume = volumeHud.frame(now);
  if (outputVolume?.tick && sheetOpen && !document.hidden) sfx.volumeTick(outputVolume.percent, outputVolume.tick);
  if (crashed && now - crashed.at >= DRONE_RESPAWN_MS) {
    crashed = null;
    if (notice === 'CRASHED' || notice === 'SHOT DOWN') notice = '';
    startWarp(null, true);
  }
  const warpStrength = stepWarp(now);
  const flight = Math.max(arrivalFlight(now), now >= timeWarpAt && now < timeWarpAt + 400 ? 0.3 * Math.sin(Math.PI * (now - timeWarpAt) / 400) : 0);
  const body = held || (seat >= 0 ? player : null);
  const here = body ? displayed || body : freecam;
  const roomCube = cubeFromKey(room);
  if (bowlPaint?.pending.size) bowlPaint.expire(now);
  const sampleStamp = seat >= 0 && connected && sheetOpen && !plan.replaying && now - stampAt >= 125;
  if (sampleStamp) stampAt = now;
  const link = (sheetOpen || (blueprint && statsShown)) ? connection.state(now, ws?.readyState === WebSocket.OPEN, ws?.bufferedAmount || 0) : null;
  if (link && ws?.raxRoute?.checking) link.label = 'CHECKING';
  if (link && notice === 'SWITCHING ROUTE') link.label = 'SWITCHING';
  const radio = sheetOpen && link && ws?.readyState === WebSocket.OPEN && link.snapshotAge !== null && !down && !document.hidden ? radioFeedback(link) : null;
  sfx.shoddy(radio);
  const pointer = pointerSource === 'mouse' && !locked() ? mouseAt : null;
  const caps = shownButtons();
  placeSoftKeys(pointerSource === 'touch' && !typing() && document.activeElement !== softKeys && canSay() ? caps.find(b => b.act === 'talk') : null);
  const hovered = pointer && touch.buttonAt(caps, pointer.x, pointer.y);
  mouseSound.frame(hovered ? hovered.name || hovered : null, pointerSource === 'mouse' ? focusObject?.id ?? null : null);
  const filmFrame = replayLog.at(-1);
  const sample = seat >= 0 && sheetOpen && filmFrame && !document.hidden &&
    (!filmFrame.visual || filmFrame.tick - filmFrame.visual.tick >= HZ / REEL_FPS) ? { actors: [], room: [] } : null;
  const contact = seat >= 0 && !plan.replaying && !document.hidden && sheetOpen ? player?.trampoline : null;
  const matTick=matClock.tick(now);
  const matPhase=contact?.origin != null && matTick!=null ? Math.max(1,matTick-contact.origin+1) : null;
  matSoundPhase=soundMat(matSoundPhase, contact, seat >= 0 && !plan.replaying && !document.hidden && sheetOpen ? player?.trampolineBeat : null, sfx);
  const deathView = deathShow ? showCamera(deathShow, now, shown !== null ? replayBody(seat, shown) : null) : null;
  const spinTurn = seat >= 0 && player?.alive && !player.bike && shown === null && !plan.replaying ? (player.spinTurn || 0) + (player.spinRate ? (1 - clamp(debt / DT, 0, 1)) * player.spinSide * player.spinRate * DT : 0) : 0; // 🌀 (between two steps the turn is carried on, so the eye does not step: spin.mjs)
  const outside = !xr && outsideView({ chosen: third, down: hasWrist() && deviceDownLeft(seat, now) > 0,
    sit: player?.sitting && tick - player.respawnTick < HZ * .65, fixed: fixedCamera(),
    dead: seat >= 0 && player?.alive === false && !player.drowned }) &&
    (hasWrist() || (povkite && third)) &&
    !(platformSlab() && (inOffice(player, half()) || (room === STAGE && inTowerOffice(player))));
  const loss = lostOf(now);
  sfx.down(decayOf(now));
  const hearWater = listeningToWorld() && !resting && !prompt.open && !plan.replaying && !film && !document.hidden;
  if (departures.length && (departures[0].room !== room || now - departures[0].at >= 5500))
    showDepartures(departures.filter(d => d.room === room && now - d.at < 5500));
  const exits = sheetOpen && !inReplay ? departures : [];
  // A null pointer aims along the camera's forward ray. Keep the same
  // screen position while the surface preview gives way to live paint.
  const spraySight = canSpray() ? { pointer: chalkPointer || sprayPointer(), ...sprayCap, adjusting:sightsUp() || !!capDrag } : null;
  const releaseVisible = sheetOpen && sheetShown && !down && snapshot && !bootCover && !prompt.open &&
    !document.hidden && !film;
  updateStatus = (worldCues.stopAt || roomUpdate.joining || roomUpdate.resumedUntil > worldClock || release.target) &&
    sheetOpen && sheetShown && !film && !inReplay && !xr && !feedCamera &&
    releaseNotice({now:worldClock, stopAt:worldCues.stopAt, ...roomUpdate,
      waitingUntil:release.waitingUntil, reloadAt:release.checkedUntil >= worldClock ? release.reloadAt : 0,
      playing:release.reloadAt && playingThroughUpdate()});
  if (streakNote?.crossing && (!player || player.airJump===false || player.seaTicks || inTrampBowl(player.x,player.z))) streakNote=null;
  const releaseNote = release.note(now, releaseVisible && !updateStatus && !xr && !feedCamera && !inReplay &&
    !(streakNote && now < streakNote.until));
  // A TV can return to the title without input. Keep the current update
  // queued past the HUD timeout until this screen can actually play it.
  if ((dingPending || announcement) && !secondPlayer && releaseVisible && !release.target &&
      !release.leaving && !inReplay && ws?.readyState === WebSocket.OPEN) {
    if (!sfx.audio && sfx.audible()) void sfx.wake();
    if (sfx.ready && sfx.limiter && sfx.masterVolume.gain.value > 0) {
      if (dingPending) {
        sfx.releaseDing();
        dingPending = false;
        speakAfter = sfx.audio.currentTime + .32;
      }
      if (announcement && !updateVoice && !sfx.scheduledSpeech.size && !voxLine && !micVox && !xr && !crew &&
          sfx.audio.currentTime >= speakAfter && announcement(sfx)) {
        release.spoken();
        announcement = null;
      }
    }
  }
  let pairShown = false, readPair = false, bounceSide = null;
  const scene = {
    departures: exits,
    broadcast: broadcast.read(),
    frameAt: now, simulationRate, blueprint: !sheetOpen && !xr,
    fullscreenInsets, matPhase,
    reveal: deathView?.reveal || null, deathRise: deathShow && showPhase(deathShow, now) === 'watch' ? { left: riseLeft(deathShow, now), of: SHOW.watch } : null, blare: wristBlare, ears: phonesEars || (/^(localhost|127\.0\.0\.1)$/.test(location.hostname) && window.raxWarble) || null, // (🌊 window.raxWarble = { left, right, bass, debug: true }: a warble to look at, here only)
    filmSample: sample,
    bikeLock: player?.bike && lockOn && !plan.replaying ? spotOf(lockOn.id) : null,
    shareReticle: sampleStamp ? shareReticle : null,
    xr, headset: headset.supported, headsetControls: xr ? null : headset.controls,
    inspectScenery: query.has('debug'),
    trickConfirmed: focusedBowl() ? null : (sayTrick(snapshot?.players?.[seat] ?? null), snapshot?.players?.[seat] ?? null),
    basement: room === BASEMENT,
    half: half(),
    seam: { crossingFrom: crossing?.from ?? (now - crossedAt < 400 ? crossedFrom : null), shown: query.get('seams') !== '0' }, // 🫧 the fences on the lines between rooms are drawn (cyan, amber while between two rooms); ?seams=0 hides them
    weather, windSeconds: worldClock / 1000, chimes,
    offlineEyes: then ? null : offlineEyes,
    filmingEye: feedCamera?.id,
    tvEye: sheetOpen && tvEye && now - tvEye.at < 1200 && !archived ? droneAt(tvEye, now) : null,
    eyes: [...(crew?.cameras || []),
      ...(episodePicture?.playback ? episodePicture.frame.eyes || [] : []),
      ...(sheetOpen && !episodePicture?.playback && drones.size ? [...drones.values()].filter((d) => now - d.at < 1500).map((d) => droneAt(d, now)) : []),
      ...(!watchOnly && !crashed && !feedCamera && !(myEye && snapshot?.training?.eye===myEye) && !(warp && !warp.moved) && !spectatorShot && !dock && seat < 0 && !held && !filmShot ? [{ own: true, mirrorOnly: !(chaseMix > 0.20 || pitch > 8), lostFans:ownLostFans, cockpit: chaseMix <= 0.20, pitch, boost: boostPressure, name: '', x: freecam.x, y: freecam.y, z: freecam.z, yaw, vx: freecam.vx || 0, vz: freecam.vz || 0, roll: droneRoll }] : [])],
    place: placeOf(room), // 📍 this room's corner of the world, so where you stand is told in the world's metres
    beyond: !archived && sheetOpen && beyond.size ? [...beyond.values()].filter((b) => simNow - b.at < 1500).map((b) => beyondAt(b, simNow)) : [],
    // ⚽ A ball in the car you ride keeps to the car as this page counts it (the server's count is a moment behind).
    balls: archived ? archived.balls || [] : balls.filter(b => visibleBall(b, simNow)).map(b => {
      if (b.panels) return bowlPlayback.frame(b,simNow,matTick ?? b.roomTick ?? snapshot?.tick);
      const at = ballAt(b, (simNow - b.at) / 1000), own = lift && b.lift !== undefined && Math.abs((b.g || 0) - b.lift) < 0.01;
      return { ...b, ...at, y: own ? at.y - b.lift + lift : at.y };
    }),
    courtyard: sky,
    drones: archived ? archived.drones || [] : shownDrones,
    waveScore: waveScore?.wave === snapshot?.wave ? waveScore : null, waveTick: tick, headsRound: snapshot?.headsRound?.result ? snapshot.headsRound : (then || snapshot)?.headsRound,
    devices: !archived && sheetOpen && devices.size && !plan.replaying ? new Map([...devices].filter(([, d]) => now - d.at < 1500)) : null, // 🛸 the others' devices, out behind them, by seat (device.mjs)
    devicesDown: devicesDown.size ? new Map([...devicesDown].map(([who, until]) => [who, until - now]).filter(([, left]) => left > 0)) : null, // (shot down: ms until each has rebuilt, this page's own among them)
    povkite,
    devicePreview: focusZoom > 1.02 && view.deviceProgress() === 0 ? 0 : launchingDrone || launchedEye ? 1 : 0,
    wheelDevice: wheelCamera?.lift,
    zoomNotes,
    droneBody: !crashed && !archived && seat < 0 ? ownBodySeat() : -1,
    droneLocation: freecam,
    onDevice: (cue,delay) => sfx.device(cue, view.deviceAt?.(),delay), // 🛸 the wrist's screen leaving the arm to be the camera, and docking (device.mjs)
    onKite: out => { if (out) sfx.flap(2); sfx.cable(out ? 3 : 0, out); },
    onSplash: hearWater ? hit => sfx.splash(hit) : null,
    onBubbles: hearWater ? hit => sfx.bubbles(hit) : null,
    onFootfall: sheetOpen && sheetShown && !resting && !prompt.open && !plan.replaying && !film && !document.hidden ? playFootfall : null,
    onVitals: (blueprint || (sheetOpen && sheetShown)) && !resting && !prompt.open && !plan.replaying && !xr && !film && !document.hidden ? playVitals : null,
    sheetCursor: hosted ? sameOriginHost()?.acRaxSheet : null,
    officePatrol: then ? then.officePatrol : officePatrol,
    survival: then ? then.survival : survival,
    fieldResult: snapshot?.phase==='finished' && battlefield(room) && !then ? {
      name:'PVP',progress:seat<0 ? 'OVER' : snapshot.winner===seat ? 'WIN' : 'LOSS',
      action:'Back to bowl in '+seconds,count:0,
    } : null,
    flower: (then || snapshot)?.flower,
    flowerPaint, flowerParts, flowerBeat: then ? undefined : flowerBeat,
    duel: then ? then.duel : duelPlayback.frame(snapshot?.duel,simNow),
    heads: then ? then.jungle?.cats || trainerRows(then) : shownHeads, enemiesLeft: (then || snapshot)?.left ?? 0, wave: (then || snapshot)?.wave || 0, waveElapsed: (then || snapshot)?.tick - ((then || snapshot)?.waveChangedAt ?? 0), boss: (then || snapshot)?.boss || (then || snapshot)?.elite || null, // 🦷 a boss's bar, or an elite's own (one segment)
    replaying: plan.replaying,
    stains,
    board: snapshot?.players?.map((p) => p && [p.kills || 0, p.deaths || 0]) || [], // 📋 each seat's kills and deaths, for the clock tower's board
    // 🎯 The room's goal, said across the top of the screen (the stage's: take the gun, then the heads).
    // (No goal says "pat", in letters or aloud, since 2026-11-29, @jeffrey: "nothing.. just symbols". What is to be pressed is shown by its picture: the pointer, and a finger or a mouse going down.)
    // (`at`: where in the room the goal is, for a marker over it and a nudge toward it when it is out of sight. The gun where it lies; the nearest head, marked only when it is not in view.)
    goal: voice.goal(downed() || down || stale===room ? null
      // ✂️ A box of the room is about to be taken out (cuts.mjs): everyone is told, with the seconds left.
      : [...(snapshot?.cuts || []), ...(snapshot?.adds || [])].some(c => c.at > tick) ? { text: 'stand clear', whole: true, count: String(Math.max(1, Math.ceil((Math.min(...[...(snapshot.cuts || []), ...(snapshot.adds || [])].filter(c => c.at > tick).map(c => c.at)) - tick) / HZ))), sub: 'the room is being rebuilt', color: 0xff5a5f, tag: 'cut' }
      // (Not on a phone: a page under the prompt there is seldom the focused one, though every touch reaches it, and it said 'click to play' for good.)
      // 🪟 The window is not the one in front, so nothing a pad or a key does reaches it: it says how to come back to it. In the Mac app a controller's Home button, held, brings it forward where System Settings › Game Controllers is set so (window.acFocusButton, which the app sets then: PadRouter.focusScript).
      // 🔇 (Shown and not spoken, 2026-11-29: the wire, the sign-in, a window to come back to and a restart are the page's state, not the game's lines. `silent`, as "grab" is.)
    // 🔌 What the page is waiting for, said whole, whenever it has no body and is not looking on by choice: the wire, the sign-in, a sign-in that is slow, one that failed. Never a silent drone.
      : ws?.readyState !== WebSocket.OPEN ? { text: /UNAVAILABLE/.test(notice) ? 'rax cannot be reached: retry' : /DISCONNECTED/.test(notice) ? 'reconnecting to rax' : 'connecting to rax', silent: true, symbol: 'plug', whole: true, color: 0x8fd3ff }
      : seat < 0 && authState === 'failed' ? { text: authTries < 2 ? 'sign-in did not go through: trying again' : 'sign-in failed: reload to try again', silent: true, symbol: 'lock', whole: true, color: 0xff6b6b }
      : signingIn() ? { text: authState === 'slow' ? 'still signing in' : 'signing in', silent: true, symbol: 'lock', whole: true, color: 0x8fd3ff }
      : asleep ? null
      : officePatrol && seat >= 0 && inTowerOffice(player) ? {
        text:officePatrol.phase === 'cleared' ? 'Office clear' : 'Office patrol', silent:true, whole:true,
        count:officePatrol.phase === 'active' ? String(officePatrol.soldiers.length) : '',
        sub:officePatrol.phase === 'active' && !holding() ? (pointerSource === 'pad' ? 'RT punch' : 'click / E punch') : '',
        color:officePatrol.phase === 'cleared' ? 0xa6f5cf : 0xffce85 }
      : schemeAtHand ? { text: schemeAtHand.label + (schemeAtHand.mode === snapshot?.stageScheme ? ' · active' : pointerSource === 'pad' ? ' · RT' : freeCursor ? ' · click' : ' · E'), at: schemeAtHand.at, tag: schemeAtHand.label, verb: 'select', color: 0xabffe0, silent: true }
      : snapshot?.balloons && seat >= 0 && !holding() && !player?.balloon && goalGun() ? { text: 'rack', silent: true, symbol: goalGunKind(), at: goalGun(), tag: 'rack', verb: 'grab', lift: 0.5, color: 0xffdf78 }
      : snapshot?.headsRound && seat >= 0 ? null
      : snapshot?.heads && seat >= 0 ? (!snapshot.armed && goalGun() ? { text: 'grab', silent: true, symbol: goalGunKind(), code: goalGunCode(), color: 0xffe066, at: goalGun(), tag: goalGunCode(), verb: 'grab', lift: 0.6 }
      : snapshot.boss ? { text: `break ${ENEMIES[snapshot.boss.kind]?.name || 'the boss'}`, symbol: ENEMIES[snapshot.boss.kind]?.symbol || 'head', count: `${snapshot.boss.hp}`, color: 0xffb86b, tag: 'head' }
      : snapshot.left ? { text: 'blast!', silent: true, symbol: 'head', count: `${snapshot.left} left`, sub: `wave ${snapshot.wave}`, color: 0xff5a5f, tag: 'head' }
      : snapshot.waveCount ? { text: 'first wave', silent: true, symbol: 'wait', count: String(snapshot.waveCount), color: 0xffe066, tag: 'clock', reducedMotion: reducedMotion.matches, edgeOnly: true } : null) : null),
    // (With a gun in hand: always, so the gun's own picture is there; the pressure's line only where a pad gives pressure.)
    tapTo: tapWalk, bikes: crew?.board ? [...(shownBikes || []), crew.board] : shownBikes || [],
    trigger: !gunHeld && seat < 0 && !screenHasControls ? droneCard() : gunHeld && !screenHasControls ? { safetyAt: safety ? safetyAt : -Infinity, curve: rtCurve.length ? rtCurve : clickTooth(performance.now()), value: rtCurve.at(-1) ?? (firingKeys.size || mouseFiring ? 1 : 0), breakAt: TRIGGER_BREAK, resetAt: TRIGGER_RESET, armed: rtArmed, firedAt: Math.max(rtFiredAt, lastShotAt), shotAt: ownShotAt, cool: heldRocket() ? 1000*rocketCooldown(heldItem()) : heldRail() ? 1200 : heldScatter() ? 800 : heldAuto() ? 90 : sidearm ? sidearm.interval*1000 : 300, name: beretta ? BERETTA.name : null, reloads: !!sidearm, /* (ms until it is ready again: match.mjs SCATTER_SECONDS, AUTO_SECONDS and a pistol's 0.3) */ kind: heldRocket() ? 'rocket' : heldRail() ? 'railgun' : heldScatter() ? 'shotgun' : heldAuto() ? 'smg' : 'pistol', code: objects.find((o) => o.id === snapshot?.items?.find((it) => it.holder === seat)?.id)?.code || null } : null,
    glassBroken: snapshot?.glassBroken != null, // 🪞 the glass by the mat, broken (glass.mjs)
    adds: snapshot?.adds?.length ? cutsDone(snapshot.adds, tick) : null, addsComing: snapshot?.adds?.length ? cutsComing(snapshot.adds, tick) : null, // 🧱 boxes put in, and those on their way
    cuts: snapshot?.cuts?.length ? cutsDone(snapshot.cuts, tick) : null, cutsComing: snapshot?.cuts?.length ? cutsComing(snapshot.cuts, tick) : null, // ✂️ boxes of the room taken out, and those it is warned of (cuts.mjs)
    stage: !!(snapshot?.heads || snapshot?.jungle), // No building or painting during a run.
    roof: !!platformSlab(), // 🏙️ a roof over a street: no planet's hollow under it
    ammo: flowerGun ? null : gunAmmo ?? null,
    // Every seat the room holds, not only the original duel's two. Whoever
    // stands in the car while it runs rides with it.
    players: crew ? [...(episodePicture.players || shownPlayers), ...episodePicture.cast] : lift ? shownPlayers.map((p) => (p && inCar(p) ? { ...p, y: p.y + lift } : p)) : shownPlayers,
    // 🎞️ (In the replay this body is where it was then, looking where it looked, and alive: seen from behind.)
    me: useMirror ? shownPlayers[mirrorBody] : feedCamera ? null : shown !== null && replay?.whole && shownPlayers.some((p) => p?.alive) ? { ...shownPlayers.find((p) => p?.alive), alive: true } // 📼 (a whole game: over whoever is alive in it)
      : shown !== null && shownPlayers[seat] ? { ...shownPlayers[seat], alive: true }
      : seat >= 0 && player ? { ...displayed, wrist:hasWrist(), tabFit:snapshot?.players?.[seat]?.tabFit, paxPull:snapshot?.players?.[seat]?.paxPull, y: displayed.y + lift, yaw: outside ? yaw : yaw + spinTurn, pitch: player.sinkPitch != null && player.alive && !xr ? player.pitch : pitch, swimLook: player.midlife && {yaw,pitch}, spinTurn: outside ? spinTurn : 0, // 🌀 (a spin turns the body off its aim, and through its own eye the eye with it; from outside the camera stays on the aim and the view turns the body: spin.mjs)
          ...(((freeWalk && player.freeWalk) || player.monowheel) && { yaw: player.yaw, pitch: player.pitch, lookYaw: yaw, lookPitch: pitch }), duck: !!player.duck, crouchT: player.crouchT, onGround: player.onGround, vy: player.vy }
      : held ? { ...held, ...(displayed || {}), y: (displayed || held).y + lift, yaw, pitch } : seat < 0 ? null : spawn(seat, 1, half()),
    debug: !!scheme() && debugBoxes,
    airBoxes: fixedBoxes,
    hitboxes: statsShown ? { fixed: fixedBoxes(), open: openEdges() } : null, // 🔲 with the debugging layer: what this body is moved against (the lists move() is handed, above), for the view to draw every volume from
    idleEffect: seat < 0 ? smooth(droneIdleWeight) : 0,
    camera: useMirror ? null : trailGuest ? spectatorShot : bowlGuest ? (eyeZoom === 1 ? spectatorShot : { ...spectatorShot, focalLength: spectatorShot.focalLength * eyeZoom }) : feedCamera || entryView || (deathView ? deathView.camera : crashed ? crashed.camera : xr ? (seat < 0 && !held ? { ...freecam, yaw, pitch } : null) : (fixedCamera() ? schemeCamera(displayed || player, shownPlayers, elapsed) : (climb.out && towerOut(displayed || player, elapsed)) || (dock && !filmShot ? dockCamera(dock, seat < 0 ? droneRoll : 0) : seat < 0 && !held ? { ...freecam, ...(!spectatorShot && !filmShot && chaseMix > 0.005 ? droneBack(chaseMix) : {}), ...(droneFocus && { focusDistance: droneFocus, aperture: 2.8 }), roll: droneRoll, yaw, pitch, ...(filmShot ? { flat: filmShot.flat, zoom: filmShot.zoom, focalLength: filmShot.focalLength, aperture: filmShot.aperture, focusDistance: filmShot.focusDistance } : {}) } : null))),
    mirrored: useMirror,
    watchOnly,
    spectator: seat < 0 && !watchOnly && !joining(),
    spectatorFocus: spectatorShot && { x: spectatorShot.lx, y: spectatorShot.ly, z: spectatorShot.lz, seat: followedSeat },
    trial: guestNeedsHandle() && seat>=0 && player?.alive && !player.midlife &&
      sheetOpen && !down && !inHeadset && !plan.replaying && !radial.open && !typing() &&
      !gibShop.open && !deckOut() && !wristControls() && !signal.shown && !archived
      ? handleCue.read(now, !!dock) : null,
    gate: seat < 0 ? gate : null,
    pair: guestPair,
    onPairCode: letters => {
      pairShown = true;
      readPair = !voxLine && !updateVoice && !micVox && !document.hidden && !signal.shown;
      return readPair ? pairVoice.read(letters, guestPair.until, now, ff1Player && tvWindow(), localSeat) : -1;
    },
    tvMode: tvMode(),
    attractPing: ff1Player && !!attract,
    tvWall: wallTold && wallTold === ws && wallAsked === ws ? wall.read(chatLog, now, tvEye && now - tvEye.at < 1200 ? tvEye.platforms : null) : null,
    titleInput: attract ? null : titleInput,
    guestLogin: !attract && bowlGuest && !selfMember?.handle && !globalThis.liveSubjectSeat && tvMode() ? 'title' : null,
    guestStart: !attract && canStartGuest(),
    guestLive: guestPair && !selfMember?.signedIn && !typing() && !steamQR &&
      !guestPair.checking && !guestPair.userCode && !guestPair.needsHandle ? publicLive(now) : null,
    guestHint: guestControls() ? guestViewHint(pointerSource, watchingPaint && !!guestPair?.url) : null,
    mirrorHint: ownMirror >= 0 && useMirror && !typing() && !radial.open && !deckOut() && !dock &&
      mirrorViewHint(pointerSource, holdMeter?.label === 'body' && holdMeter.progress === 1),
    controller: controller.id,
    padLayout: controller.layout,
    call: sheetOpen ? voice.saying?.() || null : null, // 📞 the line being said, for the caller's picture and words (caller.mjs)
    padSaid: controller.id ? { colour: selfMember?.handle ? ownPadColour : undefined, battery: ff1Player ? tvWindow().raxPadLevels?.[controller.index] : null, id: controller.id, index: controller.index, layout: controller.layout, text: padSaid && now < padSaid.until ? padSaid.text : null } : null,
    stats: statsShown && ((sheetOpen && sheetShown) || blueprint),
    inspectHud: raxDebug && canvas.hasAttribute('data-inspect-hud'),
    missionBoard,
    agents: agentLink.agents, agentFlying: agentFlight.flying(), agentWorking: agentFlight.working(missionBoard), roomKey: room, episodeHud, episodeCamera: !!feedCamera || !!attract, nowPlaying: null, phonesLink: phonesNow && { ...phonesNow, lostFor: phonesLostAt ? now - phonesLostAt : 0 }, seatNotice: seatIdleAt !== null && (seat < 0 || seatIdleForced) && now - seatIdleAt < SEAT_NOTICE_MS ? { out: Math.max(0, (now - seatIdleAt - (SEAT_NOTICE_MS - 500)) / 500) } : null, /* (💬📻 the DJ's captions and what plays are on the wrist's radio face now, not the screen) */ stationWave: towerSamples, speakerPressure: towerSamples ? sfx.towerPressure : 0, capsMode: autoLocking(), myHandle: selfMember?.handle || null,
    nadeArcDots: pullingNade ? nadeArc({...player,yaw,pitch}, drawPower, solids(), snapshot.tick/HZ, half(), fixedBoxes().filter(b => !b.slab && !b.water)) : null,
    nadeDraw: pullingNade ? drawPower : null,
    shotPose: third && gunHeld && shown === null && player ? { ...player, yaw, pitch } : null,
    shotActors, shotHeads, heldMuzzle: third && gunHeld ? heldMuzzle() : null, shotSlab: platformSlab(), shotOpen: openEdges(),
    gauge: !watchOnly && !held && sheetOpen && snapshot && !plan.replaying
      ? vehicleGauge(seat < 0 ? freecam : player, seat < 0) || (seat >= 0 && player?.alive && player.spinRate ? { spin: spinRpm(player) } : null) : null,
    spinAim: spinTurn && !outside ? -spinTurn : null, // 🌀 where the aim is from where the spinning eye looks, degrees to the left: the drift cursor
    sticks: null, // (the whole pad drawn top right was too much: the controls' own caps light instead, LS and RS among them)
    seat: useMirror ? mirrorBody : feedCamera ? -1 : seat,
    // (🏢 In the office the camera is the body's own eye: a camera on a boom behind it would be the other side of a wall.)
    third: outside,
    scheme: player?.times && seat >= 0 ? TIMES_SCHEME : scheme(),
    times: isBowl(room) && liveBowl()?.bowlMode === TIMES_BOWL ? { to: climb.to, typed: climb.typed } : null, // ✖️ the tower stands here; the touch and the typed number of whoever is in it (times.mjs)
    bops: snapshot?.bops || [],
    combos: snapshot?.combos || [],
    trickEnd: trickEnd && performance.now() - trickEnd.at < TRICK_END_MS && !plan.replaying ? trickEnd : null,
    boomLength: (worn ? null : replayPass?.boom) ?? boomLength, // 🎬 (a replay's later passes stand the camera where they like)
    boomOrbit: replayPass && !worn ? replayPass.orbit : boomOrbit, // ⌚ (a worn tape's camera is the tape's own, on the wrist: the room's stays where it is)
    replayRate: replayPass?.rate ?? 1,
    replayHeld: !!replay?.held, replayWhole: !!replay?.whole,
    wristTape: worn ? playingTape : hasWrist() && !downed() ? wristTape(now) : null, deckIn: plan.deckIn && seat >= 0, // ⌚ what this body's wrist shows, and whether the eye is in at it (wrist.mjs)
    wristPreview: wristEntry ? clamp((now - wristEntry.at) / HOLD_MS.wrist, 0.02, 1) : 0,
    decks: watches.seats(now),
    replayPass: replayPass ? replayPass.n : 0,
    startProgress,
    hold: prompt.open ? null : holdMeter,
    throwHint: prompt.open ? null : throwHint,
    debugHold, densityHeld: gamepad.densityHeld,
    aimHeadId: aimedBoss,
    gunLock: (lockOn?.aimTarget && seat >= 0 ? aimTargets.get(lockOn.id) : null) || sightTarget,
    deaths: deathCount,
    arrival: arrivalShown(performance.now()),
    realPlace: realPlaceHere(),
    farHands: [...farHands].filter(([id, h]) => now - h.at < 700 || void farHands.delete(id)).map(([, h]) => h),
    rockets: (then || snapshot)?.rockets || [],
    replayBursts:shown!==null ? replayRocketBursts(replay?.log || replayLog,shown) : null,
    items: (then || snapshot)?.items,
    bowlScheme: (then || liveBowl())?.bowlScheme,
    focusedBowl: bowlFocused((then || liveBowl())?.bowlMode),
    ghosts: then || room !== HOME_ROOM ? null : shades.shown(performance.now()), // 👻 (live, and on the stage alone)
    ribbons, snowFight: (then || snapshot)?.snow, snowSplats: then ? null : snowSplats,
    fireworks: (then || snapshot)?.fireworks,
    sunglasses: (isBowl(room) || room === GIB_ROOM) && seat >= 0 ? lensFor(snapshot?.players?.[seat]?.sunglasses) || null : undefined,
    rc:raceView(then || snapshot,ocean),
    cat: catVoice(catOf(then || snapshot)),
    readyStone, jungleRun: (then || snapshot)?.jungle?.runners[seat >= 0 ? seat : trailLead(shownPlayers || [])?.seat],
    portalView: !archived && !then ? showWindow(simNow) : null,
    windowStep: !archived && !then && !inHeadset && !reducedMotion.matches ? windowStep : null,
    stageScheme: (then || snapshot)?.stageScheme, training: (then || snapshot)?.training, obby: then ? then.obby : livePads || snapshot?.obby,
    obbyTick: then ? tick : padTick,
    padSpeakers: sfx.obbySpeakers.frame(connected && !then && livePads,padTick),
    trainingTick:(then || snapshot)?.tick, trainingPulse:!then && now-trainingCueAt<700,
    pilotOwnsScheme:!!myEye && (then || snapshot)?.training?.eye===myEye,
    trainingResult:(then || snapshot)?.trainingResults?.[seat],
    balloons: then ? then.balloons : renderedBalloons,
    matSpeaker: then ? null : matSpeaker,
    onBounceMath: side => { bounceSide = side; },
    puppetKey: puppetKey(),
    trampoline: then ? then.trampoline : snapshot?.trampoline && (seat >= 0 ? predictedTrampoline || snapshot.trampoline : sampleTrampoline(history, tick)),
    trampBowl: then ? then.trampBowl : snapshot?.trampBowl && (seat >= 0 ? predictedTrampBowl || snapshot.trampBowl : sampleTrampoline(history, tick, 'trampBowl')),
    nadeEffects: (then || snapshot)?.nadeEffects,
    // 🎞️ (In the replay the rounds are the ones that flew then, each where it was at that moment: a round is told with its speed, so between two tellings it is carried along it.)
    bullets: then ? (then.bullets || []).map((b) => { const t = ((archived ? episodePicture.tick : shown) - then.tick) / HZ; return { id: `then-${b.id}`, x: b.x + b.vx * t, y: b.y + b.vy * t, z: b.z + b.vz * t, vx: b.vx, vy: b.vy, vz: b.vz, flown: true, ...(b.slug && { slug: 1 }) }; }) : [...rounds.step(simNow, solids(), (snapshot?.tick || 0) / HZ, half(), openEdges(), platformSlab()),
      ...farShots.filter(b => simNow - b.at < 1500).map((b) => { const t = Math.min(0.12, (simNow - b.at) / 1000); return { id: b.id, x: b.x + b.vx * t, y: b.y + b.vy * t, z: b.z + b.vz * t, vx: b.vx, vy: b.vy, vz: b.vz, flown: true }; })],
    since: (now - latestAt) * simulationRate / 1000,
    holding: seat >= 0 ? objects.find((o) => snapshot?.items?.some((it) => it.id === o.id && it.holder === seat)) || null : null,
    status: sheetOpen ? status : '',
    members: crew ? [...(episodePicture.playback ? episodePicture.frame.members || [] : members), ...crew.cast.map(p=>({seat:p.seat,name:p.episodeRole}))] : sheetOpen ? members : [],
    // Only the overhead labels need live presence under the paper.
    tagMembers: !sheetOpen && !xr ? members : undefined,
    self: sheetOpen ? selfMember : null,
    joinURL,
    connection: link,
    served: ws?.url ? servedFrom(new URL(ws.url)) : null, // 🏙️ the city (or host) this room's socket is on, beside the ping
    roomName: roomCube ? cubeFull(roomCube) : room === 'lobby' ? 'plaza' : room,
    worldPosition: hudPosition(here, body ? lift : 0, sky),
    battery,
    outputVolume,
    micToggle: micAvailable() ? micOn() : null,
    micLevel: micVisible() ? voiceAsk?.level ?? micLevel : null,
    micInterim: micVox || voiceCaption && now < voiceCaption.until ? null : voiceAsk?.interim(now) || null,
    micHint: voiceAsk?.hint,
    micMode: ff1Listening ? 'local' : voiceAsk?.mode,
    droneBoost: manualFlight ? boostPressure : 0,
    droneChase: chaseMix,
    micCaption: !micVox && voiceCaption && now < voiceCaption.until ? voiceCaption.text : null,
    consoleMode,
    version: servedVersion, commit: servedCommit, deployPhase: worldCues.phaseAt ? (worldClock < worldCues.phaseAt ? worldCues.previousPhase : worldCues.phase) : deployPhase, phaseSynced: worldCues.phaseAt > 0, stageAge: stageSince === null ? null : performance.now() - stageSince,
    objects,
    prompt,
    chat: {
      // The elevator's line is typed on the car's screen, not the top line.
      // The elevator's line shows up here too: the car's screen can be out of frame.
      open: chat.open,
      text: chat.text,
      cursor: chat.cursor,
      scroll: chat.open && !liftLine ? scrollback : null,
      lines: chat.open && !liftLine ? chatLog : (exits.length ? chatLog.concat(exits).sort((a,b) => a.at - b.at).slice(-8) : chatLog)
        .filter(l => chat.open || now - l.at < CHAT_SHOWN_MS || voxLine?.line === l || captionTail?.line === l),
      captionTail,
      vox: voxLine ? { line: voxLine.line, word: voxLine.wordIndex, seconds: voxLine.seconds, loading: !voxLine.voice } : micVox, // 🗣️ (the line being said, and which of its words)
      lift: liftLine && chat.open,
    },
    tower: hasCar() ? { ...(tower || { here: null }), count: standing(), lift, screen: carScreen(rideNow) } : null,
    skyline: sky ? { top: towerTop, ...sky } : null,
    hung: sky ? hungFor({ i: -sky.dx / SPAN, j: -sky.dz / SPAN }, -sky.dy, Infinity) : [], // 🪐 the planets hung over home, from wherever in it this room is
    car: hasCar() && seat >= 0 && inCar(player) && !rideMoving(now),
    plainTags: !!film,
    ride: rideNow,
    radial: radial.open
      ? {
          items: radial.items,
          bowl: radial.bowl,
          kidlisp: radial.offline || radial.category==='kidlisp',
          selected: radial.selected,
          title: radial.title,
          ready: !!prompt.text.trim(),
        }
      : null,
    touch: touchHUD() ? touch.state(movePad(caps)) : null,
    showMouseLookShortcut: showMouseLookShortcut(),
    mouseLookHovered: !!hovered?.mouseLook,
    touchButtons: caps.filter(b => !b.mouseLook).map((b) => ({ ...b, hovered: b === hovered, held: [...touch.pressed.values()].some((p) => p.name === b.name) || (softPressed && b.act === 'talk') || (b.name === 'duck' && ducked()) })),
    input: controlMode(), // (🎮 a pad remembered from before the reload counts until it is pressed again, or the keys are)
    physicsDebug: statsShown && !plan.replaying && player?.alive && (!player.bike || skating())
      ? { grounded: player.onGround, speed: Math.hypot(player.vx, player.vz), vy: player.vy, hop, fraction: debt / DT } : null,
    debugRate: debugClock ? simulationRate : null,
    below60Ms: stalls.below60Ms,
    lanes: statsShown ? wire.reading() : null, // 📡 the ` panel's wire rows (wire.mjs)
    pageStats: statsShown && hosted ? pageStats() : null, // 🧮 the page this world sits in: the panel's page rows
    stallNote: stalls.note(),
    walls,
    cube: miniature ? [] : cube,
    clickTrack: clickLockMode && !keyboardLockEnabled,
    lockSearching: autoLocking() && !flowerGun && !lockOn && !dock && seat >= 0 && player?.alive,
    removableBuild: ownBuild,
    focusTargetable: !!focusObject && !!canTarget(focusObject.id),
    canCycleTargets: !!lockOn && cycleTargets(pointerSource === 'pad').length > 1,
    lockedOn: !!lockOn, lockEnemy: !!lockOn && enemyTarget(lockOn.id),
    lockCursor: lockOn?.cursor,
    screenCursor: dock && !dock.id.startsWith('panel:') ? dock : null,
    wristTab: !replay?.held ? wristTab : null,
    seatStats: askStats(),
    flowerProgress: myFlowers(),
    scoreRoster, scorePage: (deckOut() && wristTab === 'scores' && !replay?.held && askScores(), wristPage),
    wristCursor: (deckOut() !== wristCursorFor && (wristCursorFor = deckOut()) && (wristCursor = { x: 0, y: 0 }), deckOut() ? wristCursor : null),
    wristPressure: wristInput ? rt : 0,
    wristPushHint: wristInput && now < wristHintUntil && Math.floor((wristHintUntil - now) / 200) % 2 === 0
      ? (controller.layout.startsWith('m30') ? 'C push' : 'RT push') : '',
    wristFrames, shareWrist: hasWrist() && (members.length>1 || roomSpectators) && ws?.readyState===WebSocket.OPEN ? (tab,image)=>send({type:'wrist-face',in:room,tab,image}) : null,
    wristPiece: (deckOut() || worn || (hasWrist() && player?.alive && !xr && (view.wearerFaceVisible() || members.length>1 || roomSpectators))) ? wristMenuNow() : null, // 🧩 (the menu's piece, painted on the face: wrist.mjs wristPiece)
    docked: !!dock,
    zoomClickAge: !third && !wristControls() ? now - wheelClickAt : Infinity,
    nearZoom: zoomShot ? zoomShot.zoom : now - takeoverAt < 620 ? 1 - .18 * (1 - (now - takeoverAt) / 620) ** 2 : useMirror || crashed || spectatorShot || wristControls() ? 1 : focusZoom,
    wristMagnification,
    scanner: droneLens,
    steady: Math.max(0, Math.min(1, (rtCurve.at(-1) ?? 0) / TRIGGER_BREAK)), // 🫳 (a trigger part squeezed steadies the hand)
    removeArmed:
      removeArmed && focusObject?.id === removeArmed.id && performance.now() - removeArmed.at < 2000 ? removeArmed.id : null,
    notices: [], // The "ready v0" build notices are retired (2026-11-03); the prompt block tells the story.
    braincells: !sheetOpen ? null : (() => {
      // Ease the shown count toward the real one; each drop is spent.
      if (braincells === null) return null;
      const gap = shownBraincells - braincells;
      if (Math.abs(gap) < 1) shownBraincells = braincells;
      else shownBraincells -= Math.sign(gap) * Math.max(1, Math.ceil(Math.abs(gap) * 0.06));
      return Math.round(shownBraincells);
    })(),
    spending: braincells !== null && shownBraincells > braincells + 0.5,
    tiles,
    park,
    around: blocks,
    field: groundsOf(room),
    home: home && home.room === room ? home.lot : null,
    floorAim: focusObject || !sheetOpen || scheme()?.hud?.aim === false ? null : floorAim,
    chalk: (practiceHere() || CHALK) ? chalkStrokes : [],
    chalkVersion,
    bowlPaint: room === STAGE ? bowlPaint : null,
    paintClear,
    platformPaint: room === STAGE ? platformPaint : null,
    chalkLocal,
    spraySight,
    sprayAim: spraySight && !chalkLocal.length ? markOnBowl(spraySight.pointer) : null,
    chalkMode,
    // (Between two rooms the body is `held`: the face stays up over the hop, where it used to blink out when the car's pad was pressed.)
    face: seat >= 0 && (player || held) && scheme()?.hud?.face !== false ? { ...face, health: (player || held).health, alive: (player || held).alive, seat, pitch, turn: gamepad.lookX + (keys.has('KeyA') || keys.has('ArrowLeft') ? -0.5 : 0) + (keys.has('KeyD') || keys.has('ArrowRight') ? 0.5 : 0) } : null,
    devLog: sheetOpen ? devLog.filter((d) => now - d.at < 120000).map((d) => ({ ...d, age: (now - d.at) / 1000 })) : [],
    owner,
    focusObject: room===BLACKOUT.key && focusObject?.id?.startsWith('zombie:') ? null :
      focusObject || (peerWarpHint.amount > 0 ? aimTargets.get(peerWarpHint.id) : null),
    peerWarpAmount: peerWarpHint.amount,
    builder,
    builderNames,
    netLog, reconnect,
    connected: !down,
    offline: sheetOpen && down, outageAge: worldCues.stopAt ? Math.max(0, worldClock - worldCues.stopAt) : null,
    // 📡 (the screen in place of the world; or, briefly after, the fade over the first picture)
    noSignal: signal.shown ? { since: signal.since, mild: reducedMotion.matches, hint: sheetShown, reconnect }
      : signalCut(signal, now) !== null && !reducedMotion.matches ? { cut: signalCut(signal, now) } : null,
    silence: roomDistortion(loss, now, reducedMotion.matches),
    wristSkizz: (skizzNow = skizzOf(now, loss)), wristHeld: wristOut && down && stale === room && sheetOpen && sheetShown && !xr && !film, // (⌚ `bare` hides the wrist with the panels; not one that was up when the room went)
    asleep,
    warpStrength: reducedMotion.matches ? 0 : warpStrength,
    flight: reducedMotion.matches ? 0 : flight,
    radio,
    wire: updateStatus || (episodeHud?.release ? null : releaseNote)
      || (sheetOpen && !down && streakNote && now < streakNote.until ? streakNote : null)
      || (sheetOpen && !down && !gate && courtNote() ? {text:courtNote(), color:0x96f6dc} : null),
    cursor: sight || sightGlide,
    gazePointer: pointerSource === 'mouse' && !locked() ? mouseAt : null,
    cursorHover: sight && (sightDrag || (pointer && overSight(sight, pointer.x, pointer.y))) ? { gun: heldKind() === 'shoot' && !!player?.alive, punch: officeFists(), dragging: !!sightDrag } : null,
    pointerSource,
    handlePoint: pointer,
    freeCursor: freeCursor && pointerSource !== 'pad',
    reticle: !watchOnly && !feedCamera && !xr && hosted && sheetOpen && !down,
    orbit: xr ? 0 : orbit,
    cornerEntry: hosted,
    cornerScale,
    // Origin already supplies a sky or spectator camera. A ground spawn here
    // would send the eye down to the floor and snap it back up at handoff.
    flyTo: seat < 0 && hosted && sheetOpen && room !== STAGE ? gate ? { ...freecam, yaw } : lastBody?.room === room ? { ...lastBody } : spawn(lastSeat >= 0 ? lastSeat : 0, 1, half()) : null,
    jobs,
    builds: sheetOpen ? buildRows() : [],
    worldTime: archived ? episodePicture.tick / HZ : worldTime,
    locked: locked(),
    flash: escFlash,
    flashlightOn,
    shotFlashes: now - (shotFlashes.at(-1)?.at ?? -Infinity) < 300 ? shotFlashes : [],
    legend: sheetOpen && sheetShown && seat >= 0 && legendShown() && !forTape,
    forTape,
    crib: cribOpen && sheetOpen && sheetShown,
    corner: !feedCamera && !attract && sheetOpen && sheetShown && !down && !film && !forTape,
    screens: sceneScreens,
    screenPrograms,
    notepatVoices: notepatScreen.voices,
    poolSurface: poolPanel.hidden ? null : pool.surface,
    panels: panels.list.filter((p) => !p.hidden).concat(sceneryPanels),
    bare: !!feedCamera || !!attract || !!xr || orbit > 0 || !sheetOpen || !sheetShown || down || !!film,
    gibLog:player?.midlife ? replayLog : null,
    gibEvent:player?.midlife?.kind==='air' && view.gib.frame?.kind!=='air'
      ? snapshot?.events?.find(e=>e.type==='gib' && !e.zombie && e.seat===seat && e.tick===player.midlife.tick) : null,
    held: {
      keys: [...keys],
      pad: controller.layout !== 'standard' ? controller.held : heldPadControls,
      logical: heldPadControls,
      analog: gamepad.analog,
      context: watchOnly || gardenActive || gardenReleasing ? null : hintContext,
      touch: [...(touch.stick ? ['left'] : []), ...(touch.look ? ['right'] : [])],
    },
  };
  if (keepView) Object.assign(scene,keepView);
  else if (mirroredScreen) {
    scene.camera = dockCamera(mirroredScreen);
    scene.nearZoom = mirroredScreen.zoom * eyeZoom;
    scene.spectatorFocus = scene.camera.face;
    scene.docked = true;
    scene.focusObject = null;
  }
  if (!then && scene.items?.length) scene.items = sampleWaveItems(history, tick, scene.items);
  // Sample after scene.balls has advanced playback exactly once for this draw.
  const preview = scene.stats && scene.physicsDebug && !then && !scene.bare && !scene.camera && !scene.docked && !scene.deckIn && !xr;
  ballPreview = preview ? trackBall(ballPreview, balls[0], bowlPlayback, ballStride) : null;
  if (ballPreview) scene.physicsDebug.ball = ballPreview;
  saberPreview = preview && duelPlayback.duel ? duelPreview(scene,readyMove,solids()) : null;
  if (saberPreview) scene.physicsDebug.duel = saberPreview;
  const watching = !scene.bare && guestControls();
  if (!window.raxSteam && !scene.bare && !scene.replaying && !film && !xr && !down &&
      !typing() && !deckOut() && !dock && !signal.shown && !globalThis.liveSubjectSeat &&
      !document.documentElement.classList.contains('rax-second-alone')) {
    if (titleControls()) scene.steamMode = steamQR ? 'scan' : 'title';
    else if (watching) scene.steamMode = 'link';
  }
  tendPagePointer(!!spraySight?.pointer && !scene.bare && !useMirror, watching);
  const inShop = room === GIB_ROOM && player?.alive;
  const shopping = (inShop || player?.midlife?.phase === 'hall') && seat >= 0 && !down && sheetOpen && !xr && !scene.bare && !scene.mirrored &&
    !typing() && !dock && !radial.open && !deckOut() && !signal.shown && !scene.camera && !scene.replaying &&
    !document.documentElement.classList.contains('rax-second-alone');
  // A predicted crossing can move back outside on the next snapshot.
  // Start the ticker only once the room has accepted this visit.
  laklok.tick(connected && shopping && !archived && (inShop || snapshot?.players?.[seat]?.midlife?.phase==='hall'));
  if (shopping) {
    scene.gibShop = gibShop;
    scene.marquee = laklok.display;
  } else gibShop.show(null);
  // A preview look is local. The audience always sees the sharing player's
  // own character, even when the camera is following someone else.
  if (seat >= 0 && !scene.bare && !scene.replaying && !camera.rolling && !useMirror && !signal.shown) {
    scene.facecam = facecam.frame(now, reducedMotion.matches);
    if (scene.facecam && !scene.facecam.sharing && puppetLook) scene.facecam.look = puppetLook;
  } else if (seat < 0 && connected && sheetOpen && sheetShown && !down && !signal.shown &&
      !film && !xr && !scene.replaying && !archived && !feedCamera && !camera.rolling &&
      !globalThis.liveStandby && (!scene.bare || attract || globalThis.liveSubjectSeat)) {
    scene.facecam = puppets.frame(members, now, followedSeat >= 0 ? followedSeat : ghostOf);
  }
  view.render(scene);
  matSpeaker?.bounce(performance.now(), connected && !inReplay && scene.seat === seat ? scene.me : null, bounceSide, simulationRate);
  showFacecamControl(seat >= 0 && scene.facecam && view.facecamBounds());
  if (!readPair) pairVoice.clear();
  const steamControl = scene.steamMode && view.steamBounds();
  showSteamControl(steamControl);
  const handleControl = scene.trial && view.handleBounds();
  showHandleControl(handleControl);
  if (handleCue.painted(!!handleControl, now, reducedMotion.matches,
      !voxLine && !updateVoice && !secondPlayer && !micVox)) openHandleAccount();
  const approach = !scene.bare && seat>=0 && (inShop ? 'hall' : player?.midlife?.phase);
  const roomLabel = !scene.bare && seat>=0 && player?.skylight ? 'Under the trampoline. Swim to the circle of light and jump to get out.' :
    approach==='fall' ? 'Move forward through the “o” in “gib shop”.' :
    approach==='sink' ? 'Swim forward through the “o” in “gib shop”.' :
    approach==='hall' && !gibShop.open ?
      'Walk past the tables and drop through the “o” in “rax bowl” at the far end to return.' : '';
  const steamLabel = steamControl?.mode === 'scan' ? 'Scan for raX on Steam. Press B to return to sign-in.' : '';
  const shopLabel = gibShop.label;
  const barLabel = !scene.bare && !dock && highBarOpen() && (player?.highBar || (!holding() && canReachBar(player)))
    ? highBarLabel(player,scene.input) : '';
  const atBowl = !scene.bare && !dock && scene.seat>=0 && scene.trampBowl && scene.me;
  const letter = atBowl && letterFor(atBowl.trampolineBeat?.letters);
  const trampLabel = letter ? letter.letter+'. '+letter.examples.map(e=>e.word+' /'+e.phones+'/').join('. ')+'.' :
    atBowl?.onGround && Math.abs(atBowl.x-TRAMP_BOWL.x)<TRAMP_BOWL.lane && atBowl.z<=-WALK.inner && atBowl.z>=-WALK.outer ?
      'Alphabet trampoline. Hold forward toward the orange rim. '+(atBowl.wings ? 'Hold jump to glide.' : 'Jump, then jump again at the top.') : '';
  const remoteLabel = !scene.bare && !dock && scene.rc && (scene.rc.driving
    ? 'RC car. Steer with WASD or the left stick. Jump with Space or A. Boost with Shift or RT. B or Back returns to the remote.'
    : scene.rc.mine ? 'RC remote. Press F, RT or Drive to race. X or Drop puts it down.'
    : reachRemote() ? 'RC remote nearby. Press Y or tap Take.' : '');
  const fuseLabel = !scene.bare && !dock && reachFuse() ? 'A firework fuse. Press F, RT or Light to light it, then stand back.' : '';
  const catLabel = !scene.bare && !dock && reachCat() ? 'Raxbear is here. Press F, RT or Use to pet her.' : '';
  const label = attract ? 'raX TV. Press a button or move a stick to show sign-in.' :
    pairShown ? guestPair.userCode ? 'Check the sign-in code on your phone before continuing.' :
      'Enter the four-digit sign-in code on your phone.' :
    barLabel || trampLabel || (shopLabel && roomLabel ? shopLabel+' '+roomLabel : shopLabel || roomLabel) || steamLabel || remoteLabel || fuseLabel || catLabel || (!scene.bare && (scene.mirrorHint?.label ||
    guestLabels[watching ? (watchingPaint && guestPair?.url ? 'nopaint' : 'watch') : scene.guestStart ? 'play' : scene.guestLogin])) || (snowReady() ? 'Snowball fight. On snow press F, click, RT or Snowball to make a snowball. Hold it to draw back and let go to throw. A body is one point, a head two, first to ten wins.' : focusedBowl() ? 'Focused bowl. WASD moves, mouse aims and Space jumps.' + kiteLabel : scene.trial ? tvGuestBody() ? guestLabels.trial : trialLabel : promptUnavailable() ? localLabel : playLabel);
  const description = scene.guestLive && !scene.bare ? label + ' ' + scene.guestLive.label : label;
  if (canvas.ariaLabel !== description) canvas.ariaLabel = description;
  if (bootCover && ((connected && snapshot) || signal.shown)) {
    bootCover = false;
    requestAnimationFrame(()=>document.documentElement.classList.add('rax-ready'));
  }
  // The host can peel back the corner once this frame has been drawn.
  if (revealTrip != null && (connected || signal.shown)) {
    toHost({ type: 'rax:sheet:ready', trip: revealTrip });
    revealTrip = null;
  }
  // 🕸️ Tell the prompt once that this world is drawn with WebGPU: its paper goes see-through over it (lib/rax-sheet.mjs `layWires`).
  if (hosted && !wiresSaid && canvas.raxStats?.backend) {
    wiresSaid = true;
    if (canvas.raxStats.backend === 'webgpu') toHost({ type: 'rax:sheet:wires' });
  }
  // The profiler belongs to the world. Let its pixels through both
  // translucent layers without copying them into Prompt's frame buffer.
  if ((blueprint && statsShown) || chartClip) {
    const chart = blueprint && statsShown && canvas.raxStats?.hudRegions?.find(r => r.id === 'debug-chart');
    const clip = chart ? [chart.x,chart.y,chart.w,chart.h,innerWidth,innerHeight].join(',') : '';
    if (clip !== chartClip) {
      chartClip = clip;
      let box = null;
      if (chart) {
        const pixel = view.hudPixel(), origin = canvas.getBoundingClientRect();
        box = { x: origin.left + chart.x * pixel, y: origin.top + chart.y * pixel,
          w: chart.w * pixel, h: chart.h * pixel };
      }
      if (hosted) toHost({ type: 'rax:sheet:chart', box });
      else paper.chart(box);
    }
  }
  camera.frame(currentTake);
  const monitorEye = displayed || freecam;
  studioMonitor.sample(now,dock?.id === 'panel:episode-monitor' || Math.hypot(monitorEye.x-studioMonitor.panel.x,monitorEye.z-studioMonitor.panel.z)<15,dock?.id === 'panel:episode-monitor');
  if (raxDebug && window.raxCamLog) { const e = view.aimOrigin(), f = view.aimForward(); window.raxCamLog.push([now, displayed?.x, displayed?.y, displayed?.z, e?.x, e?.y, e?.z, f?.x, f?.y, f?.z, corrections.count, performance.now()]); } // (?debug: the body drawn and the camera's eye, frame by frame: test/camera-smooth-browser.mjs)
  if (!holdBusy) holdStep = -1;
  if (sample) {
    const eye = view.aimOrigin(), ray = view.aimForward();
    filmFrame.visual = { ...sample, tick: filmFrame.tick, targets: view.replayTargets(),
      pov: eye && ray ? { eye: { ...eye }, ray, up: view.cameraUp().slice(), look: view.replayLook(), first: !third && !fixedCamera() && !!player?.alive } : null };
  }
  if (!xr) postProcess(elapsed);
  film?.frame(now);
  tendWristWarning(now);
}
// The watch's nearby-enemy warning sounds from the same wrist as its lights.
let phonesNow = null, phonesLostAt = 0, phonesWereLinked = null; // 📶 (the pair's link to the watch this frame, and since when it has been dropped)
let wristWarningAt = 0, phonesLoud = 0, loudAt = -Infinity; // (🎧 the radio's eased loudness in headphones, 0..1, and when it was last told to the room)
function tendWristWarning(now) {
  const r = !replay && !document.hidden && sheetOpen ? view.wristWarning() : null;
  if (!r) return;
  const close = Math.max(0, Math.min(1, 1 - (r.near - 2) / 28));
  if (now - wristWarningAt < 1500 - 1300 * close ** 1.6) return;
  wristWarningAt = now;
  sfx.radarBeep(r.at, close, !!(seat >= 0 && player?.phones)); // 🎧 (deeper in headphones)
}
// The frame clock stops under other pieces. Report screen transitions
// directly, without sending a prompt line, piece name or address.
let viewRetry;
function shareACView() {
  clearTimeout(viewRetry);
  if (ws?.readyState !== WebSocket.OPEN || ws.left || ws.acRoom !== room || !selfMember) return;
  const view = sheetOpen ? null : away ? 'piece' : blueprint ? 'prompt' : null;
  if (ws.acView === view) return;
  if (send({ type: 'ac-view', in: room, view })) ws.acView = view;
  else viewRetry = setTimeout(shareACView, 250);
}
function coverACPiece(covered) {
  if (away === covered) return;
  away = covered;
  if (away) {
    chartClip = '';
    sfx.quiet();
  } else {
    last = performance.now(); // No catch-up for the time spent unseen.
    debt = 0;
  }
  queueMicrotask(shareACView);
}
function changeSheet(open, live = false) {
  if (sheetOpen !== open) clearTimeout(unlockCheck);
  const opening = !sheetOpen && open;
  // A warm return keeps the player's view. Cold entry has its own flight.
  if (hosted && ((sheetOpen && !open && live) || (opening && blueprint))) {
    turnPaper(sameOriginHost()?.document.getElementById('aesthetic-computer'), !open);
  }
  sheetOpen = open;
  if (open) enteredRax = true;
  blueprint = !open && live;
  queueMicrotask(shareACView);
  sfx.blueprint(blueprint);
  view.paper(open || live);
  if (!open || opening) setFreeCursor(false);
  if (!open) {
    sheetShown = false;
    closeFacecam();
    pairVoice.clear();
    handleCue.clear();
    showHandleControl(null);
    clearLogin();
    visitGarden = visitJukebox = visitRack = visitPaint = false;
    visitPractice = null;
    addressVisit = null;
    entryView = null;
    if (wristControls()) stowDeck();
    if (dock) comeOut();
    chat.open = cribOpen = false;
    chalkMode = null;
    tapWalk = tapShot = null;
    closeBuild();
    if (locked()) document.exitPointerLock();
    if (!live) {
      sfx.quiet();
      parked = true;
      recovery.stop();
      if (ws && ws.readyState !== WebSocket.CLOSED) {
        ws.left = true;
        ws.close(1000,'left');
      }
    }
  }
  syncMic();
  headset.show(sheetOpen && sheetShown);
  if (!open && !live) return;
  parked = false;
  last = performance.now();
  debt = 0;
  // Join while the paper is still down. The camera follows its progress.
  if (!ws || ws.readyState === WebSocket.CLOSED || ws.left) connect();
  if (!open) return;
  // The prompt's hidden preview never takes a player slot.
  if (guestPlay && wantsTrial() && !selfMember?.handle && !selfMember?.trial) send({type:'guest-play'});
  if (opening && selfMember?.trial && selfMember.signedIn) send({type:'handle-check'});
  if (!(seat >= 0 && player)) shownAt = performance.now();
  canvas.focus();
  void sfx.wake();
  if (!guestInBowl() && !freeCursor && !touch.active && !headset.supported && !player?.times) {
    try { Promise.resolve(canvas.requestPointerLock()).catch(() => {}); } catch {}
  }
}
const paper = !hosted && promptLayer({
  independentDensity: nativePane,
  density: () => view.densityNow(),
  setDensity: value => view.densityTo(value),
  grid: g => view.grid(g),
  toggleChart: toggleStats,
  enter: () => changeSheet(false,true),
  unavailable() {
    // Keep the local game, seat and camera alive. Escape still dismisses
    // controls and frees a captured mouse even without an AC server.
    if (wristControls()) stowDeck();
    chat.open = cribOpen = false;
    chalkMode = null;
    closeBuild();
    if (locked()) document.exitPointerLock();
    canvas.focus();
  },
  cover: coverACPiece,
  resume(destination) {
    sheetShown = true;
    changeSheet(true);
    if (typeof destination === 'string' && destination !== room) travel(destination);
    else if (pointOf(destination)) visitPoint(destination);
  },
});
if (paper) retunePaper = paper.retune;
if (hosted) {
  // 🌙 A pointer over the prompt wakes the sleeping room (typing does not: the words are the prompt's).
  const stir = () => sleep.wake(performance.now());
  const paperHost = sameOriginHost();
  const wakeEvents = ['pointermove', 'pointerdown', 'wheel', 'touchstart'];
  for (const kind of wakeEvents)
    paperHost?.addEventListener(kind, stir, { capture: true, passive: true });
  // The prompt outlives a reloaded game. Its listeners would hold the entire old scene.
  window.addEventListener('pagehide', e => {
    if (!e.persisted) for (const kind of wakeEvents) paperHost?.removeEventListener(kind, stir, true);
  });
  window.addEventListener('resize', stir);
  window.addEventListener('message', (e) => {
    if (e.source !== window.parent || e.origin !== location.origin || !['rax:sheet', 'dool:sheet'].includes(e.data?.type)) return;
    sleep.wake(performance.now()); // 🌙 Any word from the host: the grid, the theme, focus, the paper.
    if (e.data.toggleChart && blueprint && !away) toggleStats();
    if (e.data.escape && sheetOpen) { pressKey('keydown', 'Escape', 'Escape'); return; }
    // The prompt's pixel grid rides along: our pixels become its pixels.
    if ('grid' in e.data) { view.grid(e.data.grid); showWorld(); }
    // And its theme: a light prompt sits over the day room, a dark one over the night.
    if ('dark' in e.data) view.theme(e.data.dark);
    // A room asked for by address (aesthetic.computer/botbop, rax~room).
    const destination = e.data.room;
    if (typeof destination === 'string') { addressVisit = null; roamed = true; travel(destination); }
    else if (pointOf(destination)) visitPoint(destination);
    if ('rest' in e.data && resting !== (e.data.rest === true)) {
      resting = e.data.rest === true;
      if (!resting) {
        last = performance.now(); // No catch-up for the time spent resting.
        debt = 0;
      }
    }
    if ('away' in e.data) coverACPiece(e.data.away === true);
    // (A resting loop keeps running, slower; the next frame picks up the rate.)
    // The HUD shows only between the paper's full drop and the start of its
    // return, so nothing pops in or out mid-fade (2026-11-03).
    // (The room no longer scales with the crosshair's hover blink.)
    if (e.data.phase === 'opened') sheetShown = true;
    if ('open' in e.data) {
      revealTrip = e.data.open ? e.data.trip : null;
      // Keep an existing player or drone when another piece takes over.
      // A preview that was never entered still disconnects.
      const keepRoom = away && blueprint && enteredRax && ws?.readyState === WebSocket.OPEN && !ws.left;
      changeSheet(e.data.open === true, e.data.blueprint === true || keepRoom);
    } else { syncMic(); headset.show(sheetOpen && sheetShown); }
  });
  toHost({ type: 'rax:sheet:hello', chart: true, liveEntry: true });
  toHost({ type: 'rax:sheet:place', path: placePath() });
} else {
  connect();
  if (window === top && !query.has('film') && !secondPlayer && !consoleMode &&
      (promptUnavailable() || ['aesthetic.computer','rax.ac'].includes(location.hostname))) {
    // Reuse the early frame or start it here if the page did not.
    if (promptUnavailable() || location.hostname === 'rax.ac') paper.warm();
    else setTimeout(paper.warm, 350);
  }
  // Keep the detected controls on direct entry and reload. A desktop click
  // captures the mouse. Wake audio even if a HUD action consumes that click.
  if (!consoleMode && !ff1Player && !secondPlayer && matchMedia('(hover: hover) and (pointer: fine)').matches) {
    canvas.addEventListener('pointerdown', () => void sfx.wake(), { once: true, capture: true });
  }
}
// 🥁 (Under the AC prompt the frames are the host's: one clock for both pages. An older host has none, and this page keeps its own.)
const hostClock = hosted ? sameOriginHost()?.acFrameClock : null;
const headset = immersive({ frame, release: releaseXRContacts, clock: hostClock?.join ? hostClock : null, getYaw: () => yaw, transition(entering) {
  inHeadset = entering;
  if (entering) setFreeCursor(false);
  releaseInput();
  debt = 0; last = inputAt = performance.now();
  if (entering) {
    if (locked()) document.exitPointerLock();
    if (dock) comeOut();
    if (lockOn) selectTarget(null);
    closeBuild();
    void sfx.wake();
  } else canvas.focus({ preventScroll: true });
} });
syncMic();
headset.show(sheetOpen && sheetShown);
paper && paper.restore(); // (🔁 at /prompt: the prompt comes up over the game, as before a reload. Last: entering reads all of the above.)
