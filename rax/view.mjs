import { exitTarget, promptUnavailable } from './prompt-layer.mjs';
import { CHAT_MAX } from './prompt.mjs';
import { pullSeconds, gate as shopGate } from './midlife.mjs';
import { drawShop, gibScreen } from './gib-showroom.mjs';
import { drawMidlife, gibDisplay } from './midlife-view.mjs';
import { popOnFace } from './pop.mjs';
import { lensFor, sunglassesOnFace, paneRect, SUNGLASSES_COST } from './sunglasses.mjs';
import { renderImpact, seaImpact, filmLight } from './gib-print.mjs';
import { captureImpact, gibBursts, gibLead, gibReplay, gibSample } from './gib-replay.mjs';
import { makeGuestTitle, guestPlayHint, titleLayout, padLayout as titlePadLayout, steamCard, steamControl } from './guest-title.mjs';
import { pairCard } from './pair-card.mjs';
import { guestLiveSign } from './live-channels.mjs';
import { makeHandleHint } from './handle-hint.mjs';
import { guestLenses, guestEyeKey } from './flyover.mjs';
import { panelAxes } from './panel.mjs';
import { drawDrone, drawGuestEye, drawEyeStar, EYE_RADIUS } from "./spectator-models.mjs";
import { DEVICE, BEATS, paxPullPose, soundPaxPull, tabFitPose, soundTabFit, droneBearing, wristDistance, takeoffCards, takeoffCard, soundDeviceTravel, drawDeviceLegs, deviceTarget, deviceStep, deviceLens, deviceArm, deviceOver, deviceReach, deviceFlight, deviceHover, drawDeviceRotors, tetherStep, SCORE, fadedInk } from './device.mjs';
import {damagedFlight} from './drone-parts.mjs';
import * as initialBoard from './raxball-board.mjs';
import * as initialScroll from './scheme-scroll.mjs';
import * as initialLines from './scheme-line.mjs';
import { TRAINING, isSchemeDrone, isThreat } from './drone-training.mjs';
import { skateHeadLead } from './skateboard.mjs';
import { cutKey, cutMesh, drawCordon, drawAdd } from './cuts.mjs';
import { boardType, isRollerSkates, isRideBoard, wheelGrade } from './monowheel.mjs';
import { poseSkateboard, skateTip, DECK_UP, skateFoot, rollerFoot, surfaceBank, BOARD_STEP, footLift } from './skateboard-model.mjs';
import {rideSource,skimboardGeometry} from './ride-geometry.mjs';
import { BOARD_ASSETS, boardMeshes, boardObject, boardSource } from './board-models.mjs';
import { BankReflection, BANK_LAYER } from './bank-reflection.mjs';
import { mirrorCamera } from './marble-mirror.mjs';
import { sprayRadius } from './bowl-paint.mjs';
import { paintScale } from './bowl-surface.mjs';
import { bowlFocus } from './bowl-stream.mjs';
import { fallingInk } from './bowl-drop.mjs';
import { LensWater } from './lens-water.mjs';
import { WaterMotion, contactLevelAt } from './water-motion.mjs';
import { SprayCloud, SprayVisor, drawSprayReticle } from './spray-particles.mjs';
import { BOWL_SIDES, BOWL_COURT, BOWL_LIP, bowlHeight, footing, bowlRay, bowlRings, GLOW_INK, SPRAY_INK, sprayInk, washNozzle } from './skate-bowl.mjs';
import { glassTexture, glowStones } from './glow-stones.mjs';
import { hatchModels, headsLights, headsPanel, combatGuide, loanPose } from './heads-show.mjs';
import { HATCH_OPEN_TICKS } from './heads-round.mjs';
import { rocketWaves } from './rocket-wave.mjs';
import { roxCase, roxGlass, roxDisplay, roxGrip } from './rox-model.mjs';
import { AFTERGLOW, drawRocketFight, rocketHighlight, rocketLights } from './rocket-show.mjs';
import { bowlLights, bowlVolumes } from './bowl-light.mjs';
import { LightVolumes, lightTransform } from './light-volume.mjs';
import { neonDrawer, trimSign } from './neon.mjs';
import * as initialEffects from './raxball-effects.mjs';
import { createDomeDisplay, domeCameraKey } from './raxball-display.mjs';
import { SERVE, ballGallery } from './bowl-soccer.mjs';
import { drawTorch } from './torch.mjs';
import { FIRE_BUTTON, OBBY_BUTTON, OBBY_IDLE_SECONDS, stonesFor, nextFirePad, fireRole, wingDrop, obbyResetSeconds, stoneBox } from './obby.mjs';
import { GRIP, gripPose } from './obby-grip.mjs';
import { fireSocket, obbySocket, obbyStones } from './obby-stones.mjs';
import { raxBall, ballSwatch, rollingBall, stoneCover, stoneSocket } from './soccer-panels.mjs';
import { flagstones, holed } from './flagstones.mjs';
import { StoneSong } from './stone-song.mjs';
import { drawMarquee as initialMarquee } from './laklok-marquee.mjs';
import { createBowlPole, polePose, poleHand, poleCamera } from './raxbowlpole.mjs';
import { makeRCView, rcHint, rcHud, remoteFace } from './rc-view.mjs';
import { RC_COLORS } from './rc-cars.mjs';
import { drawWalk, glassPanels, poolFaces, WALK, BANK_INSETS, OSKIE_PANEL, POOL_SPEAKER, STONE_INLAY } from './bowl-walk.mjs';
import { paintCase, paintGlass, paintRing } from './no-paint-model.mjs';
import { cabinetAt, caseRing, railCases, railGlass } from './rail-bank.mjs';
import { BowlDye, poolInk, poolShade, SPRAY_END, poolCover, trampRing, paintDyePipe, paintJet, drawWaterFire, waveFire, paintWash, spindrift, washMist, seaMist, sprayLens, WASH_END } from './bowl-wash.mjs';
import { poolLife, lifePose, lifeMesh } from './pool-life.mjs';
import { DYE_LAYER, FULL_AT, bowlLevel, matOpening, matCountdown, paintShip, oceanGrid, voyage, seaLegs, skyFrame, fromDeck, seaEye, waterSurface, deckWaterLevel, stabilize, incomingWave } from './bowl-ship.mjs';
import { GLASS, GLASS_STANDS, bankGlass, bankGlassVisible, refreshBankGlass, cutsBankGlass, bowlMirror, glassMeshes, glassDistance, glassCamera, glassCrop, beyondGlass, FULL as GLASS_FULL, glassTeeth, shardsFrom, stepShards, shardMesh } from './glass.mjs'; // 🪞 the glass by the mat
import { drawBowlStroke } from './bowl-chalk.mjs';
import { chalkForm, chalkSprite, writingPose, CHALK_AXIS_Y, CHALK_BUTT, CHALK_GRIP, CHALK_SCALE, CHALK_THUMB } from './chalk-tool.mjs';
import { BANG_RADIUS } from './bang-nade.mjs';
import { DECK_COUNT, DECK_MIRROR_LAYER, deckIndex, platformUV, reflectionRows, nextDeckReflection, stoneTexture, flagstoneTexture, masonryTexture, stoneCoordinates, aboveDeck } from './platform-material.mjs';
import { pickupAvailable, pickupReach, wavePlatforms, wavePlatformTop, buildSchemeSwitch, SCHEME_SWITCH, SCHEME_ROWS, schemeSwitchFor, buildCleanPad, CLEAN_PAD, buildFlagMast, buildRadioTable, buildGunRack, buildNadeTable, NADE_TABLE, buildGearTable, GEAR_TABLE, tableNade } from './stage-furniture.mjs';
import { poolFloor, poolView, drawChimes } from './pool-view.mjs';
import { bellHand } from './bell-grip.mjs';
import { StageFlag } from './stage-flag.mjs';
import { drawOffice, drawOfficeSoldier } from './office-props.mjs';
import { balloonScraps, drawBalloons } from './balloon-props.mjs';
import { TRAMPOLINE, BOWL_TRAMPOLINE } from './trampoline.mjs';
import { drawTrampoline, towerTrampolineMat, bowlTrampolineMat, kickoffCircle, videotramp, trampolineShadow, BOWL_MAT_SIDES, matSpeakers } from './trampoline-props.mjs';
import { createVideotramp } from './videotramp.mjs';
import { STAIR, DEPTH, POOL, treads, cellarWalls, ceiling, berths } from './basement.mjs';
import { badgeHeight, badgeWidth, createVersionBadge, updateLabel } from './ac/lib/release-badge.mjs?v=hash-2';
import { ErrorCorrectLevel } from './qr.mjs';
import { iphoneDisplay } from './ac/lib/iphone-display.mjs';
import { defaultPixelDensity, savedPixelDensity, savePixelDensity } from './ac/lib/pixel-density.mjs';
import { projectPixelFrame } from './ac/lib/pixel-frame.mjs';
import { avatarParts, avatarPaint, avatarFace, lightMouth as needsLightMouth, createSwathe, sdOval, sdTube, smin, SOFT_LIGHT, swell } from './ac/lib/rax-avatar.mjs';
import { createFrameChart, panelWidth, fitFramePanel, chartInk } from './ac/lib/frame-chart.mjs';
import { apart, ff1Player, localSeat, paneOffset, preferredPad, secondPlayer, splitSeats, tvWindow } from './pair-desk.mjs';
import { createSplitDisplay, FrameQuality, LensScene3D, lensWide, unlens, TEXTURE_SIZE, TEXTURE_LAYERS } from './lens-host.mjs';
import { shirtCode, backPatchEdge, createTextures, keyOf } from './textures.mjs';
import { wearAll, objectSkin, skinOf, setSkin, SKIN_FLOATS, SMOOTH_SURFACE } from './skin.mjs';
import { loaders as textureLoaders } from './texture-loaders.mjs';
import { BOP, DRONE, ducked } from './bop.mjs';
import { NOODLE, NOODLE_COLORS, newNoodle, stepNoodle, whackNoodle, looseNoodle, paintNoodle, swingPose } from './noodle.mjs';
import { groundsOf, promenade, GROUNDS, SPAN } from './park.mjs';
import { CAR, CAR_HEIGHT, CAR_WALL, CAR_Z, carSolids, carScreenSolids, CAR_SCREEN_Z, STOREY, ATRIUM, SLAB, LEG, storeyOf, storeyAt, heightOf, LOBBY_FRONT, DOOR, DOOR_HEIGHT, PLANTERS, PLANTER, roofSolids, standsOn } from './elevator.mjs';
import { RENDER_SECTIONS as SECTIONS } from './stalls.mjs';
import { coarseLimbs, objectProxyScale, WORLD_SCALES, SCREEN_SPAN, screenDetail, screenSeen, carryPixels } from './screen-lod.mjs';
import { touchArt, pressedArt } from './touch-art.mjs';
import { episodeInk } from './episode-hud.mjs';
import { model, INK, PAPER, rgb, tint, audit, boxesOf } from './paint.mjs';
import { MeshShadow, shadowPoints, itemRenderer, revealHeight, shadowVolume, groundShadow, VOLUME_TRIANGLES, SLAB_TRIANGLES, reach, shadeFor } from './shadow.mjs';
import { describeCrossing } from './solids.mjs';
import { gainInk, motionLines } from './hop-preview.mjs';
import { ballLines } from './raxball-preview.mjs';
import { actorRay, bossBody, formedEnemy } from './boss-shape.mjs';
import { FLOWER_BUTTON, HEADS_BUTTON, atFlower, stoneEnabled } from './bank-stone.mjs';
import { RACK, ROCKET_BUTTON, ROCKET_CLIP, MOVES, isLauncher, rocketDoorTick } from './raxette.mjs';
import { saberLines, timingLabel } from './raxette-preview.mjs';
import { saberSocket, saberRack, drawSabers } from './saber-model.mjs';
import { flowerSocket, flowerStone, headsSocket, headsStone, rocketSocket, rocketStone, stoneMesh, stonePlane, band } from './stone-plug.mjs';
import { drawFlowerFire, flowerBurn } from './flower-fire.mjs';
import { drawFlowerGarden } from './flower-garden.mjs';
import { FLOWER_KIND, drawFlower, flowerStage, flowerStats, isFlowerGun, resetAt, RESET_SECONDS } from './freaky-flower.mjs';
import { HudStrokes } from './hud-strokes.mjs';
import { shotDirection, shotContact, shotPixel, still as stillShapes, moving as movingShapes, lines as shapeLines } from './hitboxes.mjs';
import { phase, stepOf, skyAt, STEPS, blend as blendInk } from './sky.mjs';
import { drawMeteors } from './meteors.mjs';
import { bowlSkyFlares, skyDome, ROCKET_SKY } from './sky-dome.mjs';
import { flowerLights, flowerDome } from './flower-dome.mjs';
import { hopAt, boardable } from './bike.mjs';
import { WINGS, WING_CODE, wingModel, packModel, iridBin, IRID_BINS, flutterLevel } from './wings.mjs';
import { PHONES, headWarp, phonesModel } from './phones.mjs';
// 🧱 `localStorage["rax:solids"] = "on"` audits every model as it is built:
// solids that share volume are named once in the console, and the ones that
// would flicker are drawn magenta.
try {
  if (globalThis.localStorage?.getItem('rax:solids') === 'on') {
    const said = new Set();
    audit.on = true;
    audit.report = (found) => {
      for (const crossing of found) {
        const line = describeCrossing(crossing);
        if (said.has(line) || said.size > 200) continue;
        said.add(line);
        console.warn('🧱', line);
      }
    };
  }
} catch {}
import { poseObject, objectBoxes, distantBoxes } from './objects.mjs';
import { OBJECT_FORMAT, sourceFrame, sourceTree, sourceHair, sourceGeometry } from './object-language.mjs';
import { groundContacts, ENEMIES, jawPhase } from './enemies.mjs';
import { packReticle, reticleRuns } from './reticle.mjs';
import { AXIS, mapIconSquares, symbolSquares } from './symbols.mjs';
import { flagSquares, FLAG_W } from './flags.mjs';
import { ywftLine } from './ywft-bold.mjs';
import { BALL, DISPENSER } from './ball.mjs';
import { airAt, sun, heading, MoteGrid } from './air.mjs';
import { projectRadio, radioFalloff, radioClock } from './radio-field.mjs';
import { createCloudBed, cloudTexture, cloudHazeTexture, cloudImmersion, cloudWisps } from './stage-clouds.mjs';
import { smokeCloud, cloudCap, mistCap, SMOKE, puff as smokePuff, step as smokeStep, density as smokeDensity, gone as smokeGone, level as smokeLevel, cover as smokeCover, screenAt, through as smokeThrough } from './smoke.mjs';
import { kickingLeg, LEG as LEG_BONES, jointOf, newRig, stepRig, edgeIdle, edgeArm, idleHands, fidgetArm, stepVitals, seaPulse, vitalLift, chestPulse, treadOf, standOf, headOnNeck, turnedPoint } from './gait.mjs';
import { inkReplayStamp, packBodyPose, unpackBodyPose } from './reel-format.mjs';
import { monotoneLayers } from './outline.mjs';
import { LOOK_FOV, LOOK_LENS, SKY_SCALE, Projector, screen } from './project.mjs';
import { binocularView, headNod } from './binocular.mjs';
import { PLANET, landTiles, viewCurvature, bend } from './planet.mjs';
import { DEPARTURE_MS, departureLabel, departureTrail } from './departure.mjs';
import { emoteArm, emoteWeight, mouthPose, speechMouth } from './emotes.mjs';
import { breathe as spineBreathe, bend as spineBend, newSpine, girdle } from './spine.mjs';
import { outfitFor, bodyPattern, wearOutfit, swingHem, fitHem, drapeHem } from './clothing.mjs';
import { movementHints, touchTricks, trickHints, trickResult, trickEndLines, trampolineCombo, backflipPose, firstPersonFlip, turnView, unbankSight } from './trick-hud.mjs';
import { flipsDone, TRICK_GAMES } from './trick-calls.mjs';
import { bounceCounter } from './trampoline-combo.mjs';
import { fallDepth } from './sfx.mjs';
import { drawEyeAvatar, eyeAvatarWidth, heldControlHints, serveHint, obbyHint, flowerHint, headsHint, doorHint, saberHint, joinCode, compactQr, joinPatchQr, joinPatchNight, drawQr, labelFuzz, hudLayout, createPack, fitHudScreen, placeMarker, billboardInk, activeSpeechWord, overheadChat, speechRows, scrollbackLayout } from './hud.mjs';
import * as initialStrips from './hud-strips.mjs';
let { ASK_ICON_W, placeSpans, topLeft, footRows, clockSpans, connectionStrip, fitTopRight, askRows, colourRow, legendSpanRows } = initialStrips;
import { wristOf, tableEye, SLATE_LIFT, handOutline, fistOf } from './immersive.mjs';
import { VOX_ICON_H, VOX_INKS, voxIconBoxes } from './vox.mjs';
import { unifontLine } from './unifont.mjs';
import { glide } from './dock.mjs';
import { signalOpacity, noSignalFrame, reconnectLines, GROUND as SIGNAL_GROUND } from './no-signal.mjs';
import { cursorOver, cursorCells, INKS as cursorInks } from './ac/lib/cursor-shape.mjs';

// The HUD cannot sample the world behind it. Draw the shared cursor's solid
// strokes there; interactive panels blend the full cursor into their pixels.
// 🎥 A film lens's blur (lens-host.mjs filmBlur): the thin lens's circle of confusion is f²/N × |1/z − 1/s|,
// here as a radius in frame heights per dioptre over the 24 mm short-axis gate the shot's focal length is
// measured against. 85 mm at f/1.4 gives .107: a face 1.8 m off in focus, the yard 9 m off spreads .048 of the
// frame (35 pixels at 720), the sky past it .06.
export const filmCircle = (focalLength, aperture) => (focalLength * focalLength) / (1000 * aperture) / 24 / 2;
const reticleStrokes = cursorCells().filter(([, , ink]) => ink !== cursorInks.glow);
const defaultPeerCursor = reticleStrokes.map(([x, y, ink]) => [x, -y, 1, ink === cursorInks.shadow ? INK : 0x00ffff]);
// 🔘 How far off (CSS pixels, past the sight's own 15) the mouse starts to draw the free sight out toward it, and a colour part way from one to another.
const SIGHT_REACH = 140;
const mixInk = (a, b, k) => [16, 8, 0].reduce((c, at) => c | (Math.round(((a >> at) & 255) + (((b >> at) & 255) - ((a >> at) & 255)) * k) << at), 0);

// What each kind of input does, one line per hand, as Oskiewar lists its
// controls: the same world plays from a keyboard alone, a pad or a touchscreen.
// A key is [label, code]; it lights while held. Plain strings are the verbs.
// (START under the prompt is the prompt's own page's: it turns the paper, one press, and this page does nothing with it. Standing alone it is the $ wrist, and held it is the way out. The row says which.)
const HOSTED = typeof window !== 'undefined' && window.parent !== window && new URLSearchParams(window.location?.search || '').get('embed') === 'prompt'; // (as client.mjs `hosted`)
const START_ROWS = ['[START] [D>] $ wrist', 'hold [START] ' + exitTarget]; // (the same under the prompt as standing alone, since lib/rax-sheet.mjs leaves START to rax while the paper is down)
export const LEGEND = {
  // Lines stay under thirty columns so a phone or a narrow window shows them whole.
  // Keys and pad list the same actions, row for row (2026-11-08).
  // Keep these rows in sync with the Rax IO Decree (INPUT.md).
  keys: [
    [['w', 'KeyW'], ['a', 'KeyA'], ['s', 'KeyS'], ['d', 'KeyD'], ' move / ', ['←', 'ArrowLeft'], ['→', 'ArrowRight'], ['↑', 'ArrowUp'], ['↓', 'ArrowDown'], ' look'],
    [['space', 'Space'], ' jump / hold ', ['shift', ['ShiftLeft', 'ShiftRight']], ' duck'],
    ['wheel: camera'],
    [['z', 'KeyZ'], ' or right button: zoom'],
    [['f', 'KeyF'], ['e', 'KeyE'], ' use / ', ['x', 'KeyX'], ' drop'],
    [['caps', 'CapsLock'], ' watch'],
    [['O', 'KeyO'], ' or ', ['/', 'Slash'], ' serve at R stone'],
    [['f','KeyF'], ' draw saber / strike'],
    [['f','KeyF'], ' take Rox / fire'],
    [['g', 'KeyG'], ' build'],
    ['hold ', ['r', 'KeyR'], ' wrist'],
    [['del', ['Delete', 'Backspace']], ' remove'],
    [['$', 'Digit4'], ' wrist history'],
    [['t', 'KeyT'], ' chat / ', ['k', 'KeyK'], ' facecam'],
    [['enter', 'Enter'], ' chat'],
    [['esc', 'Escape'], ' ' + exitTarget],
    [['?', 'Slash'], ' all keys'],
  ],
  pad: [
    '[LS] move / [RS] look',
    '[LT] zoom',
    'empty: [RT] punch',
    '[RT] serve at R stone',
    '[RT] draw saber / strike',
    '[RT] take Rox / fire',
    '[A] or [R3] jump',
    '[LS] + [L3] dash',
    '[Y] ride or camera',
    'behind: [BACK] distance',
    'zoom in: eye, then gun sights',
    '[RT] use / [X] drop',
    '[RB] watch / go in',
    '[B] toggle duck / hold to sit',
    'locked: [D<][D>] switch',
    'locked: tap [B] release',
    'your build: [RB] + hold [B] remove',
    'hold [LB] wrist',
    ...START_ROWS,
  ],
  touch: [],
};
const WHEEL_LEGEND = {
  keys: [[['w', 'KeyW'], ['a', 'KeyA'], ['s', 'KeyS'], ['d', 'KeyD'], ' steer'], [['shift', ['ShiftLeft','ShiftRight']], ' pump'],
    [['space', 'Space'], ' jump'], [['b', 'KeyB'], ' step off']],
  pad: ['[LS] steer', '[RS] orbit', '[B] pump', '[A] jump', '[Y] step off'],
  touch: [],
};
// Each decade advances only as the lower wheels carry. Rolling in reverse
// follows the same path when the reading falls. The type is AC MatrixChunky8.
function flightDigits(small, value, places, step, cx, top, unit, ink, grouped = false) {
  const reading = Math.max(0, value) / step;
  const low = Math.floor(reading), fraction = reading - low;
  const from = String(low * step).padStart(places), to = String((low + 1) * step).padStart(places);
  const comma = grouped && to.trim().length > 3;
  const h = 8 * unit;
  if (comma) small(',', cx + (places / 2 - 3) * 5 * unit, top - unit, 0, unit, ink);
  for (let i = 0; i < places; i++) {
    const inset = comma ? (i < places - 3 ? -2 : 2) : 0;
    const x = cx + ((i - (places - 1) / 2) * 5 + inset) * unit;
    const offset = from[i] === to[i] ? 0 : Math.round(h * fraction);
    const glyph = (ch, y) => {
      if (ch && ch !== ' ') small(ch, x, y - unit, 0, unit, ink, -Infinity, Infinity, top - h, top);
    };
    glyph(from[i], top + offset);
    if (offset) glyph(to[i], top + offset - h);
  }
}
// Seven segments in a four-by-seven pixel cell, clipped to the same rolling
// window as the printed speedometer digits.
const segments = [[1,0,2,1],[3,1,1,2],[3,4,1,2],[1,6,2,1],[0,4,1,2],[0,1,1,2],[1,3,2,1]];
const digitMasks = [63,6,91,79,102,109,125,7,127,111];
function segmentedDigit(rect, ch, cx, y, unit, ink, bottom, top) {
  const mask = ch === '-' ? 64 : digitMasks[ch];
  if (mask == null) return;
  for (const [i,[x,row,w,h]] of segments.entries()) {
    const high = Math.min(top,y+(1-row)*unit), low = Math.max(bottom,y+(1-row-h)*unit);
    if (high>low) rect(cx+(x-2)*unit,low,0,w*unit,high-low,mask & (1<<i) ? ink : 0x263e40);
  }
}
const SKATE_LEGEND = {
  keys: [[['a', 'KeyA'], ['d', 'KeyD'], ' lean / ', ['s', 'KeyS'], ' brake / reverse'], [['w', 'KeyW'], ' push'],
    [['s', 'KeyS'], ['s', 'KeyS'], ' ollie / ', ['space', 'Space'], ' jump off'], ['hold ', ['shift', ['ShiftLeft', 'ShiftRight']], ' duck'], [['c', 'KeyC'], ' kickflip in air'], ['wheel: camera'], [['b', 'KeyB'], ' step off']],
  pad: ['[LS] push / brake / reverse · sides: carve', '[X] drop', '[RS] orbit', '[A] or [R3] ollie / [L3] jump off', '[B] hold: duck', '[Y] step off'],
  touch: [],
};
const ROLLER_LEGEND = {...SKATE_LEGEND, keys:SKATE_LEGEND.keys.filter(row => row[0]?.[1] !== 'KeyC')};
const rideLegend = p => p.monowheel?.skates ? ROLLER_LEGEND : p.monowheel?.type === 'skateboard' ? SKATE_LEGEND : WHEEL_LEGEND;
// ⌚ The wrist's controls, while the eye is in at it (2026-11-29, @jeffrey: "it should be clear when in the screen view what the controls are … how to click or go back and how to still walk"): its pointer, a press, the way out, and walking on with it up. On a pad the sticks have changed places (client.mjs).
const WRIST_LEGEND = {
  keys: [
    [' mouse: point / click: pat'],
    [['w', 'KeyW'], ['a', 'KeyA'], ['s', 'KeyS'], ['d', 'KeyD'], ' walk with it up'],
    [['r', 'KeyR'], ' close / ', ['esc', 'Escape'], ' ' + exitTarget],
  ],
  pad: [
    '[LS] point / [A] or [RT] pat',
    '[RS] walk with it up',
    '[LT] zoom at pointer',
    'tap [LB] or [B] to leave',
  ],
  touch: [],
};
// 🧭 Coming in, the one line to start with and where the rest are, at the foot of the screen for INTRO_MS (2026-12-03): every other key is said where it acts (an aimed thing's offer under the crosshair, the gun's over its card) and all of them are listed in at the wrist.
const INTRO_MS = 14000, BIKE_KEYS_MS = 6000, RUN_TIP_MS = 5000;
// (2026-12-03, @jeffrey: "id prefer move and stuff stay on screen when user is idle … and then jump and duck and stuff be when they are moving … more wise contextual hints there"): standing still, how to move and where every key is, for as long as they stand; moving, the next thing to try (jump, then duck), each until it has been done once.
const STILL_MS = 2500; // (how long without moving is standing still)
// 🚁 A drone's controls (looking on), in the same shape.
const DRONE_LEGEND = {
  keys: [
    [['w', 'KeyW'], ['a', 'KeyA'], ['s', 'KeyS'], ['d', 'KeyD'], ' move'],
    [['e', 'KeyE'], ' fast / wheel: zoom'],
    [['f', 'KeyF'], ' focus / full screen / ', ['b', 'KeyB'], ' warp'],
  ],
  pad: [
    '[LS] move / [RS] look',
    '[LT] zoom / [RT] boost',
    '[X] focus / [B] warp',
  ],
  touch: [],
};
const CONSOLE_DRONE_LEGEND = {
  ...DRONE_LEGEND,
  keys: [...DRONE_LEGEND.keys.slice(0, 2), [['f', 'KeyF'], ' focus / ', ['b', 'KeyB'], ' warp']],
  pad: [...DRONE_LEGEND.pad.slice(0, 2), '[X] focus / [B] warp'],
};
// 🎮 A pad with no sticks (controller.mjs PROFILES) has rows of its own, in the buttons it has and no others: the d-pad walks and turns, L and R step aside, and X held is the other half.
const sticklessLegend = (p) => [
  '[D+] move / [L] [R] strafe',
  'hold [L][R]: [D+] look',
  `[A] jump / [${p.use}] use`,
  `[${p.use}] serve at R stone`,
  `[${p.use}] draw saber / strike`,
  `[${p.use}] take Rox / fire`,
  '[Y] ride or camera',
  `[${p.lock}] lock or go in`,
  '[B] release',
  '[X] drop',
  ...START_ROWS.map((row) => row.replace(' / [D>] $ wrist', '').replace('[D>] ', '')),
  'hold [X]: [L] wrist / [R] zoom',
  'hold [X]: [D>] $ wrist',
];
const sticklessDrone = (p) => [
  '[D+] move / [L] [R] strafe',
  'hold [L][R]: [D+] look',
  '[B] warp',
];
// Each action has its own colour, shared by its words and its key caps (2026-11-08): the colours, and the rows they
// colour, are hud-strips.mjs's now, where uni's cockpit says its controls in them too.
// held: { keys: [codes], pad: [badges], touch: ['left' | 'right'] } from the client.
function legendRows(input, held = {}, table = LEGEND) {
  // (A pad with no sticks has rows of its own; a table that is neither of these, as a game's, is said in its buttons by hintSpans.)
  const profile = input === 'pad' && PROFILES[padLayoutShown()];
  const own = profile && (table === LEGEND ? sticklessLegend(profile) : (table === DRONE_LEGEND || table === CONSOLE_DRONE_LEGEND) ? sticklessDrone(profile) : null);
  const lines = own || table[input] || table.keys;
  const available = held.context?.wrist === false && [LEGEND, SKATE_LEGEND, ROLLER_LEGEND, WHEEL_LEGEND].includes(table)
    ? lines.flatMap(row => {
        if (row === 'hold [X]: [L] wrist / [R] zoom') return ['hold [X]: [R] zoom'];
        if (row === '[Y] ride or camera' && held.context.vehicle) return ['[Y] ' + held.context.vehicle];
        return /wrist|camera|behind:/.test(typeof row === 'string' ? row : row.join(' ')) ? [] : [row];
      }) : lines;
  return legendSpanRows(input, held, available, hintSpans, THEME.dim, !!own); // (hud-strips.mjs)
}
// 🔘 A row of the controls said short, for a small screen (2026-11-28, @jeffrey: "just list available buttons … only show action name when button is pressed"): its keys stand alone, and a key's action is named only while that key is down.
function briefRow(row) {
  const out = []; let lit = false;
  for (const s of row) {
    if (s.cap || s.badge) { lit = lit || !!s.lit; out.push(s); }
    else if (s.text && !/[a-z0-9]/i.test(s.text)) { lit = false; if (out.length && out[out.length - 1].text !== ' ') out.push({ text: ' ', color: s.color }); }
    else if (lit) out.push(s);
  }
  while (out.length && out[out.length - 1].text === ' ') out.pop();
  return out;
}
function flightDashBacking(left,top,w,h,unit,ink=0x18212b) {
  return model(({rect})=>{
    rect(-left-w+2*unit, top-h, .000004, w-4*unit, h, ink);
    for (const x of [-left-w, -left-unit]) rect(x, top-h+2*unit, .000004, unit, h-4*unit, ink);
    for (const x of [-left-w+unit, -left-2*unit]) rect(x, top-h+unit, .000004, unit, h-2*unit, ink);
  });
}

import { radialSlots, ringGeometry } from './radial.mjs';
import { AIM_HEAD, aimWeight, reachGrip, aimedGrip, carryPose, heldPose, gripPoint, gripContact, sprayGrip, THROW_SWING, throwSwing } from './sights.mjs';
import { profile } from './profile.mjs';
import { createPuppet, puppetSlot } from './facecam-puppet.mjs';
import { createPortraits, createReflection, portraitGlasses, portraitMesh, portraitTint, portraitFace } from './portrait.mjs';
import { sunglassView } from './sunglass-lens.mjs';
import {
  THEME,
  codeSpans,
  animateSpans,
  hintSpans,
  setPadLayout,
  badgeTravel,
  padLayoutShown,
  devSpans,
  phraseSpans,
  clipSpans,
  drawSpans,
  smallSpanWidth,
} from './highlight.mjs';
import { PROFILES, padName, readGamepads, padLabel, PAD_LOW } from './controller.mjs';
import { padArt } from './pad-art.mjs';
import { sightOpen, sightMarks, sightSources, sightHover, sightName, KINDS as SIGHT_KINDS } from './sound-sight.mjs';
import { padColour, tintArt, markInk } from './pad-colour.mjs';

import { PalHair, hairStyle as defaultHairStyle } from './hair.mjs';

// 🪞 Keep the status still as Hold changes to Release. On narrow screens
// the control sits below it. Touch has a separate Play here button.
const mirrorPixels = unifontLine('🪞').letters[0];
function drawMirrorHint(pen, hint, width, bottom, { unit: u, safeX }, progress) {
  const { rect, small } = pen;
  const mint = 0x90ef9c, spans = hintSpans(hint.action, mint);
  const titleW = smallWidth(hint.status), statusW = 20 + titleW + 5;
  const actionW = hint.action ? smallSpanWidth(hintSpans(hint.reserve), 1) + 10 : 0;
  const stack = actionW && (statusW + actionW) * u > width - 2 * safeX;
  const w = stack ? Math.max(statusW, actionW) : statusW + actionW, h = stack ? 34 : 18;
  const left = Math.round((width - w * u) / 2) - width / 2;
  const x = c => left + c * u, y = r => bottom + r * u;
  const bg = 0x132131;
  rect(x(1), bottom, .000004, (w - 2) * u, h * u, bg);
  rect(left, y(1), .000004, w * u, (h - 2) * u, bg);
  const start = stack ? Math.floor((w - statusW) / 2) : 0;
  for (const [c, r] of mirrorPixels)
    rect(x(start + 2 + c), y(h - 2 - r), 0, u, u, r < 6 ? 0xbefaff : 0x78ccff);
  small(hint.status, x(start + 20 + titleW / 2), y(h - 6), 0, u, PAPER);
  if (!actionW) return;
  const split = stack ? 0 : statusW;
  if (stack) rect(x(4), y(16), .000003, (w - 8) * u, u, 0x395064);
  else rect(x(split), y(4), .000003, u, 10 * u, 0x395064);
  const inkW = smallSpanWidth(spans, 1);
  const mid = split + Math.round((w - split - inkW) / 2) + inkW / 2;
  drawSpans(pen, spans, x(mid), y(stack ? 11 : 12), u, { tiny: true, shadow: null });
  if (progress) rect(x(split + 2), bottom, 0, Math.round((w - split - 4) * progress) * u, 2 * u, mint);
}

// Ten swept-back spikes. The rigid tips use the head pose, without spring guides.
function spikyHair([root, band, back, front, light, shine, tipFront = front, tipSide = root], flare = 0) {
  const vertices = [];
  const tri = (a, b, c, shade, tip = shade) => {
    vertices.push(...a, ...shade, ...b, ...shade, ...c, ...tip);
  };
  const ring = (i, x, y, z) => [x * Math.sin(i * Math.PI / 5), y, z * Math.cos(i * Math.PI / 5)];
  const crown = [0, 2.1 + flare, -.065];
  for (let i = 0; i < 10; i++) {
    const j = (i + 1) % 10;
    const a = ring(i, .235, 1.74, .205), b = ring(j, .235, 1.74, .205);
    const c = ring(i, .225, 1.83, .195), d = ring(j, .225, 1.83, .195);
    const e = ring(i, .105, 1.9, .09), f = ring(j, .105, 1.9, .09);
    const tip = ring(i + .5, .29 + flare, 1.99 + .06 * (i % 2) + flare, .24 + flare);
    tip[2] -= .055;
    tri(a, b, d, root);
    tri(a, d, c, band);
    tri(c, d, tip, front, tipFront);
    tri(d, f, tip, shine);
    tri(f, e, tip, back);
    tri(e, c, tip, root, tipSide);
    tri(e, f, crown, i % 2 ? light : band);
  }
  return { mesh: new Float32Array(vertices), lift: .12 + flare, rigid: true };
}
// A blunt fringe across the brow, curving down behind the ears. Each
// section catches a streak of lemon light from crown to cut edge.
function bowlCut() {
  const mesh = model(({ tri, quad }) => {
    const locks = 28, crown = [0, 1.972, -.024];
    const section = i => {
      const angle = i * 2 * Math.PI / locks, x = Math.sin(angle), z = Math.cos(angle);
      const edge = 1.703 - .074 * Math.max(0, .6 - z) / 1.6 + .005 * Math.sin(5 * angle);
      const point = (width, height, depth, shift = 0) => [width * x, height, depth * z + shift];
      return [point(.105, 1.956, .098, -.018), point(.198, 1.908, .179, -.009),
        point(.248, 1.824, .221), point(.257, edge + .013, .231),
        point(.248, edge, .224), point(.158, edge + .003, .135)];
    };
    for (let i = 0; i < locks; i++) {
      const a = section(i), b = section(i + 1);
      const light = .93 + .07 * Math.sin(i * 2.4);
      const ink = [0xffed31, 0xfffa72, 0xffe708, 0xffd009, 0xfab000, 0xb56705].map(c => tint(c, light));
      tri(crown, a[0], b[0], [0xffdd17, ink[0], ink[0]]);
      for (let j = 1; j < a.length; j++) {
        if (j === 3) {
          // A tapered amber groove between locks, flush with the fringe.
          const width = .16 + .09 * Math.sin(i * 3.73);
          const tip = a[j].map((v, k) => v + (b[j][k] - v) * width);
          tri(a[j-1], a[j], tip, [ink[j-1], 0xb96b00, 0xffbb00]);
          quad(a[j-1], b[j-1], b[j], tip, [ink[j-1], ink[j-1], ink[j], ink[j]]);
        } else quad(a[j-1], b[j-1], b[j], a[j], [ink[j-1], ink[j-1], ink[j], ink[j]]);
      }
    }
  });
  return { mesh, lift: .05, rigid: true };
}
// A swept violet crown gathered into a high ponytail with a turquoise tie.
function ponytail() {
  const mesh = model(({ tri, quad }) => {
    const sides = 16;
    const ring = (y, z, width, rise, depth) => Array.from({ length: sides }, (_, i) => {
      const angle = 2 * Math.PI * i / sides, s = Math.sin(angle);
      return [width * Math.cos(angle), y + rise * s, z + depth * s];
    });
    const sweep = (rings, tip, tie = -1) => {
      for (let i = 0; i < sides; i++) {
        const j = (i + 1) % sides;
        const light = .8 + .2 * Math.cos(i * 2.4);
        const ink = tint(i % 4 === 1 ? 0x8054bd : 0x392653, light);
        for (let k = 0; k < rings.length - 1; k++) {
          const a = rings[k], b = rings[k + 1];
          quad(a[i], b[i], b[j], a[j], k === tie ? tint(0x36f5d2, light) : ink);
        }
        const end = rings[rings.length - 1];
        tri(end[i], tip, end[j], ink);
      }
    };
    sweep([
      ring(1.675, 0, .242, .058, .218),
      ring(1.814, -.006, .25, .018, .223),
      ring(1.905, -.025, .205, 0, .18),
      ring(1.952, -.065, .112, 0, .098),
    ], [0, 1.968, -.1]);
    // Rotate the cross sections from vertical at the tie to horizontal at the tip.
    sweep([
      ring(1.862, -.137, .112, .09, 0),
      ring(1.901, -.227, .073, .071, 0),
      ring(1.923, -.284, .073, .071, 0),
      ring(1.942, -.367, .114, .102, -.018),
      ring(1.873, -.469, .107, .061, -.082),
      ring(1.725, -.509, .085, .012, -.08),
      ring(1.557, -.482, .054, -.014, -.051),
    ], [.035, 1.423, -.535], 1);
  });
  return { mesh, lift: .06, rigid: true };
}
const rigidCuts = new Map([
  ['ouchjake', ponytail()],
  ['holybeavis', bowlCut()],
  ['cheese', spikyHair([.035, .045, .055, .075, .095, .11].map(s => [s, s, s * 1.15]))],
  ['whisper', spikyHair([0xce176c, 0xe92783, 0xf93996, 0xff55ad, 0xff79bf, 0xff94d1, 0xffb6da, 0xff54ac].map(rgb), .055)],
]);

export function hairStyle(handle) {
  return rigidCuts.get(typeof handle === 'string' && handle.toLowerCase()) ?? defaultHairStyle(handle);
}
import { CALLER_SIZE, CALLER_INK, CALLER_GROUND, callerRows, callerLoud, callerLines } from './caller.mjs';
import { FACE_COLS, FACE_ROWS, scaleFace, encodeFace, readFace } from './wrist-share.mjs';
import { WRIST_CODE, WRIST_SOURCE } from './wrist-pickup.mjs';
import { WRIST, scoreList, wristCrosshair, TAPE_COLS, WRIST_MENU_COLS, RAISED_MENU_COLS, wristPiecePixels, wristSkizz, wristPose, turnedWrist, raisedWrist, wristDetail, wristThreats, wristPixels, wristCorners, tapeCamera, wristOrbitCamera, insetTriangles, wristHand, readingArm } from './wrist.mjs';
import { NEAR as EYE_NEAR, depthAt } from './planet.mjs';
import * as initialLabels from './chat-label.mjs';
import { handleInk, smallWidth, textInkWidth, textIconTop, textSet } from './paint.mjs';
import { broadcastMark, raxMarkTiny } from './rax-mark.mjs';
import { DIVE_ROOM, CLIFF, immersion, waterLevelIn, paintDive, cliffTexture } from './dive.mjs'; // 🤿 the cliff over deep water
import { JUNGLE, JUNGLE_ROOM, JUNGLE_COINS, JUNGLE_CHEST, paintJungle, paintHole, isCat } from './jungle.mjs';
import { jungleArt, wornMedallion } from './jungle-art.mjs';
import { FUNGUS_ROOM, paintFungusRoom } from './fungus-room.mjs'; // ✏️ Fungushead's room, out of the drawing
import { DRAWING_STONE } from './fungus-stone.mjs';
import { fieldDoors, makeFieldStones } from './battlefield-stones.mjs';
import { drawingSocket, drawingStone } from './fungus-stone-paint.mjs';
import { JUNGLE_STONE, doorGap, doorOpen } from './jungle-door.mjs';
import { jungleSocket, jungleStone, doorway, doorLeaf, leafSlide } from './jungle-door-paint.mjs';
import { ballOf } from './planet.mjs';
import { GIB_ROOM, FOUNDRY, PARTITIONS, partition, latticeCentre, sightOffset } from './partitions.mjs';
import { BLACKOUT, battlefield, fieldCommand, revolverId } from './battlefields.mjs';
import { pumpHouse, pumpLights } from './blackout-art.mjs';
import { pumpBeam } from './blackout-light.mjs';
import { drawKit, flashlight } from './blackout-kit.mjs';
import { drawBlackoutZombie } from './blackout-enemies.mjs';
import { BlackoutBlood, wetFloor } from './blackout-blood.mjs';
import { drawZombie, survivalObjective } from './zombie-art.mjs';
import { fieldModel, foundryBed, foundryLight, steelTexture, sandstoneTexture } from './battlefield-art.mjs';
import { middle as cubeMiddle } from './lattice.mjs';
import { Gore, pose as ragPose } from './gore.mjs';
import { spanWidth as spanWidthOf } from './highlight.mjs';

const inviteCode = joinCode('https://rax.ac/', ErrorCorrectLevel.L);
const BAYER4 = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5]; // 🔤 (the order a label's pixels go in, near the eye)
// Build status shares the input prompt's font and wraps on its six-pixel grid.
function buildTextLines(builds, columns, now) {
  const WORDS = { asked: ['asking', THEME.verb], accepted: ['aesel has it', THEME.head], building: ['building', THEME.string], done: ['ready', 0x3fb950], failed: ['failed', 0xff6b6b], refused: ['not sent', 0xff6b6b], cancelled: ['cancelled', THEME.dim] };
  const dots = '.'.repeat(1 + (Math.floor(now / 330) % 3)).padEnd(3, ' ');
  const lines = [];
  for (const b of builds) {
    const [word, color] = WORDS[b.state] || [b.state, THEME.text], live = ['asked', 'accepted', 'building'].includes(b.state);
    const what = b.state === 'done' ? b.name || b.text : b.text;
    const more = b.state === 'asked' ? `${b.tries > 1 ? 'asked again ' : ''}${b.seconds}s`
      : b.state === 'accepted' ? `${b.seconds}s`
      : b.state === 'building' ? `${b.phase}${b.parts ? ` ${b.parts} part${b.parts === 1 ? '' : 's'}` : ''} ${b.seconds}s`
      : b.state === 'done' ? [b.kidlisp ? `$${b.kidlisp} is on the wall` : b.version !== undefined ? `v${b.version}` : '', b.where].filter(Boolean).join(' ')
      : b.note || '';
    const limit = Math.min(28, columns);
    const subject = what?.length > limit ? what.slice(0, Math.max(0, limit - 2)).trimEnd() + '..'.slice(0, limit) : what;
    const fields = [
      [live ? word + dots : word, color],
      [subject, THEME.text],
      [more, live || b.state === 'done' ? THEME.dim : THEME.number],
    ];
    let row = [], used = 0;
    for (const [value, ink] of fields) {
      if (!value) continue;
      const field = value.toLowerCase();
      if (used && used + 2 + field.length > columns) {
        lines.push(row);
        row = [];
        used = 0;
      }
      let rest = field;
      while (rest.length > columns) {
        const space = rest.lastIndexOf(' ', columns);
        const split = space > 0 ? space : columns;
        lines.push([{ text: rest.slice(0, split), color: b.fade < 0.5 ? THEME.dim : ink }]);
        rest = rest.slice(split).trimStart();
      }
      const text = (used ? '  ' : '') + rest;
      row.push({ text, color: b.fade < 0.5 ? THEME.dim : ink });
      used += text.length;
    }
    lines.push(row);
  }
  return lines;
}

// A dark room: night floor, slate walls; the two seat colours stay bright.
// Colours for floor tiles saved in existing rooms.
// Braincells are magical purple.
const compactCount = new Intl.NumberFormat("en-US", { notation: "compact", maximumFractionDigits: 1 });
const BRAIN = 0xb46bff;
// West, east, south, north.
const WALL_HUES = [0x2b3a5c, 0x4a2f5c, 0x1f4a4a, 0x3a3f4d];
const WALL = 0x3a3f4d,
  WALL_SIDE = 0x2c303b,
  LINE = 0x5a5f70;
// Two rooms by the viewer's clock: a light morning and afternoon, a dark
// evening and night. The sky bands run from the horizon glow up to overhead.
export const PALETTES = {
  day: {
    sky: 0xcfe3f5, // Solid, like the night's: the clear colour is the whole sky.
    far: 0xcfe3f5,
    // A pastel room: every surface its own tint, so the corners read.
    floor: 0xe2d2bb,
    dot: 0xb8a48c,
    walls: { north: 0xb7d2ec, south: 0xefc6d0, east: 0xc3e0b8, west: 0xefdca8 },
    wallSide: 0xa9acb8,
    ceiling: 0xf2eae2,
    bands: [[-0.02, 0.04, 0xfff3dc], [0.04, 0.12, 0xeaf2fb], [0.12, 0.3, 0xcfe3f5], [0.3, 0.6, 0xb4d3f0], [0.6, 1.2, 0x9ec4e9]],
  },
  night: {
    sky: 0x0f1118, // Solid: no bands (2026-11-03).
    far: 0x0f1118, // The ground beyond the walls is the sky's colour: no horizon line.
    floor: 0x2a2632,
    dot: 0x4e4360,
    walls: { north: 0x26304a, south: 0x3c2742, east: 0x233b35, west: 0x3d3527 }, // Darker pastels.
    wallSide: 0x16181f,
    ceiling: 0x222433,
    bands: [[-0.02, 0.04, 0x3a3150], [0.04, 0.12, 0x2c2a48], [0.12, 0.3, 0x1f2240], [0.3, 0.6, 0x171a30], [0.6, 1.2, 0x11131f]],
  },
};
// The room follows the viewer's colour scheme (dark mode is the night room);
// with no such signal it follows the clock.
const darkScheme = typeof matchMedia === 'function' ? matchMedia('(prefers-color-scheme: dark)') : null;
// Under the prompt's paper the host says which theme the prompt is in (it can
// be set by hand there, apart from the system's), and that wins.
let hostDark = null;
export const paletteFor = () => ((hostDark ?? darkScheme?.matches ?? true) ? 'night' : 'day');
import {
  WALLS,
  COLORS,
  seatColor,
  WORLD,
  TOWER_HALF,
  SCREEN,
  TILE_COLORS,
  CFG, SKY_ENTRY_HEIGHT, spawnPoint,
  direction,
  muzzleOf, muzzleAt, actionRay, handPose, playerTurn, eyeTurn,
  wallsOf, rayBox, roofBoxes, bodyBox, moteBlocked,
  along,
  clamp,
  PLATFORM_DEPTH,
  TOWER_DROP,
  HORIZON, HZ, PAX_PULL_TICKS, SINK_TICKS, sinkPhase, spawn, skyEntry, KICK, slabOf, eyeHeightOf, wadeWeight, besideWall, STAGE_HALF, STAGE, TOWER_OFFICE, stagePractice, STAGE_RADIO, STAGE_SPEAKER, STAGE_RACK, STAGE_FLAG, surfaceHit, annexOf, liftAt, PLAIN_ROOF, BARE_STAGE, LAB_OPEN, TOWER_TOP, ESCAPE_DROP, ESCAPE_WIDE, ESCAPE_STEPS, ESCAPE_RAIL, ESCAPE_RUN, CLOCK, OFFICE_DOOR, OFFICE_WALL, inOffice, LAB, LAB_BAYS, labStair, inLab, labBuilder, LAB_BUILDERS,
} from './world.mjs';

import { advanceCrossing, bodyForm, chest, dropLines, growth, materialize, returnMotion, waveRadius, stoneSeeds, stoneShards } from './sea-return.mjs';
import { ALPHABET, PALETTE, FRAMES } from './aesel-guide-sprite.mjs';

// Keep the hooves on one baseline and reserve the widest stride even at rest.
const donkeyWidth = 24, donkeyHeight = 26;
function guideFrame(name, working) {
  const runs = [];
  FRAMES[name].forEach((row, y) => {
    for (let x = 0; x < row.length;) {
      const start = x, cell = row[x++];
      while (row[x] === cell) x++;
      if (cell !== '.') runs.push([start - 3, y - 4, x - start, 1, parseInt(PALETTE[ALPHABET.indexOf(cell) - 1], 16)]);
    }
  });
  if (working) runs.push([3,0,1,5,0xffc73c],[1,2,5,1,0xffec78],[2,1,3,3,0xffec78],[3,2,1,1,0xfffef0]);
  return runs;
}
function guidePose(working, still, now) {
  if (still) return working ? 'point' : 'idle';
  if (working) return 'run' + (Math.floor(now / 120) % 4);
  const t = now % 6400;
  return t < 140 || (t >= 2750 && t < 2890) ? 'blink' : t >= 2900 && t < 3380 ? 'happy' : 'idle';
}

const identitySprite = name => {
  const pixels = [];
  symbolSquares(name, 0x7fd4ff, (x, y, ink) => pixels.push([x, y, 1, 1, ink]));
  return pixels;
};
// The queue fits a nine-pixel portrait of Aesel between its counts.
function askDonkey(flick) {
  const inks = { v: 0xb794e5, p: 0xfb89aa, d: 0x402a58, m: 0xfbe0c4, e: 0x070716 };
  const rows = [
    flick ? '.......vv' : '.vv...vv.',
    flick ? 'vv....vpv' : '.vpv.vpv.',
    flick ? 'vpvv.vpv.' : '.vpv.vpv.',
    '..vvvvd..',
    '.vvvvvvv.',
    '.vevvvev.',
    '.vvmmmvv.',
    '..memem..',
    '..mmmmm..',
  ];
  const pixels = [];
  rows.forEach((row, y) => [...row].forEach((key, x) => {
    if (inks[key]) pixels.push([x, y, 1, 1, inks[key]]);
  }));
  return pixels;
}
const identityIcons = {
  askIdle: askDonkey(false), askFlick: askDonkey(true),
  ...Object.fromEntries(['idle','blink','happy','point','run0','run1','run2','run3'].map(name =>
    [name, guideFrame(name, name === 'point' || name.startsWith('run'))])),
  cinematic: identitySprite('camera'),
  spectator: identitySprite('drone'),
  agent: [[2,0,3,1,0x46c85a],[3,1,1,1,0x46c85a],[1,2,5,1,0xb44887],[0,3,7,3,0xb44887],
    [1,6,5,1,0x782c5c],[1,4,1,1,PAPER],[5,4,1,1,PAPER]],
};
function drawIdentityIcon(rect,kind,x,top,unit) {
  for (const shadow of [true,false]) for (const [dx,dy,w,h,color] of identityIcons[kind]) {
    const shift = shadow ? unit : 0;
    rect(x+dx*unit+shift,top-(dy+h)*unit-shift,shadow ? .000002 : 0,w*unit,h*unit,shadow ? INK : color);
  }
}

// Handle glyphs take one colour per character, '@' included.
const shadowInk = (label) =>
  Array.from({ length: label.length + 1 }, () => ({ r: 24, g: 24, b: 24 }));

// The old cursor's three expressions, shared with the live portrait.
const startled = ['...........', '...........', '..#.....#..', '...........', '...........', '...........', '...........', '...#####...', '...........', '...........', '...........'];
const gasp = ['...........', '..##...##..', '..##...##..', '...........', '...........', '....###....', '...#...#...', '...#...#...', '....###....', '...........', '...........'];
const humming = ['...........', '...........', '.#..#.#..#.', '..##...##..', '...........', '...........', '...........', '...#####...', '...........', '...........', '...........'];
const screamEyes = ['...........', '.###...###.', '.#.#...#.#.', '.###...###.', '...........'];
const screamOpen = [...screamEyes, '..#######..', '..#.....#..', '..#.....#..', '..#.....#..', '..#######..', '...........'];
const screamRound = [...screamEyes, '...#####...', '..#.....#..', '..#.....#..', '..#.....#..', '...#####...', '...........'];
function screamFace(depth, now) {
  return depth < .07 ? startled : depth < .18 ? gasp : Math.floor(now / 120) % 2 ? screamRound : screamOpen;
}

function drawCryPortrait(px, depth, wet, now, still, hideEyes) {
  const beat = still ? 0 : now;
  const shake = still || wet || depth < .18 ? 0 : Math.floor(beat / 60) % 2 ? 1 : -1;
  const rows = wet && depth > .08 ? humming : screamFace(wet ? 1 : depth, beat);
  const ink = wet ? 0x83faff : 0xffe066;
  px(0, 0, 24, 24, wet ? 0x052344 : 0x380c28, .000003);
  // The first five rows of each expression contain only the eyes.
  for (let r = hideEyes ? 5 : 0; r < rows.length; r++) {
    for (let c = 0; c < rows[r].length; c++) {
      if (rows[r][c] === '#') px(1 + shake + c*2, 21 - r*2, 2, 2, ink);
    }
  }
  if (wet) {
    // Air escapes the mouth in little rings, alternating sides.
    for (let i = 0; i < 3; i++) {
      const rise = (Math.floor(beat / 44) + i*5) % 15;
      const x = 10 + (i % 2 ? -1 : 1) * Math.round(rise*.62);
      const y = 6 + rise;
      px(x+1, y, 2, 1, 0xffffff);
      px(x+1, y+3, 2, 1, 0xffffff);
      px(x, y+1, 1, 2, 0xffffff);
      px(x+3, y+1, 1, 2, 0xffffff);
    }
  } else if (depth >= .18) px(9+shake, 5, 6, 2, 0xff5378);
}

export async function createView(canvas, onSubmit, onRainHits) {
  let host, backend;
  let lost = false;
  // 🧊 The card's side of a frame (stalls.mjs): hand-off to finished, the
  // slowest since the client last read it, and how many are still out.
  const gpu = { max: 0, queued: 0, tick: 0 };
  const options = {
    maxTriangles: 98304, // (the lens halves long edges: a frame takes more triangles than its shapes have)
    shadows: true, // 🌑 the sun's shadows, as stencil volumes (shadow.mjs)
    onDeviceLost: () => {
      lost = true;
      canvas.dataset.engine = 'lost';
    },
  };
  // 🎛️ WebGPU where the browser has it, WebGL 2 where it has not (Xbox Edge,
  // older phones): the same lens, shadows, textures and glaze from the same
  // triangles (lens-host.mjs, lens-host-gl.mjs). ?gl asks for WebGL 2 anyway.
  const wantGL = typeof location !== 'undefined' && new URLSearchParams(location.search).has('gl');
  const why = [];
  if (!wantGL) {
    try {
      if (ff1Player && !apart) { // (🧵 a view in a process of its own draws its own canvas: pair-desk.mjs `apart`)
        const display = secondPlayer ? window.parent.raxSplitDisplay : await createSplitDisplay(canvas, options);
        if (!display) throw new Error('FF1 shared display unavailable');
        if (!secondPlayer) window.raxSplitDisplay = display;
        host = display.attach(canvas, localSeat, options.onDeviceLost);
        document.documentElement.classList.add(secondPlayer ? 'rax-camera-two' : 'rax-camera-one');
      } else host = await LensScene3D.create(canvas, options);
      backend = 'webgpu';
    } catch (error) {
      why.push(`WebGPU: ${error?.message || error}`);
    }
  }
  if (!host) {
    try {
      const { LensScene3DGL } = await import('./lens-host-gl.mjs');
      try {
        host = await LensScene3DGL.create(canvas, options);
      } catch (error) {
        // (A canvas that WebGPU took and then failed on gives no other kind: a fresh one, in its place.)
        if (wantGL || !why.length) throw error;
        const fresh = canvas.cloneNode(false);
        host = await LensScene3DGL.create(fresh, options);
        canvas.replaceWith(fresh);
        canvas = fresh;
      }
      backend = 'webgl2';
      if (why.length) console.warn(`rax: ${why[0]}; drawing with WebGL 2.`);
    } catch (error) {
      why.push(`WebGL 2: ${error?.message || error}`);
    }
  }
  if (!host) {
    try {
      const { CanvasScene } = await import('./scene-canvas.mjs');
      const fresh = canvas.cloneNode(false);
      host = new CanvasScene(fresh, options);
      canvas.replaceWith(fresh);
      canvas = fresh;
      backend = 'canvas2d';
      console.warn('rax: using software rendering.', ...why);
    } catch (error) {
      why.push(`Canvas: ${error?.message || error}`);
      console.error('rax could not start a renderer.', ...why);
      const message = document.createElement('p');
      message.setAttribute('role', 'alert');
      message.textContent = 'Rax could not start a drawing surface. Reload to try again.';
      Object.assign(message.style, { position: 'fixed', inset: '40% 1rem auto', textAlign: 'center', color: 'white' });
      canvas.replaceWith(message);
      throw new Error('rax could not start a renderer');
    }
  }
  canvas.dataset.engine = backend;
  if (host.toggleWorldGlass) {
    canvas.setAttribute('aria-keyshortcuts', 'Shift+P');
    canvas.setAttribute('aria-label', (canvas.getAttribute('aria-label') || 'Rax.') + ' Double-tap View or press Shift P to toggle world glass.');
  }
  // Composite the wrist pointer after the world, including the wrist's video
  // and motion blur. Its size is in CSS pixels so density changes keep it legible.
  const pointerLayer = document.createElement('canvas');
  pointerLayer.className = 'surface-pointer';
  pointerLayer.width = pointerLayer.height = 15;
  pointerLayer.setAttribute('aria-hidden', 'true');
  Object.assign(pointerLayer.style, { position: 'fixed', left: '0', top: '0', display: 'none',
    width: 'clamp(32px, 4vmin, 48px)', height: 'clamp(32px, 4vmin, 48px)', zIndex: '1',
    pointerEvents: 'none', imageRendering: 'pixelated' });
  canvas.after(pointerLayer);
  const pointerInk = pointerLayer.getContext('2d');
  let pointerFill = -1, pointerBox;
  const drawReleaseBadge = createVersionBadge();
  function showWristPointer(hit, corners, pressure) {
    if (!hit || !corners?.every(Boolean)) {
      if (pointerLayer.style.display !== 'none') pointerLayer.style.display = 'none';
      return;
    }
    const fill = Math.round(pressure * 3);
    if (fill !== pointerFill) {
      pointerInk.clearRect(0, 0, 15, 15);
      wristCrosshair(pressure, (x, y, w, h, color) => {
        pointerInk.fillStyle = '#' + color.toString(16).padStart(6, '0');
        pointerInk.fillRect(7 + x, 7 + y, w, h);
      });
      pointerFill = fill;
    }
    const x = pointerBox.left + (1 + hit.x) * pointerBox.width / 2;
    const y = pointerBox.top + (1 - hit.y) * pointerBox.height / 2;
    const clip = corners.map(p => {
      const dx = (p.x - hit.x) * pointerBox.width / 2, dy = (hit.y - p.y) * pointerBox.height / 2;
      return `calc(50% + ${dx}px) calc(50% + ${dy}px)`;
    });
    pointerLayer.style.clipPath = `polygon(${clip.join(',')})`;
    pointerLayer.style.transform = `translate(${x}px,${y}px) translate(-50%,-50%)`;
    pointerLayer.style.display = 'block';
  }
  const projector = new Projector(host.scene);
  globalThis.raxProjector = projector; // 💬 (a film's camera page asks it where a speaker's face is in the picture: film/stage.mjs)
  const hudRuns = [];
  const screenBounds = projector.screenBounds = new Float32Array(4);
  // 🖼️ Textures (textures.mjs): paintings, pictures and KidLisp, on the card's layers.
  const replayLayer = TEXTURE_LAYERS - 1, stampLayer = replayLayer - 1;
  const textures = createTextures({ host, layers: DYE_LAYER, maxSize: TEXTURE_SIZE, loaders: textureLoaders });
  const domeDisplay = createDomeDisplay(textures);
  let domeSurface, domeCamera;
  const gib = gibDisplay(textures);
  let impactRecord = null, gibWorld = null;
  const shirtKey = keyOf('fn:shirtqr:225');
  // Factory by Whistlegraph (whistlegraph.org/fact), traced from https://whistlegraph.org/post/7645446044792261919.
  const chestKey = keyOf('url:' + new URL('./whistlegraph-factory.png', import.meta.url));
  // The LIVE shop camera hooks this line for its fallback print (live-shop.mjs).
  const butterflyKey = keyOf('url:' + new URL('./whistlegraph-butterfly.png', import.meta.url));
  const prints = inviteCode && backend !== 'canvas2d' ? { front: chestKey, back: shirtKey } : null;
  if (inviteCode) {
    textures.register('shirtqr', shirtCode(inviteCode));
    textures.finish('shirtqr', backPatchEdge(inviteCode.length));
  }
  // Older broadcast clients inject a second surface for the same code.
  const oldPatchKey = globalThis.liveQR ? keyOf('fn:liveqr:232') : null;
  const cloudBed = createCloudBed(model);
  textures.register('stone',stoneTexture);
  textures.register('flagstone', flagstoneTexture);
  textures.register('masonry', masonryTexture);
  textures.register('glowstone', glassTexture);
  textures.register('cloudbed',cloudTexture);
  textures.register('cloudhaze',cloudHazeTexture);
  textures.register('rolled', steelTexture);
  textures.register('sandstone', sandstoneTexture);
  textures.register('cliff', cliffTexture); // 🪨 the dive's rock (dive.mjs)
  // 🧵 Materials: small pictures made here, once, and laid over a model's faces (skin.mjs wearAll), multiplied by the face's own colour: so a thing keeps its colour and takes a surface. All near white, so nothing is darkened much.
  //   metal: brushed, streaks along it, a few scratches   cloth: a weave, two threads over two   flesh: mottled, with darker pores   bone: nearly plain, a fine grain
  {
    const noise = (x, y, s) => { const v = Math.sin(x * 12.9898 * s + y * 78.233 * s + s * 37.7) * 43758.5453; return v - Math.floor(v); };
    const soft = (x, y, cell, s) => { // value noise, eased between the corners of a cell
      const gx = x / cell, gy = y / cell, ix = Math.floor(gx), iy = Math.floor(gy), fx = gx - ix, fy = gy - iy, ex = fx * fx * (3 - 2 * fx), ey = fy * fy * (3 - 2 * fy);
      const a = noise(ix, iy, s), b = noise(ix + 1, iy, s), c = noise(ix, iy + 1, s), d = noise(ix + 1, iy + 1, s);
      return a + (b - a) * ex + (c - a) * ey + (a - b - c + d) * ex * ey;
    };
    const make = (name, at) => {
      const fn = (pixels, w, h) => { for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) { const [r, g, b] = at(x, y, w, h), o = (y * w + x) * 4; pixels[o] = r; pixels[o + 1] = g; pixels[o + 2] = b; pixels[o + 3] = 255; } };
      fn.still = true;
      textures.register(name, fn);
    };
    make('metal', (x, y) => { const row = noise(0, y, 1.3) * 46, grain = noise(x, y, 2.1) * 14, scratch = noise(0, y, 5.7) > 0.93 && noise(x >> 3, y, 3.3) > 0.4 ? -52 : 0, glint = noise(x, y, 9.1) > 0.985 ? 40 : 0, v = Math.max(120, Math.min(255, 196 + row + grain + scratch + glint)); return [v, v, Math.min(255, v + 6)]; });
    make('cloth', (x, y) => { const over = ((x >> 1) + (y >> 1)) % 2, thread = over ? (x % 2 ? 250 : 232) : (y % 2 ? 214 : 198), v = thread + noise(x, y, 1.7) * 12 - 6 + (soft(x, y, 16, 2.3) - 0.5) * 26; return [v, v, v]; });
    make('flesh', (x, y) => { const blotch = soft(x, y, 14, 1.1) * 0.6 + soft(x, y, 5, 3.9) * 0.4, pore = noise(x, y, 6.3) > 0.94 ? -70 : 0, vein = Math.abs(soft(x, y, 9, 7.7) - 0.5) < 0.035 ? -46 : 0, v = 178 + blotch * 77 + pore + vein; return [Math.min(255, v + 10), v * (0.8 + blotch * 0.2), v * (0.78 + blotch * 0.2)]; });
    make('vinyl',(x,y,w,h)=>{
      const r=Math.hypot(x+.5-w*.5,y+.5-h*.5);
      const value=211+18*Math.sin(2.3*r)+12*Math.cos(.66*r)+14*noise(x,y,2.4);
      return [value-14,value-6,value];
    });
    // Periodic noise keeps the quartz seams continuous where two copies of the slab meet.
    const veinNoise = (size, seed) => {
      const cells = Float32Array.from({ length: size*size }, (_, i) => noise(i % size, Math.floor(i / size), seed));
      return (u, v) => {
        const x = u*size, y = v*size, i = Math.floor(x), j = Math.floor(y);
        const ax = x-i, ay = y-j, sx = ax*ax*(3-2*ax), sy = ay*ay*(3-2*ay);
        const a = j%size*size, b = (j+1)%size*size, c = i%size, d = (i+1)%size;
        return (cells[a+c]*(1-sx) + cells[a+d]*sx)*(1-sy) + (cells[b+c]*(1-sx) + cells[b+d]*sx)*sy;
      };
    };
    const bed = veinNoise(4, 7.1), fracture = veinNoise(11, 4.3), speckle = veinNoise(32, 1.7);
    make('roof', (x, y, w, h) => {
      const u = x/w, v = y/h, m = bed(u,v), f = fracture(u,v), grain = speckle(u,v);
      const fold = Math.PI*(u + 2*v + .69*m + .20*f + .045*grain);
      const seam = (phase, width) => Math.max(0, 1 - Math.abs(Math.sin(phase))/width);
      const core = seam(fold, .067);
      const branch = seam(fold + .64*(m-.45) + .40*(f-.5), .050);
      const hair = seam(2*fold + .7*Math.sin(2*Math.PI*u) + 1.9*f, .055);
      const body = 19 + 16*m + 9*f + 4*grain + 10*seam(fold, .42);
      const mineral = 108*core + 49*branch + 30*hair*(.3+.7*grain);
      return [body + mineral, body + 4 + mineral, body + 9 + .94*mineral];
    });
    make('bone', (x, y) => { const v = 228 + noise(x, y, 4.4) * 18 + (soft(x, y, 20, 1.9) - 0.5) * 22; return [v, v - 2, v - 8]; });
  }
  const MATERIAL = Object.fromEntries(['metal', 'cloth', 'flesh', 'bone'].map((n) => [n, keyOf(`fn:${n}:64`)]));
  const flagstoneMaterial = keyOf('fn:flagstone:256'), masonryMaterial = keyOf('fn:masonry:256');
  const roofMaterial = keyOf('fn:roof:256'), stoneMaterial=keyOf('fn:stone:256');
  const walkMaterial = keyOf('fn:glowstone:256'), lightWalk = glowStones();
  let roofLayer = -1, stoneLayer=-1, flagstoneLayer=-1, visibleMetal = false;
  const softLayers = [-1, -1, -1]; // 🧵 (cloth, flesh and bone, the pictures a body wears: the lit world keeps them matte and round, lens-host.mjs sunlit)
  projector.textures = (key) => {
    // The shop, Raxball and the raised combat decks are mutually exclusive.
    // Keep the wrist and RC camera layers free in all three.
    if (key === gibScreen || key === domeCameraKey) return DECK_MIRROR_LAYER;
    const layer = textures.resolve(key);
    if (key === MATERIAL.metal && layer >= 0) visibleMetal = true;
    if (key === roofMaterial) roofLayer = layer;
    if (key === flagstoneMaterial) projector.flagstoneLayer = flagstoneLayer = layer;
    if (key === MATERIAL.cloth) softLayers[0] = layer; else if (key === MATERIAL.flesh) softLayers[1] = layer; else if (key === MATERIAL.bone) softLayers[2] = layer;
    if (key===stoneMaterial) stoneLayer=layer;
    return layer;
  };
  // ✨ What the card makes metal shine by (lens-host.mjs `metallic`), taken where a weapon is drawn, so a frame with no weapon in it pays nothing: metal's layer, the world's up and the way to the lamp as the eye has them (right, up, ahead), and how strong the lamp is. (2026-11-29: a gun wore the brushed picture and was flat grey.)
  let metalNow = null;
  const shineOf = (lamp, power, layer = textures.resolve(MATERIAL.metal), view = projector, reflected = false) => {
    // The water shader recovers north with cross(up, east). Put the mirror
    // reversal in the horizontal lens scale so these axes keep their handedness.
    const axes = [reflected ? view.right.map(n => -n) : view.right, view.up, view.forward];
    const l = lamp || { x: 0.4, y: 0.8, z: 0.45 };
    return { layer, east: axes.map(a => a[0]), up: axes.map(a => a[1]),
      lamp: axes.map(a => a[0] * l.x + a[1] * l.y + a[2] * l.z), power,
      shift: [view.shiftX || 0, view.shiftY || 0] };
  };
  let staged = []; // 🎭 (stage)
  projector.marks = true; // 📺 screens tagged for the lens's glaze (lens-host.mjs)
  const portraitFor = createPortraits(hairStyle);
  const reflectPortrait = createReflection();
  let wearingSince=null;
  let puppet, facecamBounds;
  const portraitKeep = {}; // Frame, hearts and face patches are copied into the HUD each frame.
  // A small studio: a floor marked only by faint dots every two metres, four
  // plain walls and a low ceiling, all at the world's edges.
  const ROOM_HEIGHT = 4;
  // (walled false: a floating platform — the same floor on a slab, nothing
  // around it but the sky. A room made by name is one, 2026-11-27; a game's
  // arena keeps its walls. The slab is a block, PLATFORM_DEPTH deep, and a body walks off its edge: world.mjs slabOf.)
  // 🏙️ What stands under and round a roof, each thing a shape of its own, so each is asked about and left out when it is not in the picture (one shape of them all was always partly seen, and so always all drawn: eleven thousand triangles a frame, most of them windows under the viewer's own feet):
  //   shaft: the skyscraper the roof is the top of, and its windows   street: the street and the lower buildings
  //   clock: the clock tower                                          board: the building the billboard hangs on
  // Window occupants are small facade sprites, shared by the nearby floors.
  const windowFigures = new Map();
  function windowFigure(shocked, gaze, style) {
    const key = style * 4 + (shocked ? 2 + gaze : 0);
    if (!windowFigures.has(key)) windowFigures.set(key, model(({ rect }) => {
      const ink = [0x273041, 0x343041, 0x253c40][style], face = [0x705d63, 0x8b6559, 0x6d5557][style];
      rect(-0.42, -0.72, 0, 0.84, 0.24, ink);
      rect(-0.31, -0.48, 0, 0.62, 0.23, ink);
      rect(-0.12, -0.30, 0.008, 0.24, 0.22, face);
      rect(-0.235, -0.16, 0.012, 0.47, 0.48, face);
      rect(-0.25, 0.25, 0.02, 0.50, 0.14, ink);
      if (style === 1) {
        rect(-0.28, 0.04, 0.024, 0.08, 0.29, ink);
        rect(-0.23, 0.36, 0.024, 0.15, 0.105, ink);
      } else if (style === 2) {
        rect(-0.29, 0.29, 0.024, 0.56, 0.06, ink);
        rect(-0.17, 0.36, 0.024, 0.32, 0.06, ink);
      }
      for (const ex of [-0.13, 0.065]) {
        rect(ex, 0.10, 0.022, 0.095, shocked ? 0.11 : 0.035, shocked ? 0xfff3ce : ink);
        if (shocked) rect(ex + 0.03 + gaze * 0.021, 0.105, 0.026, 0.038, 0.051, ink);
      }
      rect(-0.05, -0.105, 0.023, 0.105, shocked ? 0.12 : 0.025, ink);
    }));
    return windowFigures.get(key);
  }
  function drawWindowFigures(eye, me, half) {
    const radius = half - 0.6, disc = PLAIN_ROOF && half === STAGE_HALF;
    if (disc) return; // (🖤 the round tower is black stone, with no windows to stand in)
    const top = (PLAIN_ROOF ? (disc ? TOWER_OFFICE.floor - 0.22 : -PLATFORM_DEPTH - 0.06) : -ESCAPE_DROP - 0.22) - 2; // (🤖 under the round roof the figures start below the lab, as the shaft's panes do)
    const nearFloor = Math.round((top - eye.y) / 3.4);
    const angle = Math.atan2(eye.x, eye.z);
    const window = (x, y, z, yaw, floor, pane) => {
      if ((floor + pane + 36) % 3 === 0 || Math.hypot(eye.x - x, eye.z - z) > 17) return;
      const seen = me?.alive && me.y < 1.2 && me.vy < -5 && Math.abs(y - me.y) < 10 && Math.hypot(me.x - x, me.z - z) < 14;
      const side = seen ? Math.sign((me.x - x) * Math.cos(yaw) - (me.z - z) * Math.sin(yaw)) : 0;
      draw(windowFigure(seen, side, Math.abs(7 * floor + 11 * pane) % 3), x, y, z, yaw);
    };
    for (let floor = Math.max(0, nearFloor - 2); floor <= nearFloor + 2; floor++) {
      const y = top - floor * 3.4;
      if (y <= -TOWER_DROP + 2) break;
      if (disc) {
        const slice = Math.PI / 16, center = Math.floor(angle / slice);
        for (let k = center - 2; k <= center + 2; k++) {
          const yaw = (k + 0.5) * slice, r = radius * Math.cos(slice / 2) + 0.08;
          window(r * Math.sin(yaw), y, r * Math.cos(yaw), yaw, floor, (k + 32) % 32);
        }
      } else for (let n = 0; n < 4; n++) {
        const yaw = n * Math.PI / 2, nx = Math.sin(yaw), nz = Math.cos(yaw);
        if (eye.x * nx + eye.z * nz <= radius) continue;
        for (let k = -2; k <= 2; k++) {
          const offset = k * radius * 2 / 5.4;
          window(nx * (radius + 0.08) + nz * offset, y, nz * (radius + 0.08) - nx * offset, yaw, floor, k + n);
        }
      }
    }
  }
  const buildCity = (p, W, part) =>
    model(({ box, quad }) => {
      const drop = TOWER_DROP;
      // 🏙️ (`shaftFar`: the same tower seen from far off, 2026-11-30: its panes one even colour between a lit room's and the sky's, so a pane a pixel wide does not flicker lit and unlit as the eye moves.)
      if (part === 'shaft' || part === 'shaftFar') {
        const evenPane = part === 'shaftFar' ? blendInk(p.sky, 0xffe9a8, 0.38) : null;
        const shaft = 2 * W - 1.2, top = PLAIN_ROOF ? (W === STAGE_HALF ? TOWER_OFFICE.floor - 0.22 : -PLATFORM_DEPTH - 0.06) : -ESCAPE_DROP - 0.22; // (🤖 under the round roof, from under the lab's floor: buildCity 'lab' draws the storey over it) // (from under the office's floor down; on a plain roof, from under the roof's own block)
        // ⭕ (Under a round roof the tower is round: thirty-two sides from the street up, each as light as it faces the light, and a pane to a side on every storey.)
        const disc = PLAIN_ROOF && W === STAGE_HALF, N = 32, rim = (k, radius) => [Math.sin((k / N) * 2 * Math.PI) * radius, Math.cos((k / N) * 2 * Math.PI) * radius];
        // 🖤 (Glossy black marble, flat, no windows: 2026-12-03, @jeffrey: "the surface of the tower a glossy black marble … the sides more flat and less like windows".) Each face is polished
        // black stone: the sky in it more toward its edges and up its height (a glancing look takes more of what is mirrored), a white sheen on the faces turned to the light, and pale veins
        // (as Nero Marquina has) wandering across the faces, laid a hair proud of them. Seen from far off the veins are left out: a vein a pixel wide would flicker.
        if (disc) {
          const STONE = 0x0c0e13, VEIN = 0xd8dbe2, BANDS = 8, hash = (n) => ((Math.sin(n * 12.9898) * 43758.5453) % 1 + 1) % 1;
          // 🧽 (Grime at its foot, 2026-12-03, @jeffrey: "more roughed up".) The street's dirt climbs the stone, dulling its polish to a matte brown: thickest at the
          // pavement and gone by some twelve to forty metres up, a different height at each edge between faces, so its top is ragged, as splash and run-off leave it.
          const GRIME = 0x3a2f24, grimed = (ink, y, e) => { const reach = 12 + 18 * hash((e % N) + 21.7) + 8 * hash(Math.floor((e % N) / 4) + 23.1); return blendInk(ink, GRIME, 0.85 * Math.max(0, 1 - (y + drop) / reach) ** 1.2); };
          for (let k = 0; k < N; k++) {
            const [x0, z0] = rim(k, shaft / 2), [x1, z1] = rim(k + 1, shaft / 2), light = Math.cos(((k + 0.5) / N) * 2 * Math.PI - 2.4);
            for (let band = 0; band < BANDS; band++) {
              const b0 = -drop + ((top + drop) * band) / BANDS, b1 = -drop + ((top + drop) * (band + 1)) / BANDS, up = (band + 0.5) / BANDS;
              let ink = blendInk(STONE, p.sky, 0.14 + 0.26 * (1 - Math.abs(light)) ** 2 + 0.16 * up);
              // (The sheen: soft pale stripes down the column, the brightest on the side to the light and three fainter round it, so from wherever it is seen some of the stone shines.)
              const facing = ((k + 0.5) / N) * 2 * Math.PI - 2.4, sheen = [[0, 1], [Math.PI / 2, 0.55], [Math.PI, 0.3], [-Math.PI / 2, 0.55]].reduce((m, [o, w]) => Math.max(m, w * Math.max(0, Math.cos(facing - o)) ** 8), 0);
              if (sheen > 0) ink = blendInk(ink, 0xb8c2d6, 0.4 * sheen * (0.55 + 0.45 * up));
              quad([x0, b0, z0], [x1, b0, z1], [x1, b1, z1], [x0, b1, z0], [grimed(ink, b0, k), grimed(ink, b0, k + 1), grimed(ink, b1, k + 1), grimed(ink, b1, k)]);
            }
          }
          if (!evenPane) for (let v = 0; v < 90; v++) {
            let k = Math.floor(hash(v + 1) * N), y = -drop + 4 + hash(v + 7.1) * (top + drop - 8), slope = (hash(v + 3.3) - 0.5) * 3;
            const steps = 6 + Math.floor(hash(v + 5.7) * 14), thick = 0.04 + hash(v + 9.2) * 0.07, ink = blendInk(STONE, VEIN, 0.3 + hash(v + 2.4) * 0.4);
            for (let s = 0; s < steps; s++, k++) {
              const next = Math.max(-drop + 1, Math.min(top - 1, y + slope + (hash(v * 31 + s) - 0.5) * 1.6));
              const [x0, z0] = rim(k, shaft / 2 + 0.015), [x1, z1] = rim(k + 1, shaft / 2 + 0.015);
              quad([x0, y, z0], [x1, next, z1], [x1, next + thick, z1], [x0, y + thick, z0], [grimed(ink, y, k), grimed(ink, next, k + 1), grimed(ink, next + thick, k + 1), grimed(ink, y + thick, k)]);
              slope = slope * 0.7 + (next - y) * 0.3; y = next;
            }
          }
        }
        else box(0, top - (drop + top) / 2, 0, shaft, drop + top, shaft, 0x2a2f3c, 0x232733, 0x1d2029);
        for (let y = top - 2; !disc && y > -drop + 2; y -= 3.4) { // (🖤 none on the round tower: it is stone now)
          if (disc) {
            for (let k = 0; k < N; k++) {
              const [x0, z0] = rim(k + 0.2, shaft / 2 + 0.02), [x1, z1] = rim(k + 0.8, shaft / 2 + 0.02);
              const c = evenPane ?? (((Math.sin(y * 12.9898 + k * 78.233) * 43758.5453) % 1 + 1) % 1 > 0.6 ? 0xffe9a8 : (k + Math.round(y)) % 3 ? p.sky : tint(p.sky, 1.35));
              quad([x0, y - 0.75, z0], [x1, y - 0.75, z1], [x1, y + 0.75, z1], [x0, y + 0.75, z0], c);
            }
            continue;
          }
          // (Glass: a lit room behind it, or the sky in it. An unlit pane takes the sky's own colour, paler toward its top as the sky is, so the tower's faces read as mirror, not as holes.)
          const lit = (n) => evenPane ?? (((Math.sin(y * 12.9898 + n * 78.233) * 43758.5453) % 1 + 1) % 1 > 0.6 ? 0xffe9a8 : (n + Math.round(y)) % 3 ? p.sky : tint(p.sky, 1.35));
          for (let n = 0; n < 4; n++) {
            const across = n % 2 === 0, sign = n < 2 ? 1 : -1, face = sign * (shaft / 2 + 0.02);
            for (let k = -2; k <= 2; k++) {
              const at = (k * shaft) / 5.4, c = lit(n * 7 + k);
              // (A pane is its outward face and nothing more: two triangles. Each was a whole thin box, twelve, and falling past the tower was seven hundred of them turned every frame: it stuttered.)
              const w = shaft / 14, y0 = y - 0.75, y1 = y + 0.75;
              if (across && sign > 0) quad([at - w, y0, face], [at + w, y0, face], [at + w, y1, face], [at - w, y1, face], c);
              else if (across) quad([at + w, y0, face], [at - w, y0, face], [at - w, y1, face], [at + w, y1, face], c);
              else if (sign > 0) quad([face, y0, at + w], [face, y0, at - w], [face, y1, at - w], [face, y1, at + w], c);
              else quad([face, y0, at - w], [face, y0, at + w], [face, y1, at + w], [face, y1, at - w], c);
            }
          }
        }
      }
      // 🤖 The lab (world.mjs LAB, BOTS.md): the penthouse under the round roof. A concrete floor with four socket bays marked on it, a pale
      // ceiling with rings of light, the tower's wall in segments (sill, a band of glass, the head) inside and out, none across the mouth,
      // whose two jambs are striped; the apron out of the mouth, and the stair round the outside up to the roof's edge.
      if (part === 'lab') {
        const R = LAB.radius, F = LAB.floor, under = -PLATFORM_DEPTH - 0.02, inner = R - LAB.wall, N = 32, at = (k, r) => [Math.sin((k / N) * 2 * Math.PI) * r, Math.cos((k / N) * 2 * Math.PI) * r];
        const concrete = 0x5b6170, ceiling = 0xe4e1d8, wallInk = 0xd3cfc4, shade = 0xa9a59b, glass = 0x7fb6d6, stripe = 0xffd23f, iron = 0x3a3f4d, dark = 0x262a35, mark = 0xffd23f, socket = 0x5fd6ff;
        for (let k = 0; k < N; k++) { // the floor and the ceiling, a fan each
          const [x0, z0] = at(k, R), [x1, z1] = at(k + 1, R);
          quad([0, F, 0], [x0, F, z0], [x1, F, z1], [0, F, 0], tint(concrete, k % 2 ? 1 : 0.94));
          quad([0, under, 0], [x1, under, z1], [x0, under, z0], [0, under, 0], ceiling);
        }
        for (const ring of [4, 8, 11]) for (let k = 0; k < N; k++) { // rings of strip light
          const [x0, z0] = at(k + 0.15, ring), [x1, z1] = at(k + 0.85, ring), [x2, z2] = at(k + 0.85, ring - 0.25), [x3, z3] = at(k + 0.15, ring - 0.25);
          quad([x0, under - 0.03, z0], [x1, under - 0.03, z1], [x2, under - 0.03, z2], [x3, under - 0.03, z3], 0xfff6d8);
        }
        const mouthHalf = (LAB.mouth / (2 * Math.PI)) * N;
        for (let k = 0; k < N; k++) { // the wall, outside face and inside face, in three courses
          const middle = k + 0.5, off = Math.abs(middle - N / 2);
          if (off < mouthHalf) continue;
          const k0 = Math.abs(k - N / 2) < mouthHalf ? N / 2 + Math.sign(k - N / 2 || 1) * mouthHalf : k, k1 = Math.abs(k + 1 - N / 2) < mouthHalf ? N / 2 - mouthHalf : k + 1;
          for (const [r, c] of [[R + 0.01, 1], [inner, 0.92]]) {
            const [x0, z0] = at(k0, r), [x1, z1] = at(k1, r), face = (y0, y1, ink) => quad([x0, y0, z0], [x1, y0, z1], [x1, y1, z1], [x0, y1, z0], tint(ink, c * (0.8 + 0.2 * Math.cos(((k + 0.5) / N) * 2 * Math.PI - 2.4))));
            face(F, F + 1.1, wallInk); face(F + 1.1, under - 1.4, glass); face(under - 1.4, under, wallInk);
          }
          const [ox, oz] = at(k0, R), [ix, iz] = at(k0, inner); // a mullion where each segment starts
          quad([ix, F, iz], [ox, F, oz], [ox, under, oz], [ix, under, iz], shade);
        }
        for (const side of [-1, 1]) { // the mouth's jambs, striped
          const a = Math.PI + side * LAB.mouth, x = Math.sin(a) * (R - LAB.wall / 2), z = Math.cos(a) * (R - LAB.wall / 2), band = (under - F) / 8;
          for (let i = 0; i < 8; i++) box(x, F + (i + 0.5) * band, z, 0.5, band, 0.5, i % 2 ? dark : stripe, i % 2 ? dark : stripe, i % 2 ? dark : stripe);
        }
        box(0, under - 0.3, -R + LAB.wall / 2, 2 * Math.sin(LAB.mouth) * R + 0.6, 0.6, LAB.wall, stripe, dark, stripe); // the mouth's head under the roof
        for (const b of LAB_BAYS) { // each socket bay: a yellow frame on the floor and, in it, the bike's footprint in blue
          const y = F + 0.02, edge = 0.12;
          box(b.x, y, b.z - b.d / 2, b.w, 0.04, edge, mark, mark, mark); box(b.x, y, b.z + b.d / 2, b.w, 0.04, edge, mark, mark, mark);
          box(b.x - b.w / 2, y, b.z, edge, 0.04, b.d, mark, mark, mark); box(b.x + b.w / 2, y, b.z, edge, 0.04, b.d, mark, mark, mark);
          box(b.x, y + 0.01, b.z, 1.2, 0.03, 2.2, socket, socket, socket);
        }
        const A = LAB.apron; // the apron, a little paler than the floor, with a stripe at its edge
        box((A.x0 + A.x1) / 2, F - 0.12, (A.z0 + A.z1) / 2, A.x1 - A.x0, 0.2, A.z1 - A.z0, tint(concrete, 1.12), dark, dark); // (its top 2 cm under the floor's: where the two overlap at the mouth the floor is seen, not both flickering)
        box((A.x0 + A.x1) / 2, F - 0.01, A.z0 + 0.1, A.x1 - A.x0, 0.02, 0.2, stripe, stripe, stripe);
        for (const { k, a0, a1, tread } of labStair()) { // the stair: each step a block from the apron's level to its tread
          const [qx, qz] = [Math.sin(a0) * LAB.stairIn, Math.cos(a0) * LAB.stairIn], [rx, rz] = [Math.sin(a1) * LAB.stairIn, Math.cos(a1) * LAB.stairIn];
          const [sx, sz] = [Math.sin(a1) * LAB.stairOut, Math.cos(a1) * LAB.stairOut], [tx, tz] = [Math.sin(a0) * LAB.stairOut, Math.cos(a0) * LAB.stairOut];
          quad([qx, tread, qz], [rx, tread, rz], [sx, tread, sz], [tx, tread, tz], k % 2 ? 0x4a5061 : iron); // the tread
          quad([tx, F, tz], [sx, F, sz], [sx, tread, sz], [tx, tread, tz], dark); // its outer face, down to the apron's level
          quad([qx, F, qz], [tx, F, tz], [tx, tread, tz], [qx, tread, qz], dark); // its riser
        }
      }
      if (part === 'street') {
        box(0, -drop - 0.5, 0, 420, 1, 420, 0x1b1e26, 0x15171e, 0x15171e); // the street
        // (No buildings stand about for the look of it, 2026-11-28: what is in the city is what is used. The roof's own tower, the clock, the billboard, and the annex.)
      }
      // 🌉 The annex (world.mjs annexOf): the stairs down from the fire escape's east gate, the glass hall, and the second tower with its lobby and its roof. Glass is its frame: posts, rails and beams, pale, with the air between (nothing here is drawn half-clear).
      if (part === 'annex') {
        const A = annexOf(W), T = A.tower, L = A.lift, top = A.landing, iron = 0x3a3f4d, dark = 0x262a35, pane = 0xbfe6ff, frame = 0x8fa3b8, zm = (A.gate.z0 + A.gate.z1) / 2, wide = A.gate.z1 - A.gate.z0;
        for (let k = 0; k < A.stairs.steps; k++) { // each tread, down to the hall's floor
          const y = top - (k + 1) * A.stairs.rise, x = A.stairs.x0 + (k + 0.5) * A.stairs.run;
          box(x, (y + A.hallY - 0.2) / 2, zm, A.stairs.run, y - A.hallY + 0.2, wide, iron, dark, dark);
        }
        box((A.hall.x0 + A.hall.x1) / 2, A.hallY - 0.1, zm, A.hall.x1 - A.hall.x0, 0.2, wide, 0x596074, dark, dark); // the hall's floor
        const roofY = A.hallY + A.hall.tall;
        for (const z of [A.gate.z0 - 0.05, A.gate.z1 + 0.05]) {
          for (let x = A.stairs.x0; x <= A.hall.x1 + 0.01; x += 2) { // a post every two metres, from the floor there to the glass roof (over the stairs, to the rail's height at the landing)
            const k = Math.min(A.stairs.steps, Math.max(0, Math.ceil((x - A.stairs.x0) / A.stairs.run))), foot = x < A.hall.x0 ? top - k * A.stairs.rise : A.hallY, head = x < A.hall.x0 ? top + ESCAPE_RAIL : roofY;
            box(x, (foot + head) / 2, z, 0.08, head - foot, 0.08, frame, frame, frame);
          }
          // Rails along it: at the hip and at the head in the hall; one slanting line of short ones down the stairs.
          for (const y of [A.hallY + 1, roofY]) box((A.hall.x0 + A.hall.x1) / 2, y, z, A.hall.x1 - A.hall.x0, 0.06, 0.06, pane, pane, pane);
          for (let k = 0; k < A.stairs.steps; k++) box(A.stairs.x0 + (k + 0.5) * A.stairs.run, top - (k + 0.5) * A.stairs.rise + ESCAPE_RAIL, z, A.stairs.run + 0.02, 0.06, 0.06, pane, pane, pane);
        }
        for (let x = A.hall.x0; x <= A.hall.x1 + 0.01; x += 2) box(x, roofY, zm, 0.08, 0.06, wide + 0.2, pane, pane, pane); // the glass roof's beams
        // The second tower: its body from the street, the lobby's floor and walls, and its roof round the lift's well.
        const cx = (T.x0 + T.x1) / 2, cz = (T.z0 + T.z1) / 2, tw = T.x1 - T.x0, td = T.z1 - T.z0, wallTop = T.top - 0.3;
        box(cx, (A.hallY - 0.2 - drop) / 2, cz, tw - 0.6, drop + A.hallY - 0.2, td - 0.6, 0x2a2f3c, 0x232733, 0x1d2029);
        box(cx, A.hallY - 0.1, cz, tw, 0.2, td, 0x4a5166, dark, dark);
        const wall = (x0, x1, z0, z1) => box((x0 + x1) / 2, (A.hallY + wallTop) / 2, (z0 + z1) / 2, x1 - x0, wallTop - A.hallY, z1 - z0, 0x3a4154, 0x323848, 0x2c3140);
        wall(T.x0, T.x0 + 0.3, T.z0, A.gate.z0); wall(T.x0, T.x0 + 0.3, A.gate.z1, T.z1); wall(T.x1 - 0.3, T.x1, T.z0, T.z1); wall(T.x0, T.x1, T.z0, T.z0 + 0.3); wall(T.x0, T.x1, T.z1 - 0.3, T.z1);
        for (const [x0, x1, z0, z1] of [[T.x0, L.x0, T.z0, T.z1], [L.x1, T.x1, T.z0, T.z1], [L.x0, L.x1, T.z0, L.z0], [L.x0, L.x1, L.z1, T.z1]])
          box((x0 + x1) / 2, T.top - 0.15, (z0 + z1) / 2, x1 - x0, 0.3, z1 - z0, p.floor, p.walls.east, p.walls.north);
        // The lift's four guides, from the lobby's floor to over the roof.
        for (const x of [L.x0, L.x1]) for (const z of [L.z0, L.z1]) box(x, (A.hallY + T.top + 2.6) / 2, z, 0.1, T.top + 2.6 - A.hallY, 0.1, frame, frame, frame);
        // A line of lamps along the lobby's ceiling.
        for (let x = T.x0 + 2; x < L.x0; x += 3) box(x, wallTop - 0.05, cz, 1.2, 0.06, 0.3, 0xfff1c8, 0xfff1c8, 0xfff1c8);
      }
      if (part === 'clock' && !PLAIN_ROOF) {
        const c = CLOCK, wide = 2 * c.r + 2.4, shade = 0x444a59;
        const T = TOWER_TOP, capTop = c.top + T.cap, front = c.z - wide / 2 - 0.05;
        box(c.x, (c.top - drop) / 2, c.z, wide, c.top + drop, wide, 0x5b6172, shade, 0x4f5565);
        box(c.x, c.top + T.cap / 2, c.z, wide + 1, T.cap, wide + 1, 0x70778a, shade, shade);
        box(c.x, capTop + T.chimney / 2 - 0.05, c.z, T.wide, T.chimney + 0.1, T.wide, 0x8b90a0, shade, shade);
        box(c.x, c.y, front, 2 * c.r, 2 * c.r, 0.1, 0xf2ecd8, 0xf2ecd8, 0xf2ecd8);
        for (let h = 0; h < 12; h++) {
          const a = h * Math.PI / 6, far = c.r * 0.86, size = h % 3 === 0 ? 0.34 : 0.18;
          box(c.x + Math.sin(a) * far, c.y + Math.cos(a) * far, front - 0.06, size, size, 0.06, 0x10131c, 0x10131c, 0x10131c);
        }
      }
      if (part === 'board') {
          box(-SCREEN - 6.2, (22 - drop) / 2, 0, 12, 22 + drop, 36, 0x303646, 0x262b38, 0x20242f);
          box(-SCREEN - 0.3, 10.5, 0, 0.3, 19.4, 33.4, 0x10131c, 0x10131c, 0x10131c); // its frame (behind the picture: a hand nearer and it stood in front of it, and the billboard was a black board)
      }
    });
  const marbleInk = backend === 'canvas2d' ? 0x30353d : 0xf0f3f8;
  const addModels = new Map(); // 🧱 (a box put in, by its id and the cuts through it)
  const cordons = new Map(), cutFalls = new Map(); // ✂️ (by a cut's id: its cordon while it is warned of, and the piece of the room that falls when it goes)
  // The bowl reserves +4 in raw U so elevated marble decks retain their own finish.
  const marbleSkin = (corners,bowl=false) => ({ texture: roofMaterial, uv: corners.map(([x,,z]) => {
    const k = bowl ? paintScale(Math.hypot(x,z)) : 1;
    return [x*k/15 + (bowl?4:0), z*k/15];
  }) });
  // (✂️ `cut`: boxes taken out of it, cuts.mjs; `only`: just what was in them, the piece that falls away.)
  const stoneSong = new StoneSong();
  let tileMesh, returnStones;
  const stoneScreens = new Map([
    ['pool-panel', {face:'dial', hz:20}],
    // Check every draw. The panel's frame number suppresses unchanged uploads.
    ['oskie-panel', {face:'oskie', cabinet:OSKIE_PANEL, hz:Infinity}],
    ['no-paint', {face:'no-paint', hz:Infinity, wall:true}],
  ]);
  for (const stone of stoneScreens.values()) {
    const name = 'pool-' + stone.face;
    stone.key = keyOf('fn:' + name + ':256');
    const paint = (pixels,w,h) => {
      const p = stone.panel?.cover ?? stone.panel;
      if (!p || (p === stone.painted && pixels === stone.pixels &&
          (p.frame === stone.frame || (stone.panel.cover && stone.panel.previewHz === 0)))) return false;
      stone.painted = p;
      stone.pixels = pixels;
      stone.frame = p.frame;
      if (p.cols === w && p.rows === h) pixels.set(p.pixels);
      else carryPixels(p.pixels,p.cols,p.rows,pixels,w,h);
    };
    paint.hz = () => stone.hz;
    textures.register(name, paint);
  }
  const drawCovers = stoneCover(flagstoneMaterial);
  const travelStones = makeFieldStones(flagstoneMaterial);
  const travelSites = Object.fromEntries(fieldDoors.map(d=>[d.id,d.site]));
  const stoneFrames = new Map();
  for (const [name,site] of Object.entries({...travelSites,soccer:SERVE,flower:FLOWER_BUTTON,'flying-heads':HEADS_BUTTON,
      saber:RACK,obby:OBBY_BUTTON,campfire:FIRE_BUTTON,rocket:ROCKET_BUTTON,jungle:JUNGLE_STONE,drawing:DRAWING_STONE})) {
    const {normal,rim} = stonePlane(site);
    // Only the hairline keeps its colour in deep shade. The engraving,
    // mineral face and bevel still take light from the court.
    const edge = screen(model(({quad})=>band(quad,rim(.873,-.028),rim(.852,-.028),0x72958f)));
    stoneFrames.set(name,{normal,edge});
  }
  let nudgeFor = null, nudgeAt = 0;
  const drawObby = obbyStones(flagstoneMaterial), drawCampfire = obbyStones(flagstoneMaterial,'fire');
  const drawFlowerStone = flowerStone(flagstoneMaterial);
  const drawHeadsStone = headsStone(flagstoneMaterial);
  const drawJungleStone = jungleStone(flagstoneMaterial); // 🚪
  const drawDrawingStone = drawingStone(flagstoneMaterial); // ✏️
  const drawHatches = hatchModels(flagstoneMaterial);
  const drawRack = saberRack(flagstoneMaterial);
  const drawRocketStone = rocketStone(flagstoneMaterial);
  const neon = neonDrawer({ far: ff1Player ? 0 : undefined }); // 🌃 (neon.mjs: the bank's signs after sunset; the art computer draws them all coarse)
  const obbyLights = [];
  const lightVolumes = new LightVolumes();
  const buildArena = (p, W = WORLD, walled = true, tower = true, bowl = false, cut = null, only = false, { bevel = true, focusedBowl = false } = {}) =>
    model((whole) => {
      const { box, quad, tri } = cut?.length ? cutMesh(whole, cut, only) : whole;
      // (No ground beyond the walls: it was the sky's colour anyway, and a
      // centimetre under the floor it z-fought from any distance.)
      // (A platform's floor is one piece, edge to edge; a walled room's is the cellar's ceiling, with its stair hole.)
      const disc = !walled && PLAIN_ROOF && W === STAGE_HALF;
      const sides = bowl ? BOWL_SIDES : 48;
      const rim = (k,r=W) => [Math.sin(k*2*Math.PI/sides)*r,Math.cos(k*2*Math.PI/sides)*r];
      // 🪨 The bare roof's floor: flagstones, a Voronoi cell each, no two alike and no gap between (flagstones.mjs; 2026-12-05, @jeffrey: "can we make the floor not marble … more plain … panels … voronoi style … no gap … no regularity so its like a stone wall").
      if (disc && BARE_STAGE) {
        const activities = bowl && !focusedBowl;
        const tiles = activities && !tileMesh ? bankGlass() : null;
        const faces = tiles && poolFaces();
        const bankFace = tiles && ((a,b,c,panel,center,inks) => {
          tiles.face(a,b,c,center);
          faces.face(a,b,c,panel,inks);
        });
        const stones = flagstones(W, (x, z) => bowl ? bowlHeight(x, z, W) : 0, {
          court: BOWL_COURT, bankFace, bankInset: activities && BANK_INSETS, bowlPaint:bowl, song:activities && stoneSong,
          socket: bowl && [...Object.values(travelSites), ...(activities ?
            [SERVE, OBBY_BUTTON, FIRE_BUTTON, FLOWER_BUTTON, RACK, HEADS_BUTTON, ROCKET_BUTTON, JUNGLE_STONE, DRAWING_STONE] : [])], bevel,
        });
        if (tiles) {
          tileMesh = tiles.mesh();
          stoneScreens.get('pool-panel').controlsRim = model(({quad})=>faces.dialRim(quad,false,true));
          const games = stoneScreens.get('oskie-panel');
          if (host.glaze) games.snow = screen(model(({tri})=>
            railGlass(tri,cabinetAt('panel:rail-sock-hop').face,games.key,true)));
          // Sleeping glass takes the same light as the stone behind it.
          for (const [id,stone] of stoneScreens) {
            const rim = distant => stone.wall || stone.cabinet
              ? stoneMesh(flagstoneMaterial, mesh => (stone.wall ? paintCase : railCases)(mesh, distant))
              : model(({quad}) => faces.dialRim(quad,distant));
            stone.rim = rim(false);
            stone.farRim = rim(true);
            trimSign(id, stone.wall ? paintRing : stone.cabinet ? caseRing : faces.dialRing, [stone.rim, stone.farRim]); // 🌃
            const glass = ambient => model(({tri})=>stone.wall ? paintGlass(tri,stone.key,ambient) : stone.cabinet
              ? railGlass(tri,stone.cabinet,stone.key,host.glaze,ambient) : faces[stone.face](tri,stone.key,ambient));
            stone.ambient = glass(true);
            stone.mesh = screen(glass(false));
          }
        }
        if (bowl) {
          returnStones ??= stoneSeeds(stones);
          for (const stone of travelStones) stone.socket({quad,tri},flagstoneMaterial);
        }
        // 🤸 (the court is open where the mat is sunk in it: trampoline.mjs BOWL_TRAMPOLINE, drawn by bowlTrampolineMat)
        let court = stones;
        if (activities) {
          court = holed(court, BOWL_TRAMPOLINE.x, BOWL_TRAMPOLINE.z, BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring, BOWL_MAT_SIDES);
          for (const socket of [stoneSocket,obbySocket,fireSocket,flowerSocket,saberSocket,headsSocket,rocketSocket,jungleSocket,drawingSocket])
            socket({quad,tri},flagstoneMaterial);
        }
        for (const [a, b, c, colors, uv] of court) tri(a, b, c, colors, { texture: flagstoneMaterial, uv });
        if (bowl) drawWalk({ quad, tri }, { stone: masonryMaterial, deck: focusedBowl ? masonryMaterial : walkMaterial, tint }); // 🛤️ (the walkway round the lip, its rail and its pads: bowl-walk.mjs)
        if (bowl) paintShip({box, quad});
      }
      else if (disc) {
        const rings = bowl ? [...new Set([0,...bowlRings(W),W])].sort((a,b)=>a-b) : [0,W];
        const surface = rings.map(r => Array.from({length:sides},(_,k) => {
          const [x,z] = rim(k,r);
          return [x,bowl ? bowlHeight(x,z,W) : 0,z];
        }));
        for (let band=1;band<surface.length;band++) {
          const inner=surface[band-1],outer=surface[band];
          for (let k=0;k<sides;k++) {
            const next=(k+1)%sides;
            const corners=band===1 ? [inner[k],outer[k],outer[next]] : [inner[k],outer[k],outer[next],inner[next]];
            // The same world-space grain crosses the floor, transition and lip.
            (band===1 ? tri : quad)(...corners,marbleInk,marbleSkin(corners,bowl));
          }
        }
      }
      else if (!walled) quad([-W, 0, -W], [-W, 0, W], [W, 0, W], [W, 0, -W], p.floor);
      else for (const b of ceiling)
          quad([b.xMin, 0, b.zMin], [b.xMin, 0, b.zMax], [b.xMax, 0, b.zMax], [b.xMax, 0, b.zMin], p.floor);
      for (let x = -W + 2; x < W; x += 2)
        for (let z = -W + 2; z < W; z += 2)
          if (!disc) box(x, 0.014, z, 0.08, 0.008, 0.08, p.dot, p.dot, p.dot); // clear of the floor and the paint
      // Four slabs that never share volume (2026-11-03: overlapping corners
      // z-fought): north and south run the full outside width and own the
      // corners; east and west fit exactly between their inner faces.
      const h = ROOM_HEIGHT, t = 0.3, outside = 2 * W + 2 * t, inside = 2 * W;
      if (!walled) {
        // The slab under the floor (its top a hair below, so the two never fight), each side in its wall's colour.
        if (disc) for (let k=0;k<sides;k++) {
          const [x0,z0]=rim(k),[x1,z1]=rim(k+1),y0=-.06-PLATFORM_DEPTH;
          const top=bowl ? bowlHeight(x0,z0,W) : 0, lit=.72+.28*Math.cos((k+.5)*2*Math.PI/sides-2.4);
          if (BARE_STAGE) {
            // Unwrap the wall by arc length; use a whole number of repeats at the seam.
            const repeats = Math.round(2*Math.PI*W/6.5), u = k*repeats/sides, v = (k+1)*repeats/sides;
            quad([x0,y0,z0],[x1,y0,z1],[x1,top,z1],[x0,top,z0],tint(0x827e77,lit),
              {texture:masonryMaterial, uv:[[u,0],[v,0],[v,(top-y0)/6.5],[u,(top-y0)/6.5]]});
            tri([0,y0,0],[x1,y0,z1],[x0,y0,z0],0x706d69,
              {texture:masonryMaterial, uv:[[0,0],[x1/6.5,z1/6.5],[x0/6.5,z0/6.5]]});
          } else {
            quad([x0,y0,z0],[x1,y0,z1],[x1,top,z1],[x0,top,z0],tint(k%2 ? p.walls.east : p.walls.north,lit));
            tri([0,y0,0],[x1,y0,z1],[x0,y0,z0],tint(p.floor,.6));
          }
          if (bowl) {
            // Expose the round crown right where the transition meets the deck.
            const radius = .085, crest = BOWL_LIP + radius * .55;
            const ringPoint = (side, angle) => {
              const [x,z] = rim(side, crest + radius * Math.cos(angle));
              return [x, top - .012 + radius * Math.sin(angle), z];
            };
            for (let j = 0; j < 8; j++) {
              const a = j*Math.PI/8, b = (j+1)*Math.PI/8;
              // Sky on the crown, reflected stone on the lower shoulders.
              const gray = .20 + .74*Math.sin((a+b)/2)**1.6;
              quad(ringPoint(k,a), ringPoint(k+1,a), ringPoint(k+1,b), ringPoint(k,b),
                tint(0xe4f1ff, gray), { texture: MATERIAL.metal, uv: [[k/4,j/8],[(k+1)/4,j/8],[(k+1)/4,(j+1)/8],[k/4,(j+1)/8]] });
            }
          } else {
            const [a0,c0]=rim(k,W-.16),[a1,c1]=rim(k+1,W-.16);
            quad([a0,.012,c0],[x0,.012,z0],[x1,.012,z1],[a1,.012,c1],p.dot);
          }
        }
        else box(0, -0.06 - PLATFORM_DEPTH / 2, 0, 2 * W, PLATFORM_DEPTH, 2 * W, p.floor, p.walls.east, p.walls.north);
        // 🪜 The fire escape (world.mjs roofBoxes): the landing as a dark grating all round, a rail of posts and one bar along its outer side, and on the east and west sides the steps back up.
        if (!PLAIN_ROOF) {
          const out = W + ESCAPE_WIDE, top = -ESCAPE_DROP, iron = 0x3a3f4d, dark = 0x262a35, rail = 0x8b90a0;
          for (const [x, z, w, d] of [[(W + out) / 2, 0, ESCAPE_WIDE, 2 * out], [-(W + out) / 2, 0, ESCAPE_WIDE, 2 * out], [0, (W + out) / 2, 2 * W, ESCAPE_WIDE], [0, -(W + out) / 2, 2 * W, ESCAPE_WIDE]])
            box(x, top - 0.1, z, w, 0.2, d, iron, dark, dark);
          const gate = annexOf(W).gate; // 🌉 (the east rail is open there: the annex's stairs go down from it)
          for (const [x, z, w, d] of [[out - 0.05, (-out + gate.z0) / 2, 0.06, gate.z0 + out], [out - 0.05, (gate.z1 + out) / 2, 0.06, out - gate.z1], [-out + 0.05, 0, 0.06, 2 * out], [0, out - 0.05, 2 * out, 0.06], [0, -out + 0.05, 2 * out, 0.06]])
            box(x, top + ESCAPE_RAIL, z, w, 0.06, d, rail, rail, rail);
          for (let n = -out; n <= out + 0.01; n += 2.6) for (const [x, z] of [[out - 0.05, n], [-out + 0.05, n], [n, out - 0.05], [n, -out + 0.05]])
            if (!(x > 0 && Math.abs(x - (out - 0.05)) < 0.01 && z > gate.z0 - 0.1 && z < gate.z1 + 0.1)) box(x, top + ESCAPE_RAIL / 2, z, 0.06, ESCAPE_RAIL, 0.06, rail, rail, rail);
          for (const z of [gate.z0, gate.z1]) box(out - 0.05, top + ESCAPE_RAIL / 2, z, 0.08, ESCAPE_RAIL, 0.08, 0xffe066, 0xffe066, 0xffe066); // (the gate's two posts, yellow: here)
          const rise = ESCAPE_DROP / ESCAPE_STEPS;
          for (const side of [1, -1]) for (let k = 0; k < ESCAPE_STEPS; k++)
            box(side * (W + 0.65), top + ((k + 1) * rise) / 2, side * (-2 + (k + 0.5) * ESCAPE_RUN), 1.3, (k + 1) * rise, ESCAPE_RUN, k % 2 ? 0x4a5061 : iron, dark, dark);
        }
        if (!tower || PLAIN_ROOF) return;
        // 🏢 The office under the roof (world.mjs roofBoxes): a carpet, four pale walls with a band of window in each and a door in the south one, strip lights on the ceiling, a few desks. Its north wall carries the AC prompt (ac-window.mjs).
        {
          const floor = -ESCAPE_DROP, roofUnder = -PLATFORM_DEPTH, tall = roofUnder - floor, mid = floor + tall / 2, t = OFFICE_WALL, wallInk = 0xd9d4c7, shade = 0xb9b4a8;
          box(0, floor - 0.1, 0, 2 * W, 0.2, 2 * W, 0x4b5a6b, 0x3c4856, 0x3c4856); // the carpet
          box(0, roofUnder - 0.02, 0, 2 * W - 2 * t, 0.04, 2 * W - 2 * t, 0xe9e6dd, 0xe9e6dd, 0xe9e6dd); // the ceiling
          for (let x = -W + 2; x < W; x += 4) box(x, roofUnder - 0.06, 0, 0.5, 0.04, 2 * W - 3, 0xfff6d8, 0xfff6d8, 0xfff6d8); // strip lights
          const wallRun = (cx, cz, w, d) => {
            // (A wall is three courses: sill, a band of glass, and the head over it.)
            box(cx, floor + 0.45, cz, w, 0.9, d, wallInk, shade, shade);
            box(cx, floor + 1.35, cz, w, 0.9, d, 0x7fb6d6, 0x6aa0c0, 0x6aa0c0);
            box(cx, roofUnder - (tall - 1.8) / 2, cz, w, tall - 1.8, d, wallInk, shade, shade);
          };
          wallRun(0, W - t / 2, 2 * W, t); wallRun(W - t / 2, 0, t, 2 * W - 2 * t); wallRun(-W + t / 2, 0, t, 2 * W - 2 * t);
          const side = W - OFFICE_DOOR;
          wallRun(-(OFFICE_DOOR + side / 2), -W + t / 2, side, t); wallRun(OFFICE_DOOR + side / 2, -W + t / 2, side, t);
          box(0, roofUnder - 0.15, -W + t / 2, 2 * OFFICE_DOOR, 0.3, t, shade, shade, shade); // the door's head
          for (const [x, z] of [[-4.5, -2], [4.5, -2], [-4.5, 2.5], [4.5, 2.5]]) {
            box(x, floor + 0.72, z, 1.6, 0.06, 0.8, 0xc9a27a, 0xa9855f, 0xa9855f); // a desk top
            for (const [dx, dz] of [[-0.74, -0.34], [0.74, -0.34], [-0.74, 0.34], [0.74, 0.34]]) box(x + dx, floor + 0.36, z + dz, 0.06, 0.72, 0.06, 0x5a5f70, 0x5a5f70, 0x5a5f70);
            box(x, floor + 0.98, z + 0.2, 0.5, 0.34, 0.05, 0x10131c, 0x10131c, 0x10131c); // its screen
          }
          box(0, mid + 0.05, W - t - 0.06, 3.2, 2.0, 0.06, 0x2a2d3a, 0x22252f, 0x2a2d3a); // the board behind the prompt
        }
        return;
      }
      box(0, h / 2, -W - t / 2, outside, h, t, p.walls.south, p.wallSide, p.walls.south);
      box(0, h / 2, W + t / 2, outside, h, t, p.walls.north, p.wallSide, p.walls.north);
      // A box colours its x faces second and its z faces third: the long
      // walls show their z face, the end walls their x face.
      box(-W - t / 2, h / 2, 0, t, h, inside, p.walls.west, p.walls.west, p.wallSide);
      box(W + t / 2, h / 2, 0, t, h, inside, p.walls.east, p.walls.east, p.wallSide);
      // No ceiling (2026-11-03): the sky shows over the walls.
    });
  // Sky: rings of colour around the viewer, deep overhead to a glow at the
  // horizon, drawn at the eye so it never comes closer.
  const buildSky = (p) =>
    model(({ quad }) => {
      const r = 600, n = 32;
      for (const [a, b, c] of p.bands)
        for (let k = 0; k < n; k++) {
          const t0 = (k / n) * Math.PI * 2, t1 = ((k + 1) / n) * Math.PI * 2;
          const q = (t, e) => [Math.cos(t) * r * Math.cos(e), r * Math.sin(e), Math.sin(t) * r * Math.cos(e)];
          quad(q(t0, a), q(t1, a), q(t1, b), q(t0, b), c);
        }
    });
  const WALL_TEXTURE = 192; // 🖼️ a KidLisp wall's texture, pixels a side
  // 🛗 The annex's lift car, about the middle of its pad's top.
  let liftCarKept = null;
  const liftCar = (w, d) => (liftCarKept ||= model(({ box }) => {
    const frame = 0x8fa3b8, dark = 0x1d2230;
    box(0, -0.1, 0, w, 0.2, d, 0x596074, 0x3a3f4d, 0x3a3f4d); // the pad
    for (const x of [-w / 2 + 0.08, w / 2 - 0.08]) for (const z of [-d / 2 + 0.08, d / 2 - 0.08]) box(x, 1.15, z, 0.08, 2.3, 0.08, frame, frame, frame);
    box(0, 2.34, 0, w, 0.08, d, frame, 0x6f8196, 0x6f8196); // its lid
    box(w / 2 - 0.1, 1.5, 0, 0.06, 1.1, d - 0.5, dark, dark, dark); // the screen's own dark, on the far side from the door
    box(w / 2 - 0.1, 0.5, 0, 0.04, 1, d - 0.3, 0xbfe6ff, 0xbfe6ff, 0xbfe6ff); // a rail under it
  }));
  let magazine = 0, magazineOf = null; // 🔫 the most rounds the gun in hand has been seen to hold (its magazine), and which gun that was
  // 🪐 The planets hung over home (orbits.mjs HUNG): real balls where they
  // are, lit from the side the day's light is on. One is made again only
  // when that light has turned a couple of degrees.
  const hungBalls = new Map();
  function hungBall(b, L) {
    const key = L ? [L.x, L.y, L.z].map((n) => Math.round(n * 30)).join() : 'unlit', kept = hungBalls.get(b.id);
    if (kept?.key === key) return kept.model;
    const RINGS = 16, SEGMENTS = 28;
    const made = model(({ quad }) => {
      const at = (i, j) => { const e = (i / RINGS - 0.5) * Math.PI, t = (j / SEGMENTS) * 2 * Math.PI; return [Math.cos(e) * Math.cos(t), Math.sin(e), Math.cos(e) * Math.sin(t)]; };
      const ink = (n) => { if (!L) return b.ink; const lit = n[0] * L.x + n[1] * L.y + n[2] * L.z; return lit > 0 ? blendInk(b.dark, b.ink, Math.min(1, 0.35 + 0.65 * lit)) : blendInk(b.dark, b.ink, 0.12); };
      for (let i = 0; i < RINGS; i++)
        for (let j = 0; j < SEGMENTS; j++) {
          const p = [at(i, j), at(i + 1, j), at(i + 1, j + 1), at(i, j + 1)];
          quad(...p, p.map(ink));
        }
    });
    hungBalls.set(b.id, { key, model: made });
    return made;
  }
  // Where each is drawn this frame, and how far that is from where it is.
  // The land is wrapped round a ball under the eye (project.mjs), which
  // spreads whatever is high over it; a planet is drawn whole instead, at
  // the place the wrapping gives its middle. Come near one, it eases to
  // where it truly is, so that standing on it the feet are on it; and what
  // stands on it (within `hold` of its middle) is drawn with it.
  let hungNow = [];
  const oceans = [];
  let washMesh, washFire, washFrame, washShaded, dryCycle;
  const washKeep = {}, clockKeep = {}, chartKeep = {}, chartBackKeep = {}; // 🧊 (paint.mjs `keep`: these three are made every frame and drawn in it. A film holds its frames, so it takes new ones.)
  const lensSpray = sprayLens();
  // Resolve the score layout and the paint functions together. A module's
  // own static imports still point to the page's original import map.
  let cards = initialScroll, schemeText = initialLines, scoreBoard = initialBoard;
  let ballEffects = initialEffects, chatLabels = initialLabels;
  let historyLayout = scrollbackLayout(chatLabels.chatLayout);
  let lensWater = new LensWater();
  let drawMarquee = initialMarquee;
  let diveBasin = null, diveCliff = null; // 🤿
  let trailArt = null, goldChain = null;
  let fungusGround = null; // ✏️
  let jungleGround = null, holeShut = null, holeOpen = null, wallDoorway = null, wallLeaves = null; // 🌴
  // ✨ The glass by the mat, broken (glass.mjs): its shards on the court, and when they were last moved on.
  let glassShards = [], glassShardsAt = 0;
  // ✏️ What is aimed at or locked on to is ringed by the lens, as a loose weapon is: a stencil's line round what is seen of it (lens-host.mjs), in the crosshair's cyan. `targetRinged`: something was, this frame. (2026-12-12, @jeffrey: "targets shoudl alway be outlines stencil outlined i think".)
  let targetRinged = false;
  // The room follows the clock: rebuilt when the hour crosses into day or night.
  let paletteName = null, arena, skyModel, sky;
  const arenas = new Map(); // a plain room's walls and floor, by palette and half-width
  const fieldMeshes = new Map();
  let pumpMeshes;
  const fieldMesh = (field, far=false) => {
    const key = field.key + (far ? ':far' : '');
    if (!fieldMeshes.has(key)) fieldMeshes.set(key,fieldModel(field,far));
    return fieldMeshes.get(key);
  };
  // 🌍 Per-block models, kept by block id ('here' is the one underfoot) and
  // rebuilt only when what they show changes.
  const grounds = new Map(), tileSets = new Map();
  // A block's ground: the plaza's floor or a residential block's grass and
  // lanes. A side with an open neighbour is left open; the world's edge gets
  // the plaza's wall or the park's hedge.
  const drawPool = poolView();
  const cellar = model(({ box, text }) => {
    poolFloor({box});
    for (const b of [...treads, ...cellarWalls, ...ceiling]) {
      box((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2,
        b.xMax - b.xMin, b.yMax - b.yMin - (b.ceiling ? 0.03 : 0), b.zMax - b.zMin, b.ink, tint(b.ink, 0.74), b.ink);
    }
    for (const x of [7.76]) for (const z of [-5, 0, 5])
      box(x, 2.4, z, 0.08, 0.14, 2.4, 0xffce81, 0xffb56a, 0xffce81);
    text('B1', 0, 2.4, -7.74, 0.14, 0xffce81);
    const signX = STAIR.left - 0.12;
    box(signX, DEPTH + 0.64, STAIR.lip, 0.66, 0.48, 0.09, 0x223448, 0x223448, 0x536476);
    text('B1', signX, DEPTH + 0.78, STAIR.lip - 0.055, 0.044, 0xffce81);
    for (const step of treads.slice(0, STAIR.steps))
      box((STAIR.left + STAIR.right) / 2, step.yMax - 0.025, step.zMax, STAIR.right - STAIR.left, 0.05, 0.025, 0xd8ae7c, 0xd8ae7c, 0xd8ae7c);
  });
  function groundFor(id, neighbours, plaza, field = null) {
    const W = TOWER_HALF; // the plaza is the tower's ground floor
    const key = JSON.stringify([neighbours, !!plaza, paletteName, field, W]);
    const kept = grounds.get(id);
    if (kept?.key === key) return kept.model;
    const p = PALETTES[paletteName], open = neighbours || {};
    const made = model(({ quad, box }) => {
      if (plaza) {
        quad([-W, 0, -W], [-W, 0, W], [W, 0, W], [W, 0, -W], p.floor);
        for (let x = -W + 2; x < W; x += 2)
          for (let z = -W + 2; z < W; z += 2)
            if (!(x >= STAIR.left && x <= STAIR.right && z >= STAIR.landing && z <= STAIR.end)) box(x, 0.014, z, 0.08, 0.008, 0.08, p.dot, p.dot, p.dot);
        const h = ROOM_HEIGHT, t = 0.3, outside = 2 * W + 2 * t, inside = 2 * W;
        if (!open.south) box(0, h / 2, -W - t / 2, outside, h, t, p.walls.south, p.wallSide, p.walls.south);
        if (!open.north) box(0, h / 2, W + t / 2, outside, h, t, p.walls.north, p.wallSide, p.walls.north);
        if (!open.west) box(-W - t / 2, h / 2, 0, t, h, inside, p.walls.west, p.walls.west, p.wallSide);
        if (!open.east) box(W + t / 2, h / 2, 0, t, h, inside, p.walls.east, p.walls.east, p.wallSide);
        return;
      }
      const day = paletteName === 'day';
      const grass = day ? 0xb9d7ac : 0x243d36;
      const path = day ? 0xe5decb : 0x5a6664;
      quad([-8, 0, -8], [-8, 0, 8], [8, 0, 8], [8, 0, -8], grass);
      if (field) {
        // 🌳 The tower's grounds: open grass, and south of the door the
        // promenade (park.mjs): a reflecting pool between two rose beds.
        const inks = day
          ? { paving: 0xefe7da, stone: 0xdcd6c8, water: 0x8fc7e0, soil: 0x6b4a3a, leaf: 0x4f9a5b, post: 0x8f98ac, lamp: 0xffe9a8, cushion: 0xff7ac8,
              rose0: 0xff5c8a, rose1: 0xe63462, rose2: 0xff86b5, rose3: 0xffd1dc }
          : { paving: 0x3a3644, stone: 0x4a4e5c, water: 0x1b2c4a, soil: 0x2e2422, leaf: 0x244a38, post: 0x59607a, lamp: 0xffe9a8, cushion: 0x8a3a6c,
              rose0: 0xb8405f, rose1: 0x9c2444, rose2: 0xb86080, rose3: 0xc09aa4 };
        const laid = promenade(field);
        if (laid) {
          for (const f of laid.flats) quad([f.x0, f.y, f.z0], [f.x0, f.y, f.z1], [f.x1, f.y, f.z1], [f.x1, f.y, f.z0], inks[f.ink]);
          for (const s of laid.solids) box(s.x, s.y, s.z, s.w, s.h, s.d, inks[s.ink], tint(inks[s.ink], 0.8), inks[s.ink]);
        } else {
          // A field beside the tower: two trees, set by where the field lies.
          const wood = day ? 0xc9a37a : 0x6b5440, leaf2 = day ? 0x8cc97f : 0x3b6e52;
          for (const [x, z] of [[3.5 * Math.sign(field.i || 1), -3 + field.j], [-4 + field.i, 4.5 * Math.sign(field.j || -1)]]) {
            box(x, 1.15, z, 0.3, 2.3, 0.3, wood, tint(wood, 0.8), wood); // (its top a little way into the leaves: level with their underside, the two fought for the pixel)
            box(x, 3, z, 2.2, 1.6, 2.2, inks.leaf, tint(inks.leaf, 0.82), leaf2);
          }
        }
      } else {
        quad([-1, 0.006, -8], [-1, 0.006, 8], [1, 0.006, 8], [1, 0.006, -8], path);
        quad([-8, 0.007, -1], [-8, 0.007, 1], [8, 0.007, 1], [8, 0.007, -1], path);
      }
      for (const edge of ['east', 'west', 'north', 'south']) {
        if (open[edge]) continue;
        const across = edge === 'north' || edge === 'south';
        const side = edge === 'east' || edge === 'north' ? 1 : -1;
        box(across ? 0 : side * 8, 0.3, across ? side * 8 : 0, across ? 16 : 0.2, 0.6, across ? 0.2 : 16, 0x47765d);
      }
    });
    grounds.set(id, { key, model: made });
    return made;
  }
  // 🛗 The elevator car against the north edge of the plaza and of every
  // floor: a glass box (posts, a sill, a roof) with its door to the south and
  // the world behind its back. It wears no sign: the pad inside tells the floor.
  let carSet = null;
  function carFor(tower) {
    const key = paletteName;
    if (carSet?.key === key) return carSet.model;
    const day = paletteName === 'day';
    const frame = day ? 0x8f98ac : 0x59607a, sill = day ? 0xdfe3ee : 0x3d4357, pad = day ? 0xffd9ec : 0x5a2244;
    const made = model(({ box }) => {
      // The car's solids (elevator.mjs): a floor, a roof, glass on three
      // sides, a post at each corner and a rail over the door, none of
      // them sharing volume with another.
      const inks = {
        pad: [pad, frame, pad], roof: [sill, frame, sill], sill: [sill, frame, sill],
        frame: [frame, frame, frame],
      };
      for (const s of carSolids()) box(s.x, s.y, s.z, s.w, s.h, s.d, ...inks[s.ink]);
      // Reflections mark the three glazed panes of the car.
      const glint = day ? 0xacdce5 : 0x608b9b;
      for (const side of [-1, 1]) for (let i = 0; i < 4; i++) {
        box(side * (CAR + CAR_WALL / 2), 1.85 + i * 0.09, CAR_Z + 0.55 - i * 0.12, 0.03, 0.07, 0.16, glint);
        box(side * 0.8 + i * 0.08, 1.85 + i * 0.09, CAR_Z + CAR + CAR_WALL / 2, 0.13, 0.07, 0.03, glint);
      }
    });
    carSet = { key, model: made };
    return made;
  }
  // 📟 The screen inside the car, over the door: the floor passing now, whose
  // it is, and where the car is going. Built facing -z; drawn turned round.
  let carScreen = null;
  function carScreenFor(screen) {
    const key = JSON.stringify(screen);
    if (carScreen?.key === key) return carScreen.model;
    const made = model(({ box, text }) => {
      // A bezel plate with the dark screen proud of it: no two faces share a plane.
      const inks = { bezel: 0x59607a, screen: 0x1d2536 };
      for (const s of carScreenSolids()) box(s.x, s.y, s.z, s.w, s.h, s.d, inks[s.ink], inks[s.ink], inks[s.ink]);
      const fit = (label, width, most) => Math.min(most, width / Math.max(1, label.length * 6));
      const line = (label, x, top, width, most, color) => {
        const unit = fit(label, width, most);
        text(label, x + unit, top - 2 * unit, -0.003, unit, 0x000000);
        text(label, x, top - unit, -0.006, unit, color);
      };
      // The number large on the left; the name and the trip beside it.
      line(screen.number, -0.85, 2.93, 0.9, 0.06, screen.moving ? 0xf4f1ea : 0xff3296);
      if (screen.handle) line(screen.handle, 0.45, 2.9, 1.6, 0.03, 0x9be7a0);
      if (screen.note) line(screen.note, 0.45, 2.55, 1.6, 0.022, 0x9aa3b5);
    });
    carScreen = { key, model: made };
    return made;
  }
  // 🏢 The tower itself, in pieces drawn at their real heights: a storey's
  // glass edge (a sill and mullions, open where the car runs), a storey's
  // slab, its four corner columns, and the legs that carry it over the plaza.
  let towerSet = null;
  function towerParts() {
    if (towerSet?.key === paletteName) return towerSet;
    const day = paletteName === 'day', p = PALETTES[paletteName];
    const slab = day ? 0xd9dde8 : 0x30354a, edge = day ? 0xb9c0d2 : 0x232738, under = day ? 0xc9cedb : 0x262a3c;
    const post = day ? 0x9aa3b5 : 0x4b526b, sill = day ? 0xe9edf5 : 0x3a4056, column = day ? 0xaab2c6 : 0x3f455c;
    const W = TOWER_HALF, E = LEG.at;
    // The shaft: the bay of every floor the car passes through, left open.
    const S = SLAB, bayX = CAR + CAR_WALL + 0.25, bayZ = CAR_Z - CAR - CAR_WALL - 0.05;
    // A floor-sized sheet at height y with the shaft cut out of it, as three pieces.
    const sheet = (piece) => {
      piece(-S, S, -S, bayZ);
      piece(-S, -bayX, bayZ, S);
      piece(bayX, S, bayZ, S);
    };
    const slabModel = model(({ box }) =>
      sheet((x0, x1, z0, z1) => box((x0 + x1) / 2, -0.21, (z0 + z1) / 2, x1 - x0, 0.4, z1 - z0, edge, edge, slab)));
    // Columns for one storey and, to save drawing, for ten at once.
    const columns = (storeys) => model(({ box }) => {
      for (const x of [-E, E]) for (const z of [-E, E])
        box(x, (storeys * STOREY) / 2 - 0.4, z, 0.5, storeys * STOREY, 0.5, column, column, column);
    });
    const glass = model(({ box }) => {
      const run = (along, at, from, to) => {
        const mid = (from + to) / 2, len = to - from;
        const b = (y, h, w, color) => along === 'x'
          ? box(mid, y, at, len, h, w, color, color, color)
          : box(at, y, mid, w, h, len, color, color, color);
        b(0.5, 1, 0.12, sill); // the sill, to the hip
        b(1.04, 0.08, 0.2, post); // its rail
        b(STOREY - 0.5, 0.2, 0.12, post); // the head, under the next slab
        for (let s = from + 4; s < to - 0.5; s += 4)
          along === 'x' ? box(s, STOREY / 2 - 0.2, at, 0.1, STOREY - 0.4, 0.1, post, post, post)
            : box(at, STOREY / 2 - 0.2, s, 0.1, STOREY - 0.4, 0.1, post, post, post);
      };
      run('x', -E, -W, W);
      run('z', -E, -W, W);
      run('z', E, -W, W);
      // North, either side of the shaft: the car's glass back is the window there.
      run('x', E, -W, -CAR - 0.3);
      run('x', E, CAR + 0.3, W);
    });
    // Two rails the car runs on, a storey tall.
    const rails = model(({ box }) => {
      for (const x of [-CAR - 0.3, CAR + 0.3]) box(x, STOREY / 2 - 0.2, E, 0.14, STOREY, 0.14, post, post, post);
    });
    const legs = model(({ box }) => {
      for (const x of [-E, E]) for (const z of [-E, E]) box(x, ATRIUM / 2 - 0.2, z, LEG.wide, ATRIUM - 0.4, LEG.wide, column, column, column);
      for (const x of [-CAR - 0.3, CAR + 0.3]) box(x, ATRIUM / 2, E, 0.14, ATRIUM, 0.14, post, post, post);
    });
    // The floor you stand on: the room's own floor and dots, no walls.
    // (`roofed`: under the floor above. The roof's deck is the same floor under the sky.)
    const floorOf = (roofed) => model(({ quad, box }) => {
      const cut = (x0, x1, z0, z1) => [Math.max(-W, x0), Math.min(W, x1), Math.max(-W, z0), Math.min(W, z1)];
      sheet((...r) => { const [a, b, c, d] = cut(...r); quad([a, 0, c], [a, 0, d], [b, 0, d], [b, 0, c], p.floor); });
      for (let x = -W + 2; x < W; x += 2)
        for (let z = -W + 2; z < W; z += 2)
          if (!(Math.abs(x) < bayX && z > bayZ)) box(x, 0.014, z, 0.08, 0.008, 0.08, p.dot, p.dot, p.dot);
      // The underside of the floor above is this floor's ceiling.
      const top = STOREY - 0.42;
      if (roofed) sheet((...r) => { const [a, b, c, d] = cut(...r); quad([a, top, c], [b, top, c], [b, top, d], [a, top, d], under); });
    });
    const floor = floorOf(true), deck = floorOf(false);
    // 🏙️ What stands on the roof (elevator.mjs roofSolids): the parapet round its edge and the curbs beside the car.
    const parapet = model(({ box }) => {
      const inks = { sill: [sill, edge, sill], frame: [post, post, post] };
      for (const s of roofSolids()) box(s.x, s.y, s.z, s.w, s.h, s.d, ...inks[s.ink]);
    });
    // The land around the plaza and its blocks, out to the horizon: four
    // fields around the middle 48 m, which the blocks themselves fill.
    const grass = day ? 0xb9d7ac : 0x243d36;
    // (planet.mjs landTiles: rings of squares, each three times the last, far
    // past where a drone may fly; the hole a little under the blocks' edge.
    // Each tile is a fan about its middle, to every point round its edge.)
    const LAND_REACH = 9000;
    const tiled = (tri, tiles, y, ink) => {
      for (const t of tiles) {
        const mid = [(t.x0 + t.x1) / 2, y, (t.z0 + t.z1) / 2], n = t.points.length;
        for (let k = 0; k < n; k++) tri(mid, [t.points[k][0], y, t.points[k][1]], [t.points[(k + 1) % n][0], y, t.points[(k + 1) % n][1]], ink(t));
      }
    };
    const land = model(({ tri }) => tiled(tri, landTiles(47, LAND_REACH), -0.02, () => grass));
    // 🫧 The land from underneath, for an eye inside the hollow planet: a
    // bubble's skin in two pale tints, each ring's squares cut in nine, seen
    // through (drawn below) so the tower and the sky show beyond it.
    const earth = day ? [0xcfeaff, 0xb4dcf8] : [0x4a6a9c, 0x3c5a8a];
    const dome = model(({ tri }) => tiled(tri, landTiles(47, LAND_REACH, 3), -0.5, (t) => earth[t.odd]));
    const lawn = model(({ quad }) => quad([-8, -0.02, -8], [-8, -0.02, 8], [8, -0.02, 8], [8, -0.02, -8], grass));
    towerSet = { key: paletteName, slabModel, columns1: columns(1), columns10: columns(10), glass, rails, legs, floor, deck, parapet, land, dome, lawn };
    return towerSet;
  }
  // 🚪 Automatic doors: two glass leaves that slide apart when someone comes
  // near. `width` is one leaf's; the entrance's are DOOR wide, the car's CAR.
  const leaves = new Map();
  function leafFor(width, height) {
    const key = `${width}:${height}:${paletteName}`;
    if (leaves.has(key)) return leaves.get(key);
    const post = paletteName === 'day' ? 0x8f98ac : 0x59607a, pane = paletteName === 'day' ? 0xdfeaf6 : 0x2c3550;
    const made = model(({ box }) => {
      const t = 0.07;
      box(0, t / 2, 0, width, t, t, post, post, post);
      box(0, height - t / 2, 0, width, t, t, post, post, post);
      for (const x of [-width / 2 + t / 2, width / 2 - t / 2]) box(x, height / 2, 0, t, height, t, post, post, post);
      box(0, height * 0.42, 0, width, 0.05, 0.05, post, post, post); // the push rail
      box(0, 0.22, 0, width - 2 * t, 0.3, 0.03, pane, pane, pane); // a kick plate, so the glass reads
    });
    leaves.set(key, made);
    return made;
  }
  // How open each door is, 0 shut … 1 open, eased frame to frame.
  const doorAt = { entrance: 0, car: 0 };
  let doorTime = performance.now();
  // 🚪 The lobby: a glass hall the height of the tower's legs, across the
  // north half of the plaza. A canopy and the tower's name over the entrance;
  // inside, a pale floor and benches.
  let lobbySet = null;
  function lobbyFor() {
    const key = paletteName;
    if (lobbySet?.key === key) return lobbySet.model;
    const day = paletteName === 'day';
    const post = day ? 0x8f98ac : 0x59607a, sill = day ? 0xe9edf5 : 0x3a4056, stone = day ? 0xf3eee6 : 0x34313f;
    const dark = 0x171d26, wood = day ? 0xc9a37a : 0x6b5440, cushion = 0xff7ac8;
    const made = model(({ quad, box, text, handleText }) => {
      const f = LOBBY_FRONT, H = ATRIUM - 0.4, W = TOWER_HALF;
      // The hall's own floor, clear of the car's bay.
      quad([-W, 0.011, f], [-W, 0.011, W], [W, 0.011, W], [W, 0.011, f], stone);
      // The front: a sill and glass to the first floor, open at the entrance.
      for (const [a, b] of [[-W, -DOOR], [DOOR, W]]) {
        box((a + b) / 2, 0.25, f, b - a, 0.5, 0.2, sill, post, sill);
        for (const y of [3.2, 6.2, 9.2]) box((a + b) / 2, y, f, b - a, 0.12, 0.12, post, post, post);
        for (let x = a; x <= b + 0.01; x += (b - a) / 3) box(x, (H + 0.5) / 2, f, 0.12, H - 0.5, 0.12, post, post, post); // standing on the sill
      }
      box(0, H - 0.1, f, 2 * W, 0.2, 0.14, post, post, post);
      // The entrance: a frame, glass over it, and a canopy out over the plaza.
      box(0, DOOR_HEIGHT + 0.08, f, 2 * DOOR + 0.24, 0.16, 0.22, post, post, post);
      for (const y of [6.2, 9.2]) box(0, y, f, 2 * DOOR, 0.12, 0.12, post, post, post);
      box(0, 3.25, f - 0.9, 6.4, 0.16, 2, sill, post, sill);
      const fit = (label, width, most) => Math.min(most, width / Math.max(1, label.length * 6));
      // Sign text with a hard shadow one pixel down and across, just behind it.
      const inked = (label, x, y, z, unit, color) => {
        text(label, x + unit, y - unit, z + 0.004, unit, 0x000000);
        text(label, x, y, z, unit, color);
      };
      const line = (label, x, top, z, width, most, color) => {
        const unit = fit(label, width, most);
        inked(label, x, top - unit, z, unit, color);
      };
      // (No name over the door: the tower is its own sign.)
      // The two ends, glass like the front.
      for (const x of [-W + 0.05, W - 0.05]) {
        box(x, 0.25, (f + W) / 2, 0.2, 0.5, W - f, sill, sill, post);
        for (const y of [3.2, 6.2, 9.2]) box(x, y, (f + W) / 2, 0.12, 0.12, W - f, post, post, post);
        for (let z = f; z <= W + 0.01; z += (W - f) / 3) box(x, (H + 0.5) / 2, z, 0.12, H - 0.5, 0.12, post, post, post); // standing on the sill
      }
      // Inside: two benches and a runner from the door to the car. (No desk and no board: the walls are for screens.)
      for (const z of [3, 6]) {
        box(5.6, 0.22, z, 0.7, 0.44, 1.9, post, post, post);
        box(5.6, 0.48, z, 0.74, 0.1, 1.94, cushion, cushion, cushion);
      }
      quad([-1.3, 0.016, f + 0.1], [-1.3, 0.016, CAR_Z - CAR - 0.3], [1.3, 0.016, CAR_Z - CAR - 0.3], [1.3, 0.016, f + 0.1], day ? 0xffd9ec : 0x5a2244);
      // 🌳 The courtyard, on the plaza's side of the glass: a paved walk to
      // the door, a cross walk, two planters with trees, lamps, benches.
      const paving = day ? 0xefe7da : 0x3a3644, leaf = day ? 0x6fb26a : 0x2f5a44, leaf2 = day ? 0x8cc97f : 0x3b6e52;
      quad([-DOOR, 0.008, -W], [-DOOR, 0.008, f], [DOOR, 0.008, f], [DOOR, 0.008, -W], paving);
      quad([-W, 0.008, -1.2], [-W, 0.008, 0.2], [-DOOR, 0.008, 0.2], [-DOOR, 0.008, -1.2], paving);
      quad([DOOR, 0.008, -1.2], [DOOR, 0.008, 0.2], [W, 0.008, 0.2], [W, 0.008, -1.2], paving);
      for (const p of PLANTERS) {
        box(p.x, 0.275, p.z, PLANTER, 0.55, PLANTER, sill, post, leaf);
        box(p.x, 1.5, p.z, 0.28, 1.9, 0.28, wood, tint(wood, 0.8), wood);
        box(p.x, 3.1, p.z, 1.9, 1.5, 1.9, leaf, tint(leaf, 0.82), leaf2);
        box(p.x + 0.25, 4.1, p.z - 0.2, 1.2, 0.9, 1.2, leaf2, leaf, leaf2);
      }
      for (const x of [-2.3, 2.3])
        for (const z of [-2.2, -6.2]) {
          box(x, 1.4, z, 0.1, 2.8, 0.1, post, post, post);
          box(x, 2.9, z, 0.34, 0.34, 0.34, 0xffe9a8, 0xffd27a, 0xffe9a8);
        }
      for (const x of [-3.6, 3.6]) {
        box(x, 0.22, -6.4, 1.9, 0.44, 0.7, post, post, post);
        box(x, 0.48, -6.4, 1.94, 0.1, 0.74, cushion, cushion, cushion);
      }
    });
    lobbySet = { key, model: made };
    return made;
  }
  // Draw the tower standing at (ox, oy, oz), `top` floors tall, as seen from
  // a height: full storeys near the eye, slabs further off, columns to the
  // limit of sight. `stood` is what must be drawn under whoever is seen on
  // it (elevator.mjs standsOn), and `own` the height of this room's own car
  // (null where the room has none).
  function drawTower(top, ox, oy, oz, eyeY, zoom, stood = null, own = null) {
    const t = towerParts();
    if (!top) return;
    draw(t.legs, ox, oy, oz);
    const near = 9 * zoom, mid = 70 * zoom, sight = 2300;
    // (Counted in storeys, n: one for every floor in the full tower, a few
    // while it is short. elevator.mjs SHORT.)
    top = storeyOf(top);
    const at = Math.max(1, Math.min(top, storeyAt(eyeY - oy) || 1));
    const lo = Math.max(1, storeyAt(eyeY - oy - sight) || 1), hi = Math.min(top, Math.max(1, storeyAt(eyeY - oy + sight)));
    for (let n = lo; n <= hi; ) {
      const y = oy + heightOf(n);
      if (n + 9 <= hi && (n > at + mid || n + 9 < at - mid)) { draw(t.columns10, ox, y, oz); n += 10; continue; }
      draw(t.columns1, ox, y, oz);
      if (Math.abs(n - at) <= mid) draw(t.slabModel, ox, y, oz);
      if (Math.abs(n - at) <= near) { draw(t.glass, ox, y, oz); draw(t.rails, ox, y, oz); }
      n++;
    }
    if (hi === top) { // the roof, and its parapet
      draw(t.slabModel, ox, oy + heightOf(top + 1), oz);
      draw(t.parapet, ox, oy + heightOf(top + 1), oz);
    }
    if (!stood) return;
    // 🧍 Nobody stands on air: a storey someone is seen on has its slab,
    // however far off it is, and whoever stands in the shaft (where every
    // slab is open) has a car under them. This room's own car is drawn with
    // the room, so not again where it stands.
    for (const n of stood.slabs)
      if (n <= top + 1 && !(n >= lo && n <= hi && Math.abs(n - at) <= mid) && !(n === top + 1 && hi === top)) draw(t.slabModel, ox, oy + heightOf(n), oz);
    for (const n of stood.cars) {
      const y = oy + heightOf(n);
      if (n <= top + 1 && !(own !== null && !ox && !oz && Math.abs(y - own) < CAR_HEIGHT)) draw(carFor(), ox, y, oz);
    }
  }
  // 🍄 botbop's ledges: slabs lit on top, rebuilt with the palette.
  // 🤖 A drone: a squat grey box on a tread, one cyan eye, a pink aerial.
  let scoreShown = 0, scoreAt = 0; // the headline score and when it last rose
  let chainShown = false, bankPoints = 0, bankAt = 0;
  let droneMesh = null;
  const droneModel = () =>
    (droneMesh ||= model(({ box }) => {
      box(0, 0.09, 0, 0.62, 0.18, 0.52, 0x2c3038, 0x23262d, 0x23262d);
      box(0, 0.48, 0, 0.7, 0.6, 0.6, 0xa9b2c4, 0x7d869a, 0x8f98ac);
      box(0, 0.93, 0, 0.5, 0.3, 0.5, 0xc4ccdb, 0x8f98ac, 0xa9b2c4);
      box(0, 0.94, 0.26, 0.3, 0.1, 0.04, 0x3fe0d0, 0x3fe0d0, 0x3fe0d0);
      box(0, 1.17, 0, 0.05, 0.18, 0.05, 0xff3296, 0xff3296, 0xff3296);
    }));
  // The stage is the studio with its near wall away, so the camera looks in.
  let ledgeSet = null;
  function ledgesFor(ledges) {
    if (ledgeSet?.key === paletteName && ledgeSet.ledges === ledges) return ledgeSet.model;
    const p = PALETTES[paletteName];
    const made = model(({ box, quad }) => {
      quad([-WORLD, 0, -WORLD], [-WORLD, 0, WORLD], [WORLD, 0, WORLD], [WORLD, 0, -WORLD], p.floor);
      const h = 7, t = 0.3;
      box(0, h / 2, -WORLD - t / 2, 2 * WORLD + 2 * t, h, t, p.walls.south, p.wallSide, p.walls.south);
      box(-WORLD - t / 2, h / 2, 0, t, h, 2 * WORLD, p.walls.west, p.walls.west, p.wallSide);
      box(WORLD + t / 2, h / 2, 0, t, h, 2 * WORLD, p.walls.east, p.walls.east, p.wallSide);
      for (const b of ledges)
        box((b.xMin + b.xMax) / 2, (b.yMin + b.yMax) / 2, (b.zMin + b.zMax) / 2,
          b.xMax - b.xMin, b.yMax - b.yMin, b.zMax - b.zMin, 0xff3296, p.wallSide, p.walls.north);
    });
    ledgeSet = { key: paletteName, ledges, model: made };
    return made;
  }
  // A neighbouring block's painted floor squares.
  function tilesFor(id, tiles) {
    const key = JSON.stringify(tiles || {});
    const kept = tileSets.get(id);
    if (kept?.key === key) return kept.model;
    const made = key === '{}' ? null : model(({ quad }) => {
      for (const [at, c] of Object.entries(tiles)) {
        const [i, j] = at.split(',').map(Number);
        const x = -18 + i * 2, z = -18 + j * 2, col = TILE_COLORS[(c - 1) % TILE_COLORS.length];
        quad([x, 0.005, z], [x + 2, 0.005, z], [x + 2, 0.005, z + 2], [x, 0.005, z + 2], col);
      }
    });
    tileSets.set(id, { key, model: made });
    return made;
  }
  function dress(name) {
    if (name === paletteName) return;
    const p = PALETTES[name];
    paletteName = name;
    arena = buildArena(p);
    arenas.clear();
    skyModel = buildSky(p);
    sky = [...rgb(p.sky), 1];
    document.body.style.background = '#' + p.sky.toString(16).padStart(6, '0');
  }
  dress(paletteFor());
  // 🦴 A limb's two bones (metres): thigh and shin, upper arm and forearm.
  // 🎯 With the lens closed a thing in hand is held with its top just under the line of sight: how high a model stands over its own middle is read from it once (and a thing with no model of this kind is held 20 cm under the eye).
  const ADS_LOW = 0.2, modelTops = new WeakMap();
  const topOfModel = (v) => { let top = modelTops.get(v); if (top === undefined) { top = 0; for (let k = 1; k < v.length; k += 6) if (v[k] > top) top = v[k]; modelTops.set(v, top); } return top; };
  // ⌚ The screen on the wrist (wrist.mjs): its casing, a slab under the face (the face is at z = 0 and looks along -z, as a standing screen's does), and the band that holds it, round the forearm (drawn along the bone, as the forearm is). `wristIn` is how far the eye has gone in to this body's own, 0 to 1; `wristSeen` where that screen was when it was last drawn; `wristFaces` each face's grid as it was last made.
  const foldedWrist = sourceFrame(sourceGeometry({name:WRIST_CODE, source:WRIST_SOURCE})).vertices;
  const wristSlab = model(({ box }) => box(0, 0, 0.022, WRIST.w + 0.014, WRIST.h + 0.014, 0.04, 0x1c1f28, 0x101218, 0x343946)), wristBand = model(({ box }) => box(0, 0, 0, 0.118, 0.124, 0.05, 0x23262f, 0x16181f, 0x2e323d));
  let lastPull = 0, lastFit = 0;
  let wristIn = 0, wristSeen = null, wristDrawn = null; // Last worn pose and current raised pose.
  let deathWristRise = 0, wristAlerts = null, wearerFaceVisible = false;
  // 🛸 The same screen off the arm (device.mjs; 2026-12-06, @jeffrey: "what if the drone and the wrist watch are THE SAME OBJECT"): `deviceOut` is how far it is out to the third-person camera, 0 docked to 1; `deviceAsked` where it was last sent; its rotors by how far open and which of two frames.
  let deviceOut = 0, deviceAsked = false, ventAt = -Infinity, ventPuffAt = -Infinity, returningToWrist = false;
  // 🛸 The others' devices as they are drawn here, by seat: { out, at, f } (how far out, where, and the way its camera looks), each flown off its body's forearm and back by this page's own clock from the place the room last told (client.mjs `devices`); and a plate under each in its body's colour.
  const devicesSeen = new Map(), deviceBellies = new Map();
  const deviceBelly = (i) => { const c = seatColor(i); if (!deviceBellies.has(c)) deviceBellies.set(c, model(({ box }) => box(0, 0, 0.047, WRIST.w * 0.86, WRIST.h * 0.86, 0.01, c, c, c))); return deviceBellies.get(c); };
  const launchFaces = [];
  function launchFace(out, flash) {
    const index = takeoffCard(out), key = (index + 1) * 2 + Number(flash);
    return launchFaces[key] ||= screen(model(({ box, quad }) => {
      const card = takeoffCards[index];
      box(0, 0, .001, WRIST.w, WRIST.h, .002, flash ? 0xd9ffe2 : 0x121b26);
      if (!card) return;
      const scale = Math.min(WRIST.w / 15, WRIST.h / 11);
      for (const line of card.lines) for (let i = 1; i < line.length; i++) {
        const [x, y] = line[i - 1], [u, v] = line[i];
        const length = Math.hypot(u - x, v - y), dx = (u - x) / length, dy = (v - y) / length;
        // Square line caps meet at the corners, including the arrowhead.
        const corner = (a, b, end, side) => [-(a + .56 * (dx * end - dy * side)) * scale, (b + .56 * (dy * end + dx * side)) * scale, -.002];
        const corners = [corner(x, y, -1, -1), corner(u, v, 1, -1), corner(u, v, 1, 1), corner(x, y, -1, 1)];
        quad(...corners, flash ? 0x10452e : card.ink);
      }
    }));
  }
  const ventMist = model(({ box }) => {
    box(0, 0, 0, .018, .012, .013, 0xd2e4e4);
    box(.006, .004, .002, .010, .010, .010, 0xe8f6f4);
  });
  const beaconFaces = new Map();
  function drawBeacon(worn, bearing, now) {
    const x = Math.round(bearing.right * 5), y = Math.round(bearing.forward * 5);
    const elevation = Math.abs(bearing.up) < .22 ? 0 : Math.sign(bearing.up);
    const ring = reducedMotion?.matches ? 4 : 2 + Math.floor(now / 180) % 4;
    const key = [x, y, elevation, ring].join(',');
    let face = beaconFaces.get(key);
    if (!face) {
      face = screen(model(({ box }) => {
        const dot = (x, y, size, color, depth = -.002) => box(-x * .005, y * .005, depth, size * .005, size * .005, .001, color);
        box(0, 0, .003, .084, .067, .009, 0x102c30);
        for (let k = 0; k < 20; k++) {
          const a = Math.PI * k / 10;
          dot(Math.cos(a) * ring, Math.sin(a) * ring, .7, 0x337a72);
        }
        dot(0, 0, 1, 0x9cc5bf);
        dot(0, 6, 1, 0xe1fff0);
        dot(x, y, 1.7, 0x8fffd4, -.004);
        if (elevation) {
          dot(6.5, elevation * 1.4, 1, 0xf2ffdf);
          dot(5.5, 0, 1, 0xf2ffdf);
          dot(7.5, 0, 1, 0xf2ffdf);
        }
      }));
      beaconFaces.set(key, face);
    }
    draw(face, worn.x, worn.y, worn.z, worn.yaw, worn.pitch, 1, worn.roll);
  }
  const legMeshes = [];
  function drawLegs(amount, air) {
    const step = Math.round(amount * 12);
    if (!step) return;
    const mesh = legMeshes[step] ||= model(builder => drawDeviceLegs(builder, step / 12));
    draw(mesh, air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
  }
  const deviceWings = [], deviceWing = (unfold, frame) => (deviceWings[Math.round(unfold * 8) * 2 + (frame & 1)] ||= model((mesh) => drawDeviceRotors(mesh, Math.round(unfold * 8) / 8, frame)));

  let wornSpots = null, wornHitBox = null; // (👆 the worn watch's corners this frame, and the box a finger opens it in)
  // 📐 A pose (wrist.mjs's shape) turned to face along `n`, its middle at `at`.
  const poseAt = (at, n) => { const l = Math.hypot(n[0], n[1], n[2]) || 1, u = [n[0] / l, n[1] / l, n[2] / l]; return { x: at[0], y: at[1], z: at[2], on: [at[0] - u[0] * WRIST.proud, at[1] - u[1] * WRIST.proud, at[2] - u[2] * WRIST.proud], n: u, yaw: Math.atan2(-u[0], -u[2]), pitch: Math.atan2(u[1], Math.hypot(u[0], u[2])) }; };
  const mixPose = (a, b, k) => poseAt([0, 1, 2].map((i) => [a.x, a.y, a.z][i] + ([b.x, b.y, b.z][i] - [a.x, a.y, a.z][i]) * k), [0, 1, 2].map((i) => a.n[i] + (b.n[i] - a.n[i]) * k));
  // 📼 The tape's own camera (wrist.mjs insetTriangles), and what the room is made of this frame, kept as it is drawn so the tape can draw the same room again from that camera (`roomRec` while it is being kept).
  // ⏱️ What each part of a frame's drawing took, for measuring from outside (window.raxSections, read by rax/test/fight-perf-app.mjs): the time since the last mark goes to the part that mark began, eased over frames, with the longest since it was last read. Fixed arrays: no garbage.

  const sectionEase = new Float32Array(SECTIONS.length), sectionLong = new Float32Array(SECTIONS.length), sectionNow = new Float32Array(SECTIONS.length);
  let sectionAt = 0, sectionOn = -1;
  const section = (i) => {
    const t = performance.now();
    if (sectionOn >= 0) sectionNow[sectionOn] += t - sectionAt;
    if (i === 0) sectionNow.fill(0);
    if (i < 0) for (let k = 0; k < SECTIONS.length; k++) { sectionEase[k] += (sectionNow[k] - sectionEase[k]) * 0.1; if (sectionNow[k] > sectionLong[k]) sectionLong[k] = sectionNow[k]; }
    sectionOn = i; sectionAt = t;
  };
  globalThis.raxSections = () => {
    const out = {};
    SECTIONS.forEach((name, k) => { out[name] = { ms: +sectionEase[k].toFixed(2), longest: +sectionLong[k].toFixed(1) }; });
    sectionLong.fill(0);
    return out;
  };
  const tapecam = new Projector(host.scene), roomParts = [];
  let roomRec = null, deathScenery = null, roomSky = null;
  const wristFaces = new Map();
  const LEG = LEG_BONES, ARM = [0.3, 0.28], EYE_AHEAD = 0.2; // (and how far ahead of the neck a head's eyes are)
  const swathe = createSwathe(tint);
  const SOFT = avatarParts(LEG, ARM);
  const FLESH_SIDES = 10;
  const headInk = (p) => (p[1] < 1.77 ? PAPER : Math.abs(p[0]) < 0.02 && p[1] > 1.8 ? tint(BRAIN, 0.55) : p[1] > 1.86 ? 0xc58cff : BRAIN);
  // (Two bones and their joint, from a hip to a foot or a shoulder to a hand: gait.mjs jointOf.)
  // Hair and clothes belong to the handle. Several players can share a palette.
  const hairByStyle = new Map();
  const bodiesByPalette = new Map(), patterns = new Map();
  function fighterFor(seat, member, handle = member?.handle) {
    const colors = member?.colors, outfit = outfitFor(handle);
    const inks = colors?.length ? colors.map(c => typeof c === 'number' ? c : (c.r << 16) | (c.g << 8) | c.b) : null;
    const palette = inks ? inks.join(',') : 'seat:' + seat % COLORS.length;
    const key = outfit ? palette + ':' + outfit.key : palette;
    if (bodiesByPalette.has(key)) return bodiesByPalette.get(key);
    const paint = inks && avatarPaint(inks);
    const color = paint?.color ?? seatColor(seat);
    const torsoInk = paint?.torsoInk ?? color;
    const faceInk = paint?.faceInk ?? headInk;
    const handInk = paint?.handInk ?? (p => p[1] < -0.065 ? color : PAPER);
    const armInk = paint?.armInk ?? color, endInk = paint?.endInk ?? color;
    const center = paint?.centerInk ?? PAPER;
    const lightMouth = needsLightMouth(center);
    const trunk = outfit?.torso ?? SOFT.torso, paintTrunk = outfit ? outfit.paint(torsoInk) : torsoInk;
    if (!patterns.has(outfit)) patterns.set(outfit, bodyPattern(SOFT.torso, outfit, FLESH_SIDES));
    const pattern = patterns.get(outfit);
    const upper = (part, ink, length) => model(({tri}) => {
      swathe(tri, SOFT[part], ink);
      if (outfit) swathe(tri, outfit[part](length), outfit.paint(ink));
    });
    const f = { key, color, outfit, pattern, lightMouth, armInk, endInk, torsoInk, gloveInk: handInk, skin: rgb(paint?.centerInk ?? 0xf5eade),
      torso: model(({ tri, hull }) => { swathe(tri, trunk, paintTrunk); hull(0, 1.02, 0, 0.42, 0.62, 0.26); }),
      head: model(({ tri, hull }) => { swathe(tri, SOFT.head, faceInk); hull(0, 1.59, 0, 0.42, 0.42, 0.36); }),
      limb: model(({ tri }) => swathe(tri, SOFT.limb, armInk)),
      thigh: upper('thigh', color, LEG[0]),
      shin: model(({ tri }) => swathe(tri, SOFT.shin, endInk)),
      upperArm: upper('upperArm', armInk, ARM[0]),
      forearm: model(({ tri }) => swathe(tri, SOFT.forearm, endInk)),
      shoe: model(({ tri, hull }) => { swathe(tri, SOFT.shoe, 0x23262f); hull(0, 0.045, 0.045, 0.13, 0.09, 0.27); }),
      fist: model(({ tri }) => swathe(tri, SOFT.fist, handInk)),
      hand: model(({ tri }) => swathe(tri, SOFT.hand, handInk)),
      get pointingHand() {
        const palm = p => sdOval(p, [0, 0, .043], [.037, .024, .052]);
        const index = p => sdTube(p, [0, .007, .068], [0, 0, .138], .013, .007);
        const thumb = p => sdTube(p, [.022, 0, .038], [.037, .001, .076], .016, .010);
        const shape = swell(p => smin(smin(palm(p), index(p), .008), thumb(p), .006), [0, 0, .012], [0, 0, .13], 9, 3);
        const mesh = model(({ tri }) => swathe(tri, shape, handInk));
        Object.defineProperty(this, 'pointingHand', { value: mesh });
        return mesh;
      },
      'gib-torso': model(({ tri, box }) => { swathe(tri, trunk, paintTrunk, [0, -1.02, 0]); box(0, 0.37, 0, 0.11, 0.02, 0.11, RED, DARK, RED); }),
      'gib-head': model(({ tri, box }) => { swathe(tri, SOFT.head, faceInk, [0, -1.59, 0]); box(0, -0.2, 0, 0.16, 0.02, 0.14, RED, DARK, RED); }), // (the neck)
      'gib-limb': model(({ tri, box }) => { swathe(tri, SOFT.limb, armInk, [0, 0.225, 0]); box(0, 0.21, 0, 0.1, 0.02, 0.1, RED, DARK, RED); }),
      'gib-hand': model(({ tri }) => swathe(tri, SOFT.hand, handInk)),
    };
    for (const k of ['torso', 'limb', 'shin', 'forearm']) wearAll(f[k], MATERIAL.cloth, 0.5);
    wearAll(f.thigh, outfit ? SMOOTH_SURFACE : MATERIAL.cloth, 0.5);
    wearAll(f.upperArm, outfit ? -1 : MATERIAL.cloth, 0.5);
    if (outfit) wearOutfit(f.torso, pattern, prints);
    wearAll(f.head, MATERIAL.bone, 0.5); wearAll(f.hand, MATERIAL.bone, 0.3);
    if (bodiesByPalette.size >= 64) bodiesByPalette.delete(bodiesByPalette.keys().next().value);
    bodiesByPalette.set(key, f);
    return f;
  }
  // Cache each glove with its wearer's palette. All coordinates are relative
  // to the animated grip part, so its rocking motion carries the hand too.
  const spraySocket = {
    palm: [-.079,0,-.047], wrist: [-.038,-.083,-.124], thumb: [.092,.068,.012],
    fingers: [.066,.024,-.018,-.06].map(y=>[.019,y,.093]),
  };
  function closedHand(fighter, socket) {
    fighter.gripMeshes ??= new WeakMap();
    let made = fighter.gripMeshes.get(socket);
    if (made) return made;
    const { palm, wrist, thumb, fingers } = socket;
    const ink = fighter.gloveInk;
    made = model(({ tri }) => {
      const tube = (a, b, r, tip = r) =>
        swathe(tri, swell(p => sdTube(p, a, b, r, tip), a, b), ink);
      tube(wrist, palm, 0.050, 0.062);
      tube([palm[0], -0.040, palm[2]], [palm[0], 0.062, palm[2]], 0.048);
      const side = palm[0] > 0 ? -1 : 1;
      const web = [side * 0.036, 0.041, -0.067];
      tube(palm, web, 0.043, 0.027);
      tube(web, thumb, 0.027, 0.020);
      for (const [i, tip] of fingers.entries()) {
        const root = [palm[0], tip[1], palm[2]];
        const bend = socket===spraySocket ? [-.083,tip[1],.074] :
          socket.curl ? [-.046*side,tip[1],.041] : [-0.052*side, tip[1], i === 0 ? 0.037 : 0.066];
        tube(root, bend, 0.022, 0.020);
        if (socket.curl) {
          const pad = [0,tip[1],socket.curl];
          tube(bend,pad,.020,.019);
          tube(pad,tip,.019,.016);
        } else tube(bend, tip, 0.020, 0.018);
      }
    });
    wearAll(made, MATERIAL.bone, 0.3);
    fighter.gripMeshes.set(socket, made);
    return made;
  }
  // 🧸 One skin a body (2026-11-29, @jeffrey: "the pill guy shapes — I wish the bodies were fully connected … like the oskiewar bodies"): the trunk and the four limbs are one surface, drawn once a frame. Each limb is a single tube of rings from a root deep in the trunk out through the shoulder or the hip, down the upper bone, round the elbow or the knee and down the lower bone to the wrist or the ankle, so there is no seam where a limb leaves the trunk or where its two bones meet. At a joint the tube does not break: its middle runs on a curve from a little before the joint to a little after it (a quadratic through the joint), its rings turned along the curve, so a bend is a soft hose's bend, as Gumby's. Each ring is turned from the one before it (carried along the tube, not set afresh), so a limb never wrings. The whole body is lit by one light in its own frame, the trunk's shading moved with its lean, so a limb is shaded as the trunk beside it is and the pieces no longer show by their light. The head, the hands and the shoes stay parts of their own, as they are in oskiewar's fighter. The ring sizes follow oskiewar's (xbox/live/oskiewar-fighter.mjs, the `thigh`, `shin`, `upper-arm` and `forearm` profiles and its `knee` and `elbow` balls: fullest a third of the way down a bone, narrowing to the joint below, the joint itself as full as the bone's end), at rax's rounder girth. The rig, its joints and its lengths are as they were: only the skin over them is new. (The separate soft parts stay, for the tape's small figures, the portrait sprite and gore.)
  const FLESH_COS = Float64Array.from({ length: FLESH_SIDES }, (_, j) => Math.cos((j / FLESH_SIDES) * Math.PI * 2)), FLESH_SIN = Float64Array.from({ length: FLESH_SIDES }, (_, j) => Math.sin((j / FLESH_SIDES) * Math.PI * 2));
  const fleshScratch = new Float64Array(12);
  // 🫁 Each trunk breathes and bends on a spine (spine.mjs): `breathe` each frame from its rig, `bend` for each point of its skin before it is turned.
  const fleshBreathe = spineBreathe, fleshBend = spineBend;
  // (A point of the trunk as the trunk is leaned and rolled, in the body's own turned frame: draw's roll, then its pitch, project.mjs.)
  const trunkTurn = (fl, x, y, z, out, at) => { const rx = x * fl.cr - y * fl.sr, ry = x * fl.sr + y * fl.cr; out[at] = rx; out[at + 1] = ry * fl.cp - z * fl.sp; out[at + 2] = ry * fl.sp + z * fl.cp; };
  const fleshShade = (fl, at, nx, ny, nz) => { const d = nx * SOFT_LIGHT[0] + ny * SOFT_LIGHT[1] + nz * SOFT_LIGHT[2], s = Math.min(1, 0.7 + 0.34 * Math.max(0, d)); const ink = fl.inks || fl.ink, i = fl.inks ? at : 0; fl.C[at] = ink[i] * s; fl.C[at + 1] = ink[i + 1] * s; fl.C[at + 2] = ink[i + 2] * s; };
  // (One limb's rings from its four points, J0 the root to J3 the wrist or ankle, all in the body's frame.)
  const fleshLimbRings = (fl, k) => {
    const form = fl.pattern.limbs[k], J = fl.joints, o = k * 12, P = fl.P, D = fleshScratch;
    let at = form.at;
    for (let s = 0; s < 3; s++) {
      const ax = J[o + s * 3 + 3] - J[o + s * 3], ay = J[o + s * 3 + 4] - J[o + s * 3 + 1], az = J[o + s * 3 + 5] - J[o + s * 3 + 2], l = Math.hypot(ax, ay, az) || 1e-6;
      D[s * 3] = ax / l; D[s * 3 + 1] = ay / l; D[s * 3 + 2] = az / l; D[9 + s] = l;
    }
    const h1 = Math.min(form.bend[0], 0.45 * Math.min(D[9], D[10])), h2 = Math.min(form.bend[1], 0.45 * Math.min(D[10], D[11]));
    let ux = 0, uy = 0, uz = 1, first = true, cx = 0, cy = 0, cz = 0, tx = 0, ty = -1, tz = 0, rad = 0;
    const rings = form.rings, capAt = at;
    at += 3; // (the root's cap first, once its first ring is known)
    for (let r = 0; r < rings.length; r++) {
      const where = rings[r][0], f = rings[r][1];
      rad = rings[r][2];
      if (where >= 0) {
        const s = where, a = o + s * 3, hs = s === 1 ? h1 : s === 2 ? h2 : 0, he = s === 0 ? h1 : s === 1 ? h2 : 0, dx = D[s * 3], dy = D[s * 3 + 1], dz = D[s * 3 + 2];
        const x0 = J[a] + dx * hs, y0 = J[a + 1] + dy * hs, z0 = J[a + 2] + dz * hs, x1 = J[a + 3] - dx * he, y1 = J[a + 4] - dy * he, z1 = J[a + 5] - dz * he;
        cx = x0 + (x1 - x0) * f; cy = y0 + (y1 - y0) * f; cz = z0 + (z1 - z0) * f; tx = dx; ty = dy; tz = dz;
      } else {
        const j = -where, h = j === 1 ? h1 : h2, b = o + j * 3, p = (j - 1) * 3, q = j * 3;
        const Ax = J[b] - D[p] * h, Ay = J[b + 1] - D[p + 1] * h, Az = J[b + 2] - D[p + 2] * h, Cx = J[b] + D[q] * h, Cy = J[b + 1] + D[q + 1] * h, Cz = J[b + 2] + D[q + 2] * h, g = 1 - f;
        cx = g * g * Ax + 2 * f * g * J[b] + f * f * Cx; cy = g * g * Ay + 2 * f * g * J[b + 1] + f * f * Cy; cz = g * g * Az + 2 * f * g * J[b + 2] + f * f * Cz;
        const ex = g * (J[b] - Ax) + f * (Cx - J[b]), ey = g * (J[b + 1] - Ay) + f * (Cy - J[b + 1]), ez = g * (J[b + 2] - Az) + f * (Cz - J[b + 2]), el = Math.hypot(ex, ey, ez);
        if (el > 1e-6) { tx = ex / el; ty = ey / el; tz = ez / el; } // (folded right back on itself, it keeps the way it was going)
      }
      const drop = rings[r][4];
      if (drop) {
        cx += drop * fl.sr;
        cy -= drop * fl.cr * fl.cp;
        cz -= drop * fl.cr * fl.sp;
      }
      // (The ring's own across, carried from the last ring's: what of it lies along the tube is taken off.)
      if (first && Math.abs(tz) > 0.9) { ux = 1; uy = 0; uz = 0; }
      first = false;
      const along = ux * tx + uy * ty + uz * tz;
      ux -= tx * along; uy -= ty * along; uz -= tz * along;
      let ul = Math.hypot(ux, uy, uz);
      if (ul < 1e-4) { ux = Math.abs(tx) < 0.9 ? 1 : 0; uy = Math.abs(tx) < 0.9 ? 0 : 1; uz = 0; const a2 = ux * tx + uy * ty; ux -= tx * a2; uy -= ty * a2; uz -= tz * a2; ul = Math.hypot(ux, uy, uz); }
      ux /= ul; uy /= ul; uz /= ul;
      const vx = ty * uz - tz * uy, vy = tz * ux - tx * uz, vz = tx * uy - ty * ux;
      for (let j = 0; j < FLESH_SIDES; j++, at += 3) {
        const c = FLESH_COS[j], s = FLESH_SIN[j], nx = ux * c + vx * s, ny = uy * c + vy * s, nz = uz * c + vz * s;
        P[at] = cx + nx * rad; P[at + 1] = cy + ny * rad; P[at + 2] = cz + nz * rad;
        fleshShade(fl, at, nx, ny, nz);
      }
      if (r === 0) { P[capAt] = cx - tx * rad * 0.5; P[capAt + 1] = cy - ty * rad * 0.5; P[capAt + 2] = cz - tz * rad * 0.5; fleshShade(fl, capAt, -tx, -ty, -tz); }
    }
    P[at] = cx + tx * rad * 0.7; P[at + 1] = cy + ty * rad * 0.7; P[at + 2] = cz + tz * rad * 0.7; fleshShade(fl, at, tx, ty, tz);
  };
  // (A body's skin: its own vertex array, made once with the seat's colour and its cloth, and written over each frame. The rows are joined as a soft part's are, swathe above. Each corner the array draws is one of the skin's points, `map`; a few corners far out at the start, never moved, keep the array's bounds (planet.mjs ballOf, kept for an array once) wide enough for any reach of its limbs.)
  const fleshes = new Map();
  const fleshFor = (key, figure) => {
    const { color, torsoInk, outfit, pattern } = figure;
    let fl = fleshes.get(key);
    if (fl) return fl;
    const size = pattern.fabric.length * 3;
    fl = { pattern, hem: outfit ? {} : null, P: new Float32Array(size), C: new Float32Array(size), joints: new Float64Array(48), on: new Uint8Array(4), ink: rgb(color), ox: 0, oy: 0, oz: 0, yaw: 0, cy: 1, sy: 0, cp: 1, sp: 0, cr: 1, sr: 0,
      ...newSpine() };
    // (The rest pose the cloth is laid on: arms hanging, legs standing.)
    fleshPose(fl, 0, 0, 0, 0, 0, 0);
    for (const s of [1, -1]) { fleshLimb(fl, s === 1 ? 1 : 0, [0.27 * s, 1.27, 0], [0.29 * s, 0.97, -0.03], [0.3 * s, 0.69, 0.02]); fleshLimb(fl, s === 1 ? 3 : 2, [0.125 * s, 0.74, 0], [0.125 * s, 0.4, 0.07], [0.125 * s, 0.075, 0]); }
    fleshWrite(fl);
    if (outfit || typeof torsoInk === 'function') {
      fl.inks = new Float32Array(fl.P.length);
      for (let i = 0; i < fl.P.length; i += 3) {
        const ink = pattern.fabric[i/3]?.ink ?? (typeof torsoInk === 'function' ? torsoInk(fl.P.subarray(i, i+3)) : color);
        fl.inks.set(rgb(ink), i);
      }
    }
    pattern.rest ??= fl.P.slice();
    makeFleshMesh(fl, figure, pattern.map);
    if (fleshes.size >= 48) fleshes.delete(fleshes.keys().next().value); // (people beyond the room come and go)
    fleshes.set(key, fl);
    return fl;
  };
  // The cloth UVs depend only on the cut and detail level. Each wearer
  // keeps their own position, colour and breathing history.
  const bodySkins = new WeakMap();
  function makeFleshMesh(fl, { pattern, color, outfit }, map) {
    const { rest } = pattern;
    const corner = id => [rest[id*3], rest[id*3+1], rest[id*3+2]];
    fl.map = map;
    fl.made = model(({ tri, hull }) => {
      for (const far of [[-.95,-.25,-.95], [.95,2.25,.95]]) tri(far, far, far, color);
      for (let i = 6; i < map.length; i += 3)
        tri(corner(map[i]), corner(map[i+1]), corner(map[i+2]), color);
      hull(0, 1.02, 0, 0.42, 0.62, 0.26);
    });
    fl.made.posed = true;
    const skin = bodySkins.get(map);
    if (skin) setSkin(fl.made, skin);
    else {
      wearAll(fl.made, MATERIAL.cloth, 0.5);
      if (outfit) wearOutfit(fl.made, pattern, prints, map);
      bodySkins.set(map, skinOf(fl.made));
    }
    return fl;
  }
  // (Where the body stands and how its trunk is turned, leaned and rolled this frame: as the torso was drawn. Every limb is put away until it is given its joints.)
  function fleshPose(fl, x, y, z, yaw, lean, tilt) {
    fl.ox = x; fl.oy = y; fl.oz = z; fl.yaw = yaw; fl.cy = Math.cos(yaw); fl.sy = Math.sin(yaw); fl.cp = Math.cos(lean); fl.sp = Math.sin(lean); fl.cr = Math.cos(tilt); fl.sr = Math.sin(tilt);
    fl.on.fill(0);
  }
  // (A limb's three joints, in the world: shoulder, elbow, wrist; or hip, knee, ankle. 0 and 1 are the arms, 2 and 3 the legs.)
  function fleshLimb(fl, k, a, b, c) {
    const J = fl.joints;
    let o = k * 12 + 3;
    for (const w of [a, b, c]) { const dx = w[0] - fl.ox, dz = w[2] - fl.oz; J[o] = dx * fl.cy - dz * fl.sy; J[o + 1] = w[1] - fl.oy; J[o + 2] = dx * fl.sy + dz * fl.cy; o += 3; }
    fl.on[k] = 1;
  }
  // (The skin's points and their light, from the pose; a limb not given this frame, the arm on a gun through one's own eye, say, is folded away into its root inside the trunk.)
  function fleshWrite(fl) {
    const P = fl.P, J = fl.joints;
    const B = fleshScratch;
    const { trunk, facing, limbs, folds } = fl.pattern;
    if (fl.hem && fl.breathing) fitHem(fl);
    for (let i = 0; i < trunk.length; i += 3) {
      fleshBend(fl, trunk[i], trunk[i+1], trunk[i+2], facing[i], facing[i+1], facing[i+2], B, 0, B, 3);
      if (folds[i/3] && fl.breathing) drapeHem(fl, folds[i/3], B);
      trunkTurn(fl, B[0], B[1], B[2], P, i);
      trunkTurn(fl, B[3], B[4], B[5], B, 6);
      fleshShade(fl, i, B[6], B[7], B[8]);
    }
    for (let k = 0; k < 4; k++) {
      const form = limbs[k], o = k * 12, side = k % 2 === 1 ? 1 : -1;
      fleshBend(fl, form.root[0] * (fl.on[k] ? Math.sign(J[o + 3]) || side : side), form.root[1], form.root[2], 0, 1, 0, B, 0, null, 0);
      trunkTurn(fl, B[0], B[1], B[2], J, o);

      if (fl.on[k]) { fleshLimbRings(fl, k); continue; }
      for (let at = form.at, end = at + form.count * 3; at < end; at += 3) { P[at] = J[o]; P[at + 1] = J[o + 1]; P[at + 2] = J[o + 2]; }
    }
  }
  // (The skin as it is drawn this frame: every corner set from its point. Drawn at where the body stands, turned as the trunk is.)
  const fleshMade = (fl, form = 1, target = fl) => {
    fleshWrite(fl);
    if (form < 1) materialize(fl.P, fl.C, form);
    const out = target.made, map = target.map, P = fl.P, C = fl.C;
    for (let v = 0, o = 0; v < map.length; v++, o += 6) {
      const id = map[v] * 3;
      if (id < 0) continue;
      out[o] = P[id]; out[o + 1] = P[id + 1]; out[o + 2] = P[id + 2]; out[o + 3] = C[id]; out[o + 4] = C[id + 1]; out[o + 5] = C[id + 2];
    }
    return out;
  };
  // 🩸 Gore (gore.mjs): the same parts, centred so a flying one spins about
  // itself, with a red cut where it came away; drops; three splats.
  const RED = 0xa8101c, DARK = 0x5c0610;
  const goreModels = {
    'gib-meat': model(({ box }) => { box(0, 0, 0, 0.14, 0.11, 0.12, RED, DARK, 0xd4303c); box(0.04, 0.05, 0, 0.06, 0.05, 0.06, 0xf0e6d8, 0xc8b8a0, 0xf0e6d8); }),
    drop: model(({ box }) => box(0, 0, 0, 0.045, 0.045, 0.045, RED, DARK, 0xd02030)),
    // 🚁 A drone's pieces, when it goes up (2026-11-30): an arm with its rotor, a plate of its shell, its eye.
    'gib-barrel': model(({ box }) => box(0, 0, 0, .07, .07, .32, 0x777783, 0x40404c, 0x555561)),
    'gib-grip': model(({ box }) => box(0, 0, 0, .08, .18, .1, 0x5c443d, 0x302824, 0x413632)),
    'gib-rotor': model(({ box }) => { box(0, 0, 0, 0.42, 0.04, 0.05, 0x8b90a0, 0x5a5f70, 0x8b90a0); box(0.19, 0.04, 0, 0.18, 0.012, 0.04, 0x7fd4ff, 0x4fa8d8, 0x7fd4ff); }),
    'gib-plate': model(({ box }) => box(0, 0, 0, 0.2, 0.03, 0.16, 0xd0d4e0, 0x8b90a0, 0xb8bccb)),
    // 🧱 Chips of what a drone flew into: concrete, and the roof's sand-coloured stone.
    'gib-brass': model(({box}) => box(0, 0, 0, .18, .055, .10, 0xf2c661, 0x93632f, 0xc99543)),
    'gib-glass': model(({box}) => box(0, 0, 0, .09, .19, .035, 0xc8faff, 0x579ab8, 0x90d6ed)),
    'gib-chip': model(({ box }) => box(0, 0, 0, 0.13, 0.09, 0.11, 0x9a9890, 0x6c6a64, 0x86847c)),
    'gib-stone': model(({ box }) => box(0, 0, 0, 0.18, 0.05, 0.14, 0xd8c8a4, 0xa89878, 0xc4b490)),
    'gib-eye': model(({ box }) => { box(0, 0, 0, 0.12, 0.12, 0.06, 0x10131c, 0x10131c, 0x10131c); box(0, 0, 0.035, 0.06, 0.06, 0.01, 0xff6b9d, 0xff6b9d, 0xff6b9d); }),
    // Splats: a pool and its droplets, flat on y = 0 (each a different throw).
    ...Object.fromEntries([0, 1, 2].map((k) => [`splat${k}`, model(({ box }) => {
      let seed = 7 + k * 31;
      const r = () => ((seed = (seed * 16807) % 2147483647) / 2147483647);
      box(0, 0, 0, 0.42 + k * 0.08, 0.006, 0.34 + k * 0.05, DARK, DARK, DARK);
      box(0.05, 0.002, -0.03, 0.3, 0.006, 0.26, RED, DARK, RED);
      for (let n = 0; n < 9 + k * 3; n++) {
        const a = r() * Math.PI * 2, d = 0.22 + r() * 0.4, w = 0.03 + r() * 0.07;
        box(Math.cos(a) * d, 0.001, Math.sin(a) * d, w * (1 + r()), 0.006, w, r() < 0.5 ? RED : DARK, DARK, RED);
      }
    })])),
  };
  const gore = new Gore();
  const blood = new BlackoutBlood();
  const livingDolls = new Map();
  function livingRagPose(p, i, base, now, worldTime) {
    let live = livingDolls.get(i);
    if (!live || live.life !== p.life || now-live.seen > 350) {
      const sim = new Gore(), origin = p.onGround ? 0 : 6;
      const doll = sim.ragdoll(ragPose({ x: 0, base: origin, z: 0, yaw: p.yaw }), { x: 0, y: 0, z: 0 }, i);
      // Give the unsupported limbs their takeoff momentum around the hips.
      for (const [j, joint] of Object.values(doll.points).entries()) {
        joint.was.x -= .016*Math.sin(1.7*j+i);
        joint.was.z -= .018*Math.cos(1.3*j-i);
      }
      live = { sim, doll, life: p.life, seen: now, clock: worldTime, owed: 0 };
      livingDolls.set(i, live);
    }
    live.seen = now;
    live.owed += Math.min(.1, Math.max(0, worldTime-live.clock));
    live.clock = worldTime;
    while (live.owed >= 1/120) {
      live.owed -= 1/120;
      // The server moves the swimmer. The living joints trail the same moving pelvis.
      const ps = live.doll.points, lift = p.onGround ? 0 : 6.8 - ps.pelvis.at.y;
      for (const pt of Object.values(ps)) { pt.at.y += lift; pt.was.y += lift; }
      for (const [n, name] of ['handL','handR','footL','footR'].entries()) {
        const at = ps[name].at, phase = worldTime*7 + i*1.8 + n*2.3;
        at.x += .00065*Math.cos(phase); at.y += .0008*Math.sin(phase*1.3);
      }
      live.sim.stepDoll(live.doll, 1/120, [], 0);
    }
    const pelvis = live.doll.points.pelvis.at;
    const dy = p.onGround ? base : base + .8 - pelvis.y;
    const origin = [p.x - pelvis.x, dy, p.z - pelvis.z];
    const point = v => [v.x + origin[0], v.y + origin[1], v.z + origin[2]];
    const joints = Object.fromEntries(Object.entries(live.doll.points).map(([name, joint]) => [name, point(joint.at)]));
    const [torso, head] = live.sim.draws();
    const t = p.ragAmount ?? 1, weight = t * t * (3 - 2*t);
    function blendFrame(part, x, y, z, yaw, pitch, roll) {
      const pos = point(part);
      return [x + (pos[0]-x)*weight, y + (pos[1]-y)*weight, z + (pos[2]-z)*weight,
        yaw + wrapRad(part.yaw-yaw)*weight, pitch + wrapRad(part.pitch-pitch)*weight,
        roll + wrapRad(part.roll-roll)*weight];
    }
    function blendLimb(index, root, bend, tip) {
      const side = index % 2 ? 'R' : 'L', arm = index < 2;
      const a = joints[(arm ? 'shoulder' : 'hip') + side], c = joints[(arm ? 'hand' : 'foot') + side];
      for (let k = 0; k < 3; k++) {
        const flex = bend[k] - (root[k] + tip[k]) / 2;
        bend[k] += ((a[k] + c[k]) / 2 + flex*.22 - bend[k])*weight;
        root[k] += (a[k]-root[k])*weight;
        tip[k] += (c[k]-tip[k])*weight;
      }
    }
    return { torso, head, blendFrame, blendLimb };
  }
  // (A target's box is bigger than its straw man: blood would hang in the air beside it.)
  let goreFrom = null, goreList = [];
  const goreSolids = (list) => (list === goreFrom ? goreList : (goreFrom = list, goreList = list.filter((o) => !o.target)));
  const lastPose = new Map(); // seat → how its body stood when last drawn (for its ragdoll)
  let goreAt = 0;
  // 🚀 A rocket: a grey body, a red nose, pointed the way it flies (armory.mjs rox; a rocket of the old kind is the same).
  const rocket = model(({ box }) => {
    box(0, 0, 0, 0.12, 0.12, 0.34, 0xa8a294, 0x55504a, 0xc8c2b4);
    box(0, 0, 0.21, 0.08, 0.08, 0.1, 0xe04a2a, 0x8a2a18, 0xff7a50);
  });
  const rocketFlame = model(({ box }) => box(0, 0, -0.25, 0.09, 0.09, 0.18, 0xffc400, 0xff7a1a, 0xffffff));
  const rocketSmokes = [0.95, 0.75, 0.55, 0.38].map((k) => {
    const c = (Math.round(216 * k) << 16) | (Math.round(210 * k) << 8) | Math.round(200 * k);
    return model(({ box }) => box(0, 0, 0, 0.13, 0.13, 0.13, c, c, c));
  });
  const rocketSmoke = [], rocketLast = new Map(), ROCKET_SMOKE_MS = 900; // (its trail: puffs left behind it, hanging, rising a little, growing and greying)
  const railBeam = model(({ box }) => box(0, 0, 0.5, 0.025, 0.025, 1, 0x41f8f9, 0x41f8f9, 0x92ffff));
  // ⚡ A rail's trail as Quake's (2026-12-03, @jeffrey: "fire a quake3 like railgun"): a white-hot core a metre at a time, and round it a spiral of cyan sparks that hangs in the air, opens out and dies away.
  const railCore = model(({ box }) => box(0, 0, 0.5, 0.035, 0.035, 1.02, 0xeaffff, 0xeaffff, 0xffffff));
  const railSpark = model(({ box }) => box(0, 0, 0, 0.09, 0.09, 0.09, 0x41f8f9, 0x2bd8e0, 0x92ffff));
  const railTrails = []; // { from, to, at }
  const RAIL_CORE_MS = 450, RAIL_TRAIL_MS = 1600;
  const tracer = model(({ box }) => box(0, 0, 0, 0.09, 0.09, 0.09, 0xffffff, 0xffe066, 0xffffff));
  // Trail dots from bright to dim.
  const trailModels = [1, 0.75, 0.5, 0.32].map((k) => {
    const c = tint(0xffe066, k);
    return model(({ box }) => box(0, 0, 0, 0.05, 0.05, 0.05, c, c, c));
  });
  // A round keeps its depth and silhouette, with its shaded faces in HUD ink.
  function shadeSprite(source, target, dark) {
    target.set(source);
    for (let i = 3; i < target.length; i += 6) {
      const value = .2126*source[i] + .7152*source[i+1] + .0722*source[i+2];
      const tone = Math.round(4*Math.min(1,Math.max(0,value)))/4;
      target[i] = target[i+1] = target[i+2] = dark ? tone : 1-tone;
    }
    return target;
  }
  const shotInks = new Map([tracer, rocket, rocketFlame, ...rocketSmokes, railCore, railSpark, ...trailModels].map(mesh =>
    [mesh, [false,true].map(dark => screen(shadeSprite(mesh, new Float32Array(mesh.length), dark)))]));
  const gunInks = new WeakMap();
  function gunSprite(geometry, source, dark) {
    let target = gunInks.get(geometry);
    if (!target || target.length !== source.length) {
      target = screen(new Float32Array(source.length));
      gunInks.set(geometry, target);
    }
    return shadeSprite(source, target, dark);
  }
  const trails = new Map();
  // Fur: each strand a thin crossed ribbon from root to tip in the surface colour.
  function drawHair(shape, x, y, z) {
    let strands;
    try {
      strands = sourceHair(shape, lastWorldTime);
    } catch {
      return;
    }
    if (!strands.length) return;
    const m = model(({ quad }) => {
      const w = 0.008;
      for (let i = 0; i < strands.length; i += 9) {
        const a = [strands[i], strands[i + 1], strands[i + 2]],
          b = [strands[i + 3], strands[i + 4], strands[i + 5]];
        const c = (Math.round(strands[i + 6] * 255) << 16) | (Math.round(strands[i + 7] * 255) << 8) | Math.round(strands[i + 8] * 255);
        quad([a[0] - w, a[1], a[2]], [b[0] - w, b[1], b[2]], [b[0] + w, b[1], b[2]], [a[0] + w, a[1], a[2]], c);
        quad([a[0], a[1], a[2] - w], [b[0], b[1], b[2] - w], [b[0], b[1], b[2] + w], [a[0], a[1], a[2] + w], c);
      }
    });
    draw(m, x, y, z);
  }
  let lastWorldTime = 0;
  const blast = model(({ box }) => box(0, 0, 0, 1, 1, 1, 0xffff00, INK, PAPER));
  const dot = model(({ box }) => box(0, 0, 0, 0.06, 0.06, 0.06, INK, INK, INK));
  // Magic: sparkles burst from each part as it lands and spiral upward.
  const SPARK = [0xffe066, 0xffffff, 0x7cc4ff, 0xd7a6ff, 0xff9ad5];
  // 🏙️ What a body comes apart into (instagib): chunks of red and bone.
  const GIB = [0xc0202a, 0x8a1018, 0xe84a4a, 0xf0e6d8].map((c) => model(({ box }) => box(0, 0, 0, 0.16, 0.16, 0.16, c, c, c)));
  const BRAIN_SPARK = [0xb46bff, 0xd7a6ff, 0x8e44ff, 0xf0d8ff].map((c) => model(({ box }) => box(0, 0, 0, 0.08, 0.08, 0.08, c, c, c)));
  const impactGlint = model(({box}) => {
    for (const [w,h,d] of [[.35,.055,.055],[.055,.35,.055],[.055,.055,.35]]) {
      box(0,0,0,w,h,d,0xfff1b7,0xffcd78,0xfffbe1);
    }
  });
  const sparkModels = SPARK.map((c) => model(({ box }) => box(0, 0, 0, 0.09, 0.09, 0.09, c, c, c)));
  const lump = (seed, k) => { const v = Math.sin(seed * 12.9898 + k * 78.233) * 43758.5453; return v - Math.floor(v); };
  // 🌫️ Smoke (a wave's, out of the clock tower; a boss's). Each puff is a small body of hot air (smoke.mjs): lifted by its heat, taken by the wind, growing as it mixes, and thinner as it grows. Its picture is turned to the eye, a heap of six lumps in one grey's three shades, and is see-through by how much smoke a line of sight passes: a pixel is drawn where that cover is over an ordered screen's step there, so the middle of a fresh puff is solid, its rim is a lattice, and a thin old one is a scatter the world shows through. One picture a density (SMOKE.levels). (Until 2026-11-29 a puff hid what it covered and rode a written curve.)
  // (Two grains of picture: 16 pixels across from far off, 32 for a puff that is large on the screen, so its lattice stays fine and does not read as a chessboard.)
  const SMOKE_GRAINS = [16, 32], SMOKE_NEAR = 0.1; // (near: a puff wider than a tenth of how far off it is)
  const smokePicture = (seed, lobes, inks, d, SMOKE_GRID) => model(({ rect }) => {
    const roll = (a, b) => { const v = Math.sin(a * 127.1 + b * 311.7 + seed * 74.7) * 43758.5453; return v - Math.floor(v); };
    const w = 1 / SMOKE_GRID;
    for (let j = 0; j < SMOKE_GRID; j++) {
      let from = 0, was = -1;
      for (let i = 0; i <= SMOKE_GRID; i++) {
        const x = (i + 0.5) * w - 0.5, y = (j + 0.5 - SMOKE_GRID / 2) * w;
        let tone = -1;
        if (i < SMOKE_GRID && smokeCover(smokeThrough(lobes, x, y), d) > screenAt(i + seed, j)) {
          let near = lobes[0], q = 9;
          for (const l of lobes) { const k = Math.hypot(x - l[0], y - l[1]) / l[2]; if (k < q) { q = k; near = l; } }
          const lit = ((near[0] - x) * 0.45 + (y - near[1]) * 0.9) / near[2] - q * 0.25 + (roll(j, i) - 0.5) * 0.12;
          tone = lit > 0.3 ? 2 : lit > -0.3 ? 1 : 0;
        }
        if (tone === was) continue;
        if (was >= 0) rect(from * w - 0.5, (j - SMOKE_GRID / 2) * w, 0, (i - from) * w, w, inks[was]);
        from = i; was = tone;
      }
    }
  });
  // 🌫️ On the card a puff is truly half-clear (2026-11-29, @jeffrey: "i want real transparency"): each pixel of its picture is laid over what is behind it by how much smoke a line of sight passes there, in eighths (lens-host.mjs reads the eighths out of the red: 2k added for (k - 1) eighths), never wholly solid, so the middle of a fresh puff is dense and its rim a breath, and a thinning one fades as a whole. The pictures are a step of thinning apart (SMOKE_FADE), so one fades into the next. They are drawn after all the world, the far ones first, since each is laid over what is already there. (Off the card nothing blends: there the lattice above stands in.)
  const SMOKE_FADE = 0.78, SMOKE_STEPS = 16, SMOKE_SOLID = 7; // (at most seven eighths)
  const smokeClear = (seed, lobes, inks, d, grid) => {
    const eighths = []; // an entry a rectangle, in the order laid
    const roll = (a, b) => { const v = Math.sin(a * 127.1 + b * 311.7 + seed * 74.7) * 43758.5453; return v - Math.floor(v); };
    const made = model(({ rect }) => {
      const w = 1 / grid;
      for (let j = 0; j < grid; j++) {
        let from = 0, was = -1;
        for (let i = 0; i <= grid; i++) {
          const x = (i + 0.5) * w - 0.5, y = (j + 0.5 - grid / 2) * w;
          let kind = -1;
          const k = i < grid ? Math.min(SMOKE_SOLID, Math.round(smokeCover(smokeThrough(lobes, x, y), d) * 8 + (roll(i, j) - 0.5) * 0.6)) : 0;
          if (k >= 1) {
            let near = lobes[0], q = 9;
            for (const l of lobes) { const n = Math.hypot(x - l[0], y - l[1]) / l[2]; if (n < q) { q = n; near = l; } }
            const lit = ((near[0] - x) * 0.45 + (y - near[1]) * 0.9) / near[2] - q * 0.25 + (roll(j, i) - 0.5) * 0.12;
            kind = k * 3 + (lit > 0.3 ? 2 : lit > -0.3 ? 1 : 0);
          }
          if (kind === was) continue;
          if (was >= 0) { rect(from * w - 0.5, (j - grid / 2) * w, 0, (i - from) * w, w, inks[was % 3]); eighths.push(Math.floor(was / 3)); }
          from = i; was = kind;
        }
      }
    });
    // (A rectangle is two triangles, six corners of six numbers: the red is the fourth.)
    eighths.forEach((k, n) => { for (let v = 0; v < 6; v++) made[(n * 6 + v) * 6 + 3] += 2 * (k + 1); });
    return made;
  };
  const smokeStepOf = (d) => Math.max(0, Math.min(SMOKE_STEPS - 1, Math.round(Math.log(Math.max(d, 1e-6)) / Math.log(SMOKE_FADE))));
  const smokeShown = []; // this frame's puffs, to be drawn at its end: [far, picture, x, y, z, wide, roll]
  let smokeAt = 0; // when the smoke was last stepped
  const smokeModel = (c, n, light = tint(c, 1.45)) => {
    const lobes = [[0, 0, 0.3]];
    for (let k = 0; k < 5; k++) { const a = (k / 5) * Math.PI * 2 + n * 1.3; lobes.push([Math.cos(a) * 0.2, Math.sin(a) * 0.2, 0.17 + 0.1 * lump(n, k)]); }
    const inks = [tint(c, 0.62), c, light];
    return { lattice: SMOKE_GRAINS.map((grain) => SMOKE.levels.map((d) => smokePicture(n, lobes, inks, d, grain))), clear: Array.from({ length: SMOKE_STEPS }, (_, k) => smokeClear(n, lobes, inks, SMOKE_FADE ** k, 20)) };
  };
  const smokes = [], smokeModels = [0x2b2d36, 0x3d404c, 0x565a68, 0x1d1f26, 0x6b3a3f].map((c, n) => smokeModel(c, n));
  const sprayCloud = new SprayCloud(), visor = new SprayVisor();
  const bowlDye = new BowlDye();
  let dyePipe, pipeCycle, washFilter, filterInk;
  // 🦷 An enemy with a body of its own (enemies.mjs): its KidLisp, compiled once for each stage of it, and drawn as a built thing is.
  const enemyBodies = new Map();
  // 😠 Its sprite for the crosshair (enemies.mjs `face`): its own if it has one, or else its body.
  const enemyFaces = new Map();
  const enemyFace = (kind, stage) => {
    const key = `${kind}:${stage}`;
    if (!enemyFaces.has(key)) {
      const record = ENEMIES[kind], at = record?.stages ? record.stages[stage] : record, source = at?.face || record?.face || at?.body;
      let made = null;
      try { made = source ? sourceGeometry({ name: `${record.name} face`, source }) : null; } catch { made = null; }
      enemyFaces.set(key, made);
    }
    return enemyFaces.get(key);
  };
  const markerFaces = new Map();
  function markerFace(kind, stage) {
    const key = kind + ':' + stage;
    if (!markerFaces.has(key)) {
      const face = enemyFace(kind, stage);
      markerFaces.set(key, face && profile(sourceFrame(face, 0).vertices, { cols: 10, rows: 10 }).pixels);
    }
    return markerFaces.get(key);
  }
  const enemyBody = (kind, stage) => {
    const key = `${kind}:${stage}`;
    if (!enemyBodies.has(key)) {
      const record = ENEMIES[kind], source = record?.stages ? record.stages[stage]?.body : record?.body;
      let made = null;
      try { made = source ? sourceGeometry({ name: record.name, source }) : null; } catch { made = null; }
      enemyBodies.set(key, made);
    }
    return enemyBodies.get(key);
  };
  // ✳️ One of rax's own symbols (symbols.mjs), eight squares a side, its top left at (left, top): each square `cell` across, with the dark of the screen's letters behind it one down and one over.
  const drawSymbol = (rect, name, left, top, cell, color = 0xffffff, shadow = true) => symbolSquares(name, color, (c, r, ink) => {
    if (shadow) rect(left + (c + 1) * cell, top - (r + 2) * cell, 0.000002, cell, cell, INK);
    rect(left + c * cell, top - (r + 1) * cell, 0, cell, cell, ink);
  });
  // 🕺 A body's rig (2026-11-28, @jeffrey: "more physical ragdoll sway … actual foot stepping in dynamic direction / hip turning … like a gta character rig"). What a body is doing is read from where it is drawn each frame, and kept from frame to frame: its hips, its lean, its bob, its twist, and its feet, each of which stays where it is put down until it is lifted (2026-11-29: "so we dont ever get weird 'slidey' issues"). The sums are gait.mjs's (stepRig, standOf), where a test runs them too.
  const rigs = new Map();
  const rigOf = (key, p, now, bank = null) => {
    let r = rigs.get(key);
    if (!r || now < r.at || now - r.at > 400) { r = newRig(p, now); rigs.set(key, r); if (rigs.size > 64) rigs.delete(rigs.keys().next().value); }
    return stepRig(r, p, now, bank);
  };
  const streetMarks = [], splashModels = [0x8f1119, 0x7a0c14, 0xb5151f, 0x5e0810].map((c) => model(({ box }) => box(0, 0, 0, 0.42, 0.42, 0.42, c, c, c))); // 🏙️ what a fall leaves on the street, and what it throws up there
  const sparkles = [],
    partCounts = new Map();
  // 🚁 A drone that is no longer there went in a puff of its own grey (it took its body, or left).
  const HEAD_BITS = [0xb3202a, 0x7d141c, 0xb3202a, 0xf2f2f2, 0x10131c, 0xfff3c4].map((c) => model(({ box }) => box(0, 0, 0, 0.13, 0.13, 0.13, c, c, c)));
  // (They fly as gore's pieces: gib-bit0 … gib-bit5.)
  const HEAD_PARTS = HEAD_BITS.map((m, k) => (goreModels[`gib-bit${k}`] = m, `bit${k}`));
  const stageFlag = new StageFlag();
  const drawPole = createBowlPole(model,MATERIAL.metal);
  const rcView=makeRCView();
  let rcSurface,rcLens,rcCamera,rcDrawing=false,rcAt=-Infinity,rcId=null,rcFeed=0;
  const flagMast = model(({ box }) => buildFlagMast(box));
  const radioTurn = STAGE_RADIO.yaw * Math.PI / 180;
  const antenna = { x: STAGE_RADIO.x + .09, y: STAGE_RADIO.faceY + .84, z: STAGE_RADIO.z + .49 };
  const tabletopRadio = model(({ box }) => buildRadioTable(box));
  // Only the diaphragm travels. Each mesh shares the bolted rim and changes the
  // depth of the paper cone and dust cap according to signed speaker pressure.
  const speakerCones = Array.from({ length: 33 }, (_, index) => model(({ quad, tri }) => {
    const excursion = (index - 16) / 16 * .044;
    const rings = [[.225, -.025], [.206, -.049], [.185, -.047], [.077, -.007 + excursion], [.048, -.022 + excursion]];
    const colors = [0xa5aebb, 0x29323b, 0x60727c, 0x879ba1];
    const point = ([r, z], i) => [Math.cos(i * Math.PI / 12) * r, Math.sin(i * Math.PI / 12) * r, z];
    for (let i = 0; i < 24; i++) {
      const angle = (i + .5) * Math.PI / 12;
      for (let r = 0; r < rings.length - 1; r++) {
        const dr = rings[r][0] - rings[r + 1][0], dz = rings[r + 1][1] - rings[r][1];
        const light = .62 + (.4 * dr + .48 * Math.sin(angle - .45) * dz) / Math.hypot(dr, dz);
        quad(point(rings[r], i), point(rings[r], i + 1), point(rings[r + 1], i + 1), point(rings[r + 1], i), tint(colors[r], light));
      }
      tri(point(rings[4], i), point(rings[4], i + 1), [0, 0, -.039 + excursion], 0xb7c4c8);
    }
  }));
  const poolGrille = model(({ box, small }) => {
    small('POOL', 0, 2.88, -.05, .078, 0x68efff);
    for (let i=0; i<4; i++) box(0, -2.65-i*.19, -.05, 1.57, .07, .05, 0x37455c);
  });
  const skySlices = []; // (the live waveform on its way down to the needle)
  let sliceAt = -Infinity;
  const transportRing = model(({quad}) => {
    for (let j = 0; j < 24; j++) {
      const a = j * Math.PI / 12, b = (j + .74) * Math.PI / 12;
      const edge = (angle,r) => [r*Math.cos(angle), 0, r*Math.sin(angle)];
      quad(edge(a,1), edge(b,1), edge(b,.94), edge(a,.94), 0xa8e6eb);
    }
  });
  const cleanPad = model(({box}) => buildCleanPad(box));
  const cleanLabel = model(({small}) => small('CLEAN', 0, 0, 0, .055, 0x183e48));
  const schemePedestal = model(({box}) => buildSchemeSwitch(box, schemeSwitchFor('practice', BARE_STAGE)));
  const schemeSigns = new Map(SCHEME_ROWS.map(active => [active.mode, model(({box, small}) => {
    box(0, 0, .006, .91, .545, .01, 0x182b31);
    for (const row of SCHEME_ROWS) {
      const current = row === active;
      if (current) box(0,row.offset,0,.87,.105,.004,0x275c52);
      small(row.label,0,row.offset+.025,-.007,.0115,current ? 0xabffe0 : 0xf0dcaf);
      if (current) small('>',-.39,row.offset+.025,-.007,.0115,0xabffe0);
    }
  })]));
  const platformModels = new WeakMap();
  function waveDecks(boards) {
    if (!platformModels.has(boards)) platformModels.set(boards, model(({box}) => {
      for (const b of boards) {
        const cx=(b.xMax+b.xMin)/2, cz=(b.zMax+b.zMin)/2, w=b.xMax-b.xMin, d=b.zMax-b.zMin;
        const corners=[[b.xMin,b.zMin],[b.xMax,b.zMin],[b.xMax,b.zMax],[b.xMin,b.zMax]];
        const topSkin={texture:stoneMaterial,uv:corners.map(([x,z])=>{
          const [u,v]=platformUV(b,x,z);
          return [u+2*deckIndex(b),v];
        })};
        box(cx,(b.yMax+b.yMin)/2,cz,w,b.yMax-b.yMin,d,b.color,0x344552,0xe0e7eb,topSkin);
        const ink = b.wavePlatform==='deck' ? 0xc4ac79 : 0xa2dcde;
        for (const side of [-1,1]) {
          box(cx,b.yMax+.008,cz+side*(d/2-.1),w-.10,.014,.07,ink);
          box(cx+side*(w/2-.1),b.yMax+.008,cz,.07,.014,d-.10,ink);
        }
      }
    }));
    return platformModels.get(boards);
  }
  const elevatorDoor = model(({box}) => box(0,0,0,.84,.06,1.36,0x798599,0x485363,0x556676));
  const nadeTable = model(({box}) => buildNadeTable(box));
  const gearTable = model(({box}) => buildGearTable(box)); // 🎧
  const nadeFlash = model(({box}) => {
    box(0, 0, 0, .25, .25, .25, 0xfff6bd);
    for (const [w,h,d] of [[1,.065,.065],[.065,1,.065],[.065,.065,1]]) box(0,0,0,w,h,d,0xffd876);
  });
  const reducedMotion = typeof matchMedia === 'function' && matchMedia('(prefers-reduced-motion: reduce)');
  const gunRack = model(({ box }) => buildGunRack(box));
  const flameChips = [0xfff1ae, 0xff992b, 0xf44825].map(c => model(({ box }) => box(0, 0, 0, 0.07, 0.13, 0.07, c, c, c)));
  const goldSparks = [0xffbf17,0xffed76,0xffffff].map(c=>model(({box})=>box(0,0,0,.046,.103,.046,c,c,c)));
  const steelSparks = [0xffeb8b,0xffffff,0x65eaff,0xff81ac].map(c=>model(({box})=>box(0,0,0,.022,.08,.022,c,c,c)));
  const DRONE_PUFF = [0xd0d4e0, 0x8b90a0, 0xffffff, 0x69bfff].map((c) => model(({ box }) => box(0, 0, 0, 0.09, 0.09, 0.09, c, c, c)));
  let dronesWere = new Map();
  const waterMotion = new WaterMotion();
  lensWater.dye = waterMotion.dye = bowlDye;
  function burstColor(x, y, z, count, models) {
    const born = performance.now();
    for (let i = 0; i < count && sparkles.length < 400; i++) {
      const a = Math.random() * Math.PI * 2, speed = 0.4 + Math.random() * 0.8;
      sparkles.push({ x, y, z, vx: Math.cos(a) * speed, vy: 2 + Math.random() * 2, vz: Math.sin(a) * speed,
        spin: (Math.random() - 0.5) * 6, born, life: 700 + Math.random() * 700, model: models[i % models.length] });
    }
  }
  function burst(x, y, z, count = 14, spread = 1) {
    const born = performance.now();
    for (let i = 0; i < count && sparkles.length < 400; i++) {
      const a = Math.random() * Math.PI * 2,
        speed = (0.8 + Math.random() * 1.6) * spread;
      sparkles.push({
        x, y, z,
        vx: Math.cos(a) * speed,
        vy: 1.5 + Math.random() * 2.5 * spread,
        vz: Math.sin(a) * speed,
        spin: (Math.random() - 0.5) * 8,
        born,
        life: 600 + Math.random() * 600,
        model: sparkModels[i % sparkModels.length],
      });
    }
  }
  const effects = [];
  const rocketBursts = [];
  const soldierGesture = new Map();
  // 🎯 Damage numbers off a struck target: they rise and fade (match.mjs strike).
  const pops = [];
  const POP_MS = 900;
  // Keep the sockets fixed on the face. Cache pupil positions in seven steps per axis.
  const eyeModels = new Map();
  const reactions = new Map();
  function eyes(dx, dy, h, mouth, light, p, spriteRect, converge) {
    const pop = p.pop, lens = p.sunglasses && lensFor(p.sunglasses);
    const xStep = Math.round(clamp(dx, -1, 1) * 3), yStep = Math.round(clamp(dy, -1, 1) * 3);
    const key = !spriteRect && `${xStep}|${yStep}|${h}|${mouth}|${light}|${!!pop}|${converge}|${lens?.name || ''}`;
    const cached = key && eyeModels.get(key);
    if (cached) return cached;
    function paint(rect,box) {
      avatarFace(rect, xStep, yStep, h, mouth, light, INK, PAPER, converge);
      if (pop) popOnFace(rect);
      if (lens && !(spriteRect && lens.translucent)) sunglassesOnFace(rect,lens,box);
    }
    if (spriteRect) return paint(spriteRect);
    if (eyeModels.size >= 512) eyeModels.delete(eyeModels.keys().next().value);
    const m = model(mesh => paint(lens?.translucent ? paneRect(mesh) : mesh.rect,mesh.box));
    eyeModels.set(key, m);
    return m;
  }
  const blinking = (now, seat) => (now + seat * 1700) % 4200 < 130;
  // Where a player's eyes point: up/down with their aim; your own also glance
  // with your turning. Squint when just hurt, shut on a blink.
  // 🙇 A head nods with where its body looks (2026-12-10, @jeffrey: "their heads would look via their cursor looking down"): the neck takes six tenths of the aim's pitch, down to
  // about 49° and up to 26°, the eyes the rest (eyeFor), and looking far down rounds the upper back too (fleshBreathe's `look`).
  const wrapRad = (a) => a - Math.round(a / (2 * Math.PI)) * 2 * Math.PI;
  const elbowDrop = grip => grip?.socket === roxGrip || grip?.socket === roxGrip.support ? 1.3 * grip.reach : 0;
  const attachedGrip = (grip) => !!(grip?.socket && grip.reach === 1);
  // (Each body's drawn yaw, in degrees, chasing its aim: still within 35° of it, then round on a critically damped spring; at once when `square`.)
  const bodyYaws = new Map();
  function bodyYawOf(key, p, now, square) {
    let b = bodyYaws.get(key);
    if (!b || now - b.at > 500) { b = { yaw: p.yaw, v: 0, at: now }; bodyYaws.set(key, b); if (bodyYaws.size > 96) bodyYaws.delete(bodyYaws.keys().next().value); }
    const dt = Math.min(0.05, Math.max(0, (now - b.at) / 1000)); b.at = now;
    let gap = p.yaw - b.yaw; gap -= Math.round(gap / 360) * 360;
    if (Math.abs(gap) > 150) { b.yaw = p.yaw - Math.sign(gap) * 150; gap = Math.sign(gap) * 150; } // (never more than a head can follow)
    const slack = square ? 0 : 35, over = gap > slack ? gap - slack : gap < -slack ? gap + slack : 0, w = 2 * Math.PI * (square ? 5 : 1.6);
    const c = b.v - w * over, decay = Math.exp(-w * dt);
    b.yaw += over + (c * dt - over) * decay;
    b.v = (b.v - w * c * dt) * decay;
    return b.yaw;
  }
  let eyeAim = null; // Normalized pointer position, positive right and up in the portrait.
  function eyeFor(p, i, now, faceState, mouth, light, style, spriteRect, converge = 0) {
    const lens=p.sunglasses && lensFor(p.sunglasses);
    if (style?.hideEyes || (lens?.opacity && !lens.translucent)) return eyes(0, 0, 0, mouth, light, p, spriteRect);
    const pitched = ((p.lookPitch ?? p.pitch ?? 0) + headNod(p.pitch) * 180 / Math.PI) / 40;
    const own = faceState && i === faceState.seat, aim = own && eyeAim;
    const dy = aim ? aim.y : pitched;
    const turn = wrapRad(((p.lookYaw ?? p.yaw) - p.yaw) * Math.PI / 180);
    const dx = aim ? aim.x : turn / (Math.PI / 4) - (own ? (faceState.turn || 0) * 1.4 : 0);
    const hurt = mouth === 'wince';
    const h = hurt ? 0.02 : blinking(now, i) ? 0.012 : 0.07;
    return eyes(dx, dy, h, mouth, light, p, spriteRect, converge);
  }
  const metalSkins = new WeakMap();
  const objectModels = new WeakMap(),
    previewModels = new Map();
  let promptKey, promptModel;
  const trickNotice = {};
  const bounceKeep = {};
  let bounceInk;
  let presenceKey, presenceModel;
  let clockSecond, clockText, clockTime, clockDate, askCache;
  let ringKey, ringModel, devKey, devModel, fpsKey, fpsModel, netKey, netModel, netText;
  let netSince = null; // When the connection went down, for the log's typing.
  // 🔭 The lens: how much of it (1: straight lines near the edge bow a good deal), and how much larger the middle is drawn under all of it. It is done to the finished picture on the card (lens-host.mjs): corner by corner it could not keep two things that lie on one another in order, and holes opened in them.
  let lensNow = null, radioLook = null; // what the card is told of the lens this frame
  // 🪶 Anti-aliasing: the world drawn twice as fine each way as it is shown, and averaged (lens-host.mjs). ?aa=1 turns it off, ?aa=3 is finer still.
  const AA = (() => { const q = typeof location !== 'undefined' ? new URLSearchParams(location.search) : null; return q?.has('aa') ? Math.max(1, Math.min(3, Number(q.get('aa')) || 1)) : 1; })();
  // 👁️ How much of the picture, from its middle out, is drawn at full sharpness (lens-host.mjs); ?fovea=0 draws all of it so, ?fovea=0.3 a smaller middle.
  const FOVEA = (() => { const q = typeof location !== 'undefined' ? new URLSearchParams(location.search) : null; return q?.has('fovea') ? Math.max(0, Math.min(0.9, Number(q.get('fovea')) || 0)) : null; })();
  // 🎞️ Floaters in world glass, film grain otherwise (lens-host.mjs), not the HUD (2026-12-03, @jeffrey: "smoother, less pixelated … and more roughed up"): how strong at its strongest, in the middle greys. An FF1 has it lighter, its picture being drawn smaller and stretched to the TV; a headset none. ?grain=0 turns it off.
  // ☀️ The world's faces are lit by the sun and the sky as real ones are (lens-host.mjs LIT, whose word this is; ?lit=0: the painted light alone), so the sun's way goes to the hosts every frame.
  const LIT = typeof location !== 'undefined' && new URLSearchParams(location.search).get('lit') !== '0';
  const GRAIN = (() => { const q = typeof location !== 'undefined' ? new URLSearchParams(location.search) : null; return q?.has('grain') ? Math.max(0, Math.min(0.2, Number(q.get('grain')) || 0)) : 0.04; })();
  // 🌈 How far a wide lens parts red from blue at the picture's corners, in the screen's pixels (2026-12-03, @jeffrey: "and lens effects"): nothing in the middle half. ?chroma=0 takes it away.
  const CHROMA = 1.1;
  // 🪡 How wide, in the world picture's pixels, the thinnest thing is drawn (project.mjs `thin`): a rail or a rung far off is widened to it rather than broken into dashes as it falls between pixels. ?thin=0 turns it off. The bowl rail widens at its joints even on an FF1. ?thin=1.5 widens more.
  const THIN = (() => { const q = typeof location !== 'undefined' ? new URLSearchParams(location.search) : null; return q?.has('thin') ? Math.max(0, Math.min(3, Number(q.get('thin')) || 0)) : 1.2; })();
  let cost = 0; // milliseconds a frame's drawing takes on this machine, eased
  let plain = 0;
  const quality = new FrameQuality();
  let lensFull = 0; // how full of triangles the last frame was, 0 to 1: the lens halves edges less finely when it runs high
  // Standalone Rax uses the prompt's default. Split TV views follow the first seat.
  const defaultDensity = defaultPixelDensity();
  const savedDensity = () => {
    if (!apart) return savedPixelDensity(ff1Player);
    const saved = parseFloat(tvWindow().acDensity);
    return Number.isFinite(saved) && saved > 0 ? saved : null;
  };
  const acDensity = () => {
    const saved = savedDensity();
    if (saved !== null) return saved;
    if (ff1Player) {
      const tv = tvWindow();
      return Math.max(0.5, Math.min(8, Math.min(tv.innerWidth, tv.innerHeight) / 360));
    }
    return defaultDensity;
  };
  const frameChart = createFrameChart();
  let playChart = null, chartMesh = null;
  let idleWarning = null;
  let watchDescription = null;
  let lastChartFrame = null, statusDescription = null, statusPaintAt = -Infinity;
  let statusPane = null;
  let lastDrillResult = null, drillResultAt = -Infinity;
  let schemeKey = null, schemeAt = -Infinity, schemeInk = null, karaokeInk = null, obbyClock = null;

  // 📐 The axes' colours, as in any 3D tool: x red, y green, z blue.
  let panelTop = null;
  let objectHintSpans = null; // What the highlighted object offers, drawn at the object.
  let previousRegions = [], screenFrame = null, frameLayoutKey = '', handleRect = null, micRect = null, broadcastRect = null;
  let wallDrawn = null, wallBeside = null; // 📺 the TV wall's last mesh, kept until a line, a count or the layout changes, and the room beside the title
  const overlayBounds = new WeakMap();
  let headsetRects = [];
  let wristHitBox = null;
  let mouseLookRect = null;
  let chatVoxBoxes = []; // 🗣️ the speaker chips after voiced chat lines, as fractions of the picture (y down): [{ x0, x1, y0, y1, line }]
  const voxInk = (name) => { const [r, g, b] = VOX_INKS[name]; return (r << 16) | (g << 8) | b; };
  let tapControlsVisible = false, keymapOpenedAt = -Infinity, sightDragged = false; // (`sightDragged`: the free cursor has been dragged this visit, so its next word is the double-click)
  // 🧭 No stack of keys in the corner (2026-12-03, @jeffrey: "less of a stack of buttons in corner … nothing in corner other than the tricks"): a key is said where it acts, while it does. Coming in, a short line says how to move and where the rest are (the wrist), and goes; getting on a bike its keys stand a few seconds; the jump's tip comes after a run, a few times.
  // 🎨 A drone's name in colours of its own (2026-12-03, @jeffrey: "the drone needs its own name colors"): a run of hues from the name itself, the same every time; and a handle's in exactly its own, one a character of "@handle" as AC keeps them ("the handle colors in bottom left should be true to users handle"), its colours not shifted onto the drone's name before it.
  const droneColors = (name) => {
    let h = 0;
    for (const ch of String(name)) h = (h * 31 + ch.charCodeAt(0)) >>> 0;
    const base = h % 360;
    return [...String(name)].map((_, i) => {
      const hue = ((base + i * 38) % 360) / 60, c = 0.5, m = 0.45, x = c * (1 - Math.abs((hue % 2) - 1));
      const rgb = hue < 1 ? [c, x, 0] : hue < 2 ? [x, c, 0] : hue < 3 ? [0, c, x] : hue < 4 ? [0, x, c] : hue < 5 ? [x, 0, c] : [c, 0, x];
      const [r, g, b] = rgb.map((v) => Math.round((v + m) * 255));
      return { r, g, b };
    });
  };
  const handleColorsOf = (handle, colors) => (Array.isArray(colors) && colors.length ? colors.slice(0, String(handle).length + 1) : null) || [];
  const codeTags = []; // 🏷️ (this frame's $codes over things: loose guns, enemies)
  const tagFaces = new Map(), hitFlash = new Map(); // 🔤 (each label's face last frame, by what it names; 🩹 each enemy's hits left as last seen, and when they last fell)
  let seatedAt = null, bikedAt = null, runTips = 0, runTipAt = -Infinity, introRows = null, movedAt = -Infinity;
  const recentControls = {};
  let daylight = false, displayHint = '', displayHintUntil = 0;
  const tried = { jump: false, duck: false }; // (what the moving hints have seen done, this visit)
  // 🧭 (A drone's keys are timed from `dronedAt`; `crossRows` are what is locked on or aimed at says, under the crosshair, at `reticleFoot`, where the crosshair's own words end this frame.)
  let dronedAt = null, crossRows = null, reticleFoot = null;
  let flightDash = null, boardDash = null;
  let cornerRect = null; // The prompt label, in buffer pixels from the top left.
  let sideBank = 0;
  let lastEye = null; // Where the camera stood last frame, for the cursor's aim ray.
  let natural = null; // 🖥️ The picture's scale last frame before any zoom a camera asked for: what going in to a screen works its own zoom from (dock.mjs).
  let snow = null, snowAt = 0; // The room's falling snow.
  let orbitAngle = 0, spinAt = null, flightTurn = null;
  let orbitWas = 0, wasHoming = false; // (which way the far view is going: home to the prompt's corner, or in)
  let orbitZoom = 1; // The curtain view's picture scale (below 1 shrinks it).
  let motes = null, motesAt = 0; // the air's own motes
  const moteStops = new MoteGrid(moteBlocked);
  const rainImpacts = new Float32Array(520 * 3);
  let rain = null, rainAt = 0; // The rain that falls when it rains in Los Angeles.
  const veiled = []; // this frame's half-clear rain and snow, laid over the world at its end (after the smoke)
  let inviteRect = null, qrRect = null, qrURL = null; // The aimed object's code tag, a button.
  let triggerAt = null; // 🔫 where the gun's card was last drawn, in the picture's pixels
  let pairAt = null; // 📱 Hit area of the current sign-in code and its address.
  let inviteMesh = null;
  let qrModel = null; // Retain the tag until its code or pixel dimensions change.
  // One frame fits every four-metre standing screen, including those whose
  // KidLisp program is still loading.
  const fingerBone = model(({ box }) => box(0, 0, 0.5, 0.28, 0.28, 1, 0x51e3ee, 0x269baa));
  const fingertip = model(({ box }) => box(0, 0, 0, 1, 1, 1, 0xffffff));
  // An arm that reaches: a seat-coloured bar a metre long from its near end, drawn at the length it must be.
  const arms = new Map();
  const armOf = (i) => { const c = seatColor(i); if (!arms.has(c)) arms.set(c, model(({ box }) => box(0, 0, 0.5, 0.2, 0.24, 1, c, INK, PAPER))); return arms.get(c); };
  const armBar = model(({ box }) => box(0, 0, 0.5, 0.2, 0.2, 1, 0xf2f2f2, 0xcfcfcf, 0xe2e2e2));
  // 👹 A head, four ways: jaw shut or open, and the fire inside it low or high (seen through its eyes and the back of its mouth). Meaner than it was: slanted brows, a wider mouth, teeth above and below.
  const biteWarning = model(({ box }) => {
    const amber = 0xffbc28;
    box(0, 0.13, 0, 0.12, 0.31, 0.12, amber, amber, amber);
    box(0, -0.15, 0, 0.12, 0.10, 0.12, amber, amber, amber);
  });
  const enemyArrivalMesh = model(({ box }) => {
    for (let i = 0; i < 8; i++) {
      const angle = i * Math.PI / 4, ink = i % 2 ? 0x81fff2 : 0xb59aff;
      box(Math.sin(angle) * 0.9, (i % 3 - 1) * 0.24, Math.cos(angle) * 0.9, 0.33, 0.045, 0.12, ink, ink, ink);
    }
  });
  const enemyHeads = [0, 1, 2, 3].map((n) => wearAll(model(({ box }) => {
    const open = n >= 2, glow = n % 2 ? 0xfff07a : 0xff8a1e, gape = open ? 0.13 : 0.06, low = -0.085 - (open ? 0.035 : 0);
    box(0, 0, 0, 0.3, 0.34, 0.3, 0xb3202a, 0x7d141c, 0x991a23);
    for (const s of [-1, 1]) {
      box(s * 0.075, 0.055, 0.152, 0.075, 0.06, 0.01, glow, glow, glow); // an eye, lit from inside
      box(s * 0.075, 0.05, 0.158, 0.022, 0.04, 0.004, 0x10131c, 0x10131c, 0x10131c); // its slit
      box(s * 0.105, 0.105, 0.158, 0.05, 0.022, 0.006, 0x4a0b10, 0x4a0b10, 0x4a0b10); // the brow, outer end high
      box(s * 0.05, 0.088, 0.158, 0.05, 0.022, 0.006, 0x4a0b10, 0x4a0b10, 0x4a0b10); // …inner end low: a scowl
      box(s * 0.16, 0.19, 0, 0.05, 0.07, 0.05, 0x7d141c, 0x5c0e14, 0x7d141c); // a horn
    }
    box(0, low, 0.152, 0.23, gape, 0.01, 0x10131c, 0x10131c, 0x10131c); // the mouth
    box(0, low, 0.156, 0.15, gape * 0.5, 0.004, glow, glow, glow); // the fire at the back of it
    for (const x of [-0.085, -0.03, 0.03, 0.085]) {
      box(x, low + gape / 2 - 0.016, 0.16, 0.034, 0.032, 0.004, 0xf2f2f2, 0xf2f2f2, 0xf2f2f2); // teeth above
      box(x + 0.027, low - gape / 2 + 0.014, 0.16, 0.03, 0.028, 0.004, 0xe0e0e0, 0xe0e0e0, 0xe0e0e0); // …and below, between them
    }
  }), MATERIAL.flesh, 0.34));
  const HEAD_TRAIL = [0xff3b3b, 0xff8a1e, 0xffe066, 0x7dff7a, 0x51e3ee, 0xb46bff, 0xff6ad5].map((c) => model(({ box }) => box(0, 0, 0, 0.1, 0.1, 0.1, c, c, c)));
  const peerReticles = new Map();
  // ✨ A thing's outline: the twelve edges of each of its parts, a hair proud of the part, as thin bars. Made once for each version of each thing, in two colours to breathe between.
  const outlines = new Map(), rideOutlines=new Map();
  function rideOutline(type,lit) {
    if(!rideOutlines.has(type)) rideOutlines.set(type,{id:type,version:1,
      geometry:sourceGeometry({name:type,source:BOARD_ASSETS[type] ? boardSource(type) : rideSource(type)})});
    return outlineOf(rideOutlines.get(type),lit);
  }
  function outlineOf(object, lit) {
    const key = `${object.id}@${object.version}:${lit}`;
    if (!outlines.has(key)) {
      if (outlines.size > 64) outlines.clear();
      const color = [0xffe066, 0xffffff, 0x00ffff, 0xff3fa4][lit] ?? 0xffe066, t = 0.014, proud = 0.012;
      outlines.set(key, model(({ box }) => {
        for (const b of object.geometry?.boxes || []) {
          const c = Math.abs(Math.cos(b.roll || 0)), s = Math.abs(Math.sin(b.roll || 0));
          const w = b.w * c + b.h * s + 2 * proud, h = b.h * c + b.w * s + 2 * proud, d = b.d + 2 * proud;
          for (const sy of [-1, 1]) for (const sz of [-1, 1]) box(b.x, b.y + (sy * h) / 2, b.z + (sz * d) / 2, w + t, t, t, color, color, color); // the four along x
          for (const sx of [-1, 1]) for (const sz of [-1, 1]) box(b.x + (sx * w) / 2, b.y, b.z + (sz * d) / 2, t, h + t, t, color, color, color); // …along y
          for (const sx of [-1, 1]) for (const sy of [-1, 1]) box(b.x + (sx * w) / 2, b.y + (sy * h) / 2, b.z, t, t, d + t, color, color, color); // …along z
        }
      }));
    }
    return outlines.get(key);
  }
  const clockHands = (PLAIN_ROOF ? [[0.62, 0xf6f1e2, 0xbdb8aa, 0.3], [0.4, 0xf6f1e2, 0xbdb8aa, 0.3], [0.16, 0xff4b55, 0xb5252e, 0.2]] : [[0.5, 0x10131c, 0x10131c, 0.04], [0.3, 0x10131c, 0x10131c, 0.04], [0.12, 0xd9363e, 0xd9363e, 0.04]]).map(([w, c, side, deep]) => model(({ box }) => box(0, 0.5, 0, w / 4, 1, deep, c, side, c))); // (on a plain roof: pale bars a hand deep, standing off the picture behind them)
  // 👻 A ghost's head is seen through: nothing here is drawn half-clear, so it is made of its edges alone (twelve thin pale bars), the room showing between them, with a thin visor band across the front and two small lights for eyes.
  const xrReticle = model(({ box }) => {
    const c = 0x00ffff, half = 0.045, arm = 0.022, t = 0.005;
    for (const sx of [-1, 1]) for (const sy of [-1, 1]) {
      box(sx * (half - arm / 2), sy * half, 0, arm, t, t, c, c, c);
      box(sx * half, sy * (half - arm / 2), 0, t, arm, t, c, c, c);
    }
    box(0, 0, 0, t * 1.6, t * 1.6, t, 0xffffff, 0xffffff, 0xffffff);
  });
  const ghostHead = model(({ box }) => {
    const w = 0.17, h = 0.21, d = 0.19, t = 0.012, pale = 0xdfe6f5, cz = -0.02;
    for (const sy of [-1, 1]) for (const sz of [-1, 1]) box(0, (sy * h) / 2, cz + (sz * d) / 2, w + t, t, t, pale, pale, pale);
    for (const sx of [-1, 1]) for (const sz of [-1, 1]) box((sx * w) / 2, 0, cz + (sz * d) / 2, t, h + t, t, pale, pale, pale);
    for (const sx of [-1, 1]) for (const sy of [-1, 1]) box((sx * w) / 2, (sy * h) / 2, cz, t, t, d + t, pale, pale, pale);
    // (More of a wire frame: a ring round its middle each way, so it reads as a cage and turns as one.)
    for (const sz of [-1, 1]) box(0, 0, cz + (sz * d) / 2, w, t * 0.7, t * 0.7, pale, pale, pale);
    for (const sx of [-1, 1]) box((sx * w) / 2, 0, cz, t * 0.7, t * 0.7, d, pale, pale, pale);
    for (const sy of [-1, 1]) { box(0, (sy * h) / 2, cz, t * 0.7, t * 0.7, d, pale, pale, pale); box(0, (sy * h) / 2, cz, w, t * 0.7, t * 0.7, pale, pale, pale); }
    for (const sz of [-1, 1]) box(0, 0, cz + (sz * d) / 2, t * 0.7, h, t * 0.7, pale, pale, pale);
    for (const y of [0.05, -0.01]) box(0, y, 0.078, 0.165, 0.008, 0.008, 0x8b90a0, 0x8b90a0, 0x8b90a0); // the visor: its upper and lower edge only
    box(-0.04, 0.02, 0.08, 0.03, 0.02, 0.004, 0x51e3ee, 0x51e3ee, 0x51e3ee); // two small lights for eyes
    box(0.04, 0.02, 0.08, 0.03, 0.02, 0.004, 0x51e3ee, 0x51e3ee, 0x51e3ee);
  });
  const handEdge = model(({ box }) => box(0, 0, 0.5, 0.09, 0.09, 1, 0x51e3ee, 0x269baa));
  // ✊ A closed hand is drawn amber, and both closed (the world held) a hot pink, thicker, with a bar from fist to fist: what the hands are doing is seen, by their owner and by the room.
  const handEdgeFist = model(({ box }) => box(0, 0, 0.5, 0.12, 0.12, 1, 0xffb000, 0xb87a00));
  const handEdgeHold = model(({ box }) => box(0, 0, 0.5, 0.16, 0.16, 1, 0xff3fa4, 0xb0206c));
  const holdBar = model(({ box }) => box(0, 0, 0.5, 0.02, 0.02, 1, 0xff3fa4, 0xb0206c));
  // The edge each hand of a pair is drawn with, and the two fists' holds when both are closed.
  function handInks(hands, k = 1) {
    const holds = hands.map((h) => fistOf(h, k)), both = hands.length === 2 && holds.every(Boolean);
    return { edges: holds.map((f) => (both ? handEdgeHold : f ? handEdgeFist : handEdge)), bar: both ? holds : null };
  }
  const controllerStem = model(({ box }) => box(0, 0, 0.5, 0.18, 0.18, 1, 0x51e3ee));
  // 🖐️ The wrist slate: what the corner of the screen says at a desk (who you
  // are, where, your deaths and braincells, the link) on a small card over the
  // left wrist, turned to the eye, with the view it will change to written at
  // its foot: poke it with the other hand (client.mjs) for the next one — full
  // size, the room on a table, or beside one of the bodies in the room.
  const slates = new Map();
  function slateModel(lines) {
    const key = JSON.stringify(lines);
    let m = slates.get(key);
    if (!m) {
      const u = 0.001, rowH = 0.012, wide = Math.max(...lines.map(([t]) => t.length)) * 6 * u + 0.012, tall = lines.length * rowH + 0.008;
      m = model(({ rect: worldRect, text: glyphs }) => {
        const rect = (x, y, z, w, h, c) => worldRect(-x - w, y, z, w, h, c);
        // (A frame, not a plate: nothing stands behind or before the words whichever way the card faces.)
        for (const [x, y, w, h] of [[-wide / 2, 0, wide, u], [-wide / 2, tall, wide, u], [-wide / 2, 0, u, tall], [wide / 2 - u, 0, u, tall + u]]) rect(x, y, 0, w, h, 0x51e3ee);
        lines.forEach(([t, color], i) => drawSpans({ rect, text: glyphs }, [{ text: t, color }], 0, tall - 0.003 - i * rowH, u, { step: 0.0002, shadow: null }));
      });
      if (slates.size > 64) slates.clear();
      slates.set(key, m);
    }
    return m;
  }
  function drawSlate(xr, eye, lines) {
    const wrist = wristOf(xr);
    if (!wrist || !lines.length) return;
    const k = 1 / (xr.table?.scale || 1);
    const x = eye.x + wrist.x * k, y = eye.y + (wrist.y + SLATE_LIFT - 0.03) * k, z = eye.z + wrist.z * k;
    // (Turned to the eye whole, up and down as well as round: its back is along the line from the eye to it.)
    const dx = x - eye.x, dy = y - eye.y, dz = z - eye.z;
    projector.draw(slateModel(lines), x, y, z, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), k);
  }
  // 🖐️ Happy hands (AC's hand notation, lib/hand.mjs): each fingertip wears its letter, t i m o p from the thumb to the little finger (read across two open hands: pomit timop), on a dot of that finger's colour. `at` is a tip in the room's metres, `k` how many times life size the hand stands.
  const TIMOP = [['t', 0x00aac8], ['i', 0x4b0082], ['m', 0xff00ff], ['o', 0xffa500], ['p', 0xffc0cb]];
  const tipDots = TIMOP.map(([, color]) => model(({ box }) => box(0, 0, 0, 1, 1, 1, color)));
  const tipLetters = TIMOP.map(([letter]) => model(({ rect: worldRect, text: glyphs }) =>
    drawSpans({ rect: (x, y, z, w, h, c) => worldRect(-x - w, y, z, w, h, c), text: glyphs }, [{ text: letter, color: 0xffffff }], 0, 0.012, 0.0012, { step: 0.0002, shadow: null })));
  function drawTips(fingers, eye, at, k) {
    fingers.forEach((chain, f) => {
      const tip = chain.at(-1);
      if (!tip || f > 4) return;
      const p = at(tip), size = 2.2 * (tip.radius || 0.008) * k;
      projector.draw(tipDots[f], p.x, p.y, p.z, 0, 0, size);
      // (The letter stands just over the tip, turned whole to the eye, as the wrist card is.)
      const y = p.y + 0.012 * k, dx = p.x - eye.x, dy = y - eye.y, dz = p.z - eye.z;
      projector.draw(tipLetters[f], p.x, y, p.z, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), k);
    });
  }
  function drawHands(xr, eye) {
    // (On a table the room is small, so the hands are drawn that many times larger and further, to be their own size in the picture.)
    const k = 1 / (xr.table?.scale || 1);
    const segment = (a, b, mesh) => {
      if (!a || !b) return;
      const dx = b.x-a.x, dy = b.y-a.y, dz = b.z-a.z, length = Math.hypot(dx, dy, dz);
      if (length < 0.001) return;
      projector.draw(mesh, eye.x+a.x*k, eye.y+a.y*k, eye.z+a.z*k, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), length*k);
    };
    const point = (p, size) => projector.draw(fingertip, eye.x+p.x*k, eye.y+p.y*k, eye.z+p.z*k, 0, 0, size*k);
    // ✋ A hand is its outline, not its bones (2026-11-27): up one side of each finger and down the other, the sides a finger's own thickness apart across the palm, joined at the knuckles and round the wrist. A hand seen in part (a joint untracked) falls back to its bones.
    const inks = handInks(xr.hands);
    if (inks.bar) segment(inks.bar[0], inks.bar[1], holdBar);
    for (const [n, hand] of xr.hands.entries()) {
      drawTips(hand.fingers, eye, (j) => ({ x: eye.x + j.x * k, y: eye.y + j.y * k, z: eye.z + j.z * k }), k);
      const edge = handOutline(hand.fingers);
      if (edge) { for (let i = 0; i < edge.length; i++) segment(edge[i], edge[(i + 1) % edge.length], inks.edges[n]); continue; }
      for (const chain of hand.fingers) {
        for (let i = 1; i < chain.length; i++) segment(chain[i-1], chain[i], fingerBone);
        const tip = chain.at(-1);
        if (tip) point(tip, 2 * tip.radius);
      }
    }
    for (const ray of xr.rays) {
      const { origin: p, dir: d } = ray;
      const at = t => ({x: p.x+d.x*t, y: p.y+d.y*t, z: p.z+d.z*t});
      segment(p, at(0.13), controllerStem);
      if (ray.distance != null) point(at(Math.max(0, ray.distance-0.008)), 0.014);
    }
  }
  const standingFrame = model(({ box }) => {
    box(0, 1.525, 0.14, 4.3, 2.55, 0.16, 0x2a2d3a, 0x22252f, 0x2a2d3a);
    for (const x of [-1.6, 1.6]) box(x, 0.2, 0.14, 0.16, 0.4, 0.16, 0x22252f, 0x22252f, 0x22252f);
  });
  const distantModels = new WeakMap();
  const chalkModels = new Map(), lastWriting = new Map();
  let chalkEyeBend = 0, chalkEyeSurface = 0;
  const chalkCrumbCache = new Map();
  function chalkCrumbs(color) {
    if (!chalkCrumbCache.has(color)) {
      if (chalkCrumbCache.size >= 16) chalkCrumbCache.delete(chalkCrumbCache.keys().next().value);
      chalkCrumbCache.set(color,[[.024,.014,.019],[.040,.018,.026],[.015,.013,.021]].map(
        ([w,h,d]) => model(({box}) => box(0,0,0,w,h,d,color,color,color))));
    }
    return chalkCrumbCache.get(color);
  }
  let boom = 4, boomWasThird = false; // (🖱️ whether the camera was behind last frame: stepping out of the eye starts the boom there, not where it was left)
  let stainKey = '', stainModel = null; // 🩸 the floor's stains, made again only when one is added
  let brokeAt = 0; // 💥 when this body came apart: its crosshair comes apart with it
  // 🎥 The camera as a thing with weight (2026-11-28): the frame's own seconds; the spot a third-person camera hangs from, which follows the body a moment late; a walker's bob (how far round its stride it is, and how much of one there is); the gun in a first-person hand, which comes round after the eye; the way the camera faced last frame (the lens smears by how far it has turned since); and how far off the thing in the middle of the picture is (the lens is in focus there).
  let camAt = 0, camDt = 0, camFrom = null, bobUp = 0, bobSide = 0, swayYaw = 0, swayPitch = 0, bobCalm = 0, gunYaw = null, gunPitch = 0, lastForward = null, focusFar = 20;
  let smearEye = null; // 🎥 where the eye was last frame (the lens smears by how far it has gone, as well as turned)
  const displayedGuns = new Map();
  let aimMeet = 20; // (how far along the body's sightline the third-person camera looks, eased)
  let aimReach = 0; // (how far from the middle the crosshair's corners went last frame: what is written round it stands clear of them)
  let callShown = null; // 📞 { text, until, since }: the line the caller's picture is up for
  let goalBand = null; // (and where the goal's own words were, for the marker's words to keep out of)
  let lockEdge = null; // 🔴 the red screen edge while locking on, made once per screen size
  let threatK = 0, threatWas = 0, threatCore = null, threatBox = null; // 👹 how far the crosshair has gone over to a head's (0 … 1): it eases there and eases back, round the last place the head was, so nothing of it jumps when the aim comes on to a head or leaves it
  let cubeModel = null, cubeAt = 0;
  const cellBits = [];
  let tileCacheKey = '', tileModel = null;
  // The Lisp tree in space: labels and the lines between them, per source.
  const trees = new Map(),
    labels = new Map(),
    lingering = new Map();
  function treeOf(shape) {
    let t = trees.get(shape.source);
    if (t) return t;
    let nodes;
    try {
      nodes = sourceTree(shape).filter((n) => n.bounds);
    } catch {
      return null;
    }
    // One label per repeat: the first iteration speaks for the rest, and the
    // fitting wrapper's no-op move is not part of what Aesel wrote.
    const firstChild = new Map();
    for (const n of nodes) if (!firstChild.has(n.parent)) firstChild.set(n.parent, n.id);
    const hidden = new Set();
    for (const n of nodes) {
      const parent = nodes.find((m) => m.id === n.parent);
      if (hidden.has(n.parent) || (parent?.text.startsWith('(repeat') && firstChild.get(parent.id) !== n.id))
        hidden.add(n.id);
    }
    nodes = nodes.filter((n) => !hidden.has(n.id) && n.text !== '(move 0 0 0 ...)');
    const byId = new Map(nodes.map((n) => [n.id, n]));
    const depth = (n) => (n.parent < 0 ? 0 : 1 + depth(byId.get(n.parent) || { parent: -1 }));
    const leafy = (n) => !nodes.some((m) => m.parent === n.id);
    // Each label hangs on what it makes: a leaf just above its own part, a
    // branch just above its children's labels, so the tree sits on the object.
    const yOf = new Map();
    const place = (n) => {
      if (yOf.has(n.id)) return yOf.get(n.id);
      const kids = nodes.filter((m) => m.parent === n.id);
      const y = kids.length
        ? Math.max(...kids.map(place)) + 0.4
        : n.bounds.yMax + 0.2;
      yOf.set(n.id, y);
      return y;
    };
    nodes.forEach(place);
    const placed = nodes.slice(0, 24).map((n) => {
      const b = n.bounds;
      return {
        ...n,
        text: n.id === 0 ? `; ${shape.name}` : n.text,
        leaf: leafy(n) && n.id > 0,
        x: (b.xMin + b.xMax) / 2,
        y: yOf.get(n.id),
        z: (b.zMin + b.zMax) / 2,
      };
    });
    const at = new Map(placed.map((n) => [n.id, n]));
    const lines = model(({ quad, box }) => {
      const seg = (a, b, color) => {
        const w = 0.008;
        quad([a[0] - w, a[1], a[2]], [b[0] - w, b[1], b[2]], [b[0] + w, b[1], b[2]], [a[0] + w, a[1], a[2]], color);
        quad([a[0], a[1], a[2] - w], [b[0], b[1], b[2] - w], [b[0], b[1], b[2] + w], [a[0], a[1], a[2] + w], color);
      };
      for (const n of placed) {
        const parent = at.get(n.parent);
        if (parent) seg([n.x, n.y + 0.1, n.z], [parent.x, parent.y - 0.05, parent.z], LINE);
        if (n.leaf) {
          // The points the form names: its two extreme corners, marked and tied to the text.
          const b = n.bounds;
          for (const corner of [
            [b.xMin, b.yMin, b.zMin],
            [b.xMax, b.yMax, b.zMax],
          ]) {
            box(corner[0], corner[1], corner[2], 0.07, 0.07, 0.07, THEME.number, THEME.number, THEME.number);
            seg([n.x, n.y - 0.05, n.z], corner, THEME.head);
          }
        }
      }
    });
    t = { placed, lines };
    if (trees.size > 24) trees.clear();
    trees.set(shape.source, t);
    return t;
  }
  function labelModel(text) {
    let m = labels.get(text);
    if (!m) {
      const clipped = text.length > 36 ? text.slice(0, 33) + '...' : text;
      m = model(({ rect: worldRect, text: glyphs }) =>
        drawSpans(
          { rect: (x, y, z, w, h, c) => worldRect(-x - w, y, z, w, h, c), text: glyphs },
          text.startsWith(';') ? [{ text: clipped, color: THEME.dim }] : codeSpans(clipped),
          0,
          0.1,
          0.02,
          { step: 0.002, shadow: null },
        ),
      );
      if (labels.size > 256) labels.clear();
      labels.set(text, m);
    }
    return m;
  }
  function drawTree(shape, ox, oz, eye) {
    // The tree is decoration: skip it when the scene is already busy, so the
    // world and the HUD always keep their share of the triangle budget.
    if (host.scene.triangleCount > host.scene.maxTriangles * 0.45) return;
    const t = treeOf(shape);
    if (!t) return;
    draw(t.lines, ox, 0, oz);
    for (const n of t.placed) {
      const x = ox + n.x,
        z = oz + n.z;
      draw(
        labelModel(n.text),
        x,
        n.y,
        z,
        Math.atan2(eye.x - x, eye.z - z) + Math.PI,
        0,
        // A real size in the world, so labels shrink as you walk away.
        1.4,
      );
    }
  }
  let aspect = 1,
    pixelScale = 1,
    paperLeft = 0, paperRight = 0, paperTop = 0, paperBottom = 0,
    paperRightCells = 0, paperBottomCells = 0,
    grid = null; // The host's pixel grid, when the prompt is the paper over us.
  const streamMark = broadcastMark();
  const handleHint = makeHandleHint();
  let guestHintMesh, guestSign, steamBounds, guestHopY, handleBounds;
  const joinBrand = raxMarkTiny({ suffix: '.ac' });
  const addressInkAt = (i,day=false) => day
    ? (i===0 ? 0xd4267f : i<=2 ? 0x0c8f6c : 0x2c6fd6)
    : (i===0 ? 0xff83c6 : i<=2 ? 0x80f4cf : 0xa9dfff);
  // A diagonal glint crosses the letter faces without changing the QR grid.
  function logoInk(p,phase) {
    const ink = parseInt(p.color.slice(1),16);
    if (phase==null) return ink;
    const distance = Math.abs(p.x + .55*p.y - phase*35 + 4);
    return mixInk(ink,0xffffff,Math.max(0,1-distance/4)*.68);
  }
  const STRIP_DEBUG = new URLSearchParams(location.search).has('debug'); // (🎮 the FF1 strip's pads in full: maker, wire, charge)
  const SERVED_HERE = /^(localhost|127\.0\.0\.1|\[::1\])$/.test(location.hostname) && !new URLSearchParams(location.search).has('invite'); // (?invite: show it anyway, to look at) // 🏠 a rax being worked on, from this machine
  const orbitInset = 9; // Centre the subject inside the 32-pixel paper corner.
  let wristOpen = false, layoutWidth = 1, layoutHeight = 1;
  let pendingGridSize = null, paperGrid = false;
  // 🪡 Under the prompt the wires are drawn once per screen pixel, not once per prompt pixel, so their edges are soft (wireFine: screen pixels to a prompt pixel).
  // wireCoarse holds the prompt's own grid for the rest of a visit once the picture has had to give up detail to keep its pace.
  let wireAsked = false, wireFine = 1, wireCoarse = false;
  // 🫧 (An FF1 and a console's TV keep the chunky grid, the 60 fps theirs; so does software drawing. ?smooth=0 asks any screen for it.)
  const displayOptions = new URLSearchParams(location.search);
  const consoleDisplay = displayOptions.has('console') ? displayOptions.get('console') !== '0' : (globalThis.raxConsole ?? ff1Player);
  const smoothWorld = backend !== 'canvas2d' && !consoleDisplay && displayOptions.get('smooth') !== '0';
  let worldFine = 1; // world pixels to a grid pixel, 1 or 2 (resizeGrid)
  const earsEased = { left: 0, right: 0, bass: 0 }, blareEased = { level: 0, bass: 0 }, warbleSeen = []; // 🌊 (headphones' warble: lens-host.mjs)
  // A sheet transition can change the viewport. Resize once on each edge.
  let paperParked = true;
  function resizeGrid(cols, rows, cssWidth) {
    pointerBox = canvas.getBoundingClientRect();
    layoutWidth = cols;
    layoutHeight = rows;
    // The HUD and canvas stay on the same grid through a dock or wrist
    // transition. Only the masked screen pass gets extra pixels.
    const map = host.mapRaster;
    // An AC host supplies the pixel grid for flight, the room and its HUD.
    // Only standalone Rax chooses a finer output resolution.
    const devicePixels = Math.round((devicePixelRatio || 1) * cssWidth / cols);
    const autoDetail = !grid && !paperGrid && savedDensity() === null;
    const most = smoothWorld && !iphoneDisplay && autoDetail ? Math.min(3, devicePixels, 2560 / cols, 1600 / rows) : 1;
    const texel = map ? Math.max(1, Math.round(map.width / map.targetW)) : 1;
    let fine = Math.max(1, Math.floor(most));
    while (map && fine > 1 && texel % fine) fine--;
    const whole = (devicePixelRatio || 1) * cssWidth / cols;
    wireFine = 1;
    if (wireAsked && grid && !map && smoothWorld && !iphoneDisplay && Math.abs(whole - devicePixels) < .01)
      for (let f = devicePixels; f > 1 && wireFine === 1; f--) if (devicePixels % f === 0 && cols * rows * f * f <= 4.2e6) wireFine = f; // the finest whole division that stays near a 4K picture
    if (wireFine > 1) fine = wireFine;
    worldFine = Math.min(2, fine);
    const size = map ? [map.targetW * fine, map.targetH * fine] : [cols * fine, rows * fine];
    // The parked world may draw slowly behind the transparent prompt.
    // Keep its presented image until the frame that replaces it.
    pendingGridSize = grid ? size : null;
    if (!grid) host.resize(...size);
  }
  function resize() {
    // Bound software pixel work on a TV, including when Rax sits under the prompt.
    const softwareScale = (w, h) => backend === 'canvas2d' ? Math.max(w / 480, h / 360) : 0;
    if (grid) {
      // Each logical HUD pixel sits on the prompt's grid. The prompt's canvas sits
      // at (left, top) in CSS pixels; our canvas starts a fraction of a pixel
      // before the viewport's edge so the two grids coincide, and fills past
      // the far edge. The HUD unit is then 1, the prompt's own font size.
      const paperPixel = Math.max(0.5, grid.pixel);
      const p = Math.max(paperPixel, softwareScale(innerWidth, innerHeight));
      const shift = (v) => {
        const r = ((v % p) + p) % p;
        return r ? r - p : 0;
      };
      const left = shift(grid.left),
        top = shift(grid.top);
      const cols = Math.ceil((innerWidth - left) / p),
        rows = Math.ceil((innerHeight - top) / p);
      paperTop = Math.round((grid.top - top) / p);
      paperLeft = Math.round((grid.left - left) / p);
      paperRight = Math.round(paperRightCells * paperPixel / p);
      paperBottom = Math.round(paperBottomCells * paperPixel / p);
      Object.assign(canvas.style, {
        position: 'absolute',
        left: `${left}px`,
        top: `${top}px`,
        width: `${cols * p}px`,
        height: `${rows * p}px`,
      });
      resizeGrid(cols, rows, cols * p);
      aspect = (cols * p) / (rows * p);
      pixelScale = p;
      return;
    }
    // 🧱 Whole screen pixels to a grid pixel (2026-12-03, @jeffrey: "make sure the ui scaling can't do fractional pixels … in the hud … that'd be ugly"):
    // the canvas is sized to a whole number of the screen's own pixels per grid pixel and runs a little past the far edges, never stretched by a fraction.
    canvas.style.width = canvas.style.height = '';
    const width = Math.max(1, canvas.clientWidth),
      height = Math.max(1, canvas.clientHeight),
      dpr = devicePixelRatio || 1;
    // (Standing alone, a controller's L4 and R4 make it chunkier or sharper: setDensity below.)
    const asked = Math.max(0.5, softwareScale(width, height), Math.min(8, acDensity()));
    const { width: cols, height: rows, subdivisions: scale } = projectPixelFrame(width, height, dpr, asked, 0);
    if (ff1Player) {
      // Keep the pane percentages live as controllers join and leave. Round the far edge
      // to a whole grid pixel just as the standalone canvas does.
      canvas.style.width = `round(up, var(--rax-pane-width, 100%), ${scale}px)`;
      canvas.style.height = `round(up, var(--rax-pane-height, 100%), ${scale}px)`;
    } else {
      canvas.style.width = `${cols * scale}px`;
      canvas.style.height = `${rows * scale}px`;
    }
    resizeGrid(cols, rows, cols * scale);
    aspect = cols / rows;
    pixelScale = scale;
  }
  const observer = new ResizeObserver(resize);
  let densityUntil = 0;
  // Start the timer on the first frame after a resize, even on slow GPUs.
  function showDensity() { densityUntil = Infinity; }
  // When no prompt lays the grid, up is sharper and zero restores the default.
  function setDensity(by) {
    const dpr = devicePixelRatio || 1;
    const pixels = Math.round(acDensity() * dpr);
    const next = by === 0 ? null : Math.max(.5, Math.min(8, Math.max(1, pixels - Math.sign(by)) / dpr));
    savePixelDensity(next, ff1Player);
    resize();
    showDensity();
    return acDensity();
  }
  // 🔬 The density given outright (rax/prompt-layer.mjs: the prompt over this page changed its own, and the two are one value); null is the default again.
  function densityTo(value) {
    if (value !== null && !(value > 0)) return acDensity();
    const before = acDensity();
    savePixelDensity(value === null ? null : Math.max(.5, Math.min(8, value)), ff1Player);
    if (acDensity() !== before) { resize(); showDensity(); }
    return acDensity();
  }
  addEventListener('storage', (e) => {
    if (e.key === 'ac-density' && grid === null && e.storageArea === (ff1Player ? localStorage : sessionStorage)) resize();
  });
  observer.observe(canvas);
  if (canvas.parentElement) observer.observe(canvas.parentElement);
  addEventListener('resize', resize);
  resize();
  let lastBalloonCut = -Infinity;
  let flashPulse = null;
  let paintStart = 0;
  let seaLead = 0, seaLife = null, seaTime = null, seaSky = null, entryGap = null, flowTime = 0;
  const drops = new Map();
  const cloudFalls = new Map();
  let fallCloudMeshes, fallWash = 0, fallWashAt = 0;
  const eyePaint = new Map();
  const lensLife = 6000;
  let lensStatic;
  function lostPicture(W,H,now) {
    if (lensStatic?.w !== W || lensStatic.h !== H) {
      const frames = Array.from({length:4}, (_,i) => model(({rect}) => {
        rect(-W/2,-H/2,0,W,H,0x0a101b);
        for (let row=0;row<64;row++) {
          const hash = Math.sin(row*21+i*13)*43758;
          const t = hash-Math.floor(hash);
          rect((t-.5)*W,-H/2+row*H/64,0,(1-t)*W,Math.max(1,H/130),
            row%7 ? 0x18283a : 0x375464);
        }
      }));
      lensStatic = {w:W,h:H,frames};
    }
    projector.overlay(lensStatic.frames[reducedMotion?.matches ? 0 : Math.floor(now/105)%4],W,H);
  }
  const noodleSwings = new Map(), noodleFoam = new Map(); // 🍝 seat → when its noodle was last swung; a noodle's id → its foam (noodle.mjs)
  const throwsAt = new Map(); // 🤾 seat → when it last threw (performance.now): its arm swings through
  function effect(e) {
    if (e.type==='gib' && e.at && !e.zombie && gibWorld && e.seat===gibWorld.seat) {
      // Several socket snapshots can arrive before the next animation frame.
      gibWorld.hit=e;
      gibWorld.impact=captureImpact(gore,()=>emitEffect(e));
    } else emitEffect(e);
  }
  function emitEffect(e) {
    if (e.type === 'throw' && e.seat >= 0) throwsAt.set(e.seat, performance.now());
    if (e.type === 'pickup' || e.type === 'hit' || e.type === 'soldierStrike' || e.type === 'bop' || e.type === 'frag') {
      const at = performance.now();
      if (e.seat >= 0) {
        if (e.type === 'frag') reactions.delete(e.seat);
        else if (e.type === 'pickup') reactions.set(e.seat, {grinAt: at});
        else reactions.set(e.seat, {hurtAt: at});
      }
      if ((e.type === 'frag' || e.type === 'bop') && e.attacker >= 0 && e.attacker !== e.seat)
        reactions.set(e.attacker, {grinAt: at});
    }
    if (e.type === 'eye-paint') {
      eyePaint.set(e.key,{normal:e.normal, ink:e.ink ?? SPRAY_INK, born:performance.now(), meshes:[]});
      return;
    }
    if (e.type === 'frag' && e.cloudFall && e.at) {
      cloudFalls.set(e.seat, {x:e.at.x, y:e.at.y, z:e.at.z, born:performance.now()});
      return;
    }
    if (e.type === 'nade' && e.effect === 'flash' && e.at) {
      const now = performance.now();
      if (!flashPulse || now - flashPulse.born >= 1400) flashPulse = { born: now, at: e.at, peak: null };
    }
    if (e.type === 'ballooncut') lastBalloonCut = performance.now();
    if (e.type === 'jungle-coin') {
      const p = JUNGLE_COINS[e.coin];
      if (p) burstColor(p.x, p.y, p.z, 6, goldSparks);
    }
    if (e.type === 'jungle-hit' && e.at) burstColor(e.at.x,e.at.y,e.at.z,19,e.kind === 'tiger' ? flameChips : steelSparks);
    if (e.type === 'jungle-chest') burstColor(JUNGLE_CHEST.x, JUNGLE_CHEST.y+1, JUNGLE_CHEST.z, 26, goldSparks);
    if (e.type === 'saberClash' && e.at) burstColor(e.at.x,e.at.y,e.at.z,14,steelSparks);
    if (e.type === 'flowerpop' && e.at) burstColor(e.at.x,e.at.y,e.at.z,16,flameChips);
    if (e.type === 'balloonpop' && e.at) burstColor(e.at.x, e.at.y, e.at.z, 12, balloonScraps(e.balloon));
    // Spending braincells: a purple puff from the brain.
    if (e.type === 'think' && e.at) burstColor(e.at.x, e.at.y, e.at.z, 18, BRAIN_SPARK);
    // Ballistic contact: sparks where a round ricochets, cancels or lands.
    if (e.at && (e.type === 'ricochet' || e.type === 'spark')) burst(e.at.x, e.at.y, e.at.z, 6, 0.5);
    if (e.at && e.type === 'cancel') burst(e.at.x, e.at.y, e.at.z, 16, 0.9);
    if (e.at && e.type === 'glass') { glassShards.push(...shardsFrom(e.at, e.dir, e.seed)); burst(e.at.x, e.at.y, e.at.z, 18, 0.9); } // 🪞 (the glass by the mat breaks: glass.mjs)
    if (e.type === 'officeStart' || e.type === 'officeClear') soldierGesture.clear();
    if (e.type === 'soldierStrike' || e.type === 'soldierHit') soldierGesture.set(e.soldier, performance.now());
    if (e.at && e.type === 'soldierDown') {
      soldierGesture.delete(e.soldier);
      gore.firework(e.at, {dir:e.dir, count:5, blood:4, speed:4, parts:['plate','meat']});
    }
    if (e.blackout && e.dir && e.at && (e.type==='gib' || e.type==='bosshit')) {
      blood.hit(e,performance.now(),!!reducedMotion?.matches);
      if (e.type==='gib') {
        const head=e.zone==='head';
        gore.firework(e.hit||e.at,{dir:e.dir,count:head ? 8 : 4,blood:head ? 29 : 16,
          speed:head ? 7 : 4,parts:['meat'],seat:-1,sound:.76});
        return;
      }
    }
    if (e.at && (e.type === 'bosshit' || e.type === 'soldierHit') && e.hp > 0) {
      gore.creatureHit(e.type === 'soldierHit' ? {...e,material:'iron'} : e);
      if (sparkles.length < 400) sparkles.push({...e.at, vx:-(e.dir?.x || 0), vy:-(e.dir?.y || 0),
        vz:-(e.dir?.z || 0), spin:0, born:performance.now(), life:95, model:impactGlint});
    }
    if (e.at && e.type === 'hit') burst(e.at.x, e.at.y + 0.6, e.at.z, 10, 0.7);
    if (e.kind === 'landing' && e.type === 'gib') { if (e.mirror && e.at) { burstColor(e.at.x, e.at.y + 1, e.at.z, 90, splashModels); burstColor(e.at.x, e.at.y + 0.3, e.at.z, 40, splashModels); } gore.land(e); return; } // 🩸 (through the glass: blood thrown wide, glass.mjs)
    if (e.at && e.type === 'gib') {
      // 🏙️ Off the roof and on to the street: a big one. Blood thrown out wide round where it struck, and a mark left on the street that stays (the last sixteen), to be looked down at from the roof.
      if (e.fell) {
        burstColor(e.at.x, e.at.y + 0.4, e.at.z, 70, splashModels);
        const r = (n) => { const v = Math.sin((e.at.x * 12.9898 + e.at.z * 78.233 + n * 37.719) * 43758.5453); return v - Math.floor(v); };
        streetMarks.push({ x: e.at.x, z: e.at.z, model: model(({ box }) => {
          for (let n = 0; n < 22; n++) {
            const a = r(n) * Math.PI * 2, far = n < 4 ? r(n + 50) * 0.8 : 0.8 + r(n + 50) ** 0.7 * 4.2, size = n < 4 ? 2.2 + r(n + 90) * 1.6 : 0.3 + r(n + 90) * 1.3, c = [0x7a0c14, 0x8f1119, 0x5e0810][n % 3];
            box(Math.cos(a) * far, n * 0.002, Math.sin(a) * far, size, 0.02, size * (0.6 + r(n + 130) * 0.8), c, c, c);
          }
        }) });
        if (streetMarks.length > 16) streetMarks.shift();
        // 💥 (2026-12-03, @jeffrey: "a cooler fall death gib … more spurty / explosive"): a blast's flash and fire on the street, meat thrown up and out hard off the street, and jets of blood that throb for a second and a half. An FF1 gets fewer of each.
        const street = { x: e.at.x, y: -TOWER_DROP + 0.15, z: e.at.z }, cheap = !!ff1Player;
        if (effects.length >= 24) effects.shift();
        effects.push({ at: street, born: performance.now(), size: 1.4 });
        burstColor(street.x, street.y + 0.3, street.z, cheap ? 8 : 24, flameChips);
        gore.firework(street, { dir: { x: 0, y: 1, z: 0 }, count: cheap ? 6 : 16, blood: cheap ? 20 : 60, speed: 13, parts: ['meat'], seat: e.seat, sound: 0 });
        gore.fountain(street, { jets: cheap ? 2 : 6, drops: cheap ? 1 : 2, size: 1.8, speed: 14, seconds: 1.5 });
      }
      // 🩸 The body comes down as a ragdoll or comes apart (gore.mjs), from how it last stood.
      const was = e.zombie ? null : lastPose.get(e.seat), fresh = was && performance.now() - was.at < 1500; // (a zombie shares a seat's colour, not its pose)
      // (A fall's pieces go up off the street, not on down into it at the speed it hit: its burst points up and the fall's speed is left out.)
      const body = fresh ? (e.fell ? { ...was, vy: 0 } : was) : { x: e.at.x, base: e.at.y - 0.9, z: e.at.z, yaw: 0, pitch: 0 };
      // The last rendered pose may still be several metres above the spikes.
      if (e.item==='spike') return gore.gib(e,{...body,x:e.at.x,base:e.at.y-.9,z:e.at.z,vy:0});
      gore.gib(e.fell ? { ...e, dir: { x: 0, y: 1, z: 0 } } : e, body);
      // (Meat thrown out round it, that falls and lands: gore.mjs firework. A blast's body is already all pieces. Until 2026-11-28 a puff of squares that curled upward.)
      if (e.kind !== 'blast') gore.firework({ x: e.at.x, y: e.at.y + 0.3, z: e.at.z }, { dir: e.dir, count: 5, blood: 0, speed: 5, parts: ['meat'], seat: e.seat, sound: 0 });
    }
    // 👹 A head shot out of the air: a burst of its own red, its teeth and the dark of its mouth, and sparks. No body, no ragdoll.
    if (e.at && e.type === 'headpop') {
      // (Where it was struck matters: its bits are thrown away from that spot and on along the round's way, the struck side's hardest; a clip to one cheek sends it spinning that way.)
      const off = e.off || { x: 0, y: 0, z: 0 }, dir = e.dir || { x: 0, y: 0, z: 0 };
      // 🎆 A firework of it (gore.mjs firework): a dozen bits and its blood thrown out fast, evenly round where it was, each then falling in an arc with a stream of blood behind it, bouncing on the roof and staining it. (Until 2026-11-28 squares that curled round and drifted up: confetti.)
      gore.firework({ x: e.at.x + off.x * 0.3, y: e.at.y + off.y * 0.3, z: e.at.z + off.z * 0.3 }, { dir, off, count: 14, blood: 32, speed: 8, parts: HEAD_PARTS, sound: 0.7 });
    }
    if (e.at && e.type === 'damage') {
      burst(e.at.x, e.at.y, e.at.z, e.crit ? 14 : 8, e.crit ? 0.9 : 0.6);
      if (pops.length >= 32) pops.shift();
      // (Side by side when they land together, so a burst of hits still reads.)
      const near = pops.filter((p) => performance.now() - p.born < 200 && Math.hypot(p.x - e.at.x, p.z - e.at.z) < 1).length;
      pops.push({ x: e.at.x + (near % 3 - 1) * 0.35, y: e.at.y, z: e.at.z, label: String(e.amount) + (e.crit ? '!' : ''), crit: e.crit, attacker: e.attacker, born: performance.now() });
    }
    if (e.at && e.type === 'bop') burst(e.at.x, e.at.y, e.at.z, 14, 0.8);
    if (e.type === 'poke' && e.noodle) noodleSwings.set(e.seat, performance.now());
    if (e.at && e.type === 'noodleBop') {
      burst(e.at.x, e.at.y, e.at.z, 8, 0.6);
      // The foam comes back off the head it met.
      const foam = noodleFoam.get(e.item), grip = foam?.p[0];
      if (grip) { const dx = grip[0] - e.at.x, dz = grip[2] - e.at.z, d = Math.hypot(dx, dz) || 1; whackNoodle(foam, [dx / d * 5, 4, dz / d * 5]); }
    }
    if (e.at && e.type === 'removed') burst(e.at.x, e.at.y, e.at.z, 24, 1.3);
    if (e.at && e.type === 'dust') burst(e.at.x, e.at.y, e.at.z, 3, 0.25);
    // A broken boss stage leaves a burst and smoke at the hit.
    if (e.kind === FLOWER_KIND && e.at && (e.type === 'bossstage' || e.type === 'bossdown')) {
      burstColor(e.at.x, e.at.y, e.at.z, e.type === 'bossdown' ? 36 : 12, HEAD_TRAIL);
    } else if (['bossstage', 'bossdown', 'downed'].includes(e.type) && e.at) {
      const born = performance.now(), n = e.type === 'bossdown' ? 46 : 22;
      burst(e.at.x, e.at.y, e.at.z, e.type === 'bossdown' ? 60 : 30, 2.2);
      for (let i = 0; i < n && smokes.length < 220; i++) {
        const a = Math.random() * Math.PI * 2;
        // (Thrown out all round, hot: it balloons and lifts off the roof it was thrown across.)
        smokes.push(smokePuff({ x: e.at.x, y: e.at.y + 0.3, z: e.at.z, vx: Math.cos(a) * (2 + Math.random() * 5), vy: 1 + Math.random() * 3, vz: Math.sin(a) * (2 + Math.random() * 5), spin: (Math.random() - 0.5) * 1.6, born: born + Math.random() ** 2 * 1800, life: 2.5 + Math.random() * 6, size: 0.5 + Math.random() * 0.9, heat: 0.5 + Math.random() * 0.5, rate: 0.5 + Math.random() * 1.3, floor: e.at.y - 0.4, model: smokeModels[i % smokeModels.length] }));
      }
    }
    // 🚁 A drone shot down or flown into something comes apart: its arms, shell and eye thrown out, tumbling, landing where they land (gore.mjs).
    if (e.type === 'downed' && e.at && e.solid) gore.firework({ x: e.at.x, y: e.at.y, z: e.at.z }, { count: 10, blood: 0, speed: 4.5, parts: ['chip', 'stone', 'chip', 'stone', 'chip'], seat: -1, sound: 0, dry: true }); // 🧱 (what it hit chips)
    if (e.type==='fanLost' && e.at) gore.firework(e.at,{count:1,blood:0,speed:3,parts:['rotor'],seat:-1,sound:0,dry:true});
    if ((e.type === 'downed' || e.type === 'practiceDown') && e.at) gore.firework({ x: e.at.x, y: e.at.y, z: e.at.z }, { count: 9, blood: 0, speed: 6, parts: ['rotor', 'plate', 'rotor', 'plate', 'eye', 'rotor', 'plate', 'rotor', 'plate'], seat: -1, sound: 0, dry: true });
    if ((e.type === 'downed' || e.type === 'practiceDown') && e.at) burstColor(e.at.x, e.at.y, e.at.z, 12, flameChips);
    if (e.type === 'blast' && e.item && e.at) {
      gore.firework(e.at, { count: 7, blood: 0, speed: 4, parts: ['barrel', 'grip', 'plate', 'chip'], seat: -1, sound: 0, dry: true });
      burstColor(e.at.x, e.at.y, e.at.z, 8, flameChips);
    }
    if (e.type==='blast' && e.rocket) {
      const born=performance.now();
      rocketBursts.push({...e,born,age:0});
      for (const hit of e.rocket.hits) if (!hit.ko) reactions.set(hit.seat,{hurtAt:born});
    } else if (e.type === 'blast') {
      if (effects.length >= 24) effects.shift();
      effects.push({ at: e.at, born: performance.now() });
    }
  }
  // 🌑 While the sun is up, every model drawn standing in the world is also
  // noted with where it stands, so its boxes can cast shadows at the end of
  // the frame: the model, then x, y, z, yaw and scale, flat in one list.
  const casters = [], actorCasters = [], playerCasters = [];
  const playerShadow = new MeshShadow();
  let casting = false;
  // 🌑 The bowl's own wall casts too: its banks and walkway are drawn as faces, not boxes, so nothing of them was in the list above and a body's shadow lay alone on stone the rim should have had in shade already. The whole of what the bowl shades inside itself is what its lip hides of the sun, so the caster is a ring of plain boxes standing in the wall just behind the lip, their tops a little under the walkway's so neither lies in the other. (2026-12-19, @jeffrey: "our rax bowl doesnt get global illumination / shadows like the rest of the world".)
  const RIM_SIDES = 32, RIM_TOP = WALK.y - 0.08, RIM_IN = WALK.inner + 0.06, RIM_DEEP = 0.5;
  const rimBox = { x: 0, y: RIM_TOP / 2, z: RIM_IN + RIM_DEEP / 2, w: 2 * (RIM_IN + RIM_DEEP) * Math.tan(Math.PI / RIM_SIDES) + 0.02, h: RIM_TOP, d: RIM_DEEP };
  let rimCasts = false;
  const SHADOW_BUDGET = 14000; // triangles of shadow volume in a frame, at most
  const SHADOW_SIGHT = 45; // metres from the eye a box still casts
  const SHADOW_MOST = 12000; // triangles in the frame the shadows may come to, once their long faces are halved for the lens
  const volumeFloats = new Float32Array(Math.max(VOLUME_TRIANGLES, SLAB_TRIANGLES) * 18); // one box's solid at a time
  const SOLIDS = typeof location !== 'undefined' && new URLSearchParams(location.search).has('volumes');
  // (?lens=0.3, ?planet=0: for looking at what each bend does to the picture.)
  const TRY = (() => { const q = typeof location !== 'undefined' ? new URLSearchParams(location.search) : new Map(); const n = (k) => (q.has(k) && Number.isFinite(Number(q.get(k))) ? Number(q.get(k)) : null); return { device: n('device'), lens: n('lens'), planet: n('planet'), smear: n('smear'), radio: n('radio'), chroma: n('chroma') }; })();
  const MOON_SHADE = [0.9, 0.91, 0.95]; // how dark the moon's shadows are, beside the sun's (shadow.mjs shadeFor)
  const SUN_AT = typeof location !== 'undefined' && new URLSearchParams(location.search).has('sun') ? Number(new URLSearchParams(location.search).get('sun')) : null; // (?sun=0.42: a fixed time of day to light by)
  let shadowReach = 45, reachCut = 0; // metres from the eye a box still casts now (SHADOW_SIGHT at the most), and the frame it was last drawn in
  const castLate = new WeakMap(); let castFrame = 0; // boxes whose solid did not fit the frame, and the frame each may be tried again
  // The boxes that cast this frame: how far each is, which thing it is part of, the box, its top; and the order they are cast in.
  const castFar = new Float32Array(Math.floor(SHADOW_BUDGET / VOLUME_TRIANGLES)), castFrom = new Int32Array(castFar.length), castTop = new Float32Array(castFar.length), castBox = [], castOrder = [];
  // 🫧 A seam: the line where one room of the world hands a walker to the
  // next. A net of threads
  // you can see through: posts that stand and rungs that climb. Cyan at
  // rest, amber while your body is between the two rooms, dim on the blocks
  // around.
  const SEAM = { rest: 0x4ff0ff, crossing: 0xffb000, far: 0x2f8f9c };
  const seams = new Map();
  const seamPanel = (width, ink) => {
    const key = width + ':' + ink;
    if (!seams.has(key)) seams.set(key, model(({ quad }) => {
      const strip = (l, r, low, high) => {
        const a = [l, low, 0], b = [r, low, 0], c = [r, high, 0], d = [l, high, 0];
        quad(a, b, c, d, ink);
        quad(d, c, b, a, ink);
      };
      const half = width / 2, cols = Math.max(1, Math.round(width));
      for (let i = 0; i <= cols; i++) {
        const x = -half + width * i / cols;
        strip(Math.max(-half, x - 0.045), Math.min(half, x + 0.045), 0, 3);
      }
      for (let y = 0; y <= 3; y++) strip(-half, half, Math.max(0, y - 0.045), Math.min(3, y + 0.045));
    }));
    return seams.get(key);
  };
  const drawSeams = (neighbours, dx, dy, dz, ink, skip = null, crossingFrom = null) => {
    const width = SPAN;
    for (const [side, sx, sz] of [['east', 1, 0], ['west', -1, 0], ['north', 0, 1], ['south', 0, -1]]) {
      const destination = neighbours?.[side];
      if (!destination || skip?.(sx, sz)) continue;
      projector.draw(seamPanel(width, destination === crossingFrom ? SEAM.crossing : ink), dx + sx * width / 2, dy, dz + sz * width / 2, sx ? Math.PI / 2 : 0);
    }
  };
  let ballModel, ballSeen = null;
  const rubber = pixels => pixels.fill(255);
  rubber.still = true;
  textures.register('rubber',rubber);
  const rubberKey = keyOf('fn:rubber:8');
  const tramp = createVideotramp(textures);
  const ballFor = () => ballModel ||= raxBall(rubberKey);
  for (const {code} of ballGallery) textures.register('ball-'+code,ballSwatch(code));
  let printedBall, surfaceKey;
  const ballCasters = [];
  const ballVolume = model(({ tri, quad }) => {
    const r = BALL.r * 0.94, end = -70;
    for (let i = 0; i < 12; i++) {
      const a = i * Math.PI / 6, b = (i + 1) * Math.PI / 6;
      const at = (t, y) => [r * Math.cos(t), y, r * Math.sin(t)];
      const A = at(a, 0), B = at(b, 0), C = at(b, end), D = at(a, end);
      quad(A, B, C, D, 0);
      tri([0, 0, 0], B, A, 0);
      tri([0, end, 0], D, C, 0);
    }
  });
  const ballRoll = new Map();
  const dispenserModel = model(({ box }) => {
    const { width, height, depth } = DISPENSER;
    box(0, height / 2, 0, width, height, depth, 0x26adc2, 0x185a6b, 0xc7f5ed);
    box(-width / 2, 0.55, 0, 0.06, 0.78, 0.72, 0x142329, 0x142329, 0x27404b);
  });
  // (A kickflip lifts the rider off the deck as it turns over under the feet.)
  function boardCrouch(p) {
    const ride = p.monowheel;
    if (ride?.type !== 'skateboard') return 0;
    if (p.onGround) {
      const landing = (ride.escape || 0) / .4;
      return .08 + .11 * (ride.tailLoad || 0) + (ride.crouched ? .22 : 0) + (landing <= 1 ? .14 * landing * landing : 0) + .1 * Math.abs(Math.sin(ride.slope || 0)); // (🏔️ on a bank the knees give: one foot is higher than the other)
    }
    const launch = ride.pipe?.launchVy;
    return .08 + (launch ? .17 * Math.max(0, 1 - Math.abs(p.vy / launch)) : 0);
  }
  // 🏔️ How a skateboard lies on the ground under it (skateboard-model.mjs surfaceBank): `bank`, turned over to the bank across it; `tip`, its leading end lifted with the weight back on the tail (the stick held back: skateboard.mjs `braking`); `along`, `across`, the grades the rider's body leans to. Each comes on and goes over a moment, so leaving a wall does not snap it level. (`key`: whose board, for what is kept of it; none, it is as the ground is now.)
  const boardLays = new Map();
  let boardLayNow = null; // (the one the body about to be drawn has: drawBoard lays its board by it)
  function boardLay(p, key, now) {
    const ride = p.monowheel, grounded = p.onGround !== false && !ride.pipe?.air;
    const along = grounded ? Math.tan(ride.slope || 0) : 0, across = grounded ? wheelGrade(p.x, p.z, p.yaw + 90, STAGE_HALF) : 0;
    const to = { bank: surfaceBank(along, across), tip: grounded ? skateTip(ride) : 0, along, across };
    if (key == null || reducedMotion?.matches) return to;
    const kept = boardLays.get(key);
    if (kept?.at === now) return kept;
    const k = kept && now - kept.at < 250 ? 1 - Math.exp(-(now - kept.at) / 1000 * 14) : 1, lay = { at: now };
    for (const name of ['bank', 'tip', 'along', 'across']) lay[name] = kept ? kept[name] + (to[name] - kept[name]) * k : to[name];
    boardLays.set(key, lay);
    if (boardLays.size > 48) for (const [name, l] of boardLays) if (now - l.at > 2000) boardLays.delete(name);
    return lay;
  }
  let skimboard;
  const boardShoulderYaw = p => p.yaw + (p.monowheel.skates ? 0 : p.monowheel.type === 'skateboard' ? 26 : 82);
  const boardDeckHeight = ride => ride.type === 'skateboard' ? DECK_UP + .014 + (ride.flip ? .16 * Math.sin(Math.PI * ride.flip) : 0) : .367;
  function drawBoard(p, base, renderBike = draw) {
    const type = p.monowheel?.type;
    if (type !== 'skateboard' && type !== 'monowheel') return;
    const heading = p.yaw * Math.PI/180;
    const slope = p.monowheel.slope ?? Math.atan(wheelGrade(p.x,p.z,p.yaw,STAGE_HALF));
    const bank = (p.monowheel.lean || 0) * .23;
    if (type === 'skateboard') { const lay = boardLayNow || boardLay(p); return poseSkateboard(renderBike, p.x, base, p.z, heading, slope, p.monowheel, lay.bank, lay.tip); }
    const asset = BOARD_ASSETS[type], parts = boardMeshes(type, p.monowheel.turbo);
    renderBike(parts.deck,p.x,base+asset.radius,p.z,heading,-slope,1,bank);
    for (const offset of asset.axles) {
      const along = offset*Math.cos(slope);
      renderBike(parts.tire,p.x+Math.sin(heading)*along,base+asset.radius+offset*Math.sin(slope),
        p.z+Math.cos(heading)*along,heading,(p.monowheel.roll || 0)-slope,1,bank);
    }
  }
  // 🦋 The wing bag (wings.mjs) from its hinge at (x, y, z): the pack, and each side's two wings turned back about it by `fold` (0 spread, about 1.4 folded flat behind) and tipped up by `lift`. `lost`: hits the wings have taken. Each wing's colour goes by how face-on the eye sees it (iridBin), `shimmer` bins either way while it beats; an FF1 draws one cheap colour.
  function drawWings(drawPiece, x, y, z, yaw, pitch, fold, lift, lost, shimmer = 0, close = false, trunkRoll = null, scale = 1) {
    drawPiece(packModel(model), x, y, z, yaw, pitch, scale, trunkRoll || 0);
    const e = projector.eye;
    for (const side of [1, -1]) for (const [part, turn, tip] of [['upper', 1, lift], ['lower', 0.8, -lift * 0.4]]) {
      const hinge = side * fold * turn;
      let wy = yaw + hinge, wp = pitch, wr = side * tip;
      if (trunkRoll !== null) {
        // Fold in the pack's frame before the whole folded assembly bends
        // with the back. A world-yaw hinge swings through a leaning chest.
        const sh=Math.sin(hinge), ch=Math.cos(hinge), sp=Math.sin(pitch), cp=Math.cos(pitch);
        const sr=Math.sin(trunkRoll), cr=Math.cos(trunkRoll);
        wy=yaw+Math.atan2(cr*sh, sr*sh*sp+ch*cp);
        wp=Math.asin(clamp(ch*sp-sr*sh*cp,-1,1));
        wr+=Math.atan2(sr*ch*cp+sh*sp,cr*cp);
      }
      const bin = ff1Player ? 0 : (iridBin(e, x, y, z, wy, wp) + Math.round(shimmer * Math.sin(performance.now() / 70 + side + turn * 3)) + IRID_BINS) % IRID_BINS;
      drawPiece(wingModel(model, part, side, lost, bin, !!ff1Player && !close), x, y, z, wy, wp, scale, wr);
    }
  }
  // …on a body's back, as its trunk is turned and leaned: folded and breathing on the ground, spread in the air, one beat back and out at each flap with its tips kicked up, a fast flutter while it glides or flutters (faster on the envelope's push), and hanging shut when ruined.
  const wingBeats = new Map();
  // The broken ring marks the pickup on the floor even when the
  // iridescent wings turn edge-on. A single mesh serves every drop.
  const prizeHalo=model(({quad,tri})=>{
    const point=(a,r,h=0)=>[Math.sin(a)*r,h,Math.cos(a)*r];
    for (let i=0;i<24;i++) {
      const a=i*Math.PI/12, b=a+.18;
      const ink=i%4 ? 0xffcc5b : 0xfff3be;
      quad(point(a,.73),point(b,.73),point(b,.78),point(a,.78),ink);
      if (i%4) continue;
      const h=.27+(i%12)*.104;
      const rim=[point(a-.04,.93,h),point(a,.97,h),point(a+.04,.93,h),point(a,.89,h)];
      for (let j=0;j<4;j++) {
        const p=rim[j], q=rim[(j+1)%4];
        tri(p,q,point(a,.93,h+.095),ink);
        tri(q,p,point(a,.93,h-.095),0xff9d65);
      }
    }
  });
  function wornWings(drawPiece, p, i, base, yaw, lean, now, firstPerson = false, writing = 0, tilt = 0) {
    const w = wingBeats.get(i) || { fold: 1, flaps: 0, beatAt: -Infinity, t: now };
    const dt = Math.min(0.1, Math.max(0, (now - w.t) / 1000)), beat = (now - w.beatAt) / 320, ruined = !(p.wings > 0);
    if ((p.flaps || 0) > w.flaps) w.beatAt = now;
    w.flaps = p.flaps || 0; w.t = now;
    const push = ruined ? 0 : flutterLevel(p), flutters = !ruined && (p.glide || push > 0), beating = !ruined && beat >= 0 && beat < 1;
    let want = ruined ? 1.4 : p.onGround ? 1.05 + 0.07 * Math.sin(now / 640) : 0.35, quick = flutters || beating;
    if (flutters) want = 0.32 + (0.3 + 0.25 * push) * Math.sin((now / 1000) * 2 * Math.PI * (9 + 5 * push)); // (faster and wider on the flutter's push)
    if (beating) want = 0.15 + 1.15 * Math.sin(Math.PI * beat);
    w.fold += (want - w.fold) * Math.min(1, dt * (quick ? 40 : 8));
    wingBeats.set(i, w);
    const h = 1.08, d = -0.27, roll = tilt * writing, across = -h*Math.sin(roll), height = h*Math.cos(roll);
    const up = height * Math.cos(lean) - d * Math.sin(lean), ahead = height * Math.sin(lean) + d * Math.cos(lean);
    const kick = beating ? 0.55 * Math.sin(Math.PI * Math.min(1, beat * 1.6)) : 0; // (a flap's tips kick up as it pushes down)
    // Tilt the leading edges over the shoulders as the wearer looks down.
    // The hinge stays on the back and ordinary flap and damage poses still apply.
    const glance = firstPerson ? (1-writing)*clamp((-(p.pitch || 0)-20)/35,0,1) : 0;
    drawWings(drawPiece, p.x + Math.cos(yaw)*across + Math.sin(yaw)*ahead, base+up, p.z - Math.sin(yaw)*across + Math.cos(yaw)*ahead, yaw, lean, w.fold*(1-glance) - .92*glance, ruined ? -0.45 : 0.22 + kick, WINGS.hp - Math.max(0, p.wings || 0), flutters || beating ? 1 : 0, glance > 0, writing > .001 ? roll : null);
  }
  const guestEye = [], eyeStar = model(drawEyeStar);
  // A loose cluster on the glass. The middle stays legible as the drops run off.
  function lensSpots({tri}, normal, size, age, ink) {
    const shine = mixInk(ink, 0xffffff, .58);
    const cx = normal[0]*.29, cy = normal[1]*.29;
    for (let i=0;i<66;i++) {
      const angle=i*2.4, d=.08+.36*lump(31,i);
      const radius=.004+.036*Math.pow(lump(57,i),4);
      const x=cx+d*Math.sin(angle), y=cy+d*Math.cos(angle)-age*age*(.04+radius*6);
      const run = radius>.024 ? Math.min(1,age*4)*radius : 0;
      const rim = a => {
        const r=radius*(1+.13*Math.sin(3*a+i)+.08*Math.sin(5*a));
        const up=Math.sin(a);
        return [-(x+r*Math.cos(a))*size,(y+r*up+run*Math.max(0,up)**5)*size,.000003];
      };
      const center=[-x*size,y*size,.000003];
      let previous=rim(0);
      for (let j=1;j<=10;j++) {
        const next=rim(j*Math.PI/5);
        tri(center,previous,next,j===4 ? shine : ink);
        previous=next;
      }
    }
  }
  function goldEyeMesh(detail, paint) {
    const meshes = paint?.meshes ?? guestEye;
    return meshes[detail] ||= model(pen => drawGuestEye(pen, detail, paint));
  }
  function drawGoldEye(shot, eye, seconds, paint, reflectionOnly = false) {
    const { x, y, z, yaw, pitch } = shot;
    const radius = shot.r ?? EYE_RADIUS, scale = radius / EYE_RADIUS;
    const dx = eye.x - x, dy = eye.y - y, dz = eye.z - z;
    const distance = Math.hypot(dx, dy, dz);
    if (distance <= .55*scale) return false;
    const detail = distance < 3 && !reflectionOnly ? 32 : distance < 10 ? 20 : 12;
    const mesh = goldEyeMesh(detail, paint);
    if (reflectionOnly) {
      reflect(mesh, x, y, z, yaw * Math.PI / 180, -pitch * Math.PI / 180, scale, 0);
      return false;
    }
    draw(mesh, x, y, z, yaw * Math.PI / 180, -pitch * Math.PI / 180, scale, 0, false);

    // The glint rides the upper left of the sphere as the viewer moves.
    const r = projector.right, u = projector.up;
    const offset = i => radius * (-.59*r[i] + .59*u[i] - .82*projector.forward[i]);
    const phase = seconds * 2.8 + x * .4;
    const flash = .50 + .54 * Math.pow(.5 + .5 * Math.sin(phase), 6);
    draw(eyeStar, x + offset(0), y + offset(1), z + offset(2),
      Math.atan2(dx,dz), -Math.atan2(dy, Math.hypot(dx,dz)), radius * flash, .12*Math.sin(phase), false);
    return true;
  }
  // Piloted drones keep their rotors and running lights.
  const droneModels = [];
  const droneFor = (frame, phase='normal', lostFans=0) => (droneModels[phase+frame+'-'+lostFans] ||= model(mesh => drawDrone(mesh,frame,phase,lostFans,tint)));
  // Two taut slings from the quadcopter belly to the yoke above the lens.
  const cameraSlings = model(({ quad, box }) => {
    for (const sign of [-1, 1]) {
      const top = sign * 0.11, bottom = sign * 0.075, w = 0.006;
      for (const [dx, dz] of [[w, 0], [0, w]]) {
        const a = [top - dx, 0.38, -dz], b = [top + dx, 0.38, dz];
        const c = [bottom + dx, 0.06, dz], d = [bottom - dx, 0.06, -dz];
        quad(a, b, c, d, 0x68717b); quad(d, c, b, a, 0x68717b);
      }
    }
    box(0, 0.055, 0, 0.17, 0.028, 0.08, 0x58606a, 0x414853, 0x282e38);
  });
  const suspendedCamera = model(({ box }) => {
    box(0, 0, -0.03, 0.18, 0.14, 0.18, 0x39414b, 0x262d35, 0x18212a);
    box(0, 0, 0.07, 0.11, 0.10, 0.08, 0x57616a, 0x323a44, 0x222c39);
    box(0, 0, 0.115, 0.077, 0.069, 0.012, 0x365266, 0x253748, 0x334d62);
  });
  const plumeMeshes = [];
  function dronePlumes(strength) {
    const step = Math.min(16, Math.round(strength * 16));
    return plumeMeshes[step] ||= model(({tri}) => {
      for (const side of [-1, 1]) {
        const x = side * 0.20, z = -0.20, y = 0.01;
        const tip = [x + side * step * 0.005, y - step * 0.009, z - step * 0.047];
        const rim = [[x - .045, y, z], [x, y + .04, z], [x + .045, y, z], [x, y - .04, z]];
        for (let i = 0; i < rim.length; i++) {
          const next = rim[(i + 1) % rim.length], ink = i % 2 ? 0x62dbe9 : 0xf3e1a1;
          tri(rim[i], next, tip, ink); tri(next, rim[i], tip, ink);
        }
      }
    });
  }
  // 🟦 A grid of pixels (RGBA) as a model: `wide` by `tall` metres about x = 0,
  // its foot at `base`, facing -z; a row's run of one colour is one quad. The
  // standing KidLisp screens and the world panels are both drawn with it.
  // The glass picks up the sky at grazing angles. Quantize its reflection
  // so a still piece can keep its mesh as the camera drifts slightly.
  function glassAt(eye, x, y, z, yaw, wide, sky, id, zoom) {
    const dx = eye.x - x, dz = eye.z - z, dy = eye.y - y;
    const distance = Math.hypot(dx, dy, dz);
    if (distance > wide * 8 * zoom || distance < 0.001) return null;
    const side = Math.round(12 * (dx * Math.cos(yaw) - dz * Math.sin(yaw)) / distance);
    const height = Math.round(10 * dy / distance);
    const ink = blendInk(sky, 0xc5d7e4, 0.45);
    let seed = 0;
    for (const ch of id) seed = (31 * seed + ch.charCodeAt(0)) >>> 0;
    return { key: `${side}/${height}/${ink}`, side, height, ink, seed };
  }
  function gridRuns(px, cols, rows, glass, drawRun) {
    for (let j = 0; j < rows; j++) {
      const v = (j + 0.5) / rows;
      const band = glass ? Math.round(cols * (0.42 + glass.side / 28 + 0.28 * (v - 0.5))) : cols;
      const bandEnd = band + Math.max(1, Math.round(cols * 0.085));
      const horizon = glass ? 0.5 - glass.height / 12 : 0;
      const reflected = glass ? (v < horizon ? 0.035 : 0.01) + Math.abs(glass.side) * 0.003 : 0;
      // One forked hairline at a fixed edge of each pane. Its position
      // follows the glass when resolution or viewing angle changes.
      let crack = cols, fork = cols;
      if (glass && v < 0.21 && cols >= 32) {
        const edge = (glass.seed % 13 + 5) / 100;
        const zig = v < 0.08 ? v * 0.48 : 0.038 - (v - 0.08) * 0.23;
        const col = u => Math.floor(cols * (glass.seed % 2 ? u : 1 - u));
        crack = col(edge + zig);
        if (v > 0.08 && v < 0.14) fork = col(edge + 0.038 + (v - 0.08) * 0.74);
      }
      const cuts = glass ? [band, bandEnd, crack, crack + 1, fork, fork + 1]
        .filter(x => x > 0 && x < cols).sort((a, b) => a - b) : [];
      let cut = 0;
      for (let i = 0; i < cols;) {
        while (cut < cuts.length && cuts[cut] <= i) cut++;
        const end = cuts[cut] ?? cols;
        const k = (j * cols + i) * 4;
        let color = (px[k] << 16) | (px[k + 1] << 8) | px[k + 2];
        if (glass) {
          const chipped = i === crack || i === fork;
          color = blendInk(color, chipped ? 0xccdae2 : glass.ink,
            chipped ? 0.34 : reflected + (i >= band && i < bandEnd ? 0.085 : 0));
        }
        let next = i + 1;
        for (; next < end; next++) {
          const q = (j * cols + next) * 4;
          if (px[q] !== px[k] || px[q + 1] !== px[k + 1] || px[q + 2] !== px[k + 2]) break;
        }
        drawRun(i, next, j, color);
        i = next;
      }
    }
  }
  const gridModel = (px, cols, rows, wide, tall, base, glass) => screen(model(({ quad }) => {
    const cw = wide / cols, ch = tall / rows;
    // A vertical stretch of identical horizontal runs is one face. Preserve
    // every pixel edge while avoiding two triangles per row of a piano key.
    const active = new Array(cols);
    const emit = (i, run) => {
      const u0 = wide / 2 - i * cw, u1 = wide / 2 - run.end * cw;
      const top = base + tall - run.first * ch, bottom = base + tall - run.after * ch;
      quad([u0, bottom, 0], [u1, bottom, 0], [u1, top, 0], [u0, top, 0], run.color);
    };
    gridRuns(px, cols, rows, glass, (i, end, j, color) => {
      const prev = active[i];
      if (prev && prev.end === end && prev.color === color && prev.after === j) prev.after++;
      else {
        if (prev) emit(i, prev);
        active[i] = { end, color, first: j, after: j + 1 };
      }
    });
    active.forEach((run, i) => emit(i, run));
  }));
  // 🔲 Lines in the world, for the hitboxes: each [x0, y0, z0, x1, y1, z1, ink] is two thin slats crossed along it, seen from either side, so it shows from any way round. A slat is as wide as three thousandths of how far its end is from `at` (the eye), and never thinner than that at a metre and a half: about the same on the screen near and far. A long line is cut in lengths of six metres, so its width follows the eye along it.
  const WIRE_FAR = 90, WIRE_WIDE = 0.003, WIRE_PIECE = 6;
  const plateInk = {
    handle: 0xd3b4ff, peers: 0xd3b4ff, 'player-name': 0xd3b4ff,
    'drone-name': 0x9ce4dc, 'drone-marker': 0x9ce4dc, network: 0x9ce4dc, connection: 0x9ce4dc,
    controls: 0xffccab, hold: 0xffccab, 'target-hint': 0xffccab, 'target-navigation': 0xffccab,
    'object-label': 0xffddae, 'enemy-label': 0xffb8c5, 'target-health': 0xffb8c5, 'damage-label': 0xffb8c5,
    'world-label': 0xc9e6ab, 'world-marker': 0xc9e6ab,
  };
  const hudStrokes = new HudStrokes();
  let wireKept = null; // { set, x, y, z, made }: what stands still, as last built, and where the eye was
  const wireMesh = (list, at, width = WIRE_WIDE, minDistance = 1.5) => model(({ quad }) => {
    const wide = (x, y, z) => width * Math.max(minDistance, Math.hypot(x - at.x, y - at.y, z - at.z));
    for (const [x0, y0, z0, x1, y1, z1, ink] of list) {
      const dx = x1 - x0, dy = y1 - y0, dz = z1 - z0, long = Math.hypot(dx, dy, dz);
      if (long < 1e-6) continue;
      // (Two ways across it, square to it and to each other: level and the other, or for an upright x and z.)
      const up = Math.abs(dy) > long * 0.99, ux = up ? 1 : dz / Math.hypot(dx, dz), uz = up ? 0 : -dx / Math.hypot(dx, dz);
      const vx = (dy * uz) / long, vy = (dz * ux - dx * uz) / long, vz = (-dy * ux) / long;
      const n = Math.ceil(long / WIRE_PIECE);
      for (let k = 0; k < n; k++) {
        const a = [x0 + (dx * k) / n, y0 + (dy * k) / n, z0 + (dz * k) / n], b = [x0 + (dx * (k + 1)) / n, y0 + (dy * (k + 1)) / n, z0 + (dz * (k + 1)) / n];
        const ta = wide(...a), tb = wide(...b);
        for (const [cx, cy, cz] of [[ux, 0, uz], [vx, vy, vz]]) {
          const p = [a[0] - cx * ta, a[1] - cy * ta, a[2] - cz * ta], q = [a[0] + cx * ta, a[1] + cy * ta, a[2] + cz * ta], r = [b[0] + cx * tb, b[1] + cy * tb, b[2] + cz * tb], t = [b[0] - cx * tb, b[1] - cy * tb, b[2] - cz * tb];
          quad(p, q, r, t, ink); quad(t, r, q, p, ink);
        }
      }
    }
  });
  // 🪁 Each device's line as it swings (device.mjs tetherStep), by whose it is: 'own' or the seat. A line not drawn for a moment starts afresh.
  const tethers = new Map();
  const sightRadii = new Map(); // 👂 each sound source's ring, its size eased (the scan below)
  let ownDeviceAt = null; // (this page's device out in the air this frame: { x, y, z, at })
  function drawDeviceLine(key, wrist, flight, eye, right, floor) {
    const end = flight.at.map((v, i) => v + flight.along * (i === 1 ? -.045 : right[i] * .09)), at = performance.now();
    const kept = tethers.get(key), line = tetherStep(kept && at - kept.drawnAt < 250 ? kept : null, wrist, end, camDt, { still: !!reducedMotion?.matches, floor });
    line.drawnAt = at;
    tethers.set(key, line);
    if (tethers.size > 24) for (const [k, l] of tethers) if (at - l.drawnAt > 1000) tethers.delete(k);
    const phase = flight.flutter;
    const points = !reducedMotion?.matches && phase > 0 && phase < 1 ? line.at.map((p, i) => {
      const t = i / (line.at.length - 1);
      const offset = .095 * Math.sin(Math.PI * t) * Math.sin(Math.PI * phase) * Math.sin(Math.PI * (3 * t - 4 * phase));
      return p.map((v, k) => v + right[k] * offset);
    }) : line.at;
    drawCable(points, eye, .0032, .28);
  }
  function drawCable(points, eye, thickness, minDistance) {
    const first = points[0], last = points[points.length - 1];
    if (Math.hypot(last[0] - first[0], last[1] - first[1], last[2] - first[2]) < .025) return;
    const lines = [];
    for (let i = 1; i < points.length; i++) lines.push([...points[i - 1], ...points[i], i % 3 === 0 ? 0xcad8d8 : 0x495565]);
    projector.draw(wireMesh(lines, eye, thickness, minDistance));
    if (glassDrawing) glassOnly(wireMesh(lines, mirrorView.eye, thickness, minDistance)); // 🪞 (a device's line is in the glass too, as thick there as the glass's own eye sees it)
  }
  const panelModels = new Map(); // a world panel's face and slab, by its id
  // Each worn screen shares its last raster at a detail level appropriate for this eye.
  const remoteFaces=new Map();
  let shareAt=-Infinity, shareSig='', shareSent=-Infinity, shareSeat=-1;
  let shareSurface, shareCamera, shareLoading;
  function remoteWrist(frame, far, zoom) {
    let kept=remoteFaces.get(frame.seat);
    const cols=Math.min(FACE_COLS,wristDetail(far,zoom,kept?.cols || 0).cols);
    if (kept?.frame===frame && kept.cols===cols) return kept.model;
    const full=kept?.frame===frame ? kept.full : readFace(frame.image);
    if (!full) return null;
    const face=cols===FACE_COLS ? full : scaleFace(full,cols,Math.round(cols*FACE_ROWS/FACE_COLS));
    const model=gridModel(face.pixels,face.cols,face.rows,WRIST.w,WRIST.h,-WRIST.h/2,null);
    remoteFaces.set(frame.seat,{frame,full,cols,model});
    return model;
  }
  function publishWrist(share,seat,now,worldTime) {
    if (!share || !wristMenuShown) { shareSig=''; return; }
    if (now-shareAt<400 && seat===shareSeat) return;
    shareAt=now;
    if (seat!==shareSeat) shareSig='';
    shareSeat=seat;
    const tab=wristMenuTab || 'replay', live=wristShown?.live;
    const face=scaleFace(wristMenuShown.surface || wristPiecePixels(wristMenuShown,WRIST_MENU_COLS));
    if (live?.me) {
      if (!shareSurface && !shareLoading) shareLoading=import('./scene-canvas.mjs').then(({CanvasScene})=>{
        shareSurface=new CanvasScene(document.createElement('canvas'),{maxTriangles:8192});
        shareCamera=new Projector(shareSurface.scene);
      }).catch(()=>{});
      if (shareSurface) {
        const picture=wristMenuShown.picture;
        const top=Math.max(0,Math.min(FACE_ROWS-1,Math.round((picture?.top || 0)*FACE_ROWS)));
        const bottom=Math.min(FACE_ROWS,Math.round((picture?.height ?? (live.forward || live.orbitAngle!=null ? .70 : .53))*FACE_ROWS));
        const width=Math.max(1,Math.min(FACE_COLS,Math.round((picture?.width ?? 1)*FACE_COLS))), height=Math.max(1,bottom-top);
        shareSurface.resize(width,height);
        shareSurface.beginFrame();
        const shot=tapeShot(live);
        shareCamera.replayCamera(shot,width/height,live.zoom ?? 1,false);
        shareCamera.replaySky(live.scenery?.dome || roomSky);
        drawTapeActors((...part)=>shareCamera.draw(...part),live,live.time ?? worldTime,'watch-share');
        for (const part of live.roomParts || live.scenery?.parts || roomParts) shareCamera.draw(...part);
        shareSurface.present({clear:live.scenery?.sky || sky});
        const pixels=shareSurface.image.data;
        for (let y=0;y<height;y++) face.pixels.set(pixels.subarray(y*width*4,(y+1)*width*4),(top+y)*FACE_COLS*4);
      }
    }
    const image=encodeFace(face), sig=tab+image;
    if (sig===shareSig && now-shareSent<5000) return;
    shareSig=sig; shareSent=now;
    share(tab,image);
  }
  let scoresMade = null; // 📋 the scores tab's list, and what it was made of (wrist.mjs scoreList)
  // 📺 This body's own face with its signal going (wrist.mjs wristSkizz): on the face's pixels before they are a model, so it is the same on every renderer. Motion reduced, a thin static only.
  let skizz = 0;
  const skizzed = (pixels, cols, rows, now) => (skizz > 0 ? wristSkizz(pixels, cols, rows, skizz, now, !!reducedMotion?.matches) : pixels);
  const skizzSig = (now) => (skizz > 0 ? `:skizz${Math.floor(now / (reducedMotion?.matches ? 250 : 33))}` : '');
  let wristShown = null, wristMenuShown = null, wristMenuTab = null; // (🧩 wristMenuShown: the menu's piece, while this body's wrist is up: wrist.mjs wristPiece)
  let filmFace = null;
  function wristFace(mine, out, far, zoom, now, frame) {
    if (frame?.wearable) {
      const piece = frame.wearable.piece, sig = piece.sig(now);
      if (filmFace?.sig !== sig) {
        const { pixels, cols, rows } = wristPiecePixels(piece, RAISED_MENU_COLS);
        filmFace = { sig, model: gridModel(pixels, cols, rows, WRIST.w, WRIST.h, -WRIST.h / 2, null) };
      }
      return filmFace.model;
    }
    if (frame) { const shared=remoteWrist(frame,far,zoom); if (shared) return shared; }
    const blink = Math.floor(now / 500) % 2 === 0, tape = mine && wristShown?.kind === 'tape' ? wristShown : null;
    const own = mine ? wristFaces.get('me') : null, detail = mine && wristMenuShown
      ? { cols: wristOpen ? (wristMenuShown.surface?.cols || RAISED_MENU_COLS) : WRIST_MENU_COLS, hz: wristOpen ? 30 : 10 } : wristDetail(far, zoom, own?.cols || 0), key = mine ? 'me' : `${detail.cols}${out ? '/out' : ''}`;
    let kept = wristFaces.get(key);
    if (!kept) wristFaces.set(key, (kept = { cols: 0, at: -Infinity, sig: '' }));
    // 🧩 Up at the eye, this body's own face is the menu's piece, painted on the face's own grid (wrist.mjs wristPiece): made again when what it shows changes, as often as its tier steps.
    if (mine && wristMenuShown && detail.cols >= WRIST_MENU_COLS) {
      if (!wristOpen && !skizz && kept.cols === detail.cols && now - (kept.checked ?? -Infinity) < 100) return kept.model;
      kept.checked = wristOpen ? -Infinity : now;
      const sig = `menu:${wristMenuShown.sig()}${skizzSig(now)}`;
      if (kept.model && kept.cols === detail.cols && (kept.sig === sig || now - kept.at < 1000 / (detail.hz || 20))) return kept.model;
      const { cols, rows, pixels } = (wristOpen && wristMenuShown.surface) || wristPiecePixels(wristMenuShown, detail.cols);
      Object.assign(kept, { cols, at: now, sig, tab: wristMenuTab || 'replay', model: gridModel(skizzed(pixels, cols, rows, now), cols, rows, WRIST.w, WRIST.h, -WRIST.h / 2, null) });
      return kept.model;
    }
    const t = new Date(), sig = (tape ? 'tape' : `${t.getHours()}:${t.getMinutes()}:${t.getSeconds()}:${out && blink}`) + (mine ? skizzSig(now) : '');
    if (kept.model && kept.cols === detail.cols && kept.sig === sig && !(tape && detail.hz && now - kept.at >= 1000 / detail.hz)) return kept.model;
    const face = tape ? { ...tape, rec: blink } : { kind: 'clock', h: t.getHours(), m: t.getMinutes(), s: t.getSeconds(), colon: t.getSeconds() % 2 === 0, rec: out && blink };
    const { cols, rows, pixels } = wristPixels(detail.cols, face);
    Object.assign(kept, { cols, at: now, sig, tab: tape ? 'replay' : 'clock', model: gridModel(mine ? skizzed(pixels, cols, rows, now) : pixels, cols, rows, WRIST.w, WRIST.h, -WRIST.h / 2, null) });
    return kept.model;
  }
  let filmActors = null, gibLayer = null;
  function recordPart(part) {
    filmActors.push(part);
    gibLayer?.push(part);
  }
  const filmModels = new WeakMap(), filmCopies = new WeakMap(), filmBodyBuffers = new WeakMap();
  // Authored animations reuse a writable vertex buffer. Keep the exact
  // sampled mesh, sharing static geometry across the rolling recording.
  const objectSkins = new WeakMap();
  function filmSource(shape, time, mesh = sourceFrame(shape, time).vertices) {
    let surface = objectSkins.get(shape);
    if (surface === undefined) {
      // Using the current frame keeps the shared animated vertex buffer intact.
      surface = objectSkin(sourceFrame(shape, time));
      objectSkins.set(shape, surface);
    }
    if (surface) setSkin(mesh, surface);
    if (filmActors) {
      let kept = filmModels.get(shape);
      if (!kept || (shape.animated && kept.time !== time)) {
        kept = { time, copy: mesh.slice() };
        filmModels.set(shape, kept);
      }
      filmCopies.set(mesh, kept.copy);
    }
    return mesh;
  }
  const deckRows=new Float32Array(DECK_COUNT*16), deckStamps=[];
  let stoneBoards=null,deckSurface,deckView,deckReceiver=null,deckAt=-Infinity,deckTriangles=0;
  let bankReflection, bankDrawing = false;
  let reflectionHold = false;
  let approachOnly = false; // (🌊 the Gib Shop approach has the picture: nothing of the world is drawn after it, only the HUD)
  const LIVE_MIRROR = typeof location !== 'undefined' && new URLSearchParams(location.search).has('mirror');
  const BANK_BUDGET = 2; // ms of tracing a frame for the bowl's reflection
  let mirrorSurface, mirrorView, mirrorDrawing = false, mirrorReady = false, mirrorAt = -Infinity;
  // 🪞 The glass by the mat (glass.mjs) has the floor's second drawing when it is in sight: `glassDrawing`, this frame's is the glass's; `glassHold`, the shape at hand stays out of it; `glassSide`, +1 with the eye north of the glass and -1 south; `glassShown`, when it last was.
  // 🐢 A device whose picture has been made as small as it goes and is slow still (the lowest step, once reached) gives up the glass's second drawing for the rest of the visit: about a quarter of a frame's drawing where the glass is in sight (2026-12-12, fixa, a small Android phone at 25 fps). The glass is then drawn plain, as it is where there is no card.
  let slowDevice = false;
  let tileSample = null;
  let tileWall = null, tileView = false, glassDrawing = false, glassHold = false, glassAlone = false, glassSide = 1, glassShown = -Infinity, glassFrame = GLASS_FULL; // (`glassAlone`: the shape at hand is in the glass and nowhere else)
  let tileBackdrop, tileResident;
  const glassOnly = (made, x = 0, y = 0, z = 0, yaw = 0, pitch = 0, scale = 1, roll = 0) => {
    if (reflectionHold) return;
    const wall = tileView && made === tileWall;
    if (wall && tileBackdrop) made = tileBackdrop;
    const kept = beyondGlass(made, glassSide, x, y, z, yaw, pitch, scale, roll, tileView, wall);
    if (!kept) return;
    // Reuse the fixed bank cut and whole models eligible in the eye (the
    // mat, rigid parts and posed swimmers). Other cuts and the changing
    // handrail keep their original path.
    if (wall || (kept === made && projector.resident)) mirrorView.resident = tileResident;
    try { mirrorView.draw(kept, x, y, z, yaw, pitch, scale, roll, wall); }
    finally { mirrorView.resident = null; }
  };
  // 🪞 The mirror's eye is under the court, so whatever stands under the court (the floors of the tower below, seen since its offices were opened) stood between it and the glass and showed in the reflection as if the roof were open. Only what is over the court is drawn for it, cut along the court (platform-material.mjs aboveDeck); a cut is kept for as long as its thing stands as it did, as the tower's do. (2026-12-04, @jeffrey: "the reflection … we can see through from the roof")
  const MIRROR_FLOOR = 0.002, mirrorCuts = new WeakMap();
  const overMirror = (made, y, pitch, scale, roll) => {
    const kept = mirrorCuts.get(made);
    if (kept && kept.y === y && kept.pitch === pitch && kept.scale === scale && kept.roll === roll) return kept.out;
    const out = aboveDeck(made, MIRROR_FLOOR, y, pitch, scale, roll);
    if (out !== made) mirrorCuts.set(made, { y, pitch, scale, roll, out }); // (a whole one, over the court, costs nothing to find again)
    return out;
  };
  const reflect = (made,x,y,z,yaw,pitch,scale,roll) => {
    if (reflectionHold) return;
    if (deckReceiver) {
      const clipped=aboveDeck(made,deckReceiver.yMax+.002,y,pitch,scale,roll);
      if (clipped) deckView.draw(clipped,x,y,z,yaw,pitch,scale,roll);
    }
    if (bankDrawing) bankReflection.add(made, x, y, z, yaw, pitch, scale, roll);
    if (mirrorDrawing) { const kept = overMirror(made, y, pitch, scale, roll); if (kept) mirrorView.draw(kept, x, y, z, yaw, pitch, scale, roll); }
    if (glassDrawing && !glassHold) glassOnly(made, x, y, z, yaw, pitch, scale, roll);
  };
  let bodyFlip = null;
  const projectPart = (x,y,z,near) => bodyFlip
    ? projector.project(...bodyFlip.point(x,y,z),near) : projector.project(x,y,z,near);
  // 🪽 While a death is seen from heaven the world comes in round the fallen body (death-show.mjs):
  // by 24 m chunks, a chunk drawn once the ring reaches its middle, dropping the last 40 m into place.
  let revealing = null;
  const draw = (made, x = 0, y = 0, z = 0, yaw = 0, pitch = 0, scale = 1, roll = 0, staticShadow = true, recorded = made, submitted = null) => {
    if (approachOnly) return;
    if (oldPatchKey !== null && skinOf(made)?.[0] === oldPatchKey) return;
    if (revealing) {
      y = revealHeight(revealing, x, y, z);
      if (y === null) return;
    }
    if (bodyFlip) [x, y, z, yaw, pitch, scale, roll] = bodyFlip(x, y, z, yaw, pitch, scale, roll);
    if (glassAlone) { if (glassDrawing) glassOnly(made, x, y, z, yaw, pitch, scale, roll); return; }
    if (filmActors && filmCopies.has(recorded)) {
      const skin = skinOf(recorded);
      recorded = filmCopies.get(recorded);
      if (skin) setSkin(recorded, skin);
    }
    // 🪐 What stands on a hung planet is drawn where the planet is drawn, as it is (not spread round the land's ball).
    if (hungNow.length && projector.bends && projector.planet)
      for (const m of hungNow)
        if ((x - m.x) ** 2 + (y - m.y) ** 2 + (z - m.z) ** 2 < m.hold * m.hold) {
          projector.bends = false;
          if (filmActors) recordPart([recorded, x + m.sx, y + m.sy, z + m.sz, yaw, pitch, scale, roll]);
          projector.draw(made, x + m.sx, y + m.sy, z + m.sz, yaw, pitch, scale, roll);
          projector.bends = true;
          if (casting && submitted) submitted(x + m.sx, y + m.sy, z + m.sz, yaw, pitch, scale, roll);
          return;
        }
    if (filmActors) recordPart([recorded, x, y, z, yaw, pitch, scale, roll]);
    reflect(made,x,y,z,yaw,pitch,scale,roll);
    if (rcDrawing && rcCamera.scene.triangleCount<rcCamera.scene.maxTriangles-128)
      rcCamera.draw(made,x,y,z,yaw,pitch,scale,roll);
    if (roomRec) roomRec.push([made, x, y, z, yaw, pitch, scale, roll]);
    projector.draw(made, x, y, z, yaw, pitch, scale, roll, made === tileWall);
    if (casting && submitted) submitted(x, y, z, yaw, pitch, scale, roll);
    if (casting && staticShadow && !pitch && !roll && boxesOf(made)) casters.push(made, x, y, z, yaw, scale);
  };
  // Raised screens render the recorded world from its own camera. Distant
  // wrist faces use the map. Front-camera and XR feeds use the geometry inset.
  const tapeBody = (fd, p, i, now, f, rigPrefix, grip, style, hair = style?.mesh, converge = 0) => {
    if (p.bikeTurn && p.bike) p = { ...p, yaw: p.yaw + p.bikeTurn };
    if (p.spinTurn && !p.bike) p = { ...p, yaw: p.yaw + p.spinTurn }; // 🌀 (spin.mjs)
    if (p.monowheel) p = {...p, yaw:boardShoulderYaw(p), y:p.y+boardDeckHeight(p.monowheel)-boardCrouch(p)};
    const flip = playerTurn(p);
    if (flip) {
      const drawPart = fd;
      fd = (mesh, ...pose) => drawPart(mesh, ...flip(...pose));
    }
    const yaw = (p.yaw * Math.PI) / 180, rig = rigOf(`${rigPrefix}:${i}`, p, now), right = direction(p.yaw - 90), ahead = direction(p.yaw);
    const sliding = rig.slide > 0 ? standOf(rig, p, p.y - CFG.eyeHeight, now, i, false, p.y - eyeHeightOf(p)) : null;
    const base = sliding?.base ?? p.y - CFG.eyeHeight;
    fd(f.torso, p.x, base, p.z, yaw, rig.lean, 1, rig.tilt);
    const headLean = rig.lean * .55 + AIM_HEAD.lean * (grip?.raise || 0);
    const headTilt = rig.tilt * .6 + AIM_HEAD.tilt * (grip?.raise || 0);
    const head = headOnNeck(p.x, base, p.z, {yaw, lean:rig.lean, tilt:rig.tilt}, {yaw, lean:headLean, tilt:headTilt});
    fd(f.head, ...head, yaw, headLean, 1, headTilt);
    if (hair) fd(hair, ...head, yaw, headLean, 1, headTilt);
    fd(eyeFor(p, i, now, null, mouthPose(p, now), f.lightMouth, style, null, converge), ...head, yaw, headLean, 1, headTilt);
    const bone = (made, a, b2) => { const dx = b2[0] - a[0], dy = b2[1] - a[1], dz = b2[2] - a[2]; fd(made, a[0], a[1], a[2], Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz))); };
    for (const side of [-1, 1]) {
      const turn = rig.phase + (side === 1 ? Math.PI : 0), swing = Math.sin(turn) * rig.amp * (rig.back ? -1 : 1), lift = rig.ground === false ? 0.2 : Math.max(0, Math.cos(turn)) * rig.amp * 0.17;
      const hip = turnedPoint([-0.125 * side, 0.74, 0], yaw, rig.lean, rig.tilt).map((v, k) => v + [p.x, base, p.z][k]), foot = [hip[0] + ahead.x * swing * 0.36, base + 0.075 + lift, hip[2] + ahead.z * swing * 0.36]; // (the hip and the shoulder where the leaned trunk has them, as the whole body's are)
      const leg = sliding?.legs[side === 1 ? 1 : 0];
      const [knee, ankle] = leg ? [leg.knee, leg.ankle] : jointOf(hip, foot, LEG[0], LEG[1], [ahead.x, 0.25, ahead.z]);
      bone(f.thigh, leg?.hip || hip, knee); bone(f.shin, knee, ankle);
      fd(f.shoe, ankle[0], ankle[1] - 0.075, ankle[2], leg?.yaw ?? yaw, Math.min(0.9, (leg?.lift ?? lift) * 3.2));
      const S = turnedPoint([-0.27 * side, 1.27, 0], yaw, rig.lean, rig.tilt).map((v, k) => v + [p.x, base, p.z][k]), hang = ARM[0] + ARM[1] - 0.05, pitch = -0.3 - swing * 0.6;
      const to = [S[0] - Math.sin(yaw) * Math.sin(pitch) * hang + right.x * 0.04 * side, S[1] - Math.cos(pitch) * hang, S[2] - Math.cos(yaw) * Math.sin(pitch) * hang + right.z * 0.04 * side];
      reachGrip(to, grip, side);
      const [elbow, wrist] = jointOf(S, to, ARM[0], ARM[1], [-ahead.x + right.x * 0.5 * side, 0.1, -ahead.z + right.z * 0.5 * side]);
      if (grip?.raise) {
        const contact = grip.raise * grip.reach;
        for (let k = 0; k < 3; k++) wrist[k] += (to[k] - wrist[k]) * contact;
      }
      bone(f.upperArm, S, elbow); bone(f.forearm, elbow, wrist);
      const hand = wristHand({ elbow, wrist });
      fd(f.hand, hand.x, hand.y, hand.z, hand.yaw, hand.pitch);
    }
  };
  // (A place in the world as the frame's triangles have it: x and y in the picture before the card bends it, and how far ahead of the eye. Null when it is not well in front of the eye.)
  const sceneSpot = ([x, y, z]) => {
    const e = projector.eye, r = projector.right, u = projector.up, f = projector.forward;
    let wx = x - e.x, wy = y - e.y, wz = z - e.z;
    if (projector.planet && projector.bends) [wx, wy, wz] = bend(wx, y - projector.ground, wz, projector.planet, e.y - projector.ground);
    const depth = wx * f[0] + wy * f[1] + wz * f[2];
    if (!(depth > EYE_NEAR + 0.03)) return null;
    const px = (wx * r[0] + wy * r[1] + wz * r[2]) / depth, py = (wx * u[0] + wy * u[1] + wz * u[2]) / depth, k = projector.bend(px, py), wider = projector.card ? projector.stretch || 1 : 1;
    return { x: px * k * projector.sx * wider + (projector.shiftX || 0), y: py * k * projector.sy * wider + (projector.shiftY || 0), depth };
  };
  // Cache by film frame so a paused picture takes no second scene draw.
  const TAPE_FPS = 30;
  let orbitStarted = null, orbitBearing = 0;
  const insetKept = { at: -Infinity, n: 0, tall: 0, verts: null, uvs: null };
  function tapeShot(live) {
    if (live.shot) return live.shot;
    const follow = live.me;
    if (live.forward) {
      const {origin:eye,dir} = actionRay(follow);
      const turn = eyeTurn(follow);
      const up = direction(follow.yaw, (follow.pitch || 0)+90);
      return {eye, aim:along(eye,dir,10), up:turn?.vector(up.x,up.y,up.z)};
    }
    return live.orbitAngle != null ? wristOrbitCamera(follow, live.orbitAngle) : tapeCamera(follow, live);
  }
  const reelRain = model(({ box }) => box(0, 0, 0, 0.018, 0.25, 0.018, 0x9ebcda));
  const reelSnow = model(({ box }) => box(0, 0, 0, 0.055, 0.055, 0.055, 0xe2edf4));
  // Wrap a fixed field around the recorded eye. Rewinding returns every drop to its place.
  function tapeWeather(draw, live, t) {
    const weather = live.scenery?.weather;
    if (!weather || !(weather.rain || weather.snow)) return;
    const eye = tapeShot(live).eye, wind = heading(weather);
    const wrap = (v, span) => ((v % span) + span) % span;
    for (const snow of [false, true]) {
      const wet = snow ? weather.snow : weather.rain;
      if (!(wet > 0)) continue;
      const count = Math.ceil(80 * Math.min(1, 0.15 + wet)), drift = (weather.wind || 0) * (snow ? 0.24 : 0.12);
      for (let i = 0; i < count; i++) {
        const sway = snow ? Math.sin(t * 1.3 + i) * 0.45 : 0;
        const x = eye.x - 9 + wrap(i * 7.417 + t * drift * wind.x + sway - eye.x, 18);
        const z = eye.z - 9 + wrap(i * 5.891 + t * drift * wind.z - eye.z, 18);
        const y = eye.y - 3 + wrap(i * 2.937 - t * (snow ? 1.2 : 10 + i % 4) - eye.y, 10);
        if (y > 0) draw(snow ? reelSnow : reelRain, x, y, z, 0, snow ? 0 : -wind.z * drift * 0.07, 1, wind.x * drift * 0.07);
      }
    }
  }
  function drawTapeActors(fd, live, worldTime, rigPrefix = 'tape') {
    const now = worldTime * 1000, follow = live.me;
    tapeWeather(fd, live, worldTime);
    if (live.actors) {
      for (const [mesh, ...pose] of live.actors) {
        if (!mesh.indices || rigPrefix === 'export') { fd(mesh, ...pose); continue; }
        let out = filmBodyBuffers.get(mesh.indices);
        if (!out) {
          out = new Float32Array(mesh.indices.length * 6);
          filmBodyBuffers.set(mesh.indices, out);
          if (mesh.skin) setSkin(out, mesh.skin);
        }
        fd(unpackBodyPose(mesh.indices, mesh.vertices, out), ...pose);
      }
      return;
    }
    if (live.flower) drawFlowerFire(fd,live.flower,worldTime,drawFlower(fd,live.flower,worldTime));
    (live.players || []).forEach((q, i) => {
      if (live.forward && i === live.as) return;
      const corpse = !q?.alive && live.parts?.some(g => g.seat === i);
      const p = i === live.as && !corpse ? follow : q;
      if (p?.alive && Number.isFinite(p.x)) {
        const member = live.members?.find(m => m.seat === i);
        tapeBody(fd, p, i, now, fighterFor(i, member), rigPrefix, null, hairStyle(member?.handle));
      }
    }); // (the one the tape follows is seen to its end: `me`, alive, in its own seat's place)
    for (const [id, hx, hy, hz, hyaw, kind, stage, age] of live.jungle?.cats || live.heads || []) {
      if (isCat(kind)) {
        (trailArt ||= jungleArt()).cat(fd, kind, hx, hy, hz, hyaw, stage, worldTime);
        continue;
      }
      const formed = formedEnemy(age);
      if (formed < 1) fd(enemyArrivalMesh, hx, hy, hz, formed * 2.2, 0, 2 - formed);
      const own = kind ? enemyBody(kind, stage || 0) : null, n = Number(String(id).replace(/\D/g, '')) || 0, t = now / 1000 + n * 0.37;
      if (own) fd(sourceFrame(own, worldTime).vertices, hx, hy - (bossBody(kind,stage)?.centerY ?? ENEMIES[kind].centerY ?? 0) * formed, hz, (hyaw * Math.PI) / 180, 0, formed);
      else fd(enemyHeads[(Math.sin(t * 9) > 0 ? 2 : 0) + (Math.sin(t * 23) > 0.2 ? 1 : 0)], hx, hy, hz, (hyaw * Math.PI) / 180, Math.sin(t * 2.3) * 0.18, 2.4 * formed, Math.sin(t * 3.1) * 0.35);
    }
    for (const g of live.parts || []) {
      const fig = g.seat == null ? null : fighterFor(g.seat, live.members?.find(m => m.seat === g.seat));
      const m = fig?.[g.part] || goreModels[g.part];
      if (m) fd(m, g.x, g.y, g.z, g.yaw, g.pitch, g.scale, g.roll);
    }
    if (!live.fx) {
      for (const b of live.bullets || []) fd(tracer, b.x, b.y, b.z);
      for (const r of live.rockets || []) if (!live.scenery?.film || !isLauncher(r.weaponId))
        fd(rocket, r.x, r.y, r.z, Math.atan2(r.dir.x, r.dir.z));
    }
    for (const b of live.balls || []) fd(ballFor(), b.x, b.y, b.z, Math.atan2(b.vx, b.vz), worldTime * Math.hypot(b.vx, b.vz) / BALL.r);
    for (const d of live.drones || []) fd(droneModel(), d.x, d.y, 0, Math.sign(d.dir) * Math.PI / 2);
    for (const b of live.bikes || []) {
      if (!isRideBoard(b)) continue;
      const rider = live.players[b[5]] || { x: b[1], y: b[2], z: b[3], yaw: b[4], monowheel:{type:boardType(b), skates:isRollerSkates(b)} };
      drawBoard(rider.bikeTurn ? {...rider, yaw:rider.yaw + rider.bikeTurn} : rider, rider.y - CFG.eyeHeight, fd);
    }
    const positions = new Map((live.items || []).map(it => [it.id, it]));
    for (const o of live.objects || []) {
      if (!o.geometry) continue;
      const it = positions.get(o.id);
      if (o.item && !it) continue;
      if (live.forward && it?.holder === live.as && it.kind === 'shoot') continue;
      const p = live.players[it?.holder], pos = it || o;
      let x = pos.x, y = pos.y || 0, z = pos.z, yaw = (it?.spin || 0) * worldTime, pitch = 0, roll = 0;
      if (p) ({x,y,z,yaw,pitch,roll=0} = heldPose(playerTurn(p), handPose(p)));
      if (o.geometry.format === OBJECT_FORMAT) fd(sourceFrame(o.geometry, worldTime).vertices, x, y, z, yaw, pitch, 1, roll);
      else {
        const posed = poseObject(o, worldTime);
        const m = objectModels.get(o.geometry)?.model;
        if (m && !o.geometry.motion) fd(m, x, y, z, yaw, pitch, 1, roll);
        else fd(model(({ box }) => { for (const b of posed.geometry.boxes) box(b.x, b.y, b.z, b.w, b.h, b.d, b.color, INK, PAPER); }), x + posed.x-o.x, y + (posed.y || 0)-(o.y || 0), z + posed.z-o.z, yaw, pitch, 1, roll);
      }
    }
    for (const e of live.effects || []) {
      if (e.type === 'blast') fd(blast, e.at.x, e.at.y, e.at.z, 0, 0, 0.2 + e.age * 8);
      if (e.type === 'shot' && e.age < 0.1) fd(muzzleFlare, e.at.x, e.at.y, e.at.z, 0, 0, 1 - e.age * 10);
    }
  }
  function drawClouds(camera,clouds,draw) {
    const [x,y,z]=camera.forward;
    const yaw=Math.atan2(-x,-z), pitch=Math.asin(Math.max(-1,Math.min(1,y)));
    clouds.sort((a,b)=>b[0]-a[0]);
    for (const [,picture,x,y,z,wide,roll] of clouds) draw(picture,x,y,z,yaw,pitch,wide,roll);
  }
  let replaySurface, replayCamera, cinemaCamera, wristStamp, filmSea;
  const filmVolumes=new LightVolumes();
  let lastPicture = null;
  function replayScene(camera, live, aspect) {
    const film=live.scenery?.film && live.scenery;
    const zoom=film && aspect<1 ? Math.min(1.45,1/aspect) : live.zoom ?? 1;
    const lens=camera.replayCamera(tapeShot(live),aspect,zoom,backend!=='canvas2d');
    const fd=(...part)=>camera.draw(...part);
    const light=film?.light;
    const course=film?.course && voyage(lens.time,light?.focusedBowl);
    camera.replaySky(live.scenery ? live.scenery.dome : roomSky,course && skyFrame(course));
    drawTapeActors(fd, live, live.time);
    for (const part of live.fx || []) fd(...part);
    for (const part of live.roomParts || live.scenery?.parts || roomParts) fd(...part);
    lens.time ??= live.time;
    const clear=live.scenery?.sky || sky;
    if (!film) return {lens,clear,roofLayer,softLayers};

    // The wall and the full screen are two ordinary world passes. Project
    // the lamp, waves and translucent sprites again from this eye. The live
    // view can still be drawing the shop, so keep its mutable buffers separate.
    const {eye,forward:f}=camera;
    const metal=light ? shineOf(light.lamp,light.power,undefined,camera) : filmLight(camera);
    metal.zenith=light?.zenith;
    if (course) {
      metal.seaEye=[eye.x,eye.y,eye.z];
      lens.water=immersion(waterSurface(course,eye.x,eye.z,eye.y),eye.y);
      if (course.surge || eye.y>3.5 || eye.y<0 || Math.hypot(eye.x,eye.z)>13) {
        if (!filmSea) {
          filmSea=oceanGrid(false,3);
          setSkin(filmSea.vertices,filmSea.skin);
        }
        fd(filmSea.update(course,eye,camera.card));
      }
    }
    const {rockets=[],bursts,still}=live, tick=live.time*HZ;
    const fight=rocketLights(light?.rocket,tick,rockets,bursts,still,light?.rocket?.door);
    const lights=fight ? bowlLights(light.midnight,null,fight) : light?.lights;
    const volumes=camera.card && !lens.daylight && filmVolumes.begin(camera,live.time,still,lens.qualityLevel);
    if (course && volumes && lights) bowlVolumes(volumes,lights,fight || light.court);
    const clouds=[];
    for (const [,mesh,x,y,z,wide,roll] of live.clouds || []) {
      const far=(x-eye.x)*f[0]+(y-eye.y)*f[1]+(z-eye.z)*f[2];
      if (far>0) clouds.push([far,mesh,x,y,z,wide,roll]);
    }
    if (bursts.length || rockets.length) {
      drawRocketFight({rockets,bursts,tick,eye,camera,draw:fd,clouds,volumes,
        cheap:!camera.card || lens.qualityLevel>=2,still});
      lens.rocketWaves=rocketWaves(camera,bursts,still);
    }
    drawClouds(camera,clouds,fd);
    let shadow;
    if (live.shadow) {
      // The same closed volume can be projected from any eye. Roll back
      // the whole caster if the smaller wall target runs out of triangles.
      const first=camera.scene.triangleCount;
      camera.overflow=false;
      fd(live.shadow.mesh);
      if (camera.overflow) camera.scene.triangleCount=first;
      else shadow={first,count:camera.scene.triangleCount-first,shade:live.shadow.shade};
      camera.overflow=false;
    }
    lens.unit=1/(live.full ? layoutWidth : TEXTURE_SIZE);
    return {lens,clear,metal,lights,volumes,shadow,worldWaves:lens,daylight:lens.daylight,
      darkOutline:lens.darkOutline,roofLayer,stoneLayer,flagstoneLayer,softLayers};
  }
  function renderReplay(live, frame, aspect, layer) {
    if (!replaySurface) {
      replaySurface = host.replayTarget();
      replayCamera = new Projector(replaySurface.scene);
      replayCamera.textures = projector.textures;
      replayCamera.marks = true;
    }
    if (!lastPicture || lastPicture.recording !== live.recording || lastPicture.frame !== frame ||
        lastPicture.zoom !== live.zoom || lastPicture.aspect !== aspect || lastPicture.layer !== layer) {
      replaySurface.scene.beginFrame();
      replaySurface.present(replayScene(replayCamera, live, aspect), layer);
      lastPicture = { recording: live.recording, frame, zoom: live.zoom, aspect, layer };
    }
  }
  function projectFilm(reel, now, still, aspect) {
    const live = reel.read(now, still);
    renderReplay(live, live.frame, aspect, DECK_MIRROR_LAYER);
    return !!replaySurface.flipY;
  }
  function drawReplayFace(quad, live, frame, aspect) {
    renderReplay(live, frame, aspect, replayLayer);
    for (const p of quad) projector.includeScreenPoint(p.x, p.y);
    replayQuad(quad, replayLayer, replaySurface.flipY);
    if (live.hud) {
      const width = Math.max(1, Math.round(TEXTURE_SIZE * Math.min(1, aspect)));
      const height = Math.max(1, Math.round(TEXTURE_SIZE / Math.max(1, aspect)));
      const { health, first } = live.hud;
      if (!wristStamp || wristStamp.width !== width || wristStamp.height !== height ||
          wristStamp.health !== health || wristStamp.first !== first) {
        const pixels = new Uint8ClampedArray(width * height * 4);
        inkReplayStamp({ width, height, data: pixels }, live.hud);
        host.texture(stampLayer, { width, height, pixels });
        wristStamp = { width, height, health, first };
      }
      replayQuad(quad, stampLayer, false, .000001);
    }
  }
  function replayQuad(quad, layer, flipY, bias = 0) {
    const scene = host.scene;
    for (const corners of [[0, 1, 2], [0, 2, 3]]) {
      const tri = scene.triangleCount++;
      for (let i = 0; i < 3; i++) {
        const k = corners[i], p = quad[k], u = Number(k === 1 || k === 2);
        const v = Number(flipY ? k < 2 : k >= 2);
        scene.vertices.set([p.x, p.y, p.near - bias, 1, 5, 9], tri * 18 + i * 6);
        scene.uvs.set([u * p.invZ, v * p.invZ, p.invZ, layer], tri * 12 + i * 4);
      }
    }
  }
  function wristTapeInset(pose, live, worldTime) {
    const e = projector.eye, scene = host.scene, follow = live.me;
    if (!follow || !e || (e.x - pose.x) * pose.n[0] + (e.y - pose.y) * pose.n[1] + (e.z - pose.z) * pose.n[2] <= 0.01) return; // (seen from behind, or edge on: its back)
    const spots = wristCorners(pose).map(sceneSpot);
    if (spots.some((c) => !c) || scene.triangleCount + 64 > scene.maxTriangles) return;
    // (The layer the tape lies in, in front of the face: a centimetre deep, and deeper as the eye goes in to the wrist, when nothing can come between them.)
    const deep = 0.012 + 0.12 * wristIn, range = projector.range;
    const quad = spots.map((c) => ({ x: c.x, y: c.y, invZ: 1 / c.depth, near: depthAt(range, Math.max(EYE_NEAR + 0.01, c.depth - Math.min(deep, c.depth * 0.5))), far: depthAt(range, Math.max(EYE_NEAR + 0.02, c.depth - 0.001)) }));
    // 🧩 With the menu's piece on the face (its `back` while a tape plays), the tape is laid over the face above its row of tabs and no lower, so the tabs, painted on the face, are seen under it: its foot comes up to the tabs' top (a share `tall` of the face, from its top), and its camera is as wide for that as the face is.
    const picture = wristMenuShown?.picture;
    const tall = picture?.height ?? (live.forward || live.orbitAngle != null ? 0.70 : wristMenuShown ? 0.53 : 1);
    const wide = picture?.width ?? 1;
    const mix = (a, b, t) => ({ x: a.x + (b.x-a.x)*t, y: a.y + (b.y-a.y)*t, near: a.near + (b.near-a.near)*t, far: a.far + (b.far-a.far)*t, invZ: a.invZ + (b.invZ-a.invZ)*t });
    const top = picture?.top || 0;
    const topLeft = mix(quad[0], quad[3], top), topRight = mix(quad[1], quad[2], top);
    if (tall < 1) { quad[3] = mix(quad[0], quad[3], tall); quad[2] = mix(quad[1], quad[2], tall); }
    quad[0] = topLeft; quad[1] = topRight;
    if (wide < 1) { quad[1] = mix(quad[0], quad[1], wide); quad[2] = mix(quad[3], quad[2], wide); }
    const start = scene.triangleCount, filmFrame = Math.floor((live.time ?? worldTime) * TAPE_FPS);
    if (live.recording !== undefined && projector.marks) return drawReplayFace(quad, live, filmFrame, WRIST.w * wide / (WRIST.h * (tall - top)));
    const held = insetKept.at === filmFrame && insetKept.scenery === live.scenery && insetKept.zoom === live.zoom && insetKept.top === top && insetKept.orbit === live.orbitAngle && insetKept.n && insetKept.tall === tall && insetKept.wide === wide && start + insetKept.n <= scene.maxTriangles;
    if (held) {
      scene.vertices.set(insetKept.verts.subarray(0, insetKept.n * 18), start * 18);
      if (scene.uvs && insetKept.uvs) scene.uvs.set(insetKept.uvs.subarray(0, insetKept.n * 12), start * 12);
      scene.triangleCount = start + insetKept.n;
    } else {
      const shot = tapeShot(live);
      tapecam.camera(shot.eye, shot.aim, WRIST.w * wide / (WRIST.h * (tall - top)), 0, undefined, shot.up);
      if (live.zoom) { tapecam.sx *= live.zoom; tapecam.sy *= live.zoom; }
      drawTapeActors((...args) => tapecam.draw(...args), live, live.time ?? worldTime);
      for (const part of live.roomParts || live.scenery?.parts || roomParts) tapecam.draw(...part);
      // (This frame of the footage, kept as its camera drew it, before it is laid on the face.)
      const n = scene.triangleCount - start;
      if (!insetKept.verts || insetKept.verts.length < n * 18) insetKept.verts = new Float32Array(Math.ceil(n * 1.5) * 18 + 18);
      insetKept.verts.set(scene.vertices.subarray(start * 18, scene.triangleCount * 18));
      if (scene.uvs) {
        if (!insetKept.uvs || insetKept.uvs.length < n * 12) insetKept.uvs = new Float32Array(Math.ceil(n * 1.5) * 12 + 12);
        insetKept.uvs.set(scene.uvs.subarray(start * 12, scene.triangleCount * 12));
      }
      insetKept.n = n; insetKept.at = filmFrame; insetKept.scenery = live.scenery; insetKept.zoom = live.zoom; insetKept.top = top; insetKept.orbit = live.orbitAngle; insetKept.tall = tall; insetKept.wide = wide;
    }
    const end = scene.triangleCount;
    if (projector.marks) {
      for (const p of quad) projector.includeScreenPoint(p.x, p.y);
    }
    scene.triangleCount = insetTriangles(scene.vertices, start, end, scene.maxTriangles, quad, { a: tapecam.range.a, b: tapecam.range.b, ground: live.scenery?.sky || sky || rgb(PALETTES[paletteName].sky), lift: projector.marks ? 4 : 0 });
    // 🌫️ (The card is told how far off each shape is, for what is in focus: the tape is as far off as the face it is on.)
    if (scene.uvs) { const far = 1 / Math.max(1e-4, (spots[0].depth + spots[2].depth) / 2); for (let t = start; t < scene.triangleCount; t++) { const u = t * 12; scene.uvs[u + 2] = scene.uvs[u + 6] = scene.uvs[u + 10] = far; } }
  }
  // A white core and four tapered rays, rooted at the animated barrel tip.
  const muzzleFlare = model(({ tri }) => {
    const rim = [[-0.18, 0], [-0.028, 0.018], [0, 0.095], [0.028, 0.018],
      [0.18, 0], [0.028, -0.018], [0, -0.075], [-0.028, -0.018]];
    for (let i = 0; i < rim.length; i++) {
      const a = [...rim[i], 0.025], b = [...rim[(i + 1) % rim.length], 0.025];
      tri([0, 0, 0], a, b, [0xffffec, 0xffaa36, 0xffaa36]);
      tri([0, 0, 0.15], b, a, [0xffecc0, 0xffaa36, 0xffaa36]);
    }
  });
  let episodePlate = null;
  // The Linux Electron host uses this name for its Maglev filter.
  function drawRaxWorld({
    blueprint = false, simulationRate = 1, frameAt = null, // the frame's own time (the browser's, the one the body was sampled at): the camera is eased by it
    filmSample = null,
    xr = null, headset = false, headsetControls = null,
    players = [],
    me,
    camera,
    spectator = false, spectatorFocus = null,
    idleCamera = null, idleEffect = 0,
    trial = null, gate = null, // 'account' | 'handle': what a visitor needs before a seat.
    tvMode = false, attractPing = false, tvWall = null, guestLogin = null, guestStart = false, guestLive = null, titleInput = null, steamMode = null, guestHint = null, mirrorHint = null, pair = null, onPairCode = null,
    controller,
    facecam = null, puppetKey = false,
    padLayout = 'standard', // 🎮 'm30' or 'dpad': a pad with no sticks, and the hints are said in its buttons
    call = null, // 📞 the words being said this moment (voice.mjs `saying`): the speaker's picture and the words, top left
    padSaid = null, // 🎮 { id, layout, text }: the pad in the hand, drawn over the controls bottom right, with its name for a few seconds after it is first touched
    seat = 0,
    third = false,
    drones = [], // 🤖 the game's dumb robots: { id, x, y, dir }
    scheme = null, // 🎮 the room's scheme (schemes.mjs): its ledges, legend and what it hides
    bops = [], // bops landed, by seat
    combos = [], // 🔗 a chain in the air, by seat: [how many, worth] or 0
    matSpeaker = null,
    trickEnd = null, // 🏅 your run of bounces or flips that just ended: { game, count, rank, best, record, top } (trick-calls.mjs)
    debug = false, // 🔲 a game's hitboxes and numbers
    airBoxes = null,
    hitboxes = null, // 🔲 { fixed, open }: with the debugging layer, what the body is moved against here (client.mjs fixedBoxes, openEdges), so every volume the room's sums use is drawn as lines (hitboxes.mjs)
    boomLength = 4, // how far back the third-person camera sits
    boomOrbit = 0, // 🎠 degrees the third-person camera is swung round the body from behind it (a free look: L3 held)
    shoulder = 1, // which shoulder it looks over: 1 right, -1 left, 0 straight behind
    bowlScheme = null,
    focusedBowl = false,
    sunglasses,
    rc = null,
    readyStone = null,
    rockets = [], balloons = null, flower = null, flowerPaint, flowerParts = [], flowerBeat, duel = null, officePatrol = null, survival = null, matPhase = null, trampoline = null, nadeEffects = [], stageScheme = 'practice', jungleDoor = 0, jungleDoorOpened = 0, jungleRun = null, obby = null, training = null, pilotOwnsScheme = false, trainingResult = null, trainingTick = 0, trainingPulse = false,
    status = '', fieldResult = null,
    members = [], tagMembers = members, departures = [], gibEvent = null, gibLog = null,
    self = null,
    connection,
    joinURL,
    objects = [],
    prompt,
    radial = null,
    items = null,
    bullets = [],
    glassBroken = false, // 🪞 the glass by the mat, broken (glass.mjs)
    adds = null, addsComing = null, // 🧱 boxes put into the room, and those on their way (cuts.mjs)
    cuts = null, cutsComing = null, // ✂️ boxes of the room taken out, and those it is warned of (cuts.mjs)
    since = 0,
    holding = null,
    touch = null,
    touchButtons = [],
    showMouseLookShortcut = false, mouseLookHovered = false,
    input = 'keys', trickConfirmed = null, gibShop = null, marquee = null,
    pointerSource = 'mouse', handlePoint = null, shareReticle = null,
    devLog = [],
    below60Ms = 0, stallNote = '', physicsDebug = null, debugRate = null,
    lanes = null, // 📡 the last second of each lane (wire.mjs reading): drawn as the ` panel's wire group
    pageStats = null, // 🧮 the host page's own frames (bios.mjs `acRuntime`): drawn as the ` panel's page group
    chat = null,
    tower = null, // 🏢 { count, top, here: { number, handle, colors }, lift } where a car stands
    skyline = null, // 🏢 the tower seen from this room: { top, dx, dy, dz } (dy is the plaza's height from here)
    car = false, // standing in the elevator
    plainTags = false, // 🎬 a film: names over heads, no positions after them
    ride = null, // { from, to, handle, age } while the elevator runs
    walls = [],
    cube: cubeFaces = [],
    removeArmed = null,
    lockedOn = false,
    lockSearching = false, focusTargetable = false, removableBuild = null, canCycleTargets = false,
    clickTrack = false,
    lockEnemy = false, // 🎯 the lock holds an enemy (client.mjs)
    lockCursor = null,
    screenCursor = null,
    wristTab = null, // 📑 the wrist's tab now: 'radio', 'replay' or 'scores' (client.mjs)
    flowerProgress = null,
    seatStats = null, // 🔎 seat → { since, bops, kills, deaths }, as the server keeps them (scores.mjs statsOf): shown under a name the lens is closed on
    scoreRoster = null, scorePage = 0, // 📋 everyone who has been in rax, as the server keeps them (scores.mjs rows), and the page of them that is open
    wristPiece = null, // 🧩 the wrist's menu, a piece painted on its face (wrist.mjs wristPiece; client.mjs), while the wrist is up
    wristPressure = 0, wristPushHint = '',
    wristCursor = null, // 🖱️ the wrist's own pointer, -1 to 1 across its face as seen (client.mjs)
    scanner = false,
    wristMagnification = 1,
    zoomClickAge = Infinity,
    zoomNotes = null, // 🎼 the notes the camera's line has just sung (device.mjs scoreNote)
    nearZoom = 1, // 🔎 the focus zoom (client.mjs): the lens closed on what is looked at
    steady = 0, // 🫳 how far the trigger is squeezed toward its break (0 … 1): a squeeze steadies the hand
    docked = false,
    notices = [],
    braincells = null,
    spending = false,
    served = null,
    roomName = null, worldPosition = null,
    outputVolume = null,
    consoleMode = false,
    commit = null, deployPhase = 0, phaseSynced = false,
    version = null, // 🏷️ the build served (client.mjs servedVersion), first on the top line
    droneBoost = 0, droneChase = 0,
    micToggle = null, // null hides the control, false offers to start it
    micLevel = null,
    micHint = null,
    micMode = 'captions',
    micCaption = null,
    micInterim = null, // (the words /voice hears right now, faint, before "aesel")
    debugHold = null, densityHeld = false, gunLock = null,
    battery = null, // 🔋 { level 0…1, charging } where the browser says (client.mjs), else null
    tiles = {},
    park = null, basement = false,
    field = null, // 🌳 this room's cell on the tower's grounds ({ i, j }), or null
    inspectHud = false,
    inspectScenery = false,
    around = [], // the open blocks beside this one: { id, dx, dz, neighbours, plaza, objects, tiles }
    seam = null, // 🫧 { crossing, shown }: the body is between two rooms; shown: draw the rooms' lines as walls (rax?seams)
    sunAt = null, shadows = true, // 🌑 a fixed sun and a switch, for measuring shadows
    gauge = null, // 🚁 { mph, rpm, feet }: the drone's flight instruments; { spin }: a spinning body's rpm (spin.mjs)
    spinAim = null, // 🌀 a spinning body's aim, degrees left of where its eye looks: the drift cursor
    missionBoard = null,
    agents = 0, // 🤖 how many agents are linked to your handle (lib/agent-presence's room): a small mark after your name
    stats = false, // Shared frame chart and Rax diagnostics.
    reveal = null, deathRise = null, // ⏳ ({ left, of } in ms while a death is watched: the count to standing again)
    blare = null, ears = null, padSpeakers = null, // 🌊 (ears: this page's own headphones, each side's loudness and the bass: sfx.mjs phonesEars)
    // 🪽 (death-show.mjs: how far round the fallen body the world is in yet; whether it may stand again)
    replaying = false, // 🎞️ what is drawn is the last seconds before this body went down, played again
    replayBursts = null,
    replayHeld = false, replayWhole = false, decks = [], wristFrames = null, shareWrist = null, wristTape = null, wristPreview = 0, deckIn = false, // ⌚ (what this body's wrist shows, and whether it is being gone in to: wrist.mjs)
    replayRate = 1, replayPass = 0, // 🎬 (how fast this pass of it goes, and which pass it is)
    stains = [], // 🩸 [x, z, size, shade]: what was spilled on the floor, as the room keeps it
    bikes = [], // 🛵 boards and skates in the room: [id, x, y, z, yaw, rider, since] (match.mjs snapshot)
    tapTo = null, // 👆 { x, y, z, grab }: where a tap has sent the body
    trigger = null, // 🔫 { curve, breakAt, resetAt, armed, firedAt }: the right trigger's pressure lately, with a gun in hand
    stage = false, // 👹 the room is the stage: painting and building are off
    roof = false, // 🏙️ the room is a roof over a street (a platform): the planet and its hollow are not under it
    ammo = null, // 🔫 rounds left in the gun in hand, or null
    goal = null, // 🎯 { text, count, sub, color }: what there is to do here, across the top of the screen

    aimHeadId = null,
    boss = null, // 🦷 { kind, stage, hp, max, guarded } while a boss is out (match.mjs), for the bar at the top
    board = [], // 📋 [kills, deaths] by seat, for the board on the clock tower
    enemiesLeft = 0,
    heads = [], // 👹 [id, x, y, z, yaw]: the heads flying in at the stage (match.mjs stepHeads)
    wave = 0, waveElapsed, waveScore = null, waveTick = 0, headsRound = null, onVitals = null, onFootfall = null, onSplash = null, onBubbles = null, onDevice = null, devicePreview = 0, wheelDevice = null, droneBody = -1, droneLocation = null, sheetCursor = null,
    farHands = [], // ✋ other people's hands in headsets, in the room's metres: [{ seat, hands: [{ side, fingers }] }]
    nadeArcDots = null, nadeDraw = null, shotPose = null, shotActors = [], shotHeads = [], heldMuzzle = null, shotSlab = null, shotOpen = null, roomKey = null, subtitle = null, episodeCamera = false, episodeHud = null, agentFlying = false, agentWorking = false, nowPlaying = null, seatNotice = null, phonesLink = null, stationWave = null, speakerPressure = 0, capsMode = false, myHandle = null,
    realPlace = null, // 🗺️ a real place, { model, keys } (real-place.mjs): drawn as the room's ground in place of its own
    arrival = null, // 👋 { handle, cells, t, out }: just signed in, the handle and its braincells big in the middle for a few seconds (client.mjs arrivalShown)
    deaths = null, // ☠️ how many times this handle has died in rax (the database's count), or null
    throwHint = null, // 🤾 the throw's other button, while fire is held with a thing in hand ('[X]')
    startProgress = 0,
    hold = null, // ⏳ { label, progress 0 to 1 }: a button being held toward its action, drawn as a meter under the crosshair
    sticks = null, // 🎮 { move: [x, y], look: [x, y], buttons: [bool] } from -1 to 1: a controller's two sticks and what is pressed, shown while looking on
    place = null, // 📍 { x, z }: this room's place in the world; your position is shown from the plaza's middle
    devices = null, devicesDown = null, // 🛸 Map seat → { x, y, z, yaw, pitch }: the others' devices out behind them; Map seat → ms: whose was shot down and how long until it has rebuilt (this page's own too)
    filmingEye = null,
    eyes = [], // 🚁 whoever looks on, each a small drone where their eye is: { name, x, y, z, yaw, vx, vz }
    tvEye = null, offlineEyes = null, broadcast = null,
    beyond = [], // 👀 the people in the rooms around this one, in this room's metres: { name, seat, x, y, z, yaw, pitch, vx, vz }
    hung = [], // 🪐 the planets hung over home, in this room's metres (orbits.mjs hungFor): { id, x, y, z, r, ink, dark }
    windSeconds = Date.now() / 1000,
    chimes = null,
    weather = null, // 🌧️ { rain, snow, cloud, wind }: what falls over Los Angeles (weather.mjs)
    balls = [], courtyard = null,
    home = null,
    floorAim = null,
    chalk = [], bowlPaint = null, platformPaint=null, paintClear=null,
    chalkLocal = [], sprayAim = null, spraySight = null, mirrored = false, watchOnly = false,
    chalkLocalContinues = false,
    chalkMode = null,
    face = null,
    owner,
    focusObject, peerWarpAmount = 1,
    builder = false,
    builderNames = [],
    cursor = null, // The draggable reticle, in CSS pixels.
    gazePointer = null, // The unlocked mouse can move independently of the reticle.
    cursorHover = null, // 🎯 the mouse over that sight (or dragging it): { gun, dragging }
    freeCursor = false,
    reticle = false, // Draw the reticle even while bare: the paper is moving.
    reticleShift = null, // On the way home, where the reticle has flown to (buffer px, y up).
    cornerEntry = true,
    orbit = 0, // 1: the far camera circling the room (behind the curtain); 0: the player's own.
    flyTo = null, // Where the flight in lands while the seat is still being granted.
    cornerScale = 1, // The curtain crosshair's breadth (1 at rest); the room scales with it.
    reconnect = null,
    netLog = [], // The connection's own story, newest last, shown while it is down.
    connected = true,
    asleep = false, flight: hyperspace = 0, warpStrength = 0,
    decay = 0, // 📉 0 to 1: the server is gone and the picture is coming apart into blocks and bits
    silence = 0, // 📉 0 to 1: no word from the server, and the card's picture breaks by its depth (lens-host.mjs `lost`)
    wristSkizz: skizzNow = 0, // 📺 0 to 1: this body's wrist face losing its signal (client.mjs skizzOf)
    wristHeld = false, // ⌚ the wrist was up when the room went: it stays up over the bare picture of an outage
    radio = null,
    wire = null, // 📟 { text, color }: one line of the connection's story, top left, while the room is still up (the server quiet, or just back on new code; a pad's name is not said here but bottom right, padSaid)
    outageAge = null, offline = false, // The sheet is open and the connection is down: the log panel, nothing else.
    noSignal = null, // 📡 { since, mild, hint, line }: no server and no picture held, so that screen and no world; or { cut } (0 to 1) as it gives way to the first picture (no-signal.mjs)
    jobs = [],
    builds = [], // 🧱 this page's own builds, each with its state (client.mjs buildRows): { state, text, note, phase, parts, seconds, tries, name, where, version }
    worldTime = 0, obbyTick = worldTime*HZ,
    locked = false, bikeLock = null,
    flashlightOn = true,
    shotFlashes = [], // 💥 the last moments' shots (client.mjs)
    flash = null, // ⎋ { color, at }: a step of Escape just taken, shown around the screen
    legend = false, crib = false, // (`crib`: the whole key list asked for with ?, client.mjs)
    held = {},
    fullscreenInsets = null,
    corner = false,
    screens = [],
    screenPrograms = new Map(),
    poolSurface = null,
    panels = [], // 🖼️ world panels (panel.mjs): { id, x, y, z, yaw, w, h, deep, cols, rows, pixels, frame, cursor: { x, y, down } | null }
    bare = false, // Behind the prompt's curtain: no panel, hint or legend.
    half = WORLD, // 📐 This room's half-width (world.mjs halfOf).
  } = {}) {
    // 🧩 This function is drawn in parts (the `draw…` arrows below), each small enough for the engine to optimize and to throw away on its own. As one body of 9,500 lines it was rebuilt whole on every deoptimization: about a second of compiling and 670 MB each time, the frame running slow meanwhile and collections waiting on the compiler (2026-12-20, 80 fps on a 165 Hz screen at scene changes and fast turns). What more than one part uses is declared here.
    let approachScene = null, approachClear = null, ship, course, skyPose, bankOf, waterAt, contactLevel, equipped, fallenWrist, readingDisplay, readingBank, readingPaint, darkOutline, shotMesh, hudInk, hudShadow,
      textTheme, ledges, start, now, hasGun, gunEquipped, parked, solidObjects, topConnection, seats, side, inFlower, idleSeconds, primaryHud, roomHud, cells,
      marginW, marginH, hud, paperHud, paperUnit, footInset, nameInset, wristFrame, promptX, promptY, bump, modeIcon, hudPack, W, H, pixel, showPair,
      showTitle, tvSubject, steam, thumb, stickRadius, PLACE_SYMBOLS, hostUpdate, flip, captionText, profileMember, profileIcon, donkeySpace, modeBox,
      sprayCan, spraying, heldChalk, showCardKeys, zoomClicked, rangeView, wristRange, clockInk, markers, markerObstacles, nameBounds, drawObjectLabels,
      speechAnchor, speechPlaced, encounterPanels, lockedHead, lockedBracket, bracketInk, cornerHint, offerAt, buildLines, promptRows, promptRight, typing, sayTop,
      skyPhase, skyStep, skyToday, today, flareVolumes, plateBase, ringTarget, sunNow, lamp, shade, eye, aim, shotTarget, flightDirection, slideBank, serveOffer, obbyOffer,
      flowerOffer, headsOffer, doorOffer, duelOffer, paintOffer, screenOffer, through, frameDt, previousOut, venting, lens, deviceCam, lensOver, onRim, gripShot, overboard, ownRaise,
      pulse, ground, groundEnemies, contacts, wristK, crossing, rawSink, returning, pull, sunk, saveSea, seaMix, flipping, eyeFlip, rigView, curvature, hungNear, zoom, inPlay,
      tracking, f, right, up, practice, padInk, soccer, raxball, flowerLight, towerMat, combatRoof, hatchesOpen, launcherBay, loanSite, loanKind, loanAge,
      availableBay, offerAge, bursts, courtLight, rocketOpen, paintedBowl, paintDrop, glowLight, raisedDecks, worldWaves, qualityLevel, lights, volumes, worldScale,
      cloudStage, flashWash, grade, submerged, depth, showShop, under, tags, liveCamera, speaker, speech, talker, talking, waterSheet, focusedPickup,
      ringPickup, keepWorld, ballDt, matchInk, headInkOn, scenery, stand, faceYaw, facePitch, sprayHalf, gripOf, torchHands, torchTime, writingHands, chalkHudForm, grinding,
      muzzleGlint, gunSight, punchHands, poses, drawActor, posedLimb, paths, flight, ballPath, cut, glassSelf, lostLens, lensMark, aerosol, reflectedMist,
      faceCorners, faceBounds, wristRect, completedTrick, bopCombo, cornerRows, cornerCompact, clockFace, askPitch, askLines, clockBox, chartTop, besideX,
      portraitX, portraitY, vitalsTop, readingColumns, drawWorldNames, chalkBox, triggerBox, gunInset, ammoColumns, cardKeys, cardKeysBox, zoomStage, rideHint,
      mirrorHold, codeURL, codeTag, codeSize, codeLabel, tagSize, tagHeight, drawTagQr, codeAt, fallingNow, waveGoal, flowerCard, objective, onPanel, stamp,
      sheetAim, sheetFlying, warpLabel, hintOpacity, targetHintMesh, bankReady, showTargetNav, shadow, race, remoteVisible, chase;
    const yard = scheme ? null : battlefield(roomKey);
    const blackout = yard?.key===BLACKOUT.key;
    const closeKit = blackout && !third && seat>=0 && me?.alive && !xr && !camera && !replaying && !orbit;
    const revolver = blackout && seat>=0 && items?.find(it=>it.holder===seat && revolverId(it.id));
    const revolverHint = !revolver ? null : revolver.reloadUntil ? 'reloading' : input==='pad'
      ? '[RT] fire / [X] reload' : input==='touch' ? null : '{l} light / click or {f} fire / {x} reload';
    let shotAge=Infinity, lightEye, gibFrame;
    const drawSetup1 = () => {
    revealing = reveal;
    ship = roomKey===STAGE && BARE_STAGE && PLAIN_ROOF && !scheme && !realPlace && !basement && !park?.neighbours && !(tower?.here?.number>0);
    // A tenth of a second of pitch at the far end of the course can
    // move the water through the rider. Draw the sea on the pad clock.
    if (ship && obby?.song==='fire' && Number.isFinite(obby.seaAt))
      windSeconds=obby.seaAt+obbyTick/HZ;
    course = ship ? voyage(windSeconds,focusedBowl) : null;
    skyPose = course && skyFrame(course);
    bankOf = p => {
      const radius = shotSlab?.round;
      if (!radius || !p.onGround || p.bike || p.sitting || p.prone || p.layout || p.swimming ||
          Math.hypot(p.x,p.z) > (course ? WALK.outer : radius)) return null;
      const floor = Math.hypot(p.x,p.z)>radius ? WALK.y : bowlHeight(p.x,p.z,radius);
      if (Math.abs(p.y-eyeHeightOf(p)-floor) > .10) return null;
      const bank = footing(p.x,p.z,radius,course?.up);
      if (course) bank.wade = wadeWeight(deckWaterLevel(course,p.x,p.z)-floor);
      if (course && !reducedMotion?.matches && !xr) bank.balance = seaLegs(course,p);
      return bank;
    };
    waterAt = p => ship ? waterSurface(course,p.x,p.z,p.y) : waterLevelIn(roomKey);
    contactLevel = p => contactLevelAt(course,roomKey,p);
    for (const p of players) if (p && !p.alive && p.landingDeath)
      gore.land({...p.landingDeath, seat:p.seat});
    equipped = seat < 0 || (me?.wrist ?? !(roomKey === STAGE && BARE_STAGE));
    if (!equipped) {
      third = deckIn = false;
      idleCamera = wristSeen = wristDrawn = ownDeviceAt = null;
      wristIn = deviceOut = wristPreview = devicePreview = 0;
      wheelDevice = null;
    }
    fallenWrist = deckIn && replayHeld && !replayWhole && me && !me.alive && !xr && !bare;
    steamBounds = guestHopY = handleBounds = facecamBounds = null;
    wristOpen = !!(deckIn && (me?.alive || fallenWrist) && !xr && (!bare || wristHeld));
    skizz = skizzNow;
    readingDisplay = wristOpen || !!(docked && !xr && (!bare || (watchOnly && camera?.face)));
    readingBank = camera?.flat===1 && camera.face &&
      (stoneScreens.has(camera.face.id) || !!cabinetAt('panel:'+camera.face.id));
    readingPaint = readingBank && camera.face.id==='no-paint';
    // Each paper pixel is repeated on HiDPI screens. Let the compositor
    // repeat it instead of running the lens shader once per device pixel.
    const usePaperGrid = blueprint && !grid && !stats && !host.mapRaster;
    if (!blueprint) wireCoarse = false;
    else if (quality.level >= 2) wireCoarse = true;
    const useWires = blueprint && !!grid && !wireCoarse;
    if (usePaperGrid !== paperGrid || useWires !== wireAsked) {
      paperGrid = usePaperGrid;
      wireAsked = useWires;
      resize();
    }
    setPadLayout(padLayout, held.analog);
    if (lost) {
      location.reload();
      return true;
    }
    projector.warpStrength = warpStrength;
    projector.immersive = !!xr;
    darkOutline = daylight && (darkScheme?.matches ?? hostDark ?? false);
    shotMesh = mesh => daylight ? shotInks.get(mesh)[Number(darkOutline)] : mesh;
    hudInk = darkOutline ? 0xffffff : 0, hudShadow = darkOutline ? 0 : 0xffffff;
    textTheme = daylight ? (darkOutline ? 'dark' : 'light') : null;
    projector.marks = !xr;
    ledges = scheme?.ledges || null;
    start = performance.now(),
      now = start;
    bowlDye.advance(now,focusedBowl ? 0 : course?.wash ?? 0);
    waterMotion.advance(now,roomKey,course,contactLevel,onSplash,onBubbles);
    if (course || Number.isFinite(waterLevelIn(roomKey))) {
      for (const [index,p] of players.entries()) waterMotion.body(index,index===seat && me ? me : p);
    }
    hasGun = i => i >= 0 && !!items?.some(it => it.holder === i && it.kind === 'shoot');
    gunEquipped = hasGun(seat);
    parked = !!grid && bare && orbit === 1 && !reticle;
    solidObjects = objects.filter((o) => !o.item);
    lastWorldTime = worldTime;
    // 👀 Looking on, the connection's meter stays away: it sat over the controls. (Its bars and milliseconds still lead the top line, beside where the room is kept: 2026-11-30, @jeffrey.)
    if (parked || document.hidden || (lastChartFrame !== null && now - lastChartFrame > 1500)) frameChart.reset();
    if (!parked && !document.hidden) frameChart.sample(now);
    lastChartFrame = now;
    topConnection = connection;
    seats = splitSeats(), side = localSeat;
    inFlower = flower && (seat<0 || isFlowerGun(holding?.id) || flower.clearedBy?.includes(seat));
    if (seats && tvWindow().raxLocalSlots.includes(side)) seats[side] = {
      room: roomKey, flower: inFlower ? flower.startedAt : null, flowerBeat, position: worldPosition,
      pixelScale, visible: !bare && !radial && !deckIn, link: topConnection, physics: physicsDebug,
    };
    if (ff1Player && tvWindow().raxLocalSlots?.length === 1 && tvWindow().raxLocalSlots[0] === side)
      tvWindow().raxSoloPosition = worldPosition;
    idleSeconds = ff1Player && tvWindow().raxIdleSeconds?.[side];
    if (idleSeconds) {
      if (!idleWarning) {
        idleWarning = document.createElement('div');
        idleWarning.setAttribute('role','status'); // (heard, not seen: the pane draws the words itself, below)
        idleWarning.style.cssText = 'position:absolute;width:1px;height:1px;overflow:hidden;clip-path:inset(50%);white-space:nowrap';
        document.body.append(idleWarning);
      }
      const words = 'Move your stick to stay · ' + idleSeconds + 's';
      if (idleWarning.textContent !== words) idleWarning.textContent = words;
      idleWarning.hidden = false;
    } else if (idleWarning) idleWarning.hidden = true;
    primaryHud = !seats || side === tvWindow().raxLocalSlots.find(id => seats[id]?.visible);
    roomHud = !seats || side === tvWindow().raxLocalSlots.find(id => seats[id]?.room === roomKey);

    if (spectator) connection = null;
    // The corner join code is retired for now: rax is joining the AC homepage.
    cells = null;
    // 📐 One margin for every view of a split, whatever its shape (2026-12-06): the margin grows with a screen's shorter side, so of three views the tall one stood further in than the two beside it. Each takes the margin of the smallest view on the screen.
    const splitViews = seats ? tvWindow().raxLocalSlots.length : 0;
    marginW = splitViews > 1 ? Math.ceil(tvWindow().innerWidth / 2 / pixelScale) : layoutWidth, marginH = splitViews > 2 ? Math.ceil(tvWindow().innerHeight / 2 / pixelScale) : layoutHeight;
    hud = hudLayout(marginW, marginH, cells, pixelScale, grid ? 1 : 0, fullscreenInsets);
    // Match Prompt's six-pixel text origin and the four pixels of padding
    // inside its profile button. Top and bottom can have different insets.
    paperHud = grid && !seats && !xr;
    paperUnit = paperHud ? grid.pixel / pixelScale : 1;
    if (paperHud) {
      hud.safeX = Math.max(0, paperRight + Math.round((grid.safeRight + 6) * paperUnit));
      hud.safeY = Math.max(0, paperTop + Math.round((grid.safeTop + 6) * paperUnit));
    }
    const bottom = paperHud ? Math.max(0, grid.safeBottom - (iphoneDisplay ? 4 : 0)) : 0;
    footInset = paperHud ? Math.max(0, paperBottom + Math.round((bottom + 10) * paperUnit)) : hud.safeY;
    nameInset = paperHud ? Math.max(0, paperLeft + Math.round(10 * paperUnit)) : hud.safeX;
    // Direction symbols can use the casing. Only the clock and profile need rows outside it.
    const wristSide = Math.min(layoutWidth * 0.02, hud.unit);
    const wristTop = Math.min(layoutHeight * 0.12, hud.safeY + 9 * hud.unit);
    const wristFoot = Math.min(layoutHeight * 0.30, 33 * hud.unit);
    wristFrame = { x: 0, y: (wristFoot - wristTop) / layoutHeight,
      w: 2 - 4 * wristSide / layoutWidth, h: 2 - 2 * (wristFoot + wristTop) / layoutHeight };
    promptX = paperHud ? Math.max(0, paperLeft + Math.round(6 * paperUnit)) : hud.safeX, promptY = hud.safeY;
    const rightInset = hud.safeX;
    const flashAge = flash ? (now - flash.at) / 360 : 1;
    bump = flashAge >= 0 && flashAge < 1 ? Math.round(7 * (1 - flashAge) ** 2) * hud.unit : 0;
    hud.safeX += bump;
    hud.safeY += bump;
    modeIcon = idleCamera ? 'cinematic' : spectator && !bare && scheme ? 'spectator' : null; // (🛸 a drone is drawn in the frame at the foot, where your picture would be; its mark in the corner is for a game's own screen, which has no frame)
    hudPack = createPack(layoutWidth, layoutHeight, { safeX: hud.safeX, safeY: hud.safeY, gap: 2 * hud.unit });
    W = layoutWidth, H = layoutHeight;
    pixel = W / Math.max(1, canvas.clientWidth);
    showPair = pair && !face && !scheme && (!bare || idleCamera) && !xr && !radial;
    showTitle = showPair && !pair.userCode && !pair.checking && !pair.needsHandle && !prompt?.open && !chat?.open && !wristOpen && guestLogin;
    tvSubject = showTitle && tvMode && !bare && steamMode !== 'scan' &&
      spectatorFocus?.seat >= 0 && players[spectatorFocus.seat]?.alive ? spectatorFocus.seat : -1;
    steam = steamMode && (showTitle || steamMode === 'link') &&
      !bare && !blueprint && !xr && !radial && !replaying && !mirrorHint && !wristOpen &&
      !pair?.userCode && !pair?.checking && !pair?.needsHandle &&
      steamControl(W,H,steamMode,pixelScale,rightInset,footInset);
    for (const b of touchButtons) {
      if (steam && b.name === 'hop') {
        // Leave the eye's shadow and finger slop clear of the link.
        guestHopY = Math.floor(steam.at.y / pixel - b.h - Math.max(8,3/pixel));
        b.y = guestHopY;
      }
      hudPack.claim('touch-' + b.name, { x: b.x * pixel, y: b.y * pixel,
        w: b.w * pixel + hud.unit, h: b.h * pixel + hud.unit });
    }
    thumb = touch?.stick || touch?.home;
    stickRadius = (touch?.home?.r || 0) * pixel;
    if (thumb && stickRadius) {
      const { x, y, ox=x, oy=y } = thumb, knob = stickRadius * .36;
      const left = Math.min(ox * pixel - stickRadius, x * pixel - knob);
      const top = Math.min(oy * pixel - stickRadius, y * pixel - knob);
      hudPack.claim('touch-stick', { x: left, y: top,
        w: Math.max(ox * pixel + stickRadius, x * pixel + knob) + hud.unit - left,
        h: Math.max(oy * pixel + stickRadius, y * pixel + knob) + hud.unit - top });
    }
    // 🕰️ The top right corner's first line, over everything else there: the connection (four bars and its milliseconds), where the room is kept (its state: two letters), this machine's battery where the browser tells it, and the time of day to the second. (The sun or moon on an arc stood before the time, and a city's name where the state is, until 2026-11-28.)
    PLACE_SYMBOLS = { ca: 'us', nj: 'us' }; // (the country a room's state is in: its flag, symbols.mjs)
    const second = Math.floor(Date.now() / 1000);
    if (second !== clockSecond) {
      clockSecond = second;
      clockDate = new Date(second * 1000);
      clockText = clockDate.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit', second: '2-digit' }).toLowerCase().replace(/\s+/g, ' ');
      clockTime = clockSpans(clockDate); // (hud-strips.mjs: uni's top right tells the time the same)
    }
    hostUpdate = undefined;
    if (HOSTED) {
      // Third-party embeddings cannot read the AC parent.
      try { hostUpdate = window.parent.acReleaseUpdate; } catch {}
      if (!ff1Player && !secondPlayer) window.acReleasePainted = null;
    }
    flip = (worldRect) => (x, y, z, w, h, color) =>
      worldRect(-x - w, y, z, w, h, color);
    captionText = (micCaption || '').trim().replace(/\s+/g, ' ').slice(-180);
    const captionLimit = Math.min(180, Math.floor((layoutWidth * 0.55) / hud.unit));
    while (smallWidth(captionText) > captionLimit && captionText.includes(' ')) {
      captionText = captionText.slice(captionText.indexOf(' ') + 1);
    }
    while (captionText && smallWidth(captionText) > captionLimit) captionText = captionText.slice(1);
    profileMember = self || members.find(m => seat >= 0 ? m.seat === seat : owner && m.owner === owner);
    profileIcon = !xr && profileMember ? modeIcon : null;
    donkeySpace = agentFlying && profileMember && !xr ? (donkeyWidth + 5) * hud.unit : 0;
    modeBox = modeIcon && !profileIcon && bare && !xr ? hudPack.reserve(modeIcon, 'bl', 11*hud.unit,9*hud.unit) : null;
    sprayCan = seat >= 0 && items?.find(it=>it.holder===seat && it.kind==='spraypaint');
    spraying = !!sprayCan;
    heldChalk = seat >= 0 && items?.find(it=>it.holder===seat && it.kind==='chalk');
    showCardKeys = trigger && !trigger.scan && !bare && !radial && !xr && input !== 'touch' && !isLauncher(holding?.id);
    zoomClicked = zoomClickAge < 330;
    rangeView = deviceOut > 0 || wheelDevice != null || droneBody >= 0 || (third && me?.alive);
    wristRange = null;
    clockInk = null;
    markers = [], markerObstacles = [], nameBounds = [];
    drawObjectLabels = undefined;
    speechAnchor = null, speechPlaced = false;
    encounterPanels = [];
    lockedHead = null, lockedBracket = null, bracketInk = null;
    cornerHint = null, offerAt = null;
    };
    if (drawSetup1()) return;
    function hudBounds(mesh, width, height) {
      let bounds = overlayBounds.get(mesh);
      if (!bounds) {
        let l = Infinity, t = Infinity, r = -Infinity, b = -Infinity;
        for (let i = 0; i < mesh.length; i += 6) {
          const x = -mesh[i], y = -mesh[i + 1];
          l = Math.min(l, x); r = Math.max(r, x); t = Math.min(t, y); b = Math.max(b, y);
        }
        bounds = { x: l, y: t, w: r-l, h: b-t };
        overlayBounds.set(mesh, bounds);
      }
      return { ...bounds, x: width / 2 + bounds.x, y: height / 2 + bounds.y };
    }
    // Packing also reserves hit targets and animation clearance. Only visible
    // text needs a debug backing. Keep its padding inside the screen gutter.
    // Overlay space: origin at the centre, y up; text x is screen-right,
    // ordinary faces are mirrored, as in the presence layer.
    const shadowed = (text, line, x, y, unit, color) => {
      text(line, x + unit, y - unit, 0.000002, unit, INK);
      text(line, x, y, 0, unit, color);
    };
    const debugPlates = stats ? [] : undefined;
    const handleActive = !!(trial?.reason || trial?.opening);
    let handleMesh;
    const hudParts = []; // The avatar and hearts share the portrait reservation.
    function textPlate(id, bounds) {
      if (!debugPlates || !bounds?.w || !bounds.h) return;
      const pad = hud.unit;
      const x = Math.max(hud.safeX, Math.floor(bounds.x) - pad);
      // The footer uses one line box, including ascenders, flags and descenders.
      const identityRow = (id === 'handle' || id === 'peers') && bounds.y >= layoutHeight - hud.safeY - 14*pad;
      const y = identityRow ? layoutHeight-hud.safeY-14*pad : Math.max(hud.safeY, Math.floor(bounds.y) - pad);
      const right = Math.min(layoutWidth - hud.safeX, Math.ceil(bounds.x + bounds.w) + pad);
      const bottom = identityRow ? layoutHeight-hud.safeY : Math.min(layoutHeight - hud.safeY, Math.ceil(bounds.y + bounds.h) + pad);
      if (right > x && bottom > y) debugPlates.push({ id, x, y, w: right - x, h: bottom - y });
    }
    let bodyBounds;
    function controlClearance() {
      const gap = 9*hud.unit;
      const extra = bodyBounds ? [bodyBounds] : [];
      for (const b of hudPack.taken) {
        if (['intro','drone-gauges','vehicle-speed','trigger'].includes(b.id))
          extra.push({ x:b.x-gap, y:b.y-gap, w:b.w+2*gap, h:b.h+2*gap });
      }
      return extra;
    }
    function meshPlate(id, mesh) {
      if (debugPlates && mesh.length) textPlate(id, hudBounds(mesh, layoutWidth, layoutHeight));
    }
    function labelOverlay(mesh, width, height, opacity = 1) {
      projector.overlay(mesh,width,height,false,opacity,textTheme);
    }
    // Measure the ink, including overhanging keys and shadows. A cached mesh
    // stays at its preferred position. Only the copy sent to the renderer moves.
    function placeInk(id, mesh, options) {
      if (!mesh?.length) return null;
      const box = hudBounds(mesh, W, H);
      const hit = options?.hit;
      if (hit) {
        const right = Math.max(box.x + box.w, hit.x + hit.w);
        const foot = Math.max(box.y + box.h, hit.y + hit.h);
        box.x = Math.min(box.x, hit.x);
        box.y = Math.min(box.y, hit.y);
        box.w = right - box.x;
        box.h = foot - box.y;
      }
      if (options?.fixed) {
        if (!hudPack.clear(box, options)) return null;
        return {mesh, at:hudPack.claim(id,box), dx:0, dy:0};
      }
      const at = hudPack.place(id, box, options);
      if (!at) return null;
      const dx = at.x - box.x, dy = at.y - box.y;
      if (dx || dy) {
        mesh = mesh.slice();
        for (let i = 0; i < mesh.length; i += 6) { mesh[i] -= dx; mesh[i + 1] -= dy; }
      }
      return { mesh, at, dx, dy };
    }
    function hudOverlay(id, mesh, width, height, textBacking = true, options) {
      const slot = placeInk(id, mesh, options);
      if (!slot) return null;
      if (textBacking) {
        textPlate(id, slot.at);
        labelOverlay(slot.mesh, width, height);
      } else projector.overlay(slot.mesh, width, height);
      return slot;
    }
    // The stats sit flush in the top right: under the mode icon when there is one, else at the edge (the controls moved bottom-right).
    const drawSetup2 = () => {
    mouseLookRect = micRect = broadcastRect = null;
    if (!chat?.lines?.length) chatVoxBoxes = [];
    const gazePoint = gazePointer || (freeCursor && cursor);
    eyeAim = gazePoint && canvas.clientWidth && canvas.clientHeight ? {
      x: clamp(gazePoint.x / canvas.clientWidth * 2 - 1, -1, 1),
      y: clamp(1 - gazePoint.y / canvas.clientHeight * 2, -1, 1),
    } : null;
    if (tapControlsVisible && !freeCursor && input === 'keys') keymapOpenedAt = now;
    tapControlsVisible = showMouseLookShortcut;
    const columns = Math.max(1, Math.floor((layoutWidth - 2 * promptX) / (6 * hud.unit)));
    buildLines = bare || !builds.length ? [] : buildTextLines(builds, columns, now);
    promptRows = 0, promptRight = 0, typing = false, sayTop = null; // (📱 sayTop: the top of a line typed over the phone's keyboard, in the overlay's own heights, for the chat that stands on it)
    // 🌞 In the world the room follows the world's own day (sky.mjs), the
    // same for everyone; behind the prompt's curtain it keeps the page's
    // theme, and a game arena its own.
    skyPhase = Number.isFinite(sunAt) ? sunAt : SUN_AT ?? yard?.sun ?? phase();
    skyStep = !ledges ? stepOf(skyPhase) : -1;
    skyToday = skyStep >= 0 ? skyAt(skyStep / STEPS) : null;
    // 🧭 On the raft the deck turns under the sky: the sun and the moon are where the turned deck sees them, and the dome is drawn turned the same (bowl-ship.mjs).
    today = skyToday && course ? { ...skyToday, sun: fromDeck(course, skyToday.sun), moon: fromDeck(course, skyToday.moon) } : skyToday;
    dress(today ? (today.day ? 'day' : 'night') : paletteFor());
    plateBase = stats && blendInk(0x616875, today?.mid ?? PALETTES[paletteName].sky, .38);
    sky = [...rgb(orbit === 1 ? PALETTES[paletteFor()].sky : today ? today.horizon : PALETTES[paletteName].sky), 1];
    targetRinged = false;
    ringTarget = (id) => { const on = !!lensNow && !!projector.marks && !!id && focusObject?.id === id; if (on) targetRinged = true; return on; };
    for (const [id,stone] of stoneScreens) stone.panel = panels.find(p => stone.cabinet ? p.jukebox : p.id === id);
    // The wireframe samples no textures. Keep their last frames for re-entry.
    if (!blueprint) {
      // Get the keys on screen on the very first frame of a landing.
      if (ship) { textures.hint(walkMaterial,0); textures.resolve(walkMaterial); }
      textures.tick(performance.now());
    }
    projector.walkLayer = ship && !blueprint ? textures.resolve(walkMaterial) : -1;
    if (pendingGridSize) {
      host.resize(...pendingGridSize);
      pendingGridSize = null;
    }
    host.beginFrame();
    hudRuns.length = 0;
    hudStrokes.count = 0;
    approachOnly = false;
    projector.hudRuns = !xr && backend !== 'canvas2d' ? hudRuns : null;
    if (noSignal && noSignal.cut == null && !xr) { drawNoSignal(noSignal, hud, now, input === 'touch' && freeCursor ? 'keys' : input); return true; } // 📡 (no signal: no world, below)
    // Inspect the wall with the original geometry at the player's full
    // resolution. The live room and its input camera stay where they were.
    if (!xr && gibShop?.watching && roomKey === GIB_ROOM && me?.alive &&
        gib.frame?.reel && gib.frame.room === roomKey && gib.frame.seat === seat && gib.frame.life === me.life) {
      host.resident?.begin();
      if (!cinemaCamera) {
        cinemaCamera = new Projector(host.scene);
        cinemaCamera.textures = projector.textures;
        cinemaCamera.marks = true;
      }
      gibShop.show(gib.frame,{pointerBox});
      const full = replayScene(cinemaCamera, gib.frame.reel.read(now, false, true), aspect);
      if (host.present(full) !== false) onSubmit?.();
      return true;
    }
    screenBounds[0] = screenBounds[1] = Infinity;
    screenBounds[2] = screenBounds[3] = -Infinity;
    // 🌑 Shadows follow the sun itself, not the sky's three-second pictures.
    // (`sunAt`: a time of day to light by, 0 to 1, for looking at shadows; `shadows: false` casts none.)
    sunNow = !today ? null : course ? fromDeck(course, skyAt(skyPhase).sun) : skyAt(skyPhase).sun;
    // 🌙 With the sun down the moon casts (it stands across the sky from the sun: sky.mjs), and its shadows are faint: the night is lit a little all over.
    lamp = !sunNow ? null : sunNow.y >= 0 ? sunNow : { x: -sunNow.x, y: -sunNow.y, z: -sunNow.z };
    shade = !blueprint && lamp && !headset && !xr && host.shadows && shadows && orbit < 0.6 ? shadeFor(lamp.y, lamp === sunNow ? undefined : MOON_SHADE) : null;
    casters.length = actorCasters.length = playerCasters.length = 0;
    casting = !!shade;
    rimCasts = false;
    eye = { x: 15, y: 19, z: -22 },
      aim = { x: 0, y: 0, z: 0 };
    shotTarget = null, flightDirection = null, slideBank = 0;
    objectHintSpans = null;
    serveOffer = null, obbyOffer = null, flowerOffer = null, headsOffer = null, doorOffer = null, duelOffer = null, paintOffer = null, screenOffer = null;
    through = false; // The third-person camera, looking through what hides you.
    // 🎥 The camera is eased by the frame's own time, the one the body it follows was put at (2026-12-06, @jeffrey: "in the free 3rd person / non aiming camera can we make sure the movement is always smooth / no skips … when i run toward myself i see it stutter at times"). It went by the clock at the moment the drawing began, which is later than the frame by however long the step took, a different amount each frame: the body moved a steady sixth of a metre a frame at a run and the camera anything from a twelfth to a quarter, so the body swelled and shrank as it came.
    const camNow = frameAt ?? now;
    frameDt = Math.max(0, (camNow - (camAt || camNow)) / 1000);
    camDt = Math.min(.1, frameDt); camAt = camNow;
    rcDrawing=false;
    race=rcView.prepare(rc,course,me,camNow,!!reducedMotion?.matches);
    remoteVisible=race?.mine && me?.alive && !xr && !camera && !replaying && !docked && !blueprint;
    chase=remoteVisible && race.focus===1;
    if (chase) third=true;
    if (!me) chalkEyeBend = 0;
    // The camera follows the device until it docks or is shot down.
    const deviceFlies = equipped && !!me && seat >= 0 && !xr && !(devicesDown?.get(seat) > 0);
    const pullTime = !replaying && me?.alive ? (me.paxPull || 0)/PAX_PULL_TICKS : 0;
    if (pullTime > lastPull) soundPaxPull(lastPull,pullTime,cue=>onDevice?.(cue));
    lastPull=pullTime;
    const fitTime = !replaying && me?.alive ? (me.tabFit || 0)/PAX_PULL_TICKS : 0;
    if (fitTime && !lastFit && onDevice) soundTabFit(onDevice,PAX_PULL_TICKS/HZ);
    lastFit=fitTime;
    const deviceGoal = deviceFlies && !pullTime && !deckIn && !wristPreview ? Math.max(deviceTarget({ third }), devicePreview) : 0;
    if (returningToWrist && me && seat >= 0) {
      if (deviceFlies && me.alive) deviceOut = 1;
      returningToWrist = false;
    }
    previousOut = deviceOut;
    const scrubbing = !pullTime && wheelDevice != null && deviceFlies && !deckIn && !wristPreview && !replaying && me.alive;
    deviceAsked = scrubbing ? wheelDevice > DEVICE.eye : deviceGoal === 1;
    deviceOut = scrubbing ? wheelDevice : deviceFlies ? deviceStep(deviceOut, deviceGoal, camDt, { rate: TRY.device ?? (!deviceGoal && (deckIn || wristPreview > 0) ? DEVICE.wristRate : DEVICE.rate), /* (?device=1: a slow flight, for looking at it) */ still: !!reducedMotion?.matches }) : 0;
    // Finish docking in the reach beat, before the glove closes on the clasp.
    if (pullTime) deviceOut=Math.min(deviceOut, Math.max(0,1-pullTime/.34));
    venting = deviceFlies && !replaying && previousOut < BEATS.blades[0] && deviceOut >= BEATS.blades[0];
    if (venting) ventAt = now;
    if (!pullTime && deviceFlies && !replaying && me?.alive) soundDeviceTravel(previousOut, deviceOut, cue => onDevice?.(cue));
    lens = deviceFlies ? deviceLens(deviceOut) : { rise: 1, glide: 1 }, deviceCam = lens.glide;
    lensOver = null; // (🎬 where the picture meets the device over the head, device.mjs deviceOver: its flight climbs to the same place)
    if (deviceFlies) third = deviceOut > DEVICE.eye; // (🎬 the picture is the eye's through the arm's raise and the device's lift, device.mjs BEATS, and the device's from its rise on, out and back)
    // Walking off usually leaves the player's eyes facing away from
    // both hands. Frame the catch without changing their aim or zoom.
    const pads=stonesFor(obby);
    onRim = g => {
      const pad=pads[g.n-1];
      return pad ? gripPose(g,obby ? stoneBox(pad,obby,obbyTick) : pad) : null;
    };
    gripShot = me?.alive && me.obbyGrip && !xr && !camera && !orbit && !docked && !deckIn && !wristIn
      ? onRim(me.obbyGrip) : null;
    const poleShot = me?.alive && me.pole && !xr && !camera && !orbit && !docked && !deckIn && !wristIn;
    if (gripShot || poleShot) third=true;
    overboard = ship && !me?.seaTicks ? fallDepth(me, TOWER_DROP, true) : null;
    ownRaise = 0, pulse = null;
    if (me) {
      // The eye follows the hop onto the board.
      const hopping = me.monowheel ? hopAt(bikes.find((b) => b[5] === seat), me) : null;
      const dir = direction(me.lookYaw ?? me.yaw, me.lookPitch ?? me.pitch),
        origin = hopping || { x: me.x, y: me.y, z: me.z };
      eye = origin;
      // 🚶 Through the body's own eye a walk is felt: the eye rises and falls twice a stride and sways once, more the faster it goes, and not at all in the air or on a bike.
      {
        const pose = rigOf(seat, me, now, bankOf(me));
        if (seat >= 0 && (me.alive || me.drowned || me.health === 0)) {
          const armed = items?.some(it => it.holder === seat && it.kind === 'shoot');
          if (me.alive && armed && !third && !xr && !camera && !orbit && !deckIn && !wristIn && !replaying && !me.bike)
            ownRaise = aimWeight((nearZoom - 1) / 1.2);
          const firing = shotFlashes.some(f => f.seat === seat && now - f.at < 400);
          stepVitals(pose, seat, armed, firing, me.health, now, me, overboard);
          const inBody = !third && !camera && !orbit;
          if (ship && inBody && !xr && !blueprint && !asleep && !replaying && !reducedMotion?.matches)
            pulse = seaPulse(pose, now, me.reborn && me.skyEntry);
          if (!asleep && (pose.beat || pose.inhale || pose.monitor)) {
            // The first-person sea crossing moves the camera away from the sinking chest.
            const innerPulse = inBody && pose.panic > 0;
            onVitals?.(pose.beat, pose.inhale, pose.bpm, innerPulse, pose.monitor, pose.panic);
          }
        }
        const slideWeight = !third && !xr && !camera && !wristIn && !orbit && !reducedMotion?.matches ? pose.slide : 0;
        const raised = Math.max(0, Math.min(1, (nearZoom - 1) / 1.2)), side = direction(me.yaw - 90);
        const headCamera = !third && !xr && !camera && !orbit && !wristIn && !deckIn && me.alive && !me.bike && !reducedMotion?.matches;
        // Carry the gaze with the balancing neck. Translate the sightline
        // and the eye together so the sea never steers the player.
        if (headCamera && me.swimming) {
          const tread = treadOf(pose, me, waterAt(me), seat);
          if (tread) origin.y += .62 * tread.lift * (1 - raised);
        }
        const steadyHead = headCamera && pose.bank?.balance;
        if (steadyHead) {
          const weight = (1-raised)*(1-pose.slide);
          const forward = direction(me.yaw);
          origin.x += .48*weight*(forward.x*steadyHead.fore+side.x*steadyHead.across);
          origin.z += .48*weight*(forward.z*steadyHead.fore+side.z*steadyHead.across);
          origin.y -= .76*weight*steadyHead.sink;
        }
        const walking = headCamera && pose.ground && Math.hypot(pose.vf, pose.vs) > .12;
        const bobAmount = walking ? pose.amp * (1 - raised) * (1 - pose.slide) : 0;
        const bobPhase = pose.phase + Math.PI / 4;
        bobUp = Math.sin(bobPhase * 2) * 0.03 * bobAmount; bobSide = Math.cos(bobPhase) * 0.022 * bobAmount;
        // 🫳 With a gun in hand the walk is in the aim too (2026-11-29, @jeffrey): the point the gun bears on wanders with the stride, most of a degree to a side at a run and a little up and down, the crosshair shows where it is, and a round goes there (client.mjs adds the same angles to the shot). A squeeze of the trigger steadies it, and so does the gun brought up to the eye: fully squeezed or fully raised it is still.
        bobCalm = Math.max(0, Math.min(1, Math.max(steady, (nearZoom - 1) / 1.2)));
        const wander = !third && trigger && !trigger.unusable && !xr ? bobAmount /* (a drone's lock card is no gun in hand: its crosshair does not sway) */ * (1 - bobCalm) : 0;
        swayYaw = Math.cos(bobPhase) * 0.9 * wander; swayPitch = Math.sin(bobPhase * 2) * 0.55 * wander;
        // Sink onto the trailing hip and bank toward it, leaving look and shot direction in the player's hands.
        const hipShift = -.065 * pose.slideLead * slideWeight * (1 - raised);
        slideBank = .055 * pose.slideLead * slideWeight * (1 - raised);
        if (headCamera) slideBank += AIM_HEAD.tilt * ownRaise;
        // 🛹 Through the rider's own eye the board's lean tips the horizon a little (four degrees at most; not at all with motion reduced).
        if (!third && !xr && me.monowheel && !reducedMotion?.matches) slideBank += Math.max(-.07, Math.min(.07, .08 * (me.monowheel.lean || 0)));
        if (!third) {
          const lean = headCamera ? .22 * AIM_HEAD.lean * ownRaise : 0;
          const across = bobSide + hipShift + (headCamera ? .22 * AIM_HEAD.tilt * ownRaise : 0);
          const lift = bobUp + (headCamera ? vitalLift(pose) : 0) - .105 * slideWeight * (1 - raised);
          eye = {x:origin.x + side.x * across + dir.x * lean, z:origin.z + side.z * across + dir.z * lean,
            y:origin.y + lift + dir.y * lean + (me.monowheel ? boardDeckHeight(me.monowheel) - boardCrouch(me) : 0)};
        }
      }
      // 🎥 Behind the body the camera hangs from a spot that follows it a moment late: it trails a run and catches up at a stop. (A body that went more than eight metres in one frame is in a new place, not moving.)
      // (2026-12-03, @jeffrey: "there is still skipping on the camera while falling". The new place was told by how far the camera trailed, over four metres, and a fall off the roof trails that far from about 35 m down: the camera was put back on the body, trailed off again, and was put back, a 4 m jump every fifth frame to the street. Now the body's own step tells a new place, and the trail is held to CAM_TRAIL metres, so a fast fall carries the camera that far behind it, smoothly.)
      if (third) {
        const CAM_TRAIL = 3;
        // Trail a rider's steps, leaving the motion of the deck out of the camera spring.
        const ride=me.obbyRide;
        if (ride?.[5]!=null && ride[0]===camFrom?.deck?.[0]) {
          for (const [axis,i] of [['x',5],['y',2],['z',6]]) {
            const d=ride[i]-camFrom.deck[i];
            camFrom[axis]+=d;
            camFrom.body[axis]+=d;
          }
        }
        if (!camFrom?.body || Math.hypot(camFrom.body.x - origin.x, camFrom.body.y - origin.y, camFrom.body.z - origin.z) > 8) camFrom = { ...origin };
        else {
          // (It trails by the body's speed over eleven whatever the frame took: the body is followed along the step it made in the frame, not from where it ended. Followed from the end, a run trailed 0.83 m at sixty frames a second and 0.68 m over a frame three times as long, so each slow frame pulled the camera 5 cm up on the body. 2026-12-06.)
          const fade = Math.exp(-camDt * 11), led = camDt > 1e-6 ? (1 - fade) / (camDt * 11) : 1;
          for (const a of ['x', 'y', 'z']) camFrom[a] = origin[a] - (origin[a] - camFrom.body[a]) * led + (camFrom[a] - camFrom.body[a]) * fade;
          const trail = Math.hypot(camFrom.x - origin.x, camFrom.y - origin.y, camFrom.z - origin.z);
          if (trail > CAM_TRAIL) for (const a of ['x', 'y', 'z']) camFrom[a] = origin[a] + (camFrom[a] - origin[a]) * (CAM_TRAIL / trail);
        }
        camFrom.body = { x: origin.x, y: origin.y, z: origin.z };
        camFrom.deck=ride;
      } else camFrom = null;
      if (!third) boomWasThird = false;
      if (third) {
        const bowlChase = !camera && !xr && me.monowheel?.type === 'skateboard' && shotSlab?.round &&
          me.y > 0 && Math.hypot(me.x, me.z) <= shotSlab.round;
        // Read the bank under the rider even on the first frame after landing,
        // before the board has recorded another contact height.
        const bank = bowlChase && (me.onGround || me.monowheel.pipe)
          ? Math.min(1, bowlHeight(me.x, me.z, shotSlab.round) / .8) : 0;
        const back = { x: -dir.x, y: -dir.y + .22 - .11 * bank, z: -dir.z },
          len = Math.hypot(back.x, back.y, back.z);
        if (boomOrbit) {
          const a = (boomOrbit * Math.PI) / 180, bx = back.x, bz = back.z;
          back.x = bx * Math.cos(a) + bz * Math.sin(a);
          back.z = -bx * Math.sin(a) + bz * Math.cos(a);
        }
        for (const k of ['x', 'y', 'z']) back[k] /= len;
        // 👻 The camera keeps its distance and goes through whatever is
        // behind you: a wall or a ceiling there is looked through (see
        // `projector.look` below), never a reason to rush the camera in
        // (2026-11-18). Only the ground you stand on holds it up, by sliding.
        // 🖱️ (Out of the eye, the boom starts where it is asked to be, just behind the head, and does not come in from wherever it was last left; after that it eases by the time passed, not by the frame, so a slow frame does not lag it: 2026-11-30, @jeffrey: "snap in then quick scroll out … have it feel smooth".)
        if (!boomWasThird) boom = boomLength;
        boomWasThird = true;
        boom += (boomLength - boom) * (1 - Math.exp(-(camDt || 1 / 60) * 16));
        eye = along(camFrom, back, boom);
        // 🎥 Over a shoulder, not straight behind: the camera stands to one
        // side, so the body is off the middle and what is aimed at is not
        // behind its head. It still looks where the body looks (`aim`
        // below), so the two sightlines meet out in front. Nearer in, less
        // to the side, so a close camera does not leave the body behind.
        const level = Math.hypot(dir.x, dir.z);
        if (shoulder && level > 1e-4) {
          const side = shoulder * Math.min(1.1, 0.26 * boom) * (1 - Math.min(1, Math.abs(boomOrbit) / 45)); // (swung round, it looks at the body from where it is: no shoulder)
          eye.x += (-dir.z / level) * side;
          eye.z += (dir.x / level) * side;
        }
        // (Drawn in close, under a metre or so, it rises a little as it comes, so the last of the way in is over the back of the head and not through the skull.)
        eye.y += 0.22 * (1 - Math.min(1, boom / 1.2)) * (boomOrbit ? 0 : 1);
        // Drop toward the deck on the bank and follow the rider down without
        // vertical lag. Fade the drop out as the drone returns to the head.
        eye.y -= bank * (1.1 * Math.min(1, boom / 2) + Math.max(0, camFrom.y - origin.y));
        eye.y = Math.max(eye.y, me.y - eyeHeightOf(me) + 0.3);
        if (yard && !camera && !xr) {
          // Keep a shoulder camera in the same passage as its player.
          const from = {x:me.x, y:me.y-.24, z:me.z};
          const dx=eye.x-from.x, dy=eye.y-from.y, dz=eye.z-from.z, d=Math.hypot(dx,dy,dz);
          if (d>.01) {
            const ray={x:dx/d,y:dy/d,z:dz/d};
            const hit=surfaceHit(from,ray,d+.16,solidObjects,worldTime,half,null,yard.slab);
            if (hit) eye=along(from,ray,Math.max(0,hit.t-.16));
          }
        }
        if (bowlChase) {
          // Ease inside the handrail before it passes between the lens and board.
          const radius = Math.hypot(eye.x, eye.z), inside = WALK.railAt - .2;
          if (bank && radius > inside) {
            const t = Math.min(1, Math.max(0, (WALK.y + WALK.rail + 2 - eye.y) / 1.6));
            const scale = 1 - bank * t * t * (3 - 2 * t) * (1 - inside / radius);
            eye.x *= scale;
            eye.z *= scale;
          }
          // The bowl wraps behind the rider on re-entry. Stop the chase lens on
          // the near side of the bank, including its shoulder offset and lag.
          const chest = {x:me.x, y:me.y-.55, z:me.z};
          const dx=eye.x-chest.x, dy=eye.y-chest.y, dz=eye.z-chest.z, distance=Math.hypot(dx,dy,dz);
          if (distance > .01) {
            const toward = {x:dx/distance, y:dy/distance, z:dz/distance};
            const hit = bowlRay(chest,toward,distance+.16,shotSlab.round);
            if (hit) eye = along(chest,toward,Math.max(0,hit.t-.16));
          }
        }
        // 🛸 (The camera is the device: its way out of the head and back in is the device's own flight, by the one number. 🎬 It rises straight up out of the eye to over the head, where the device meets it, and glides from there to its place: never back through the skull, 2026-12-09.)
        if (deviceCam < 1) {
          const over = lensOver = deviceOver(origin, [dir.x, dir.z]);
          for (const k of ['x', 'y', 'z']) { const from = origin[k] + (over[k] - origin[k]) * lens.rise; eye[k] = from + (eye[k] - from) * lens.glide; }
        }
        through = true;
      }
      // Keep the camera on the player's sightline through open block edges.
      // Picking a surface is a separate ray; its distance must not steer the camera.
      // 🎯 Behind a shoulder, the camera looks at the very spot the body's sightline meets (a surface, a head, or far off in open air), so the middle of the screen is on what a shot will strike at any distance, as it is through the body's own eye. (It looked at a spot twenty metres on: right at twenty metres and off to a side at every other.) The distance is eased, so the camera does not jump as the sightline crosses an edge.
      let meet = 20;
      // 🌫️ (What the body's sightline meets, and how far off: the lens is in focus there, coming to it over a moment as an eye does.)
      let sight = surfaceHit(origin, dir, 160, objects, worldTime, half, null, scheme ? null : yard?.slab ?? slabOf(half))?.t ?? 160;
      for (const [, hx, hy, hz, , kind, stage] of heads) {
        const t = (hx - origin.x) * dir.x + (hy - origin.y) * dir.y + (hz - origin.z) * dir.z;
        if (t <= 0.5 || t >= sight) continue;
        const actor=shotHeads?.find(h=>h.collider && h.x===hx && h.z===hz);
        if (actor) { sight=Math.min(sight,actorRay(origin,dir,actor,sight)); continue; }
        const enemy = ENEMIES[kind], radius = enemy?.stages?.[stage || 0]?.r ?? enemy?.r ?? 0.55;
        if (Math.hypot(hx - origin.x - dir.x * t, hy - origin.y - dir.y * t, hz - origin.z - dir.z * t) < radius) sight = t;
      }
      if (third && !camera && !docked && !deckIn && me.alive !== false) {
        const gun = items?.find(it => it.holder === seat && it.kind === 'shoot');
        if (gun && shotPose) {
          const muzzle = muzzleAt(shotPose, heldMuzzle, gunLock?.aimTarget ? null : gunLock, shotSlab);
          const {origin:shotEye, dir:shotDir} = actionRay(shotPose);
          flightDirection = shotDirection(shotEye, shotDir, muzzle, shotHeads, gunLock, gun.rail ? Infinity : undefined);
          shotTarget = shotContact(muzzle, flightDirection, { objects: solidObjects, time: worldTime,
            half, open: shotOpen, slab: shotSlab, actors: shotActors, players:survival || isFlowerGun(gun.id) ? [] : players, seat });
        } else if (!boomOrbit) shotTarget = along(origin, dir, sight);
      }
      const focalDistance = Math.max(0.8, Math.min(60, sight + (third ? boom : 0)));
      focusFar = 1 / (1 / focusFar + (1 / focalDistance - 1 / focusFar) * (1 - Math.exp(-camDt * 7)));
      if (third && !boomOrbit) {
        meet = sight;
        aimMeet += (Math.max(3, meet) - aimMeet) * (1 - Math.exp(-camDt * 21));
        meet = aimMeet;
      }
      aim = along(origin, dir, meet);
      // The eye follows the hips down and the neck forward. Keep the original
      // centre ray on the writing plane so a stationary trigger draws one dot.
      const canBend = !third && !camera && !xr && !orbit && !wristIn && !deckIn && !me.bike && me.alive;
      const writingTip = canBend && heldChalk && (chalkLocal.at(-1) || heldChalk.chalkTip);
      if (!canBend) chalkEyeBend = 0;
      else chalkEyeBend += ((writingTip ? 1 : 0) - chalkEyeBend) * (1 - Math.exp(-camDt * 12));
      if (writingTip) chalkEyeSurface = writingTip.y;
      if (chalkEyeBend > .002) {
        const ahead = direction(me.yaw), h = eyeHeightOf(me);
        const drop = Math.min(.58, Math.max(0, h - .54));
        eye = {x:eye.x + ahead.x * .69 * chalkEyeBend, y:eye.y - drop * chalkEyeBend,
          z:eye.z + ahead.z * .69 * chalkEyeBend};
        const distance = dir.y < -.04 ? clamp((origin.y - chalkEyeSurface) / -dir.y, .5, 20) : meet;
        aim = along(origin, dir, distance);
      }
      // 🎠 Swung round the body, the camera looks at the body, not along its sightline.
      if (third && boomOrbit) {
        const w = Math.min(1, Math.abs(boomOrbit) / 45) * deviceCam; // (🛸 in the head there is no body to look at)
        for (const k of ['x', 'y', 'z']) aim[k] += (origin[k] - aim[k]) * w;
      }
      if (gripShot) {
        const {nx,nz}=gripShot;
        // Look in from the court on the lowest flowers. The opposite
        // shoulder can put the camera inside the steep bank.
        const side=me.obbyGrip.n<=3 && me.x*nz-me.z*nx>0 ? -1.65 : 1.65;
        eye={x:me.x-2.25*nx+side*nz, y:me.y+.85, z:me.z-2.25*nz-side*nx};
        aim={x:me.x+.16*nx,y:me.y-.61,z:me.z+.16*nz};
        shotTarget=null;
      }
      if (poleShot) { ({eye,aim}=poleCamera(me)); shotTarget=null; }
      if (third && !xr && me.landingDeath && !me.alive) {
        const torso = gore.cameraTargets().find(t => t.seat === seat && t.tick === me.landingDeath.tick);
        if (torso) {
          const around = direction((me.lookYaw ?? me.yaw) + boomOrbit);
          aim = torso;
          const distance = Math.max(2.2, Math.min(7,boom));
          eye = {x:aim.x-around.x*distance, y:aim.y+1.2, z:aim.z-around.z*distance};
        }
      }
    }
    };
    if (drawSetup2()) return;
    let ridingFire;
    const drawSetup3 = () => {
    const steadyMount = reducedMotion?.matches && camera?.steadyYaw != null;
    const cameraAim = camera && direction(steadyMount ? camera.steadyYaw : camera.yaw, steadyMount ? camera.steadyPitch : camera.pitch);
    if (camera) {
      eye = camera;
      aim = along(camera, cameraAim, 100);
    }
    if (idleCamera) {
      const dx = aim.x - eye.x, dy = aim.y - eye.y, dz = aim.z - eye.z;
      const play = { ...eye, yaw: Math.atan2(dx, dz) * 180 / Math.PI, pitch: Math.atan2(dy, Math.hypot(dx, dz)) * 180 / Math.PI };
      camera = { ...glide(play, idleCamera, idleCamera.weight), cinematic: true, weight: idleCamera.weight };
      eye = camera;
      // (Along the glide's own way, as before the episode: there may have been no camera to take `cameraAim` from, and then every frame threw "d.x" and the room stopped drawing; 2026-12-09.)
      aim = along(eye, direction(camera.yaw, camera.pitch), 100);
    }
    // Behind the curtain the room turns slowly, seen from far off and above;
    // the drop flies the camera down a curve that passes behind the player's
    // head and into their eyes (2026-11-03). `orbit` eases 1 → 0 on the drop.
    // The room turns small in the bottom-right corner, right under the
    // curtain's crosshair (a lens shift puts the room's centre there), so the
    // curtain stays mostly 2D and the corner is the way in (2026-11-03).
    projector.shiftX = projector.shiftY = 0;
    ground = skyline?.dy ?? (basement ? DEPTH : 0);
    const landing = 1 - orbit;
    const landed = landing * landing * (3 - 2 * landing);
    if (orbit === 0 || orbit === 1) flightTurn = null;
    if (orbit > 0) {
      // A late frame or a resumed tab should advance at most one visible step.
      if (spinAt !== null) orbitAngle += Math.min(50, Math.max(0, now - spinAt)) * (1 - landed) / 3200;
      // Orbit in the sea frame so the turning bowl moves under the camera.
      const a = orbitAngle + (course ? course.spin * Math.PI / 180 : 0);
      // Open on the whole bowl, bank over the rim, then settle at eye level.
      const spawnCourt = roof && roomKey === STAGE && BARE_STAGE;
      // Start above even a player still waiting at the sky spawn.
      const height = spawnCourt ? half * 4 : roof ? half * 2.4 : PLANET * 10;
      const reach = roof ? half * 3.5 : PLANET;
      const tan = aspect < 1 ? Math.min(Math.sqrt(3), 1 / aspect) : 1;
      const natural = (roof ? half / Math.hypot(height, reach) : PLANET / Math.sqrt(height * (height + 2 * PLANET))) * layoutHeight / (2 * tan);
      const uncover = Math.min(1, landing / .38);
      const corner = cornerEntry ? 1 - uncover*uncover*(3-2*uncover) : 0;
      orbitZoom = Math.pow((8 * cornerScale) / natural, corner);
      const anchor = { x: 0, y: roof ? 0 : ground, z: 0 };
      const far = { x: anchor.x + Math.sin(a) * reach, y: anchor.y + height, z: anchor.z - Math.cos(a) * reach };
      const px = layoutWidth / Math.max(1, canvas.clientWidth);
      // Anchor the subject inside the paper's safe corner in render pixels.
      const paperScale = grid ? grid.pixel * px : px;
      const insetX = (orbitInset + (grid?.safeRight || 0)) * paperScale;
      const insetY = (orbitInset + (grid?.safeBottom || 0)) * paperScale;
      const cornerX = 1 - 2 * (insetX + (grid ? paperRight : 0)) / layoutWidth;
      const cornerY = 2 * (insetY + (grid ? paperBottom : 0)) / layoutHeight - 1;
      // (On the way home the prompt's own crosshair flies from the middle to this corner over the paper, eased out (disks/prompt.mjs `back`: 1 - (1 - t)²), and this one flies under the paper: on the same curve they are one cursor. This one went on a smoothstep, behind at the start and ahead at the end, and there were two.)
      const homing = orbit > orbitWas || (orbit === orbitWas && wasHoming && orbit < 1), toCorner = homing ? 1 - (1 - orbit) * (1 - orbit) : 1 - landed;
      wasHoming = homing;
      const offset = spawnCourt ? corner : (sheetCursor?.cornerWeight ?? toCorner);
      projector.shiftX = cornerX * offset;
      projector.shiftY = cornerY * offset;
      const centre = roof ? anchor : { x: far.x * 0.98, y: ground - PLANET, z: far.z * 0.98 };
      const me0 = me || flyTo || camera; // Before the seat is granted, fly toward the spawn.
      if (!me0 || orbit >= 1) {
        eye = far;
        aim = centre;
      } else {
        const e = landed;
        const f = direction(me0.yaw, 0);
        const behind = { x: me0.x - f.x * 3.2, y: me0.y + 1.4, z: me0.z - f.z * 3.2 };
        if (!me && flyTo && (!camera || !spectator)) {
          // No seat yet: the eye and aim the seat will have.
          eye = { x: me0.x, y: me0.y, z: me0.z };
          aim = along(eye, direction(me0.yaw, me0.pitch || 0), 10);
        }
        const nearYaw = Math.atan2(aim.x - eye.x, aim.z - eye.z);
        const nearPitch = Math.atan2(aim.y - eye.y, Math.hypot(aim.x - eye.x, aim.z - eye.z));
        const farPitch = Math.atan2(centre.y - far.y, Math.hypot(centre.x - far.x, centre.z - far.z));
        // The overhead eye's heading is -a. Keep the chosen arc across the
        // +/-pi seam, including when the paper reverses mid-flight.
        const rawTurn = nearYaw + a;
        const tau = 2 * Math.PI;
        flightTurn = rawTurn - tau * Math.round((rawTurn - (flightTurn ?? 0)) / tau);
        const settle = spawnCourt ? Math.max(0, (landing - .55) / .45) : e;
        const heading = -a + (spawnCourt ? settle*settle*(3-2*settle) : e) * flightTurn;
        const bez = (p, q, r) => (1 - e) * (1 - e) * p + 2 * (1 - e) * e * q + e * e * r;
        eye = { x: bez(far.x, behind.x, eye.x), y: bez(far.y, behind.y, eye.y), z: bez(far.z, behind.z, eye.z) };
        // Keep looking down at the globe until it fills the corner. Blend
        // directions so a spectator aiming 100 m ahead takes the same arc
        // as a player looking at something close.
        const pitch = farPitch + (nearPitch - farPitch) * (roof ? settle * settle * (3 - 2 * settle) : e ** 4);
        aim = { x: eye.x + Math.sin(heading) * Math.cos(pitch), y: eye.y + Math.sin(pitch), z: eye.z + Math.cos(heading) * Math.cos(pitch) };
      }
    }
    orbitWas = orbit;
    spinAt = orbit > 0 ? now : null;
    const roll = steadyMount ? 0 : (camera?.roll || 0) * landed;
    // Keep the idle orbital motion out of the player's walk and the drone's controls.
    if (orbit > 0) {
      const breath = Math.sin(now / 1900) * 0.03 * orbit;
      eye = { ...eye, y: eye.y + breath };
      aim = { ...aim, y: aim.y + breath };
    }
    const wristVisible = wristOpen || (equipped && seat>=0 && !xr && me?.alive);
    const orbitFeed = wristVisible && wristTab === 'orbit' && !xr && me?.alive;
    // A small live camera reuses one picture across several TV frames; the raised deck stays full rate.
    const feedMs = !wristOpen && ff1Player ? Math.floor(now * 15 / 1000) * (1000 / 15) : now;
    if (orbitFeed && orbitStarted === null) { orbitStarted = feedMs; orbitBearing = me.yaw * Math.PI / 180; }
    if (!orbitFeed) orbitStarted = null;
    const front = wristVisible && (wristTab === 'front' || orbitFeed) && !xr && me?.alive ? {
      forward: !orbitFeed, orbitAngle: orbitFeed ? orbitBearing + (feedMs - orbitStarted) * Math.PI / 8000 : null,
      time: !wristOpen && ff1Player ? Math.floor(worldTime * 15) / 15 : worldTime, me, as: seat, members, players, heads, objects, items, rockets, bullets, balls, drones, bikes,
    } : null;
    wristShown = front ? { live: front } : wristTape;
    // 🧩 The menu's piece, with what only the view has for it: the room's kills and deaths (most kills first, this page's own line in white) and the time.
    wristMenuTab = wristTab;
    groundEnemies=groundContacts(drones,eye.y<0 ? officePatrol : null,beyond);
    contacts=groundEnemies.length ? heads.concat(groundEnemies) : heads;
    if (jungleRun) contacts = jungleRun.opened ? [] : heads.filter(h => h[6] && Math.hypot(h[1]-eye.x,h[3]-eye.z)<20);
    wristAlerts = wristVisible && wristTab==='radio' && !replaying && me?.alive ? wristThreats(me,contacts,me.yaw,me.phones ? PHONES.reach : undefined, training) : null; // (🎧 in headphones the watch hears heads from further off)
    const description = wristAlerts?.lights ? 'Wrist watch. Enemy nearby.' : null;
    if (description!==watchDescription) {
      watchDescription=description;
      if (description) canvas.setAttribute('aria-description',description);
      else canvas.removeAttribute('aria-description');
    }
    if (equipped && wristPiece && seat >= 0 && !xr) {
      const own = self?.handle?.toLowerCase() || null, t = new Date();
      // 📋 Everyone who has been in rax, not the six best seated here (2026-12-06, @jeffrey: "why doesnt scores show all users who have been in rax"): the server's list with this room's bodies laid over it, made again only when either is another one.
      let scores = null;
      if (wristTab === 'scores') {
        const here = members.filter((m) => m.seat >= 0 && board[m.seat]).map((m) => ({ name: m.handle ? `@${m.handle}` : m.name || 'guest', own: m.seat === seat || (!!m.handle && m.handle.toLowerCase() === own), k: board[m.seat][0], d: board[m.seat][1], color: seatColor(m.seat) }));
        const sig = here.map((h) => `${h.name}/${h.k}/${h.d}/${h.color}/${h.own}`).join(';');
        if (scoresMade?.kept !== scoreRoster || scoresMade.sig !== sig) scoresMade = { kept: scoreRoster, sig, rows: scoreList(scoreRoster, here) };
        scores = scoresMade.rows;
      }
      const playback = wristTape?.live ? `${wristTape.live.whole ? 'match' : 'replay'}  cam ${1 + (wristTape.live.pass || 0)}  ${Number((wristTape.live.rate ?? 1).toFixed(2))}x` : '';
      wristMenuShown = wristPiece.set({ warningLights:wristAlerts?.lights || 0, playback, overlayCursor: !!wristCursor, scores, scoresOf: scoreRoster ? 'rax' : 'room', scorePage, lifetimeDeaths: deaths, face: wristTape, time: { h: t.getHours(), m: t.getMinutes() } });
    } else wristMenuShown = null;
    if (wristSeen && !replaying && (!me || seat !== wristSeen.seat || Math.hypot(me.x - wristSeen.from.x, me.y - wristSeen.from.y, me.z - wristSeen.from.z) > 1.5)) wristSeen = null;
    const deathReading=!!(deckIn && replayHeld && !replayWhole && me && !xr && !bare);
    deathWristRise=Math.max(0,Math.min(1,deathWristRise+(deathReading?1:-1)*Math.min(.10,camDt || .016)*(deathReading?.88:1.7)));
    const wristTarget = (me?.alive && wristSeen || deathReading) && !xr && (!bare || wristHeld) && orbit <= 0 && deviceOut < DEVICE.bare ? (deckIn ? 1 : wristPreview) : 0; // (🛸 the device docks, on an arm already up to catch it, and the arm stays up)
    const wristStep = (camDt || 0.016) * (wristTarget < wristIn ? 2.2 : deathReading ? .88 : 4.5);
    wristIn += Math.max(-wristStep, Math.min(wristStep, wristTarget - wristIn));
    if (wristIn < 0.003) wristIn = 0;
    wristK = wristSeen && !replaying && !xr ? wristIn : 0;
    if (wristK && third && me) {
      const dir = direction(me.yaw, me.pitch);
      for (const k of ['x', 'y', 'z']) {
        eye[k] += (me[k] - eye[k]) * wristK;
        aim[k] += (me[k] + dir[k] * 20 - aim[k]) * wristK;
      }
    }
    if (deathWristRise && me && !xr) {
      const blend=deathWristRise*deathWristRise*(3-2*deathWristRise);
      const dir=direction(me.yaw,Math.max(-55,Math.min(12,me.pitch || 0))-24);
      for (const k of ['x','y','z']) {
        eye[k]+=(me[k]-eye[k])*blend;
        aim[k]+=(me[k]+dir[k]*12-aim[k])*blend;
      }
    }
    // Capture the sea just as the gaze settles. While the body finishes
    // sinking, look down from above the spawn the room will give it.
    crossing = ship && !blueprint && !xr && !orbit && !replaying && !camera &&
      !third && seat >= 0 && backend !== 'canvas2d' && me;
    if (gib.frame && (gib.frame.seat !== seat || gib.frame.life !== me?.life ||
        gib.frame.room !== roomKey || (roomKey !== GIB_ROOM && ((!me.midlife && !me.seaTicks) ||
        (gib.frame.kind==='air') !== (me.midlife?.kind==='air'))))) gib.clear();
    if (impactRecord && (impactRecord.life!==me?.life || impactRecord.seat!==seat ||
        impactRecord.room!==roomKey || !me?.midlife || impactRecord.tick!==me.midlife.tick)) impactRecord=null;
    rawSink = crossing && me.alive ? sinkPhase(me) : 0;
    returning = crossing && me.reborn && me.skyEntry;
    // Keep the wake moving even while the saved water frame dissolves.
    const flowing = crossing && (me.seaTicks || me.drowned || returning) && !reducedMotion?.matches;
    flowTime = flowing ? (flowTime ? flowTime + frameDt*simulationRate : (me.seaTicks || 1)/HZ) : 0;
    const dive = SINK_TICKS/HZ, seaHold = .25, skyOverlap = .325;
    // Capture the eye on its way down through the opening. Keep that
    // shorter dissolve running across the change of life and camera.
    pull = crossing && me.midlife?.pull;
    const beforeSpawn = pull ? .1 : .78*dive + seaHold;
    sunk = 0, saveSea = false, seaMix = 0;
    if (pull || rawSink || (returning && seaLife === me.life-1)) {
      const target = returning ? worldTime-me.respawnTick/HZ :
        pull ? pull-pullSeconds : me.drowned ? worldTime-me.respawnAt/HZ : -(1-rawSink)*dive-seaHold;
      seaTime = advanceCrossing(seaTime, target, frameDt*simulationRate);
      if (!returning) sunk = clamp(1+(seaTime+seaHold)/dive,0,1);
      if (!returning && seaTime >= -beforeSpawn && seaLife !== me.life) {
        seaLead = beforeSpawn;
        seaLife = me.life;
        seaSky = skyEntry(spawn(seat, me.life+1, half), true);
        entryGap = null;
        saveSea = true;
      } else if (seaLife != null) {
        seaMix = clamp((seaLead+seaTime)/(seaLead+skyOverlap), .001, 1);
        const previewY = seaSky.y + seaSky.vy*seaTime;
        if (!returning) {
          eye = { ...seaSky, y:reducedMotion?.matches ? seaSky.y : previewY };
          aim = along(eye, direction(eye.yaw, eye.pitch), 100);
        } else if (seaMix === 1) {
          seaMix = 0;
          seaLife = seaTime = null;
        } else if (!reducedMotion?.matches) {
          // The first live pose can already be several ticks into the fall.
          // Close that gap over the remaining blend without changing aim.
          entryGap ??= { height:previewY-eye.y, start:seaTime };
          const k = (skyOverlap-seaTime)/(skyOverlap-entryGap.start);
          const lift = entryGap.height*k*k*(3-2*k);
          eye = { ...eye, y:eye.y+lift };
          aim = { ...aim, y:aim.y+lift };
        }
      }
    } else seaLife = seaTime = null;
    const freeLook = !xr && !scheme?.camera && orbit <= 0;
    // 🤸 In first person a flip turns the view with the body (2026-12-03, @jeffrey: "rotate camera in first person"): a backflip up and over backwards, a sideflip rolling the way it leaps.
    const flyer = !third && !xr && !camera && orbit <= 0 && me?.alive ? me : null;
    eyeFlip = eyeTurn(flyer);
    flipping = firstPersonFlip(flyer); // (its spread still widens the sight's gap)
    // 24 mm short-axis gate. The same lens fits landscape and portrait camera tapes.
    let focalLength = camera?.focalLength;
    if (tvSubject >= 0) {
      // Frame about five metres around the person. Only the TV lens changes,
      // so the gold eye still flies the same path in everyone else's bowl.
      const distance = Math.hypot(eye.x - spectatorFocus.x, eye.y - spectatorFocus.y, eye.z - spectatorFocus.z);
      focalLength = Math.max(focalLength, Math.min(64, 4.8 * distance));
    }
    const shotFov = focalLength > 0 ? (2 * Math.atan(12 / focalLength) * 180) / Math.PI : undefined;
    // A docked view moves with the ship. Fade out the offshore horizon correction on approach.
    const deckHeld = camera?.face ? (seat >= 0 ? 0 : 1 - (camera.flat || 0)) : 1;
    const offshore = ship && !xr && (orbit>0 || (camera && !camera.liveFollow && freeLook))
      ? clamp((Math.hypot(eye.x,eye.z)-WALK.outer)/12,0,1) * deckHeld : 0;
    // The rider is already positioned on the sea. Level the lens only.
    ridingFire = course && !xr && !camera && obby?.song==='fire' && (me?.obbyRide || me?.obbyGrip)
      ? clamp((Math.hypot(me.x,me.z)-WALK.outer)/35,0,1) : 0;
    let balance=0;
    if (offshore) {
      const next=seaEye(course,eye,offshore);
      aim={...aim,x:aim.x+(next.x-eye.x),y:aim.y+(next.y-eye.y),z:aim.z+(next.z-eye.z)};
      eye=next;
    } else if(!ridingFire && course && freeLook && !camera && !third && me && !reducedMotion?.matches) {
      // Let the head balance against roll without moving the aiming ray.
      const dx=aim.x-eye.x,dz=aim.z-eye.z;
      const bank=(course.up[0]*dz-course.up[2]*dx)/Math.max(.001,Math.hypot(dx,aim.y-eye.y,dz));
      const limit=.07+.37*(course.wash.pool?.heel||0);
      balance=clamp(.64*bank,-limit,limit);
    }
    if (chase) {
      ({eye,aim}=race.shot);
      shotTarget=null;
      balance=clamp((course.up[0]*Math.cos(race.mine.yaw)-course.up[2]*Math.sin(race.mine.yaw))*.39,-.23,.23);
    }
    projector.camera(eye, aim, aspect, chase ? balance : roll + slideBank + balance, chase?74:shotFov ?? (freeLook ? LOOK_FOV + 11 * droneBoost : undefined));
    if (offshore || ridingFire) stabilize(projector,course,offshore || ridingFire);
    else if (course && freeLook && !camera && third && me?.monowheel?.type==='skateboard')
      stabilize(projector,course,.45);
    // 🤸 In a flip the eye turns with the body, about the hip, by the body's own turn (trick-hud.mjs turnView):
    // the picture is then what the head sees, however it was looking when it left the ground.
    sideBank = 0;
    // Solve arms and held items against the eye before rotation. The
    // projector sees the resulting rig after exactly one turn.
    rigView = eyeFlip ? {eye, forward:projector.forward, right:projector.right, up:projector.up} : projector;
    const flipped = turnView(eyeFlip, eye, projector);
    if (flipped) {
      eye = flipped.eye;
      aim = eyeFlip.position(aim);
      projector.eye = eye;
      projector.forward = flipped.forward; projector.right = flipped.right; projector.up = flipped.up;
      // (How far the picture is turned about its middle, for the sight that keeps to the world: unbankSight.)
      const [x, y, z] = flipped.forward, h = Math.hypot(x, z);
      if (h > 1e-3) {
        const r0 = [-z / h, 0, x / h], u0 = [(-x * y) / h, h, (-z * y) / h], U = flipped.up;
        sideBank = Math.atan2(-(U[0] * r0[0] + U[2] * r0[2]), U[0] * u0[0] + U[1] * u0[1] + U[2] * u0[2]) - roll - slideBank;
      }
    }
    // 👻 Head, chest, feet and both shoulders: what the eye must still see.
    if (me && !me.pole && ((through && !camera && seat >= 0 && me.alive !== false) || camera?.cinematic) && orbit <= 0 && wristK < 0.3) { // (🚁 only a body that is there: not looking on, not down. 2026-12-10) // (⌚ not from the wrist: the body is behind that eye, and its own forearm is not to be looked through)
      const r = projector.right, feet = me.y - eyeHeightOf(me);
      const turn = playerTurn(me);
      const samples = [
        { x: me.x, y: me.y, z: me.z }, { x: me.x, y: feet + 1.1, z: me.z }, { x: me.x, y: feet + 0.15, z: me.z },
        { x: me.x + r[0] * 0.35, y: feet + 1.2, z: me.z + r[2] * 0.35 }, { x: me.x - r[0] * 0.35, y: feet + 1.2, z: me.z - r[2] * 0.35 },
      ];
      projector.look(turn ? samples.map(turn.position) : samples);
    } else projector.look(); // (🚁 looking on there is no body behind anything: no window through it, 2026-12-10, @jeffrey: "works even in 3rd person while a body isn't there … like in spectator mode")
    if (camera?.zoom) {
      projector.sx *= camera.zoom;
      projector.sy *= camera.zoom;
    }
    if (orbit > 0 && orbitZoom !== 1) {
      projector.sx *= orbitZoom;
      projector.sy *= orbitZoom;
    }
    orbitZoom = 1;
    // At walking height the source coordinates are already a local map in metres.
    // Ease in the planet as the camera leaves the ground.
    curvature = eye.y < ground || basement ? 1 : viewCurvature(eye.y - ground, orbit);
    projector.decay = decay;
    projector.decayAt = outageAge ?? now;
    projector.card = !xr && backend !== 'canvas2d';
    projector.under = xr ? 0 : 1;
    // 🪐 How much each hung planet is the place the eye is at: 1 on it and close by, 0 from 30 m off.
    hungNear = hung.map((b) => { const t = Math.min(1, Math.max(0, (Math.hypot(b.x - eye.x, b.y - eye.y, b.z - eye.z) - b.r - 6) / 24)); return 1 - t * t * (3 - 2 * t); });
    projector.lens = freeLook ? TRY.lens ?? LOOK_LENS : 0;
    if (camera?.flat) projector.lens *= 1 - camera.flat;
    if (fallenWrist) projector.lens = 0;
    else if (wristK) projector.lens *= 1 - wristK; // ⌚ (a screen read close is flat: the wide lens opens again as the eye draws back)
    natural = { sx: projector.sx / (camera?.zoom || 1), sy: projector.sy / (camera?.zoom || 1) };
    if (camera?.face && orbit <= 0) {
      // (A standing screen has a casing round its picture: the casing is what is fitted, so no edge of it runs under the HUD.)
      const W = layoutWidth, H = layoutHeight, w = camera.face.fw || camera.face.w, h = camera.face.fh || camera.face.h;
      // A temporary warning overlays the glass. Never slide a radio
      // control away from the pointer that just pressed it.
      const insets = previousRegions.filter(r => r.id !== 'trial-handle');
      const layoutKey = JSON.stringify([W, H, w / h, hud.unit, insets]);
      if (layoutKey !== frameLayoutKey) {
        frameLayoutKey = layoutKey;
        screenFrame = fitHudScreen(W, H, w / h, insets, 3 * hud.unit);
      }
      if (screenFrame) {
        const f = camera.flat, box = screenFrame;
        const scale = box.w * 2 * camera.back / (W * natural.sx * camera.dockZoom * w);
        projector.sx *= 1 + f * (scale - 1);
        projector.sy *= 1 + f * (scale - 1);
        projector.shiftX = f * ((2 * box.x + box.w) / W - 1);
        projector.shiftY = f * (1 - (2 * box.y + box.h) / H);
      }
    } else { screenFrame = null; frameLayoutKey = ''; }
    };
    drawSetup3();
    const drawSetup4 = () => {
    zoom = !gripShot && orbit <= 0 ? 1 + (nearZoom - 1) * (1 - wristK) : 1;
    projector.sx *= zoom;
    projector.sy *= zoom;
    // 📼 (No tape takes the picture any more, and nothing is painted round one: a death's own was drawn small in the middle of a dark set, with the room put away for it, until 2026-11-30. Every tape is on the wrist's screen now, in the room: wristTapeInset.)
    if (xr) {
      // 🪑 (The room on a table: the eye is over it, as far off as the head is from the table, times the room's smallness. immersive.mjs tableEye.)
      eye = xr.table ? tableEye(xr.table, xr.offset) : { x: eye.x + xr.offset[0], y: eye.y + xr.offset[1], z: eye.z + xr.offset[2] };
      Object.assign(projector, { eye, forward: xr.forward, right: xr.rightAxis, up: xr.up,
        sx: xr.cullScale, sy: xr.cullScale, shiftX: 0, shiftY: 0 });
    }
    // (The flat picture the card bends must reach as far out as the screen's corners look: so much wider, and so many more pixels that its middle is as sharp.)
    projector.stretch = projector.card ? lensWide(projector.sx, projector.sy, projector.lens) : 1;
    // Resolve the far globe into paper pixels before the canvas is enlarged.
    // Sample fine world edges at higher resolution as the lens closes. Keep
    // the HUD on its own grid and cap the existing GPU targets at 2×.
    const over = Math.min(2, Math.max(1 / projector.stretch, Math.round(zoom * 2) / 2));
    // Project the previous sightline into the current wide texture. Sampling
    // toward it leaves a trail behind moving scenery. Use a fixed shutter time
    // so the same pan has the same exposure at different refresh rates.
    inPlay = !!me && !camera && orbit <= 0;
    const seaTransit = !!(rawSink || returning || (pull && seaMix));
    const motion = seaTransit && !reducedMotion?.matches
      ? returnMotion(sunk, returning ? me.y - CFG.eyeHeight : null) : null;
    tracking = inPlay && !seaTransit && !asleep && !xr && wristK < .01;
    f = projector.forward, right = projector.right, up = projector.up;
    let smear = null, slide = null, turnX = 0, turnY = 0;
    // 🔎 (2026-12-03, @jeffrey: "we should consider our zoom level in our post processing alot": the lens closed on a thing, a small turn sweeps many pixels, so the most a smear may run is held in the screen's pixels and shortened as the lens closes; the colour split and the radio's boil are measured in the screen's pixels too, a little finer as it closes.)
    const smearMost = 18 / Math.sqrt(zoom);
    if (tracking && lastForward && camDt > 0 && camDt < .1) {
      const dotLast = axis => lastForward[0] * axis[0] + lastForward[1] * axis[1] + lastForward[2] * axis[2];
      const ahead = dotLast(f), shutter = Math.min(1, 1 / (75 * camDt));
      // The eye's contents follow the angular turn regardless of zoom or shutter.
      if (ahead > .8) { turnX = dotLast(right); turnY = -dotLast(up); }
      if (ahead > .94) {
        const scale = .5 * projector.stretch * shutter / ahead;
        const x = dotLast(right) * projector.sx * scale, y = -dotLast(up) * projector.sy * scale;
        const pixels = Math.hypot(x * layoutWidth, y * layoutHeight) / projector.stretch; // (grid pixels, however fine the buffer is)
        if (pixels > .35) {
          const cap = Math.min(1, smearMost / pixels);
          smear = [x * cap, y * cap];
        }
      }
      // 🎥 And how far the eye went, along its own right, up and ahead (the lens moves each pixel by it over its distance: lens-host.mjs soft). Swung round the body in third person, this is most of what moves. A step of more than two metres is a new place, not a move.
      if (smearEye) {
        const d = [eye.x - smearEye[0], eye.y - smearEye[1], eye.z - smearEye[2]];
        const along = (axis) => (d[0] * axis[0] + d[1] * axis[1] + d[2] * axis[2]) * shutter;
        if (Math.hypot(...d) < 2) slide = [along(right), along(up), along(f)];
      }
    }
    lastForward = tracking ? [f[0], f[1], f[2]] : null;
    smearEye = tracking ? [eye.x, eye.y, eye.z] : null;
    if (TRY.smear) smear = [TRY.smear, 0]; // (?smear=0.05: a fixed smear, for looking at what the lens does with one)
    // 🎥 In third person, how far ahead of the eye the body stands: what is that far off is carried with the camera, not smeared.
    const pivot = tracking && third && me ? Math.max(0, (me.x - eye.x) * f[0] + (me.y - 0.5 - eye.y) * f[1] + (me.z - eye.z) * f[2]) : 0;
    // 📻 (?radio=0.8: the link as bad as that, for looking at the world's boil; its unevenness a little less.)
    const linkRadio = TRY.radio !== null ? { delay: TRY.radio, uneven: TRY.radio * .6 } : radio;
    practice = stagePractice(roomKey, stageScheme);
    padInk = undefined;
    soccer = !focusedBowl && stoneEnabled(bowlScheme, 'soccer') ? balls[0]?.panels : null;
    raxball = soccer && ship && practice && !blueprint && !orbit && !replaying
      ? ballEffects.raxballFrame(balls[0], balls[0]?.shownTick ?? trainingTick, reducedMotion?.matches) : null;
    flowerLight = ship && practice && flower && !blueprint && !daylight && !orbit && !xr?.mixed
      ? flowerLights(flower, worldTime, !!reducedMotion?.matches, flowerBeat) : null;
    towerMat = roomKey === STAGE && stageScheme === 'tower-trampoline';
    combatRoof = roomKey === STAGE && stageScheme === 'flying-heads';
    hatchesOpen = combatRoof && headsRound && !headsRound.result;
    launcherBay = duel?.kind==='rocket' && !duel.result;
    loanSite = launcherBay ? ROCKET_BUTTON : flower && flowerStage(flower)!=='down' ? FLOWER_BUTTON : null;
    loanKind = launcherBay ? isLauncher : isFlowerGun;
    const doorTick = launcherBay ? rocketDoorTick(items) : undefined;
    loanAge = !loanSite ? 0 : launcherBay ? waveTick-(doorTick ?? waveTick-HZ) : waveTick-flower.startedAt*HZ;
    availableBay = loanSite && (!launcherBay || duel.startedAt==null) && !holding && seat>=0 ? loanSite : null;
    // Let the first loan clear the rails before the spare comes out.
    offerAge = availableBay ? loanAge-HZ*.4-(launcherBay ? HATCH_OPEN_TICKS : 0) : 0;
    for (const b of rocketBursts) b.age=(now-b.born)/1000;
    while (rocketBursts.length && rocketBursts[0].age>=AFTERGLOW) rocketBursts.shift();
    bursts=replayBursts ?? rocketBursts;
    const fightLight=ship && practice && !blueprint && !daylight && !orbit && !xr?.mixed &&
      rocketLights(duel,replayBursts ? trainingTick : waveTick,rockets,bursts,!!reducedMotion?.matches,doorTick);
    courtLight = flowerLight || fightLight || (ship && headsRound && !blueprint && !daylight && !orbit && !xr?.mixed
      ? headsLights(headsRound,waveTick,heads,!!reducedMotion?.matches) : null);
    rocketOpen = fightLight && courtLight === fightLight ? fightLight.open : null;
    paintedBowl=roomKey===STAGE && bowlPaint;
    if (paintedBowl?.loading) {
      const tip = chalkLocal.at(-1) || sprayAim;
      paintedBowl.focus = bowlFocus(eye, {x:f[0], y:f[1], z:f[2]}, me?.alive ? me : eye, tip);
    }
    // The camera sees the new sky a little before the server returns a
    // swimmer. Follow the actual fall, including fast dives and slow motion.
    const falling = camera || (seaMix && !returning ? seaSky : seat >= 0 && me);
    paintDrop = null;
    if (paintedBowl && paintClear?.old?.tiles.size && !reducedMotion?.matches && !xr && !blueprint && !replaying) {
      // Run the deposit backwards from the centre to the lip. The previous
      // atlas is display-only. A new stroke always goes onto the clean map.
      paintedBowl = paintClear.old;
      paintDrop = {x:0,z:0,progress:clamp(1-(now-paintClear.start)/2650,0,1),eyeY:eye.y,clear:true};
    } else if (paintedBowl && falling?.skyEntry && !reducedMotion?.matches &&
        !xr && !orbit && !replaying && !mirrored && !watchOnly && !blueprint) {
      const landing = spawnPoint(falling.seat ?? Math.max(0, seat), half);
      const distance = clamp((falling.y - CFG.eyeHeight) / SKY_ENTRY_HEIGHT, 0, 1);
      const fall = (1-distance)**.72;
      // On a cold join, begin at the rim when the first pixels arrive.
      // Limit the catch-up rate if the connection stalls until touchdown.
      if (!paintedBowl.tiles.size) paintStart = Math.min(.5, fall);
      const progress = Math.max(0, (fall-paintStart)/(1-paintStart));
      paintDrop = {x:landing.x, z:landing.z, progress, eyeY:eye.y};
    } else paintStart = 0;
    // Phosphor emerges with the stars, before the court lamps reach full power.
    glowLight = blueprint || daylight ? 0 : (today?.stars || 0) * (1 - orbit);
    if (!xr) host.setBowlPaint?.(paintedBowl || null, paintDrop, glowLight);
    raisedDecks = combatRoof && !BARE_STAGE;
    host.setPlatformPaint?.(raisedDecks ? platformPaint : null);
    const radioSeen = !focusedBowl && practice && !xr && !reducedMotion?.matches
      ? { delay: linkRadio?.delay || 0, uneven: linkRadio?.uneven || 0, pressure: speakerPressure,
        // The pool TV, stone lip and speaker stay rigid inside the first metre.
        innerRadius: BARE_STAGE ? 1 : 0, clock: radioClock(worldTime), origin: BARE_STAGE ? POOL_SPEAKER : STAGE_SPEAKER } : null;
    radioLook = radioSeen;
    const firstPerson = tracking && !third && !headset && !docked && !deckIn && !replaying && me.alive;
    worldWaves = { firstPerson, pulse, ...projectRadio(projector, radioSeen), radio: radioSeen, sx: projector.sx, sy: projector.sy, lens: projector.lens };
    if (bursts.length && !blueprint && !xr) {
      worldWaves.rocketWaves = rocketWaves(projector, bursts, !!reducedMotion?.matches);
      if (worldWaves.rocketWaves) worldWaves.unit = 1 / (layoutWidth * Math.sqrt(zoom));
    }
    qualityLevel = !xr && !parked && orbit <= 0 ? quality.level : 0;
    lights = bowlLights(blackout || blueprint || daylight ? 0 : (today?.midnight || 0) * (1 - orbit), daylight ? null : raxball, courtLight);
    volumes = (survival || yard?.key === FOUNDRY.key || roomKey === JUNGLE_ROOM || ship && (practice || hatchesOpen)) && projector.card && !blueprint && !daylight && !orbit
      ? lightVolumes.begin(projector,worldTime,!!reducedMotion?.matches,qualityLevel) : null;
    if (blackout) {
      const [x,y,z]=projector.forward;
      lightEye={...eye,forward:{x,y,z},light:flashlightOn?1:0};
      shotAge=(now-(shotFlashes.findLast(f=>f.seat===seat)?.at ?? -Infinity))/1000;
      pumpLights(volumes,worldTime,!!reducedMotion?.matches);
      sky=[.002,.004,.008,1];
    }
    if (ship && volumes) bowlVolumes(volumes,lights,courtLight);
    if (yard?.key === FOUNDRY.key && volumes) foundryLight(yard,volumes);
    worldScale = WORLD_SCALES[qualityLevel];
    if (seats?.[side]) seats[side].quality = worldScale;
    const core = !parked && !headset && !orbit && !ff1Player && !replaying && !camera?.focalLength &&
      !camera?.aperture && !daylight && !blueprint && !readingDisplay;
    lensNow = projector.card ? { squint: !xr && !deckIn && !docked && !third && me?.alive && !camera?.focalLength ? Math.max(0, Math.min(1,(nearZoom-1)/1.5)) : 0, daylight, darkOutline, asleep, qualityLevel, worldScale, iphoneDisplay, readingDisplay, screenBounds, ...worldWaves, flight: hyperspace, blur: smear, slide, pivot, reach: smearMost / layoutWidth, unit: 1 / (layoutWidth * Math.sqrt(zoom)), chroma: headset || ff1Player ? 0 : TRY.chroma ?? CHROMA, focus: camera?.focusDistance ?? (inPlay ? focusFar : 0), dof: camera?.aperture > 0 ? Math.min(6, (2.8 / camera.aperture) * (camera.focalLength || 30) / 30) : inPlay ? 1 - wristK : 0, bokeh: camera?.aperture > 0 ? filmCircle(camera.focalLength || 30, camera.aperture) : 0, lost: silence > 0 ? (reducedMotion?.matches ? [silence * .5, 0] : [silence, 1]) : null, idle: idleEffect, sx: projector.sx, sy: projector.sy, wide: projector.stretch, lens: projector.lens, over, hudWidth: layoutWidth, baseWidth: layoutWidth * worldFine, smooth: worldFine > 1, core, lit: LIT, fovea: parked || headset ? 0 : FOVEA ?? (core ? .36 : .5), aa: orbit > 0.6 ? 2 : AA, dither: Math.max(0, (orbit - 0.6) / 0.4), grain: headset ? 0 : ff1Player ? GRAIN * 0.6 : GRAIN } : null;
    if (blackout) {
      const spark=Math.max(0,1-shotAge/.145)*(reducedMotion?.matches ? .24 : 1);
      const beam=pumpBeam(lightEye,survival?.foes,spark);
      if (lensNow) {
        lensNow.blackout=beam;
        lensNow.chroma=0;
        lensNow.grain=Math.min(.035,lensNow.grain);
      } else worldWaves.blackout=beam;
    }
    // The screen glow washes pale ink out on cream paper. Read the original
    // pixels in close-up, then bring the glass back on the way out.
    if (readingPaint && lensNow) Object.assign(lensNow, {glaze:0, chroma:0});
    if (daylight && lensNow) Object.assign(lensNow, { glaze: 0, grain: 0, dither: 0, chroma: 0, idle: 0, scan: 0, dof: 0, blur: null });
    if (globalThis.raxSfx) globalThis.raxLens = lensNow && { backend, pulse, crossing:seaMix, scaleY:projector.sy, seaBend:motion?.bend ?? 0, form:returning ? bodyForm(me.y-CFG.eyeHeight) : rawSink ? 0 : 1, eyeY:eye.y, daylight, darkOutline, blur: lensNow.blur, focus: lensNow.focus, dof: lensNow.dof, bokeh: lensNow.bokeh, focalLength: camera?.focalLength, fovea: lensNow.fovea, flight: hyperspace, card: !!projector.card }; // (?debug: what the lens is told this frame, for a test to read)
    cloudStage = roomKey === STAGE && !ship;
    if (!cloudStage) { cloudFalls.clear(); fallWash = 0; }
    let cloudDepth = cloudStage ? cloudImmersion(eye.y) : 0;
    for (const [fallen, cloud] of cloudFalls) {
      const age = (now - cloud.born) / 1000;
      if (age > 1.6) { cloudFalls.delete(fallen); continue; }
      if (seat === fallen && !replaying) cloudDepth = Math.max(cloudDepth, clamp((1.25 - age) / .75, 0, 1));
      fallCloudMeshes ??= Array.from({length:12}, (_,i) => smokeClear(9, [[0,0,.31],[-.21,.03,.21],[.17,-.03,.24]], [0x99aeb7,0xc3d1d3,0xdbe3dd], 1-i/12, 18));
      const index = Math.min(11,Math.floor(Math.max(0,age) / 1.6 * 12));
      for (let k = 0; k < 3; k++) {
        const angle = fallen * 2.4 + k * Math.PI * 2 / 3;
        const radius = .25 + age * .5, x = cloud.x + Math.cos(angle)*radius, z = cloud.z + Math.sin(angle)*radius;
        const y = cloud.y - .3 + k*.12 + age*.32, size = 1.5 + age*.9;
        const far = (x-eye.x)*projector.forward[0] + (y-eye.y)*projector.forward[1] + (z-eye.z)*projector.forward[2];
        if (far > .05) smokeShown.push([far,fallCloudMeshes[index],x,y,z,size,0]);
      }
    }
    const fadeTime = Math.min(.1, Math.max(0,(now-fallWashAt)/1000));
    fallWashAt = now;
    fallWash += (cloudDepth - fallWash) * (1-Math.exp(-fadeTime * (cloudDepth > fallWash ? 11 : 6)));
    if (fallWash < .001) fallWash = 0;
    // One exposure at detonation. Turning or uncovering the source during
    // the decay cannot produce another pulse. The room also draws its star.
    flashWash = 0;
    if (flashPulse && practice && !xr && !reducedMotion?.matches) {
      const age = Math.max(0, now - flashPulse.born);
      if (age < 650) {
        if (flashPulse.peak === null) {
          const at = flashPulse.at, dx = at.x - eye.x, dy = at.y - eye.y, dz = at.z - eye.z;
          const distance = Math.hypot(dx, dy, dz);
          flashPulse.peak = 0;
          if (distance < 19) {
            const divisor = Math.max(.0001, distance);
            const dir = { x: dx / divisor, y: dy / divisor, z: dz / divisor };
            const solids = [...roofBoxes(half, STAGE), ...objectBoxes(solidObjects, worldTime)];
            const blocked = solids.some(b => rayBox(eye, dir, b, distance) < distance - .015);
            const facing = clamp(dir.x*f[0] + dir.y*f[1] + dir.z*f[2], 0, 1);
            if (!blocked) flashPulse.peak = .62 * (1 - distance / 19) ** 1.35 * (.22 + .78 * facing);
          }
        }
        flashWash = flashPulse.peak * (1 - age / 650) ** 2;
      }
    }
    grade = !projector.card && idleEffect ? `contrast(${1 + 0.08 * idleEffect}) saturate(${1 - 0.06 * idleEffect})` : '';
    if (flashWash > .001) grade += ` contrast(${(1 - flashWash) / (1 + flashWash)}) brightness(${1 + flashWash})`;
    if (fallWash > 0 && !xr) grade += ` saturate(${1 - fallWash * .8}) contrast(${1 - fallWash}) brightness(${1 + fallWash * (today?.day ? .64 : -.25)})`;
    const waterLevel = waterAt(eye);
    const inBowlWater = ship && eye.y >= 0 && Math.hypot(eye.x,eye.z) < WALK.inner;
    submerged = readingBank ? 0 : immersion(waterLevel, eye.y) * (inBowlWater ? .65 : 1);
    if (lensNow && motion) {
      lensNow.seaBend = motion.bend;
      lensNow.seaFront = waveRadius(seaMix, returning, motion.rush);
    }
    if (lensNow && (saveSea || seaMix)) {
      lensNow.saveSea = saveSea;
      lensNow.crossing = seaMix;
    }
    if (lensNow) {
      lensNow.still = !!reducedMotion?.matches;
      lensNow.turnX = turnX;
      lensNow.turnY = turnY;
      lensNow.floaterSun = sunNow ? .5 + .5*sunNow.y : .5;
      lensNow.time = outageAge === null ? windSeconds : outageAge / 1000;
      lensNow.water = submerged;
      lensNow.flow = flowTime;
      lensNow.calmSea = ship;
      const glass = !xr && !orbit && !readingDisplay && !seaTransit && !blueprint && !reducedMotion?.matches &&
        (ship || Number.isFinite(waterLevel));
      const wave = lensSpray(glass ? course : null,eye,windSeconds,waterLevel);
      const cameraKey = glass ? roomKey + (replaying ? '/replay' : camera ? '/camera' : third ? '/third' : '/eye') : null;
      lensNow.spray = lensWater.frame(cameraKey,windSeconds,eye,projector,
        contactLevel(eye),course,wave,waterMotion.particles);
      if (roomKey === DIVE_ROOM) Object.assign(lensNow, { poolTime: windSeconds % (20 * Math.PI), poolEye: [eye.x, eye.y-waterLevel, eye.z, 1],
        poolR: projector.right, poolU: projector.up, poolF: projector.forward, poolBounds: [-CLIFF.half, CLIFF.half, CLIFF.lip, CLIFF.far] });
    }
    // Dissolve the last ocean frame into the submerged concourse.
    depth = seat >= 0 && !xr && !replaying && !camera && me?.midlife;
    if (depth && !gib.frame && (depth.kind==='air' || ship)) {
      // Keep the world that belongs to this life through both dissolves.
      // Only copy the mesh list once. The next live view reuses roomParts.
      if (!impactRecord && gibWorld?.seat===seat && gibWorld.room===roomKey && gibWorld.life===me.life) {
        const air=depth.kind==='air';
        const was=lastPose.get(seat);
        const body=air && was && performance.now()-was.at<1500 ? was : {
          yaw:me.yaw,pitch:air?me.pitch:0,vx:me.vx,vy:air?me.vy:0,vz:me.vz,
        };
        let event;
        if (!air) event=seaImpact(gibWorld.splash || me,gibWorld.course,seat,Math.round(worldTime*HZ)-me.seaTicks);
        else if (gibWorld.hit?.tick===depth.tick) event=gibWorld.hit;
        else if (me.landingDeath?.tick===depth.tick) event={...me.landingDeath,seat,kind:'landing'};
        else event={
          tick:depth.tick,seat,kind:'impact',at:{x:me.x,y:me.y-.8,z:me.z},
          dir:{x:me.vx,y:me.vy,z:me.vz},
        };
        const world={...gibWorld,parts:gibWorld.parts.slice(),solids:goreSolids(solidObjects)};
        for (const surface of [world.mat,world.video,world.cover,world.trampRing,world.decks])
          if (surface) world.parts.push([surface]);
        impactRecord={body,event,world,seat,tick:depth.tick,room:roomKey,life:me.life,
          lead:gibLead(gibLog,event,me.life),bursts:gibBursts(gibLog,event.tick)};
      }
      if (impactRecord && gibEvent && gibEvent.tick===depth.tick && gibEvent.seat===seat)
        impactRecord.event=gibEvent;
    }
    };
    drawSetup4();
    function drawThumb(rect) {
      const {unit}=hud;
      const at=(x,y)=>[x*pixel-W/2,H/2-y*pixel];
      if (thumb && stickRadius) {
        const { x, y, ox=x, oy=y } = thumb;
        const [baseX,baseY] = at(ox,oy), [tipX,tipY] = at(x,y);
        const r = Math.round(stickRadius / unit) * unit;
        const color = touch.stick ? 0xffe066 : 0x9de6ff;
        // Four pixel arcs leave the terrain visible between the knob and rim.
        // Draw the same silhouette under each pass for contrast on light floors.
        for (const [offset, z, ink] of [[unit, .000003, INK], [0, .000002, color]]) {
          const cx = baseX + offset, cy = baseY - offset;
          const step = Math.max(unit, Math.round(r / (6*unit))*unit);
          for (const sign of [-1,1]) {
            const edge = sign > 0 ? r - 2*unit : -r;
            rect(cx - 2*step, cy + edge, z, 4*step, 2*unit, ink);
            rect(cx + edge, cy - 2*step, z, 2*unit, 4*step, ink);
            for (const cross of [-1,1]) {
              const end = cross > 0 ? 2*step : -3*step;
              rect(cx + end, cy + edge - sign*unit, z, step, 2*unit, ink);
              rect(cx + edge - sign*unit, cy + end, z, 2*unit, step, ink);
            }
          }
        }
        const k = Math.max(3*unit, Math.round(r*.35/unit)*unit);
        const knob = (a, z, ink) => {
          rect(tipX-k-a, tipY-k+unit-a, z, 2*(k+a), 2*(k-unit+a), ink);
          rect(tipX-k+unit-a, tipY-k-a, z, 2*(k-unit+a), 2*(k+a), ink);
        };
        knob(unit, .000001, INK);
        knob(0, 0, color);
        rect(tipX-k+2*unit,tipY+k-2*unit,-.000001,2*k-4*unit,unit,PAPER);
      }
    }
    // The camera's logical HUD grid also owns the projected shop controls.
    const drawSetup5 = () => {
    showShop = display => gibShop?.show(display, {
        W, H, pixelScale, unit:hud.unit, pointerBox,
        foot:input==='touch' && H>W ? H-Math.min(H,...touchButtons.filter(b=>b.code==='Space' || b.name==='duck').map(b=>b.y*pixel))+2 : 0,
        bops:bops[seat] || 0, pop:!!me.pop, sunglasses:me.sunglasses, trial:!!self?.trial,
        safeX:Math.min(Math.floor(W/5),Math.max(hud.safeX,nameInset)),
        safeY:Math.min(Math.floor(H/5),Math.max(hud.safeY+(roomKey===GIB_ROOM?13*hud.unit:0),footInset)),
        input:freeCursor && pointerSource === 'mouse' ? 'keys' : input, tvMode, consoleMode, padLayout,
      });
    // 🌊 The Gib Shop approach takes the world's place in the picture, and
    // nothing else: the meters, the corner, the clock and the line being
    // typed stay where they were. The world's stages still run, so what
    // the HUD reads of them is this frame's; their geometry is let go
    // where the HUD begins (drawRounds1) and this is drawn in its place.
    if (depth && (!me.alive || seaMix || (!crossing && sinkPhase(me) > .35))) approachScene = () => {
      host.beginFrame();
      hudRuns.length = 0;
      tags = [];
      projector.frame();
      host.resident?.begin();
      // Finish the private image on approach. On a slow device the server's
      // travel can arrive before a single predicted hall frame is drawn.
      const nearRing=depth.forward>.18 && depth.z>shopGate.z-3 && Math.abs(depth.x)<shopGate.radius+1;
      if ((depth.phase==='hall' || nearRing) && W>1 && H>1 && impactRecord && !impactRecord.drawn && !gib.frame) {
        impactRecord.drawn=true;
        const member=members.find(m=>m.seat===seat);
        const figure=fighterFor(seat,member);
        let angle;
        try {
          angle=renderImpact(host,gib,impactRecord,figure,goreModels,textures,backend!=='canvas2d');
        } catch (error) {
          console.warn('Gib T impact unavailable',error?.name);
        } finally {
          host.beginFrame();
          hudRuns.length=0;
        }
        gib.film(impactRecord,gibReplay(impactRecord,member,angle));
      }
      // Draw the live stroke through both dissolves. The first visible
      // opening already has a position, heading and a moving camera.
      // The CPU rasterizer bends each triangle before its depth test.
      // Use a straight lens here so the tile joints stay behind the tiles.
      if (backend==='canvas2d') projector.lens=0;
      const display=depth.phase==='hall' && W>1 && H>1
        ? gib.hall(seat,me.life,roomKey,depth.kind,self?.seat===seat ? self : members.find(m=>m.seat===seat))
        : null;
      drawMidlife(projector, depth, aspect, now/1000, reducedMotion?.matches, me.swimLook ?? me, display, me.pop);
      if (marquee) drawMarquee(projector, depth, marquee, now, reducedMotion?.matches);
      const shop = showShop(display);
      if (shop) hudPack.claim('gib-item',shop.region);
      if (lensNow) Object.assign(lensNow, {
        sx:projector.sx, sy:projector.sy, water:0, dof:0, blur:null,
        flow:0, spray:null, crossing:pull && seaMix ? .001 : seaMix,
      });
      approachOnly = true;
      casting = false; // (no world: no shadow volumes over the picture)
      return depth.kind==='air' ? (depth.y<0 ? [1,.61,.27,1] : [.12,.025,.15,1]) : [.012,.082,.16,1];
    };
    if (submerged && !lensNow) grade += ` brightness(${1 - submerged * 0.20}) sepia(${submerged * 0.5}) hue-rotate(${submerged * 105}deg)`;
    // (The software ocean tint belongs to the frame before the approach.)
    grade = blueprint || approachScene ? '' : grade.trim();
    if (canvas.style.filter !== grade) canvas.style.filter = grade;
    };
    if (drawSetup5()) return;
    const drawWorld1 = () => {
    section(0);
    // 🌍 No planet (2026-11-30, @jeffrey: "lets make the planet not a thing anymore"): the world is flat at every height, as a real place needs its skyline to stand where it stands. Only the prompt's globe still bends it, as rax goes in to the prompt or comes out (orbit).
    projector.planet = orbit <= 0 ? 0 :
      TRY.planet ?? (curvature > 0 ? PLANET / curvature : 0);
    // 🖥️ Gone in to a screen (`camera.flat`, 0 to 1) the ball is let out to nothing as the lens closes: a face filling the picture is flat and square, not sagging round the planet.
    if (camera?.flat && projector.planet) projector.planet /= Math.max(1e-4, (1 - camera.flat) ** 2);
    // (How plain the picture is, 0 to 3, goes up when the drawing runs long and comes down only when it is well under: so it settles and does not hunt.)
    if (plain < 3 && cost > [7, 10, 14][plain]) plain++;
    else if (plain > 0 && cost < [4.5, 6.5, 9][plain - 1]) plain--;
    projector.fine = Math.max(lensFull < 0.3 ? 0.16 : lensFull < 0.55 ? 0.22 : 0.3, [0, 0.24, 0.34, 0.5][plain]);
    // 🪡 (The world's pixels as the card last drew them, in the picture's measure: the whole picture's, and its finer middle's.)
    const drawn = !blueprint && THIN > 0 && !ff1Player && projector.card && !xr ? host.worldPixels : null;
    projector.thin = drawn ? { least: THIN, facing: 0.45, fx: 2 / drawn.far[0], fy: 2 / drawn.far[1], fovea: drawn.fovea, mx: 2 * drawn.fovea / drawn.middle[0], my: 2 * drawn.fovea / drawn.middle[1], cx: drawn.center[0], cy: drawn.center[1] } : null;
    // The land lies at the plaza's height (far below, seen from a floor of the tower).
    projector.ground = ground;
    projector.frame();
    // 🧱 What stays as it is goes to the card once and stays there (resident.mjs): the main view only, not in a headset, and not with ?resident=0.
    projector.resident = (!xr && globalThis.raxResident !== false && host.resident) || null;
    // 🌊 This frame's warbling air (lens-host.mjs): eased ears, and the places it is pushed from, filled in as the heads are drawn.
    if (ears) for (const k of ['left', 'right', 'bass']) earsEased[k] += ((ears[k] || 0) - earsEased[k]) * (ears[k] > earsEased[k] ? .6 : .18);
    else earsEased.left = earsEased.right = earsEased.bass = 0;
    for (const k of ['level', 'bass']) { const to = blare?.[k] || 0; blareEased[k] += (to - blareEased[k]) * (to > blareEased[k] ? .6 : .18); }
    warbleSeen.length = 0; // (raxResident = false in the console: all in the page again, for a side by side)
    host.resident?.begin();
    hungNow = hung.map((b, i) => {
      if (!projector.planet) return { ...b, sx: 0, sy: 0, sz: 0, hold: b.r + 3.2 };
      const at = bend(b.x - eye.x, b.y - ground, b.z - eye.z, projector.planet, eye.y - ground), w = hungNear[i];
      const sx = (eye.x + at[0] - b.x) * (1 - w), sy = (eye.y + at[1] - b.y) * (1 - w), sz = (eye.z + at[2] - b.z) * (1 - w);
      return { ...b, sx, sy, sz, hold: b.r + 3.2 };
    });
    // Daylight follows the normals of the wrapped terrain as the camera climbs.
    projector.orbitLight = lamp && orbit > 0 ? [projector.right, projector.up, projector.forward]
      .map(axis => axis[0]*lamp.x + axis[1]*lamp.y + axis[2]*lamp.z) : null;
    projector.orbitShade = 0.48 * orbit * orbit;

    // 🕳️ An eye under the land is inside the hollow planet: the land is a dome over it, and no sun comes in.
    // (🏙️ Off a roof there is a street below, not the planet's hollow with its water: falling past the edge used to show the pool's blue ball.)
    if (roof) projector.planet = 0;
    under = !roof && !!projector.planet && eye.y < projector.ground;
    if (under || qualityLevel >= 3) casting = false;
    // The sky is the clear colour alone: no banded dome (2026-11-03).
    lastEye = eye;
    tags = [];
    // The LIVE camera hides ordinary tags but follows its host's public speech.
    liveCamera = episodeCamera && !!globalThis.liveQR;
    speaker = liveCamera ? globalThis.station?.host : !bare && !mirrored ? seat : -1;
    speech = !xr && !replaying && (liveCamera || orbit <= 0.5) && speaker >= 0 && (chat?.vox || chat?.captionTail)
      ? overheadChat(chat, roomKey, members.find(m => m.seat === speaker)) : null;
    const vox = !replaying && chat?.vox;
    talker = vox?.line?.seat;
    talking = talker >= 0 && activeSpeechWord(vox) &&
      ((speaker === talker && speech) || overheadChat(chat, roomKey, members.find(m => m.seat === talker)))
      ? speechMouth(vox.line.vox.words[vox.word], vox.seconds) : null;
    };
    drawWorld1();
    function liveHair(member, p, yaw, pitch, roll, style = hairStyle(member?.handle)) {
      if (!style) return null;
      if (style.rigid || reducedMotion?.matches || replaying || backend === 'canvas2d') return style.mesh;
      let palHair = hairByStyle.get(style);
      if (!palHair) {
        palHair = new PalHair(backend === 'webgpu' ? host.device : null, style);
        hairByStyle.set(style, palHair);
      }
      const wind = weather && !p.swimming && airAt(weather, p.x+(place?.x || 0), p.y, p.z+(place?.z || 0),
        windSeconds, {day:sun(phase())});
      return palHair.pose(now, `${roomKey}:${member.seat}:${p.life}`, p, yaw, pitch, roll, wind);
    }
    function liveFace(p, i, f, far, style, spriteRect) {
      const reaction = far || replaying ? null : face?.seat === i ? face : reactions.get(i);
      const mouth = mouthPose(p, now, reaction, worldTime * HZ, !far && i === talker ? talking : null);
      const converge = !far && i === seat ? worldWaves?.binocular?.converge : 0;
      return eyeFor(p, i, now, far ? null : face, mouth, f.lightMouth, style, spriteRect, converge);
    }
    // 🌍 The block underfoot, then every open block around it where it
    // stands: one continuous ground.
    const drawWorld2 = () => {
    roomSky = null;
    if (!blueprint && today && orbit < 1 && !xr?.mixed) {
      projector.bends = false; // (the sky is not wrapped round the planet)
      // Keep sky layers at successive far-depth values. At this distance the
      // flat dome cuts through the lights and depth precision can erase the glow.
      // Match the distant haze to the launch horizon during Rocket Fight.
      if (rocketOpen != null) {
        const horizon = rgb(ROCKET_SKY.horizon);
        for (let i=0;i<3;i++) sky[i]+=(horizon[i]-sky[i])*rocketOpen;
      } else if (courtLight) {
        const {open,score:{lamp}}=courtLight;
        for (let i=0;i<3;i++) sky[i]+=((i===2 ? .24 : .045)+.105*lamp[i]-sky[i])*open;
      }
      // Give the halos room in front of the dome. At sky distance the
      // packed depth can put the bulb slightly behind its own diamond.
      const skyLamp=rocketOpen == null && courtLight && volumes && qualityLevel<2 &&
        lightTransform(eye.x,eye.y,eye.z,skyPose?.yaw,skyPose?.pitch,.96*SKY_SCALE,skyPose?.roll);
      if (ship && projector.card && !xr && !orbit && !submerged && !daylight) {
        const flares = bowlSkyFlares(projector, today, skyToday.sun.y, SKY_SCALE);
        if (flares.length) {
          flareVolumes = volumes || lightVolumes.begin(projector,worldTime,!!reducedMotion?.matches,qualityLevel);
          for (const flare of flares) flareVolumes.glint(...flare);
        }
      }
      const layers = roomSky = rocketOpen != null ? skyDome(skyStep, !!ship, rocketOpen) :
        flowerDome(skyDome(skyStep, !!ship), courtLight,skyLamp &&
          ((p,color,level)=>volumes.glint(skyLamp(p),250*SKY_SCALE,color,level)));
      // 🌌 (The sky's layers go to the card with the rest that stays still, each at its own far depth: `skyLayer`. They were kept in the page for that depth's sake, 1,600 faces a view turned every frame: 2026-12-06. In a headset, and where the card keeps nothing, they are drawn here and their depths written over, as before.)
      for (let i = 0; i < layers.length; i++) {
        const first = host.scene.triangleCount;
        projector.skyLayer = xr ? 0 : i + 1;
        draw(layers[i], eye.x, eye.y, eye.z, skyPose?.yaw ?? 0, skyPose?.pitch ?? 0, SKY_SCALE, skyPose?.roll ?? 0);
        projector.skyLayer = 0;
        const depth = xr ? -(i + 1) : 1 - (i + 1) / 0x400000;
        for (let k = first * 18 + 2; k < host.scene.triangleCount * 18; k += 6) host.scene.vertices[k] = depth;
      }
      projector.bends = true;
    }
    // 🪞 The glass by the mat (glass.mjs): while it is in sight the world is drawn a second time, from here on (its sky first), from the eye reflected through it, and the glass reads that drawing (2026-12-09).
    const glassHere = GLASS_STANDS && ship && half === STAGE_HALF && !ledges;
    glassSide = glassDistance(eye.x,eye.z) >= 0 ? 1 : -1;
    if (qualityLevel >= 3) slowDevice = true;
    reflectionHold = false;
    glassDrawing = !blueprint && glassHere && !glassBroken && !slowDevice && !xr && backend !== 'canvas2d' && projector.card && globalThis.raxGlass !== false &&
      Math.abs(glassDistance(eye.x,eye.z)) > GLASS.thick && Math.hypot(eye.x - GLASS.x, eye.z - GLASS.z) < 90 &&
      !projector.unseen(glassMeshes().plain, GLASS.x, 0, GLASS.z, GLASS.yaw, 0, 1, 0);
    tileView = !focusedBowl && !blueprint && !!(tileMesh && !glassHere && ship && half===STAGE_HALF && !ledges &&
      !cuts?.some(cutsBankGlass) &&
      !xr && projector.card && orbit===0 && globalThis.raxGlass!==false &&
      bankGlassVisible(projector,tileMesh,STAGE_HALF));
    if (tileView) {
      glassFrame = glassCrop(projector, true);
      glassDrawing = refreshBankGlass(qualityLevel, now-glassShown, tileSample, glassFrame);
    } else tileSample = null;
    if (glassDrawing) {
      if (!mirrorSurface) {
        mirrorSurface = host.replayTarget({ mirror: true });
        mirrorView = new Projector(mirrorSurface.scene);
        mirrorView.textures = key => textures.resolve(key);
      }
      const resident = mirrorSurface.beginFrame();
      tileResident = tileView && globalThis.raxResident !== false ? resident : null;
      if (!tileView) glassFrame = glassCrop(projector); // (🔲 the second drawing on the glass's part of the picture only: glass.mjs)
      glassCamera(mirrorView, projector, glassFrame, tileView, tileView ? bowlLevel(course.wash.age) : 0);
      if (roomSky) mirrorView.replaySky(roomSky);
    }
    waterSheet = undefined;
    // A breaker can cross the glass. Keep the close-up clear until we step back.
    if (ship && orbit < 1 && !xr?.mixed && !readingBank) {
      const mist = (x,y,z,size,roll,alpha)=>{
        const far=(x-eye.x)*f[0]+(y-eye.y)*f[1]+(z-eye.z)*f[2];
        const fade=clamp((far-.35)/1.45,0,1);
        if(alpha*fade>.03) smokeShown.push([far,mistCap(windSeconds,roll,1,1.8*alpha*fade),x,y,z,size,roll]);
      };
      // Below the coping the opaque bowl hides the entire open sea.
      // The breaker still overtops it, so always draw that pass.
      if (course.surge || eye.y>3.5 || eye.y<0 || Math.hypot(eye.x,eye.z)>13) {
        // Keep separate buffers and revisions across quality transitions.
        const slot = blueprint ? 1 : Math.min(3, qualityLevel < 2 ? 0 : qualityLevel);
        let oceanMesh = oceans[slot];
        if (!oceanMesh) {
          oceans[slot] = oceanMesh = oceanGrid(blueprint,qualityLevel);
          setSkin(oceanMesh.vertices,oceanMesh.skin);
        }
        const hz = !blueprint && qualityLevel >= 3 ? (qualityLevel === 4 ? 20 : 30) : 45;
        const frame=ridingFire ? windSeconds*hz : Math.floor(windSeconds*hz);
        if (oceanMesh.frame!==frame || oceanMesh.hz!==hz || oceanMesh.card!==projector.card) {
          oceanMesh.hz=hz;
          oceanMesh.frame=frame;
          oceanMesh.card=projector.card;
          oceanMesh.update(course,eye,projector.card);
          oceanMesh.revision = (oceanMesh.revision || 0) + 1;
        }
        // Reuse the grid and UVs between water samples.
        projector.ocean = oceanMesh;
        glassHold = tileView; // Open water is hidden behind the reflected bank.
        draw(oceanMesh.vertices,0,0,0,0,0,1,0,false);
        glassHold = false;
        if (!blueprint && projector.card) seaMist(course,mist);
      }
      if (!blueprint) drawMeteors(course,draw);
      const {age, cycle} = course.wash;
      const ink = poolInk(cycle)[1];
      if (!focusedBowl && pipeCycle !== cycle) {
        pipeCycle = cycle;
        dyePipe = model(mesh => paintDyePipe(mesh, ink, cycle));
      }
      if (!focusedBowl) draw(dyePipe);
      if (!blueprint && (focusedBowl || course.surge || incomingWave(course.wash).age < WASH_END)) {
        dryCycle = undefined;
        if (!focusedBowl && age >= FULL_AT && age <= SPRAY_END)
          draw(model(mesh => paintJet(mesh, age, ink, cycle)));
        // Reuse one sheet between eyes and high refresh frames.
        const frame = Math.floor(windSeconds*30)*2+Number(focusedBowl);
        if (frame !== washFrame || washShaded !== projector.card) {
          washFrame = frame;
          washShaded = projector.card;
          const dye = bowlDye.grid.size ? bowlDye : null;
          if (washShaded && focusedBowl && (bowlDye.painted || pipeCycle!==null)) {
            host.texture(DYE_LAYER,bowlDye.picture(null,true));
            pipeCycle=null;
          } else if (washShaded && !focusedBowl && !course.surge) host.texture(DYE_LAYER,bowlDye.picture(course.wash));
          washFire = waveFire(course);
          washMesh = model(mesh=>paintWash(mesh,course,washShaded,dye,waterMotion.wake), undefined, filmActors ? null : washKeep);
          // Deep water remains visible over bare stone in the software lens.
          if (!washShaded && age >= 8 && (focusedBowl || age < WASH_END))
            for (let i=3; i<washMesh.length; i+=6) washMesh[i]+=focusedBowl ? 12 : 6;
        }
        waterSheet = washMesh;
        if (projector.card) {
          spindrift(course,mist);
          washMist(course,mist);
        }
      } else {
        if (projector.card && dryCycle !== cycle && !blueprint) {
          host.texture(DYE_LAYER,bowlDye.picture(focusedBowl ? null : course.wash,focusedBowl));
          dryCycle = cycle;
        }
        washMesh = washFire = washFrame = null;
      }
    }
    if (!blueprint && cloudStage && today && orbit < 1 && !xr?.mixed) {
      const bed = cloudBed(eye,weather,windSeconds,today,skyStep);
      const fine = projector.fine;
      // These faces carry their own detail. Far edges dissolve into the same
      // directional air colour as the dome, independent of tower visibility.
      projector.fine = 1;
      projector.draw(bed.mesh,bed.x,0,bed.z);
      projector.fine = fine;
      if (glassDrawing) mirrorView.draw(bed.mesh, bed.x, 0, bed.z); // 🪞 (the clouds in the glass too)
      if (!xr) {
        const light = clamp((today.sun.y+.15)/.65,0,1);
        cloudWisps(eye,bed,windSeconds,(x,y,z,size,roll,alpha)=>{
          const far=(x-eye.x)*f[0]+(y-eye.y)*f[1]+(z-eye.z)*f[2];
          if(alpha>.03 && far>1) smokeShown.push([far,mistCap(windSeconds,roll,light,alpha),x,y,z,size*1.4,roll]);
        });
      }
    }
    filmActors = filmSample?.room;
    // 🪐 The planets hung over home, whole.
    if (hungNow.length && orbit < 1 && !ledges) {
      const wrapped = projector.bends;
      projector.bends = false;
      for (const m of hungNow) projector.draw(hungBall(m, lamp), m.x + (m.sx || 0), m.y + (m.sy || 0), m.z + (m.sz || 0), 0, 0, m.r);
      projector.bends = wrapped;
    }
    // 🩸 The floor's stains, as the room keeps them (the same for everyone there): each a blot of a few dark red patches, a hair over the floor, its shape its own.
    if (stains.length && !(practice ? paintedBowl : roomKey===STAGE && platformPaint)) {
      const key = `${roomKey}:${stains.length}:${stains.at(-1).join(',')}`;
      if (blackout && stainKey!==key) {
        stainModel=wetFloor(stains);
        stainKey=key;
      }
      if (stainKey !== key) {
        stainKey = key;
        // (One picture, not a heap of shapes: every stain is put down on a grid of quarter-metre squares over the floor, the darkest winning where they lie on one another, and the grid is drawn as runs of squares, a row at a time, one face each. A hundred and sixty stains were thirty-two hundred triangles turned every frame; so drawn they are a few hundred, however many there are, and never more than the grid holds.)
        const CELL = 0.25, N = Math.ceil((2 * half) / CELL), grid = new Uint8Array(N * N);
        stains.forEach(([x, z, size, shade], n) => {
          // 👣 (A mark is one square: a round's pock dark, a footprint pale. Blood lies over either.)
          if (shade === 4) return;
          if (shade >= 3) {
            const i = Math.floor((x + half) / CELL), j = Math.floor((z + half) / CELL);
            if (i >= 0 && i < N && j >= 0 && j < N) grid[j * N + i] = Math.max(grid[j * N + i], shade === 3 ? 2 : 1);
            return;
          }
          for (let k = 0; k < 5; k++) {
            const a = n * 2.399 + k * 1.2566, off = k ? size * 0.32 : 0, r = size * (k ? 0.22 + ((n * 7 + k * 13) % 10) * 0.016 : 0.42), cx = x + Math.cos(a) * off, cz = z + Math.sin(a) * off;
            const i0 = Math.max(0, Math.floor((cx - r + half) / CELL)), i1 = Math.min(N - 1, Math.floor((cx + r + half) / CELL));
            const j0 = Math.max(0, Math.floor((cz - r + half) / CELL)), j1 = Math.min(N - 1, Math.floor((cz + r + half) / CELL));
            for (let j = j0; j <= j1; j++) for (let i = i0; i <= i1; i++) {
              const dx = (i + 0.5) * CELL - half - cx, dz = (j + 0.5) * CELL - half - cz;
              // (A ragged edge: the rim is kept or dropped square by square, by the square's own place.)
              const d = Math.hypot(dx, dz) / r, rag = ((i * 73 + j * 151 + n * 31) % 10) / 10;
              if (d < 0.72 + rag * 0.34) grid[j * N + i] = Math.max(grid[j * N + i], 3 + (shade % 3));
            }
          }
        });
        stainModel = model(({ quad }) => {
          const inks = [0, paletteName === 'day' ? 0xa9afbd : 0x4b4f5e, 0x0d0e13, 0x7a0c14, 0x8f1119, 0x5e0810], y = 0.013; // (a footprint, a pock, and blood's three)
          const onRoof = roomKey===STAGE && PLAIN_ROOF;
          const ground = (x,z,offset=y) => [x, (onRoof ? bowlHeight(x,z,half) : 0)+offset, z];
          for (const [x, z, , shade, yaw = 0] of stains) {
            if (shade !== 4) continue;
            const angle = yaw * Math.PI / 180, c = Math.cos(angle), s = Math.sin(angle);
            const at = (u,v) => ground(x+u*c+v*s,z-u*s+v*c,.009);
            for (const [w, start, end] of [[0.043, -0.137, -0.085], [0.048, -0.065, -0.035],
              [0.054, 0.005, 0.034], [0.058, 0.05, 0.08], [0.047, 0.096, 0.12], [0.031, 0.126, 0.139]]) {
              quad(at(-w, start), at(-w, end), at(w, end), at(w, start), inks[1]);
            }
          }
          for (let j = 0; j < N; j++) for (let i = 0; i < N;) {
            const c = grid[j * N + i];
            if (!c) { i++; continue; }
            let end = i + 1;
            while (end < N && grid[j * N + end] === c) end++;
            const x0 = i * CELL - half, x1 = end * CELL - half, z0 = j * CELL - half, z1 = z0 + CELL;
            quad(ground(x0,z0),ground(x0,z1),ground(x1,z1),ground(x1,z0),inks[c]); // (wound as the floor is: seen from above)
            i = end;
          }
        });
      }
      filmActors = filmSample?.actors;
      draw(stainModel);
      filmActors = filmSample?.room;
    }
    // ✋ Everyone else's hands, where they are in the room (a giant's, over it, when their room is on a table).
    for (const far of farHands) {
      // 👻 Its head: a pale block with a dark visor across the front, turned the way it looks.
      if (far.head) { const [hx, hy, hz, hyaw, hpitch, hk] = far.head; projector.draw(ghostHead, hx, hy, hz, (hyaw * Math.PI) / 180, (-hpitch * Math.PI) / 180, hk); }
      const size = (far.hands[0]?.fingers[0][0]?.radius || 0.008) / 0.008, inks = handInks(far.hands, size);
      const line = (a, b, mesh) => { const dx = b.x - a.x, dy = b.y - a.y, dz = b.z - a.z, length = Math.hypot(dx, dy, dz); if (length > 0.001) projector.draw(mesh, a.x, a.y, a.z, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), length); };
      if (inks.bar) line(inks.bar[0], inks.bar[1], holdBar);
     for (const [n, hand] of far.hands.entries()) {
      // (Their joints are in the room's metres already; their thickness says how many times life size they stand.)
      drawTips(hand.fingers.map((chain) => chain.map((j) => ({ ...j, radius: 0.008 }))), eye, (j) => j, (hand.fingers[0][0]?.radius || 0.008) / 0.008);
      const edge = handOutline(hand.fingers);
      if (!edge) continue;
      for (let i = 0; i < edge.length; i++) {
        const a = edge[i], b = edge[(i + 1) % edge.length], dx = b.x - a.x, dy = b.y - a.y, dz = b.z - a.z, length = Math.hypot(dx, dy, dz);
        if (length > 0.001) projector.draw(inks.edges[n], a.x, a.y, a.z, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), length);
      }
     }
    }
    if (xr) {
      projector.bends = false;
      // ⌖ In a headset the crosshair is in the room: the same cyan corners and point as on a screen, hung two and a half metres out along the way the head looks (the way the hand points, with a thing in it), turned to the eye.
      if (gunEquipped) {
        const k = 1 / (xr.table?.scale || 1), f = me && xr.heldAt ? direction(me.yaw, me.pitch) : { x: xr.forward[0], y: xr.forward[1], z: xr.forward[2] };
        const at = { x: eye.x + f.x * 2.5 * k, y: eye.y + f.y * 2.5 * k, z: eye.z + f.z * 2.5 * k };
        projector.draw(xrReticle, at.x, at.y, at.z, Math.atan2(f.x, f.z), -Math.asin(Math.max(-1, Math.min(1, f.y))), k);
      }
      drawHands(xr, eye);
      // 🧱 Each plane the headset knows of the real room, as its outline where it stands (cut to hand-lengths: the line's thickness goes with a piece's length).
      for (const plane of xr.room?.outlines || []) {
        const k = 1 / (xr.table?.scale || 1), pts = plane.points;
        for (let i = 0; i < pts.length; i++) {
          const a = pts[i], b = pts[(i + 1) % pts.length], dx = b.x - a.x, dy = b.y - a.y, dz = b.z - a.z, length = Math.hypot(dx, dy, dz);
          const n = Math.max(1, Math.min(40, Math.ceil(length / 0.12)));
          for (let q = 0; q < n && length > 0.001; q++)
            projector.draw(handEdge, eye.x + (a.x + dx * q / n) * k, eye.y + (a.y + dy * q / n) * k, eye.z + (a.z + dz * q / n) * k, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), (length / n) * k);
        }
      }
      if (equipped) drawSlate(xr, eye, [
        ...(self?.handle ? [[`@${self.handle}`, seat >= 0 ? seatColor(seat) : 0xd0d4e0]] : []),
        ...(roomName ? [[String(roomName).slice(0, 18), 0xd0d4e0]] : []),
        ...(Number.isFinite(deaths) ? [[`lifetime deaths ${Math.round(deaths)}`, 0xe6e6ee]] : []),
        ...(Number.isFinite(braincells) ? [[`cells ${compactCount.format(Math.round(braincells)).toLowerCase()}`, 0xd7a6ff]] : []),
        // 🧱 (The probe: what the headset tells of the real room. immersive.mjs roomPlanes.)
        ...(xr.room ? [[!xr.room.known ? (xr.room.asked ? 'planes: none given' : 'planes: not offered') : `planes ${xr.room.count}`, 0x51e3ee],
          ...Object.entries(xr.room.labels).slice(0, 5).map(([label, n]) => [`${label} ${n}`.slice(0, 18), label === 'screen' ? 0xffe066 : 0x8b90a0])] : []),
        ...(connection?.label ? [[String(connection.label).toLowerCase(), 0x3fb950]] : []),
        ...(Number.isFinite(xr.handsSent) ? [[`hands out ${xr.handsSent}`, 0x8b90a0]] : []),
        [`poke: ${xr.nextView || (xr.table ? 'full size' : 'on a table')}`, 0xffe066],
      ]);
      projector.bends = true;
    }
    focusedPickup=false;
    ringPickup=(id,drawShape)=>{
      const active=!!(lensNow && projector.marks);
      projector.ringed=active;
      drawShape();
      projector.ringed=false;
      if(active) {
        focusedPickup ||= focusObject?.id===id;
        lensNow.ring=[...rgb(focusedPickup ? 0x00ffff : Math.floor(now/350)%2 ? 0xffe8a1 : 0xffcd60),1];
      }
    };
    if (!ship && under && !ledges) {
      const riders = basement ? players.slice() : beyond.filter(p => p.boat).map(p => ({ ...p, x: p.x - (skyline?.dx || 0), z: p.z - (skyline?.dz || 0) }));
      if (basement && me && seat >= 0) riders[seat] = me;
      const plaza = skyline || { dx: 0, dy: ground, dz: 0 };
      drawPool(draw, eye, { ...plaza, dy: plaza.dy - DEPTH }, riders, now, basement ? (boat,render)=>{
        ringPickup(boat.id,render);
        if(!(lensNow && projector.marks)) draw(rideOutline('rowboat',focusObject?.id===boat.id?2:0),
          plaza.dx+boat.x,plaza.dy-DEPTH+POOL.level+.035,plaza.dz+boat.z);
        codeTags.push({...boat,y:boat.y+.17,weapon:true,compact:true});
      } : null);
    }
    // 📼 (What the room is made of is kept while a tape is to be drawn on the wrist this frame: the tape is of this room.)
    roomParts.length = 0;
    keepWorld = roomKey !== GIB_ROOM && seat>=0 && me?.alive && !me.midlife && !xr && !camera && !replaying && !blueprint && !orbit;
    roomRec = deathScenery?.parts || (keepWorld || (wristShown?.live && !wristShown.live.scenery && (wristFaces.get('me')?.cols || 0) >= TAPE_COLS) ? roomParts : null);
    if (roomKey === GIB_ROOM) {
      const display = gibShop && me?.alive && seat >= 0 && W>1 && H>1
        ? gib.hall(seat,me.life,roomKey,gib.frame?.kind,self?.seat===seat ? self : members.find(m=>m.seat===seat))
        : null;
      drawShop(projector,me ?? eye,display,marquee,now,reducedMotion?.matches,projectFilm);
      const shop = showShop(display);
      if (shop) hudPack.claim('gib-item',shop.region);
    }
    else if (realPlace) { for (const key of realPlace.keys) textures.hint(key, 0); draw(realPlace.model); } // (its pictures are the ground under the eye: always at their sharpest)
    else if (basement) draw(cellar);
    else if (ledges) draw(ledgesFor(ledges));
    else if (tower?.here?.number > 0) draw(tower.here.roof ? towerParts().deck : towerParts().floor); // a floor of the tower: no walls, the world outside (on the roof no ceiling either)
    else if (park?.neighbours) {
      draw(groundFor('here', park.neighbours, park.plaza, field));
      if (park.plaza && !park.one) draw(cellar, 0, -DEPTH, 0); // (🏠 one room: no stair, nothing under the floor)
      // Both rooms draw the fence on their common boundary.
      if (orbit < 1 && seam?.shown) drawSeams(park.neighbours, 0, 0, 0, SEAM.rest, null, seam.crossingFrom);
    }
    else if (half === WORLD && scheme) draw(arena);
    else {
      // A room made by name stands in the open, on a platform; a game's arena has its walls.
      // (Behind the prompt's curtain the room is a small thing in a corner: only the roof is drawn there. The tower under it and the street, four hundred metres of them, ran out over the whole prompt.)
      const bowl = roomKey===STAGE && !scheme && PLAIN_ROOF;
      const kind = `${half}:${focusedBowl ? 'focused-bowl' : bowl ? 'bowl' : scheme ? 'walled' : 'open'}:${orbit > 0.02 ? 'roof' : 'tower'}`;
      const cliff = roomKey === DIVE_ROOM && !scheme; // 🤿 (the cliff is its own ground: no block, no tower under it, no city)
      const jungle = roomKey === JUNGLE_ROOM && !scheme; // 🌴 (and so is the clearing)
      const fungus = roomKey === FUNGUS_ROOM && !scheme; // ✏️ (and the drawing's floor)
      if (yard) {
        if (blackout) {
          pumpMeshes??=pumpHouse(yard);
          for (const mesh of pumpMeshes) draw(mesh,0,0,0,0,0,1,0,false);
        } else draw(fieldMesh(yard));
        if (yard.key === FOUNDRY.key) draw(foundryBed(trampoline),0,0,0,0,0,1,0,false);
      } else if (cliff) draw(lensNow?.poolEye ? (diveBasin ||= model(mesh => paintDive(mesh, false))) : (diveCliff ||= model(paintDive)));
      else if (fungus) draw(fungusGround ||= model(paintFungusRoom));
      else if (jungle) {
        draw(jungleGround ||= model(paintJungle));
        draw(jungleRun?.opened ? (holeOpen ||= model(paintHole(true))) : (holeShut ||= model(paintHole(false))));
        const openedFor = jungleRun?.opened ? (waveTick - jungleRun.opened) / HZ : 0;
        (trailArt ||= jungleArt()).trail(draw, jungleRun, eye, worldTime, openedFor, !!reducedMotion?.matches, volumes);
      }
      else {
        // ✂️ With boxes cut out of it (cuts.mjs), the room is built again without them, once for each set of cuts.
        const cutKind = cuts?.length ? `${kind}:cut:${cutKey(cuts)}` : kind;
        const arenaFor = (key, bevel) => {
          if (!arenas.has(key)) arenas.set(key, buildArena(PALETTES[paletteName], half, !!scheme,
            !(orbit > 0.02), bowl, cuts, false, { bevel, focusedBowl }));
          return arenas.get(key);
        };
        const floor = arenaFor(cutKind, true);
        tileWall = (tileView || bowl) ? floor : null;
        tileBackdrop = tileView && glassDrawing ? arenaFor(cutKind + ':glass', false) : null;
        if (remoteVisible && !chase && (rcId!==race.mine.id || race.focus>0 || now-rcAt>=65)) {
          if (!rcSurface) {
            rcSurface=host.replayTarget();
            rcCamera=new Projector(rcSurface.scene);
            rcCamera.textures=projector.textures;
            rcCamera.marks=true;
          }
          rcDrawing=true;
          rcId=race.mine.id;
          rcAt=now;
          rcSurface.scene.beginFrame();
          const t=race.focus;
          rcLens=rcCamera.replayCamera({...race.shot,look:{dof:0,bend:0}},16/9+(aspect-16/9)*t,1.2,backend!=='canvas2d');
          rcCamera.replaySky(roomSky);
        }
        if (race && !docked) rcView.drawFleet(draw,race,course,players,now,seat,third,!!reducedMotion?.matches);
        draw(floor);
        rimCasts = casting && bowl && half === STAGE_HALF;
        if (bowl && ship && focusedBowl) drawPole(draw,eye,course,windSeconds,!!reducedMotion?.matches,weather,players,me,seat);
        if (bowl && BARE_STAGE && !focusedBowl) drawChimes(draw, chimes, reducedMotion?.matches, eye, windSeconds);
        if (bowl && BARE_STAGE) {
          // Nudge the stone along the slope normal. Reduced motion gives it a fixed offset.
          if (readyStone !== nudgeFor) { nudgeFor = readyStone; nudgeAt = now; }
          const nudged = name => {
            const {normal,edge} = stoneFrames.get(name);
            const d = readyStone !== name ? 0 : reducedMotion?.matches ? .014 : .012 + .008 * Math.sin(now / 260) + .035 * Math.exp(-(now - nudgeAt) / 200);
            if (!bowlScheme && projector.card) draw(edge,normal.x*d,normal.y*d,normal.z*d);
            if (!d) return draw;
            return (mesh, x = 0, y = 0, z = 0, ...rest) => draw(mesh, x + normal.x * d, y + normal.y * d, z + normal.z * d, ...rest);
          };
          // 🌃 After sunset a stone that can be pressed wears its LED sign (neon.mjs), moved as the stone moves.
          const lit = name => neon.set(nudged(name), projector.card ? glowLight : 0, now, !!reducedMotion?.matches, volumes, eye);
          for (const stone of travelStones) stone.draw(lit(stone.id),readyStone===stone.id);
          if (hatchesOpen) {
            drawHatches(draw,waveTick-headsRound.start,reducedMotion?.matches,volumes);
            drawJungleStone(draw,false,false,false);
          } else if (!focusedBowl) {
            drawCovers(lit('soccer'), soccer, raxball, stoneEnabled(bowlScheme, 'soccer'));
            if (loanSite) drawHatches(draw,loanAge,reducedMotion?.matches,volumes,loanSite,launcherBay && drawRocketStone.slide);
            if (loanSite!==FLOWER_BUTTON) drawFlowerStone(lit('flower'), flower, worldTime, stoneEnabled(bowlScheme, 'flower'));
            drawHeadsStone(lit('flying-heads'), stoneEnabled(bowlScheme, 'flying-heads'),
              readyStone === 'flying-heads', bowlScheme === 'flying-heads');
            drawRack(lit('saber'),duel,stoneEnabled(bowlScheme, 'saber'));
            if (!launcherBay) drawRocketStone(lit('rocket'),duel,stoneEnabled(bowlScheme,'rocket'),readyStone==='rocket');
            { // 🚪 The palm stone, and the stones of the bank parted round it while the door is open (jungle-door.mjs).
              const tick = worldTime * HZ, gap = doorGap(jungleDoor, tick, jungleDoorOpened);
              if (gap > 0) {
                draw(wallDoorway ||= doorway());
                wallLeaves ||= [doorLeaf(flagstoneMaterial, -1), doorLeaf(flagstoneMaterial, 1)];
                for (const side of [-1, 1]) { const at = leafSlide(side, gap); draw(wallLeaves[side < 0 ? 0 : 1], at.x, 0, at.z); }
              } else drawJungleStone(lit('jungle'), true, readyStone === 'jungle', doorOpen(jungleDoor, tick));
            }
            drawDrawingStone(lit('drawing'), readyStone === 'drawing', false); // ✏️ (the picture stone: fungus-stone.mjs)
            const fireRun=obby?.song==='fire', available=stoneEnabled(bowlScheme,'obby');
            const inactive=fireRun ? drawObby : drawCampfire;
            inactive(lit(fireRun ? 'obby' : 'campfire'),null,obbyTick,false,null,null,null,null,null,available);
            padInk=(fireRun ? drawCampfire : drawObby)(lit(fireRun ? 'campfire' : 'obby'), obby, obbyTick, reducedMotion?.matches,
              projector.card || backend==='canvas2d' ? obbyLights : null, padSpeakers,
              !xr && obby ? (x,y,z,radius,level)=>{
                // Only the down-firing cone moves the air. Keep the pen still
                // in a climber's view, especially when holding a chord.
                if (eye.y>=y) return;
                const at=projector.project(x,y-.59,z,.12);
                if (!at || Math.abs(at.x)>1.45 || Math.abs(at.y)>1.45) return;
                const reach=Math.min(1.12,1.13*radius/at.depth);
                const push=.64*level*Math.min(1,7/at.depth);
                if (push>.04) warbleSeen.push([at.x,at.y,reach,push]);
              } : null, items?.find(it=>it.loot==='obby' && it.popAt!=null)?.popAt, volumes, available,
              !replaying && nextFirePad(obby,seat,me)?.n);
          }
        }
        if (tileView) projector.draw(tileMesh,0,0,0,0,0,1,0);
        // 🚧 A cut the room is warned of stands cordoned off, its bars blinking, faster in its last three seconds; when its tick comes what was in it falls away.
        for (const c of cutsComing || []) {
          if (!cordons.has(c.id)) cordons.set(c.id, model((mesh) => drawCordon(mesh, c)));
          if (Math.floor(now / 180) % 2 || Math.floor(now / 500) % 2) draw(cordons.get(c.id));
        }
        // 🧱 A box on its way stands as a pale frame; put in, it is drawn solid (less any cut through it).
        for (const c of addsComing || []) {
          if (!cordons.has(c.id)) cordons.set(c.id, model((mesh) => drawCordon(mesh, c, [0xf4f6fa, 0x7fd6ff])));
          if (Math.floor(now / 180) % 2 || Math.floor(now / 500) % 2) draw(cordons.get(c.id));
        }
        for (const c of adds || []) {
          const k = `${c.id}:${cuts?.length ? cutKey(cuts) : ''}`;
          if (!addModels.has(k)) { cordons.delete(c.id); addModels.set(k, model((mesh) => drawAdd(cuts?.length ? cutMesh(mesh, cuts) : mesh, c))); }
          draw(addModels.get(k));
        }
        for (const c of cuts || []) if (cordons.has(c.id)) { cordons.delete(c.id); cutFalls.set(c.id, { made: buildArena(PALETTES[paletteName], half, !!scheme, !(orbit > 0.02), bowl, [c], true, {focusedBowl}), at: now }); }
        for (const [id, fall] of cutFalls) {
          const t = (now - fall.at) / 1000;
          if (t > 4) cutFalls.delete(id); else draw(fall.made, 0, -6 * t * t, 0);
        }
      }
      // 🪞 The glass itself, out of its own drawing: its rim; and its faces, as glass where it has that drawing this frame, silvered grey where not.
      if (glassHere) {
        codeTags.push({ ...bowlMirror, y: GLASS.h, compact: true, label: [['$' + bowlMirror.code, 0xc6efff, 0x849aaa]] });
        const g = glassMeshes();
        glassHold = true;
        draw(g.rim, GLASS.x, 0, GLASS.z, GLASS.yaw);
        if (glassBroken) draw(glassTeeth(), GLASS.x, 0, GLASS.z, GLASS.yaw); // 🦷 (broken: the rim stands empty but for its teeth, and the court is seen through it)
        else if (!glassDrawing) draw(g.plain, GLASS.x, 0, GLASS.z, GLASS.yaw);
        glassHold = false;
        if (glassDrawing) projector.draw(g.live, GLASS.x, 0, GLASS.z, GLASS.yaw);
        // ✨ Its glass on the court, as one mesh, each shard lit as the small mirror it is.
        const dt = Math.min(0.05, Math.max(0, (now - glassShardsAt) / 1000)); glassShardsAt = now;
        stepShards(glassShards, dt, (x, z) => bowlHeight(x, z, STAGE_HALF));
        if (glassShards.length) draw(shardMesh(glassShards, { eye, horizon: sky, zenith: rgb(today?.zenith ?? PALETTES[paletteName].sky), sun: sunNow }), 0, 0, 0, 0, 0, 1, 0, false);
      } else if (glassShards.length) glassShards = [];
      // Landmarks use the same offsets as bodies seen from the other partitions.
      if (!scheme && !(orbit > 0.02)) {
        const far = (W, bowl) => { const k = `${W}:${bowl ? 'bowl' : 'open'}:tower`; if (!arenas.has(k)) arenas.set(k, buildArena(PALETTES[paletteName], W, false, true, bowl)); if (bowl && BARE_STAGE) return [arenas.get(k)]; /* (🪨 the bare roof is a disc in the clouds: no tower under it) */ const c = `${W}:${paletteName}:shaftFar`; if (!arenas.has(c)) arenas.set(c, buildCity(PALETTES[paletteName], W, 'shaftFar')); return [arenas.get(k), arenas.get(c)]; };
        const here = latticeCentre(roomKey, STAGE);
        if (here) for (const part of PARTITIONS) {
          if (part.key === roomKey || part.key === GIB_ROOM) continue;
          const m = sightOffset(here, latticeCentre(part.key, STAGE), HORIZON);
          if (!m) continue;
          const distant = battlefield(part.key);
          if (distant) { draw(fieldMesh(distant,true),m.x,m.y,m.z); continue; }
          if (part.key === DIVE_ROOM) { draw(diveCliff ||= model(paintDive), m.x, m.y, m.z); continue; }
          if (part.key === FUNGUS_ROOM) { draw(fungusGround ||= model(paintFungusRoom), m.x, m.y, m.z); continue; }
          for (const made of far(WORLD, false)) draw(made, m.x, m.y, m.z);
        }
        const home = roomKey !== STAGE && sightOffset(here, latticeCentre(STAGE, STAGE), HORIZON);
        if (home) {
          for (const made of far(STAGE_HALF, PLAIN_ROOF)) draw(made, home.x, home.y, home.z);
        }
      }
      // 🏙️ Round a roof, when the room is not the small thing behind the prompt: the city, a shape at a time. The shaft under the roof is not drawn at all while the eye is over the roof (it cannot be seen from there: only from the fire escape, in the air beside it, or from the street).
      const city = (part) => { const k = `${half}:${paletteName}:${part}`; if (!arenas.has(k)) arenas.set(k, buildCity(PALETTES[paletteName], half, part)); return arenas.get(k); };
      // 🪨 (The bare roof is a disc in the clouds and nothing more: no tower under it, no lab, no street. 2026-12-05, @jeffrey: "lots of space under building too … still detritus like leftover from the skyscraper".)
      const bareDisc = (roomKey === STAGE && BARE_STAGE) || cliff || jungle || fungus || yard;
      if (!bareDisc && roof && orbit > 0.02 && (Math.abs(eye.x) > half || Math.abs(eye.z) > half)) draw(city('shaftFar'));
      if (!bareDisc && !scheme && !(orbit > 0.02)) {
        const over = (eye.y > 0.05 && (PLAIN_ROOF && half === STAGE_HALF ? Math.hypot(eye.x, eye.z) < half + 0.5 : Math.abs(eye.x) < half + 0.5 && Math.abs(eye.z) < half + 0.5)) || inOffice(eye, half); // (nor from inside the office, whose floor is over it)
        if (!over) {
          const far = Math.hypot(eye.x, eye.z) > 70;
          draw(city(far ? 'shaftFar' : 'shaft'));
          if (!far) drawWindowFigures(eye, me, half);
        }
        if (!cloudStage) draw(city('street'));
        if (!PLAIN_ROOF) draw(city('clock'));
        if (LAB_OPEN && PLAIN_ROOF && half === STAGE_HALF && (eye.y < 0 || Math.hypot(eye.x, eye.z) > half - 3)) draw(city('lab')); // 🤖 (only where it can be seen: under the roof's level, or near enough its edge to see the apron and the stair past it)
        if (!PLAIN_ROOF) { draw(city('board')); draw(city('annex')); }
        // 🛗 The lift, where the clock has it: its pad, four posts and a lid, and on its far side a screen that says which way it goes next and in how many seconds.
        if (!PLAIN_ROOF) {
          const A = annexOf(half), L = A.lift, at = liftAt(Date.now(), half), cx = (L.x0 + L.x1) / 2, cz = (L.z0 + L.z1) / 2;
          draw(liftCar(L.x1 - L.x0, L.z1 - L.z0), cx, at.y, cz);
          const said = at.part === 'low' ? `up in ${Math.ceil(at.left)}` : at.part === 'high' ? `down in ${Math.ceil(at.left)}` : at.part === 'up' ? 'going up' : 'going down';
          draw(labelModel(said), L.x1 - 0.16, at.y + 1.75, cz, Math.PI / 2, 0, 2.2);
          draw(labelModel(at.part === 'low' || at.part === 'down' ? 'hall' : 'roof'), L.x1 - 0.16, at.y + 1.3, cz, Math.PI / 2, 0, 2.2);
        }
      }
    }
    };
    drawWorld2();
    const drawWorld3 = () => {
    if (deathScenery) { deathScenery.sky = sky.slice(); deathScenery.dome = roomSky; deathScenery = null; }
    // Keep the point of entry while the swimmer drifts under the surface.
    const sameLife=keepWorld && gibWorld?.seat===seat && gibWorld.room===roomKey && gibWorld.life===me.life;
    const splash=keepWorld && course && me.seaTicks ? (sameLife && gibWorld.splash) || {x:me.x,z:me.z} : null;
    gibWorld=keepWorld ? {parts:roomRec,sky,dome:roomSky,course,time:windSeconds,half,splash,
      frames:sameLife ? gibWorld.frames : [],
      weather:weather && {rain:weather.rain,snow:weather.snow,wind:weather.wind,from:weather.from},
      look:{lit:LIT,bend:projector.lens,daylight,darkOutline,grain:lensNow?.grain,chroma:lensNow?.chroma,
        calmSea:ship,qualityLevel},
      light:{lamp,power:!lamp ? .8 : lamp===sunNow ? 1 : .5,zenith:today ? rgb(today.zenith) : sky.slice(0,3),
        lights,midnight:today?.midnight || 0,focusedBowl,
        court:courtLight && {heat:courtLight.heat,score:courtLight.score},
        rocket:courtLight?.rocket && {kind:'rocket',startedAt:duel.startedAt,door:rocketDoorTick(items),
          result:duel.result && {endedAt:duel.result.endedAt}}},
      slab:scheme?null:slabOf(half),room:roomKey,life:me.life,seat} : null;
    if (filmSample) {
      if (gibWorld) gibFrame=gibSample(gibWorld.frames,trainingTick,me);
      else if (depth && impactRecord && !impactRecord.drawn)
        gibFrame=gibSample(impactRecord.world.frames,trainingTick,me,impactRecord.event);
    }
    roomRec = null;
    // 🪞 The floor's live reflection drew the whole world a second time (~46 fps where it was ~58 without, 2026-12-04, @jeffrey: "can we get the fps to 60 … maybe we should simplify the floor underneath"): off; the floor keeps its gloss of the sky. ?mirror (or raxMirror = true) brings it back.
    const mirrorVisible = !blueprint && !glassDrawing && !tileView && (globalThis.raxMirror ?? LIVE_MIRROR) && roof && !scheme && half === STAGE_HALF && !xr && projector.card &&
      backend !== 'canvas2d' && eye.y > 0 && eye.y < 75 && Math.hypot(eye.x, eye.z) < half + 45;
    // Only the marble bowl samples BANK_LAYER. Flagstones have their own glass pass.
    bankDrawing = !BARE_STAGE && !blueprint && globalThis.raxBank !== false && (mirrorVisible || (backend === 'canvas2d' && roof && !scheme && !xr && half === STAGE_HALF &&
      eye.y > 0 && eye.y < 75 && Math.hypot(eye.x,eye.z)<half+45));
    if (bankDrawing) bankReflection ??= new BankReflection(undefined,textures.picture);
    if (!mirrorVisible) mirrorReady = false;
    // Feed posed meshes directly while their animation buffers are current.
    // The terrain was already drawn above, so it cannot reflect itself.
    mirrorDrawing = mirrorVisible;
    if (mirrorDrawing) {
      if (!mirrorSurface) {
        mirrorSurface = host.replayTarget({mirror:true});
        mirrorView = new Projector(mirrorSurface.scene);
        mirrorView.textures = key => textures.resolve(key);
      }
      mirrorSurface.beginFrame();
      mirrorCamera(mirrorView, projector);
      mirrorView.replaySky(roomSky);
    }
    if (!blueprint && raisedDecks && !xr && now-deckAt>=(ff1Player || backend==='canvas2d'?95:48)) {
      deckReceiver=nextDeckReflection(wavePlatforms(wave,waveElapsed),projector,deckStamps,now);
      if (deckReceiver) {
        if (!deckSurface) {
          deckSurface=host.replayTarget();
          deckView=new Projector(deckSurface.scene);
          deckView.textures=key=>textures.resolve(key);
        }
        deckSurface.scene.beginFrame();
        mirrorCamera(deckView,projector,deckReceiver.yMax);
        deckView.replaySky(roomSky);
      }
    } else if (!raisedDecks) {
      if (deckStamps.length) { deckStamps.length=0; deckRows.fill(0);stoneBoards=null; }
    }
    for (const m of staged) {
      const far = Math.hypot(m.x - eye.x, (m.y || 0) - eye.y, m.z - eye.z);
      for (const key of m.textures || []) textures.hint(key, far);
      draw(m.model, m.x, m.y || 0, m.z, m.yaw || 0, m.pitch || 0, m.scale || 1, m.roll || 0);
    }
    filmActors = filmSample?.actors;
    ballCasters.length = 0;
    ballDt = ballSeen === null ? 0 : Math.min(0.1, (now - ballSeen) / 1000);
    ballSeen = now;
    matchInk = raxball && (lensNow || backend === 'canvas2d') && !daylight && !xr;
    headInkOn = hatchesOpen && !bare && !daylight && !xr && (lensNow || backend==='canvas2d');
    if ((matchInk || headInkOn) && lensNow && !bare) lensNow.ring ??= [0,1,1,1];
    };
    drawWorld3();
    let matchBallMesh;
    function drawBall(ball) {
      const {id,x,y,z} = ball;
      if (!ballRoll.has(id)) ballRoll.set(id,rollingBall(ballFor()));
      const day = Math.min(1, Math.max(0, (sunNow?.y ?? 1) * 2 + 0.15));
      const skin = ball.panels?.painting ? printedBall : ballFor();
      const mesh = ballRoll.get(id)(ball,ballDt,eye,lamp,day,skin);
      if (raxball && ball===balls[0]) matchBallMesh=mesh;
      const recorded = filmActors ? mesh.slice() : mesh;
      if (filmActors) setSkin(recorded,skinOf(mesh));
      projector.ringed = matchInk && raxball.ball === ball ? 'ball' : false;
      draw(mesh,x,y,z,0,0,1,0,false,recorded);
      projector.ringed = false;
      if (casting && Math.hypot(x-eye.x, z-eye.z) < shadowReach * zoom) ballCasters.push(x, y, z);
    }
    const drawWorld4 = () => {
    if (courtyard) {
      const x = courtyard.dx + DISPENSER.x, z = courtyard.dz + DISPENSER.z;
      draw(dispenserModel, x, courtyard.dy, z);
      drawBall({id:'display',x,y:courtyard.dy + DISPENSER.height + BALL.r,z});
    }
    for (const ball of balls) {
      if (ball.panels?.painting) {
        const {code} = ball.panels.painting;
        const printKey = keyOf('#'+code+':256');
        const key = textures.resolve(printKey)>=0 ? printKey : keyOf('fn:ball-'+code+':12');
        if (key!==surfaceKey) {
          surfaceKey = key;
          printedBall = raxBall(rubberKey,key);
        }
        textures.resolve(key); // warm the swatch during the serve countdown
      }
      if (ball.panels && !['pop','play','drop'].includes(ball.panels.phase)) {
        ballRoll.delete(ball.id);
        continue;
      }
      drawBall(ball);
    }
    if (raxball) {
      const burst = ballEffects.burstMesh(raxball, players, projector);
      if (burst?.length) draw(burst,0,0,0,0,0,1,0,false);
    }
    filmActors = filmSample?.room;
    if (tower && !ledges) {
      draw(carFor(tower), 0, tower.lift || 0, 0);
      // (The screen that hung over the door inside is gone: the pad on the back wall is the one thing in the car that tells and is told.)
      // 🚪 The doors answer whoever is near: the car's stay shut while it
      // runs, the lobby's entrance opens from either side.
      const bodies = [me, ...players].filter(Boolean), dtDoor = Math.min(0.1, (now - doorTime) / 1000);
      doorTime = now;
      const near = (x, z, reach) => bodies.some((b) => Math.hypot(b.x - x, b.z - z) < reach);
      const ease = (name, open) => (doorAt[name] += ((open ? 1 : 0) - doorAt[name]) * (1 - Math.exp(-dtDoor * 7)));
      const carDoor = CAR_Z - CAR - CAR_WALL / 2 + 0.16;
      const c = ease('car', !ride?.moving && !tower.lift && near(0, carDoor, 3.2));
      const carLeaf = leafFor(CAR, 2.18);
      for (const side of [-1, 1]) draw(carLeaf, side * (CAR / 2 + c * (CAR - 0.1)), tower.lift || 0, carDoor);
      if (tower.here && !tower.here.number) {
        const e = ease('entrance', near(0, LOBBY_FRONT, 3.4));
        const leaf = leafFor(DOOR, DOOR_HEIGHT);
        for (const side of [-1, 1]) draw(leaf, side * (DOOR / 2 + e * (DOOR - 0.12)), 0, LOBBY_FRONT + 0.14);
      }
    }
    // Bring in building detail as the flight comes down from the globe.
    if (!ship && skyline && !ledges) {
      // (Who is seen on the tower from here, and what is built on its floors, as feet in the tower's own metres.)
      const feet = [];
      for (const b of beyond) feet.push({ x: b.x - skyline.dx, y: b.y - CFG.eyeHeight - skyline.dy, z: b.z - skyline.dz }); // (a body's y is its eye)
      for (const b of around) if (b.floor) feet.push({ x: 0, y: (b.dy || 0) - skyline.dy, z: 0 });
      drawTower(skyline.top, skyline.dx, skyline.dy, skyline.dz, eye.y, zoom, standsOn(feet), tower && !ledges ? tower.lift || 0 : null);
      draw(lobbyFor(), skyline.dx, skyline.dy, skyline.dz);
      // The land the tower stands on, seen from the plaza and from every floor:
      // fields to the horizon, and a lawn wherever a block around the plaza is
      // not open yet.
      // The grounds too stand wherever they are seen from, so the pool and
      // its beds do not appear only on stepping into the block before them.
      {
        const t = towerParts();
        const shown = (dx, dz) => (dx === 0 && dz === 0 && !skyline.dy) || around.some((b) => !b.sceneryOnly && b.dx === dx && b.dz === dz);
        projector.halvings = 13; // (its far squares are kilometres across: halved until they lie round the ball)
        // (From inside, the grass is not drawn: the bubble's skin is the land there. On the card it is seen through, and so drawn last: at the frame's end.)
        if (!under) draw(t.land, skyline.dx, skyline.dy, skyline.dz);
        else if (!projector.card) draw(t.dome, skyline.dx, skyline.dy, skyline.dz);
        projector.halvings = 0;
        for (let i = -1; i <= 1; i++)
          for (let j = -1; j <= 1; j++)
            if (!shown(skyline.dx + i * 16, skyline.dz + j * 16))
              draw(t.lawn, skyline.dx + i * 16, skyline.dy, skyline.dz + j * 16);
        for (const [i, j] of GROUNDS) {
          const dx = skyline.dx + i * 16, dz = skyline.dz + j * 16;
          if (!shown(dx, dz)) draw(groundFor(`grounds ${i} ${j}`, { east: 1, west: 1, north: 1, south: 1 }, false, { i, j }), dx, skyline.dy, dz);
        }
      }
    }
    for (const b of around) {
      if (b.sceneryOnly) continue;
      const by = b.dy || 0; // a block seen from up the tower lies below
      if (b.plaza && !basement) draw(cellar, b.dx, by - DEPTH, b.dz);
      if (!b.floor) draw(groundFor(b.id, b.neighbours, b.plaza, groundsOf(b.id)), b.dx, by, b.dz); // (a floor of the tower has its own slab)
      const painted = tilesFor(b.id, b.tiles);
      if (painted) draw(painted, b.dx, by, b.dz);
      // The seams between the blocks around, on their lines; the ones that
      // face this block are its own, drawn above.
      if (!by && orbit < 1 && seam?.shown) drawSeams(b.neighbours, b.dx, 0, b.dz, SEAM.far, (sx, sz) => b.dx + sx * SPAN === 0 && b.dz + sz * SPAN === 0);
    }
    for (const id of grounds.keys())
      if (id !== 'here' && !id.startsWith('grounds ') && !around.some((b) => b.id === id)) {
        grounds.delete(id); tileSets.delete(id);
      }
    };
    drawWorld4();
    const drawItem = itemRenderer(draw, casting ? playerCasters : null, eye, zoom, shadowReach);
    const itemTurn = (i,p) => i === seat && seat >= 0 && !third && !camera && !orbit ? eyeFlip : playerTurn(p);
    const drawThings1 = () => {
    section(1);
    // A thing standing on the ground, drawn where its block stands.
    scenery = inspectScenery ? { objects: [], screens: [], panels: [] } : null;
    stand = (object, ox, oz, oy = 0, drawModel = draw) => {
      oy += object.y || 0; // 🤖 (a build on a lab bay stands on the lab's floor)
      const distance = Math.hypot(ox + object.x - eye.x, oy - eye.y, oz + object.z - eye.z) / zoom;
      // Grow the distant silhouette within the detailed model before retiring
      // the details. Both tiers are available well before a block handoff.
      const proxyScale = object.coarse ? 1 : objectProxyScale(distance, qualityLevel);
      if (scenery) scenery.objects.push({ id: object.id, x: ox + object.x, y: oy, z: oz + object.z, proxyScale });
      if (proxyScale > 0) {
        const shape = object.geometry;
        let proxy = distantModels.get(shape);
        if (!proxy) {
          proxy = model(({ box }) => {
            for (const b of distantBoxes(shape)) box(b.x, b.y, b.z, b.w, b.h, b.d, b.color, INK, PAPER);
          });
          distantModels.set(shape, proxy);
        }
        drawModel(proxy, ox + object.x, oy, oz + object.z, 0, 0, proxyScale);
        if (proxyScale === 1) return;
      }
      if (object.geometry.format === OBJECT_FORMAT) {
        const mesh = filmSource(object.geometry, distance < 22 ? worldTime : Math.floor(worldTime * 12) / 12);
        if (drawModel === drawItem && object.geometry.animated) {
          drawItem(mesh, ox + object.x, oy, oz + object.z, 0, 0, 1, 0, {animated: true});
        } else drawModel(mesh, ox + object.x, oy, oz + object.z);
        if (distance < 22) drawHair(object.geometry, ox + object.x, oy, oz + object.z);
        return;
      }
      let cached = objectModels.get(object.geometry);
      if (!cached) {
        cached = {
          parts: object.geometry.boxes.map((b) =>
            model(({ box }) =>
              box(0, 0, 0, b.w, b.h, b.d, b.color, INK, PAPER),
            ),
          ),
          model: model(({ box }) => {
            for (const b of object.geometry.boxes)
              box(b.x, b.y, b.z, b.w, b.h, b.d, b.color, INK, PAPER);
          }),
        };
        objectModels.set(object.geometry, cached);
      }
      if (object.geometry.motion) {
        const pose = poseObject(object, worldTime);
        pose.geometry.boxes.forEach((b, i) =>
          drawModel(
            cached.parts[i],
            ox + pose.x + b.x,
            oy + (pose.y || 0) + b.y,
            oz + pose.z + b.z,
            0,
            0,
            1,
            b.roll || 0,
          ),
        );
      } else drawModel(cached.model, ox + object.x, oy, oz + object.z);
    };
    if (nadeArcDots && !bare) for (const point of nadeArcDots) {
      draw(shotMesh(tracer), point.x, point.y, point.z, 0, 0, .6, 0, false);
    }
    faceYaw = Math.atan2(-projector.forward[0], -projector.forward[2]), facePitch = Math.asin(Math.max(-1, Math.min(1, projector.forward[1])));
    sprayHalf = shotSlab?.round || STAGE_HALF;
    gripOf = new Map(), writingHands = new Map();
    if (duel?.kind!=='rocket') drawSabers(draw,duel,players,me,seat,worldTime*HZ,gripOf,reducedMotion?.matches,
      gibFrame ? (...part)=>{
        gibLayer=gibFrame.gear;
        draw(...part);
        gibLayer=null;
      } : draw);
    chalkHudForm=null, grinding=false;
    muzzleGlint = null, gunSight = null, punchHands = null;
    poses = new Map(items?.map(it => [it.id, it]));
    // The bowl keeps the decks without the tower furnishings.
    if (roomKey === STAGE && BARE_STAGE && PLAIN_ROOF && !scheme && !focusedBowl) {
      const locked = bowlScheme === 'soccer' || soccer?.scheme === 'soccer';
      const wash = !locked && stageScheme === 'practice' && course?.wash;
      const age = wash ? wash.age : FULL_AT;
      const opening = locked ? 0 : matOpening(age), open = opening === 1, cloth = open ? trampoline ?? [] : [];
      const countdown = wash && matCountdown(wash);
      if (countdown) tramp.update(countdown.round);
      // 📺 The videotramp: its piece is asked for only while the cloth can be seen (under the closed pool cover the program rests where it is), and until its first picture is on the card the mat is its plain rubber.
      const {x:ex,y:ey,z:ez} = projector.eye;
      const videotrampKey = opening > 0 ? tramp.resolve(Math.hypot(Math.max(0, Math.hypot(ex-BOWL_TRAMPOLINE.x, ez-BOWL_TRAMPOLINE.z) - BOWL_TRAMPOLINE.half), ey), reducedMotion?.matches) : null;
      const playing = videotrampKey !== null;
      const mat = locked ? kickoffCircle() : bowlTrampolineMat(cloth, rubberKey, playing, matSpeaker?.enabled);
      draw(mat,0,0,0,0,0,1,0,false);
      const video = playing ? screen(videotramp(cloth, videotrampKey)) : null;
      if (video) draw(video,0,0,0,0,0,1,0,false);
      const cover = locked ? null : poolCover(age, course ? poolInk(course.wash.cycle)[1] : 0x80fff0);
      if (cover) draw(cover);
      const ring = countdown && trampRing(countdown.left);
      if (ring) draw(ring,0,0,0,0,0,1,0,false);
      if (gibWorld) { gibWorld.mat=mat; gibWorld.video=video; gibWorld.cover=cover; gibWorld.trampRing=ring; }
    }
    if (roomKey === STAGE && BARE_STAGE && PLAIN_ROOF && !scheme) {
      // 🐟 What the wave brought (pool-life.mjs): drawn here, under the water sheet that is laid over the court last.
      // (All of one kind swim on the same clock, so each kind's program is run once a frame.)
      if (course && stageScheme === 'practice') {
        let swum;
        for (const animal of poolLife(course.wash)) {
          let made = (swum ||= new Map()).get(animal.shape);
          if (!made) {
            // (Its own smooth mesh and skin, pool-life.mjs lifeMesh, in place of the program's facets and finishes.)
            const { vertices, skin } = lifeMesh(animal.kind, worldTime);
            swum.set(animal.shape, made = filmSource(animal.shape, worldTime, vertices));
            setSkin(made, skin);
          }
          draw(made, ...lifePose(animal), 0, false);
        }
      }
    }
    if (!(roomKey === STAGE && BARE_STAGE) && matSpeaker?.at && trampoline != null) {
      const { x, y, z } = matSpeaker.at;
      draw(matSpeakers[Number(matSpeaker.enabled)], x, y, z);
    }
    if (!(roomKey === STAGE && BARE_STAGE) && towerMat && trampoline != null) {
      draw(towerTrampolineMat(trampoline),0,0,0,0,0,1,0,false);
    } else if (!(roomKey === STAGE && BARE_STAGE) && practice && trampoline != null) {
      drawTrampoline(draw, trampoline);
      if (casting) casters.push(trampolineShadow, TRAMPOLINE.x, 0, TRAMPOLINE.z, 0, 1);
    }
    if (balloons && (roomKey !== STAGE || practice) && !(roomKey === STAGE && BARE_STAGE)) drawBalloons(draw, balloons, now - lastBalloonCut);
    if (roomKey === STAGE && !BARE_STAGE && stageScheme!==TRAINING) {
      const {x,y,z,face} = schemeSwitchFor(stageScheme,BARE_STAGE);
      draw(schemePedestal,x,y-SCHEME_SWITCH.y,z);
      draw(schemeSigns.get(stageScheme) || schemeSigns.get('practice'),x,y,z+face+.025,Math.PI);
    }
    if (roomKey === STAGE) {
      if (!BARE_STAGE) drawOffice(draw,eye);
      if (raisedDecks) {
        const boards = wavePlatforms(wave,waveElapsed);
        if(boards!==stoneBoards){for(const b of boards)stoneCoordinates(b,deckRows);stoneBoards=boards;}
        const receiver=deckReceiver;
        deckReceiver=null; // A stone surface never samples its own reflection.
        const decks=waveDecks(boards);
        draw(decks,0,0,0);
        if (gibWorld) gibWorld.decks=decks;
        deckReceiver=receiver;
        if (scenery) scenery.wavePlatforms = boards;
      }
      if (combatRoof && !hatchesOpen) {
        const doorHeight = raisedDecks ? wavePlatformTop(wave, waveElapsed) : 0;
        const doors = new Map();
        for (const o of objects) if (o.stageSlot != null && !doors.has(o.stageSlot)) doors.set(o.stageSlot, o);
        for (const [slot, at] of doors) {
          const progress = items.find(it => it.stageSlot === slot && it.rack != null)?.rack ?? 1;
          const open = Math.max(0, Math.min(1, progress / .22, (1-progress) / .16));
          for (const side of [-1, 1]) draw(elevatorDoor, at.x + side * (.43+.83*open), doorHeight+.085, at.z);
        }
      }
    }
    if (practice && !(roomKey === STAGE && BARE_STAGE)) {
      draw(flagMast, STAGE_FLAG.x, 0, STAGE_FLAG.z);
      const day = sun(phase());
      const cloth = stageFlag.update(windSeconds, t => airAt(weather,
        STAGE_FLAG.x + (place?.x || 0), STAGE_FLAG.height - .68, STAGE_FLAG.z + (place?.z || 0), t, { day }));
      draw(cloth, STAGE_FLAG.x, 0, STAGE_FLAG.z, 0, 0, 1, 0, false);
      draw(tabletopRadio, STAGE_RADIO.x, 0, STAGE_RADIO.z, radioTurn);
      const cone = speakerCones[16 + Math.round(clamp(speakerPressure, -1, 1) * 16)];
      draw(cone, STAGE_SPEAKER.x, STAGE_SPEAKER.y, STAGE_SPEAKER.z, radioTurn, 0, 1, 0, false);
      // Sample the broadcast once for each new stretch of the falling trace.
      const { x: sx, y: needleTip, z: sz } = antenna, fallMs = 850, height = 14;
      while (skySlices.length && now - skySlices[0].at >= fallMs) skySlices.shift();
      if (stationWave?.length && now - sliceAt >= 32) {
        const n = stationWave.length;
        const vals = [0.17, 0.5, 0.83].map(t => stationWave[Math.floor(t * n)]);
        skySlices.push({ at: now, span: Math.min(50, now - sliceAt), vals });
        sliceAt = now;
      }
      if (skySlices.length > 1) {
        const dx = sx - eye.x, dz = sz - eye.z, distance = Math.hypot(dx, dz);
        const rightX = distance > 0.01 ? -dz / distance : 1, rightZ = distance > 0.01 ? dx / distance : 0;
        const ribbon = model(({ quad }) => {
          // Keep the base attached even when the oldest audio sample falls between frames.
          let previous = [[sx - rightX * .035, needleTip, sz - rightZ * .035],
            [sx + rightX * .035, needleTip, sz + rightZ * .035]];
          for (const slice of skySlices) {
            for (let j = 0; j < slice.vals.length; j++) {
              const age = (now - slice.at + (1 - (j + 1) / slice.vals.length) * slice.span) / fallMs;
              if (age >= 1) continue;
              const y = needleTip + height * (1 - age);
              const above = y - needleTip;
              const offset = slice.vals[j] * .78 * Math.min(1, above * 4) * radioFalloff(above, height);
              const ox = Math.sin(radioTurn + above * .23) * offset, oz = Math.cos(radioTurn + above * .23) * offset;
              const width = Math.max(0.018, Math.min(1, age * 6) * Math.max(0.04, Math.hypot(distance, y - eye.y) * 0.0026));
              const edge = w => [sx + ox + rightX * w, y, sz + oz + rightZ * w];
              const next = [edge(-width), edge(width)];
              if (previous) quad(previous[0], next[0], next[1], previous[1], 0x91dce2);
              previous = next;
            }
          }
        });
        draw(ribbon, 0, 0, 0, 0, 0, 1, 0, false);
      }
      draw(cleanPad, CLEAN_PAD.x, 0, CLEAN_PAD.z);
      draw(cleanLabel, CLEAN_PAD.x, CLEAN_PAD.height + .008, CLEAN_PAD.z, 0, -Math.PI / 2);
      draw(nadeTable, NADE_TABLE.x, 0, NADE_TABLE.z);
      draw(gearTable, GEAR_TABLE.x, 0, GEAR_TABLE.z);
      draw(gunRack, 0, 0, STAGE_RACK.z);
    } else if (skySlices.length) {
      skySlices.length = 0;
      sliceAt = -Infinity;
    }
    filmActors = filmSample?.actors;
    for (const looseSkim of items || []) if (looseSkim.kind === 'skimboard') {
      drawItem(skimboard ??= model(skimboardGeometry), looseSkim.x, looseSkim.y + .065,
        looseSkim.z, Math.atan2(looseSkim.x,looseSkim.z) + Math.PI);
    }
    for (const it of items || []) if (it.kind === 'wrist' && it.wearer < 0 && !it.away) {
      const y = it.y + .18 + (reducedMotion?.matches ? 0 : .045 * Math.sin(worldTime * 3 + it.x));
      drawItem(foldedWrist, it.x, y, it.z, Math.atan2(eye.x-it.x, eye.z-it.z) + Math.PI);
      codeTags.push({id:it.id, x:it.x, y:y+.36, z:it.z, label:[['$'+WRIST_CODE,0x83ffcd,0x55c8a1]], compact:true, above:14, reach:8});
    }
    torchTime=reducedMotion?.matches ? 0 : worldTime;
    torchHands=new Set();
    for (const it of items || []) if (it.kind==='torch' && !it.away) {
      if (it.holder>=0) torchHands.add(it.holder);
      else drawTorch(drawItem,volumes,it.x,it.y+.26,it.z,torchTime);
    }
    for (const it of items || []) if (it.loot==='obby' && it.wearer<0 && !it.away) {
      const lost=WINGS.hp-(it.hp ?? WINGS.hp);
      const t=it.popAt==null ? 1 : wingDrop(obbyTick-it.popAt).flight;
      if (!t) continue;
      const still=reducedMotion?.matches, open=Math.min(1,t*4);
      const beat=still ? 0 : Math.sin(worldTime*6);
      const turn=still ? 0 : .34*Math.sin(worldTime*1.9);
      const height=it.y+(.94+.09*beat)*t*t;
      drawWings(drawItem,it.x,height,it.z,OBBY_BUTTON.bearing+Math.PI+turn*t,(1-open)*.65,
        1.25-open*(.96+.22*beat),.18*open,lost,still ? 0 : 1,false,null,.27+.73*open);
      if (it.popAt==null) {
        draw(prizeHalo,it.x,it.y+.065,it.z,still ? 0 : worldTime*1.15);
        codeTags.push({id:it.id,x:it.x,y:height+.84,z:it.z,code:WING_CODE,compact:true,weapon:true});
      }
    }
    for (const id of displayedGuns.keys()) if (!poses.has(id)) displayedGuns.delete(id);
    projector.kept = !!scanner; // 🔭 (the room's things keep their own colours in a drone's scan: lens-host.mjs)
    for (const object of objects) {
      gibLayer=null;
      if (object.item) {
        if (orbit >= 0.94 && object.item === 'shoot') continue;
        if (blackout && revolverId(object.id) && ((closeKit && object.id===revolver?.id) || !(poses.get(object.id)?.holder>=0))) continue;
        const it = poses.get(object.id) || (!items && { x: object.x, y: object.y || 0, z: object.z, holder: -1 });
        if (!it) continue;
        if (it.holder===seat) {
          if (gibWorld) gibWorld.held=object.id;
          gibLayer=gibFrame?.gear;
        } else if (gibFrame && !gibFrame.at && it.holder<0 && object.id===impactRecord.world.held) {
          // A dropped weapon keeps tumbling until it changes hands.
          gibLayer=gibFrame.gear;
        }
        if ((object.item === 'wings' || object.item === 'phones') && object.code && !(it.wearer >= 0) && it.y > -10) {
          codeTags.push({id:object.id, x:it.x, y:it.y - .05, z:it.z, code:object.code, compact:true, weapon:true});
        }
        // 🦋 A wing bag lying loose lies open, face up, breathing; worn, it is drawn on the back (wornWings).
        if (object.item === 'wings') {
          if (!(it.wearer >= 0) && it.y > -10) drawWings(drawItem, it.x, it.y + 0.14 + 0.02 * Math.sin(now / 500), it.z, 0.6, Math.PI / 2, 0.3 + 0.12 * Math.sin(now / 700), 0, WINGS.hp - (it.hp ?? WINGS.hp));
          continue;
        }
        // 🎧 Headphones lying loose sit on their cups, breathing; worn, they are drawn on the head (below, with it).
        if (object.item === 'phones') {
          if (!(it.wearer >= 0) && it.y > -10) drawItem(phonesModel(model, object.tint), it.x, it.y - 1.46 + 0.012 * Math.sin(now / 600 + (object.tint || 0)), it.z, (now / 1000) * (it.spin || 0));
          continue;
        }
        // In hand: follow the holder's aim; loose: tumble with its spin.
        const onRack = practice && it.holder < 0 && object.shelf && it.x === object.x && it.z === object.z && Math.abs(it.y - object.shelf) < .02;
        let at = it, yaw = onRack ? Math.PI / 2 : (now / 1000) * (it.spin || 0), pitch = 0;
        if (it.onHatch) {
          yaw = Math.atan2(it.x,it.z)+Math.PI/2;
          if (!reducedMotion?.matches) {
            const bob = Math.sin(worldTime*3+it.stageSlot);
            at = {...it, y:it.y+.038*bob};
            pitch = .035*bob;
          }
        }
        const holder = it.holder >= 0 ? (it.holder === seat && me ? me : players[it.holder]) : null;
        const holderTurn = itemTurn(it.holder,holder);
        const gunRaise = holder && object.item === 'shoot'
          ? (it.holder === seat && !replaying ? ownRaise : aimWeight(holder.aimRaise || 0)) : 0;
        const shot = holder && object.item === 'shoot' ? shotFlashes.findLast(f => f.seat === it.holder) : null;
        // House models loop a recoil preview on the rack. Held models play it once per shot.
        const shotFraction = shot ? Math.min(1, Math.max(0, (now - shot.at) / 170)) : 0;
        const modelTime = holder && object.house && object.item === 'shoot'
          ? .12 * Math.sin(Math.PI * shotFraction) : worldTime;
        // The wearer lowers the weapon as the wrist comes up. Other players
        // still see the item in hand.
        if (it.holder === seat && seat >= 0 && (it.kind || object.item) === 'shoot' && (docked || deckIn || wristPreview > 0) && !xr) continue;
        if (holder) {
          // 🔫 (In your own first-person hand the thing has weight: it comes round a moment after the eye, never more than seven degrees behind, and rides the walk's bob.)
          const own = it.holder === seat && !third && !xr && !!me;
          let hy = holder.yaw, hp = holder.pitch;
          if (own) {
            if (gunYaw === null) { gunYaw = hy; gunPitch = hp; }
            const k = 1 - Math.exp(-camDt * 16), turn = ((hy - gunYaw + 540) % 360) - 180;
            gunYaw += turn * k; gunPitch += (hp - gunPitch) * k;
            const behind = ((hy - gunYaw + 540) % 360) - 180;
            if (Math.abs(behind) > 7) gunYaw = hy - Math.sign(behind) * 7;
            gunPitch = Math.max(hp - 7, Math.min(hp + 7, gunPitch));
            hy = gunYaw; hp = gunPitch;
          } else if (it.holder === seat) gunYaw = null;
          // 🎯 The zoom is the gun brought up to the eye (2026-11-29, @jeffrey: "can our zoom also be the ADS, where the gun moves up"): as the lens closes the thing in hand comes from the hip, low and to the right, up and across to under the line of sight, stops trailing the look and stops riding the walk. It goes by the zoom's own amount, so a slow scroll is a slow raise, and it fires the same wherever it is on the way.
          const sights = own && object.item !== 'chalk' && object.item !== 'spraypaint' && !object.noodle ? Math.max(0, Math.min(1, (nearZoom - 1) / 1.2)) : 0, ads = object.item === 'shoot' ? gunRaise : aimWeight(sights);
          if (ads > 0) { hy += (((holder.yaw - hy + 540) % 360) - 180) * ads; hp += (holder.pitch - hp) * ads; }
          const f = direction(hy, hp), r = direction(hy - 90), aside = 0.3 * (1 - ads), sightLow = ads > 0 && object.geometry?.format === OBJECT_FORMAT ? Math.min(0.5, topOfModel(sourceFrame(object.geometry, modelTime).vertices) + 0.045) : ADS_LOW, low = 0.55 - (0.55 - sightLow) * ads, bob = own ? (bobUp * 0.6 - Math.abs(bobSide) * 0.25) * (1 - Math.max(ads, bobCalm)) : 0;
          at = {
            x: holder.x + r.x * aside + f.x * 0.45,
            y: holder.y - low + f.y * 0.45 + bob,
            z: holder.z + r.z * aside + f.z * 0.45,
          };
          yaw = (hy * Math.PI) / 180;
          pitch = (-hp * Math.PI) / 180;
          // First person: keep your own item out of the middle of the view.
          if (it.holder === seat && !third) at = { x: at.x, y: at.y - 0.03 * (1 - ads), z: at.z };
          // 🎯 Brought all the way up, a gun is held by its own sights (sights.mjs): from the eye the picture is drawn through, wherever that is in the head, with the gun's front post just under the line of sight and nothing of it on the middle. (It was hung a fixed way under the body's own place, and a tall gun's sights crossed the middle.)
          if (gunRaise > 0 && object.geometry?.format === OBJECT_FORMAT) {
            const to = aimedGrip(sourceFrame(object.geometry, modelTime).vertices,
              own ? rigView.eye : holder, own ? rigView.forward : [f.x, f.y, f.z], object);
            const mix = (a, b) => a + (b - a) * ads;
            at = { x: mix(at.x, to.x), y: mix(at.y, to.y), z: mix(at.z, to.z) };
            yaw += Math.atan2(Math.sin(to.yaw - yaw), Math.cos(to.yaw - yaw)) * ads; pitch = mix(pitch, to.pitch);
          }
          // 🔫 (In a headset, in the body: the thing is in the real right hand, pointing as the hand points.)
          if (it.holder === seat && xr?.heldAt) at = { x: eye.x + xr.heldAt.x, y: eye.y + xr.heldAt.y - 0.02, z: eye.z + xr.heldAt.z };
        }
        if (object.item === 'spraypaint') {
          if (it.away) continue;
          const tip = holder && (it.holder===seat && !mirrored ? chalkLocal.at(-1) : it.sprayTip);
          const ink = tip?.ink ?? sprayInk(it.sprayColor, waveTick);
          let roll=0;
          if (holder) {
            const aim = tip || (it.holder===seat && sprayAim);
            const rig = rigOf(it.holder,holder,now,bankOf(holder));
            const target = aim && holderTurn ? holderTurn.inverse().position(aim) : aim;
            const hand = sprayGrip({...at,yaw,pitch},rig,target,now);
            gripOf.set(it.holder,{...hand,pose:hand,socket:spraySocket,reach:1,wrist:gripPoint(hand,spraySocket.wrist)});
            const can = heldPose(holderTurn,hand);
            ({yaw,pitch,roll}=can);
            const [x,y,z]=gripPoint(can,[0,-.135,0]);
            at={x,y,z};
          }
          drawItem(sourceFrame(object.geometry,0).vertices,at.x,at.y,at.z,yaw,pitch,holder ? 1 : 1.28,roll,{animated: !!object.geometry.animated});
          if (volumes && glowLight && it.sprayColor === GLOW_INK) {
            const can = lightTransform(at.x,at.y,at.z,yaw,pitch,holder ? 1 : 1.28,roll);
            volumes.line(can([0,.04,0]),can([0,.25,0]),holder ? .21 : .48,[.12,1,.5],.55*glowLight);
          }
          if (tip && !blueprint) {
            const start=gripPoint({...at,yaw,pitch,roll},[0,.353,.032]);
            const radius=tip.arc?.paint ?
              sprayRadius(tip.arc.distance,(tip.pressure ?? 1)*.65,tip.size) :
              sprayRadius(Math.hypot(tip.x-holder.x,tip.y-holder.y,tip.z-holder.z),tip.pressure,tip.size);
            const wind=airAt(weather,tip.x+(place?.x || 0),tip.y,tip.z+(place?.z || 0),windSeconds,{day:sun(phase())});
            const previous = sprayCloud.nozzles.get(object.id);
            const elapsed = previous ? Math.max(0,Math.min(100,now-previous.time)) : 16;
            if (course && !tip.washing) bowlDye.spray(start,tip,ink,course.wash.age,elapsed*.012*(tip.pressure ?? 1));
            sprayCloud.emit(now,object.id,start,tip,radius,
              {color:ink,side:tint(ink,.76),top:mixInk(ink,0xffffff,.42)},wind,sprayHalf);
          }
          continue;
        }
        let gunRoll = 0, onRocketRails = false;
        let chalkShape;
        if (object.item === 'chalk') {
          chalkShape=chalkForm(sourceFrame(object.geometry,worldTime).vertices,it.chalkLeft,it.chalkColor);
          if (heldChalk?.id===object.id) chalkHudForm=chalkShape;
          const tip=holder && ((it.holder===seat && chalkLocal.at(-1)) || it.chalkTip);
          if (!holder) yaw -= .46;
          else if (it.holder === seat && !third && !xr) {
            // Hold the stick above the fingertips, in view even looking straight down.
            const {eye,forward:f,right:r,up:u} = rigView;
            at = { x:eye.x+.59*f[0]+.23*r[0]-.19*u[0],
              y:eye.y+.59*f[1]+.23*r[1]-.19*u[1], z:eye.z+.59*f[2]+.23*r[2]-.19*u[2] };
            // See the worn nib and the sleeve across the palm, including on a near-vertical surface ray.
            const axis = f.map((v,k) => .36*v - .79*r[k] + .19*u[k]);
            yaw = Math.atan2(axis[0],axis[2]);
            pitch = -Math.atan2(axis[1],Math.hypot(axis[0],axis[2]));
          } else if (holder) pitch += .26;
          let contact=lastWriting.get(object.id);
          if(contact?.holder!==it.holder || !holder) { lastWriting.delete(object.id); contact=null; }
          if(tip && !contact) {
            contact={holder:it.holder,tip,dust:tip,k:0,moved:-Infinity};
            lastWriting.set(object.id,contact);
          }
          if(contact) {
            contact.k += ((tip ? 1 : 0)-contact.k)*(1-Math.exp(-camDt*22));
            if(tip) {
              const d=Math.hypot(tip.x-contact.dust.x,tip.y-contact.dust.y,tip.z-contact.dust.z);
              if (d >= 1) contact.dust=tip; // A fresh stroke can start across a gap.
              else if (d > .035 && now-contact.moved >= (reducedMotion?.matches ? 90 : 28)) {
                const from=contact.dust, models=chalkCrumbs(it.chalkColor ?? 0xf4e3c2);
                const count=reducedMotion?.matches ? 1 : Math.min(9,2+Math.ceil(d/.035));
                for (let j=0;j<count && sparkles.length<400;j++) {
                  const along=(j+Math.random())/count, angle=Math.random()*2*Math.PI;
                  const sideways=.25+Math.random()*.55;
                  sparkles.push({x:from.x+(tip.x-from.x)*along,y:from.y+(tip.y-from.y)*along+.025,
                    z:from.z+(tip.z-from.z)*along, vx:Math.cos(angle)*sideways,
                    vy:.35+Math.random()*.82, vz:Math.sin(angle)*sideways,
                    spin:(Math.random()-.5)*5,born:now,life:270+Math.random()*230,model:models[j%3]});
                }
                contact.moved=now;
                contact.dust=tip;
              }
              contact.tip=tip;
              if(heldChalk?.id===object.id) grinding=now-contact.moved<130;
            }
            if(contact.k<.005 && !tip) lastWriting.delete(object.id);
            else {
              const target = holderTurn ? holderTurn.inverse().position(contact.tip) : contact.tip;
              const w=writingPose(holder,target,holder.y-eyeHeightOf(holder),chalkShape), k=contact.k;
              writingHands.set(it.holder,{lean:w.lean*k,tilt:w.tilt*k,sink:w.sink*k,weight:k});
              at={x:at.x+(w.pose.x-at.x)*k,y:at.y+(w.pose.y-at.y)*k,z:at.z+(w.pose.z-at.z)*k};
              yaw+=Math.atan2(Math.sin(w.pose.yaw-yaw),Math.cos(w.pose.yaw-yaw))*k;
              pitch+=(w.pose.pitch-pitch)*k;
            }
          }
        }
        if (holder && tableNade(object)) {
          const pull = it.holder === seat ? nadeDraw : it.pull;
          if (pull != null) {
            const forward = direction(holder.yaw, holder.pitch), side = direction(holder.yaw - 90);
            const back = .06 + .25 * pull;
            at = {x:at.x - forward.x * back + side.x * .08 * pull, y:at.y + .08 + .15 * pull,
              z:at.z - forward.z * back + side.z * .08 * pull};
            pitch -= .55 * pull;
          }
        }
        // 🤲 Every object is carried into the hand and out of it (sights.mjs carryPose), not a gun, a chalk or a grenade alone: it comes from where it lay as the hand goes to it, and the hand goes out after it as it leaves (2026-12-19, @jeffrey: "when grabbing skateboard or ANY object … acquire / throw animations … per object we have"). An object made later is moved the same way with nothing said of it.
        {
          // Blend the last visible position with the current hand in world
          // space. Otherwise the rack or a released item orbits the player.
          const lock = object.item === 'shoot' && it.holder === seat && !xr ? gunLock : null;
          const target = heldPose(holderTurn, {x:at.x,y:at.y,z:at.z,yaw,pitch}, lock);
          // An early shot puts the Rox in the hand on the same frame.
          const loan = loanSite && it.issuedAt!=null && loanKind(it.id) && !reducedMotion?.matches && !xr &&
            (!launcherBay || it.ammo===ROCKET_CLIP)
            ? loanPose(loanSite,waveTick-it.issuedAt,launcherBay ? loanAge : undefined) : null;
          onRocketRails = launcherBay && loanAge>=HATCH_OPEN_TICKS && loan?.t===0;
          const carry = carryPose(displayedGuns.get(object.id), target, it.holder, now,loan);
          if (it.grabber != null && it.holder < 0) {
            carry.hand = it.grabber;
            carry.reach = it.reach * it.reach * (3 - 2 * it.reach);
          }
          displayedGuns.set(object.id, carry);
          at = carry.pose;
          ({ yaw, pitch, roll:gunRoll = 0 } = at);
          if (carry.reach > 0 && (holder || !gripOf.has(carry.hand))) {
            // The arm is still upright here. Bring even a loose pickup's
            // socket back to that frame until the hand lets go.
            const handTurn = holder ? holderTurn : itemTurn(carry.hand,players[carry.hand]);
            const local = handTurn ? handTurn.inverse().pose(at) : at;
            const grip = { ...local, reach: carry.reach };
            if(object.item==='chalk') grip.wrist=gripPoint(local,[0,CHALK_AXIS_Y*CHALK_SCALE,CHALK_GRIP*CHALK_SCALE]);
            const socket = it.rocket && object.house ? roxGrip : object.grip;
            if (socket && object.geometry.format === OBJECT_FORMAT) {
              const {boxes} = sourceFrame(object.geometry, modelTime);
              Object.assign(grip, gripContact(local, boxes, socket));
              if (gunRaise > 0 && socket.support) {
                grip.supportHand = gripContact(local, boxes, socket.support);
                if (grip.supportHand) grip.supportHand.reach = Math.min(1,gunRaise/.75) * carry.reach;
              }
            }
            if (gunRaise > 0) {
              grip.raise = gunRaise;
              // On the far side of the handle, below the line through the camera.
              grip.support = grip.supportHand?.wrist || gripPoint(grip.pose || local, [.09, grip.pose ? .035 : .14, -.045]);
            }
            gripOf.set(carry.hand, grip);
          }
        }
        // 🍝 A pool noodle is drawn as its foam (noodle.mjs): in a hand, a chain held at the grip that sags, lags behind a swing and shivers off a bop; loose, a bowed tube on the water.
        if (object.noodle) {
          if (it.away || it.y < -10) { noodleFoam.delete(object.id); continue; }
          let knots;
          if (holder) {
            const swung = noodleSwings.get(it.holder), turn = swingPose(swung == null ? -1 : (now - swung) / 1000);
            const local = holderTurn ? holderTurn.inverse().pose(at) : at;
            const aim = direction(local.yaw * 180 / Math.PI - turn.yaw, clamp(-local.pitch * 180 / Math.PI + turn.pitch,-80,80));
            const dir = holderTurn ? holderTurn.vector(aim.x,aim.y,aim.z) : [aim.x,aim.y,aim.z];
            const root = [at.x - dir[0]*.12, at.y - dir[1]*.12, at.z - dir[2]*.12];
            let foam = noodleFoam.get(object.id);
            if (!foam) noodleFoam.set(object.id, foam = newNoodle(root, dir));
            const feet = holder.y - eyeHeightOf(holder);
            stepNoodle(foam, root, dir, reducedMotion?.matches ? 0 : camDt, holder.swimming ? null : () => feet);
            if (reducedMotion?.matches) Object.assign(foam, newNoodle(root, dir));
            knots = foam.p;
          } else {
            noodleFoam.delete(object.id);
            let turn = 0;
            for (let k = 0; k < object.id.length; k++) turn += object.id.charCodeAt(k);
            knots = looseNoodle(at.x, at.y, at.z, yaw + turn, worldTime, !it.spin);
          }
          const ink = object.noodleColor ?? NOODLE_COLORS[0];
          projector.ringed = !holder && ringTarget(object.id);
          // The noodle's vertices already include its world position.
          const noodle = model(mesh => paintNoodle(mesh, knots, ink));
          drawItem(noodle, 0, 0, 0, 0, 0, 1, 0, {animated: true, center: at});
          projector.ringed = false;
          continue;
        }
        if (object.item === 'chalk') {
          const drawChalk=()=>drawItem(chalkShape.vertices,at.x,at.y,at.z,yaw,pitch,.8,gunRoll,{animated: true});
          if(!holder && it.y>-10) {
            ringPickup(object.id,drawChalk);
            if(!(lensNow && projector.marks))
              draw(outlineOf(object,focusObject?.id===object.id?2:0),at.x,at.y,at.z,yaw,pitch,.8,gunRoll);
            if(object.code) codeTags.push({id:object.id,x:at.x,y:at.y+.04,z:at.z,code:object.code,weapon:true,compact:true});
          } else drawChalk();
          continue;
        }
        const loosePickup = pickupAvailable(it) && (object.item==='shoot' || tableNade(object));
        const highlight = loosePickup || onRocketRails;
        if ((holder || it.spin || object.item === 'shoot' || tableNade(object)) && object.geometry.format === OBJECT_FORMAT) {
          // Animation moves the corners while their texture coordinates stay on the material.
          // sourceFrame reuses its vertex buffer, so sample the rest pose before the live pose.
          let skin = metalSkins.get(object.geometry);
          if (!skin) {
            const rest = sourceFrame(object.geometry, 0).vertices;
            skin = skinOf(wearAll(rest, MATERIAL.metal, 0.3));
            metalSkins.set(object.geometry, skin);
          }
          const frame = sourceFrame(object.geometry, modelTime), made = filmSource(object.geometry, modelTime, frame.vertices);
          setSkin(made, skin);
          metalNow ||= shineOf(lamp, !lamp ? 0.8 : lamp === sunNow ? 1 : 0.5); // ✨ (the moon's glint is half the sun's)
          // ✏️ A weapon lying loose is ringed by the lens: its outline drawn in the picture round what is seen of it (lens-host.mjs), a stencil's line that fits the form.
          const ringed = highlight && !!lensNow && projector.marks;
          if (loosePickup && !it.onHatch && object.code) codeTags.push({compact:object.item!=='shoot', id: 'g' + it.id, x: at.x, y: at.y - 0.05, z: at.z, code: object.code, weapon: true }); // (under it: its goal marker, the icon and its metres, stands over it; 2026-12-03, @jeffrey: "can the metered distance and $ labels not overlap")
          projector.ringed = ringed;
          const shown = daylight && object.item === 'shoot' ? gunSprite(object.geometry, made, darkOutline) : made;
          const showGun = (pos,turn,tilt,scale,roll,item) => {
            drawItem(shown,pos.x,pos.y,pos.z,turn,tilt,scale,roll,{recorded: made, animated: !!object.geometry.animated});
            if (it.rocket && object.house) {
              draw(roxCase,pos.x,pos.y,pos.z,turn,tilt,scale,roll,false);
              draw(roxGlass,pos.x,pos.y,pos.z,turn,tilt,scale,roll,false);
              const leds=roxDisplay(item,trainingTick,!!reducedMotion?.matches);
              draw(screen(leds),pos.x,pos.y,pos.z,turn,tilt,scale,roll,false);
            }
          };
          showGun(at,yaw,pitch,1,gunRoll,it);
          if (offerAge>0 && loanKind(it.id)) {
            const held=gibLayer;
            gibLayer=null;
            // This copy belongs to the panel. A press assigns the next
            // loan on the server, without a loose gun on the floor.
            const age = reducedMotion?.matches ? .25*HZ : Math.min(.25*HZ,offerAge);
            const bay = loanPose(loanSite,age).pose;
            ringPickup(it.id,()=>showGun(bay,bay.yaw,0,.92,0,{}));
            if (!(lensNow && projector.marks)) draw(outlineOf(object,0),bay.x,bay.y,bay.z,bay.yaw,0,.92);
            offerAge=0;
            gibLayer=held;
          }
          projector.ringed = false;
          if (ringed) {
            // (It glistens, its yellow going to white and back; and now and then, for a blink, it glitches to cyan and magenta.)
            const beat = now % 1700;
            if (focusedPickup ||= focusObject?.id === object.id) lensNow.ring = [...rgb(0x00ffff), 1]; // (aimed at: a steady cyan, the crosshair's own)
            else lensNow.ring = beat < 120 ? [...rgb(beat < 60 ? 0x00ffff : 0xff3fa4), 1] : [...rgb(Math.floor(now / 220) % 2 ? 0xffffff : 0xffe066), 1];
          }
          if (holder && object.item === 'shoot') {
            if (it.holder === seat && input === 'pad' && !xr && !bare) {
              const tip = muzzleOf(frame);
              if (tip) {
                gunSight = projector.project(...gripPoint(at, [0,tip.y,tip.z]));
              }
            }
            if (shot) {
              const age = (now - shot.at) / (shot.scatter ? 175 : shot.auto ? 85 : 125);
              const tip = age >= 0 && age < 1 && muzzleOf(frame);
              if (tip) {
                const size = (shot.scatter ? 1.35 : shot.auto ? 0.75 : 1) * (1 - age * age);
                const [x,y,z] = gripPoint(at, [0,tip.y,tip.z]);
                draw(muzzleFlare, x, y, z, yaw, pitch, size, gunRoll);
                if (it.holder === seat && !third && !xr && !camera && age < 0.65) {
                  const point = projector.project(x, y, z);
                  if (point) muzzleGlint = { ...point, size: size * (1 - age / 0.65) };
                }
              }
            }
          }
        }
        else {
          projector.ringed = ringTarget(object.id);
          // Box-built items can have several animated parts. Turn their
          // offsets about the same grip as a single-mesh prop.
          const drawBoxItem = (mesh,x,y,z,_yaw,_pitch,scale,roll=0) => {
            const pos = gripPoint(at,[x-at.x,y-at.y,z-at.z]);
            drawItem(mesh,...pos,yaw,pitch,scale,gunRoll+roll);
          };
          const carried = holder || it.spin || gunRoll || pitch;
          stand(object, at.x - object.x, at.z - object.z, at.y - (object.y || 0), carried ? drawBoxItem : drawItem);
          projector.ringed = false;
        }
        // ✨ A weapon lying loose glows, so it is known from the things that only stand there: two square rings of light turning about it, breathing, and a thin beam up from it.
        // (Its own outline, not a tower of light over it: every edge of every part of the thing, drawn a little proud of it in a yellow that breathes to white, so the highlight is the thing's own form.)
        if (highlight && !(lensNow && projector.marks)) // (Where the lens is not drawing, as in a headset: every edge of every part, as bars.)
        {
          // (It glistens, its yellow going to white and back; and now and then, for a blink, it glitches: the outline doubles to either side in cyan and magenta, like a picture come off its registration.)
          const spinYaw = yaw, y0 = at.y;
          draw(outlineOf(object, Math.floor(now / 220) % 2), at.x, y0, at.z, spinYaw, pitch, 1, gunRoll);
          const beat = now % 1700;
          if (beat < 120) {
            const j = 0.02 + (beat / 120) * 0.03;
            draw(outlineOf(object, 2), at.x + j, y0 + j / 2, at.z, spinYaw, pitch, 1, gunRoll);
            draw(outlineOf(object, 3), at.x - j, y0 - j / 2, at.z, spinYaw, pitch, 1, gunRoll);
          }
        }
        continue;
      }
      stand(object, 0, 0);
      if (scanner && focusObject?.id === object.id && object.item !== 'shoot') draw(outlineOf(object, 2), object.x, object.y || 0, object.z); // (a gun's highlight is its own lens line: below)
    }
    };
    drawThings1();
    gibLayer=null;
    const drawThings2 = () => {
    projector.kept = false;
    for (const b of around)
      for (const object of b.objects || [])
        if (object.geometry) stand(object, b.dx, b.dz, (b.dy || 0) + (object.y || 0));
    for (const id of previewModels.keys())
      if (!jobs.some((j) => j.id === id)) previewModels.delete(id);
    for (const job of jobs) {
      if (job.kind === 'kidlisp') continue; // a wall rewrite has no footprint
      // (A new preview is a new object off the wire: compared as such, not
      // written out to text and compared every frame.)
      const code = job.preview;
      let preview = previewModels.get(job.id);
      if (!preview || preview.code !== code) {
        preview = {
          code,
          model: model(({ quad }) => {
            // Before any geometry, a footprint; once the object streams in
            // solid, only the newest part wears a wire edge (2026-11-03), so
            // the outline is the object's own shape, not a cage.
            const parts = job.preview?.boxes || [];
            const boxes = job.preview?.format === OBJECT_FORMAT && parts.length
              ? parts.slice(-1)
              : parts.length
                ? parts
                : [{ x: 0, y: 0.1, z: 0, w: 2, h: 0.2, d: 3 }];
            const ink = job.owner === owner ? 0x4f67cc : 0xc17824;
            const line = 0.06;
            const edge = (a, b) => {
              const axis = a[0] !== b[0] ? 2 : 0;
              const c = [...b],
                d = [...a];
              c[axis] += line;
              d[axis] += line;
              quad(a, b, c, d, ink);
            };
            for (const b of boxes) {
              const x = b.x - b.w / 2,
                X = b.x + b.w / 2,
                z = b.z - b.d / 2,
                Z = b.z + b.d / 2;
              const y = Math.max(0.025, b.y - b.h / 2),
                Y = b.y + b.h / 2;
              for (const h of [y, Y]) {
                edge([x, h, z], [X, h, z]);
                edge([X, h, z], [X, h, Z]);
                edge([X, h, Z], [x, h, Z]);
                edge([x, h, Z], [x, h, z]);
              }
              if (job.preview)
                for (const [a, c] of [
                  [x, z],
                  [X, z],
                  [X, Z],
                  [x, Z],
                ])
                  edge([a, y, c], [a, Y, c]);
            }
          }),
        };
        previewModels.set(job.id, preview);
      }
      draw(preview.model, job.x, job.y || 0, job.z);
      const parts = job.preview?.boxes || [];
      const seen = partCounts.get(job.id) ?? 0;
      for (const b of parts.slice(seen)) burst(job.x + b.x, (job.y || 0) + b.y + b.h / 2, job.z + b.z);
      partCounts.set(job.id, Math.max(seen, parts.length));
      // The object itself, solid, growing as Aesel writes it, with its tree.
      if (job.preview?.format === OBJECT_FORMAT) {
        try {
          draw(filmSource(job.preview, worldTime), job.x, job.y || 0, job.z);
          // The code tree stays out of the room (2026-11-03): the $code tag has it.
        } catch {}
        lingering.set(job.objectId, now + 10000);
      }
    }
    // Your build's status floats over it while it is highlighted (the aim
    // on its square or its object), with the way to cancel (2026-11-03).
    for (const job of jobs) {
      if (job.owner !== owner || job.kind === 'kidlisp') continue;
      const near = (focusObject && focusObject.id === job.objectId) ||
        (floorAim && Math.hypot(-18 + floorAim.i * 2 + 1 - job.x, -18 + floorAim.j * 2 + 1 - job.z) < 2.5);
      if (!near) continue;
      const s = projector.project(job.x, (job.y || 0) + 1.8, job.z);
      if (!s || Math.abs(s.x) > 1.1 || Math.abs(s.y) > 1.1) continue;
      const { unit } = hud;
      const seconds = Math.max(0, Math.floor((Date.now() - job.startedAt) / 1000));
      const rows = [
        [{ text: (job.prompt || 'building').slice(0, 40), color: THEME.text }],
        [{ text: `v${job.version} ${job.phase} ${seconds}s`, color: THEME.dim }],
        hintSpans(input === 'pad' ? '[B] cancel' : '{esc} cancel', THEME.dim),
      ];
      const sx = Math.round((s.x * W) / 2), sy = Math.round((s.y * H) / 2);
      const m = model(({ rect: worldRect, text }) =>
        rows.forEach((spans, i) => drawSpans({ rect: flip(worldRect), text }, spans, sx, sy + (rows.length - i) * 11 * unit, unit, { shadow: INK })),
      );
      markers.push({ id: 'build-status', mesh: m });
    }
    // 🏷️ What can be picked up and what is coming for you, named by its $code over it, coloured by what it is (2026-12-03, @jeffrey: "can guns have contextual $labels syntax highlighted … in-world … as pickupable or weapons … and enemies … as enemies, cuz they are lisp codes too"): a gun lying loose in gold, an enemy in red; near ones only, the nearer the brighter.
    for (const [id, hx, hy, hz, , kind, stage, , biteSeat, left, most] of heads) {
      const record = ENEMIES[kind], at = record?.stages ? record.stages[stage || 0] : record;
      const code = at?.code || null, hits = most > 1 ? { left, most, boss: !!record?.stages } : null; // (🩹 `left`/`most`: a head that takes more than one hit, match.mjs snapshot)
      if ((lockedOn && lockEnemy && focusObject?.id === 'head:' + id) || (!lockedOn && record?.stages && aimHeadId === 'head:' + id)) {
        const max = most ?? at?.hp ?? 1;
        lockedHead = { code, name:record?.stages ? record.name : null, hp: left ?? max, max, x: hx, y: hy, z: hz };
        continue;
      }
      if (code || hits) codeTags.push({ id: 'h' + id, x: hx, y: hy + (at?.r || record?.r || .5) + (biteSeat != null ? .75 : .3), z: hz, code, weapon: false, hits });
    }
    for(const row of bikes) {
      const vehicle=boardObject(row,boardType(row),CFG.eyeHeight);
      if(vehicle?.code)
        codeTags.push({...vehicle,y:vehicle.box.yMax,weapon:true,compact:true});
    }
    // 👂 While a drone holds its lens (the scan, below), each sound source is named over it as a $label is (2026-12-09, @jeffrey: "with the labels working like how $ labels work"): in a face for how near it is, faded at the eye, kept clear of the HUD, the crosshair and each other; the one aimed at by whose it is and what, in white, the rest by their one word in their ring's colour.
    if (scanner && !bare && !xr && !radial && !replaying && sightOpen()) {
      const hot = sightHover(), darker = (c) => [16, 8, 0].reduce((o, sh) => o | (Math.round(((c >> sh) & 255) * .62) << sh), 0);
      for (const src of sightSources()) {
        const [ink, tag] = SIGHT_KINDS[src.kind] || SIGHT_KINDS.sound, aimed = src.id === hot;
        codeTags.push({ id: 'sound:' + src.id, x: src.x, y: src.y + .3, z: src.z, label: [[aimed ? sightName(src) : tag, aimed ? 0xffffff : ink, aimed ? 0xd0d4e0 : darker(ink)]], reach: 40, above: 11 });
      }
    }
    if (codeTags.length) {
      // 🔤 Each $label in a face for how near it is (2026-12-03, @jeffrey: "tiny matrix chunky font and can increase in font as getting closer to normal then gnu unifont before dithering closer to the view frustum"): MatrixChunky8 far, the HUD's own letters between, GNU Unifont near (unifont.mjs), and nearer still it drops out by an ordered dither, a pixel at a time. A label changes face a tenth past where it would, so one on the line holds still.
      // 🩹 Under an enemy's label, its hits left (2026-12-03, @jeffrey: "show hitbars on enemies"): a boss's always, an elite's once it has been hit (at full health its label says enough).
      const e = projector.eye, { unit } = hud, tags = [], u = unit;
      const seen = new Map();
      for (const t of codeTags) {
        // Launch view keeps the scan's sound names and enemy health bars.
        if (ship && !t.hits && (t.weapon || t.code)) continue;
        const far = Math.hypot(t.x - e.x, t.y - e.y, t.z - e.z), reach = t.reach ?? (t.weapon ? 14 : 32);
        if (far > reach || far < .6) continue;
        const s = projector.project(t.x, t.y, t.z);
        if (!s || Math.abs(s.x) > 1.05 || Math.abs(s.y) > 1.05) continue;
        const was = t.id && tagFaces.get(t.id);
        const fade = Math.max(0, Math.min(1, (far - .7) / 1.1)); // (1 out to 1.8 m, none at 0.7 m)
        const tinyAt = reach * .45, bigAt = reach * .16, slack = (v, w) => (was === undefined ? v : v * (1 + .1 * w));
        const face = t.compact ? (far>tinyAt ? 0 : 1) : fade < 1 ? 2 : (was === 0 ? far > slack(tinyAt, -1) : far > slack(tinyAt, was > 0 ? 1 : 0)) ? 0 : (was === 2 ? far < slack(bigAt, 1) : far < slack(bigAt, -1)) ? 2 : 1;
        if (t.id) seen.set(t.id, face);
        const level = Math.round(fade * 16);
        if (!level) continue;
        const dim = far > reach * .6 ? 1 : 0; // (far ones in the darker pair)
        const spans = t.label ? t.label.map(([text, bright, dark]) => ({ text, color: dim ? dark : bright })) : !t.code || ship ? [] : t.weapon
          ? [{ text: '$', color: [0xffd485, 0xb08a3e][dim] }, { text: t.code, color: [0xfff3b0, 0xc9b26a][dim] }]
          : [{ text: '$', color: [0xff6b6b, 0xa84444][dim] }, { text: t.code, color: [0xffb0b0, 0xc06a6a][dim] }];
        const words = spans.map((sp) => sp.text).join(''); // (what the label says: a $code, or a sound's name)
        const line = face === 2 && words ? unifontLine(words) : null;
        const w = !words ? 0 : face === 0 ? Math.ceil(smallSpanWidth(spans, u)) : face === 1 ? Math.ceil(spanWidthOf(spans, u)) : line.width * u;
        // (Where the letters stand, as `y` in each face's own terms, and the box they fill, top and foot, in screen units up from the middle: an enemy's grow up from the foot, a gun's down from the top.)
        const sx = Math.round((s.x * layoutWidth) / 2), sy = Math.round((s.y * layoutHeight) / 2);
        let y = sy + (t.above ?? (t.weapon ? -12 : 8)) * u;
        if (face === 2) y += (t.weapon ? 3 : 6) * u;
        let top = !words ? sy : face === 2 ? y : y + u, foot = !words ? sy : face === 2 ? y - 15 * u : y - 8 * u;
        let bar = null;
        if (t.hits && (t.hits.boss || t.hits.left < t.hits.most)) {
          const { left, most } = t.hits, segs = most <= 12, bw = segs ? most * 4 - 1 : 24;
          const was = t.id && hitFlash.get(t.id);
          const at = !was ? -Infinity : left < was.left ? now : left > was.left ? -Infinity : was.at; // (a stage begun anew does not flash)
          if (t.id) hitFlash.set(t.id, { left, at, seen: now });
          bar = { w: (bw + 2) * u, left, most, segs, bw, flash: now - at < 150 };
        }
        if (bar) bar.top = words ? foot - 2 * u : sy;
        const wide = Math.max(w, bar ? bar.w : 0), low = bar ? bar.top - 4 * u : foot;
        tags.push({ far, sx, sy, y, top, low, wide, spans, line, face, level, bar, weapon: t.weapon });
      }
      for (const [id] of tagFaces) if (!seen.has(id)) tagFaces.delete(id);
      for (const [id, k] of seen) tagFaces.set(id, k);
      for (const [id, f] of hitFlash) if (now - f.seen > 2000) hitFlash.delete(id);
      // Use the current frame, including labels that just appeared or resized.
      drawObjectLabels = blocked => {
        tags.sort((a, b) => a.far - b.far);
        const kept = [], hold = 2 * u, cross = 16 * u; // (`cross`: the crosshair at its widest, locked on)
        const box = (t) => ({ x: layoutWidth / 2 + t.sx - t.wide / 2 - hold, y: layoutHeight / 2 - t.top - hold, w: t.wide + 2 * hold, h: t.top - t.low + 2 * hold });
        const meets = (a, b) => a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h;
        for (const t of tags) {
          if (Math.abs(t.sx) < cross + t.wide / 2 && t.low < cross && t.top > -cross) {
            const shift = t.weapon ? -cross - t.top : cross - t.low;
            t.sy += shift; t.y += shift; t.top += shift; t.low += shift;
            if (t.bar) t.bar.top += shift;
          }
          const b = box(t);
          if (b.x < hud.safeX || b.y < hud.safeY || b.x + b.w > layoutWidth - hud.safeX || b.y + b.h > layoutHeight - hud.safeY) continue;
          if (blocked.some(r => meets(b, r)) || kept.some((k) => meets(b, k.b))) continue;
          t.b = b;
          kept.push(t);
          nameBounds.push({ id: t.weapon ? 'object-label' : 'enemy-label', ...b });
        }
        if (kept.length) projector.overlay(model(({ rect: worldRect, text, small, inkOffset, inkSince }) => {
          const mirror = (x, y, z, w, h, c) => worldRect(-x - w, y, z, w, h, c);
          for (const t of kept) {
            const start = stats && inkOffset();
            // (Near the eye a cell of the label at a time is let go, by its place in a four by four Bayer square, not faded: crisp to the last pixel.)
            const rect = t.level >= 16 ? mirror : (x, y, z, w, h, c) => {
              for (let i = 0; i < w; i += u) for (let j = 0; j < h; j += u) {
                const cx = Math.round((x + i) / u), cy = Math.round((y + j) / u);
                if (BAYER4[(cx & 3) + ((cy & 3) << 2)] < t.level) mirror(x + i, y + j, z, u, u, c);
              }
            };
            if (t.line) {
              let pen = t.sx - Math.round(t.line.width / 2) * u, i = 0;
              const inks = t.spans.flatMap((sp) => Array.from(sp.text, () => sp.color)); // (a letter's colour: its span's)
              for (const pixels of t.line.letters) {
                const ink = inks[i++] ?? inks[inks.length - 1];
                for (const [x, y] of pixels) {
                  rect(pen + x * u + u, t.y - y * u - u, 0.000002, u, u, INK);
                  rect(pen + x * u, t.y - y * u, 0.000001, u, u, ink);
                }
              }
            } else if (t.spans.length) drawSpans({ rect: mirror, text, small }, t.spans, t.sx, t.y, u, { shadow: INK, tiny: t.face === 0 });
            if (t.bar) {
              const { w, bw, left, most, segs, flash } = t.bar, x0 = t.sx - Math.round(w / 2 / u) * u, y0 = t.bar.top - 4 * u, f = Math.max(0, left / most);
              const mix = (a, b, k) => [16, 8, 0].reduce((c, sh) => c | (Math.round(((a >> sh) & 255) + (((b >> sh) & 255) - ((a >> sh) & 255)) * k) << sh), 0);
              const ink = flash ? 0xffffff : f > .5 ? mix(0xffd33d, 0x3fb950, (f - .5) * 2) : mix(0xff4d4d, 0xffd33d, f * 2);
              rect(x0, y0, 0.000003, w, 4 * u, INK);
              if (segs) for (let k = 0; k < most; k++) rect(x0 + (1 + 4 * k) * u, y0 + u, 0.000002, 3 * u, 2 * u, k < left ? ink : 0x3a2a2e);
              else {
                const on = Math.round(bw * f);
                if (on) rect(x0 + u, y0 + u, 0.000002, on * u, 2 * u, ink);
                if (bw - on) rect(x0 + (1 + on) * u, y0 + u, 0.000002, (bw - on) * u, 2 * u, 0x3a2a2e);
              }
            }
            if (stats) meshPlate(t.weapon ? 'object-label' : 'enemy-label', inkSince(start));
          }
        }), layoutWidth, layoutHeight);
      };
    }
    codeTags.length = 0;
    // A job that ends with its object present has landed: one big burst.
    for (const [id] of partCounts)
      if (!jobs.some((j) => j.id === id)) partCounts.delete(id);
    for (const [objectId, until] of lingering)
      if (until - now > 9900 && !jobs.some((j) => j.objectId === objectId)) {
        const o = objects.find((x) => x.id === objectId);
        if (o && !o.landed) {
          o.landed = true;
          for (const b of o.geometry.boxes || []) burst(o.x + b.x, b.y, o.z + b.z, 8, 1.4);
        }
      }
    // Keep a finished object's tree up for a few seconds after it lands.
    for (const [id, until] of lingering) {
      if (until < now) lingering.delete(id);
      // (The object's code tree is no longer drawn in the room; the lingering
      // window still times the landing burst above.)
    }
    // 🕰️ The clock's hands and figures, by this screen's own time: an hour hand, a minute hand, a thin red second hand that steps, and under the face the time in figures, to the second.
    if (roof && orbit <= 0.02 && !PLAIN_ROOF) {
      const c = CLOCK, t = clockDate, s = t.getSeconds(), m = t.getMinutes() + s / 60, h = (t.getHours() % 12) + m / 60;
      const z = c.z - c.r - 1.2 - (PLAIN_ROOF ? 0.45 : 0.14), gap = PLAIN_ROOF ? 0.32 : 0.03;
      // (A hand is a bar a unit long from its foot, drawn its own length and turned about the face's middle. Seen from the roof, south of it, clockwise is to the right.)
      draw(clockHands[0], c.x, c.y, z, 0, 0, c.r * 0.5, (h / 12) * Math.PI * 2);
      draw(clockHands[1], c.x, c.y, z - gap, 0, 0, c.r * 0.78, (m / 60) * Math.PI * 2);
      draw(clockHands[2], c.x, c.y, z - 2 * gap, 0, 0, c.r * 0.84, (s / 60) * Math.PI * 2);
      const k = c.r / 4.2; // (everything on the tower is as large as its face is)
      draw(labelModel(clockText), c.x, c.y - c.r - 2.6 * k, z, 0, 0, 7 * k);
      // 📋 The board, over the face and the wait's lamps, from under the tower's cap down (it stood under the time until the tower came down to eye level, 2026-11-28: under the time is now under the roof's edge): everyone with a body here, by handle, with their kills and their deaths, most kills first, six at the most. Large enough to be read from the roof through the zoom.
      {
        const rows = members.filter((m) => m.seat >= 0 && board[m.seat]).map((m) => ({ name: m.handle ? `@${m.handle}` : m.name || 'guest', k: board[m.seat][0], d: board[m.seat][1] })).sort((a, b) => b.k - a.k || a.d - b.d).slice(0, 6);
        rows.slice(0, 5).forEach((row, n) => draw(labelModel(`${row.name.slice(0, 14)}  ${row.k} k  ${row.d} d`), c.x, c.top - 1.4 - n * 1.5 * k, z, 0, 0, 5.5 * k));
      }
    }
    };
    drawThings2();
    const drawShadows = () => {
    section(2);
    filmActors = filmSample?.actors;
    bikes.forEach(b => {
      const type = boardType(b);
      if (b[5] >= 0 || !type) return;
      const render = () => drawBoard({ x:b[1], y:b[2], z:b[3], yaw:b[4],
        monowheel:{type, skates:isRollerSkates(b)} }, b[2] - CFG.eyeHeight);
      if (type === 'skateboard') return render();
      ringPickup(b[0],render);
      if (!(lensNow && projector.marks))
        draw(rideOutline(type,focusObject?.id===b[0]?2:0),b[1],b[2]-CFG.eyeHeight,b[3],b[4]*Math.PI/180);
    });
    // Bay signs hang high at the back.
    if (PLAIN_ROOF && roomKey === STAGE && inLab(eye)) for (const b of LAB_BAYS) {
      const at = { x: b.x, y: LAB.floor + 5.5, z: b.z + b.d / 2 };
      tags.push({ ...at, at, spans: [
        { text: 'bay ', color: THEME.head }, { text: String(b.k + 1) + '  ', color: THEME.number },
        b.owner ? { text: '@' + b.owner, color: THEME.key } : { text: 'open', color: THEME.string },
      ] });
    }
    // Moving bodies cast from their current pose onto any surface below them.
    const castActor = (boxes, x, y, z, yaw, pitch = 0, scale = 1, roll = 0) => {
      if (!casting || !boxes || Math.hypot(x - eye.x, z - eye.z) > shadowReach * zoom) return;
      if (bodyFlip) [x, y, z, yaw, pitch, scale, roll] = bodyFlip(x, y, z, yaw, pitch, scale, roll);
      for (const box of boxes) {
        if (Math.min(box.w, box.h, box.d) * scale < 0.025) continue;
        actorCasters.push({ box, x, y, z, yaw, pitch, scale, roll });
      }
    };
    drawActor = (made, x, y, z, yaw, pitch = 0, scale = 1, roll = 0, boxes = boxesOf(made)) => {
      draw(made, x, y, z, yaw, pitch, scale, roll, false);
      castActor(boxes, x, y, z, yaw, pitch, scale, roll);
    };
    if (flower) {
      const sparse = qualityLevel>0 || backend==='canvas2d' || Math.hypot(eye.x-.13,eye.z-5.73)>18*zoom;
      drawFlowerGarden(draw,flower,worldTime,flowerLight,!!reducedMotion?.matches,sparse);
      const parts = casting ? [] : null;
      const mouth = drawFlower((mesh,x,y,z,yaw,pitch,scale,roll) => {
        draw(mesh,x,y,z,yaw,pitch,scale,roll,false);
        if (!parts) return;
        const points = shadowPoints(mesh);
        parts.push({points, start:0, end:points.length, x,y,z,yaw,pitch,scale,roll});
      }, flower, worldTime, daylight || blueprint ? null : eye,
        {frame:flowerPaint,shaders:backend!=='canvas2d',pulse:flowerLight?.pulse,
          burn:flower.number && !blueprint && flowerBurn(smokeShown,eye,projector.forward,worldTime,
            sparse || !projector.card,!!reducedMotion?.matches)});
      drawFlowerFire(draw,flower,worldTime,mouth);
      if (parts?.length) playerCasters.push({distance:Math.hypot(eye.x,eye.z), parts});
    }
    if (blackout) blood.draw(draw,now,!!reducedMotion?.matches);
    if (closeKit) drawKit(draw,eye,projector,revolver,waveTick,now,shotAge,ownRaise,
      Math.hypot(me.vx||0,me.vz||0),!!reducedMotion?.matches,flashlightOn ? volumes : null);
    for (const z of survival?.foes || []) {
      if (blackout) drawBlackoutZombie(drawActor,z,waveTick,volumes,lightEye);
      else drawZombie(drawActor,z,waveTick,volumes);
      if (!blackout && (lockedOn ? focusObject?.id : aimHeadId) === 'zombie:' + z.id)
        lockedHead = {name:z.kind,hp:z.hp,max:z.max,x:z.x,y:z.y-.4,z:z.z};
    }
    if (roomKey === STAGE && eye.y < 0) for (const soldier of officePatrol?.soldiers || []) {
      const gesture = Math.max(0, 1 - (now - (soldierGesture.get(soldier.id) ?? -Infinity)) / 240);
      drawOfficeSoldier(drawActor,soldier,worldTime,Math.sin(gesture * Math.PI));
      if (lockedOn && focusObject?.id === 'soldier:' + soldier.id || !lockedOn && aimHeadId === 'soldier:' + soldier.id) {
        lockedHead = {name:'Office soldier',hp:soldier.hp,max:soldier.max,x:soldier.x,y:soldier.y-.4,z:soldier.z};
      }
    }
    posedLimb = (loose, flesh, limb, a, b, c) => {
      loose?.blendLimb(limb, a, b, c);
      fleshLimb(flesh, limb, a, b, c);
    };
    };
    drawShadows();
    const drawHeads = () => {
    section(3);
    // 👹 The heads that fly in at the stage: red, jawed, looking where they go, with a small bob.
    if (training?.rebuild) {
      const {x,y,z,progress} = training.rebuild;
      const apart = Math.round(15*(1-progress)**2);
      drawActor(droneFor((apart << 2) | 2,'rebuild'),x,y,z,(1-progress)*Math.PI,0,1.4);
    }
    for (const [id, hx, hy, hz, hyaw, kind, stage, age, biteSeat, hp,,droneName,lostFans=0] of heads) {
      if (isCat(kind)) {
        if (Math.abs(hz-eye.z) < 42) (trailArt ||= jungleArt()).cat(drawActor, kind, hx, hy, hz, hyaw, stage, worldTime, volumes);
        continue;
      }
      if (kind === 'practice-drone' || kind==='friendly-drone') {
        if ((lockedOn && focusObject?.id === 'head:'+id) || (!lockedOn && aimHeadId === 'head:'+id))
          lockedHead = {name:droneName || 'Drone', hp, max:1,x:hx,y:hy,z:hz};
        drawActor(droneFor(2 + (Math.floor(now/70) % 2),kind==='practice-drone' && training?.phase!=='victory' ? training?.phase : undefined,lostFans), hx, hy, hz, hyaw*Math.PI/180, 0, 1.4,lostFans ? damagedFlight(lostFans,now/1000).bank : 0);
        continue;
      }
      if (biteSeat != null) {
        const radius = ENEMIES[kind]?.stages?.[stage]?.r || ENEMIES[kind]?.r || ENEMIES.head.r;
        draw(biteWarning, hx, hy + radius + 0.36, hz, 0, 0, 1, 0, false);
      }
      const formed = formedEnemy(age);
      if (headInkOn && volumes) volumes.glint([hx,hy,hz],1.1,[1,.19,.38],.3*formed);
      if (formed < 1) draw(enemyArrivalMesh, hx, hy, hz, formed * 2.2, 0, 2 - formed);
      if (headInkOn) projector.ringed='rival';
      // Authored enemy meshes turn with their shared collision geometry.
      const own = kind ? enemyBody(kind, stage || 0) : null;
      if (own) {
        const frame = sourceFrame(own, worldTime);
          drawActor(filmSource(own, worldTime, frame.vertices), hx, hy - (bossBody(kind,stage)?.centerY ?? ENEMIES[kind].centerY ?? 0) * formed, hz, (hyaw * Math.PI) / 180, 0, formed, 0, frame.boxes);
        projector.ringed=false;
        continue;
      }
      // (Each its own: the jaw works, it rolls from side to side as it comes, the light inside it flickers through its eyes and mouth, and it leaves a trail of colour behind it.)
      const n = Number(String(id).replace(/\D/g, '')) || 0, t = now / 1000 + n * 0.37;
      const jaw = Math.sin(jawPhase(worldTime, n)) > 0 ? 1 : 0, hot = Math.sin(t * 23) > 0.2 ? 1 : 0;
      const y = hy + Math.sin(now / 130 + hx) * 0.06, yaw = (hyaw * Math.PI) / 180;
      drawActor(enemyHeads[jaw * 2 + hot], hx, y, hz, yaw, Math.sin(t * 2.3) * 0.18, 2.4 * formed, Math.sin(t * 3.1) * 0.35);
      projector.ringed=false;
      if (sparkles.length < 380 && Math.random() < 0.55)
        sparkles.push({ x: hx - Math.sin(yaw) * 0.4 + (Math.random() - 0.5) * 0.3, y: y + (Math.random() - 0.5) * 0.3, z: hz - Math.cos(yaw) * 0.4 + (Math.random() - 0.5) * 0.3,
          vx: (Math.random() - 0.5) * 0.4, vy: 0.3 + Math.random() * 0.5, vz: (Math.random() - 0.5) * 0.4, spin: (Math.random() - 0.5) * 8, born: performance.now(), life: 500 + Math.random() * 500, model: HEAD_TRAIL[(n + Math.floor(now / 90)) % HEAD_TRAIL.length] });
    }
    for (const d of drones)
      drawActor(droneModel(), d.x, d.y + Math.abs(Math.sin(now / 90 + d.id)) * 0.03, 0, (d.dir > 0 ? Math.PI : -Math.PI) / 2);
    filmActors = null;
    // 🔲 Hitboxes (`): every body in green, the band a stomper's feet must
    // fall through to bop it in pink, drones in cyan, ledge tops in white,
    // your own feet as a yellow mark. Drawn in front of the plane.
    if (debug && scheme) {
      const all = Array.from({ length: Math.max(players.length, seat + 1) }, (_, i) => (i === seat && me ? me : players[i]));
      draw(model(({ box }) => {
        const z = 0.75, t = 0.035;
        const bar = (x0, y0, x1, y1, c) => box((x0 + x1) / 2, (y0 + y1) / 2, z, Math.max(t, x1 - x0), Math.max(t, y1 - y0), 0.02, c, c, c);
        const frame = (x0, y0, x1, y1, c) => { bar(x0, y0, x1, y0, c); bar(x0, y1, x1, y1, c); bar(x0, y0, x0, y1, c); bar(x1, y0, x1, y1, c); };
        for (const p of all) {
          if (!p?.alive) continue;
          const feet = p.y - CFG.eyeHeight, low = ducked(p);
          frame(p.x - 0.4, feet, p.x + 0.4, feet + 1.9 - low, 0x3fb950);
          frame(p.x - BOP.reach, feet + BOP.low - low, p.x + BOP.reach, feet + BOP.high - low, 0xff3296);
        }
        for (const d of drones) {
          frame(d.x - 0.35, d.y, d.x + 0.35, d.y + DRONE.tall, 0x3fe0d0);
          frame(d.x - BOP.reach, d.y + DRONE.tall - 0.5, d.x + BOP.reach, d.y + DRONE.tall + 0.25, 0xff3296);
        }
        for (const b of ledges || []) bar(b.xMin, b.yMax, b.xMax, b.yMax, 0xffffff);
        if (me?.alive) { const feet = me.y - CFG.eyeHeight; bar(me.x - 0.12, feet - 0.02, me.x + 0.12, feet + 0.02, 0xffe066); }
      }));
    }
    paths = stats && me?.alive && !deckIn && !bare && !xr && !camera && !docked ? physicsDebug : null;
    flight = paths?.hop, ballPath = raxball?.phase === 'play' && paths?.ball;
    if (flight?.forecast || ballPath || paths?.duel) {
      const lines = flight?.forecast ? motionLines(me, flight, paths.fraction) : [];
      if (ballPath) lines.push(...ballLines(ballPath));
      if (paths.duel) lines.push(...saberLines(paths.duel));
      if (lensNow && projector.hudRuns) hudStrokes.project(lines,projector,layoutWidth,layoutHeight,1.5);
      else projector.draw(wireMesh(lines, eye, 0.011));
    }
    // 🔲 The hitboxes (the debugging layer: ` or the right stick clicked; 2026-11-29, @jeffrey: "can debug mode show the hitboxes on stuff?"): every volume the room's sums are done on, as lines in the world, each kind its own colour (hitboxes.mjs KINDS). Bodies as a round meets them (green) with the top of the column walls stop (lime); enemies as a round meets them (red) and how near they bite (orange); loose items' pickup rings (by item type); the walls (pale grey), fixed boxes (slate), ledges (blue), ceilings (purple), the roof's block (pale blue), round a roof the city's buildings, which only enemies meet (dark red), planets (amber), built things' parts (cyan) and targets (pink). The sizes are the room's own, read from where it reads them; nothing is measured off what is drawn.
    // (Lines are thin slats, wider the further off so they stay about a pixel or two; what stands still is built again only when it changes or the eye has gone half a metre.)
    if (hitboxes && stats && !bare) {
      const all = Array.from({ length: Math.max(players.length, seat + 1) }, (_, i) => (i === seat && me ? me : players[i]));
      const fixed = hitboxes.fixed || [];
      // ⏱️ (The lists handed in are new every frame, so what stands still is looked at again only a few times a second, or when the eye has gone half a metre: built every frame it was a hundred thousand corners a frame.)
      if (!wireKept || now - wireKept.at > 250 || Math.hypot(eye.x - wireKept.x, eye.y - wireKept.y, eye.z - wireKept.z) > 0.5) {
        const set = stillShapes({ fixed, objects: solidObjects, time: worldTime, half, open: hitboxes.open || null });
        if (!wireKept || wireKept.set !== set || Math.hypot(eye.x-wireKept.x,eye.y-wireKept.y,eye.z-wireKept.z) > .5) {
          const lines = shapeLines(set.filter(s=>s.kind!=='planet'),{eye,far:WIRE_FAR});
          wireKept = {set,x:eye.x,y:eye.y,z:eye.z,lines};
        }
        wireKept.at = now;
      }
      const set = wireKept.set;
      const hudWires = lensNow && projector.hudRuns;
      if (hudWires) {
        wireKept.chords ??= HudStrokes.chords(wireKept.lines, WIRE_PIECE);
        hudStrokes.projectFixed(wireKept.chords,projector,layoutWidth,layoutHeight);
      } else projector.draw(wireKept.made ??= wireMesh(wireKept.lines, eye));
      const movingLines = shapeLines(movingShapes({ players: all, heads, flower, items, eyes, fixed, from: eye, time:worldTime }), { eye, far: WIRE_FAR });
      if (hudWires) hudStrokes.project(movingLines, projector, layoutWidth, layoutHeight);
      else projector.draw(wireMesh(movingLines, eye));
      // 🪐 (A planet is drawn where the land's round puts it, so its ball is drawn there too: draw() moves it as it moves the planet.)
      for (const s of set) if (s.kind === 'planet' && Math.hypot(s.x - eye.x, s.y - eye.y, s.z - eye.z) - s.ball < WIRE_FAR * 4)
        draw(wireMesh(shapeLines([{ ...s, x: 0, y: 0, z: 0 }], { sides: 48 }), { x: eye.x - s.x, y: eye.y - s.y, z: eye.z - s.z }), s.x, s.y, s.z);
    } else wireKept = null;
    cut = projector.cut; // People are never looked through: a body stays whole.
    projector.cut = null;
    };
    drawHeads();
    section(4);
    filmActors = filmSample?.actors;
    // 🩸 Ragdolls, gibs, blood and splats (gore.mjs), stepped to now.
    {
      const t = performance.now(), dt = goreAt ? (t - goreAt) / 1000 : 0;
      goreAt = t;
      gore.step(dt, goreSolids(solidObjects), half, scheme ? null : slabOf(half));
      for (const g of gore.draws()) {
        if (blackout && g.part.startsWith('splat')) continue;
        const fig = g.seat === undefined ? null : fighterFor(g.seat, members.find(m => m.seat === g.seat));
        const m = fig?.[g.part] || goreModels[g.part];
        if (m) draw(m, g.x, g.y, g.z, g.yaw, g.pitch, g.scale, g.roll);
      }
    }
    // (Where each seat's held thing is: the hand's place, as the things themselves are drawn there, above.)

    // The death camera still has a first-person forearm. Keep the same
    // glass, controls and hit projection through the change of player life.
    const wristDisplays=[];
    wearerFaceVisible=false;
    function drawWatch(pose, mine, out, index=seat, frame=null) {
      const args = [pose.x, pose.y, pose.z, pose.yaw, pose.pitch, pose.scale, pose.roll];
      drawItem(wristSlab, ...args);
      if (!out && !(mine && wristOpen)) {
        const c=projector.project(pose.x,pose.y,pose.z,EYE_NEAR);
        if (!c || Math.abs(c.x)>1.2 || Math.abs(c.y)>1.2) return;
      }
      if (mine) wearerFaceVisible=true;
      // The case belongs to the body. The watch screen is private.
      const worn=gibLayer;
      gibLayer=null;
      const converting = mine && !replaying && deviceOut > 0 && deviceOut < 1;
      draw(converting ? launchFace(deviceOut, !reducedMotion?.matches && now - ventAt < 105 && takeoffCard(deviceOut) === takeoffCards.length - 1) : wristFace(mine, out, Math.hypot(pose.x-eye.x, pose.y-eye.y, pose.z-eye.z), zoom * pose.scale, now, frame), ...args);
      if (mine || frame) wristDisplays.push({x:pose.x,y:pose.y,z:pose.z,n:pose.n,seat:index, tab:mine?wristMenuTab:frame.tab, cols:mine?wristFaces.get('me')?.cols:remoteFaces.get(index)?.cols, shared:!!frame});
      if (!converting && mine && wristShown?.live && !xr && (wristFaces.get('me')?.cols || 0) >= TAPE_COLS) wristTapeInset(pose, wristShown.live, worldTime);
      gibLayer=worn;
    }
    const drawBodies = () => {
    filmActors = null;
    if (fallenWrist) {
      const fw = projector.forward;
      const arm = raisedWrist(eye, fw, projector.right, projector.up, projector.sx, projector.sy, wristMagnification, wristCursor, {...wristFrame,y:wristFrame.y-1.55*(1-deathWristRise),w:wristFrame.w*(.55+.45*deathWristRise)});
      wristDrawn = { ...poseAt(arm.center, fw.map(v => -v)), scale: arm.scale };
      const hand = wristHand(arm), figure = fighterFor(seat, self);
      draw(wristBand, ...arm.elbow, Math.atan2(projector.right[0], projector.right[2]));
      draw(figure.hand, hand.x, hand.y, hand.z, hand.yaw, hand.pitch);
      drawWatch(wristDrawn, true, true);
    }
    filmActors = filmSample?.actors;
    const riders = new Map(farHands.filter((h) => Number.isInteger(h.ride) && h.hands.length).map((h) => [h.ride, h])); // 🧍 by the seat each rides in
    const inRoom = Math.max(players.length, seat + 1);
    const showDrops = ship && !replaying && !blueprint && !xr && !reducedMotion?.matches;
    if (paintDrop && paintedBowl.tiles.size && host.scene.triangleCount < host.scene.maxTriangles * .9) {
      // Only this eye sees its falling pigment. Keep it out of replays,
      // mirrors, the other split screen and the shared stroke stream.
      projector.draw(model(({tri}) => fallingInk(paintedBowl, paintDrop, eye, tri)));
    }
    if (showDrops && returnStones && lensNow?.seaBend && (seaMix || returning)) {
      const shards = model(({tri}) => stoneShards(returnStones, lensNow.seaFront, lensNow.seaBend, tri));
      draw(shards,0,0,0,0,0,1,0,false);
    }
    for (const [i, drop] of drops) {
      const p = i === seat && me ? me : players[i];
      if (!showDrops || !p?.alive || p.life !== drop.life || worldTime < drop.start) drops.delete(i);
    }
    glassSelf = false; // 🪞 (this body is drawn through its own eye: the glass has it whole, after)
    for (let n = 0; n < inRoom + beyond.length; n++) {
      gibLayer=null;
      projector.ringed = false;
      glassHold = false;
      // (After the room's own: the people beyond it, each drawn as the seat they hold there.)
      const far = n >= inRoom ? beyond[n - inRoom] : null, i = far ? far.seat : n;
      let p = far || (i === seat && me ? me : players[i]);
      if (!p?.alive) continue;
      // A jumper at the lip can stand between the lens and the controls.
      // Omit nearby bodies only in the focused view, including a spectator's.
      if (readingBank && Math.hypot(p.x-camera.face.x,p.z-camera.face.z)<camera.back+CFG.playerRadius) continue;
      const form = !far && showDrops && p.reborn && p.skyEntry ? bodyForm(p.y-CFG.eyeHeight) : 1;
      if (!far && showDrops) {
        let drop = drops.get(i);
        if (p.skyEntry && !drop) {
          drop = {life:p.life, start:worldTime};
          drops.set(i,drop);
        }
        if (drop) {
          if (p.onGround && !drop.at) {
            drop.at = {x:p.x, y:p.y-eyeHeightOf(p), z:p.z, seat:i};
            drop.landed = worldTime;
          }
          const age = worldTime-drop.start, impact = drop.at ? (worldTime-drop.landed)/.95 : -1;
          if (impact >= 1 || (!drop.at && !p.skyEntry)) drops.delete(i);
          else {
            const at = drop.at || p, ground = drop.at?.y ?? bowlHeight(p.x,p.z,half);
            const lines = dropLines(at, Math.max(0,age), impact, ground, form);
            // Other players see the landing wave. Keep the returning view steady.
            if (i !== seat && impact >= 0 && impact < .45 && lensNow && !lensNow.bang) {
              const dot = v => (at.x-eye.x)*v[0]+(at.y-eye.y)*v[1]+(at.z-eye.z)*v[2];
              worldWaves.bang = [dot(projector.right),dot(projector.up),dot(projector.forward),5*impact/.45];
              lensNow.bang = worldWaves.bang;
            }
            draw(wireMesh(lines,eye,impact < 0 ? .0025 : .004,1),0,0,0,0,0,1,0,false);
          }
        }
      }
      if (!far && closeKit && i===seat) continue;
      if (!far && xr && xr.rideSeat === i) continue; // (🧍 the headset rides in this body's head: it is not drawn round the eye)
      if (p.bike && p.bikeTurn) p = { ...p, yaw: p.yaw + p.bikeTurn };
      if (!far && i===seat && gibWorld) gibLayer=gibFrame?.body;
      const member = far ? null : members.find(m => m.seat === i);
      const handle = far?.name?.startsWith('@') ? far.name.slice(1) : member?.handle;
      const f = fighterFor(i, far || member, handle);
      projector.ringed = !far && i !== seat && (i === tvSubject || ringTarget('seat:' + i) ||
        (matchInk && !bare && ballEffects.raxballRival(p) ? 'rival' : false));
      let base = p.y - CFG.eyeHeight + .61 * (p.proneT || 0) - (scheme ? ducked(p) : 0); // 🦆 a ducking body sits lower
      if (!far) lastPose.set(i, { x: p.x, base, z: p.z, yaw: p.yaw, pitch: p.pitch || 0, vx: p.vx || 0, vy: p.vy || 0, vz: p.vz || 0, at: performance.now() });
      const lay = boardLayNow = p.monowheel?.type === 'skateboard' ? boardLay(p, far ? 'far:' + (far.name || i) : i, now) : null;
      if (p.monowheel?.type === 'skateboard') base = p.y - eyeHeightOf(p);
      const boardGround = base;
      if (ship && p.boat) {
        const yaw = p.yaw*Math.PI/180, x = Math.sin(yaw), z = Math.cos(yaw);
        const height = d => waterSurface(course,p.x+d*x,p.z+d*z,p.y);
        const pitch = Math.atan(height(-.5)-height(.5));
        const lean = (p.vx*z-p.vz*x)*.025;
        drawItem(skimboard ??= model(skimboardGeometry),p.x,base,p.z,yaw,
          Math.max(-.45,Math.min(.45,pitch || 0)),1,Math.max(-.2,Math.min(.2,lean)));
      }
      if (p.bike && p.monowheel) drawBoard(p, base);
      boardLayNow = null;
      const watch = (i === seat && !far) ? equipped : p.wrist !== false;
      if (!watch) devicesSeen.delete(i);
      const skating = p.monowheel?.type === 'skateboard';
      const deckYaw = p.yaw * Math.PI / 180;
      const headLead = skating ? skateHeadLead(p) : 0;
      if (p.monowheel) {
        p = {...p, yaw:boardShoulderYaw(p)};
        base += boardDeckHeight(p.monowheel) - boardCrouch(p); // (🧎 B held on a skateboard: the trunk sinks, the legs fold to the deck)
      }
      // 👀 A head turns before its body (2026-12-10, @jeffrey: "heads don't really turn left or right"): where a body looks, its head looks at once, and the body comes round
      // after it only once the head has turned past 35° on it, on a spring, as people turn eyes, then head, then trunk. Facing where it goes when it moves, or where its gun
      // points when it holds one; not through its own eye, nor on a board, a wall, a balloon or mid-trick. (Its look stays the aim's: `lookYaw`.)
      const rim = p.obbyGrip && p.alive ? onRim(p.obbyGrip) : null;
      if (rim) p={...p,yaw:Math.atan2(rim.nx,rim.nz)*180/Math.PI,pitch:12-30*rim.effort};
      if (p.pole) p=polePose(p);
      const aimYaw = p.yaw;
      if (!rim && !p.bike && !p.monowheel && !p.balloon && !Number.isFinite(p.climbYaw) && (far || i !== seat || third)) {
        const held = !far && (gripOf.get(i) || items?.some(it => it.holder === i && it.kind === 'shoot'));
        const turned = bodyYawOf(far ? `far:${far.name || i}` : i, p, now, !!held || !!p.footTrick || Math.hypot(p.vx || 0, p.vz || 0) > 0.8);
        if (turned !== p.yaw) p = { ...p, yaw: turned, lookYaw: p.lookYaw ?? aimYaw };
      }
      const gaze = Math.max(-1.3, Math.min(1.3, wrapRad((aimYaw - p.yaw) * Math.PI / 180)));
      // 🌀 A spinning body is turned off its aim, head and all (spin.mjs): after the head's own turn is taken, so the head goes round with it.
      if (p.spinTurn && !p.bike) p = { ...p, yaw: p.yaw + p.spinTurn, lookYaw: (p.lookYaw ?? aimYaw) + p.spinTurn };
      const yaw = p.yaw * Math.PI / 180;
      // 👟 Through its own eye a body sees itself when it looks down: its trunk, arms and legs. The lens supplies the near face. A headset supplies its own hands.
      // 🎬 (A film looking out of this body's eyes, film/camera.mjs `eye`, sees it as a body sees itself: set back from the eye, no head, no name, its hands up in the picture.)
      const filmEye = !far && !!globalThis.raxFilmEye && member?.handle?.toLowerCase() === globalThis.raxFilmEye;
      const whole = !filmEye && !!(far || i !== seat || third || xr?.table || !me || (idleCamera && Math.hypot(eye.x - me.x, eye.y - me.y, eye.z - me.z) > 0.7));
      const loose = !far && (p.ragAmount ?? p.rag) ? livingRagPose(p, i, base, now, worldTime) : null;
      if (!far && !loose) livingDolls.delete(i);
      if (glassDrawing && !whole && !tileView) glassHold = glassSelf = true; // 🪞 (set back and headless, as through its own eye, is not how the glass shows it: below)
      if (whole || filmEye || (!xr && i === seat)) { // (🛹 on a board the rider looks down at its own legs and the deck)
        bodyFlip = whole || camera || orbit ? backflipPose(p, base) : eyeFlip;
        const distance = casting ? Math.hypot(p.x - eye.x, p.z - eye.z) / zoom : Infinity;
        const parts = distance <= shadowReach ? [] : null;
        if (parts) playerCasters.push({distance, parts, film:gibLayer && gibFrame});
        const castPart = (points, x, y, z, yaw, pitch, scale, roll, start = 0, end = points.length) => {
          if (bodyFlip) [x, y, z, yaw, pitch, scale, roll] = bodyFlip(x, y, z, yaw, pitch, scale, roll);
          parts.push({points, start, end, x, y, z, yaw, pitch, scale, roll});
        };
        const drawPart = (made, x, y, z, yaw, pitch = 0, scale = 1, roll = 0) => {
          if (form < 1) {
            const dx=x-p.x, dy=y-base-chest, dz=z-p.z;
            const k = growth(form, Math.hypot(dx,dy,dz));
            if (!k) return;
            x=p.x+dx*k; y=base+chest+dy*k; z=p.z+dz*k; scale*=k;
          }
          draw(made, x, y, z, yaw, pitch, scale, roll, false);
          if (parts) castPart(shadowPoints(made), x, y, z, yaw, pitch, scale, roll);
        };
        // 🕺 The rig (rigOf): where the body gives and leans this frame. The trunk, the head and the face are one piece, leaned and rolled about the feet and turned a little with the stride; the limbs hang from where that puts the hips and shoulders.
        let rig = rigOf(far ? `far:${far.name || i}` : i, p, now, far ? null : bankOf(p));
        if (far || i !== seat) {
          const armed = !far && items?.some(it => it.holder === i && it.kind === 'shoot');
          const firing = !far && shotFlashes.some(f => f.seat === i && now - f.at < 400);
          stepVitals(rig, i, armed, firing, p.health, now, p);
        }
        // 🛹 Getting on a board and off it are seen in the body (2026-12-19, @jeffrey: "custom walk on / walk off … animations"): the rig keeps when it last got on and off; the feet are put on the deck one after the other, the front one first, and the arms go out to the sides for balance and come back down. Off, the arms go out the same as the feet come to the ground.
        const riding = !!p.monowheel;
        if (rig.rode !== undefined && rig.rode !== riding) rig[riding ? 'onAt' : 'offAt'] = now;
        rig.rode = riding;
        const boardAge = (now - ((riding ? rig.onAt : rig.offAt) ?? -1e9)) / 1000, boardSettle = boardAge < BOARD_STEP.seconds ? 1 - boardAge / BOARD_STEP.seconds : 0;
        if (skating) {
          // 🏔️ The body stands out of the bank with the board, part of the way, and back over the tail when the stick is held back (2026-12-13, @jeffrey: "can we ad backleaning to skateboard").
          const f = direction(deckYaw * 180 / Math.PI), x = direction(deckYaw * 180 / Math.PI + 90), a = direction(p.yaw), r = direction(p.yaw - 90), back = lay.tip * 1.6;
          const nx = -f.x * (lay.along * .45 + back) - x.x * lay.across * .45, nz = -f.z * (lay.along * .45 + back) - x.z * lay.across * .45;
          rig = { ...rig, lean: rig.lean - .13 * (p.monowheel.lean || 0) + Math.atan(nx * a.x + nz * a.z), tilt: (rig.tilt || 0) + Math.atan(nx * r.x + nz * r.z) };
        }
        const writing = !far && writingHands.get(i);
        const edge = edgeIdle(rig.gait, p, now, worldTime, i,
          ship && !far && !loose && !writing && !xr && !p.filmWrist && !decks.includes(i) &&
          (i !== seat || !(docked || deviceOut || wristIn || deckIn || asleep)) &&
          !gripOf.has(i) && !items?.some(it => it.holder === i), reducedMotion?.matches);
        if (edge) rig = {...rig, lean:rig.lean+edge.lean, tilt:rig.tilt+edge.tilt};
        if (rim) rig={...rig,lean:.04+.05*rim.effort+.22*Math.sin(Math.PI*rim.vault),tilt:0,hip:0,amp:0,slide:0};
        const still = 1 - rig.amp, floorY = base + CFG.eyeHeight - eyeHeightOf(p); // (the ground under it: the feet stand there whatever the body's bob)
        // 👁️ Through its own eye the body is drawn where its head's eyes are the eye (2026-11-29): its eyes are 20 cm ahead of its neck, and its head goes forward and to a side as it leans, so the body is set back and aside by that much. Looking down, the chest is under the chin and the legs stride out in front. (The body stood with its middle on the eye: looking down was looking into the top of its own chest.)
        const eyeAt = [p.x, p.y, p.z]; // ⌚ (where this body's own eye is: its wrist's screen is turned to it)
        // (Looking down, the body goes further back still, up to twelve centimetres more at straight down, so the eye is never inside the top of its own chest and the near plane does not cut the shoulders open: 2026-11-30, @jeffrey: "when i look down the head still cuts off / clips".)
        const lookingDown = Math.max(0, Math.min(1, -(p.pitch || 0) / 80)), tuck = 0.12 * lookingDown * lookingDown;
        // (🎬 As the picture rises out of the eye for the device, device.mjs BEATS, the body comes forward from where the eye's own picture has it to where it is seen from outside, under the lens and while the head is not drawn, not all at once as the picture leaves the eye.)
        const setBack = !whole ? 1 : i === seat && !far && !replaying && deviceOut > 0 && deviceCam < 1 ? 1 - lens.rise : 0;
        if (setBack) { const a = direction(p.yaw), r = direction(p.yaw - 90), back = (EYE_AHEAD + tuck + Math.sin(rig.lean * 0.55) * CFG.eyeHeight) * setBack, aside = Math.sin(rig.tilt * 0.6) * CFG.eyeHeight * setBack; p = { ...p, x: p.x - a.x * back - r.x * aside, z: p.z - a.z * back - r.z * aside }; }
        // 😱 Falling off the roof it flails, for as long as it screams (the same word as the scream's: client.mjs, past the roof's own block and falling fast): the legs run on the air and the arms are thrown up over the head and beat, each on its own count.
        const surface = p.swimming ? waterAt(p) : -Infinity;
        const swimmingUnder = p.swimming && p.y < surface;
        const tread = p.swimming && treadOf(rig, p, surface, i);
        const flail = !cloudStage && roof && !p.bike && p.y < -2.6 && (p.vy ?? 0) < -8 ||
          ship && !p.seaTicks && p.vy<0 && fallDepth(p,TOWER_DROP,true)!==null;
        // 🦶 Where it stands (gait.mjs standOf): the trunk's foot, once it has bobbed, dipped and come down to its stride, and its two legs, each to a foot that is where it was put down. (On a bike, or flailing, it has no gait.)
        const wall = Number.isFinite(p.climbYaw) && !p.bike ? direction(p.climbYaw) : null;
        if (writing) {
          rig = {...rig, lean:rig.lean + writing.lean, tilt:rig.tilt + writing.tilt};
          base -= writing.sink;
        }
        const stand = standOf(rig, p, base, now, i, !!p.bike || flail || !!wall || !!rim, floorY, tread);
        if (!far && !asleep && p.alive && onBubbles) waterMotion.wade(i,stand.legs);
        if (!far && !asleep && p.alive && rig.gait.strike && rig.gait.heardAt!==now) {
          rig.gait.heardAt=now;
          const strike = rig.gait.strike;
          const wetStep = waterMotion.foot(p,rig.gait.feet[strike.side],strike.travel);
          if (i===seat) onFootfall?.(strike,wetStep);
        }
        base = p.sitting ? floorY - .51 : stand.base;
        const beat = Math.sin(rig.phase);
        const twist = beat * 0.11 * rig.amp + rig.hip * 0.3, trunkYaw = yaw - twist + headLead * .3 * Math.PI / 180;
        // 🧸 The trunk and the limbs are one skin (fleshFor, above): posed here, given each limb's joints below, drawn once they all are. (Through its own eye too: looking down, its chest and belly are under it.)
        const flesh = fleshFor(`${far ? `far:${far.name || i}` : i}:${f.key}`, f);
        const torso = loose?.blendFrame(loose.torso, p.x, base, p.z, trunkYaw, rig.lean, rig.tilt);
        if (torso) fleshPose(flesh, ...torso);
        else fleshPose(flesh, p.x, base, p.z, trunkYaw, rig.lean, rig.tilt);
        if (p.medallion) {
          const [x,y,z,turn,lean,tilt] = torso || [p.x,base,p.z,trunkYaw,rig.lean,rig.tilt];
          draw(goldChain ||= wornMedallion(), x,y,z,turn,lean,1,tilt,false);
        }
        fleshBreathe(flesh, rig, base, now, Math.max(0, -(p.pitch || 0)) * Math.PI / 180);
        if (flesh.hem) swingHem(flesh.hem, rig, now);
        // Only an outside camera needs clearance from the head. Leaning down
        // to draw moves the eye past that distance while it is still first person.
        const leavingEye = wristIn > 0 || (third && deviceCam < 1);
        const headed = i === seat && !far && me && leavingEye
          ? Math.hypot(rigView.eye.x - me.x, rigView.eye.y - me.y, rigView.eye.z - me.z) > 0.42 : whole;
        // The direct view sees the face inside the near plane. Mirrors and
        // shadows keep the whole head, with the same inward glance.
        if (worldWaves.firstPerson && i === seat && !far && !whole && !headed && !writing &&
            !wristIn && !readingDisplay && !seaMix && !watchOnly && !mirrored && !blueprint && !daylight && !p.skyEntry) {
          worldWaves.binocular = binocularView(me.lookPitch ?? me.pitch, nearZoom, focusFar, f.skin, reducedMotion?.matches);
          if (lensNow) lensNow.binocular = worldWaves.binocular;
        }
        const style = hairStyle(handle);
        const hair = far ? style?.mesh : liveHair(member, p, aimYaw * Math.PI / 180, headNod(p.pitch), rig.tilt, style);
        if ((mirrorDrawing || bankDrawing || deckReceiver) && !headed && !bodyFlip) {
          // The head mesh is rooted at the feet. Tilt it about the neck and lean
          // over the polished surface so the eyes can be seen past the chest.
          const nod = Math.max(0, -p.pitch * Math.PI / 180) * .9;
          const offset = .38 * Math.sin(nod) - 1.52 * Math.sin(nod);
          const x = p.x + Math.sin(trunkYaw) * offset, z = p.z + Math.cos(trunkYaw) * offset;
          const y = base + 1.52 * (1 - Math.cos(nod));
          if (bankDrawing) {
            bankReflection.add(f.head,x,y,z,trunkYaw,nod);
            if (hair) bankReflection.add(hair,x,y,z,trunkYaw,nod);
            bankReflection.add(liveFace(p, i, f, far, style),x,y,z,trunkYaw,nod);
          }
          for (const camera of [mirrorDrawing && mirrorView, deckReceiver && deckView]) if(camera) {
            camera.draw(f.head,x,y,z,trunkYaw,nod);
            if (hair) camera.draw(hair,x,y,z,trunkYaw,nod);
            camera.draw(liveFace(p, i, f, far, style),x,y,z,trunkYaw,nod);
          }
        }
        const aimPose = far ? 0 : (gripOf.get(i)?.raise || 0);
        let headLean = writing ? rig.lean : rig.lean * .55 + headNod(p.pitch) + AIM_HEAD.lean * aimPose;
        let headTilt = writing ? rig.tilt : rig.tilt * .6 + AIM_HEAD.tilt * aimPose;
        // 🎧 Loud in headphones, the head is thrown about by the loudness: the same throw, on the room's clock, as the room's own head box (hitboxes.mjs bodyBoxes), so where it is seen is where it is hit.
        const balance = rig.bank?.balance;
        if (balance && !writing) {
          headLean += .45*balance.fore;
          headTilt += .42*balance.across;
        }
        const warp = p.phones ? headWarp(p.loud, worldTime * HZ, p.seat ?? i) : null;
        // Hips stay across the deck. Look over the leading shoulder into the landing.
        let headYaw = skating ? deckYaw + headLead * Math.PI / 180 : gaze ? yaw + gaze : trunkYaw; // (👀 turned to where it looks, steady over the stride's twist)
        if (edge) {
          headLean += edge.nod;
          headYaw += edge.glance;
        }
        // 🦒 The head turns about the top of the neck, not about the feet (gait.mjs headOnNeck): leaned less than the trunk, it stays on it.
        const [nx, nb, nz] = headOnNeck(p.x, base, p.z, { yaw: trunkYaw, lean: rig.lean, tilt: rig.tilt }, { yaw: headYaw, lean: headLean, tilt: headTilt });
        let hx = nx + (warp?.x || 0), hb = nb + (warp?.y || 0), hz = nz + (warp?.z || 0);
        if (loose) [hx, hb, hz, headYaw, headLean, headTilt] = loose.blendFrame(loose.head, hx, hb, hz, headYaw, headLean, headTilt);
        const headSize = growth(form, .51);
        hb += chest*(1-headSize);
        // First person clips the head. The shop camera sees the same neck
        // transform, expression and moving hair from outside the body.
        if (gibLayer && hair && hair!==style?.mesh) filmCopies.set(hair,hair.slice());
        if (gibLayer && !headed) {
          let pose=[hx,hb,hz,headYaw,headLean,headSize,headTilt];
          if (bodyFlip) pose=bodyFlip(...pose);
          gibLayer.push([f.head,...pose],[liveFace(p,i,f,far,style),...pose]);
          if (hair) gibLayer.push([filmCopies.get(hair) || hair,...pose]);
          if (p.phones) gibLayer.push([phonesModel(model,p.phones),...pose]);
        }
        if (headed) {
          draw(f.head, hx, hb, hz, headYaw, headLean, headSize, headTilt, false);
          if (hair) draw(hair, hx, hb, hz, headYaw, headLean, headSize, headTilt, false);
        }
        else if (bodyFlip && (mirrorDrawing || bankDrawing || deckReceiver || (glassDrawing && !glassHold))) {
          const pose = bodyFlip(hx,hb,hz,headYaw,headLean,headSize,headTilt);
          reflect(f.head,...pose);
          if (hair) reflect(hair,...pose);
          reflect(liveFace(p,i,f,far,style),...pose);
          if (p.phones) reflect(phonesModel(model,p.phones),...pose);
        }
        // 🪞 The head is left out only for the eye that is in it. The glass sees the body from somewhere else, so there it keeps its head (and its eyes and phones) while the camera comes in to land. (2026-12-12, @jeffrey: "why does my head disappear when drone is close / if watching in mirror / while it is landing it pops off.")
        else if ((whole || tileView) && glassDrawing && !glassHold) {
          glassOnly(f.head, hx, hb, hz, headYaw, headLean, headSize, headTilt);
          if (hair) glassOnly(hair, hx, hb, hz, headYaw, headLean, headSize, headTilt);
          glassOnly(liveFace(p, i, f, far, style), hx, hb, hz, headYaw, headLean, headSize, headTilt);
          if (p.phones) glassOnly(phonesModel(model, p.phones), hx, hb, hz, headYaw, headLean, headSize, headTilt);
        }
        // (The cast stands after the glass's branch: between it and the `if (headed)` above, it took that branch's `else`, and a body with hair lost its head in every mirror. 2026-12-20, @jeffrey: "my head is missing from reflection also now")
        // 🌑 The hair casts with the head it is on: its cut at rest (the strands are moved in place each frame, and the shade's outline is kept by the mesh), which the sway never leaves by much.
        if (parts && hair && style?.mesh) castPart(shadowPoints(style.mesh), hx, hb, hz, headYaw, headLean, headSize, headTilt);
        if (parts) castPart(shadowPoints(f.head), hx, hb, hz, headYaw, headLean, headSize, headTilt);
        if (speech && !far && whole && headed && i === speaker) {
          const [dx, dy, dz] = turnedPoint([0, 1.62 * headSize, 0], headYaw, headLean, headTilt);
          const point = projectPart(hx + dx, hb + dy, hz + dz);
          if (point && Math.abs(point.x) < 1 && Math.abs(point.y) < 1) {
            speechAnchor = { point, headSize };
          }
        }
        const drawWearable = itemRenderer(draw, parts ? playerCasters : null, eye, zoom, shadowReach, parts);
        if (p.wings !== undefined) wornWings(drawWearable, p, far ? `far:${far.name || i}` : i, base, trunkYaw, rig.lean, now, !whole, writing?.weight || 0, rig.tilt);
        if (headed) draw(liveFace(p, i, f, far, style), hx, hb, hz, headYaw, headLean, headSize, headTilt);
        if (headed && p.phones) drawWearable(phonesModel(model, p.phones), hx, hb, hz, headYaw, headLean, headSize, headTilt);
        else if (p.phones && parts && !glassAlone && !approachOnly) {
          // The first-person camera hides the head, but its shadow still casts.
          const y = revealing ? revealHeight(revealing, hx, hb, hz) : hb;
          if (y !== null) castPart(shadowPoints(phonesModel(model, p.phones)), hx, y, hz, headYaw, headLean, headSize, headTilt);
        }
        // 🌊 …and the air about each cup is pushed by what plays in it (lens-host.mjs u.warble): this page's own ears side by side, anyone else's by the loudness the room passes on.
        if (headed && p.phones && !xr) {
          const own = (p.seat ?? i) === seat && earsEased, c = Math.cos(headYaw), sn = Math.sin(headYaw);
          for (const side of [1, -1]) {
            const push = own ? (side > 0 ? earsEased.left : earsEased.right) : (p.loud || 0) / 100;
            if (push < .03) continue;
            const at = projectPart(hx + side * .262 * c, hb + 1.56, hz - side * .262 * sn, 0.3);
            if (at && Math.abs(at.x) < 1.6 && Math.abs(at.y) < 1.6) warbleSeen.push([at.x, at.y, Math.min(1.2, 1.1 / at.depth), push * Math.min(1, 5 / at.depth)]);
          }
        }
        // Name tags are screen text drawn after the world (see below), so
        // they stay crisp and never fight the scene for depth.
        const tagY = base + 2.15 + (style?.lift ?? 0);
        if (!whole) { /* no tag over your own eye */ }
        else if (far) { if (far.name) tags.push({ label: far.name, seat: i, x: p.x, y: tagY, z: p.z, at: p }); }
        else if (i !== seat) tags.push({ seat: i, x: p.x, y: tagY, z: p.z, at: p, featured: i === tvSubject });
        const stride = p.bike ? 0 : rig.amp * (1 - rig.slide),
          right = direction(p.yaw - 90), ahead = direction(p.yaw);
        // (The hips' own right, turned with the legs; and where a point of the trunk is, so high and so far to a side, once it has leaned and rolled.)
        const hipDeg = (skating ? deckYaw * 180 / Math.PI + 82 : p.yaw) - rig.hip * 180 / Math.PI, hipRight = direction(hipDeg - 90), legYaw = hipDeg * Math.PI / 180;
        const onTrunk = (side, high) => ({ x: p.x + right.x * side + (ahead.x * Math.sin(rig.lean) + right.x * Math.sin(rig.tilt)) * high, y: base + high * Math.cos(rig.lean) * Math.cos(rig.tilt), z: p.z + right.z * side + (ahead.z * Math.sin(rig.lean) + right.z * Math.sin(rig.tilt)) * high });
        const heldGrip = !rim && !flail && !far && !riders.get(i) && gripOf.get(i);
        const fitting = p.tabFit && !heldGrip && !(i === seat && (deckIn || deviceOut || wristIn));
        const pull = watch && !xr && !reducedMotion?.matches
          ? p.paxPull ? paxPullPose(p.paxPull/PAX_PULL_TICKS)
            : fitting ? tabFitPose(p.tabFit/PAX_PULL_TICKS) : null
          : null;
        let clasp = null;
        const fidget = !far && i === seat && idleHands(rig.gait, p, now,
          !edge && !whole && !filmEye && !xr && !camera && !idleCamera && !orbit && !asleep && !replaying &&
          !reducedMotion?.matches && !loose && !wall && !flail && !writing && !docked && !deviceOut &&
          !p.tabFit && !p.paxPull && !deckIn && !wristIn && !p.filmWrist && !decks.includes(i) && !gripOf.has(i) && !items?.some(it => it.holder === i));
        let touchGlass = null;
        for (const side of [-1, 1]) {
          // (An arm swings by the stride's own count, against its own side's leg; going backwards it swings the other way round.)
          // Opposite hand and foot reach together, phased by metres climbed so tapes keep the motion.
          const reachBeat = wall ? side * Math.sin(p.y * 4.4) : 0;
          const swing = Math.sin(rig.phase + (side === 1 ? Math.PI : 0)) * (rig.back ? -1 : 1);
          const step = flail ? Math.sin(now / 55 + (side === 1 ? Math.PI : 0)) * 1.1 : swing * stride * 0.85 - (rig.ground ? 0 : 0.35);
          const armPitch = swimmingUnder ? -2.65 + 0.35 * Math.sin(now / 230 + side) : flail ? -2.5 + Math.sin(now / 47 + side * 1.9) * 0.75 : (ship ? -.09 : -.3) + swing * stride * .6 - rig.lean * .6 + Math.sin(now / 1100 + side) * .04 * still - (!ship && side === 1 ? (p.pitch * Math.PI) / 180 * 0.4 : 0);
          // 🦵 A leg: from the hip, where the trunk has put it, to the foot, which is where it was put down on the ground, or in the air on its way to its next step (gait.mjs); the knee bends the way the hips face. The shoe is flat while it stands, turned as it was set down, and toes down as it comes off the ground.
          const bone = (made, a, b2, render = draw) => { const dx = b2[0] - a[0], dy = b2[1] - a[1], dz = b2[2] - a[2]; render(made, a[0], a[1], a[2], Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz))); };
          const kickAge = worldTime - p.kickTick / HZ;
          if (!far && p.kickSide === side && kickAge >= 0 && kickAge < KICK.duration) {
            const root = onTrunk(.125*side,.74);
            const hip = [root.x,root.y,root.z];
            const rest = stand.legs?.[side === 1 ? 1 : 0] || {
              hip, knee:[root.x,root.y-LEG[0],root.z], ankle:[root.x,root.y-LEG[0]-LEG[1],root.z],
            };
            const leg = kickingLeg(rest,ahead,kickAge,!whole);
            posedLimb(loose, flesh, side === 1 ? 3 : 2, leg.hip, leg.knee, leg.ankle);
            drawPart(f.shoe,leg.ankle[0],leg.ankle[1]-.075,leg.ankle[2],yaw,leg.shoePitch);
          } else if (p.sitting) {
            const joint = (lateral, forward, y) => [p.x + right.x*lateral + ahead.x*forward, y, p.z + right.z*lateral + ahead.z*forward];
            const hip = joint(.13*side, 0, base+.74);
            const knee = joint(.33*side, .24, floorY+.17);
            const ankle = joint(-.11*side, .32, floorY+.1+(side > 0 ? .045 : 0));
            posedLimb(loose, flesh, side === 1 ? 3 : 2, hip, knee, ankle);
            drawPart(f.shoe, ankle[0], ankle[1]-.05, ankle[2], yaw-side*1.1);
          } else if (stand.legs) {
            const leg = stand.legs[side === 1 ? 1 : 0];
            posedLimb(loose, flesh, side === 1 ? 3 : 2, leg.hip, leg.knee, leg.ankle);
            drawPart(f.shoe, leg.ankle[0], leg.ankle[1] - 0.075, leg.ankle[2], leg.yaw, leg.pitch + Math.min(0.9, Math.max(0, leg.lift) * 3.2), 1, leg.roll);
          } else {
            // (Flailing, they run on the air; on a bike they hang under the hips.)
            const go = direction(hipDeg), hip = onTrunk(0.125 * side, 0.74), reach = flail ? Math.sin(now / 55 + (side === 1 ? Math.PI : 0)) * 0.34 : 0;
            const want = [p.x + hipRight.x * 0.125 * side + go.x * reach, Math.min(hip.y - 0.12, floorY + 0.075 + (flail ? 0.2 : 0)), p.z + hipRight.z * 0.125 * side + go.z * reach];
            let planted;
            if (p.monowheel?.skates) {
              const foot = rollerFoot(eyeAt[0], boardGround, eyeAt[2], deckYaw, p.monowheel.slope || 0, lay.bank, p.monowheel, side);
              want[0] = foot[0]; want[1] = foot[1]; want[2] = foot[2];
            } else if (skating) {
              const foot = skateFoot(eyeAt[0], boardGround, eyeAt[2], deckYaw, p.monowheel.slope || 0, lay.bank, lay.tip, p.monowheel, side, legYaw);
              want[0] = foot.ankle[0]; want[1] = foot.ankle[1]; want[2] = foot.ankle[2];
              if (p.onGround && !(side < 0 && p.monowheel.stroke)) planted = foot;
              else want[1] += boardDeckHeight(p.monowheel) - DECK_UP - .014;
            }
            // 🦶 A push (skateboard.mjs stroke): the back foot steps off beside the deck, down to the ground, back past the tail and up again.
            const stroke = side === -1 && !p.monowheel?.skates && p.monowheel?.stroke;
            if (stroke) {
              const sweep = Math.min(1, Math.max(0, (stroke - .1) / .7)), down = Math.min(1, 1.6 * Math.sin(Math.PI * Math.min(1, stroke / .9)));
              const along = .15 - .65 * sweep + .125; // (from where the foot stood, .125 behind the middle)
              want[0] += hipRight.x * along + go.x * .17 * down;
              want[2] += hipRight.z * along + go.z * .17 * down;
              want[1] -= (boardDeckHeight(p.monowheel) - .02) * down;
            }
            if (skating && boardSettle > 0) {
              const lift = footLift(boardAge, side);
              want[1] += lift;
              if (lift > .01) planted = undefined; // (in the air, the shoe follows the ankle)
            }
            if (wall) {
              want[0] += wall.x * 0.33;
              want[1] = floorY + 0.29 - 0.16 * reachBeat;
              want[2] += wall.z * 0.33;
            }
            if (rim) {
              const swing = reducedMotion?.matches ? 0 : Math.sin(p.obbyGrip.age*.2)*side;
              const tuck = rim.caught*(1-rim.vault), kick=.12+.14*swing+.1*rim.effort;
              want[0]-=ahead.x*kick*tuck;
              want[2]-=ahead.z*kick*tuck;
              want[1]+=tuck*(p.obbyGrip.n===1 ? .68 : .12+.09*swing+.16*rim.effort)
                +.32*Math.sin(Math.PI*rim.vault);
            }
            const [knee, ankle] = jointOf([hip.x, hip.y, hip.z], want, LEG[0], LEG[1], [go.x, 0.25, go.z]);
            posedLimb(loose, flesh, side === 1 ? 3 : 2, [hip.x, hip.y, hip.z], knee, ankle);
            if (planted) {
              const [nx, ny, nz] = planted.normal;
              drawPart(f.shoe, ankle[0]-.075*nx, ankle[1]-.075*ny, ankle[2]-.075*nz, legYaw, planted.pitch, 1, planted.roll);
            } else if (!p.monowheel?.skates) drawPart(f.shoe, ankle[0], ankle[1] - 0.075, ankle[2], legYaw, Math.min(0.9, (ankle[1] - floorY - 0.075) * 3.2));
          }
          const real = !far && riders.get(i)?.hands.find((h) => h.side === (side === 1 ? 'right' : 'left'))?.fingers[0][0];
          if (real) {
            const sx = p.x + right.x * 0.3 * side, sy = base + 1.4, sz = p.z + right.z * 0.3 * side;
            const dx = real.x - sx, dy = real.y - sy, dz = real.z - sz, length = Math.hypot(dx, dy, dz);
            if (length > 0.01) projector.draw(armBar, sx, sy, sz, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), length);
            continue;
          }
          // 💪 An arm: from the shoulder to the hand, which swings as it did; the elbow gives a little, behind it and out from the body, so the arm hangs bent as an arm does.
          const shoulder = onTrunk(0.27 * side, 1.27), S = [shoulder.x, shoulder.y, shoulder.z], hang = ARM[0] + ARM[1] - 0.05;
          const to = [S[0] - Math.sin(trunkYaw) * Math.sin(armPitch) * hang + right.x * 0.04 * side, S[1] - Math.cos(armPitch) * hang, S[2] - Math.cos(trunkYaw) * Math.sin(armPitch) * hang + right.z * 0.04 * side];
          const pole = (swimmingUnder || flail) ? [right.x * side, 0.2, right.z * side] : [-ahead.x + right.x * 0.5 * side, 0.1, -ahead.z + right.z * 0.5 * side];
          // Scull just below the surface. A raised watch or grip still takes priority.
          if (tread) {
            to[0] += (S[0] + right.x * side * tread.out + ahead.x * tread.forward - to[0]) * tread.weight;
            to[1] += (S[1] - tread.down - to[1]) * tread.weight;
            to[2] += (S[2] + right.z * side * tread.out + ahead.z * tread.forward - to[2]) * tread.weight;
            pole[1] -= .8 * tread.weight;
          }
          if (skating) {
            const lift = .08 * side * (p.monowheel.lean || 0);
            to[0] = S[0] + right.x * side * .34 + ahead.x * .13;
            to[1] = S[1] - .28 + lift;
            to[2] = S[2] + right.z * side * .34 + ahead.z * .13;
          }
          if (boardSettle > 0 && !flail && !wall) {
            const out = boardSettle * boardSettle * (3 - 2 * boardSettle) * Math.sin(Math.PI * Math.min(1, boardAge / .14) / 2);
            to[0] += right.x * side * BOARD_STEP.out * out; to[1] += BOARD_STEP.up * out; to[2] += right.z * side * BOARD_STEP.out * out;
          }
          if (wall) {
            to[0] = S[0] + wall.x * 0.35;
            to[1] = S[1] + 0.19 + 0.26 * reachBeat;
            to[2] = S[2] + wall.z * 0.35;
          }
          // ⌚ The left arm comes up to be read (2026-11-29): with its deck out (the room says whose: `decks`; this body's own as soon as it is asked for, and for as long as the eye is in at it) the forearm is brought across in front of the chest, the elbow out and low, the screen on it turned up to the wearer's own eye. It comes up and goes down over a fifth of a second or so.
          let up = 0;
          if (watch && side === -1 && !flail && !rim) {
            const mine = !far && i === seat, out = !far && (p.filmWrist || decks.includes(i) || (mine && deckIn && !replaying));
            rig.raise = (rig.raise || 0) + ((out ? 1 : 0) - (rig.raise || 0)) * Math.min(1, (rig.dt || 0.016) * 9);
            up = Math.max(rig.raise, mine && !replaying ? wristIn : 0); up = up * up * (3 - 2 * up);
            const { to: read, pole: low } = readingArm({ x: p.x, z: p.z, base, eyeHeight: CFG.eyeHeight, ahead, right });
            for (let k = 0; k < 3; k++) { to[k] += (read[k] - to[k]) * up; pole[k] += (low[k] - pole[k]) * up; }
            // 🎬 For the device (device.mjs BEATS) the watch is brought up as one looks at a watch, out along the line of sight and in the picture: up before it lifts off, down as it rises; up again to catch it, and down once it is on.
            let launch = mine && !replaying ? deviceArm(deviceOut) : !far ? deviceArm(devicesSeen.get(i)?.out || 0) : 0;
            if (pull) launch = pull.raise;
            if (launch > 0) {
              launch = launch * launch * (3 - 2 * launch);
              const seen = direction(p.lookYaw ?? p.yaw, p.lookPitch ?? p.pitch), look = mine ? rigView.forward : [seen.x, seen.y, seen.z], reach = deviceReach(eyeAt, look, [-right.x, 0, -right.z], mine ? 0.085 : 0.26);
              for (let k = 0; k < 3; k++) { to[k] += (reach.to[k] - to[k]) * launch; pole[k] += (reach.pole[k] - pole[k]) * launch; }
              up = Math.max(up, launch);
            }
          }
          // 🙌 Out of its own eye, a body's empty hands are held up where it sees them: low at the left and the right of the picture, the elbows down and out, riding its step a little (2026-11-29, @jeffrey: "if no gun is held then hands still appear … on left and right of screen … in fps pov"). They go where the eye looks, as a held thing does. The left one gives way to the wrist as that comes up.
          let ready = 0;
          // Empty hands on the boat swing from the shoulders, including
          // in the mirror. Working hands still follow their grip below.
          if (!ship && !skating && !whole && !far && (filmEye || (i === seat && me && me.alive !== false)) && !flail && !swimmingUnder && !wall && !xr) {
            // 🖥️ (In at a screen they go down out of the picture, as the gun does, and come back up as the eye leaves it: 2026-11-30, @jeffrey: the arm was drawn over the screen.)
            const lowered = docked || (deviceOut > 0 && (side === 1 || deviceOut >= DEVICE.eye)); // (🎬 and while the device goes out or comes back, device.mjs BEATS: down out of the picture before the picture leaves the eye, so it does not leave them hanging in it; back up once it is on the arm)
            rig[side === 1 ? 'readyR' : 'readyL'] = ready = (rig[side === 1 ? 'readyR' : 'readyL'] || 0) + ((lowered ? 0 : 1) - (rig[side === 1 ? 'readyR' : 'readyL'] || 0)) * Math.min(1, (rig.dt || 0.016) * (lowered ? 14 : 7));
            ready *= (1 - up) * (1 - (tread?.weight || 0));
            // (Placed from the eye the picture is drawn through and the way it looks, which move every frame: from the body's own yaw and pitch, which come in steps, the hands jerked against a smooth picture.)
            const fw = rigView.forward, rt = rigView.right, at0 = rigView.eye, step = Math.sin(rig.phase * 2 + (side === 1 ? 0 : 1.3)) * rig.amp * 0.014;
            const held = [at0.x + fw[0] * 0.46 + rt[0] * 0.31 * side, at0.y - 0.42 + fw[1] * 0.46 + step, at0.z + fw[2] * 0.46 + rt[2] * 0.31 * side], low = [right.x * side, -0.8, right.z * side];
            for (let k = 0; k < 3; k++) { to[k] += (held[k] - to[k]) * ready; pole[k] += (low[k] - pole[k]) * ready; }
          } else rig[side === 1 ? 'readyR' : 'readyL'] = 0;
          if (rig.bank && !wall && !writing && !docked && !up) {
            // Pump opposite the stepping foot uphill, spread the hands to
            // balance on a traverse or descent. Keep the elbows articulated.
            const {gx,gz} = rig.bank, load = Math.hypot(1,gx,gz);
            const slope = Math.hypot(gx,gz)/load;
            const front = (gx*ahead.x+gz*ahead.z)/load;
            const across = (gx*right.x+gz*right.z)/load;
            const pump = side*beat*Math.min(1,rig.amp*2+(rig.gait.moving ? .3 : 0));
            if (balance) {
              // Reach out on the low side and let the other elbow fold.
              const spread = side*.16*balance.brace-.36*balance.across;
              const reach = -.55*balance.fore;
              to[0] += right.x*spread + ahead.x*reach;
              to[1] += .12*balance.brace - side*.84*balance.across + .48*balance.sink;
              to[2] += right.z*spread + ahead.z*reach;
            }
            // Climbing lifts the hands. Standing on a steep tile alone
            // should leave the elbows hanging comfortably by the ribs.
            // (🧍 Standing still on the bowl's side too, not only on the boat: the hands stay down. 2026-12-19, @jeffrey: "when standing near side of pool can arm not go up to head".)
            const effort = Math.min(1,rig.amp*1.7+(rig.gait.moving ? .3 : 0));
            const reach = Math.max(0,front)*(.095*effort+.13*pump);
            const spread = side*(slope-Math.max(0,front))*.18*(.35+.65*effort);
            to[0] += ahead.x*reach + right.x*spread;
            to[1] += slope*(.10*effort+.13*pump) + side*across*.11;
            if (!whole) to[1] += Math.max(0,front)*.19*(1-lookingDown)*effort;
            to[2] += ahead.z*reach + right.z*spread;
          }
          if (fidget) fidgetArm(fidget, side, to, pole, S, ahead, right);
          if (edge && !up) edgeArm(edge, side, to, pole, S, ahead, right, whole);
          // 🙈 In its own eye a hand is kept low in the picture whatever the slope or the swell asks of it: no higher than a little over where the empty hands are held (2026-12-19, @jeffrey: "not obscure view in those idle animations").
          if (ready > 0) {
            const e = rigView.eye, u = rigView.up;
            const over = (to[0]-e.x)*u[0] + (to[1]-e.y)*u[1] + (to[2]-e.z)*u[2] + .42*u[1] - .10;
            if (over > 0) for (let k = 0; k < 3; k++) to[k] -= u[k] * over * ready;
          }
          // 🙋 An emote holds the arms (emotes.mjs): the hand where it says from the shoulder, the elbow its way, eased in and out; the room's clock says how far in it is.
          const emote = p.emote && !far && !flail && !wall && !p.bike ? p.emote : null;
          if (emote) {
            const t = worldTime - emote.at / HZ, w = emoteWeight(t, (emote.until - emote.at) / HZ) * (1 - up);
            const sight = direction(p.lookYaw ?? p.yaw, p.lookPitch ?? p.pitch), A = [ahead.x, 0, ahead.z], O = [right.x * side, 0, right.z * side], U = [0, 1, 0];
            const arm = w > 0 ? emoteArm(emote.name, side, t, [sight.x * A[0] + sight.z * A[2], sight.x * O[0] + sight.z * O[2], sight.y]) : null;
            if (arm) for (let k = 0; k < 3; k++) {
              to[k] += (S[k] + A[k] * arm.hand[0] + O[k] * arm.hand[1] + U[k] * arm.hand[2] - to[k]) * w;
              pole[k] += (A[k] * arm.pole[0] + O[k] * arm.pole[1] + U[k] * arm.pole[2] - pole[k]) * w;
            }
          }
          const grip = side === 1 ? heldGrip : !up && heldGrip?.supportHand;
          const began = p[side === -1 ? 'punchL' : 'punchR'];
          const age = worldTime - began / HZ;
          const punching = Number.isFinite(age) && age >= 0 && age < .36 && !grip && !far && !up && !p.bike && !p.balloon;
          if (punching) {
            const swing = age < .10 ? age / .10 : 1 - (age - .10) / .26;
            const weight = swing * swing * (3 - 2 * swing);
            const sight = direction(p.yaw, p.pitch);
            const aim = whole ? [sight.x,sight.y,sight.z] : rigView.forward;
            const lift = whole ? [0,1,0] : rigView.up;
            for (let k = 0; k < 3; k++) {
              const toward = S[k] + aim[k] * .56 + lift[k] * .24 - [right.x,0,right.z][k] * side * .13;
              to[k] += (toward - to[k]) * weight;
            }
          }
          // 🎐 A hand on a bell's cord goes where the cord is (bell-grip.mjs, pool-view.mjs): the right one.
          const cord = side === 1 && !far && !flail && p.bell && chimes?.[p.bell.n];
          if (cord) { const hand = bellHand(cord), at = bodyFlip ? bodyFlip.inverse().point(...hand) : hand; for (let k = 0; k < 3; k++) to[k] = at[k]; }
          // 🤾 A throw is swung through by the arm that had the thing (the right): up by the ear as it goes, then out along the look and down across the body (2026-12-19, @jeffrey: "throw animations"). The room lets go at the press, so the swing is the follow-through.
          const threw = side === 1 && !far && !flail && !up && !p.monowheel ? (now - (throwsAt.get(i) ?? -1e9)) / 1000 : -1;
          if (threw >= 0 && threw < THROW_SWING.seconds) {
            const swing = throwSwing(threw), sight = direction(p.yaw, p.pitch);
            const aim = whole ? [sight.x,sight.y,sight.z] : rigView.forward, lift = whole ? [0,1,0] : rigView.up;
            for (let k = 0; k < 3; k++) {
              const toward = S[k] + aim[k] * swing.out + lift[k] * swing.up - [right.x,0,right.z][k] * swing.across;
              to[k] += (toward - to[k]) * swing.weight;
            }
          }
          if (p.balloonGrip > 0 && !grip && !far && !flail) {
            const rope = balloons?.find(b => b.id === p.balloon)?.rope;
            if (rope) {
              const u = Math.max(0, Math.min(rope.length - 1, p.balloonGrip + side * 0.3));
              const a = rope[Math.floor(u)], b = rope[Math.ceil(u)];
              for (let k = 0; k < 3; k++) to[k] = a[k] + (b[k] - a[k]) * (u % 1);
              if (bodyFlip) [to[0],to[1],to[2]] = bodyFlip.inverse().point(...to);
            }
          }
          const torch=side===1 && !far && torchHands.has(i);
          if (torch && !rim && !p.bike) {
            if (whole) {
              to[0]=p.x+.37*right.x+.41*ahead.x;
              to[1]=p.y-.28;
              to[2]=p.z+.37*right.z+.41*ahead.z;
            } else {
              const {eye,forward,right,up} = rigView, origin=[eye.x,eye.y,eye.z];
              for (let k=0;k<3;k++) to[k]=origin[k]+.45*forward[k]+.32*right[k]-.46*up[k];
            }
          }
          reachGrip(to, heldGrip, side, 1 - up);
          if (p.pole) {
            const hand=poleHand(p,side);
            for (let k=0;k<3;k++) to[k]=hand[k];
          }
          // Keep each hand on its own piece of the rim as the shoulders
          // rise. The elbows point out and down under load.
          const rimHand = rim && rim.vault<.68;
          if (rimHand) {
            const [x,z,dy]=side===1 ? rim.right : rim.left;
            const contact=Math.min(1,(.68-rim.vault)/.24);
            to[0]+=(p.x+x-rim.x-.055*rim.nx-to[0])*contact;
            to[1]+=(base+rim.drop+dy+.028-to[1])*contact;
            to[2]+=(p.z+z-rim.z-.055*rim.nz-to[2])*contact;
            pole[0]=right.x*side-.6*ahead.x; pole[1]=-.85; pole[2]=right.z*side-.6*ahead.z;
          }
          // 🦴 The shoulder rides its collarbone (spine.mjs girdle): up as the arm goes up, forward as the hand goes ahead; the top of the trunk over it goes too.
          if (!attachedGrip(grip)) {
            const [rise, fwd] = girdle(to[0] - S[0], to[1] - S[1], to[2] - S[2], ahead.x, ahead.z, flesh.rc || 0);
            S[0] += ahead.x * fwd; S[1] += rise; S[2] += ahead.z * fwd;
            const kept = flesh[side === 1 ? 'girdleR' : 'girdleL'];
            if (kept) { kept[0] = rise; kept[1] = fwd; }
          }
          let fingertip = null, touchWrist = null;
          if (side === 1 && touchGlass && filmEye && p.filmWrist) {
            const { cursor, down, reach = 0 } = p.filmWrist;
            // Rest below the right bezel. Only the fingertip travels over the glass.
            const u = 1.22 + (cursor.x - 1.22)*reach, v = -1.40 + (cursor.y + 1.40)*reach;
            const [tl, tr, , bl] = wristCorners(touchGlass, down ? .0015 : .012);
            fingertip = tl.map((edge,k) => edge + (tr[k]-edge)*(u+1)/2 + (bl[k]-edge)*(1-v)/2);
            const back = rigView.right.map((v,k) => .43*v - .83*rigView.up[k] - .12*rigView.forward[k]);
            const span = .145 / Math.hypot(...back);
            touchWrist = fingertip.map((v,k) => v + back[k]*span);
            for (let k=0; k<3; k++) to[k] = touchWrist[k];
          }
          const stripping = side===1 && pull && clasp && !grip;
          let palmAxis;
          if (stripping) {
            const axis=[right.x,0,right.z], forward=[ahead.x,0,ahead.z];
            const center=[clasp.x,clasp.y,clasp.z];
            // Bend the hand inward at the wrist. Solve the sleeve to the cuff, not the fingertips.
            palmAxis=axis.map((x,k)=>x-.28*forward[k]-(k===1 ? .24 : 0));
            const offset=wristHand({elbow:palmAxis,wrist:[0,0,0]});
            const palm=[offset.x,offset.y,offset.z].map(v=>v*.57);
            const {eye} = rigView;
            const end=whole ? eyeAt.map((x,k)=>x+.14*axis[k]+.42*forward[k]-(k===1 ? .21+.19*pull.fall : 0))
              : [eye.x,eye.y,eye.z].map((x,k)=>x+.13*rigView.right[k]+.44*rigView.forward[k]
                  -(.07+.19*pull.fall)*rigView.up[k]);
            for (let k=0;k<3;k++) {
              const touch=center[k]+.05*clasp.n[k];
              const grasp=touch+(end[k]-touch)*pull.pull-palm[k];
              to[k]+=(grasp-to[k])*pull.reach;
              pole[k]+=(axis[k]-(k===1?1:0)-pole[k])*pull.reach;
            }
          }
          pole[1] -= elbowDrop(grip);
          const [elbow, wrist] = jointOf(S, to, ARM[0], ARM[1], pole);
          if (side === -1 && heldGrip?.support) {
            const contact = heldGrip.raise * heldGrip.reach * (1 - up);
            for (let k = 0; k < 3; k++) wrist[k] += (to[k] - wrist[k]) * contact;
          }
          if (touchWrist) for (let k=0; k<3; k++) wrist[k] = touchWrist[k];
          const lockK = filmEye ? up : side === -1 && !far && i === seat && !replaying && !xr ? wristK * wristK * (3 - 2 * wristK) : 0;
          const fw = rigView.forward;
          const raised = lockK ? raisedWrist(rigView.eye, fw, rigView.right, rigView.up, projector.sx, projector.sy, wristMagnification, wristCursor,
            filmEye ? { x: 0, y: -.04, w: 1.98, h: 1.72, depth: .44 } : wristFrame) : null;
          if (raised) {
            // Roll the forearm through the turn, settling square to the eye.
            const twist = 0.48 * Math.sin(Math.PI * lockK);
            for (let k = 0; k < 3; k++) {
              const arc = rigView.up[k] * twist;
              // Route the supporting sleeve under the lower-left bezel while reading.
              const elbowAt = filmEye ? raised.center[k] - rigView.right[k] * (WRIST.w*.74*raised.scale + .08)
                - rigView.up[k] * (WRIST.h*.82*raised.scale + .13) + fw[k]*.18 : raised.elbow[k];
              elbow[k] += (elbowAt - elbow[k]) * lockK - arc * 0.12;
              wrist[k] += (raised.wrist[k] - wrist[k]) * lockK + arc * 0.05;
            }
          }
          const attached = attachedGrip(grip);
          // Aim can extend beyond the resting arm length. End the sleeve at
          // the authored cuff so the glove stays joined at every pitch.
          if (attached) for (let k = 0; k < 3; k++) wrist[k] = grip.wrist[k];
          posedLimb(loose, flesh, side === 1 ? 1 : 0, S, elbow, wrist);
          const localWrist = watch && side === -1 ? wristPose({ elbow, wrist, head: eyeAt, left: [-right.x, 0, -right.z], raise: up }) : null;
          if (rimHand) {
            drawPart(f.fist,wrist[0]+.06*rim.nx,wrist[1]+.01,wrist[2]+.06*rim.nz,yaw);
          } else if (fingertip) {
            bone(f.pointingHand, wrist, fingertip, drawPart);
          } else if (attached) {
            const { x, y, z, yaw, pitch } = grip.pose;
            drawPart(closedHand(f, grip.socket), x, y, z, yaw, pitch, 1, grip.pose.roll || 0);
          } else {
            const bend=stripping ? elbow.map((v,k)=>v+(wrist[k]+palmAxis[k]*.3-v)*pull.reach) : elbow;
            const hand = wristHand({ elbow:bend, wrist });
            if (stripping && pull.grasp) {
              // The closed glove is shorter than the open hand. Keep its heel at the cuff.
              hand.x=wrist[0]+.57*(hand.x-wrist[0]);
              hand.y=wrist[1]+.57*(hand.y-wrist[1]);
              hand.z=wrist[2]+.57*(hand.z-wrist[2]);
            }
            if (blackout && side===-1) flashlight(drawPart,[hand.x,hand.y+.095,hand.z],yaw,-(p.pitch||0)*Math.PI/180);
            if (torch) drawTorch(drawPart,volumes,hand.x,hand.y,hand.z,torchTime,1,bodyFlip);
            drawPart(torch || punching || (stripping && pull.grasp) ? f.fist : f.hand, hand.x, hand.y, hand.z, hand.yaw, hand.pitch);
            if (stripping && pull.pull>0) {
              const mix=(a,b)=>a+(b-a)*pull.pull;
              drawPart(foldedWrist,mix(clasp.x,hand.x),mix(clasp.y,hand.y-.076),mix(clasp.z,hand.z),clasp.yaw,pull.pull*.4,.36);
            }
            if (punching && canvas.raxStats) {
              (punchHands ||= []).push({seat:i, side, firstPerson:!whole, spot:projectPart(hand.x, hand.y, hand.z)});
            }
          }
          // ⌚ The screen on that wrist (wrist.mjs): a band round the forearm, a casing over it and the face on the casing. Its grid is as fine as the eye is near (wristFace, below): sixteen squares across from over a metre off, and finer by steps as it is brought up or the eye goes in to it.
          if (pull && localWrist) clasp=localWrist;
          if (watch && side === -1 && !pull?.pull) {
            const turn = 0.62 * Math.sin(Math.PI * lockK);
            const normal = raised && fw.map((v, k) => -v * Math.cos(turn) + rigView.right[k] * Math.sin(turn));
            const localFace = raised ? mixPose(localWrist, poseAt(raised.center, normal), lockK) : localWrist;
            // Cross into world space at the strap. Only the tether's wrist
            // end turns with the arm once the drone has lifted off.
            const armTurn = bodyFlip;
            const worn = turnedWrist(localWrist, armTurn);
            const pose = raised ? turnedWrist(localFace, armTurn) : worn;
            bodyFlip = null;
            pose.scale = raised ? 1 + (raised.scale - 1) * lockK : 1;
            if (filmEye && p.filmWrist && !mirrorDrawing && !bankDrawing && !deckReceiver) {
              p.filmWrist.speaker = [pose.x, pose.y, pose.z];
              if (lockK > .92) touchGlass = {...localFace,scale:pose.scale};
            }
            if (!far && !xr && p.filmRadioPower > .03) {
              const at = projector.project(pose.x, pose.y, pose.z, .08);
              if (at && Math.abs(at.x)<1.6 && Math.abs(at.y)<1.6)
                warbleSeen.push([at.x, at.y, -Math.min(.8, .34/Math.max(.2,at.depth)), .48*p.filmRadioPower*(1-(camera?.flat || 0))]);
            }
            if (!far && i === seat) wristDrawn = lockK > 0 ? pose : null;
            // 🛸 With the device out this body's forearm is bare, here and in a tape of it; the device itself is drawn on its way, and not once it is behind the lens.
            // (Another body's device: told out, it leaves this forearm for the place told and hovers there, following; no longer told, it comes back. Shot down, it is gone at once and the forearm is bare until it has rebuilt, the last of which is seen: the casing grows back. An arm brought up to be read has its screen all the same.)
            const downLeft = !far && !replaying ? devicesDown?.get(i) || 0 : 0;
            const told = far || i === seat || replaying || downLeft > 0 ? null : devices?.get(i);
            let seen = !far && i !== seat ? devicesSeen.get(i) : null;
            if (seen && (downLeft > 0 || replaying)) { devicesSeen.delete(i); seen = null; }
            if (told && !seen) devicesSeen.set(i, seen = { out: 0, at: [told.x, told.y, told.z], f: [0, 0, 1] });
            if (seen) {
              if (told) {
                const to = [told.x, told.y, told.z], k = Math.hypot(to[0] - seen.at[0], to[1] - seen.at[1], to[2] - seen.at[2]) > 8 ? 1 : 1 - Math.exp(-camDt * DEVICE.follow), d = direction(told.yaw, told.pitch);
                seen.at = seen.at.map((v, a) => v + (to[a] - v) * k);
                seen.f = [d.x, d.y, d.z];
              }
              seen.out = deviceStep(seen.out, told ? 1 : 0, camDt, { rate: TRY.device ?? DEVICE.rate, still: !!reducedMotion?.matches });
              if (!told && seen.out <= 0) { devicesSeen.delete(i); seen = null; }
            }
            // 🚁 A body left standing while its owner looks on as a drone (Y held, Q, or the seat let go) has its watch out with them: that is the drone (2026-12-09, @jeffrey: "holding y to switch to drone now should like remove watch right").
            const parkedOut = !far && !replaying && !!members?.find((m) => m?.seat === i)?.idle;
            const away = (!far && i === seat && deviceOut > DEVICE.bare) || (seen && seen.out > DEVICE.bare) || (downLeft > 0 && !lockK) || parkedOut;
            if (!away) bone(wristBand, worn.on, armTurn ? armTurn.point(...elbow) : elbow, drawWearable);
            // 🎧 (The pair hear the watch over Bluetooth, phones.mjs phonesLink: no cord from the cup to the wrist.)
            const mine = !far && i === seat && !replaying;
            const fly = mine && deviceOut > DEVICE.bare ? deviceFlight(pose, projector.eye, projector.forward, deviceOut, [-right.x, 0, -right.z], null, lensOver || deviceOver(me, [projector.forward[0], projector.forward[2]])) : null;
            const pilotWrist = !far && !replaying && droneBody >= 0 && i === droneBody;
            let beaconTarget = fly?.at;
            if (pilotWrist && droneLocation) beaconTarget = [droneLocation.x, droneLocation.y, droneLocation.z];
            if (!beaconTarget && parkedOut && !downLeft) {
              const handle = members.find(m => m?.seat === i)?.handle?.toLowerCase();
              const peer = handle && eyes.find(d => !d.own && d.room === roomKey && d.name?.toLowerCase().endsWith('@' + handle));
              if (peer) beaconTarget = [peer.x, peer.y, peer.z];
            }
            if (beaconTarget && !downLeft) {
              const bearing = droneBearing(worn, beaconTarget, aimYaw);
              drawBeacon(worn, bearing, now);
              if (mine || pilotWrist) wristRange = bearing.distance;
            } else if (mine && deviceOut > 0 && !downLeft) wristRange = 0;
            // 💨 Its air as it lifts off (2026-12-12, @jeffrey: "pump more air out like steam particles out / when it lifts off"): a burst out of both sides as the blades open, then puff after puff pumped out and down under it for as long as it climbs, each rising and thinning as steam does.
            const pumping = fly && !venting && !replaying && deviceOut > previousOut && deviceOut > BEATS.blades[0] && deviceOut <= BEATS.climb[1] && now - ventPuffAt > 28;
            if (fly && (venting || pumping) && !reducedMotion?.matches) {
              ventPuffAt = now;
              for (let j = 0; j < (venting ? 16 : 3) && sparkles.length < 400; j++) {
                const side = j % 2 ? 1 : -1, speed = side * (venting ? .16 + .03 * j : .08 + .1 * Math.random()), back = (Math.random() - .5) * .22;
                sparkles.push({ model: ventMist, x: fly.at[0] + side * right.x * .046, y: fly.at[1] - .012,
                  z: fly.at[2] + side * right.z * .046, vx: right.x * speed - right.z * back, vy: venting ? .05 + j * .02 : -.22 - .12 * Math.random(),
                  vz: right.z * speed + right.x * back, fall: venting ? -.36 : -1.1, spin: side * .4, born: now, life: venting ? 260 + j * 22 : 380 + 160 * Math.random() });
              }
            }
            if (mine) ownDeviceAt = fly && deviceOut > DEVICE.bare ? { x: fly.at[0], y: fly.at[1], z: fly.at[2], at: performance.now() } : null;
            // 🪞 (The device out and its line are in the glass whatever of this body is; behind the lens, the eye's own camera, it is in the glass alone: 2026-12-09, @jeffrey: "the drone needs to be visible too … 3rd person drone and string".)
            const held = glassHold;
            if (fly) glassHold = false;
            if (fly && deviceOut > DEVICE.bare) drawDeviceLine('own', worn.on, fly, eye, projector.right, floorY);
            if (fly && !fly.hidden) {
              const air = { ...poseAt(fly.at, fly.n), scale: pose.scale };
              drawWatch(air, true, false);
              drawLegs(fly.legs, air);
              if (fly.unfold > 0.06) draw(deviceWing(fly.unfold, Math.floor(now / 40)), air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
            } else if (fly && glassDrawing) {
              const air = { ...poseAt(fly.at, fly.n), scale: pose.scale };
              glassAlone = true;
              draw(wristSlab, air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
              if (fly.unfold > 0.06) draw(deviceWing(fly.unfold, Math.floor(now / 40)), air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
              draw(deviceBelly(i), air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
              glassAlone = false;
            } else if (!fly && !away) drawWatch(pose, mine, !far && decks.includes(i), i, p.filmWrist ? { wearable: p.filmWrist, tab: p.filmWrist.tab } : !mine && !far && !replaying && wristFrames?.get(i));
            glassHold = held;
            // Keep tracking the airborne device, but keep its casing and
            // tether out of its own LIVE shot.
            if (seen?.out > DEVICE.bare && camera?.wristSeat !== i) {
              const g = deviceFlight(pose, { x: seen.at[0], y: seen.at[1], z: seen.at[2] }, seen.f, seen.out, [-right.x, 0, -right.z], deviceHover(seen.f), deviceOver({ x: eyeAt[0], y: eyeAt[1], z: eyeAt[2] }, [direction(p.yaw).x, direction(p.yaw).z]));
              if (!beaconTarget) drawBeacon(worn, droneBearing(worn, g.at, aimYaw), now);
              const air = { ...poseAt(g.at, g.n), scale: 1 + (DEVICE.seen - 1) * g.along };
              if (seen.out > DEVICE.bare) drawDeviceLine(i, worn.on, g, eye, [-seen.f[2], 0, seen.f[0]], floorY);
              if (away) drawWatch(air, false, false, i);
              drawLegs(g.legs, air);
              if (g.unfold > 0.06) draw(deviceWing(g.unfold, Math.floor(now / 40)), air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
              draw(deviceBelly(i), air.x, air.y, air.z, air.yaw, air.pitch, air.scale);
            } else if (downLeft > 0 && downLeft < DEVICE.reform && away) drawWearable(wristSlab, pose.x, pose.y, pose.z, pose.yaw, pose.pitch, 1 - downLeft / DEVICE.reform, pose.roll);

            if (mine && me) wristSeen = { ...worn, seat, from: { x: me.x, y: me.y, z: me.z, yaw: me.yaw } }; // (the arm's own wrist: the eye's way in goes by it)
            // 👆 Where your own watch is on the glass while it is worn, for a finger to tap it open (2026-12-01, @jeffrey: "tap / touch the users wrist when in first person"): the face's corners, in the picture's -1..1.
            if (mine && !raised) { const c = wristCorners(pose).map(point => projector.project(...point, EYE_NEAR)); wornSpots = c.every(Boolean) ? c : null; }
            bodyFlip = armTurn;
          }
        }
        // Keep pose and device updates above even when the skin is hidden.
        // Secondary cameras and transformed draws can see outside this view.
        const remote = far || i !== seat;
        if (remote && !parts && !filmActors && !roomRec && !bodyFlip && !revealing &&
            !glassDrawing && !mirrorDrawing && !bankDrawing && !deckReceiver && !hungNow.length &&
            projector.unseen(flesh.made, flesh.ox, flesh.oy, flesh.oz, flesh.yaw, 0, 1, 0)) continue;
        flesh.coarse = !!remote && !filmActors && !replaying && !xr && !camera?.focalLength &&
          qualityLevel >= 2 && coarseLimbs(Math.hypot(p.x-eye.x, base+1-eye.y, p.z-eye.z) / zoom, qualityLevel, flesh.coarse);
        const target = flesh.coarse
          ? (flesh.low ??= makeFleshMesh({}, f, flesh.pattern.low)) : flesh;
        const mesh = fleshMade(flesh, form, target);
        if (parts) {
          const skin = (start, end) => castPart(flesh.P, flesh.ox, flesh.oy, flesh.oz, flesh.yaw, 0, 1, 0, start, end);
          skin(0, flesh.pattern.trunk.length);
          for (let k = 0; k < flesh.pattern.limbs.length; k++) {
            if (!flesh.on[k]) continue;
            const { at, shadowRanges } = flesh.pattern.limbs[k];
            for (const [a, b] of shadowRanges) skin(at + a, at + b);
          }
        }
        const recorded = filmActors ? { ...packBodyPose(flesh), skin: skinOf(mesh) } : mesh;
        draw(mesh, flesh.ox, flesh.oy, flesh.oz, flesh.yaw, 0, 1, 0, false, recorded);
        bodyFlip = null;
      }
    }
    };
    drawBodies();
    gibLayer=null;
    // A LIVE shot through the host's eyes has no head to project. Anchor
    // the same word above center until the host is visible again.
    if (speech && (speechAnchor || liveCamera)) {
      const point = speechAnchor?.point ?? { x: 0, y: .3, depth: 1 };
      const unit = Math.max(1, Math.round(Math.min(W / 105, H / 80)));
      markSpeech(point, speechAnchor?.headSize ?? 0, liveCamera ? unit : Math.max(hud.unit, Math.round(Math.min(W, H) / 140)));
    }
    function markSpeech(point, headSize, u) {
      const x = Math.round(point.x * W / 2);
      const y = Math.round((point.y + .32 * headSize * projector.sy / point.depth) * H / 2) + 4 * u;
      const width = Math.floor((liveCamera ? W - 2 * hud.safeX : W * .64) / u) - 8;
      const rows = speechRows(speech, width);
      const widths = rows.map(row => row.at(-1).x + row.at(-1).w);
      const w = (Math.max(...widths) + 6) * u;
      const h = (rows.length * 11 + 3) * u;
      markers.push({ id: 'own-speech', mesh: model(({ rect, text }) => {
        rect(-x - w / 2 - u, y - u, 0.000006, w, h, speech.shade);
        rect(-x - w / 2, y, 0.000004, w, h, speech.back);
        rows.forEach((row, k) => {
          const top = y + h - (3 + 11 * k) * u;
          const left = x - widths[k] * u / 2;
          for (const { ch, x: offset, w, current, lit, ink } of row) {
            const cx = left + (offset + w / 2) * u;
            if (current) rect(-cx - (w + 1) * u / 2, top - 9 * u, .000003, (w + 1) * u, 10 * u, lit ? ink : speech.shade);
            if (!lit) text(ch, cx + u, top - u, .000002, u, speech.shade, true);
            text(ch, cx, top, 0, u, lit ? speech.shade : current ? PAPER : ink, true);
            if (current) rect(-cx - (w + 1) * u / 2, top - 10 * u, 0, (w + 1) * u, u, ink);
          }
        });
      }) });
    }
    projector.ringed = false;
    glassHold = false;
    // 🪞 In the glass a body seen through its own eye is whole, head and all, where it stands (tapeBody: as a wrist's tape draws one), and nowhere else.
    if (glassSelf && me && me.alive !== false) {
      const member = members.find(m => m.seat === seat);
      const style = hairStyle(member?.handle);
      tapeBody(glassOnly, me, seat, now, fighterFor(seat, member), 'glass', gripOf.get(seat), style,
        liveHair(member, me, me.yaw * Math.PI / 180, headNod(me.pitch), 0, style), worldWaves.binocular?.converge);
    }
    const drawDrones = () => {
    section(5);
    for (const [key, mark] of eyePaint) if (now-mark.born >= lensLife) eyePaint.delete(key);
    if (offlineEyes) for (const key of offlineEyes) eyePaint.delete(key);
    lostLens = roomKey===STAGE && watchOnly && !blueprint && !replaying &&
      offlineEyes?.has(globalThis.liveQR ? 'live' : self?.guestView && guestEyeKey(self.guestView));
    lensMark = roomKey===STAGE && watchOnly && self?.guestView && !blueprint && !replaying &&
      eyePaint.get(guestEyeKey(self.guestView));
    if (tvEye && !offlineEyes?.has('live') && roomKey === STAGE && !replaying && !episodeCamera &&
        drawGoldEye(tvEye, eye, windSeconds)) {
      if (!guestLive && !tvWall?.channels && tvEye.platforms?.length !== 0) tags.push({ guestEye: true, platforms: tvEye.platforms ?? ['tiktok'], label: 'Live', x: tvEye.x, y: tvEye.y, z: tvEye.z });
    }
    // The broadcast omits its own network echo. Reflect the actual lens pose
    // without putting a sphere, glint or name in front of the camera.
    const liveReflection = liveCamera && !offlineEyes?.has('live') && roomKey === STAGE && !replaying &&
      (glassDrawing || mirrorDrawing || bankDrawing || deckReceiver);
    if (liveReflection) {
      reflect(goldEyeMesh(20), eye.x, eye.y, eye.z, Math.atan2(f[0], f[2]),
        -Math.atan2(f[1], Math.hypot(f[0], f[2])), 1, 0);
    }
    // Guests using the same shot share one visible eye. It faces exactly
    // where their camera looks and never enters the list of piloted drones.
    if (liveReflection || (roomKey === STAGE && !watchOnly && self?.seat >= 0 && !replaying && !episodeCamera)) {
      const shown = new Map();
      for (const shot of guestLenses(members, i => i === seat ? me : players[i], windSeconds, half, offlineEyes)) {
        if (drawGoldEye(shot, eye, windSeconds, eyePaint.get(shot.key), liveCamera)) shown.set(shot.key, shot);
      }
      for (const m of members) {
        if (!m.guestView || m.seat >= 0 || m.handle) continue;
        const shot = shown.get(guestEyeKey(m.guestView));
        if (shot) tags.push({ guestEye: true, label: m.name || 'guest', x: shot.x, y: shot.y, z: shot.z, radius: shot.r });
      }
    }
    // 🚁 Piloted quadcopters, hovering with a small bob,
    // leaning into the way it goes (nose down ahead, banked to the side),
    // its rotors a blur, a light at the front, its name over it.
    {
      const now = new Map(eyes.map((d) => [d.name, d]));
      for (const [name, d] of dronesWere) if (!now.has(name)) burstColor(d.x, d.y, d.z, 22, DRONE_PUFF);
      dronesWere = now;
    }
    for (const d of eyes) {
      const reflectionOnly = d.mirrorOnly || (filmingEye && d.id === filmingEye);
      if (reflectionOnly && !glassDrawing) continue;
      const drawPart = reflectionOnly && glassDrawing ? glassOnly : draw;
      const yawR = (d.yaw * Math.PI) / 180, ahead = direction(d.yaw), side = direction(d.yaw - 90);
      const along = (d.vx || 0) * ahead.x + (d.vz || 0) * ahead.z, across = (d.vx || 0) * side.x + (d.vz || 0) * side.z;
      // It is never quite still: a hover's own small hunting, and the wind over
      // Los Angeles pushing it about (weather.mjs), each drone out of step
      // with the next. A fast one is steadier than one hanging in the air.
      // The air it flies in (air.mjs), where it is in the world: it leans
      // against what pushes it and rides what lifts it, as a small boat does.
      const seed = (d.name || '').length * 1.7 + (d.name || 'x').charCodeAt(0);
      const air = airAt(weather, d.x + (place?.x || 0), d.y, d.z + (place?.z || 0), Date.now() / 1000, { day: sun(phase()) });
      const pushAlong = air.x * ahead.x + air.z * ahead.z, pushAcross = air.x * side.x + air.z * side.z;
      // (Held level by its gyro: it floats, slowly, and leans only a little against the air.)
      const hunt = (rate, k) => Math.sin(now / rate + seed * k) * 0.008;
      const lean = d.own ? (d.cockpit ? 0 : -d.pitch * Math.PI / 180) : Math.max(-0.6, Math.min(0.6, along * 0.05 - pushAlong * 0.012 + hunt(1300, 1)));
      const bank = d.own ? 0 : Math.max(-0.6, Math.min(0.6, across * 0.05 - pushAcross * 0.012 + hunt(1100, 2)));
      const y = d.own ? d.y + (d.cockpit ? 0.22 : 0) : d.y + air.y * 0.03 + hunt(900, 3) * 3 - 0.05;
      // The first-person lens hangs under the nose. Looking up reveals the front rotors around it.
      const x = d.x - (d.cockpit ? ahead.x * 0.20 : 0), z = d.z - (d.cockpit ? ahead.z * 0.20 : 0);
      const suspended = d.suspension || d.cableAnchor; // Older takes named the rim as the mount.
      const bodyY = suspended ? d.y + 0.42 : y;
      if (suspended) {
        drawPart(cameraSlings, x, d.y, z, yawR, 0, 1, 0, false);
        drawPart(suspendedCamera, x, d.y, z, yawR, -d.pitch * Math.PI / 180, 1, -(d.roll || 0), false);
      }
      drawPart(droneFor(Math.floor(now / 40) % 2,undefined,d.lostFans), x, bodyY, z, yawR, lean, 1, -bank - (d.roll || 0) + (d.lostFans ? damagedFlight(d.lostFans,now/1000).bank : 0));
      if (d.boost > 0.04) drawPart(dronePlumes(d.boost), x, y, z, yawR, lean, 1, -bank - (d.roll || 0), false);
      if (!reflectionOnly && d.name) tags.push({ drone: true, label: d.name, color: 0x87dcdb, x: d.x, y: bodyY + 0.45, z: d.z, at: d, country: d.country });
    }
    filmActors = null;
    for (const d of departures) {
      const age = now - d.at;
      if (age < 0 || age >= DEPARTURE_MS) continue;
      const still = !!reducedMotion?.matches || !!xr;
      const trail = model(({box}) => departureTrail(box, age, handleInk(d.colors, 1), still));
      if (trail.length) draw(trail, d.x, d.y, d.z, 0, 0, 1, 0, false);
      if (!still && age < 560)
        draw(transportRing, d.x, d.y - 1.4 + age * .001, d.z, 0, 0, .3 + age * .0018, 0, false);
      const label = departureLabel(d.label, age, still);
      if (label.trim()) tags.push({ label, departure: d, x: d.x, y: d.y + .12, z: d.z });
    }
    // 🎯 Damage numbers: up and away from where the hit landed, then gone.
    const popNow = performance.now();
    for (let i = pops.length - 1; i >= 0; i--) if (popNow - pops[i].born > POP_MS) pops.splice(i, 1);
    for (const p of pops) {
      const k = (popNow - p.born) / POP_MS;
      tags.push({ label: p.label, x: p.x, y: p.y + 0.3 + k * 1.1, z: p.z, pop: true,
        color: p.crit ? 0xff4422 : p.attacker === seat ? 0xffe066 : 0xffffff });
    }
    projector.cut = cut;
    filmActors = filmSample?.actors;
    gibLayer=gibFrame?.fx;
    if (roof && !cloudStage && !ship) for (const m of streetMarks) draw(m.model, m.x, -TOWER_DROP + 0.04, m.z);
    for (const fx of roomKey !== STAGE || practice ? nadeEffects : []) {
      const phase = (worldTime * HZ - fx.start) / (fx.end - fx.start);
      if (phase < 0 || phase >= 1) continue;
      const { x, y, z } = fx.at;
      if (fx.effect === 'smoke') {
        const life = (fx.end - fx.start) / HZ;
        const parcels = smokeCloud(fx, phase * life, life);
        for (const [i, p] of parcels.entries()) {
          const far = (p.x - eye.x) * projector.forward[0] + (p.y - eye.y) * projector.forward[1] + (p.z - eye.z) * projector.forward[2];
          if (far < -p.size * .5) continue;
          if (projector.card || backend === 'canvas2d') {
            // Close up, the far half remains around the camera as it passes through the near half.
            const inside = Math.max(0, Math.min(1, 1.5 - Math.hypot(p.x - eye.x, p.y - eye.y, p.z - eye.z) / p.size));
            if (inside) smokeShown.push([far + p.size * .15, cloudCap(p.flow, p.density * inside * .5, true), p.x, p.y, p.z, p.size, 0]);
            smokeShown.push([far - p.size * .15, cloudCap(p.flow, p.density * (1 - .45 * inside)), p.x, p.y, p.z, p.size, 0]);
          } else {
            const puff = smokeModels[i % 3], roll = Math.sin(p.flow) * .25;
            draw(puff.lattice[p.size > SMOKE_NEAR * far ? 1 : 0][smokeLevel(p.density)], p.x, p.y, p.z, faceYaw, facePitch, p.size, roll);
          }
        }
      } else if (fx.effect === 'flash') {
        const scale = reducedMotion?.matches || xr ? .75 : .35 + 1.45 * (1 - phase) ** 2;
        const distance = Math.hypot(x - eye.x, y - eye.y, z - eye.z);
        draw(nadeFlash, x, y, z, .4, 0, Math.min(scale, distance * .22));
      } else if (fx.effect === 'bang') {
        const radius = BANG_RADIUS * (1 - (1 - phase) ** 2);
        draw(transportRing, x, y, z, 0, 0, radius, 0, false);
        if (phase < .68) {
          draw(transportRing, x, y, z, 0, Math.PI / 2, radius * .9, 0, false);
          draw(transportRing, x, y, z, Math.PI / 2, Math.PI / 2, radius * .9, 0, false);
        }
        if (!reducedMotion?.matches && !xr) {
          const dx = x - eye.x, dy = y - eye.y, dz = z - eye.z, distance = Math.hypot(dx,dy,dz);
          const dir = { x:dx/(distance || 1), y:dy/(distance || 1), z:dz/(distance || 1) };
          const cover = [...(roomKey === STAGE ? roofBoxes(half,STAGE,stageScheme,wave,waveElapsed) : []), ...objectBoxes(solidObjects,worldTime)];
          if (!cover.some(box => rayBox(eye,dir,box,distance) < distance - .025)) {
            const dot = axis => dx*axis[0] + dy*axis[1] + dz*axis[2];
            worldWaves.bang = [dot(projector.right), dot(projector.up), dot(projector.forward), radius];
            if (lensNow) lensNow.bang = worldWaves.bang;
          }
        }
      }
    }
    // One opaque mesh for all cans. Each reflection sees the same grains.
    aerosol = 0, reflectedMist = 0;
    const inVisor = roomKey===STAGE && seat>=0 && tracking && me.alive && !me.skyEntry &&
      !third && !headset && !docked && !deckIn && !replaying && !watchOnly && !blueprint && !submerged;
    const glass = visor.frame(now,inVisor ? eye : null,projector,me?.life);
    if (blueprint || roomKey !== STAGE) sprayCloud.clear();
    else if (sprayCloud.grains.length) {
      const cloud = model(({box}) => {
        aerosol = sprayCloud.draw(now, sprayHalf, box, glass);
      });
      if (aerosol) {
        draw(cloud,0,0,0,0,0,1,0,false);
        if (glassDrawing || mirrorDrawing || bankDrawing || deckReceiver) reflectedMist = aerosol;
      }
    }
    // 🌫️ The smoke is stepped here, in the air as it is where each puff is (as the drones feel it), in steps no longer than a twentieth of a second; a page that was away does not catch up.
    {
      const passed = Math.min(0.1, Math.max(0, (now - smokeAt) / 1000)), steps = Math.ceil(passed / 0.05) || 0, dt = steps ? passed / steps : 0;
      smokeAt = now;
      const clock = Date.now() / 1000, day = sun(phase());
      for (let i = smokes.length - 1; i >= 0; i--) {
        const s = smokes[i];
        if (now < s.born) continue;
        for (let n = 0; n < steps; n++) smokeStep(s, dt, airAt(weather, s.x + (place?.x || 0), s.y, s.z + (place?.z || 0), clock, { day }));
        if (smokeGone(s)) { smokes.splice(i, 1); continue; }
        // (It sways a little and does not turn right over, so its light side stays up; it is drawn as wide as it is.)
        const wide = 1.7 * s.size, far = Math.hypot(s.x - eye.x, s.y - eye.y, s.z - eye.z), thin = smokeDensity(s) * (s.opacity ?? 1) * (0.75 + 0.5 * Math.abs(s.spin) / 0.8), roll = Math.sin(s.age * 0.5 + s.spin * 9) * 0.3;
        if (projector.card) smokeShown.push([(s.x - eye.x) * projector.forward[0] + (s.y - eye.y) * projector.forward[1] + (s.z - eye.z) * projector.forward[2], s.model.clear[smokeStepOf(thin)], s.x, s.y, s.z, wide, roll]);
        else draw(s.model.lattice[wide > SMOKE_NEAR * far ? 1 : 0][smokeLevel(thin)], s.x, s.y, s.z, faceYaw, facePitch, wide, roll);
      }
    }
    for (let i = sparkles.length - 1; i >= 0; i--) {
      const s = sparkles[i],
        t = (now - s.born) / 1000,
        k = t / (s.life / 1000);
      if (k >= 1) {
        sparkles.splice(i, 1);
        continue;
      }
      // Up and outward, curling as they rise, shrinking to nothing (spray: straight up and down again, under gravity).
      const curl = s.flat ? 0 : s.spin * t;
      draw(
        s.model,
        s.x + (s.vx * Math.cos(curl) - s.vz * Math.sin(curl)) * t,
        s.y + s.vy * t - ((s.fall ?? 2.4) / 2) * t * t,
        s.z + (s.vx * Math.sin(curl) + s.vz * Math.cos(curl)) * t,
        curl,
        curl,
        1 - k * k,
      );
    }
    };
    drawDrones();
    const drawRounds1 = () => {
    section(6);
    // Rounds: carried forward from the last update by their velocity, with a
    // trail of where they have been (bends at every ricochet) fading behind.
    const live = new Set();
    for (const f of shotFlashes) if (f.beam && Number.isFinite(f.x) && !railTrails.some((t) => t.key === f.at)) railTrails.push({ key: f.at, at: now - Math.max(0, performance.now() - f.at), from: { x: f.x, y: f.y, z: f.z }, to: f.beam });
    for (let i = railTrails.length - 1; i >= 0; i--) if (now - railTrails[i].at > RAIL_TRAIL_MS) railTrails.splice(i, 1);
    for (const t of railTrails) {
      const age = now - t.at, dx = t.to.x - t.from.x, dy = t.to.y - t.from.y, dz = t.to.z - t.from.z, length = Math.hypot(dx, dy, dz);
      if (length < 0.05) continue;
      const d = [dx / length, dy / length, dz / length], yaw = Math.atan2(dx, dz), pitch = -Math.atan2(dy, Math.hypot(dx, dz));
      // (The core: whole for its first instant, then breaking up from the gun outward as it goes.)
      if (age < RAIL_CORE_MS) {
        const gone = Math.max(0, (age - RAIL_CORE_MS * .4) / (RAIL_CORE_MS * .6));
        for (let m = Math.floor(gone * length); m < length; m++) draw(shotMesh(railCore), t.from.x + d[0] * m, t.from.y + d[1] * m, t.from.z + d[2] * m, yaw, pitch, Math.min(1, length - m), 0, false);
      }
      // (The spiral: a spark every few centimetres turning round the line, opening out and shrinking as it dies; fewer sparks on an FF1.)
      const k = age / RAIL_TRAIL_MS, size = 1 - k * k, open = 0.1 + 0.22 * Math.sqrt(k);
      if (size < 0.05) continue;
      let u = [d[2], 0, -d[0]], ul = Math.hypot(...u);
      if (ul < 1e-4) { u = [1, 0, 0]; ul = 1; }
      u = u.map((v) => v / ul);
      const v = [d[1] * u[2] - d[2] * u[1], d[2] * u[0] - d[0] * u[2], d[0] * u[1] - d[1] * u[0]];
      const step = ff1Player ? 0.5 : 0.22, reach = Math.min(length, 48);
      for (let m = 0.4; m < reach; m += step) {
        const a = m * 2.6, c = Math.cos(a) * open, sn = Math.sin(a) * open;
        draw(shotMesh(railSpark), t.from.x + d[0] * m + u[0] * c + v[0] * sn, t.from.y + d[1] * m + u[1] * c + v[1] * sn + k * 0.25, t.from.z + d[2] * m + u[2] * c + v[2] * sn, a, 0, size, 0, false);
      }
    }
    for (const b of bullets) {
      live.add(b.id);
      const t = b.flown ? 0 : Math.min(0.1, since); // (rounds.mjs has already flown it to now)
      const at = { x: b.x + b.vx * t, y: b.y + b.vy * t, z: b.z + b.vz * t };
      let trail = trails.get(b.id);
      if (!trail) trails.set(b.id, (trail = []));
      const last = trail[trail.length - 1];
      if (!last || Math.hypot(last.x - at.x, last.y - at.y, last.z - at.z) > 0.35) trail.push(at);
      if (trail.length > 14) trail.shift();
      draw(shotMesh(tracer), at.x, at.y, at.z);
      trail.forEach((p, i) => {
        const k = (i + 1) / trail.length;
        draw(shotMesh(trailModels[Math.min(trailModels.length - 1, Math.floor((1 - k) * trailModels.length))]), p.x, p.y, p.z, 0, 0, 0.4 + 0.6 * k);
      });
    }
    for (const id of trails.keys()) if (!live.has(id)) trails.delete(id);
    // These sprites and shock fronts must face the playback camera.
    if (gibFrame && smokeShown.length) gibFrame.clouds=smokeShown.slice();
    gibLayer=null;
    if (bursts.length || rockets.length) drawRocketFight({rockets,bursts,tick:trainingTick,
      eye,camera:projector,draw,clouds:smokeShown,volumes,cheap:!projector.card || qualityLevel>=2,
      still:!!reducedMotion?.matches});
    gibLayer=gibFrame?.fx;
    for (const r of rockets) {
      if (isLauncher(r.weaponId)) continue;
      const yaw = Math.atan2(r.dir.x, r.dir.z), pitch = -Math.atan2(r.dir.y, Math.hypot(r.dir.x, r.dir.z));
      draw(shotMesh(rocket), r.x, r.y, r.z, yaw, pitch);
      draw(shotMesh(rocketFlame), r.x, r.y, r.z, yaw, pitch, 0.7 + 0.5 * Math.random(), 0, false);
      const key = r.id ?? rockets.indexOf(r), last = rocketLast.get(key);
      if (!last || Math.hypot(last.x - r.x, last.y - r.y, last.z - r.z) > 0.4) {
        const puff = { x: r.x - r.dir.x * 0.3, y: r.y - r.dir.y * 0.3, z: r.z - r.dir.z * 0.3, at: now };
        rocketSmoke.push(puff); rocketLast.set(key, puff);
      }
    }
    if (!rockets.length) rocketLast.clear();
    while (rocketSmoke.length && (now - rocketSmoke[0].at > ROCKET_SMOKE_MS || now < rocketSmoke[0].at || rocketSmoke.length > 160)) rocketSmoke.shift();
    for (const s of rocketSmoke) {
      const k = Math.min(0.999, (now - s.at) / ROCKET_SMOKE_MS);
      draw(shotMesh(rocketSmokes[Math.floor(k * rocketSmokes.length)]), s.x, s.y + k * 0.3, s.z, 0, 0, 0.7 + k * 1.3, 0, false);
    }
    // (The aim reticle is drawn on screen after the world; see below.)
    for (let i = effects.length - 1; i >= 0; i--) {
      const e = effects[i],
        age = (now - e.born) / 180;
      if (age > 1) effects.splice(i, 1);
      else draw(blast, e.at.x, e.at.y, e.at.z, 0, 0, (0.2 + age * 1.5) * (e.size || 1));
    }
    gibLayer=null;
    if (approachScene) approachClear = approachScene();
    // Keep HUD geometry out of the reflections. Submit them after the world panels.
    reflectionHold = true;
    filmActors = null;
    faceCorners = deckIn && wristDrawn && !xr ? wristCorners(wristDrawn, 0).map(v => projector.project(...v, EYE_NEAR)) : null;
    if (readingDisplay && lensNow) {
      // The sharp pass runs before the wide-angle lens. Locate the glass
      // in that flat picture and quantize its size to avoid churning textures.
      let corners = wristOpen && wristDrawn && wristCorners(wristDrawn, 0).map(sceneSpot);
      if (!wristOpen && camera?.face) {
        const f = camera.face, {across, up} = panelAxes(f);
        corners = [[-1, 1], [1, 1], [1, -1], [-1, -1]].map(([x, y]) =>
          sceneSpot([f.x, f.y, f.z].map((v,i) => v + across[i]*x*f.w/2 + up[i]*y*f.h/2)));
      }
      if (corners && corners.every(Boolean)) {
        const xs = corners.map(c => c.x), ys = corners.map(c => c.y);
        const left = Math.max(-1, Math.min(...xs)), right = Math.min(1, Math.max(...xs));
        const top = Math.min(1, Math.max(...ys)), bottom = Math.max(-1, Math.min(...ys));
        lensNow.glassBounds = [left, bottom, right, top];
        lensNow.detailCenter = [(left + right) / 2, (top + bottom) / 2];
        lensNow.fovea = Math.min(0.99, Math.max(0.125, Math.ceil(Math.max(right-left, top-bottom) * 4 + 0.25) / 8));
      } else {
        lensNow.glassBounds = [1, 1, -1, -1];
      }
    }
    faceBounds = faceCorners?.every(Boolean) ? (() => {
      const xs = faceCorners.map(p => p.x * W / 2), ys = faceCorners.map(p => p.y * H / 2);
      return { left: Math.min(...xs), right: Math.max(...xs), top: Math.max(...ys), bottom: Math.min(...ys) };
    })() : null;
    // HUD ink may cover the casing. Protect the exact same glass used for pointing.
    wristRect = faceBounds && { x: W / 2 + faceBounds.left, y: H / 2 - faceBounds.top,
      w: faceBounds.right - faceBounds.left, h: faceBounds.top - faceBounds.bottom };
    wristHitBox = (fallenWrist && deathWristRise>.9) || wristIn > .9 ? wristRect : null;
    // (A fingertip is broad and the worn watch small: its box is grown to at least twenty-two of the picture's pixels in each direction from its middle, and a little past its own edges.)
    wornHitBox = null;
    if (wornSpots && !deckIn) {
      const xs = wornSpots.map(p => W / 2 + p.x * W / 2), ys = wornSpots.map(p => H / 2 - p.y * H / 2);
      const cx = (Math.min(...xs) + Math.max(...xs)) / 2, cy = (Math.min(...ys) + Math.max(...ys)) / 2;
      const hw = Math.max(22 * hud.unit, (Math.max(...xs) - Math.min(...xs)) / 2 + 6 * hud.unit), hh = Math.max(22 * hud.unit, (Math.max(...ys) - Math.min(...ys)) / 2 + 6 * hud.unit);
      wornHitBox = { x: cx - hw, y: cy - hh, w: 2 * hw, h: 2 * hh };
    }
    wornSpots = null;
    // The lenses belong to the eye. Neither a replay nor a spectator
    // looking at the same body inherits them. The HUD remains clear.
    if (!sunglasses?.opacity) wearingSince=null;
    if (sunglasses?.opacity && worldWaves.firstPerson && !readingDisplay && !approachScene &&
        !spectator && !mirrored && !watchOnly && !daylight && !blueprint && !bare) {
      const member=members.find(m=>m.seat===seat) ?? self;
      const fighter=fighterFor(seat,member), style=hairStyle(member?.handle);
      const sprite=portraitFor(member?.handle,fighter,me.phones);
      const picture=reflectPortrait(sprite,patches=>
        liveFace({...me,sunglasses:undefined},seat,fighter,false,style,patches));
      wearingSince ??= now;
      worldWaves.shades=sunglassView(sunglasses,picture,projector.forward,reducedMotion?.matches,lamp,now-wearingSince);
      if(lensNow) lensNow.shades=worldWaves.shades;
    }
    // The pool's dye is behind the lenses. Keep it off the frames,
    // the reflection and the HUD, even as the water changes colour.
    if (course && !focusedBowl && !blueprint && !daylight && !approachScene) {
      const {ink,opacity} = poolShade(course.wash);
      const alpha=tvSubject >= 0 ? opacity * .4 : opacity;
      if (worldWaves.shades) worldWaves.shades.wash=[...rgb(ink),alpha];
      else {
        if (ink!==filterInk) {
          filterInk=ink;
          washFilter=model(({rect})=>rect(-1,-1,.00009,2,2,ink));
        }
        projector.overlay(washFilter,2,2,true,alpha);
      }
    }
    if (wristRect) hudPack.claim('wrist', wristRect);
    if (radial) {
      const { unit } = hud;
      const key = JSON.stringify([radial, W, H]);
      if (key !== ringKey) {
        ringKey = key;
        const { r, ry, cy } = ringGeometry(W, H, radial.bowl ? radial.items.length : 0);
        ringModel = model(({ rect: worldRect, text }) => {
          const rect = flip(worldRect);
          radialSlots(radial.items.length).forEach((slot, i) => {
            const label = radial.items[i],
              x = slot.x * r,
              y = cy + slot.y * ry + 4 * unit,
              w = (label.length * 6 + 5) * unit;
            if (i === radial.selected) {
              rect(x - w / 2 + unit, y - 10 * unit, 0.000004, w, 12 * unit, INK);
              rect(x - w / 2, y - 9 * unit, 0.000003, w, 12 * unit, 0xffe066);
              text(label, x, y, 0, unit, INK);
            } else if (radial.bowl) {
              rect(x - w / 2, y - 9 * unit, 0.000004, w, 12 * unit, INK);
              text(label, x, y, 0, unit, label.startsWith('$') ? 0x8deffa : PAPER);
            } else drawSpans({ rect, text }, phraseSpans(label), x, y, unit);
          });
          // The centre names what X (or a tap) does: build once there is a prompt.
          const centre = radial.ready
            ? hintSpans(input === 'touch' ? 'build' : input === 'keys' ? '{enter} build' : '[X] build', INK)
            : [{ text: radial.title.toLowerCase(), color: INK }];
          const w = (centre.reduce((n, c) => n + (c.badge ? 10 : c.text.length * 6), 0) + 8) * unit;
          rect(-w / 2 + unit, cy - 6 * unit, 0.000005, w, 13 * unit, INK);
          rect(-w / 2, cy - 5 * unit, 0.000004, w, 13 * unit, radial.ready ? 0xffe066 : PAPER);
          drawSpans({ rect, text }, centre, 0, cy + 5 * unit, unit, { shadow: null });
        });
      }
      hudPack.claim('radial', hudBounds(ringModel, W, H));
      projector.overlay(ringModel, W, H);
    }
    completedTrick = trickResult(trickNotice, trickConfirmed, seat, now);
    bopCombo = null;
    if (prompt && !xr) {
      const width = layoutWidth,
        height = layoutHeight;
      const { unit, safeX, safeY } = hud;
      // 📱 On a phone the line being said is typed beside send, over the keyboard (2026-12-20, @jeffrey: "just above keyboard next to send … is the proper way"), between it and clear (touch.mjs). The two caps stand on the keyboard's top edge while it is up (client.mjs, visibleHeight), so the line is read where the thumbs are and the chat stands on it, as a chat's line does. It wraps upward, short of the caps; the count of letters left is over its end, and only once few are (over the caps it made one box of the line and the caps, which the packer then moved off the screen). With no keyboard up the caps are at the screen's foot, where the body's own readout is, and the line is the top one as it is with keys.
      const saying = !bare && !!chat?.open;
      const sendCap = saying && touchButtons.find((b) => b.name === 'send'), clearCap = saying && touchButtons.find((b) => b.name === 'clear');
      const byKeys = sendCap && clearCap && height - (sendCap.y + sendCap.h) * pixel > 80 * pixel
        ? { left: Math.ceil((clearCap.x + clearCap.w) * pixel / unit + 4) * unit, right: sendCap.x * pixel - 4 * unit, top: sendCap.y * pixel, middle: (sendCap.y + sendCap.h / 2) * pixel }
        : null;
      const columns = byKeys
        ? Math.max(8, Math.floor((byKeys.right - byKeys.left - 5 * unit) / (6 * unit))) // (the bubble at the caret is five pixels wider than a letter)
        : Math.max(12, Math.min(48, Math.floor((width - 2 * safeX - 16) / (6 * unit))));
      const wrap = (line) => line.match(new RegExp(`.{1,${columns}}`, 'g')) || [''];
      const cursor = now % 1000 < 500 ? '_' : ' ';
      const pad = input === 'pad';
      const title = prompt.target
        ? `${prompt.target.code ? '$' + prompt.target.code : prompt.target.geometry.name} v${prompt.target.version} > v${prompt.target.version + 1}`
        : 'aesel';
      // The cursor is a wireframe block (CARET marks its column); the
      // ring's phrase keeps the blinking underscore.
      const CARET = '\u0000';
      const writing =
        prompt.text.slice(0, prompt.cursor) +
        (radial ? cursor : CARET) +
        prompt.text.slice(prompt.cursor);
      // 💬 Chat types on the same top line as a build, with a message bubble
      // where the build has its cube (2026-11-15).
      const said = saying ? chat.text.slice(0, chat.cursor) + CARET + chat.text.slice(chat.cursor) : '';
      const bubbleSpans = (l) => {
        const at = l.indexOf(CARET);
        if (at < 0) return [{ text: l, color: THEME.text }];
        return [
          { text: l.slice(0, at), color: THEME.text },
          { block: true, bubble: 0x9be7a0, beat: Math.floor(now / 300) % 4 },
          { text: l.slice(at + 1), color: THEME.text },
        ].filter((x) => x.block || x.text);
      };
      const caretSpans = (l) => {
        const at = l.indexOf(CARET);
        if (at < 0) return [{ text: l, color: THEME.text }];
        return [
          { text: l.slice(0, at), color: THEME.text },
          { block: true, wire: builder ? 0x3fb950 : 0xff6b6b, turn: Math.round(now / 33) * 0.033 * 1.6 },
          { text: l.slice(at + 1), color: THEME.text },
        ].filter((x) => x.block || x.text);
      };
      const named = (o) => (!ship && o.code ? `$${o.code}` : o.name || o.geometry?.name || "object");
      const verb = holding && (holding.noodle ? 'bop' : { shoot: 'shoot', poke: 'poke', throw: 'throw', spraypaint: 'spray' }[holding.item] || 'use');
      const sprayHint = !spraying ? null : spraySight?.adjusting ?
        (pad ? 'D-pad up/down size, left/right turn' : input==='touch' ? 'up/down size, left/right turn' : 'wheel size, left/right turn') :
        pad ? '[LT] nozzle' : input==='touch' ? '2nd finger for nozzle' : `RMB nozzle  {l} ${washNozzle(sprayCan.id).name}`;
      const carry = holding && !isLauncher(holding.id) && !docked && !deckIn && !wristPreview
        ? revolver ? revolverHint : spraying ? sprayHint : holding.item === 'chalk'
          ? pad ? '[RT] draw' : third && freeCursor && pointerSource==='mouse' ? 'drag a chalk path' : 'drag to draw'
          : pad
          ? `[RT] ${verb} / [X] drop`
          : input === 'touch'
            ? null
            : verb === 'shoot' ? 'click or {f} fire / {x} drop' : `click or {f} ${verb} / {x} drop`
        : null;
      const drawing = chalkMode
        ? pad
          ? `chalk ${chalkMode.text}: hold [RT] draw / [X] build / [B] cancel`
          : `chalk ${chalkMode.text}: hold c / enter build / esc cancel`
        : null;
      // 🤖 A lab bay says what can be done there, to whoever is looking: its builders are told how to prompt, anyone else whose it is.
      const bayOffer = (o) => holding?.item === 'shoot' ? 'drop gun to build' : labBuilder(myHandle)
        ? input === 'touch' ? 'tap the ring to build here' : pad ? 'aim here to build' : '{g} build a bot here'
        : `only @${LAB_BUILDERS.join(' and @')} build here`;
      const touchTargeting = input === 'touch' && pointerSource !== 'mouse';
      const lockVerb = holding?.item === 'shoot' ? 'hunt' : 'watch', padLock = '[RB] ' + lockVerb;
      const trackHint = holding?.item === 'shoot' ? '{tab} hunt nearest' : '{caps} watch nearest';
      const pickupHint = (it) => Math.hypot(it.x-me.x,it.y+.16-me.y,it.z-me.z)>pickupReach(it)
        ? 'walk up' : touchTargeting ? 'tap to grab' : pad ? '[RT] grab' : '{f} grab';
      const focusGun = hatchesOpen && !gunEquipped && focusTargetable && items.find(it=>it.id===focusObject?.id && it.kind==='shoot' && pickupAvailable(it));
      const whose = (o) =>
        o.bay !== undefined ? bayOffer(o) : o.panel || o.screen || (o.wall && !o.far)
          ? touchTargeting ? 'focus' : pad ? `${spectator ? '[X]' : '[RB]'} go in` : '{f} go in'
          : focusGun ? pickupHint(focusGun)
          : (isCat(o.kind) || (survival && o.id?.startsWith('zombie:'))) && Math.hypot(o.x-eye.x,o.z-eye.z)<9 ? ''
          : focusTargetable ? touchTargeting ? 'tap to ' + lockVerb : pad ? padLock : trackHint
          : pad && o.id === removableBuild ? '[RB] + hold [B] remove'
          : !o.aimTarget && !o.wall && owner && o.owner === owner && !pad && !touchTargeting && holding?.item !== 'shoot' ? '{g} change' : '';
      const confirming = focusObject && removeArmed === focusObject.id ? '{delete} again to remove' : null;
      // Locked on, the top-right controls become the lock's own, row for
      // row in the hand in use (2026-11-08).
      const stoneHint = name => focusObject.rider ? 'watching '+focusObject.rider
        : focusObject.id.startsWith('panel:drift-carts-')
        ? input==='touch' ? 'hold + drag / low to drift' : pad ? '[LS] steer / [RT] gas / [LT] drift' : '{w}{a}{s}{d} steer / {space} drift'
        : name==='COP' || cabinetAt(focusObject.id)
        ? input==='touch' ? 'tap or drag to fire' : pad ? '[LS] aim / [RT] fire / [BACK] leave' : '{←}{↑}{↓}{→} aim / {space} or click to fire'
        : name==='Island Crisis'
        ? pad ? '[LS] move / [RS] aim / [RT] fire' : '{w}{a}{s}{d} move / click to fire'
        : input === 'touch' ? 'left stick to walk' : pad ? '[LS] walk / [BACK] leave' : '{w}{a}{s}{d} or arrows to walk\ndrop .oskie or Ctrl/Cmd+O';
      const screenHint = docked && focusObject
        ? focusObject.id === 'panel:no-paint'
          ? touchTargeting ? named(focusObject) : pad ? '[B] No / [A] Paint\n[BACK] leave' : '{n} No / {p} Paint'
          : focusObject.jukebox
          ? [named(focusObject), stoneHint(named(focusObject))].join('\n')
          : [named(focusObject),
            ...(touchTargeting ? [focusObject.panel ? 'tap to select' : ''] : [
              ...(pad ? ['[LS] look / [L3] 2x zoom'] : []),
              pad ? '[RS] point / [A] or [RT] select' : focusObject.panel ? '{enter} or click to select' : '',
              pad ? '[B] leave' : '{esc} leave',
            ])].filter(Boolean).join('\n')
        : null;
      const warpOffer = spectator && focusObject?.peerWarp && input !== 'touch'
        ? (pad ? '[B] warp to drone' : '{b} warp to drone') : null;
      const lockHint = lockedOn && focusObject
        ? [
            `${lockVerb}ing ${named(focusObject)}`,
            touchTargeting ? 'tap ground to release' : pad ? '[RB] release' : '{tab} release',
            ...(warpOffer ? [warpOffer] : []),
          ].join('\n')
        : null;
      // What the highlighted object offers ([B] remove, [RB] unlock, its
      // name and owner) is drawn at the object itself (2026-11-03); the
      // corner keeps only the general hint.
      const objectHint = screenHint || (lockHint
        ? lockHint
        : confirming
          ? confirming
          : focusObject
            ? `${named(focusObject)}${focusObject.wall || focusObject.aimTarget ? '' : ` v${focusObject.version}`}\n${warpOffer || whose(focusObject)}`
            : null);
      const localOffer = !watchOnly && focusObject && !docked && !deckIn && !freeCursor && !radial && !prompt.open && !saying
        ? warpOffer || confirming || (lockedOn && capsMode && pad ? '[RB] release' : lockedOn && !capsMode ? (pad ? '[B] release' : input === 'touch' ? 'release' : '{esc} release') : whose(focusObject)) : null; // (🎮 on a pad with auto-lock on, RB tapped lets it go)
      objectHintSpans = localOffer && !held.context?.saber && !held.context?.rocketFight ? hintSpans(localOffer, THEME.text) : null;
      // In the car the floor comes first: before paint, and on touch too.
      const waterHint = basement && me && (me.boat ? 'move to row / jump to swim'
        : me.y < POOL.level + 2 && berths.some(b => Math.hypot(me.x-b.x,me.z-b.z)<0.86) ? 'jump to board'
        : me.swimming ? 'look down and swim to dive' : null);
      // 🧭 What can be done here and now is said under the crosshair, as a thing aimed at says its offer: the water, a world panel's press, what is in the hand when it is no gun (a gun's keys are over its card). The corner keeps only a mode's own (locked on, in at a screen, chalk, the lift). The floor's paint and the build key are on the wrist's list, not standing in a corner (2026-12-03).
      const panelPush = panels.some((p) => p.cursor) ? (input === 'touch' ? 'tap to select' : pad ? '[A] or [RT] select' : '{enter} or click to select') : null;
      const here = waterHint || panelPush || (carry && !showCardKeys ? carry : null);
      if (!watchOnly && !objectHintSpans && here && !(localOffer ? null : objectHint) && !prompt.open && !saying && !radial) objectHintSpans = hintSpans(here, THEME.text);
      const hint = (localOffer ? null : objectHint) || drawing || (car
          ? pad ? '[DV] tap a floor / hold for roof or B1' : '{enter} pick a floor'
        : null);
      const building = jobs.find((j) => j.owner === owner) || jobs[0];
      const elapsed = building
        ? Math.max(0, Math.floor((Date.now() - building.startedAt) / 1000))
        : 0;
      const progressCode =
        building?.code
          ?.replace(/,/g, ',\n')
          .split('\n')
          .filter(Boolean)
          .slice(-3)
          .flatMap(wrap)
          .slice(-3) || [];
      const cancel = pad ? '[B] cancel' : locked ? '{esc} cancel' : 'click to move / {esc} cancel';
      // A KidLisp wall in the crosshair: its source, highlighted, in the panel.
      const wallCode =
        !prompt.open && !building && focusObject?.wall && focusObject.source
          ? focusObject.source
              .split('\n')
              .filter((l) => l.trim())
              .slice(0, 6)
              .flatMap(wrap)
              .slice(0, 7)
          : null;
      // The legend only joins the plain hint, never a panel.
      // A mode (locked on, aiming at a build, chalk) shows its own controls
      // in place of the general legend. Carrying is not one, nor is aiming at
      // something to pick up: with a gun in hand or in the crosshair you still
      // walk, jump and build, so the legend stays and the item's line joins it.
      const moded = !!(objectHint || drawing || carry);
      // Time the introductory and ride controls from seating and mounting.
      if (legend && me?.alive) seatedAt ??= now; else if (!me) seatedAt = null;
      if (me?.monowheel) bikedAt ??= now; else bikedAt = null;
      // (Only looking at a thing, a screen among them, is not a mode either: the legend stays and the thing's line joins it. Locked on or gone in, its own controls take over.)
      const itemOnly = !drawing && (!objectHint || (!lockedOn && !docked));
      const showLegend = legend && (!moded || itemOnly) && !spectator && !wallCode && !prompt.open && !building;
      const returnToKeys = showMouseLookShortcut && !bare && !prompt.open && !saying;
      // Restore the movement reminder whenever steering stops, including while drifting in a current.
      if (me?.alive) {
        const steering = held.logical?.includes('LS') || held.keys?.some(k => ['KeyW','KeyA','KeyS','KeyD'].includes(k));
        if (steering || (!me.swimming && (Math.hypot(me.vx || 0, me.vz || 0) > .4 || me.onGround === false))) movedAt = now;
        if (!me.swimming && me.onGround === false && (me.vy || 0) > 1) tried.jump = true;
        if ((me.crouchT || 0) > .5) tried.duck = true;
      }
      const still = now - movedAt > STILL_MS;
      const learning = now - (seatedAt ?? now) < INTRO_MS;
      const campfire=obby?.song==='fire' && (me?.obbyRide || nextFirePad(obby,seat,me)) && obby;
      const footLines = movementHints(me, input, { still, learning, tried, campfire, equipped:equipped && !me?.paxPull, locked:lockedOn,
        touchScheme:touch?.scheme, stickless:!!PROFILES[padLayoutShown()] });
      if (trial && !self?.signedIn && tvMode && input === 'pad' && learning && footLines.length && !debugHold)
        footLines.push('hold [BACK] + [START] title');
      introRows = !race?.mine && showLegend && !bare && !returnToKeys && !scheme && !me?.trampolineBeat &&
        !asleep && !saying && !radial && !docked && !replaying && !crib && !chalkMode && !car && !gate && !screenCursor &&
        !(wristIn > 0.6) && !deckIn && !wristPreview && seatedAt !== null && footLines.length
        ? footLines.map((line) => colourRow(hintSpans(line, THEME.text))) : null;
      const atGlass = !docked && !lockedOn && !spectator &&
        (focusObject?.jukebox || focusObject?.id === 'panel:pool-panel');
      const rows = bare
        ? []
        : returnToKeys ? [[{ cap: 'click to look', color: mouseLookHovered ? THEME.verb : THEME.text }]] // (a button, bottom right. 'lock mouse' named the mechanism; the call names what the click gives, as a browser game's "click to play" does. 2026-12-02, @jeffrey)
        : saying
        ? wrap(said).map(bubbleSpans)
        : wallCode
        ? [
            [
              { text: `$${focusObject.code}`, color: THEME.verb },
              { text: ` kidlisp on the wall - ${focusObject.size || ''}`, color: THEME.dim },
            ],
            ...(focusObject.colored?.()?.slice(0, 7).map((l) => clipSpans(l, columns)) ||
              wallCode.map((l) => animateSpans(codeSpans(l), now))),
          ]
        : prompt.open
        ? [
            // The typed line first, on the 2D prompt's own grid, so the text
            // stays put across the trip in and out of the paper.
            ...wrap(writing).map((l) => (radial ? phraseSpans(l) : caretSpans(l))),
            // Whether a builder listens is the cursor's colour; a revision
            // still names what it revises.
            ...(prompt.target ? [[{ text: title, color: THEME.verb }]] : []),
            ...(prompt.message ? wrap(prompt.message).map((l) => [{ text: l, color: THEME.number }]) : []),
            // Typing, {enter} follows the cube on its line and {esc} sits
            // top-right (both small, drawn below); the ring and a running
            // build keep their own row.
            ...(radial || prompt.busy
              ? [
                  hintSpans(
                    radial
                      ? radial.bowl && input==='keys'
                        ? W < 240*hud.unit ? 'click / type $code' : 'click / arrows + {enter} / type $code'
                        : radial.kidlisp
                          ? input==='touch' ? 'tap a piece to place it' : '[A] place / [B] back'
                      : input === 'touch'
                        ? 'tap a choice / centre builds / outside undoes'
                        : '[A] choose / [X] build / [B] undo'
                      : cancel,
                    THEME.dim,
                  ),
                ]
              : []),
          ]
        : input === 'touch'
        ? (focusObject && !atGlass && !held.context?.noPaint && !handleActive ? [[{ text: named(focusObject), color: THEME.verb }]] : [])
        : [
              // The controls for the hand in use, until the player has played
              // a while (H, on the keys, brings them back).
              // ⌚ In at the wrist, every key for the hand in use, and under them the wrist's own (always shown there: it is a different way of holding the controls). This is where the whole list lives now; walking, the corner holds none of it (2026-12-03).
              ...(((wristIn > 0.6 && wristTab === 'radio') || crib) && !xr && input !== 'touch' && !scheme?.legend && me?.alive && !replaying ? legendRows(crib && !(wristIn > 0.6) ? 'keys' : input, held, me?.monowheel ? rideLegend(me) : LEGEND).filter((row) => !stage || !row.some((span) => /paint|build/.test(span.text || ''))) : []),
              ...(crib && sunglasses !== undefined && !xr && !replaying ? [hintSpans(sunglasses ?
                '/shades cycle sunglasses  /shades off' : 'Gib Shop  sunglasses  '+SUNGLASSES_COST+' bops', THEME.dim)] : []),
              ...(wristIn > 0.6 && !xr ? legendRows(input === 'touch' ? 'keys' : input, held, WRIST_LEGEND) : []),
              // (A game's legend is its whole hint, and stays; a board's keys stand a few seconds after getting on.)
              ...(showLegend && !(wristIn > 0.6 && !xr) && (scheme?.legend || (!crib && me?.monowheel && now - (bikedAt ?? -Infinity) < BIKE_KEYS_MS)) ? legendRows(input, held, scheme?.legend || rideLegend(me)) : []),
              // 🧭 (Looking on as a drone, locked on, in at a screen, chalk in hand or riding the lift: none of it is said here any more. A mode's keys stand at the foot of the screen (footRows), what is locked on or aimed at says its keys under the crosshair (crossRows), 2026-12-03, @jeffrey: "should go too".)
            ];
      const modeLines = (text, lead) => text.split('\n').map((l, i) => i === 0 && lead && text.includes('\n') ? [{ text: l, color: THEME.verb }] : colourRow(hintSpans(l, confirming ? 0xff6b6b : THEME.text)));
      const sayHere = !watchOnly && !bare && !returnToKeys && !saying && !prompt.open && !wallCode && !(input === 'touch' && !spectator);
      if (spectator) dronedAt ??= now; else dronedAt = null;
      // 🚁 A drone: its keys at the foot for INTRO_MS after it is one (the three short rows, each key lit while down), and the way into a body while there is one to take. What it aims at or is locked on to says its keys under the crosshair.
      const droneRows = spectator && sayHere ? [
        ...(now - (dronedAt ?? now) < INTRO_MS && input !== 'touch' ? legendRows(input === 'pad' ? 'pad' : 'keys', held, consoleMode ? CONSOLE_DRONE_LEGEND : DRONE_LEGEND) : []),
        ...(roomKey!==STAGE && self?.canTakeBody && !docked ? [colourRow(hintSpans(pad ? 'hold [Y] take body' : '{q} take body', THEME.text))] : []),
      ] : [];
      const targetHint = held.context?.saber==='fight' && !docked ? null :
        spectator ? (!localOffer && objectHint && (warpOffer || focusObject?.panel || focusObject?.screen || lockedOn) ? objectHint : null)
        : deckIn || wristPreview || !me || (scheme && !moded) ? null : hint;
      // (In at a screen, chalk and the lift are modes: their keys at the foot. Locked on, a thing to remove, a thing aimed at with the mouse free: under the crosshair.)
      const footHint = targetHint && (docked || targetHint === drawing || (car && targetHint !== objectHint)) ? targetHint : null;
      // This is a proximity action. It works without a target lock or mouse capture.
      if (me?.alive && !watchOnly && !spectator && !bare && !crib &&
          !replaying && !saying && !prompt.open && !radial && !deckIn && !wristPreview && !gate) {
        const device = input === 'touch' && freeCursor ? 'keys' : input;
        if (held.context?.saber || held.context?.rocketFight)
          duelOffer = saberHint(device,held.context.saber || held.context.rocketFight,!!held.context.rocketFight);
        if (held.context?.soccer) serveOffer = serveHint(device);
        if (held.context?.obby) obbyOffer = obbyHint(device,held.context.obby,held.context.obby);
        if (held.context?.flyingHeads) headsOffer = headsHint(device);
        if (held.context?.door) doorOffer = doorHint(device, held.context.door);
        if (held.context?.flower) flowerOffer = flowerHint(device,held.context.flower);
        // Sleeping glass hides its cursor. Put the actual control and
        // the current cartridge under the aim, just like the other stones.
        if (atGlass) {
          const key = device==='pad' ? '[RB]' : device==='touch' ? 'Tap to' : '{F}';
          screenOffer = key + (focusObject.jukebox ? ' play ' + named(focusObject) : ' use radio');
          objectHintSpans = null;
        }
        const pad=held.context?.noPaint;
        if (pad && pad!=='done') {
          const key=device==='pad' ? '[RT]' : device==='touch' ? 'Tap' : '{F}';
          paintOffer=pad==='focus' ? (device==='touch' ? 'Tap to open No Paint' : key+' No Paint') :
            pad==='new' ? 'Press a button to start again' :
            pad==='help' ? device==='touch' ? 'Tap a button or jump at it' : device==='pad' ?
              'Jump at a button or aim and press [RT]' : 'Click a button or jump at it' :
            key+(pad==='no' ? ' No' : ' Paint');
        }
      }
      const stoneOffer = duelOffer || serveOffer || obbyOffer || flowerOffer || headsOffer || doorOffer || paintOffer || screenOffer;
      crossRows = race?.mine ? null : stoneOffer ? modeLines(stoneOffer, false)
        : sayHere && targetHint && !footHint ? modeLines(targetHint, moded) : null;
      if (sayHere && (droneRows.length || footHint)) introRows = [...(introRows || []), ...droneRows, ...(footHint ? modeLines(footHint, true) : [])];
      if (me?.alive && !watchOnly && !bare && !asleep && !prompt.open && !saying && !spectator && !replaying &&
          !radial && !docked && !deckIn && !wristPreview && !car && !gate && !scheme?.flat &&
          !returnToKeys && !chalkMode && !crib && !screenCursor && !held.context?.panel && !wallCode && !building) {
        // 🏃 (The triple jump's standing tip, 'run, jump each landing', is no longer always there: a run on the ground opens it for RUN_TIP_MS, three times a visit and not twice in twenty seconds, after the first line has gone. The tricks that answer what the body is doing now stay as they are.)
        if (Math.hypot(me.vx || 0, me.vz || 0) > 2 && me.onGround !== false && runTips < 3 && now - runTipAt > 20000 && seatedAt !== null && now - seatedAt > INTRO_MS) { runTipAt = now; runTips++; }
        const hints = focusedBowl || race?.mine || campfire ? [] : trickHints(me, input, touch?.scheme, lockedOn, besideWall(me), !!PROFILES[padLayoutShown()]).filter((line) => !/each landing/.test(line) || now - runTipAt < RUN_TIP_MS);
        if (focusedBowl && race && !race.mine && !race.near && !me.pole && !me.skyEntry &&
            !me.seaTicks && input!=='touch' && seatedAt!=null && now-seatedAt<16000)
          hints.push((input==='pad' ? '[Y]' : '{Y}')+' build');
        if (input === 'keys' && !puppetKey && matSpeaker?.near(me))
          hints.push('{k} ' + (matSpeaker.enabled ? 'mute' : 'unmute') + ' tramp announcer');
        for (const line of hints) rows.push(colourRow(hintSpans(line, THEME.text)));
        // A swim reminder and its flip combo share a baseline grid and move as one.
        if (hints.length && introRows && !footHint) {
          rows.push(...introRows);
          introRows=null;
        }
      }
      const guideOver = spectator ? now - (dronedAt ?? now) >= INTRO_MS : me?.alive && !learning;
      const showHeld = !race?.mine && guideOver && held.context && ['pad', 'keys'].includes(input) && !bare && !asleep && !me?.obbyGrip &&
        !prompt.open && !saying && !wallCode && !replaying && !radial && !deckIn && !wristPreview &&
        !scheme?.legend && !debugHold && !densityHeld && !chalkMode;
      const captions = heldControlHints(recentControls, now, input,
        input === 'pad' ? held.logical || [] : held.keys || [],
        showHeld ? { ...held.context, car, campfire:fireRole(obby,me) } : null);
      if (captions.length) {
        const mouseShortcut = returnToKeys ? rows.shift() : null;
        for (const row of captions.slice(-5)) {
          const caps = row.keys.flatMap(({ key, held: lit }) => {
            if (input === 'keys') return [{ cap: key, lit }];
            let label = `[${key}]`, physical = false;
            if (padLayout !== 'standard' && (key === 'LS' || key === 'RS')) {
              const down = held.pad || [];
              const shoulders = ['L', 'R'].filter(k => down.includes(k));
              label = key === 'RS' && shoulders.length === 2 ? '[L][R][D+]' :
                key === 'LS' && shoulders.length === 1 ? `[${shoulders[0]}]` : '[D+]';
              physical = true;
            }
            return hintSpans(label, THEME.text, physical).map(span => ({ ...span, lit }));
          });
          rows.push(Object.assign(colourRow([...caps, { text: ' ' + row.action, color: row.held ? THEME.text : THEME.dim }]), { caption: true })); // (marked: in a split these are the last rows of every view)
        }
        if (mouseShortcut) rows.push(mouseShortcut);
      }
      const showDebugChord = !bare && !saying && !prompt.open && !replaying &&
        !!debugHold;
      if (densityHeld && !bare && !prompt.open && !saying && !replaying) {
        if (host.toggleWorldGlass) rows.push(colourRow(hintSpans('[BACK] [BACK] world glass', PAPER)));
        rows.push(colourRow(hintSpans('[DV] density', PAPER)));
      }
      const chordFill = Math.round((debugHold?.progress || 0) * 64);
      if (showDebugChord && !returnToKeys) {
        const chord = hintSpans(debugHold?.chord || '([L3] + [R3])', PAPER).map(span => span.badge
          ? { ...span, lit: (held.pad || []).includes(span.badge) }
          : { ...span, color: span.text.includes('+') ? 0xffe066 : PAPER });
        rows.push([{ ...chord[0], debugChord: true }, ...chord.slice(1), { text: ' ' + (debugHold?.label || 'debug'), color: PAPER }]);
      }
      if (!spraying && throwHint && !bare && !replaying)
        rows.push(colourRow(hintSpans(throwHint + ' throw', THEME.text)));
      if (displayHintUntil > now && !prompt.open && !saying) {
        rows.length = 0;
        rows.push(colourRow(hintSpans(displayHint, PAPER)));
      }
      // 🔘 (On a screen the controls would take more than a quarter of across, they are their keys alone: briefRow.)
      const rowPitch = (input === 'pad' ? 16 : 14) * unit;
      const brief = !prompt.open && !saying && Math.max(0, ...rows.map((row) => smallSpanWidth(row, unit))) > width * (crib ? 0.8 : 0.26); // (❓ the crib sheet asked for with ? keeps its words while it fits: it is the keys' own list, whatever hand is in use; a pad's buttons are said where they apply)
      const roomRows = byKeys ? Math.max(2, Math.min(4, Math.floor((byKeys.middle - safeY) / (10 * unit)) - 2)) // (📱 four rows at most over the keyboard: the chat has the rest)
        : saying && !chat.lift
        ? Math.max(2, Math.floor((height/2 - safeY) / (10*unit)) - 1)
        : Math.max(3, Math.floor((height - 2 * safeY) / (11 * unit)) - 3);
      // Keep the caret visible when editing the start of a long line on a phone.
      const start = Math.max(0, Math.min(rows.length - roomRows, saying ? Math.floor(chat.cursor / columns) - 1 : rows.length));
      let visible = rows.slice(start, start + roomRows).map((r) => Object.assign(clipSpans(brief && r.legend ? briefRow(r) : r, columns), { sticks: !!r.caption })).filter((r) => r.length);
      // 📐 The controls give way to a small screen (a narrow window, a page zoomed in): while they are wider than two fifths of it, or taller than a third, the top rows go, down to the last (the hint for what is aimed at). They come back as the screen grows.
      if (!prompt.open && !saying)
        while (visible.length > 1 && (Math.max(...visible.map((row) => smallSpanWidth(row, unit))) > width * (crib ? 0.9 : 0.4) || visible.length * rowPitch > height / ((wristIn > 0.6 || crib) && !xr ? 1.35 : 3))) visible = visible.slice(1); // (⌚ in at the wrist the whole list stands: it is asked for there)
      if (input === 'keys' && !prompt.open && !saying && showLegend && now - keymapOpenedAt < 200)
        visible = visible.slice(-Math.max(1, Math.ceil(visible.length * (now - keymapOpenedAt) / 200)));
      // 🪟 In a split the rows for the controls in the hand (the sticks held, mostly) are the last in every view, on the same lines, and what is said of the thing in hand or aimed at stands over them (2026-12-06, @jeffrey: "hud elements align properly … vertically align too"). It was under them, so a view with a gun had its sticks a row higher than its neighbour's.
      if (seats && !prompt.open && !saying) visible = [...visible.filter(r => !r.sticks), ...visible.filter(r => r.sticks)];
      promptRows = byKeys ? 0 : prompt.open || saying ? visible.length : 0;
      const keysTop = byKeys ? Math.round((byKeys.middle - 6 * unit) / unit) * unit - (visible.length - 1) * 10 * unit : null; // (📱 the first row's top, from the screen's: the last row's letters are level with the caps' middle)
      // A phone has send and cancel as caps; the key hints are for keys.
      typing = (saying || (prompt.open && !radial && !prompt.busy)) && input !== 'touch';
      const chatHint = saying && fieldCommand(chat.text,roomKey,STAGE) ? '{enter} go'
        : saying && !chat.text && (roomKey===STAGE || yard) ? '{enter} say   /maps' : '{enter} say';
      let enterHint = typing ? hintSpans(chat?.lift ? '{enter} ride / {up} {down} a floor' : saying ? chatHint : '{enter} build', THEME.dim) : null;
      const counting = saying && !chat.lift && (!byKeys || CHAT_MAX - chat.text.length < 21);
      if (counting) {
        const left = Math.max(0, CHAT_MAX - chat.text.length);
        const count = { text: left + ' left', color: left === 0 ? 0xff7474 : left < 21 ? 0xffdc78 : 0x9be7a0 };
        enterHint = enterHint ? [count, { text:'  ', color:THEME.dim }, ...enterHint] : [count];
        if (smallSpanWidth(enterHint,unit) > width - promptX - safeX) enterHint = [count];
      }
      const hintWidth = enterHint ? smallSpanWidth(enterHint,unit) : 0;
      const nextLine = !byKeys && counting && visible.some(row => row.some(s=>s.bubble!==undefined) &&
        promptX + spanWidthOf(row,unit) + 4*unit + hintWidth > width - safeX);
      if (nextLine) promptRows++;
      // Prepare the corner rows at their preferred position. Pack them after the target and HUD.
      const legendWidth = Math.ceil(Math.max(0, ...visible.map(row => smallSpanWidth(row, unit))));
      const legendHeight = rowPitch * visible.length;
      const legendAt = !prompt.open && !saying && !replaying && !(deckIn && me?.alive === false) && visible.length // (not over a tape: the keys do nothing while a death is watched)
        ? { x: width - safeX - legendWidth, y: height - safeY - legendHeight, w: legendWidth, h: legendHeight }
        : null;
      if (returnToKeys && legendAt) {
        const i = visible.findIndex(row => row[0]?.cap === 'click to look');
        if (i >= 0) {
          const w = smallSpanWidth(visible[i], unit);
          mouseLookRect = { x: legendAt.x + legendAt.w - w, y: legendAt.y + i * rowPitch, w, h: rowPitch };
        }
      }
      const travel = visible.flatMap(row => row.filter(s => s.badge && held.analog?.[s.badge] != null).map(s => badgeTravel(s.badge)));
      const key = JSON.stringify([visible, rowPitch, travel, chordFill, width, height, promptX, promptY, bump, prompt.open, saying, !!chat?.lift, !!radial, !!wallCode, enterHint, nextLine, legendAt?.x, legendAt?.y, keysTop, byKeys?.right]);
      if (key !== promptKey) {
        promptKey = key;
        promptModel = model(({ rect: worldRect, text, small }) => {
          const rect = (x, y, z, w, h, color) => worldRect(-x - w, y, z, w, h, color);
          const panel = prompt.open || saying; // A build's status floats over the build itself.
          // Nothing here lifts the corners (2026-11-03). The prompt and a
          // build in progress sit top-left on the 2D prompt's own text grid
          // (6, 6; ten-pixel lines) so the typed line is pixel for pixel
          // where the paper shows it; the legend and the hint line are
          // right-aligned at the bottom-right.
          panelTop = null;
          const widths = visible.map((spans) => spanWidthOf(spans, unit));
          if (panel) {
            const ox = byKeys?.left ?? promptX, oy = keysTop ?? promptY;
            visible.forEach((spans, i) => {
              const y = height / 2 - oy - 2 * unit - i * 10 * unit;
              drawSpans({ rect, text }, spans, -width / 2 + ox + widths[i] / 2, y, unit, { shadow: INK });
              if (enterHint && spans.some((x) => x.wire !== undefined || x.bubble !== undefined)) {
                const hx = byKeys ? -width/2 + byKeys.right - hintWidth/2 : -width/2 + ox + (nextLine ? 0 : widths[i] + 4*unit) + hintWidth/2;
                const hy = byKeys ? height/2 - oy + 8*unit : nextLine ? height/2 - oy - (2+visible.length*10)*unit : y;
                drawSpans({ rect, text, small }, enterHint, hx, hy, unit, { shadow: INK, tiny: true });
              }
            });
          } else if (legendAt) { // (no rows, no room asked: nothing to draw. Without this the whole frame stopped here whenever the controls were away, as they are while down, and everything drawn after them was lost: 2026-11-27.)
            // The controls and the hint, bottom-right, compact: MatrixChunky8
            // with small key caps and badges (2026-11-08).
            const right = legendAt.x + legendAt.w - width / 2;
            visible.forEach((spans, i) => {
              const w = smallSpanWidth(spans, unit);
              const rowY = height / 2 - legendAt.y - (seats ? 6 : 4) * unit - i * rowPitch; // (📐 in a split the last row's foot is on the margin itself, as far from the bottom as the top line is from the top)
              if (spans[0]?.debugChord && chordFill) {
                const end = spans.findIndex(span => span.text === ')');
                if (end > 1) {
                  const left = right - w + smallSpanWidth(spans.slice(0, 1), unit);
                  const track = smallSpanWidth(spans.slice(1, end), unit);
                  rect(left, rowY - 10 * unit, 0.000004, track, 2 * unit, INK);
                  rect(left, rowY - 10 * unit, 0, Math.round(track * chordFill / 64), 2 * unit, 0xffe066);
                }
              }
              drawSpans({ rect, text, small }, spans, right - w / 2, rowY, unit, { shadow: INK, tiny: true }); // (fourteen-pixel rows: a cap and its shadow clear the row under it)
            });
          }
        });
      }
      // Typing takes precedence over the lower-priority action rows.
      if (!promptModel) { /* nothing made yet */ }
      else if (legendAt) cornerHint = { mesh: promptModel, box: legendAt };
      else {
        const slot = hudOverlay('controls', promptModel, width, height, true, { bounds: { safeX: promptX, safeY: promptY } });
        if (slot && byKeys) sayTop = height / 2 - Math.min(keysTop - (enterHint ? 10 * unit : 0) + slot.dy, byKeys.top); // (the caps stand taller than one row of letters)
        else if (slot) promptRight = slot.at.x + slot.at.w;
      }
    }
    };
    drawRounds1();

    const drawRounds2 = () => {
    if (buildLines.length) {
      const { unit } = hud;
      const top = promptY + promptRows * 10 * unit;
      const m = model(({ rect: worldRect, text }) => {
        const rect = flip(worldRect);
        buildLines.forEach((spans, i) => {
          const y = H / 2 - top - (2 + i * 10) * unit;
          drawSpans({ rect, text }, spans, -W / 2 + promptX + spanWidthOf(spans, unit) / 2, y, unit, { shadow: INK });
        });
      });
      const slot = hudOverlay('builds', m, W, H, false);
      if (slot) promptRight = Math.max(promptRight, slot.at.x + slot.at.w);
    }

    // The FF1 owns one physical display. Its seat cameras each project their portion of the same strip.
    const tv = ff1Player ? tvWindow() : null;
    const statusWidth = tv ? Math.ceil(tv.innerWidth / pixelScale) : 0;
    // 📐 One margin in a split (2026-12-06, @jeffrey: "hud elements align properly … vertically align too … have equal margins"): the strip stood in from the television's edge by the whole screen's margin, a row lower and further in than each view's own line and corner, which stand in by the view's. In a split it takes the view's margin too, so the strip, the lines and the corners are on one row and one edge.
    const tvHud = tv ? hudLayout(seats ? marginW : statusWidth, seats ? marginH : Math.ceil(tv.innerHeight / pixelScale), null, pixelScale, 0, fullscreenInsets) : null;
    cornerRect = null;
    cornerRows = 0, cornerCompact = false; // (📟 the wire's line under it takes its face: below)
    if (corner && !wristK && !prompt?.open && !chat?.open && !jobs.some((j) => j.owner === owner) && !buildLines.length) {
      const { unit } = hud;
      const caret = paperHud ? Math.round(6 * paperUnit) : 0;
      const safeX = promptX + (caret ? caret + 2 * unit : 0), safeY = promptY;
      const label = [];
      // (Where you are is said here, in every pane, on every screen: an FF1's strip along the top no longer says it too.)
      const padTag = seats && tv?.raxPadTags?.[side];
      if (padTag) label.push({ text: padTag.t + (worldPosition ? ' ' : ''), color: padTag.c, gap: 0 });
      if (worldPosition) label.push(...placeSpans(worldPosition, AXIS, THEME.dim, H > W && !seats));
      const hint = promptUnavailable() && !docked ? (input === 'keys' ? hintSpans('{esc} release mouse', THEME.dim) : []) :
        !startProgress && ((seats && secondPlayer) || (input === 'touch' && !freeCursor)) ? [] : hintSpans(startProgress || input === 'pad' ? (HOSTED ? '[START] to ' + exitTarget : 'hold [START] to ' + exitTarget) : docked && !watchOnly ? '{esc} leave screen' : '{esc} to ' + exitTarget, THEME.dim);
      for (const span of hint) if (span.badge === 'START') span.progress = startProgress;
      const hintW = smallSpanWidth(hint, unit);
      const wide = spanWidthOf(label, unit);
      const strip = topLeft({
        unit, width: W, height: H, safeX, safeY, safeRight: hud.safeX,
        label: { wide, small: smallSpanWidth(label, unit) }, hint: hintW,
        compact: !!seats || wide > W - safeX - hud.safeX, press: input === 'touch' ? 44 * pixel : 0,
      });
      const { compact, labelW } = strip, across = (at, w) => at.x - W / 2 + w / 2, down = (at) => H / 2 - at.y - 2 * unit;
      cornerCompact = compact;
      cornerRows = strip.rows;
      cornerRect = strip.rect;
      if (caret) {
        cornerRect.w += cornerRect.x - promptX;
        cornerRect.x = promptX;
      }
      const m = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        if (caret) {
          const h = Math.round(10 * paperUnit);
          rect(promptX - W / 2, H / 2 - promptY - h, 0, caret, h, 0x00ffff);
        }
        drawSpans({ rect, text, small }, label, across(strip.label, labelW), down(strip.label), unit, { shadow: INK, tiny: compact });
        if (hintW) drawSpans({ rect, text, small }, hint, across(strip.hint, hintW), down(strip.hint), unit, { shadow: INK, tiny: true });
      });
      // The hit target and the ink share one fixed origin, including the caret.
      if (m.length) {
        const ink = hudBounds(m, W, H);
        cornerRect.w = Math.max(cornerRect.w, ink.x + ink.w - promptX);
        cornerRect.h = Math.max(cornerRect.h, ink.y + ink.h - promptY);
        textPlate('prompt-button', ink);
        labelOverlay(m, W, H);
      }
      cornerRect = hudPack.claim('prompt-button', cornerRect);
      if (cornerRect) promptRight = cornerRect.x + cornerRect.w;
    }

    // The prompt owns its corner. Both status and asks get only the remaining width.
    const statusLeft = promptRight ? promptRight + 2 * hud.unit : hud.safeX;
    let available = (tvHud ? statusWidth - tvHud.safeX : W - hud.safeX) - statusLeft;
    if (seats) {
      // The shared TV strip ends in the top-right pane. Exchange its inset in CSS pixels.
      if (seats[side]) seats[side].statusLeft = statusLeft * pixelScale;
      const rightSeat = seats[tv.raxLocalSlots[1]];
      const inset = rightSeat?.statusLeft ?? statusLeft * pixelScale;
      available = Math.floor(statusWidth / 2) - tvHud.safeX - Math.ceil(inset / pixelScale);
    }
    clockFace = (() => {
      const charge = battery && Number.isFinite(battery.level) ? `${Math.round(battery.level * 100)}%` : null, cellInk = battery?.charging ? 0x69bfff : battery?.level < 0.2 ? 0xff6b6b : battery?.level < 0.5 ? 0xffe066 : 0x3fb950; // (⚡ charging is the bolt in the cell, so the percent has no plus)
      // (Each part: what kind it is, its words or its mark, and how far the next stands from it.)
      // (This machine's own readings first; then the connection, where the room is kept and the time, which read together: 2026-11-30, @jeffrey.)
      const phase = debug && (phaseSynced ? deployPhase : hostUpdate?.phase || deployPhase);
      const text = phase ? updateLabel(phase, phase === hostUpdate?.phase ? hostUpdate.label : undefined) : version;
      const line = [
        ...(text ? [{ badge: text, hash: hostUpdate?.hash || version, commit: phase ? null : commit, w: badgeWidth(text), gap: 6 }] : []),
        // 🎮 The pad in the hand and its charge, up here with the machine's own (2026-12-03, @jeffrey: "the xbox controller icon and percentage should be in top bar").
        ...(padSaid && input === 'pad' && !seats ? (() => { const art = tintArt(padArt(padSaid.id, padSaid.layout, held.pad || []), padSaid.colour !== undefined ? padSaid.colour : padColour(padSaid)), b = padSaid.battery; /* 🎨 (in the shell colour its player chose: pad-colour.mjs) */ return [{ art, w: art.rows[0].length, gap: Number.isFinite(b) ? 3 : 6 }, ...(Number.isFinite(b) ? [{ t: b + '%', c: b <= 20 ? 0xff6b6b : 0xa4dba7, gap: 6 }] : [])]; })() : []),
        ...(charge ? [{ symbol: 'battery', level: battery.level, fill: cellInk, charging: !!battery.charging, c: 0xd0d4e0, w: 9, gap: 2 }, { t: charge, c: cellInk, gap: 6 }] : []),
        ...(outputVolume ? [{ t: outputVolume.muted ? 'vol mute' : `vol ${outputVolume.percent}%`, c: outputVolume.blink ? 0x7fffd4 : 0xd0d4e0, gap: 6 }] : []),
        // 📶 Headphones on: the Bluetooth rune in blue while they hear the watch, and cut through in red, blinking, while the link is dropped (client.mjs phonesLink).
        ...(phonesLink ? [{ symbol: phonesLink.linked ? 'bluetooth' : 'bluetooth-lost', c: phonesLink.linked ? 0x5aa9ff : Math.floor(now / 400) % 2 ? 0xff5a5f : 0x8a3438, w: phonesLink.linked ? 6 : 8, gap: 6 }] : []),
        ...(!stats ? [
          { miniChart: true, w: 16, gap: 2 },
          { readout: true, t: frameChart.fps ? frameChart.fps + 'fps' : '--fps', c: frameChart.ink, gap: 5 },
        ] : []),
        // The reconnect panel already distinguishes the room, internet and AC.
        ...connectionStrip(reconnect ? null : topConnection),
        ...(served ? [...(PLACE_SYMBOLS[served] ? [{ symbol: PLACE_SYMBOLS[served], w: 8, gap: 2 }] : []), { t: served.toUpperCase(), c: 0x8b90a0, gap: 6 }] : []),
        ...clockTime,
      ];
      const widthOf = parts => parts.reduce((w, part, n) => w + (part.t ? smallWidth(part.t) : part.w) + (n < parts.length - 1 ? part.gap : 0), 0);
      // Keep a single TV at the far edge of the shared strip, even when the time drops out.
      if (!tvMode || available < 9 * hud.unit) return fitTopRight(line, clockTime, available, widthOf, hud.unit);
      const fit = fitTopRight(line, clockTime, available - 13 * hud.unit, widthOf, hud.unit);
      const parts = fit.line.slice();
      if (parts.length) parts[parts.length - 1] = { ...parts.at(-1), gap: 4 };
      parts.push({ symbol: 'tv', label: 'TV mode', c: 0xfff2c7, w: 9, gap: 0 });
      return { line: parts, wide: widthOf(parts) };
    })();
    if (tv && !secondPlayer && (now - statusPaintAt >= 120 || tv.raxStatusStrip?.width !== statusWidth || tv.raxStatusStrip?.available !== available)) {
      statusPaintAt = now;
      const slots = window.raxLocalSlots || [];
      const pads = readGamepads(navigator);
      const parts = slots.map(seat => {
        const index = preferredPad(seat), pad = pads.find(p => p?.index === index);
        const level = window.raxPadLevels?.[index];
        // 🎮 Short (2026-12-06, @jeffrey: "the controller p1 xbox bluetooth p2 xbox bluetooth things are weird / too long / esp on split screen"): P1 and P2 beside the small pad when the screen is split, and with one view the pad and its charge, which the clock's line already draws once a pad is in the hand (so nothing is written here then). Its maker is still said to a reader of the page, and ?debug writes maker, wire and charge as before (controller.mjs `padLabel`).
        const t = padLabel(seat, { split: slots.length > 1, level, id: pad?.id, debug: STRIP_DEBUG });
        const inClock = slots.length === 1 && padSaid && input === 'pad' && !STRIP_DEBUG;
        const told = window.raxPadTints?.[seat], tint = told !== undefined ? told : padColour({ id: pad?.id, index }); // 🎨 (a signed-in player's own colour, told by their view; else the one kept for the pad)
        return { seat, icon: !inClock, t: inClock ? '' : t, say: 'P' + (seat + 1) + ' ' + padName(pad?.id).slice(0, 22), ink: markInk(tint), c: Number.isFinite(level) && level <= PAD_LOW ? 0xff6b6b : markInk(tint, PAPER) }; // 🎨 (the small pad and its P1 / P2 in the colour chosen for that pad: pad-colour.mjs)
      });
      const addPad = 'add a pad to splitscreen';
      if (!slots.length) {
        const policy = document.permissionsPolicy || document.featurePolicy;
        const blocked = !navigator.getGamepads || policy?.allowsFeature('gamepad') === false;
        parts.push({ t: blocked ? 'Gamepad input unavailable' : addPad, c: PAPER });
      } else if (slots.length < 3) {
        // (Written with one view only: beside two it ran over the second view's own corner. Still said to a reader of the page.)
        parts.push({ t: slots.length > 1 ? '' : addPad, say: addPad, c: THEME.dim });
      }
      const label = parts.map(p => p.say || p.t).join('  ');
      const right = statusWidth - tvHud.safeX;
      const pen = Math.max(2, right - clockFace.wide);
      // 🪟 In a split each view says whose it is, at its own top left before where it stands (2026-12-06, @jeffrey: "i dislike the status bar on top interfering with the coordinates … a better split screen design where hud elements align"): the pads' P1 to P4 are left out of the strip, which is then short enough to stand beside the top right view's own line and not over it.
      tv.raxPadTags = slots.length > 1 ? Object.fromEntries(parts.filter(p => p.seat !== undefined).map(p => [p.seat, { t: 'P' + (p.seat + 1), c: p.c }])) : null;
      const shown = parts.filter(p => (p.icon || p.t) && !(tv.raxPadTags && p.seat !== undefined));
      const labelWidth = shown.reduce((w, p) => w + smallWidth(p.t) + (p.icon ? (p.t ? 11 : 9) : 0), (shown.length - 1) * 5);
      const end = pen - 10;
      if (labelWidth + 10 + clockFace.wide > available) shown.length = 0;
      const clockTop = -tvHud.safeY, labelTop = clockTop - 3;
      const rects = [];
      model(painter => {
        let at = Math.max(6, end - labelWidth);
        for (const {t, c, icon, ink} of shown) {
          if (icon) {
            drawSymbol(flip(painter.rect), 'pad', at, labelTop + 2, 1, ink ?? 0x79dfc4, true);
            at += t ? 11 : 9;
          }
          if (!t) { at += 5; continue; }
          const middle = at + smallWidth(t) / 2;
          painter.small(t, middle + 1, labelTop - 1, .000002, 1, INK, 5, end + 2);
          painter.small(t, middle, labelTop, 0, 1, c, 4, end + 1);
          at += smallWidth(t) + 5;
        }
        paintClock(painter, pen, clockTop);
      }, () => (x, y, z, w, h, color) => rects.push([-x - w, -y - h, z, w, h, color]));
      const description = [label, ...clockFace.line.map(p => p.t || p.label || p.badge || '')].filter(Boolean).join(' ');
      tv.raxStatusStrip = { width: statusWidth, available, pixelScale, rects, description };
      if (!statusDescription) {
        statusDescription = document.createElement('span');
        statusDescription.id = 'rax-tv-status-description';
        statusDescription.className = 'visually-hidden';
        document.body.append(statusDescription);
        canvas.setAttribute('aria-describedby', statusDescription.id);
      }
      if (statusDescription.textContent !== description) statusDescription.textContent = description;
    }
    const strip = tv?.raxStatusStrip;
    if (strip) {
      const { left, top } = secondPlayer ? paneOffset() : { left: 0, top: 0 };
      const key = [left, top, layoutWidth, layoutHeight, pixelScale].join(',');
      if (statusPane?.strip !== strip || statusPane.key !== key) {
        let xMin = layoutWidth, yMin = layoutHeight, xMax = 0, yMax = 0;
        const mesh = model(({rect}) => {
          for (const [x, y, z, w, h, color] of strip.rects) {
            const x0 = Math.max(0, Math.round((x * strip.pixelScale - left) / pixelScale));
            const y0 = Math.max(0, Math.round((y * strip.pixelScale - top) / pixelScale));
            const x1 = Math.min(layoutWidth, Math.round(((x + w) * strip.pixelScale - left) / pixelScale));
            const y1 = Math.min(layoutHeight, Math.round(((y + h) * strip.pixelScale - top) / pixelScale));
            if (x1 <= x0 || y1 <= y0) continue;
            rect(layoutWidth / 2 - x1, layoutHeight / 2 - y1, z, x1 - x0, y1 - y0, color);
            xMin = Math.min(xMin, x0); yMin = Math.min(yMin, y0);
            xMax = Math.max(xMax, x1); yMax = Math.max(yMax, y1);
          }
        });
        const bounds = xMax > xMin ? {x: xMin, y: yMin, w: xMax - xMin, h: yMax - yMin} : null;
        statusPane = { strip, key, mesh, bounds };
      }
      // A remote pane can receive a strip measured before its latest resize.
      if (statusPane.bounds && statusPane.bounds.x < statusLeft) statusPane = null;
      else if (!attractPing) hudPack.claim('ff1-status', statusPane.bounds);
    }
    const showClock = !ff1Player && !seats && (!bare || idleCamera);
    const askWidth = Math.floor(available / hud.unit);
    // On a short, wide window keep the whole strip within the top fifth where possible.
    askPitch = 13;
    const askLimit = Math.max(1, Math.floor((H / (5 * hud.unit) - badgeHeight - 1) / askPitch));
    if (!missionBoard || !showClock || xr) askCache = null;
    else if (askCache?.board !== missionBoard || askCache.width !== askWidth || askCache.limit !== askLimit) {
      askCache = { board: missionBoard, width: askWidth, limit: askLimit,
        rows: askRows(missionBoard, askWidth, smallWidth).slice(0, askLimit) };
    }
    askLines = askCache?.rows || [];
    const clockWidth = Math.max(clockFace.wide, ...askLines.map(row => row.wide));
    clockBox = showClock && clockWidth ? hudPack.reserve('clock', 'tr', clockWidth * hud.unit,
      (badgeHeight + 1 + askLines.length * askPitch) * hud.unit) : null;
    chartTop = clockBox ? clockBox.y + clockBox.h + 2 * hud.unit : hud.safeY;

    if (statusPane?.bounds) chartTop = Math.max(chartTop,statusPane.bounds.y + statusPane.bounds.h + 2*hud.unit);
    const showBroadcast = broadcast && !bare && !xr && !episodeCamera && !replaying &&
      (broadcast.channels || (!watchOnly && seat >= 0));
    if (showBroadcast && broadcast.channels) {
      // The studio is read-only. Each tile pairs one service with its own
      // concurrent audience, even when the cards wrap on a narrow display.
      const u = hud.unit, right = W / 2 - hud.safeX, top = H / 2 - chartTop;
      const tiles = broadcast.channels.map(({platform, value}) => {
        value ??= 'LIVE';
        const width = smallWidth(value);
        return { platform, value, width, wide: 17 + width };
      });
      // This row sits below the prompt and clock. It can use the full
      // width of the pane, including on phones with a long prompt hint.
      const room = W - 2*hud.safeX;
      const rows = [];
      for (const tile of tiles) {
        if (!rows.length || rows.at(-1).wide + (2 + tile.wide)*u > room) rows.push({wide:0,tiles:[]});
        const line = rows.at(-1);
        line.wide += (tile.wide + (line.tiles.length ? 2 : 0))*u;
        line.tiles.push(tile);
      }
      const mesh = model(({ rect, small }) => {
        const paint = flip(rect);
        rows.forEach((line,i) => {
          let left = right - line.wide;
          const y = top - 14*i*u;
          for (const {platform, value, width, wide} of line.tiles) {
            drawSymbol(paint, platform, left + u, y - u, u);
            shadowed(small, value, left + (13 + width/2)*u, y - 3*u, u, value === 'LIVE' ? 0xff637b : 0xffffff);
            paint(left + (wide-3)*u, y - 3*u, 0, 2*u, 2*u, 0xff637b);
            left += (wide + 2)*u;
          }
        });
      });
      const placed = hudOverlay('studio', mesh, W, H, false);
      if (placed) chartTop = Math.max(chartTop, placed.at.y + placed.at.h + 2*u);
    } else if (showBroadcast) {
      const u = hud.unit, width = smallWidth(broadcast.text);
      const right = W / 2 - hud.safeX - 2*u, top = H / 2 - chartTop - 2*u;
      const choices = broadcast.choices || [], row = 20;
      const detail = choices.length && broadcast.detail;
      const health = (choices.length || broadcast.warning) && broadcast.health;
      const button = broadcast.cancel || broadcast.center ? 36 : 0;
      const timer = broadcast.timer ? Math.max(21,smallWidth(broadcast.timer)) + 5 : 0;
      const wide = Math.max(width + 14 + timer + button, button ? 134 : 0, health ? smallWidth(health) + 6 : 0,
        detail ? smallWidth(detail) + 6 : 0, ...(broadcast.buttons || []).map(text => smallWidth(text) + 8));
      const header = button ? 22 : 13, detailAt = header + (health ? 13 : 0), rowsAt = detailAt + (detail ? 13 : 0);
      const high = rowsAt + row*choices.length;
      const mesh = model(({ rect, small }) => {
        const paint = flip(rect);
        paint(right - (wide + 2)*u, top - (high - 2)*u, 0.000004, (wide + 4)*u, high*u, 0x10131c);
        const left = right - wide*u, end = right - button*u;
        drawSymbol(paint, 'tiktok', left, top, u);
        shadowed(small, broadcast.text, left + (width / 2 + 13)*u, top - 2*u, u, broadcast.color);
        if (timer) shadowed(small, broadcast.timer, end - (smallWidth(broadcast.timer)/2+2)*u, top-2*u,u,0xffffff);
        if (broadcast.cancel) {
          // The moving light stays in the current step until it succeeds.
          const segment = Math.floor((wide - button - 8) / 4);
          for (let i=0; i<4; i++) {
            const x = left + i*(segment+2)*u;
            paint(x,top-17*u,0.000003,segment*u,3*u,
              i < broadcast.step ? 0x62eed8 : i === broadcast.step ? 0xd29438 : 0x343e55);
            if (i === broadcast.step) {
              const pos = reducedMotion?.matches ? 0 : Math.floor(now/90) % (segment-3);
              paint(x+pos*u,top-17*u,0,4*u,3*u,0xfff6cf);
            }
          }
        } else if (broadcast.center) {
          const width = wide - button - 3;
          paint(left,top-17*u,0.000003,width*u,3*u,0x343e55);
          paint(left,top-17*u,0,Math.round(width*Math.min(1,broadcast.left/120))*u,3*u,0xffdc76);
        }
        if (button) {
          paint(end+u, top-19*u,0.000003,(button-1)*u,20*u,broadcast.center ? 0x10544c : 0x722135);
          shadowed(small,broadcast.center ? 'Center' : 'Cancel',end+button*u/2,top-6*u,u,0xffffff);
        }
        if (health) shadowed(small, health, right - wide*u/2, top - (header + 1)*u, u,
          broadcast.warning ? 0xffdc76 : 0xf2f9ff);
        if (detail) shadowed(small, detail, right - wide*u/2, top - (detailAt + 1)*u, u, 0x89eee1);
        choices.forEach((action,i) => {
          const y = top - (rowsAt - 2 + i*row)*u;
          const fill = action === 'off' ? 0x702038 : action === 'on' ? 0x10544c : 0x293854;
          paint(right - (wide + 1)*u, y - (row - 1)*u, 0.000003, (wide + 2)*u, (row - 1)*u, fill);
          shadowed(small, broadcast.buttons[i], right - wide*u/2, y - 6*u, u, 0xffffff);
        });
      });
      const placed = hudOverlay('tiktok', mesh, W, H, false);
      if (placed) {
        broadcastRect = { ...placed.at, choices, header:header*u, button:button*u, center:broadcast.center,
          rowsAt:rowsAt*u, row:row*u };
        chartTop = Math.max(chartTop, placed.at.y + placed.at.h + 2*u);
      }
    }
    };
    drawRounds2();
    inviteRect = null;
    pairAt = null;
    let titleSign, playHint, liveSign, haveJoinPatch;
    const ownEye = watchOnly && !mirrored && !bare && !xr &&
      (roomKey === STAGE || (profileMember && !profileMember.handle));
    const guestFooter = ownEye || guestLogin || steamMode;
    const joinPatch = (!bare || idleCamera) && !xr && !radial;
    // Give an active confirmation first choice of space, ahead of the QR.
    const confirmation = showPair && !bare && !prompt?.open && !chat?.open && !wristOpen &&
      pairCard(hudPack, W, H, hud, pair, now);
    if (joinPatch && !guestFooter) haveJoinPatch = layoutJoinPatch(W,H);

    // Ask rows can change without a keystroke. Place cancel independently of the cached text.
    if (typing) {
      const { unit, safeX } = hud;
      const hint = hintSpans('{esc} cancel', THEME.dim);
      const w = smallSpanWidth(hint, unit);
      const cancel = model(({ rect, text, small }) => {
        drawSpans({ rect: flip(rect), text, small }, hint, W/2 - safeX - w/2,
          H/2 - chartTop - 3*unit, unit, { shadow: INK, tiny: true });
      });
      const slot = hudOverlay('cancel-hint', cancel, W, H);
      if (slot) chartTop = Math.max(chartTop, slot.at.y + slot.at.h + 2*unit);
    }
    // Touch buttons are fixed. Give the cropped puppet the bottom edge
    // before the profile and its readings pick a free spot on small phones.
    const remotePuppet = facecam?.state === 'remote';
    const puppetBox = facecam && !xr && !blueprint && !replaying && !prompt?.open && !chat?.open && !radial &&
      (remotePuppet || (seat >= 0 && !bare && !projector.worldOnly && !readingDisplay && !mirrored))
      ? puppetSlot(hudPack, W, H, hud) : null;
    const drawHud1 = () => {
    section(7);
    // Measure the same identity row for layout, rendering and pointer input.
    // On a phone the price card fills the foot of the screen. Moving the
    // portrait above it would cover the sample. Keep the other shoppers visible.
    const readingTag = roomKey === GIB_ROOM && gibShop?.open && H > W;
    if (readingTag) face = null;
    const eyeSpace = ownEye ? (eyeAvatarWidth + 3) * hud.unit : 0;
    const labelColumns = Math.max(4, Math.floor((W - 2 * hud.safeX - donkeySpace - eyeSpace - Math.max(hud.qrSize, 90) - 18 * hud.unit) / (6 * hud.unit)));
    const labels = (profileMember ? [profileMember] : []).map((m) => ({
      seat: m.seat,
      label: (m.handle ? (!ownEye && m.seat < 0 && m.name && !paperHud ? `${m.name} @${m.handle}` : `@${m.handle}`) : m.name || `GUEST ${m.seat + 1}`).slice(0, labelColumns), // (🚁 a handle looking on is its drone, by name, and whose)
      handle: m.handle,
      colors: m.handle && !ownEye && m.seat < 0 && m.name && !paperHud ? [...droneColors(m.name), { r: 0, g: 0, b: 0 }, ...handleColorsOf(m.handle, m.colors)] : m.handle ? handleColorsOf(m.handle, m.colors) : m.colors,
    }));
    const nameWidth = labels.length ? textInkWidth(labels[0].label,!!labels[0].handle)*hud.unit : 0;
    const iconSpace = (agents && !agentFlying ? (profileIcon ? 25 : 12) : profileIcon ? 14 : 0) * hud.unit;
    const splitFoot = seats ? 3 * hud.unit : 0;
    // On the guest title the eye and name own the bottom left, like Prompt
    // owns the top left. Only a player needs to dodge a virtual stick.
    if (!bare && !xr && !guestFooter && !readingTag) {
      const u = hud.unit, pad = 4*u;
      const w = Math.max(28*u + pad, nameWidth + eyeSpace + iconSpace + 2*pad + donkeySpace);
      const h = 47*u, x = nameInset-pad, y = H-footInset+splitFoot-h;
      // Padding can extend into the gutter. Keep the visible portrait on its inset.
      const at = placeMarker(W, H, { x, y, w, h }, hudPack.taken, 2*u, {
        safeX: Math.max(0, Math.min(x, hud.safeX)), safeY: Math.max(0, Math.min(footInset-splitFoot, hud.safeY)),
      });
      if (at) { nameInset = at.x + pad; footInset = H - at.y - h + splitFoot; }
    }
    const identityLeft = -layoutWidth / 2 + nameInset;
    const profileLeft = identityLeft + 5 * hud.unit;
    // handleText puts glyph row zero one pixel above its origin.
    const handleY = -layoutHeight / 2 + footInset + (paperHud ? 9 : 10) * hud.unit - splitFoot;
    // text lifts glyphs a unit above handleText. Give all plain text and
    // both gold eyes the same origin, whichever side the guest is on.
    const nameY = handleY - hud.unit;
    // 🪪 The name in the corner itself, as the prompt has it, and the portrait over it (2026-12-05, @jeffrey: "lets lose the avatar being to left of handle … it should be on top of it so handle placement matches that of prompt.mjs"). It stood beside the portrait, twenty-eight columns in.
    const nameRise = !bare && !xr ? 14 * hud.unit : 0;
    besideX = profileLeft + (!bare && !xr ? 28 * hud.unit : 0); // (how far the portrait stands up over the name's row; and the column beside it, where the readings are)
    const handleX = !bare && !xr ? identityLeft + eyeSpace : profileLeft;
    // 📐 (Its frame's foot on the bottom margin, as the name and the legend's are: 2026-12-03, @jeffrey: "uniform margining please!". The hearts under a body's portrait take the two rows they had.)
    portraitX = profileLeft - 4 * hud.unit, portraitY = -layoutHeight / 2 + footInset + 8 * hud.unit + nameRise - splitFoot; // (a body's hearts under its face on the margin; a drone's frame drops to it, below)
    vitalsTop = handleY + 15 * hud.unit;
    if (!bare && !xr && !watchOnly && !readingTag) hudPack.claim('portrait', {
      x: nameInset, y: H/2 - portraitY - 25*hud.unit, w: 28*hud.unit, h: 33*hud.unit,
    });
    // Both rows start at the portrait. Fit Aesel after the longer of the two.
    const showMic = !bare && (!mirrored || micToggle) && (micToggle !== null || micLevel !== null);
    const micAction = micToggle ? 'stop' : micHint ? 'retry' : 'start';
    const micKey = input === 'touch' ? 'tap to ' : '{M} ';
    const micStatus = micHint || (micMode === 'cloud' ? 'cloud' : micMode === 'local' ? 'Aesel' : '');
    const micText = [micStatus, micToggle === null ? '' : micKey + micAction].filter(Boolean).join(' ');
    const micColor = micHint ? 0xffcc72 : micToggle ? 0x78dfc2 : THEME.text;
    const micLabel = showMic ? hintSpans(micText, micColor) : [];
    const micIcon = micLevel === null ? 9 : 18;
    const micWidth = micIcon + smallSpanWidth(micLabel, 1);
    readingColumns = showMic ? micWidth + 3 : 0;
    const readings = face && !bare && profileReadings();
    handleRect = null;
    let ownTag = null; // End of the handle, where its status line starts.
    if (!readingTag && !episodeCamera && !xr && (ownEye || profileMember || connection || cells)) {
      const width = layoutWidth,
        height = layoutHeight,
        { unit, safeX, safeY, qrSize } = hud;
      const modeX = handleX+nameWidth+5*unit;
      const agentX = modeX+(profileIcon ? 13*unit : 0);
      const pose = agentFlying && guidePose(agentWorking, reducedMotion?.matches, now);
      const donkeyX = Math.max(agentX, besideX + readingColumns * unit);
      const rowEnd = handleX + nameWidth + iconSpace;
      if (labels.length) {
        const bounds = { x:width/2+handleX-eyeSpace-4*unit,y:height/2-handleY-4*unit,w:rowEnd-handleX+eyeSpace+8*unit,h:20*unit };
        if (agentFlying) {
          hudPack.claim('aesel', {
            x: width/2+donkeyX, y: height-footInset-(donkeyHeight+1)*unit,
            w: (donkeyWidth+1)*unit, h: (donkeyHeight+1)*unit,
          });
        }
        if (!bare) handleRect=bounds;
        if (!bare || profileIcon) hudPack.claim('handle', { ...bounds,
          h: Math.min(bounds.h, height - footInset - bounds.y + splitFoot) });
      }
      const hoverX = handlePoint && handlePoint.x * width / canvas.clientWidth;
      const hoverY = handlePoint && handlePoint.y * height / canvas.clientHeight;
      const handleHovered = !!(handlePoint && handleRect && hoverX >= handleRect.x && hoverX < handleRect.x + handleRect.w &&
        hoverY >= handleRect.y && hoverY < handleRect.y + handleRect.h);
      if (labels.length && !bare)
        ownTag = {
          x: agentFlying ? donkeyX + donkeySpace : rowEnd + 4 * unit,
          y: handleY - 2 * unit, // (the small letters' middle on the handle's own letters' middle: they stood two rows high)
        };
      const meter = (connection?.label || '').toLowerCase();
      const jitter =
        connection?.samples && connection.jitter >= 10
          ? `j ${Math.round(connection.jitter)} ms`
          : '';
      const key = JSON.stringify([
        labels,
        agents, pose, donkeyX, footInset, profileIcon, ownEye, handleX, handleY, handleHovered, unit,
        meter,
        jitter,
        connection?.bars,
        width,
        height,
        joinURL,
        panelTop,
        !!face,
        bare,
      ]);
      if (key !== presenceKey) {
        presenceKey = key;
        presenceModel = model(({ rect: worldRect, text, handleText, small }) => {
          // Text already uses screen-right coordinates; ordinary faces need the same flip.
          const rect = (x, y, z, w, h, color) =>
            worldRect(-x - w, y, z, w, h, color);
          // Bottom left is the local identity; other names stay on their heads.
          const floor = handleY;
          if (ownEye) drawEyeAvatar(rect, handleX - eyeSpace, nameY, unit);
          labels.forEach(({ label, handle, colors }, i) => {
            const y = floor + (labels.length - 1 - i) * 12 * unit;
            const x = handleX;
            if (handleHovered) rect(x, y - 10 * unit, 0, (label.length * 6 - 1) * unit, unit, PAPER);
            // No seat chip: the handle's own colours identify the player.
            const cx = x + ((label.length * 6 - 1) * unit) / 2;
            const origin = handle ? y : nameY;
            (handle ? handleText : text)(
              label,
              cx + unit,
              origin - unit,
              0.000002,
              unit,
              handle ? shadowInk(label) : INK,
            );
            (handle ? handleText : text)(
              label,
              cx,
              origin,
              0,
              unit,
              handle ? colors : PAPER,
            );
            const iconTop = y + textIconTop(label,!!handle,7)*unit;
            if (profileIcon) drawIdentityIcon(rect,profileIcon,modeX,iconTop,unit);
            if (agentFlying) drawIdentityIcon(rect, pose, donkeyX, -height/2 + footInset + (donkeyHeight+1)*unit, unit);
            else if (agents) drawIdentityIcon(rect,'agent',agentX,iconTop,unit);
          });
        });
      }
      meshPlate('handle', presenceModel);
      labelOverlay(presenceModel, width, height);
      if (meter && !face && !bare && !scheme && !clockBox && !seats && !ff1Player) {
        hudOverlay('ping', model(({ rect: raw, text, small }) => {
          const rect = flip(raw);
          // Without a portrait, align the text under the QR and colour it by health.
          const ping = (connection?.label || '').toLowerCase();
          const bars = connection?.bars || 0;
          const good = 0x3fb950, fair = 0xffe066, poor = 0xff6b6b;
          const pingColor = !ping ? THEME.dim : bars >= 3 ? good : bars >= 2 ? fair : poor;
          const right = width / 2 - safeX;
          let y = height / 2 - safeY - (cells ? qrSize + 16 * unit : 2 * unit);
          const line = (spans) => {
            const w = smallSpanWidth(spans, unit);
            drawSpans({ rect, text, small }, spans, right - w / 2, y, unit, { tiny: true });
            y -= 9 * unit;
          };
          // One number; its colour carries the connection's health.
          if (ping) {
            // Signal as a staircase of four bars rising left to right,
            // lit bars in the health colour, the rest dark.
            const wx = right - (smallWidth(ping) + 1) * unit - 13 * unit;
            const base = y - 7 * unit;
            for (let i = 0; i < 4; i++) {
              const h = (2 + i * 2) * unit,
                x = wx + i * 3 * unit;
              const lit = i < bars;
              rect(x + unit, base - unit, 0.000002, 2 * unit, h, INK);
              rect(x, base, 0.000001, 2 * unit, h, lit ? pingColor : 0x2c3040);
              if (lit) rect(x, base + h - unit, 0, 2 * unit, unit, tint(pingColor, 1.25));
            }
            line([{ text: ping, color: pingColor }]);
          }
        }), width, height);
      }
    }
    // 👁️ Looking on there is no face: the connection and where the eye is, in
    // the world's metres, stand where the face's column would, bottom left.
    // (📱 Signed out, the sign-in code is in the top-right corner now, with the invite's: 2026-11-30.)
    if (spectator && !face && !bare && !scheme && camera && !me) {
      const { unit } = hud;
      // 🛸 The frame your picture stands in, with a drone in it: you are one. The lines stand beside it, as they do beside the picture.
      const fx = portraitX, fy = portraitY - 7 * unit; // (no hearts under a drone: its frame's foot on the margin)
      const x0 = fx + 29 * unit, y0 = fy + 4 * unit;
      const m = model(({ rect: worldRect, small }) => {
        const rect = flip(worldRect);
        const px = (x, y, w, h, c, z = 0.000001) => rect(fx + x * unit, fy + y * unit, z, w * unit, h * unit, c);
        px(-1, -1, 26, 1, 0x5a5f70); px(-1, 24, 26, 1, 0x5a5f70); px(-1, 0, 1, 24, 0x5a5f70); px(24, 0, 1, 24, 0x5a5f70);
        // (Seen from before it: a body with one eye, two arms, a rotor over each that turns, and feet. It rides up and down a pixel.)
        const ride = Math.round(Math.sin(now / 420)), spin = Math.floor(now / 70) % 2;
        const d = (x, y, w, h, c) => { px(x + 1, y + ride - 1, w, h, INK, 0.000003); px(x, y + ride, w, h, c); };
        d(3, 15, 18, 1, 0x8b90a0); // the arms
        d(4, 16, 1, 2, 0x8b90a0); d(19, 16, 1, 2, 0x8b90a0); // the masts
        for (const at of [4, 19]) spin ? d(at - 3, 18, 7, 1, 0x7fd4ff) : d(at - 1, 18, 3, 1, 0x7fd4ff); // the rotors
        d(8, 9, 8, 8, 0xd0d4e0); d(9, 8, 6, 1, 0xd0d4e0); d(9, 17, 6, 1, 0xd0d4e0); // the body
        d(10, 11, 4, 4, 0x10131c); d(11, 12, 2, 2, Math.floor(now / 600) % 5 ? 0xff6b9d : 0xffffff); // its eye, which winks
        d(8, 6, 1, 2, 0x8b90a0); d(15, 6, 1, 2, 0x8b90a0); d(7, 5, 3, 1, 0x8b90a0); d(14, 5, 3, 1, 0x8b90a0); // the feet
        const ping = ff1Player ? '' : (connection?.label || '').toLowerCase(), bars = connection?.bars || 0; // (🖥️ an FF1 says it once, along the top)
        const pingColor = !ping ? 0x8b90a0 : bars >= 3 ? 0x3fb950 : bars >= 2 ? 0xffe066 : 0xff6b6b;
        const row = 20;
        if (ping) {
          for (let i = 0; i < 4; i++) {
            const h = 2 + i * 2, lit = i < bars;
            rect(x0 + (i * 3 + 1) * unit, y0 + (row - 8) * unit, 0.000002, 2 * unit, h * unit, INK);
            rect(x0 + i * 3 * unit, y0 + (row - 7) * unit, 0.000001, 2 * unit, h * unit, lit ? pingColor : 0x2c3040);
          }
          const tx = x0 + (14 + smallWidth(ping) / 2) * unit, ty = y0 + row * unit;
          small(ping, tx + unit, ty - unit, 0.000002, unit, INK);
          small(ping, tx, ty, 0, unit, pingColor);
        }
      });
      const drone = hudBounds(m, W, H);
      const portrait = hudPack.taken.find(r => r.id === 'portrait');
      if (portrait) portrait.w = Math.max(portrait.w, drone.x + drone.w - portrait.x);
      else hudPack.claim('drone-status', drone);
      projector.overlay(m, W, H);
    }
    if (steam && !hudPack.clear(steam.at)) steam = null;
    if (steam && steamMode === 'link') hudPack.claim('steam-link',steam.at);
    if (readings?.length) hudOverlay('profile-stats', readings, W, H);
    if (showMic) {
      const { unit } = hud, left = besideX, foot = vitalsTop - 7 * unit;
      const mesh = model(({ rect: box, text, small }) => {
        const rect = flip(box), live = micHint || micToggle ? micColor : micLevel > 0 ? 0x78dfc2 : 0xc6ccd5;
        for (const offset of [1, 0]) {
          const dot = (x, y, w, h, ink) => rect(left + (x+offset)*unit, foot + (y-offset)*unit, offset * .000002, w*unit, h*unit, offset ? INK : ink);
          dot(2, 3, 2, 4, live);
          dot(0, 3, 1, 2, live); dot(5, 3, 1, 2, live);
          dot(1, 2, 4, 1, live); dot(2, 0, 2, 2, live);
          if (micLevel !== null) {
            for (let i = 0; i < 4; i++) dot(8 + 2*i, 1, 1, i + 1, micLevel > 2*i ? live : 0x626b78);
          }
        }
        drawSpans({ rect, text, small }, micLabel, left + (micIcon + micWidth) / 2 * unit,
          vitalsTop, unit, { shadow: INK, tiny: true });
      });
      const slot = hudOverlay('profile-mic', mesh, W, H);
      if (micToggle !== null && slot) micRect = slot.at;
    }
    if (!bare && (captionText || micInterim)) {
      const { unit } = hud, left = besideX, foot = vitalsTop - 7 * unit;
      const mesh = model(({ rect: box, small }) => {
        const rect = flip(box);
        if (micInterim && !captionText) {
          const y = foot + (agentFlying ? 24 : micLevel === null ? 10 : 20) * unit;
          shadowed(small, micInterim, left + smallWidth(micInterim) / 2 * unit, y, unit, 0x9ba6b4);
        }
        if (captionText) {
          const bottom = foot + (agentFlying ? 16 : micLevel === null ? 1 : 11) * unit, width = (smallWidth(captionText) + 8) * unit;
          rect(left - unit, bottom - unit, 0.000004, width + 2 * unit, 13 * unit, INK);
          rect(left, bottom, 0.000002, width, 11 * unit, 0xe1fbf7);
          for (let i = 0; i < 3; i++) rect(left + (6+i)*unit, bottom - (i+1)*unit, 0, (5-i)*unit, unit, 0xe1fbf7);
          small(captionText, left + width / 2, bottom + 9 * unit, 0, unit, INK);
        }
      });
      hudOverlay('profile-caption', mesh, W, H);
    }
    drawWorldNames = undefined;
    const chatting = !bare && chat && (chat.open || (!tvWall && chat.lines.length)); // (📺 a TV wall shows the lines itself, below)
    if (!episodeCamera && !xr && (tags.length || ownTag || chatting || ride)) {
      const { unit } = hud;
      // 📍 World position in metres (x y z), small, after a handle: yours
      // bottom left, everyone else's over their head.
      const where = (p) => [['x ' + p.x.toFixed(1), AXIS.x], ['y ' + (p.y || 0).toFixed(1), AXIS.y], ['z ' + p.z.toFixed(1), AXIS.z]];
      const details = (p, n, more = []) => [
        ...(!ledges && p && stats ? where(p) : []),
        ...(ledges || n ? [[n+' bop'+(n===1?'':'s'), THEME.dim]] : []), ...more,
      ];
      // How long ago `since` was, in its largest unit.
      const ago = (since) => {
        const hours = (Date.now() - since) / 3600000, days = hours / 24;
        return hours < 1 ? 'new today' : days < 1 ? Math.floor(hours) + 'h' : days < 60 ? Math.floor(days) + 'd' : days < 365 ? Math.floor(days / 30.44) + 'mo' : Math.floor(days / 365.25) + 'y ' + Math.floor((days % 365.25) / 30.44) + 'mo';
      };
      const aboutSeat = (seat, kept, rig, body) => [
        ...(kept?.since > 0 ? [['raxer ' + ago(kept.since), 0x8fd3ff]] : []),
        ...(kept ? [[kept.bops + ' bop' + (kept.bops === 1 ? '' : 's'), 0xffe066]] : []),
        ...(kept && (kept.kills || kept.deaths) ? [[kept.kills + 'k ' + kept.deaths + 'd', THEME.dim]] : []),
        ...(body?.alive && rig?.bpm ? [[Math.round(rig.bpm) + ' bpm', rig.heartPhase % 1 < 0.2 ? 0xff797e : 0xad525f]] : []),
        ...(body?.alive && Number.isFinite(body.health) ? [[Math.max(0, Math.round(body.health)) + ' hp', body.health < 35 ? 0xff6b6b : 0x3fb950]] : []),
      ];
      const place = (small, parts, left, y, right = Infinity) => {
        for (const [t, c, gap = 6] of parts) { // (a part may say how far the next stands from it: the clock's own parts stand close)
          const width = smallWidth(t)*unit;
          if (left + width + unit > right) break;
          const cx = left + width/2;
          small(t, cx + unit, y - unit, 0.000002, unit, INK);
          small(t, cx, y, 0, unit, c);
          left += width + gap*unit;
        }
        return left;
      };
      // The bowl's rim is open. Only indoor arenas have four boundary
      // walls. Resolve the solid objects once for all the labels.
      let tagCover;
      const visibleTag = t => {
        const s = projector.project(t.x, t.y, t.z);
        if (!s || Math.abs(s.x) > 1.1 || Math.abs(s.y) > 1.1) return null;
        const dx = t.x - eye.x, dy = t.y - eye.y, dz = t.z - eye.z, d = Math.hypot(dx, dy, dz);
        if (d < .001) return null;
        const dir = { x: dx / d, y: dy / d, z: dz / d };
        if (dir.y < 0 && eye.y >= 0 && -eye.y / dir.y < d - .3) return null;
        tagCover ??= ship ? objectBoxes(solidObjects, worldTime)
          : [...wallsOf(half), ...objectBoxes(solidObjects, worldTime)];
        for (const box of tagCover) if (rayBox(eye, dir, box, d) < d - .3) return null;
        const x = Math.round(s.x * W / 2), y = Math.round(s.y * H / 2);
        if (t.guestEye) {
          const radius = Math.ceil((t.radius ?? EYE_RADIUS) * projector.sx * W / (2 * s.depth));
          const reach = (t.platforms ? 7*t.platforms.length : t.label.length * 3 + 3) * unit;
          const gap = radius + 2 * unit + reach;
          const side = x + gap + reach <= W/2 - hud.safeX ? 1 : -1;
          return { x: x + side * gap, y: y + 3 * unit };
        }
        return { x, y: y + 10 * unit };
      };
      const peerRow = model(({ rect: worldRect, text, small }) => {
        const charge = battery && Number.isFinite(battery.level) ? `${battery.charging ? '+' : ''}${Math.round(battery.level * 100)}%` : null;
        const system = [...(charge && !clockBox && !seats ? [[charge, battery.charging ? 0x69bfff : battery.level < 0.2 ? 0xff6b6b : battery.level < 0.5 ? 0xffe066 : 0x3fb950]] : [])];
        if (ownTag && !scheme) {
          const mine = self?.handle?.toLowerCase();
          const peers = members.filter(m => m.handle ? m.handle.toLowerCase() !== mine : m.owner !== self?.owner);
          let left = ownTag.x;
          const right = steam ? steam.at.x - W/2 - 2*unit : W/2 - hud.safeX;
          if (peers.length) {
            const peer = peers.length === 1 ? peers[0] : null;
            const name = peer ? (peer.handle ? '@' + peer.handle : peer.name || 'guest') : peers.length + ' others';
            // Keep the tight spacing of "+ 3 others". textSet skips the space, so only the plus precedes @.
            const keepCase = !!peer?.handle;
            const peerEye = peer?.guestView && !keepCase ? (eyeAvatarWidth + 2) * unit : 0;
            let label = ('+ ' + name).slice(0, 22), set = textSet(label, keepCase);
            const limit = steam ? right-unit : right; // Include the shadow beside Steam.
            while (label.length > 2 && left + peerEye + set.width*unit > limit) set = textSet(label = label.slice(0, -1), keepCase);
            if (label.length > 2) {
              for (const [i, { ch, cell }] of set.letters.entries()) {
                if (peerEye && i === 1) {
                  drawEyeAvatar(flip(worldRect), left + cell * unit, nameY, unit);
                  left += peerEye;
                }
                const center = left + (cell + 2.5) * unit;
                const ink = keepCase && i > 0 ? handleInk(peer.colors, i - 1) : PAPER;
                text(ch, center + unit, nameY - unit, 0.000002, unit, INK, keepCase);
                text(ch, center, nameY, 0, unit, ink, keepCase);
              }
              left += set.width * unit + 4 * unit;
            }
          }
          place(small, details(null, me ? bops[seat] || 0 : 0, system), left, ownTag.y, guestFooter ? right : Infinity);
        }
      });
      // The top inset can be larger than the footer's. Let the peer share
      // the handle's bottom margin, including one row for a descender's shadow.
      const peerInset = Math.max(0, Math.min(hud.safeY, footInset - splitFoot - unit));
      hudOverlay('peers', peerRow, W, H, true, {
        fixed: guestFooter, spacing: 0, bounds: { safeX: hud.safeX, safeY: peerInset },
      });
      if (scheme && seat >= 0) {
        const score = model(({ text, small }) => {
          // Briefly show the banked points on landing, then pop the score.
          const n = bops[seat] || 0, chain = combos[seat];
          if (chainShown && !chain && n > scoreShown) {
            bankPoints = n - scoreShown;
            bankAt = now;
          }
          chainShown = !!chain;
          if (now - bankAt >= 320 || chain) bankPoints = 0;
          if (!bankPoints && n !== scoreShown) { if (n > scoreShown) scoreAt = now; scoreShown = n; }
          if (bankPoints) bopCombo = '+' + bankPoints;
          else if (chain) bopCombo = '+' + chain[1] + (chain[0] > 1 ? ' x' + chain[0] : '');
          const pop = Math.max(0, 1 - (now - scoreAt) / 260);
          const top = H / 2 - hud.safeY, ink = pop > 0 ? 0xff3296 : PAPER;
          const digits = String(scoreShown), word = scoreShown === 1 ? 'bop' : 'bops';
          // Keep the middle clear for combos in a short window or split.
          if (H < 240 * unit) {
            shadowed(small, digits + ' ' + word, 0, top - 18 * unit, H < 144 * unit ? unit : 2 * unit, ink);
            return;
          }
          const big = unit * (5 + Math.round(pop * 3)), y = top - 28 * unit;
          text(digits, unit * 2, y - unit * 2, 0.000002, big, INK);
          text(digits, 0, y, 0, big, ink);
          const wy = y - unit * 32;
          small(word, unit, wy - unit, 0.000002, unit * 2, INK);
          small(word, 0, wy, 0, unit * 2, THEME.dim);
        });
        hudOverlay('score', score, W, H, false);
        if (debug && me) hudOverlay('score-debug', model(({ small }) => {
          const info = `feet ${(me.y - CFG.eyeHeight).toFixed(2)}  vy ${(me.vy || 0).toFixed(1)}  ${me.onGround ? 'ground' : 'air'}${me.duck ? '  duck' : ''}  x ${me.x.toFixed(2)}`;
          small(info, unit, -H / 2 + hud.safeY + 22 * unit - unit, 0.000002, unit, INK);
          small(info, 0, -H / 2 + hud.safeY + 22 * unit, 0, unit, 0xffe066);
        }), W, H, false);
      }
      if (chatting) {
        const { safeX, safeY } = hud;
        const left = -W / 2 + safeX + 5*unit, step = 11 * unit;
        const chatWidth = Math.max(W * .55, Math.min(W * .78, 144 * unit));
        const columns = Math.max(12, Math.floor(chatWidth / (6 * unit)));
        const base = sayTop !== null ? sayTop + 12 * unit // (📱 on the line typed over the keyboard, which hides the foot of the screen)
          : Math.max(-H / 2 + safeY + 9 * unit, (panelTop ?? -Infinity) + 12 * unit) + 64 * unit;
        let page;
        if (chat.scroll) {
          // Bound the window before building glyphs. A tall message must
          // remain readable even if the score and prompt share the HUD.
          let count = Math.max(1,Math.floor(.55*(H-2*safeY)/step));
          if (sayTop !== null) count = Math.max(1, Math.min(count, Math.floor((H / 2 - safeY - 14 * unit - base) / step) + 1)); // (📱 no higher than under the top line)
          const w = (columns*6+23)*unit;
          while (count>1 && !placeMarker(W,H,{
            x:safeX,y:H/2-base-(count-1)*step,w,h:count*step+2*unit,
          },hudPack.taken,2*unit,hud)) count--;
          page = chat.scroll.page(columns,count,historyLayout);
        } else {
          page = [];
          for (const line of [...chat.lines].reverse()) {
            const layout = chatLabels.chatLayout(line, columns, !chat.open && seat >= 0 && line.seat === seat);
            for (let row=layout.rows.length-1; row>=0; row--) page.push({line,layout,row});
          }
        }
        const history = model(({ rect: worldRect, text, small }) => {
          const rect = (x, y, z, w, h, color) => worldRect(-x - w, y, z, w, h, color);
          const pen = { rect, text, small, unit };
          let y = base;
          chatVoxBoxes = [];
          if (chat.scroll && page.length) {
            const total=chat.scroll.older.length+chat.scroll.recent.length;
            const top=page.at(-1);
            if (top.index || top.row || chat.scroll.bottom) {
              const h=step*page.length-unit, start=base-9*unit;
              const thumb=Math.min(h,Math.max(3*unit,h*(page[0].index-top.index+1)/total));
              const portion=chat.scroll.bottom ? (top.index+top.row/top.layout.rows.length)/total : 1;
              rect(left-4*unit,start,.000004,2*unit,h,0x24404a);
              rect(left-4*unit,start+Math.round((h-thumb)*(1-portion)),0,2*unit,thumb,chat.scroll.bottom?0xffbb61:0x8fffc1);
            }
          }
          for (const {line,layout,row:k} of page) {
            const { rows, indent, pitch = 6 } = layout;
            const saying = chat.vox?.line === line ? chat.vox : null;
            if (k === 0 || (chat.scroll && page.at(-1).line===line && page.at(-1).row===k)) chatLabels.drawChatLabel(pen, layout.label ?? layout, chatLabels.chatColors(line, members), left, y);
            let end = left + indent * pitch * unit;
            for (const word of rows[k]) {
              const x = left + (indent + word.offset) * pitch * unit;
              const speaking = saying?.word === word.index;
              if (speaking) rect(x - unit, y - 8 * unit, 0.000004, (word.width * pitch + 1) * unit, 10 * unit, 0x2c4a12);
              end = chatLabels.drawChatLetters(pen, word.letters, x, y, speaking ? voxInk('speaking') : THEME.text);
            }
            if (line.vox && k === rows.length - 1) {
              const chipY = y - 9 * unit; // font_1 paints down from y
              const cx = end + 4 * unit, ink = voxInk(saying ? (saying.loading ? 'loading' : 'speaking') : 'rest');
              for (const [bx, by, w, h] of voxIconBoxes()) {
                rect(cx + (bx + 1) * unit, chipY + (2 + VOX_ICON_H - by - h) * unit, 0.000002, w * unit, h * unit, INK);
                rect(cx + bx * unit, chipY + (3 + VOX_ICON_H - by - h) * unit, 0, w * unit, h * unit, ink);
              }
              chatVoxBoxes.push({ x0: (cx - 3 * unit + W / 2) / W, x1: (cx + 11 * unit + W / 2) / W, y0: (H / 2 - chipY - 12 * unit) / H, y1: (H / 2 - chipY) / H, line });
            }
            y += step;
          }
        });
        const slot = hudOverlay('chat', history, W, H, !!chat.scroll);
        if (!slot) chatVoxBoxes = [];
        else for (const b of chatVoxBoxes) {
          b.x0 += slot.dx/W; b.x1 += slot.dx/W;
          b.y0 += slot.dy/H; b.y1 += slot.dy/H;
        }
      }
      if (globalThis.raxBareTags) tags.length = 0; // 🎬 a film that wants no names over anyone (film/stage.mjs `tags`)
      if (orbit <= 0.5) for (const t of tags) {
        if (!t.pop) continue;
        const point = visibleTag(t);
        if (!point) continue;
        const { x, y } = point;
        markers.push({ id: 'damage-label', mesh: model(({ text }) => {
          text(t.label, x + unit, y - unit, 0.000002, unit, INK);
          text(t.label, x, y, 0, unit, t.color);
        }) });
      }
      if (tags.length && orbit <= 0.5) drawWorldNames = (blocks) => {
        const unit = hud.unit * (globalThis.raxTagScale || 1); // 🎬 a film's names can stand bigger than the HUD's (film/stage.mjs `tags`)
        const daylight = sun(skyPhase), cloud = weather?.cloud || 0;
        const wet = Math.max(weather?.rain || 0, weather?.snow || 0);
        const light = Math.max(0.68, 0.82 + 0.18 * daylight - 0.08 * cloud - 0.06 * wet);
        const nearby = [];
        const names = model(({ rect, text, handleText, small, inkOffset, inkSince }) => {
          const occupied = [...blocks, ...nameBounds];
          for (const t of tags) t.distance2 = (t.x - eye.x) ** 2 + (t.z - eye.z) ** 2;
          tags.sort((p, q) => !!q.featured - !!p.featured || p.distance2 - q.distance2);
          for (const t of tags) {
            if (t.pop) continue;
            const point = visibleTag(t);
            if (!point) continue;
            const playerTag = !t.departure && !t.label && !t.spans && t.seat >= 0;
            const member = t.departure || (playerTag ? tagMembers.find(m => m.seat === t.seat) : null);
            const paperHandle = blueprint && playerTag;
            if (paperHandle && !member?.handle) continue;
            // A snapshot can still show the departing body after presence releases its seat.
            if (!member && !t.label && !t.spans && departures.some(d => d.oldSeat === t.seat)) continue;
            const label = t.label || (member?.handle ? `@${member.handle}` : member?.name || `guest ${t.seat + 1}`);
            // 🏳️ Where they connect from (server.mjs, from Cloudflare): a small flag just before the name. (The US is the hand-drawn one the clock wears, symbols.mjs.)
            const country = t.spans || paperHandle ? null : t.country || (t.seat >= 0 ? members.find((m) => m.seat === t.seat)?.country : null);
            const reach = paperHandle ? (smallWidth(label)/2 + 1)*unit :
              t.platforms ? 7*t.platforms.length*unit : (t.spans ? spanWidthOf(t.spans, unit) : label.length*6*unit)/2 + 3*unit;
            const flagWidth = country ? 12*unit : 0;
            let parts = t.at && !plainTags && !paperHandle ? details(t.at, bops[t.seat] || 0) : [];
            // 🔎 The lens closed on somebody (2026-12-19, @jeffrey: "when zooming in on a user show how long they have been a raxer for / their total bop count … and other interesting stats … like heartrate"): a second line under their name.
            let about = member && t.at && !plainTags && !paperHandle && nearZoom > 1.25 && Math.abs(point.x) < 0.25 * W && point.y > -0.25 * H // (the name stands over the head, so a body filling the lens has it high in the picture)
              ? aboutSeat(t.seat, seatStats?.get(t.seat), rigs.get(t.seat), players[t.seat]) : [];
            const widthOf = (list) => list.reduce((w,[text]) => w + (smallWidth(text)+6)*unit, 0);
            const left = Math.floor(W/2 + point.x - reach - flagWidth), top = Math.floor(H/2 - point.y - 2*unit);
            const playerName = playerTag && member;
            const fit = () => {
              const height = (paperHandle ? 11 : about.length ? 24 : 14)*unit;
              const extra = widthOf(parts);
              const box = { x:left, y:top, w:Math.ceil(Math.max(2*reach+flagWidth+extra, about.length ? reach+widthOf(about)/2 : 0)), h:height };
              if (box.w > W-2*hud.safeX) return null;
              box.x = clamp(left,hud.safeX,W-hud.safeX-box.w);
              if (Math.abs(box.x-left)>12*unit) return null;
              const overlaps = r => box.x < r.x+r.w+2*unit && r.x < box.x+box.w+2*unit &&
                box.y < r.y+r.h+2*unit && r.y < box.y+box.h+2*unit;
              if (playerName) {
                // Stack upward from each head, flush against the closest
                // obstruction. Fixed row jumps waste the gaps between names.
                box.y = Math.min(top,H-hud.safeY-box.h);
                while (box.y >= Math.max(hud.safeY,top-48*unit)) {
                  const hit = occupied.find(overlaps);
                  if (!hit) return box;
                  box.y = Math.floor(hit.y-box.h-2*unit);
                }
                return null;
              }
              for (const offset of [0,-1,1,-2,2]) {
                box.y = top + offset*(box.h+2*unit);
                if (box.y < hud.safeY || box.y+box.h > H-hud.safeY) continue;
                if (!occupied.some(overlaps)) return box;
              }
              return null;
            };
            let at = fit();
            if (!at && parts.length) { parts=[]; at=fit(); }
            if (!at && about.length) { about=[]; at=fit(); }
            // Near the screen edge, allow a small sideways adjustment.
            if (!at && playerName) {
              const near = placeMarker(W, H, { x:left, y:top, w:Math.ceil(2*reach+flagWidth), h:(paperHandle ? 11 : 14)*unit }, occupied, 2*unit, hud);
              if (near && Math.abs(near.x-left) <= reach && Math.abs(near.y-top) <= 48*unit) at = near;
            }
            if (!at) continue;
            const x = point.x + at.x-left, y = point.y - (at.y-top);
            occupied.push(at);
            nameBounds.push({ id: t.departure ? 'departure-name' : t.drone ? 'drone-name' : t.spans ? 'world-label' : 'player-name', ...at });
            nearby.length = 0;
            for (const b of blocks) {
              if (at.x < b.x+b.w+7*unit && at.x+at.w+7*unit > b.x &&
                  at.y < b.y+b.h+7*unit && at.y+at.h+7*unit > b.y) nearby.push(b);
            }
            const start = stats && inkOffset();
            if (t.featured) {
              // Keep the handle's own colours against both sky and stone.
              rect(W/2-at.x-at.w, y-9*unit, .000004, at.w, 11*unit, 0x151823);
              for (let row=0; row<3; row++)
                rect(-x-(3-row)*unit, y-(10+row)*unit, 0, (6-2*row)*unit, unit, 0xffdf45);
            }
            if (country) {
              const flagRight = x - (label.length * 6 * unit) / 2 - 3 * unit;
              const dot = (c, r, color, w) => rect(-(flagRight - (w - c) * unit + unit), y - (r + 1) * unit, 0, unit, unit, color);
              if (country === 'US') symbolSquares('us', PAPER, (c, r, color) => dot(c, r, color, 8));
              else flagSquares(country, (c, r, color) => dot(c, r, color, FLAG_W));
            }
            if (t.departure && label === t.departure.label)
              rect(-x - reach, y - 9 * unit, .000004, 2 * reach, 11 * unit, 0x151823);
            if (t.platforms) {
              t.platforms.forEach((platform,i) => {
                const center = -x + (i-(t.platforms.length-1)/2)*14*unit;
                // Same screen-facing plane as guest names, with a dark tile against the sky.
                rect(center - 5*unit, y - 9*unit, 0.000004, 10*unit, 12*unit, 0x090913);
                rect(center - 6*unit, y - 8*unit, 0.000004, 12*unit, 10*unit, 0x090913);
                symbolSquares(platform, PAPER, (c, r, color) =>
                  rect(center + (4-c)*unit, y + (1-r)*unit, 0, unit, unit, color));
              });
            } else if (t.spans) {
              rect(-x - reach, y - 8 * unit, 0.000004, 2 * reach, 11 * unit, 0x151823);
              drawSpans({ text }, t.spans, x, y, unit, { shadow: INK });
            } else if (paperHandle) {
              // MatrixChunky8, pixel-aligned with a one-cell soft edge.
              const center = at.x + at.w/2 - W/2;
              small(label, center - unit, y, .000002, unit, 0x16365a);
              small(label, center + unit, y, .000002, unit, 0x16365a);
              small(label, center, y, 0, unit, 0x6ba9cf);
            } else if (member?.handle) {
              handleText(label, x + unit, y - unit, 0.000002, unit, shadowInk(label));
              handleText(label, x, y, 0, unit, member.colors);
            } else {
              text(label, x + unit, y - unit, 0.000002, unit, INK);
              text(label, x, y, 0, unit, t.departure ? PAPER : t.guestEye || t.featured ? 0xffdf45 : t.label ? (t.mine ? 0xff3296 : 0xb56bff) : PAPER);
            }
            if (parts.length) place(small, parts, x + reach, y);
            if (about.length) place(small, about, x - widthOf(about)/2 + 3*unit, y - 10*unit);
            if (stats) meshPlate(t.departure ? 'departure-name' : t.drone ? 'drone-name' : t.spans ? 'world-label' : 'player-name', inkSince(start));
          }
        }, billboardInk(W, H, nearby, unit, light));
        projector.overlay(names, W, H);
      };
    }
    };
    drawHud1();
    // 📺 Signed out on the TV's title or in attract mode: each live service's
    // audience over the latest chat, the room's and the show's alike, bottom
    // left above the footer, in the same place in both (stream-wall.mjs).
    // Placed after the title, which keeps the middle. The mesh is rebuilt only
    // when a line, a count or the layout changes: the FF1 has no frame to spare.
    const drawStreamWall = () => {
      const u = hud.unit, step = 11 * u, lines = tvWall.lines, channels = liveSign ? [] : tvWall.channels ?? [];
      // Beside a centered title. Attract mode keeps the title's width, so
      // the lines never rewrap between the two.
      const title = hudPack.taken.find(r => r.id === 'guest-title');
      const beside = title && title.x > W / 5 ? title.x - hud.safeX - 4 * u : null;
      if (beside && (wallBeside?.W !== W || wallBeside.H !== H || wallBeside.w !== beside)) wallBeside = { W, H, w: beside };
      const room = wallBeside?.W === W && wallBeside.H === H ? wallBeside.w : W * .24;
      const columns = Math.max(16, Math.min(40, Math.floor(Math.min(W * .3, room) / (6 * u))));
      let tiles = 0;
      for (const { value } of channels) tiles += 23 + smallWidth(value ?? 'LIVE');
      const w = Math.max(columns * 6 + 2, tiles) * u, head = channels.length ? 16 * u : 0;
      const rowsOf = line => chatLabels.chatLayout(line, columns, true).rows.length;
      let from = 0, rows = 0, at = null, h = 0;
      for (const line of lines) rows += rowsOf(line);
      while (rows > 10) rows -= rowsOf(lines[from++]);
      for (;;) {
        h = head + (rows ? (rows - 1) * step + 10 * u : 0);
        if (h) at = hudPack.reserve('stream-wall', 'bl', w, h, H - hud.safeY - 16 * u - h);
        if (at || from === lines.length) break;
        rows -= rowsOf(lines[from++]);
      }
      if (!at) return;
      const d = wallDrawn;
      if (d?.wall !== tvWall || d.head !== head || d.from !== from || d.x !== at.x || d.y !== at.y || d.W !== W || d.H !== H || d.u !== u || d.ink !== THEME.text) {
        const x0 = at.x - W / 2, top = H / 2 - at.y;
        const mesh = model(({ rect, text, small }) => {
          const paint = flip(rect), pen = { rect: paint, text, small, unit: u };
          let x = x0;
          for (const { platform, value:count } of channels) {
            const value = count ?? 'LIVE', width = smallWidth(value), wide = 21 + width;
            drawSymbol(paint, platform, x + 2 * u, top - 2 * u, u);
            shadowed(small, value, x + (15 + width / 2) * u, top - 4 * u, u, value === 'LIVE' ? 0xff637b : 0xffffff);
            paint(x + (wide - 4) * u, top - 4 * u, 0, 2 * u, 2 * u, 0xff637b);
            x += (wide + 2) * u;
          }
          // Newest at the foot, as in the room's own chat.
          let y = top - h + 8 * u;
          for (let i = lines.length - 1; i >= from; i--) {
            const line = lines[i], layout = chatLabels.chatLayout(line, columns, true);
            for (let k = layout.rows.length - 1; k >= 0; k--) {
              if (!k) chatLabels.drawChatLabel(pen, layout, chatLabels.chatColors(line, members), x0, y);
              for (const word of layout.rows[k])
                chatLabels.drawChatLetters(pen, word.letters, x0 + (layout.indent + word.offset) * layout.pitch * u, y, THEME.text);
              y += step;
            }
          }
        });
        wallDrawn = { wall: tvWall, head, from, x: at.x, y: at.y, W, H, u, ink: THEME.text, mesh };
      }
      // Attract mode draws the world alone, as a camera does. Not the wall.
      const worldOnly = projector.worldOnly;
      projector.worldOnly = false;
      projector.overlay(wallDrawn.mesh, W, H);
      projector.worldOnly = worldOnly;
    };
    // Fit the guest sign and pad only after both footer corners are claimed.
    const drawHud2 = () => {
    if (attractPing && !xr) {
      // Attract mode hides the rest of the TV strip. Keep its real network
      // measurement above the camera image even with an empty room.
      const parts = connectionStrip(topConnection);
      const width = parts.reduce((n,p,i)=>n+(p.t ? smallWidth(p.t) : p.w)+(i ? parts[i-1].gap : 0),0);
      const at = width && hudPack.reserve('attract-ping','tr',(width+1)*hud.unit,(badgeHeight+1)*hud.unit);
      if (at) {
        const worldOnly = projector.worldOnly;
        projector.worldOnly = false;
        const ping = model(p=>paintClock(p,at.x-W/2,H/2-at.y,true,parts));
        projector.overlay(ping,W,H);
        projector.worldOnly = worldOnly;
      }
    }
    if (joinPatch && guestFooter) haveJoinPatch = layoutJoinPatch(W,H);
    if (guestLive && !xr && ((showPair && haveJoinPatch && !bare) || tvWall))
      liveSign = guestLiveSign(hudPack,W,H,guestLive);
    if (tvWall && !xr) drawStreamWall();
    if (liveSign) {
      const worldOnly = projector.worldOnly;
      projector.worldOnly = false;
      projector.overlay(liveSign,W,H);
      projector.worldOnly = worldOnly;
    }
    if (!titleSign) guestSign = null;
    chalkBox = undefined;
    if (heldChalk && !bare && !radial && !xr) {
      const u=hud.unit, w=(CHALK_THUMB.width+2)*u, h=(CHALK_THUMB.height+2)*u;
      chalkBox=hudPack.place('chalk',
        {x:Math.round(layoutWidth/2)+16*u,y:layoutHeight-hud.safeY-h,w,h});
    }
    triggerBox = null, gunInset = 0, ammoColumns = 0;
    if (trigger && !trigger.scan && !bare && !radial && !xr) {
      const gunKey=trigger.code || trigger.kind;
      if (Number.isFinite(ammo)) magazine=Math.max(ammo,gunKey===magazineOf ? magazine : 0);
      magazineOf=gunKey;
      const ammoRows=Number.isFinite(ammo) && magazine>16 ? 2 : 1;
      ammoColumns=Number.isFinite(ammo) ? Math.ceil(magazine/ammoRows) : 0;
      const labelWidth = spanWidthOf([{ text: trigger.code ? '$' + trigger.code : trigger.kind || '' }], 1);
      const ammoWidth = ammoColumns * 3;
      const halfRow = Math.ceil(Math.max(labelWidth, ammoWidth) / 2);
      gunInset = 2 + Math.max(0, halfRow - 20);
      const height=(Number.isFinite(ammo) ? 55+(ammoRows-1)*8 : 46)*hud.unit;
      const width = (gunInset + Math.max(59,22+halfRow))*hud.unit;
      // Leave the lower part of the flower visible when aiming at the top.
      // The card keeps its usual touch target in portrait.
      const center = Math.round((layoutWidth-width)/2);
      const x = isFlowerGun(holding?.id) && layoutWidth > layoutHeight
        ? Math.min(layoutWidth-hud.safeX-width,center+width) : center;
      // On a short portrait screen the full magazine would cover the sight
      // if stacked above the action buttons. Give it the upper left instead.
      const nearAim = touch?.home && layoutHeight > layoutWidth &&
        Math.min(...touchButtons.map(b => b.y))*pixel - height < H/2 + 12*hud.unit;
      const desired = nearAim ? {x:hud.safeX,y:hud.safeY+16*hud.unit,w:width,h:height}
        : {x,y:layoutHeight-hud.safeY-height,w:width,h:height};
      triggerBox = hudPack.place('trigger', desired);
    }
    // Leave the lower center to equipment. A touch fires directly on the card.
    cardKeys = null, cardKeysBox = null;
    if (triggerBox && showCardKeys) {
      cardKeys = hintSpans(revolverHint || (input === 'pad' ? '[RT] fire / [X] drop' : 'click or {f} fire / {x} drop'), THEME.dim);
      const w = Math.ceil(smallSpanWidth(cardKeys, hud.unit)), h = 12 * hud.unit;
      // 🪟 (In a split the card's keys stand over the card they are for, in the middle, and not in the bottom right corner: there they pushed that view's own control rows a line higher than its neighbours'.)
      const keysAt = seats ? { x: Math.round(triggerBox.x + (triggerBox.w - w) / 2), y: triggerBox.y - h - 2 * hud.unit, w, h } : { x: layoutWidth-hud.safeX-w, y: layoutHeight-hud.safeY-h-12*hud.unit, w, h };
      cardKeysBox = hudPack.place('trigger-keys', keysAt, { avoid: controlClearance() });
    }
    triggerAt = triggerBox;
    zoomStage = undefined;
    if (!mirrored && (zoomClicked || Math.abs(nearZoom - 1) > .01 || rangeView) && !bare && !radial && !xr && !deckIn) {
      const { unit } = hud, top = 2.5; // (a trigger pressed home: screen-lod.mjs MAX_FOCUS_ZOOM; L3 at a screen doubles the lens past it, and the bar stays full)
      // More resolution near the wrist, where motion is measured in inches.
      const lift = wheelDevice ?? deviceOut;
      const distance = (wristRange ?? 0) >= .0254/2;
      // (In the eye under the scroll's own camera, nothing is docking: the lens is said, 1.0x. 2026-12-12, @jeffrey: "when hitting 0 it shouldnt say 'docking' … it should give the 'fov'".)
      const docking = !distance && nearZoom < 1.01 && (lift > 0 || (rangeView && wheelDevice == null));
      const stage = distance ? 'distance' : docking ? 'docking' : 'ads';
      const part = distance ? Math.min(1, Math.log1p(wristRange) / Math.log(16))
        : docking ? Math.min(1, lift / DEVICE.bare) : Math.max(0, Math.min(1, (nearZoom - 1) / (top - 1)));
      // 🛸 Behind the body the sights are the drone's own lens: a second zoom, said after the distance and drawn as a thin bar from the cursor (2026-12-13, @jeffrey: "this ads zoom from 3rd person is more of a secondary one / from the drone").
      const second = distance && nearZoom > 1.01 ? Math.max(0, Math.min(1, (nearZoom - 1) / (top - 1))) : 0;
      const said = distance ? wristDistance(wristRange) + (second ? ' ' + nearZoom.toFixed(1) + 'x' : '') : docking ? 'docking' : nearZoom.toFixed(1) + 'x';
      const lensInk = distance ? 0x8fffd4 : docking ? 0xd79aff : 0x00ffff;
      zoomStage = stage;
      const wide = 60 * unit, tall = 3 * unit;
      // Keep the bar stable while digits change. On a small screen try the exact width.
      const full = (66 + Math.max(smallWidth('999 ft 11 in 2.5x'), smallWidth(said))) * unit;
      const exact = (66 + smallWidth(said)) * unit;
      const at = hudPack.reserve('zoom', 'bc', full, 10 * unit) ||
        (exact < full && hudPack.reserve('zoom', 'bc', exact, 10 * unit));
      if (at) {
        const x = at.x - W / 2, y = H / 2 - at.y - at.h + 3 * unit;
        const m = model(({ rect: worldRect, small }) => {
          const rect = flip(worldRect);
          rect(x + unit, y - unit, 0.000002, wide, tall, INK);
          rect(x, y, 0.000001, wide, tall, 0x2c3040);
          const dockStart = x + 24*unit, adsStart = x + 36*unit;
          rect(x, y, 0, 24*unit, tall, 0x224f45);
          rect(dockStart, y, 0, 12*unit, tall, 0x633c77);
          rect(adsStart, y, 0, 24*unit, tall, 0x214e5a);
          const cursor = distance ? dockStart-24*unit*part : docking ? adsStart-12*unit*part : adsStart+24*unit*part;
          const from = distance ? dockStart : adsStart;
          const fill = Math.abs(cursor-from);
          if (fill) rect(Math.min(cursor,from), y, -.000001, fill, tall, lensInk);
          if (second) rect(cursor, y + unit, -.0000012, Math.min(24 * unit * second, x + wide - cursor), unit, 0x00ffff);
          // 🎼 Each note just sung is a mark where the cursor was, in its pitch's colour: tall as the cursor when struck, then in the line and fading (device.mjs scoreNote).
          const at = performance.now();
          let struck = null;
          for (const note of zoomNotes || []) {
            const age = at - note.at;
            if (age < 0 || age > SCORE.life) continue;
            note.off ??= (Math.min(x + wide - unit, cursor + 24 * unit * second) - x) / unit; // (the second zoom's notes are along its own bar)
            const fresh = age < SCORE.struck;
            if (fresh) struck = note;
            rect(x + note.off * unit, y - (fresh ? unit : 0), -.0000015, unit, tall + (fresh ? 2 * unit : 0), fadedInk(note.ink, 0x2c3040, age));
          }
          rect(Math.min(x+wide-unit, cursor), y-unit, -.000002, unit, tall+2*unit, struck ? struck.ink : PAPER);
          const tx = x + wide + (4 + smallWidth(said) / 2) * unit, ty = y + 5 * unit;
          small(said, tx + unit, ty - unit, 0.000002, unit, INK);
          small(said, tx, ty, 0, unit, lensInk);
        });
        projector.overlay(m, W, H);
      }
    }
    // Movement has its own visible control. Teach the camera once.
    const gestureHint = remoteVisible || (freeCursor && touch?.untaught === 'pinch to zoom') ? null : touch?.untaught;
    const nearWheel = seat >= 0 && me?.alive && !me.bike && boardable(bikes, me);
    rideHint = nearWheel && (input === 'pad' ? '[Y] ride board'
      : input === 'keys' ? '{B} ride board'
      : (freeCursor ? 'click ' : 'tap ') + 'board to ride');
    rideHint=rcHint(race,me,input) || rideHint;
    const tapSay = !held.context?.saber && !held.context?.rocketFight && !held.context?.noPaint && touch?.scheme === 'tap' && !touch.look && !touch.run && !touch.pinch
      ? holding?.item === 'chalk' ? 'drag on the bowl to draw' : rideHint || gestureHint : null;
    const lastButton = touch?.lastButton;
    const touchAction = touchButtons.find(b => b.held)?.name ??
      (lastButton && now - lastButton.at < 3000 ? lastButton.name : null);
    const tips = !bare && !watchOnly && !mirrored && !replaying && !radial && !scheme?.flat &&
      !focusedBowl && !fireRole(obby,me) && touchButtons.some(b => b.name === 'duck') ? touchTricks(me, touchAction) : [];
    if (tips.length) {
      const { unit } = hud, first = touchButtons[0];
      const wide = Math.max(...tips.map(smallWidth)) * unit;
      const x = Math.max(hud.safeX, Math.round((first.x + first.w) * pixel - wide)) + wide/2 - W/2;
      const y = H/2 - Math.round(Math.min(...touchButtons.map(b => b.y)) * pixel) + (tips.length * 10 + 3)*unit;
      const mesh = model(({ small }) => tips.forEach((line, i) => {
        small(line, x+unit, y-(10*i+1)*unit, .000002, unit, INK);
        small(line, x, y-10*i*unit, 0, unit, i ? PAPER : 0xffe066);
      }));
      hudOverlay('touch-tricks', mesh, W, H);
    }
    const hint = gibShop?.open || docked || me?.obbyGrip || spraying || tips.length || handleActive || screenOffer || paintOffer ? null : input !== 'touch' ? rideHint : touch?.scheme === 'tap' ? tapSay
      : touch?.home && !touch.look && !touch.pinch ? gestureHint : null;
    if (hint && me && !watchOnly && !mirrored && !wristIn && !deckIn && !bare && !radial && !prompt?.open) {
      const { unit } = hud, say = hint;
      const m = model(({ rect: worldRect, text }) => {
        const rect = flip(worldRect), spans = hintSpans(say, Math.floor(now / 450) % 2 ? 0xffe066 : 0xffffff);
        // (Each where its finger would rest, low on the glass, and for either hand: the words for the finger that is missing stand on the other side from the one that is down, and in the middle while none is. They dance about the spot, a square at a time, to be seen.)
        const down = touch?.stick ? touch.stick.ox : touch?.look ? touch.look.x : null;
        const side = touch?.home ? 1 : down === null ? 0 : down < canvas.clientWidth / 2 ? 1 : -1;
        const hop = (ms, reach) => touch?.home ? 0 : Math.round(Math.sin(now / ms) * reach) * unit;
        const hintHeight = touch?.home ? Math.max(H*.34, H - Math.min(...touchButtons.map(b => b.y))*pixel + 16*unit) : H*.24;
        drawSpans({ rect, text }, spans, side * Math.round((W * 0.25) / unit) * unit + hop(260, 5), -H / 2 + Math.round(hintHeight / unit) * unit + hop(170, 4), unit, { shadow: INK });
      });
      hudOverlay('touch-hint', m, W, H);
    }
    if ((thumb && stickRadius) || touchButtons.length) {
      // Pixel squares, like everything else: a ring for the anchor, a knob for the thumb.
      const { unit } = hud;
      const m = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        const at = (x, y) => [x * pixel - W / 2, H / 2 - y * pixel];
        // The phone's buttons: a cap in the action's colour, pressed in while held.
        for (const b of touchButtons) {
          // A fast tap can start and finish between two renders. Let the
          // pressed drawing linger briefly without extending the input.
          const pressed = b.held || (lastButton?.name === b.name && now - lastButton.at < 110);
          const [x, top] = at(b.x, b.y),
            w = b.w * pixel,
            h = b.h * pixel,
            sink = pressed ? unit : 0;
          const sprite = (pressed ? pressedArt : touchArt).get(b.name);
          const fill = pressed || b.hovered ? PAPER : b.color;
          if (!sprite) {
            rect(x + unit, top - h - unit, 0.000004, w, h, INK);
            rect(x + sink, top - h - sink, 0.000003, w, h, fill);
            text(b.name, x + w / 2 + sink, top - h / 2 + 3 * unit - sink, 0.000001, unit, INK);
            continue;
          }
          // Keep the art on the HUD grid even when a safe inset lands between pixels.
          const labelWidth = b.label ? smallWidth(b.label) + 4 : 0;
          const fit = Math.min(w / (b.name === 'hop' ? 16 : 22 + labelWidth), h / 16), u = Math.floor(fit) || fit;
          const left = Math.round(x + (w - (b.name === 'hop' ? 19 : 20 + labelWidth) * u) / 2) + sink;
          const upper = Math.round(top - (h - 14 * u) / 2) - sink;
          const cap = (dx, z, color) => {
            rect(x + dx + u, top - h - dx, z, w - 2*u, h, color);
            rect(x + dx, top - h - dx + u, z, w, h - 2*u, color);
          };
          cap(unit, 0.000004, INK);
          cap(sink, 0.000003, fill);
          rect(x + sink + 2*u, top - sink - u, 0.000002, w - 4*u, u, PAPER);
          if (b.label) small(b.label, left + (22 + labelWidth/2)*u, upper - 3*u, 0.000001, u, INK);
          for (const run of sprite) {
            rect(left + run.x*u, upper - (run.y+1)*u, 0.000001, run.w*u, u, run.color);
          }
        }
        drawThumb(rect);
      });
      projector.overlay(m, W, H);
    }
    // 🎮 A controller while looking on, top right under the controls: its two
    // sticks as rings with the knob where the thumb has it (left moves the
    // eye, right, in cyan, turns it), and everything on it that can be
    // pressed as a dark square that lights while held.
    const gripMeter = me?.alive && me.obbyGrip && !bare && !replaying && !deckIn && !xr && !prompt.open
      ? me.obbyGrip : null;
    if (gripMeter) {
      const u=hud.unit, w=66*u, y=-Math.round(H*.29), left=-w/2;
      const label=input==='touch' && !freeCursor ? 'HOLD JUMP' : input==='pad' ? 'HOLD A' : 'HOLD SPACE';
      const remaining=1-gripMeter.age/GRIP.hold, done=gripMeter.pull===GRIP.pull;
      const color=done ? 0x5bffd0 : remaining<.35 ? 0xff679c : 0xffd561;
      const m=model(({rect:raw,small})=>{
        const rect=flip(raw);
        rect(left-3*u,y-5*u,.000004,w+6*u,21*u,0x0d122a);
        small(done ? 'UP!' : label,0,y+13*u,0,u,done ? color : PAPER);
        rect(left,y,.000003,w,4*u,0x384469);
        rect(left,y,.000002,Math.round(w*gripMeter.pull/GRIP.pull),4*u,0x5bffd0);
        rect(left+w-2*u,y-u,.000001,2*u,6*u,PAPER);
        if (!done) rect(left,y-3*u,.000002,Math.round(w*remaining),2*u,color);
      });
      hudOverlay('obby-grip',m,W,H);
    }
    if (!hold && !deckIn && wristIn > 0) hold = { label: 'wrist', progress: wristIn };
    mirrorHold = mirrorHint && hold?.label === 'body' ? hold.progress : 0;
    if (hold && !mirrorHold && !gripMeter && !xr) {
      const unit = hud.unit, w = 40 * unit, h = 3 * unit, y = -Math.round(H * 0.14);
      const m = model(({ rect: worldRect, small }) => {
        const rect = flip(worldRect);
        rect(-w / 2 - unit, y - unit, 0.000003, w + 2 * unit, h + 2 * unit, INK);
        rect(-w / 2, y, 0.000002, w, h, THEME.dim);
        rect(-w / 2, y, 0.000001, Math.round(w * hold.progress), h, PAPER);
        small(hold.label, 0, y + h + 10 * unit, 0, unit, PAPER);
      });
      hudOverlay('hold', m, W, H);
    }
    if (sticks) {
      const { unit, safeX, safeY } = hud;
      const m = model(({ rect: worldRect }) => {
        const rect = flip(worldRect);
        const radius = Math.max(16, Math.min(canvas.clientWidth, canvas.clientHeight) * 0.04) * pixel;
        const b = Math.max(3 * unit, Math.round(radius * 0.34)), gapX = radius * 1.4, step = b * 1.25, wing = gapX + radius + b * 2.4;
        // Its middle: the whole pad's width in from the right edge, below the legend's row.
        const cx = W / 2 - safeX - (wing + step + b), oy = H / 2 - safeY - 18 * unit - (radius + b * 3);
        const frame = (x, y, size, thick, color, z) => {
          rect(x - size / 2, y + size / 2 - thick, z, size, thick, color);
          rect(x - size / 2, y - size / 2, z, size, thick, color);
          rect(x - size / 2, y - size / 2, z, thick, size, color);
          rect(x + size / 2 - thick, y - size / 2, z, thick, size, color);
        };
        for (const [side, [ax, ay], ink] of [[-1, sticks.move, PAPER], [1, sticks.look, 0x00ffff]]) {
          const ox = cx + side * gapX, moved = Math.hypot(ax, ay) > 0.05;
          const kx = ox + Math.max(-1, Math.min(1, ax)) * radius * 0.7, ky = oy - Math.max(-1, Math.min(1, ay)) * radius * 0.7;
          frame(ox + unit, oy - unit, radius * 2, 2 * unit, INK, 0.000003);
          frame(ox, oy, radius * 2, 2 * unit, moved ? ink : tint(ink, 0.6), 0.000002);
          const k = radius * 0.6;
          rect(kx - k / 2 + unit, ky - k / 2 - unit, 0.000003, k, k, INK);
          rect(kx - k / 2, ky - k / 2, 0.000002, k, k, moved ? ink : tint(ink, 0.6));
        }
        const held = sticks.buttons || [];
        const key = (x, y, on, ink, w = b, h = b) => {
          rect(x - w / 2 + unit, y - h / 2 - unit, 0.000003, w, h, INK);
          rect(x - w / 2, y - h / 2, 0.000002, w, h, on ? ink : 0x2c3040);
        };
        // D-pad: up 12, down 13, left 14, right 15.
        for (const [i, dx, dy] of [[12, 0, 1], [13, 0, -1], [14, -1, 0], [15, 1, 0]]) key(cx - wing + dx * step, oy + dy * step, held[i], PAPER);
        // Faces as they sit: bottom 0 (A), right 1 (B), left 2 (X), top 3 (Y), in the legend's colours.
        for (const [i, dx, dy, ink] of [[0, 0, -1, 0x3fb950], [1, 1, 0, 0xff6b6b], [2, -1, 0, 0x6aa8ff], [3, 0, 1, 0xffe066]]) key(cx + wing + dx * step, oy + dy * step, held[i], ink);
        // Bumpers (4, 5) and triggers (6, 7) over the sticks; back and start (8, 9) between them.
        for (const [side, bumper, trigger] of [[-1, 4, 6], [1, 5, 7]]) {
          key(cx + side * gapX, oy + radius + b * 1.1, held[bumper], PAPER, radius * 1.3, b * 0.8);
          key(cx + side * gapX, oy + radius + b * 2.3, held[trigger], 0x00ffff, radius * 0.9, b * 0.8);
        }
        key(cx - b * 0.7, oy + radius + b * 1.1, held[8], PAPER, b * 0.8, b * 0.6);
        key(cx + b * 0.7, oy + radius + b * 1.1, held[9], PAPER, b * 0.8, b * 0.6);
        // Anything past the standard seventeen (L4, R4, paddles): a row beneath, as they come.
        held.forEach((on, i) => { if (i > 16 && on) key(cx + (i - 18.5) * step, oy - radius - b, true, 0xd7a6ff); });
      });
      hudOverlay('controller', m, W, H);
    }
    lensFull = (projector.scene?.triangleCount || 0) / (projector.scene?.maxTriangles || 1);

    // 📦 This frame's places at the edges (hud.mjs createPack). The aimed object's code tag is the corner's first tenant; what else stands bottom right takes its room after it.

    headsetRects = [];
    if (headsetControls?.modes.length && !prompt?.open && !chat?.open) {
      const { unit } = hud, { modes, busy, message } = headsetControls;
      const size = Math.max(20 * unit, Math.ceil(44 * pixel));
      const row = hudPack.reserve('headset', 'br', size * modes.length, size);
      if (row) {
        const buttons = model(({ rect, small }) => {
          modes.forEach((mode, i) => {
            const x = row.x + i * size, y = row.y;
            const cx = Math.round(x + size / 2), cy = Math.round(y + size / 2);
            const ink = busy ? THEME.dim : mode === 'immersive-vr' ? 0x00ffff : 0xff9ee0;
            headsetRects.push({ mode, x, y, w: size, h: size });
            const tile = (dx, dy, w, h, color, z) => rect(W/2 - cx - (dx+w)*unit, H/2 - cy - (dy+h)*unit, z, w*unit, h*unit, color);
            tile(-9, -8, 18, 17, INK, 0.000004);
            tile(-6, -6, 12, 1, ink, 0);
            tile(-7, -5, 1, 5, ink, 0); tile(6, -5, 1, 5, ink, 0);
            tile(-6, 0, 4, 1, ink, 0); tile(2, 0, 4, 1, ink, 0);
            tile(-2, -1, 1, 1, ink, 0); tile(1, -1, 1, 1, ink, 0);
            tile(-1, -2, 2, 1, ink, 0);
            small(mode === 'immersive-vr' ? 'VR' : 'MR', cx-W/2, H/2-cy-2*unit, 0, unit, PAPER);
          });
        });
        projector.overlay(buttons, W, H);
        if (message) hudOverlay('headset-message', model(({ small }) =>
          small(message, row.x+row.w-W/2-smallWidth(message)*unit/2, H/2-row.y+9*unit, 0, unit, PAPER)), W, H);
      }
    }
    codeURL = !ship && scanner && focusObject?.code && !radial && !bare
      ? `https://aesthetic.computer/$${focusObject.code}` : null;
    codeTag = codeURL ? joinCode(codeURL) : null;
    codeSize = codeTag && compactQr(codeTag, pixelScale, devicePixelRatio);
    };
    drawHud2();
    const drawHud3 = () => {
    codeLabel = codeURL && '$' + focusObject.code;
    const labelWidth = codeLabel ? (smallWidth(codeLabel) + 2) * hud.unit : 0;
    tagSize = codeSize && Math.max(labelWidth, codeSize.size) <= W - 2 * hud.safeX ? codeSize.size : 0;
    tagHeight = 10 * hud.unit;
    const freeTag = (w, h) => hudPack.reserve('code', 'br', w, h);
    let tagSlot = tagSize && freeTag(Math.max(labelWidth, tagSize), tagHeight + tagSize);
    drawTagQr = !!tagSlot;
    if (!tagSlot && codeLabel) tagSlot = freeTag(labelWidth, tagHeight);
    codeAt = tagSlot;
    if (puppetBox) {
      const member = facecam.look ?? members.find(m => m.seat === seat) ?? self;
      const actor = remotePuppet ? member.seat : seat;
      const fighter = fighterFor(actor, member);
      puppet ??= createPuppet();
      const pair = remotePuppet ? players[actor]?.phones : me?.phones;
      const mesh = puppet(facecam, fighter, hairStyle(member?.handle), pair && phonesModel(model,pair),
        puppetBox, W, H, hud.unit, now);
      // Attract and the broadcast camera suppress the normal controls.
      const worldOnly = projector.worldOnly;
      projector.worldOnly = false;
      try { projector.overlay(mesh, W, H); }
      finally { projector.worldOnly = worldOnly; }
      if (!remotePuppet) {
        const sx = pointerBox.width/W, sy = pointerBox.height/H;
        const {x,y,w,h} = puppetBox;
        facecamBounds = {left:pointerBox.left+x*sx, top:pointerBox.top+y*sy, width:w*sx, height:h*sy};
      }
    }
    // (A $code in a goal is said as code is: the sigil dim, the name in the green of things made.)
    const goalSpans = (g) => [{ text: g.text, color: g.color }, ...(g.code ? (g.code[0] === '$' ? [{ text: ' $', color: 0x5fd0d6 }, { text: g.code.slice(1), color: 0x7dff7a }] : [{ text: ' ' + g.code, color: 0x7dff7a }]) : []),
      ...(g.count ? [{ text: '  ' + g.count, color: 0xffffff }] : []), ...(g.sub ? [{ text: '  ' + g.sub, color: THEME.dim }] : [])];
    // (Round the crosshair, where the eye is, and small: what to do over it; how many are left up its right side and what else there is to say up its left, turned a quarter round; thin rules from each toward the middle. The corner at the top left keeps saying what its button does. It was beside the corner block, 2026-11-28.)
    goalBand = null;
    // 😱 (Falling, the crosshair is a frightened face and nothing is written or drawn over it: no word, no symbol, no marker. They stood in front of the face until 2026-11-28.)
    fallingNow = !cloudStage && roof && !!me && me.alive !== false && me.y < 1.2 && (me.vy ?? 0) < -5;
    waveGoal = ['clock','head'].includes(goal?.tag) ? goal : null;
    if (waveGoal) goal=null;
    if (goal && !fallingNow && !bare && !xr && !radial && !prompt?.open) {
      const { unit } = hud, clear = Math.max(12 * unit, Math.min(aimReach + 4 * unit, Math.min(W, H) / 2 - 40 * unit)), out = clear + 6 * unit; // (clear of the crosshair's corners wherever a head has taken them, and never off the screen)
      // (One word, upright: the first of what there is to do (grab, kill, wave), and beside the crosshair the number that goes with it. Whole sentences and words turned on their sides round the aim were too much to read there.)
      // ✳️ (A goal that has a symbol is its symbol alone, with no word beside it, 2026-11-29. One without a symbol is still said in its word.)
      const word = goal.symbol ? [] : [{ text: goal.whole ? goal.text : goal.text.split(' ')[0].replace(/[^a-z]/gi, ''), color: goal.color }], num = (goal.count || '').match(/\d+/)?.[0];
      const m = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        goalBand = { half: spanWidthOf(word, unit) / 2 + 4 * unit, bottom: out - 10 * unit, top: out + 8 * unit };
        drawSpans({ rect, text }, word, 0, out + 6 * unit, unit, { shadow: INK });
        // 🫳 (A pat's own little picture before its word: a finger coming down on the glass where the screen is touched, a mouse's button going down where there is a mouse. Two pictures, in turn.)
        if (goal.pat && pointerSource !== 'pad') drawSymbol(rect, `pat-${pointerSource === 'touch' ? 'hand' : 'mouse'}-${Math.floor(now / 280) % 2}`, -spanWidthOf(word, unit) / 2 - (8 + 4) * unit, out + 8 * unit, unit, Math.floor(now / 280) % 2 ? 0xffffff : goal.color);
        // Enemy goals use the marker at the enemy's location.
        if (goal.symbol) {
          const jx = Math.round(Math.sin(now / 37) * 1.3) * unit, jy = Math.round(Math.cos(now / 29) * 1.3) * unit, ink = Math.floor(now / 130) % 4 === 0 ? 0xffffff : goal.color;
          if (!goal.at) drawSymbol(rect, goal.symbol, -4 * unit + jx, 4 * unit + jy, unit, ink); // (📍 a goal with a place has its mark there, not in the crosshair: below)
          // (…and a second, still, after the word: a controller, where one is plugged in.)
          if (goal.also) drawSymbol(rect, goal.also, spanWidthOf(word, unit) / 2 + 4 * unit, out + 8 * unit, unit, 0xd0d4e0);
        }
        if (num) drawSpans({ rect, text }, [{ text: num, color: 0xffffff }], clear + 3 * unit + spanWidthOf([{ text: num }], unit) / 2, 5 * unit, unit, { shadow: INK });
      });
      hudOverlay('goal', m, W, H);
    }
    // 👆 Where a tap has sent the body: four corners on the spot, closing and opening, in the goal's yellow when it is a thing to take up and cyan when it is only a place.
    if (tapTo && !bare && !xr && !radial) {
      const { unit } = hud, s = projector.project(tapTo.x, tapTo.y + (tapTo.grab ? 0.3 : 0), tapTo.z);
      if (s && s.depth > 0.2 && Math.abs(s.x) < 1 && Math.abs(s.y) < 1) {
        const x = Math.round((s.x * W) / 2 / unit) * unit, y = Math.round((s.y * H) / 2 / unit) * unit, r = (6 + Math.round(Math.abs(Math.sin(now / 160)) * 3)) * unit, arm = 3 * unit, color = tapTo.grab ? 0xffe066 : 0x00ffff;
        const m = model(({ rect: worldRect }) => {
          const rect = flip(worldRect);
          for (const [sx, sy] of [[-1, -1], [1, -1], [-1, 1], [1, 1]]) {
            const cx = x + sx * r, cy = y + sy * r;
            rect(Math.min(cx, cx - sx * arm), cy - unit / 2, 0, arm, unit, color);
            rect(cx - unit / 2, Math.min(cy, cy - sy * arm), 0, unit, arm, color);
          }
          rect(x - unit, y - unit, 0, 2 * unit, 2 * unit, color);
        });
        markers.push({ id: 'world-marker', mesh: m });
      }
    }
    // 📍 The goal's own place in the room: a marker over it when it is in view (a chevron that bobs, the word and the metres), and when it is not, the same at the screen's edge on the side to turn to. A nudge toward it.
    if ((goal?.at || contacts.length || (me && eyes.length)) && !fallingNow && !bare && !xr && !radial && !prompt?.open) {
      const targets = (hatchesOpen ? groundEnemies : contacts).map(([, x, y, z, , kind = 'head', stage = 0]) => ({ x, y, z, kind, stage }));
      if (goal?.at) targets.push(goal.at);
      if (me) for (const d of eyes) {
        if (Math.hypot(d.x-me.x,d.y-me.y,d.z-me.z) < 22) targets.push({ x: d.x, y: d.y, z: d.z, drone: true });
      }
      for (const to of targets) {
        const { kind, stage } = to;
        const drone=isSchemeDrone(kind);
        const color = drone ? (isThreat(kind,training) ? 0xff595e : 0xaab6bd) : to.drone ? 0x87dcdb : kind ? 0xff777c : goal.color;
        // 📍 The goal as a mark of its own, its symbol and how far it is, placed where the goal is, while it is out of view (2026-11-29, @jeffrey: "what if we got rid of chevrons and instead just used the icon / distance mechanic all around … positioned the icon smartly … on edge of screen"): over the thing itself while it is in view; at the edge of the screen, the side it is on, while it is not (behind, at the foot's side, turned the short way). At the wrist it is kept off the face. It was a chevron at the crosshair pointing at it, with the symbol in the crosshair's middle.
        const { unit } = hud, s = projector.project(to.x, to.y, to.z);
        const far = Math.hypot(to.x - eye.x, to.y - eye.y, to.z - eye.z);
        const r = projector.right, u = projector.up, f = projector.forward, d = [to.x - eye.x, to.y - eye.y, to.z - eye.z];
        let rx = d[0] * r[0] + d[1] * r[1] + d[2] * r[2], uy = d[0] * u[0] + d[1] * u[1] + d[2] * u[2];
        const ahead = d[0] * f[0] + d[1] * f[1] + d[2] * f[2], padX = W / 2, padY = H / 2;
        let x = null, y = null;
        // 👁️ In view it is marked over the thing, and goes as the crosshair comes to it (2026-11-29, @jeffrey: "can the gun icon go away once it's on screen … or maybe like once it's within the crosshairs, can sort of fade away"): far from the middle its symbol and distance; nearer, the distance alone, dimmer; on the crosshair, nothing. At the wrist, where the face covers the middle, it is marked whole, off the face.
        const inView = s && ahead > 0 && Math.abs((s.x * W) / 2) < padX && Math.abs((s.y * H) / 2) < padY;
        if (inView && (to.drone || kind || goal?.edgeOnly)) continue;
        let fading = 0;
        if (inView) {
          x = (s.x * W) / 2; y = (s.y * H) / 2 + 10 * unit;
          const fromMiddle = Math.hypot(x, y - 10 * unit);
          if (!faceBounds) { if (fromMiddle < 24 * unit) x = y = null; else if (fromMiddle < 64 * unit) fading = 1; }
        }
        else if (!inView) {
          if (ahead < 0 && Math.abs(rx) < 0.01) rx = 0.01; // (straight behind: the right edge)
          let ax = rx, ay = uy;
          if (ahead < 0) { ax = Math.sign(ax || 1) * Math.max(Math.abs(ax), Math.hypot(rx, uy) * 0.6); ay = Math.min(ay, 0); } // (behind: to a side and low, the way to turn)
          const n = Math.hypot(ax, ay) || 1; ax /= n; ay /= n;
          const k = Math.min(padX / Math.max(1e-6, Math.abs(ax)), padY / Math.max(1e-6, Math.abs(ay)));
          x = ax * k; y = ay * k;
        }
        if (x !== null) {
        x = Math.round(x / unit) * unit; y = Math.round(y / unit) * unit;
        const dist = far < 10 ? `${far.toFixed(1)}m` : `${far.toFixed(0)}m`, hot = Math.floor(now / 130) % 4 === 0;
        markers.push({ id: drone || to.drone ? 'drone-marker' : 'world-marker', mesh: model(({ rect: worldRect, small }) => {
          const rect = flip(worldRect);
          if (drone) {
            mapIconSquares('drone',color,(col,row,ink)=>{
              const left=x+(col-4)*unit, bottom=y+(3-row)*unit;
              rect(left+unit,bottom-unit,.000002,unit,unit,INK);
              rect(left,bottom,0,unit,unit,ink);
            });
            return;
          }
          if (to.drone) {
            drawSymbol(rect, 'drone', x - 4 * unit, y + 4 * unit, unit, color);
            return;
          }
          if (fading) { small(dist, x + unit, y - unit, 0.000002, unit, INK); small(dist, x, y, 0, unit, 0x9aa0b0); return; } // (going: its distance alone, in grey. It called a `mix` that is not in reach here, which threw each frame a goal faded: 2026-11-29)
          const pixels = kind && markerFace(kind, stage);
          if (pixels) {
            for (let row = 0; row < 10; row++) for (let col = 0; col < 10; col++) {
              const ink = pixels[row * 10 + col];
              if (ink < 0) continue;
              const left = x + (col - 5) * unit, bottom = y + (4 - row) * unit;
              rect(left + unit, bottom - unit, 0.000002, unit, unit, INK);
              rect(left, bottom, 0, unit, unit, ink);
            }
          } else if (kind || goal?.symbol) drawSymbol(rect, kind || goal.symbol, x - 4 * unit, y + 4 * unit, unit, hot ? 0xffffff : color);
          else { rect(x - unit, y - 2 * unit, 0.000002, 3 * unit, 3 * unit, INK); rect(x - 2 * unit, y - unit, 0, 3 * unit, 3 * unit, color); }
          small(dist, x + unit, y - 7 * unit, 0.000002, unit, INK); small(dist, x, y - 6 * unit, 0, unit, color);
        }) });
        }
      }
    }
    };
    drawHud3();
    function paintClock({ rect: worldRect, small }, pen, rowTop, shadow = true, parts = clockFace.line) {
      const rect = flip(worldRect), { unit } = hud;
      const centeredTop = height => rowTop - Math.round((badgeHeight-height)/2)*unit;
      const top = centeredTop(7)-unit; // MatrixChunky8 capitals extend one pixel above their origin.

      for (const part of parts) {
        if (part.t) {
          const cx = pen + (smallWidth(part.t) / 2) * unit;
          if (shadow) small(part.t, cx + unit, top - unit, 0.000002, unit, INK);
          small(part.t, cx, top, 0, unit, part.c);
          pen += (smallWidth(part.t) + part.gap) * unit;
        } else if (part.miniChart) {
          const foot = centeredTop(7)-7*unit;
          if (shadow) rect(pen + unit, foot - unit, .000004, part.w * unit, 7 * unit, INK);
          rect(pen, foot, 0.000003, part.w * unit, 7 * unit, 0x1c222b);
          frameChart.spark(part.w - 2, (i, ms, ink) => {
            const h = Math.min(7, Math.max(1, Math.round(ms / (1000 / 60) * 3)));
            rect(pen + i * unit, foot, 0, unit, h * unit, ink);
          });
          rect(pen + (part.w - 2) * unit, foot + 2 * unit, 0, 2 * unit, unit, PAPER);
          pen += (part.w + part.gap) * unit;
        } else if (part.art) {
          const first = part.art.rows.findIndex(row => /[^.]/.test(row));
          const last = part.art.rows.findLastIndex(row => /[^.]/.test(row));
          const artTop = centeredTop(last-first+1) + first*unit;
          part.art.rows.forEach((row, r) => [...row].forEach((ch, c) => {
            const color = part.art.ink[ch];
            if (color === undefined) return;
            if (shadow) rect(pen + (c + 1) * unit, artTop - (r + 2) * unit, 0.000002, unit, unit, INK);
            rect(pen + c * unit, artTop - (r+1) * unit, 0, unit, unit, color);
          }));
          pen += (part.w + part.gap) * unit;
        } else if (daylight && part.badge) {
          const cx = pen + part.w*unit/2;
          small(part.badge, cx+unit, top-unit, .000002, unit, INK);
          small(part.badge, cx, top, 0, unit, PAPER);
          pen += (part.w + part.gap)*unit;
        } else if (part.badge) {
          if (shadow) rect(pen + unit, rowTop - (badgeHeight + 1) * unit, .000004, part.w * unit, badgeHeight * unit, INK);
          // 🏠 A rax served from this machine says `local`, in lime, blinking (2026-12-04, @jeffrey: "locals git hash label should be lime green and blinking"): its letters (layer 0) and its rim (layer 3).
          const lime = part.badge === 'local' ? (Math.floor(now / 500) % 2 ? 0xa6ff3a : 0x3f7a12) : null;
          drawReleaseBadge({ text: part.badge, hash: part.hash, commit: part.commit, time: windSeconds * 1000 },
            (x, y, w, h, ink, layer) => rect(pen + x * unit, rowTop - (y + h) * unit, layer * .000001, w * unit, h * unit, lime !== null && (layer === 0 || layer === 3) ? lime : ink));
          if (HOSTED) window.acReleasePainted = hostUpdate;
          pen += (part.w + part.gap) * unit;
        } else if (part.symbol) {
          // 🔋🇺🇸 (A symbol stands where the letters do: a letter's top row is the one over `top`, so the battery and the flag, drawn in their own top seven rows, are put one up, on the digits' middle and not one row under it: 2026-11-29, @jeffrey: "the battery up top should be more vertically centered".)
          const head = part.symbol === 'tv' ? centeredTop(9) : top + unit;
          drawSymbol(rect, part.symbol, pen, head, unit, part.c ?? 0xffffff, shadow);
          // 🔋 (A cell is as full as the machine's own: of its inside, six columns by five rows, as many columns from the left in its level's colour and the rest dark, so an empty one still reads as a cell; and while it charges, a white bolt over both.)
          if (Number.isFinite(part.level)) {
            const full = Math.max(1, Math.min(6, Math.round(6 * part.level)));
            rect(pen + unit, head - 6 * unit, 0.000001, full * unit, 5 * unit, part.fill);
            if (full < 6) rect(pen + (1 + full) * unit, head - 6 * unit, 0.000001, (6 - full) * unit, 5 * unit, 0x2c3040);
            if (part.charging) symbolSquares('charge', 0xffffff, (c, r) => rect(pen + (1 + c) * unit, head - (r + 2) * unit, 0, unit, unit, 0xffffff));
          }
          pen += (part.w + part.gap) * unit;
        } else if (part.link) {
          const link = part.link, foot = centeredTop(6)-6*unit;
          if (shadow) rect(pen + unit, foot - unit, .000004, part.w * unit, 6 * unit, INK);
          rect(pen, foot, 0.000003, part.w * unit, 6 * unit, INK);
          if (part.crossed) {
            for (const row of [1, 4]) rect(pen, foot + row*unit, .000002, part.w*unit, 2*unit, 0x343943);
            for (let i = 0; i < 6; i++) {
              const x = pen + ((part.w - 6)/2 + i)*unit;
              for (const y of [i, 5-i]) rect(x, foot + y*unit, 0, unit, unit, 0xff6b6b);
            }
          } else for (const [row, impairment] of [link.delay, link.uneven].entries()) {
            const count = link.measured ? Math.round((1 - impairment) * part.w) : 0;
            const y = foot + (4 - row * 3) * unit;
            rect(pen, y, 0.000002, part.w * unit, 2 * unit, 0x343943);
            if (count) rect(pen, y, 0, count * unit, 2 * unit,
              impairment < .1 ? 0x75d3a9 : row ? 0x70bdea : 0xffbd73);
          }
          pen += (part.w + part.gap) * unit;
        }
      }
    }
    const drawHud4 = () => {
    if (statusPane?.mesh && !attractPing) labelOverlay(statusPane.mesh, W, H);
    const flowerHud = inFlower || (flower && flowerStage(flower)==='down' && atFlower(me));
    flowerCard = flowerHud ? schemeText.flowerObjective(flower) :
      flowerOffer && !flower && !offline && schemeText.flowerCollection(flowerProgress);
    // 👥 Who else is in the room, top right: each in their seat's colour, those only looking on in grey, under a count. Room asked of the pack, so the stats stand under it and nothing else lies on it.
    if ((!bare || idleCamera) && !xr && !radial) { // (🎥 the idle camera clears the screen of all but the code to join by)
      const mine = self?.handle?.toLowerCase() || null;
      const everyone = members.filter((m) => (m.handle ? m.handle.toLowerCase() !== mine : m.owner !== self?.owner));
      // 📐 (As many as a quarter of the screen's height holds, ten at the most; the rest are a number.)
      const fits = Math.max(1, Math.min(10, Math.floor((H * 0.25) / (10 * hud.unit)) - 1)), others = everyone.slice(0, fits);
      // A charge can target any split, even when the room is shared.
      if (flowerHud && !bare && !fallingNow && !replaying && !prompt?.open) encounterPanels.push(place => {
        const stage = flowerStage(flower), left = flower.hp.slice(0,3).filter(Boolean).length;
        const seconds = Math.max(1,Math.ceil(resetAt(flower)-worldTime));
        const label = stage==='petals' ? 'break '+left+(left===1 ? ' petal' : ' petals') :
          stage==='face' ? 'break the face' : stage==='stem' ? 'cut the stem' :
          flower.number || seconds>RESET_SECONDS-3 ? 'flower down' : 'stone in '+seconds+'s';
        const groups = stage==='petals' ? [0,1,2] : stage==='face' ? [3] : stage==='stem' ? [4] : [];
        const u = hud.unit;
        const at = place('flower', (Math.max(48,smallWidth(label))+4)*u, (groups.length ? 16 : 10)*u);
        if (!at) return;
        const x = at.x+at.w/2-W/2, y = H/2-at.y-u;
        const ink = stage === 'petals' ? 0x64ffdf : stage === 'face' ? 0xff8fce : 0xffde6d;
        const dodge = flower.charge?.seat === seat;
        const warning = flower.charge?.radius ? 'swim aside!' : 'dodge!';
        const panel = model(({small,rect:raw}) => {
          shadowed(small,dodge ? warning : label,x,y,u,dodge ? 0xff8826 : ink);
          const rect = flip(raw);
          for (const i of groups) {
            const aimed = focusObject?.flowerPart === i;
            const width = (groups.length === 1 ? 36 : 12)*u;
            const start = x + (groups.length === 1 ? 0 : (i-1)*17*u) - width/2;
            rect(start-u,y-14*u,.000002,width+2*u,5*u,INK);
            rect(start,y-13*u,.000001,width,3*u,0x454155);
            if (flower.hp[i]) rect(start,y-13*u,0,width*flower.hp[i]/flowerStats(flower).hp[i],3*u,aimed ? PAPER : ink);
          }
        });
        meshPlate('flower', panel);
        projector.overlay(panel, W, H);
      });
      if (jungleRun && !bare && !prompt?.open && !replaying) encounterPanels.push(place => {
        const u = hud.unit, { gold, opened, bitten } = jungleRun;
        const distance = Math.ceil(Math.hypot(eye.x-JUNGLE_CHEST.x, eye.z-JUNGLE_CHEST.z));
        const left = gold + '/' + JUNGLE_COINS.length;
        const right = bitten ? bitten + ' bite' : opened ? 'gold medallion' : distance + 'm';
        const hint = bitten ? '' : opened ? 'exit behind chest' : ammo===0 ? 'pick up gold to reload' : eye.z < -55 ? 'coins reload   one bite kills' : '';
        const a = smallWidth(left), b = smallWidth(right), span = (28+a+b)*u;
        const at = place('jungle', Math.max(span,smallWidth(hint)*u)+4*u, (hint ? 21 : 11)*u);
        if (!at) return;
        const x = at.x+at.w/2-W/2, y = H/2-at.y-2*u;
        const start = Math.round(x-span/2 + W/2)-W/2;
        const hintWidth = smallWidth(hint)*u;
        const hintX = Math.round(x-hintWidth/2 + W/2)-W/2+hintWidth/2;
        const panel = model(({small,rect:raw}) => {
          const rect = flip(raw);
          drawSymbol(rect,'coin',start,y+u,u);
          shadowed(small,left,start+(10+a/2)*u,y,u,0xffe562);
          drawSymbol(rect,bitten || (opened ? 'medallion' : 'chest'),start+(18+a)*u,y+u,u);
          shadowed(small,right,start+(28+a+b/2)*u,y,u,bitten ? 0xff6753 : opened ? 0xffe562 : PAPER);
          if (hint) shadowed(small,hint,hintX,y-10*u,u,PAPER);
        });
        meshPlate('jungle',panel);
        projector.overlay(panel,W,H);
      });
      if (roomHud && headsRound && !bare && !prompt?.open && (headsRound.result || !fallingNow)) encounterPanels.push(place => {
        const panel = headsPanel(headsRound,waveTick,enemiesLeft,gunEquipped || seat<0,!!reducedMotion?.matches,place,markerFace,flip,hud.unit,W,H);
        if (panel) projector.overlay(panel,W,H);
      });
      if (roomHud && !headsRound && enemiesLeft > 0 && !bare && !fallingNow && !prompt?.open) encounterPanels.push(place => {
        const { unit } = hud, number = String(wave), left = enemiesLeft + ' left';
        const labelWidth = smallWidth('wave') + smallWidth(number) + smallWidth(left) + 8;
        const beat = waveScore?.gapTicks ? (waveTick - waveScore.tick) / waveScore.gapTicks : -1;
        const lineup = waveScore?.lineup || [];
        const dealing = lineup.length > 0 && beat >= -1 && beat < lineup.length + 1;
        const slots = Math.min(6, lineup.length, Math.max(1, Math.floor(W / unit / 30)));
        const width = Math.max(labelWidth, dealing ? slots * 15 : 0);
        const at = place('enemies-left', (width + 2) * unit, (dealing ? 29 : 10) * unit)
          || (dealing && place('enemies-left', (labelWidth + 2)*unit, 10*unit));
        if (!at) return;
        const x = at.x + at.w / 2 - W / 2, y = H / 2 - at.y - unit;
        const count = model(({ rect: worldRect, small }) => {
          const rect = flip(worldRect);
          let pen = x - labelWidth * unit / 2;
          for (const [text, ink] of [['wave', 0x72e8de], [number, 0xffcf73], [left, 0xffa4ae]]) {
            const w = smallWidth(text) * unit;
            small(text, pen + w / 2 + unit, y - unit, 0.000002, unit, INK);
            small(text, pen + w / 2, y, 0, unit, ink);
            pen += w + 4 * unit;
          }
          if (!dealing || at.h < 29*unit) return;
          const first = Math.max(0, Math.min(lineup.length - slots, Math.floor(beat) - 1));
          const start = x - (slots - 1) * 7.5 * unit, staff = y - 26 * unit;
          rect(start - 5 * unit, staff, 0.000003, (15 * (slots - 1) + 11) * unit, unit, 0x56727e);
          for (let j = 0; j < slots; j++) {
            const i = first + j, note = start + j * 15 * unit;
            const t = Math.min(1, Math.max(0, (beat + .28 - j * .075) * 3.5));
            if (!t) continue;
            const arc = (1 - t) ** 2, cx = note + Math.round(6 * arc) * unit, cy = staff + (4 + Math.round(5 * arc)) * unit;
            const next = i === Math.max(0, Math.ceil(beat)), ink = next ? 0x76f2e1 : 0x728494;
            rect(note, staff - unit, 0.000002, unit, 4 * unit, ink);
            rect(cx - 6 * unit, cy, 0.000003, 13 * unit, 13 * unit, ink);
            rect(cx - 5 * unit, cy + unit, 0.000002, 11 * unit, 11 * unit, 0x18202b);
            const pixels = markerFace(lineup[i], 0);
            if (!pixels) { drawSymbol(rect, 'head', cx - 4 * unit, cy + 10 * unit, unit, 0xff6b6b); continue; }
            for (let row = 0; row < 10; row++) for (let col = 0; col < 10;) {
              const k = col++, color = pixels[row * 10 + k];
              while (col < 10 && pixels[row * 10 + col] === color) col++;
              if (color >= 0) rect(cx + (k - 5) * unit, cy + (10 - row) * unit, 0, (col - k) * unit, unit, color);
            }
          }
          const play = Math.min(slots - 1, Math.max(0, beat - first));
          rect(start + Math.round(play * 15) * unit, staff - 2 * unit, 0, unit, 4 * unit, 0xffdb83);
        });
        projector.overlay(count, W, H);
      });
      if (clockBox && !(wristRect && clockBox.x < wristRect.x + wristRect.w && clockBox.x + clockBox.w > wristRect.x &&
          clockBox.y < wristRect.y + wristRect.h && clockBox.y + clockBox.h > wristRect.y)) {
        const m = model(painter => {
          const { unit } = hud;
          const right = clockBox.x + clockBox.w - W / 2, top = H / 2 - clockBox.y;
          paintClock(painter, right - clockFace.wide * unit, top);
          askLines.forEach(({ parts, wide }, i) => {
            let x = right - wide * unit;
            const y = top - (badgeHeight + 5 + i * askPitch) * unit;
            for (const { t, w, c, donkey } of parts) {
              if (donkey) {
                const flick = donkey === 'busy' && !reducedMotion?.matches && now % 1600 < 210;
                drawIdentityIcon(flip(painter.rect), flick ? 'askFlick' : 'askIdle', x - unit, y + 2*unit, unit);
              }
              if (t) {
                const cx = x + (w + (donkey ? ASK_ICON_W : 0)) * unit / 2;
                painter.small(t, cx + unit, y - unit, .000002, unit, INK);
                painter.small(t, cx, y, 0, unit, c);
              }
              x += (w + 5) * unit;
            }
          });
        }, undefined, filmActors ? null : clockKeep);
        if (stats || drawWorldNames || markers.length) clockInk = hudBounds(m, W, H);
        if (stats) textPlate('clock', clockInk);
        labelOverlay(m, W, H);
      }
      if (steam && (titleSign || steamMode === 'link')) {
        const {x,y,w,h} = steam.at;
        const sx = pointerBox.width/W, sy = pointerBox.height/H;
        steamBounds = {mode:steamMode,left:pointerBox.left+x*sx,top:pointerBox.top+y*sy,width:w*sx,height:h*sy};
        projector.overlay(steam.mesh,W,H);
      }
      if (playHint) projector.overlay(playHint,W,H);
      if (titleSign) titleSign(projector, now, reducedMotion?.matches, titleInput);
      else if (haveJoinPatch) {
        const fuzz = inviteMesh.backing; // (a few frames of the label's static, in turn: hud.mjs labelFuzz)
        const frame = Math.floor(now / 140) % fuzz.length;
        if (!daylight) projector.overlay(fuzz[frame],W,H);
        projector.overlay(inviteMesh.mesh,W,H);
      }
    }
    };
    drawHud4();
    function layoutJoinPatch(W,H) {
      const login = showPair && joinCode(pair.url, ErrorCorrectLevel.L);
      // 🎮 (And no invite to one signed in once a second pad's view is up beside it, 2026-12-06, @jeffrey: "once another player is in we can hide the top right rax.ac qr for logged in users". A view not signed in keeps its own code to sign in by.)
      if (login || (self && !scheme && !SERVED_HERE && !seats)) { // (🏠 never the invite on a rax served from this machine: 2026-12-04, @jeffrey)
        const matrix = login || inviteCode;
        const unit = hud.unit;
        if (login && showTitle && !bare) {
          const scan = steam && steamMode === 'scan';
          const card = scan ? steamCard : pair;
          const cells = scan ? joinCode(card.url, ErrorCorrectLevel.L) : matrix;
          const layout = titleLayout(hudPack, W, H, cells, hud, card.address, !!titleInput, steam?.at, tvSubject >= 0);
          if (layout) {
            if (!scan) pairAt = { rect: layout.rect };
            if (stats || inspectHud) hudParts.push({id:scan?'steam-qr':'pair', parent:'guest-title', ...layout.qr});
            const { x, y, w, h } = layout.at;
            const padAt = titleInput && titlePadLayout(hudPack,W,H,steam?.at,2*hud.unit);
            if (guestStart && !scan) playHint = guestPlayHint(hudPack,W,H);
            const key = [card.url, card.address, card.number, W, H, x, y, w, h, padAt?.x, padAt?.y, padAt?.u].join(':');
            if (guestSign?.key !== key) guestSign = {key, draw:makeGuestTitle(W, H, layout, cells, card, padAt)};
            titleSign = guestSign.draw;
            return true;
          }
        }
        const metrics = joinPatchQr(matrix, unit);
        const caption = login ? (pair.address ? 'rax.ac/' + pair.address : pair.number) : 'rax.ac';
        const addressRow = login && pair.address ? '/' + pair.address : '';
        const check = login && !pair.userCode && pair.needsHandle ? 'claim @handle' : null;
        const brand = (!login || pair.address) && joinBrand;
        const firstRowH = brand ? brand.h + 1 : 10;
        const checkRow = check && check !== caption && (!addressRow || check !== pair.address) ? check : null;
        // 🔢 The address as wide as the mark over it: its five glyphs set evenly from the mark's left edge to its right, so the two rows stand as one block (2026-12-05, @jeffrey: "spaced out so it matches the rax.ac width … doesnt have to be so close"). It was spread to the card with a wider gap between the pairs, then set tight at one column. Without the mark, one column.
        const addressUnit = unit;
        const addressInk = [...addressRow].reduce((w, ch) => w + smallWidth(ch), 0), addressGaps = Math.max(1, addressRow.length - 1);
        const addressSpare = brand ? Math.max(addressGaps, brand.w - addressInk) : addressGaps;
        const addressKern = i => Math.floor(addressSpare / addressGaps) + (i <= addressSpare % addressGaps ? 1 : 0); // (columns before glyph i; a column left over goes to the first gaps)
        const addressWidth = (addressInk + addressSpare) * addressUnit;
        const addressHeight = addressRow ? Math.ceil(8 * addressUnit) + unit : 0; // (its seven rows, two clear over the foot's border)
        const checkLines = [];
        if (checkRow) {
          let line = '';
          for (const ch of checkRow) {
            if (line && smallWidth(line + ch) * unit > metrics.width - 2 * unit) {
              checkLines.push(line.trimEnd()); line = '';
            }
            line += ch;
          }
          if (line.trim()) checkLines.push(line.trim());
        }
        // (Under the code: two clear rows, the mark, two, the address, two, the border. The mark stood one row under the code and three over the address, 2026-12-05, @jeffrey: "could vertically move down a bit so it has nice vertical centering in its region".)
        const captionH = (firstRowH + 10 * checkLines.length + 3 + (brand ? 1 : 0)) * unit + addressHeight;
        const width = metrics.width + 2 * unit, height = 6 * unit + metrics.size + captionH; // (the code in its frame, two clear rows, the label in its own)
        const badgeGap = 4 * unit;
        const badgeTop = chartTop + (clockBox || statusPane?.bounds ? badgeGap - 2 * unit : 0);
        const slot = (w,h) => w <= W-2*hud.safeX && badgeTop+h <= H-hud.safeY
          ? {x:W-hud.safeX-w,y:badgeTop,w,h} : null;
        const day = daylight ? !darkOutline : paletteName === 'day';
        const qrSlot = slot(width, height);
        const fits = qrSlot && (login || (qrSlot.x >= W / 2 && qrSlot.y + height <= H * 0.65));
        const label = fits || login ? caption : 'play now at rax.ac';
        const preferred = fits ? qrSlot : slot(addressRow ? width : (smallWidth(label) + 2) * unit, captionH);
        const at = preferred && hudPack.place(login ? 'pair' : fits ? 'invite' : 'invite-link', preferred);
        if (at) {
          if (login) pairAt = { rect: at };
          else inviteRect = at;
          chartTop = Math.max(chartTop, at.y + at.h + badgeGap);
          const key = [login ? pair.url : 'invite', label, addressRow, checkRow, W, H, at.x, at.y, at.w, fits ? metrics.module : 0, unit, daylight, day, !!reducedMotion?.matches].join(':');
          if (inviteMesh?.key !== key) {
            const left = at.x - W / 2, top = H / 2 - at.y;
            const captionTop = top - (fits ? metrics.size + 4 * unit : 0);
            const labelFoot = captionTop - captionH - (fits ? 2 * unit : 0);
            // 📺 One flat plate under glitch fuzz (hud.mjs labelFuzz), no longer fading to near black at its top; each letter's shadow is its own colour turned down, a glitch's ghost, not black (2026-12-10, @jeffrey: "i dont like the black fade or edge having black … it should be more like glitch fuzz / raxfuzz").
            const plate = day ? 0xf3eafd : joinPatchNight.plate;
            const [sideL, sideR, sideUnder, sideOver] = day ? [0x0fae8a, 0xe6368f, 0x6a45e6, 0xe59a00] : joinPatchNight.sides;
            const letter = day ? 0x1a1326 : PAPER, ghost = c => daylight ? (day ? 0xffffff : 0) : mixInk(plate, c, day ? .3 : .35);
            const deep = c => daylight ? letter : day ? (Math.round((c >> 16 & 255) * .68) << 16) | (Math.round((c >> 8 & 255) * .68) << 8) | Math.round((c & 255) * .68) : c; // (a neon reads on the pale plate two thirds as bright)
            const codeLeft = left;
            const innerLeft = left + unit, innerTop = captionTop - unit, quiet = [];
            const hush = (x0, x1, y0, y1) => quiet.push([Math.floor((x0 - innerLeft) / unit) - 1, Math.floor((innerTop - y1) / unit), Math.ceil((x1 - innerLeft) / unit) + 1, Math.ceil((innerTop - y0) / unit)]); // (a box round some letters and their ghosts, in the label's own cells: a cell clear to each side, none over and under, so the static shows between the rows)
            const hushSmall = (text, x, y) => { const w = smallWidth(text) * unit; hush(x - w / 2, x + w / 2 + unit, y - 8 * unit, y + unit); };
            const mesh = model(({ rect, small }) => {
              const paint = flip(rect);
              if (fits) drawQr(paint, matrix, codeLeft + unit, top - unit, metrics);
              const cx = left + at.w / 2, y = captionTop - (fits ? 3 : 2) * unit;
              if (brand && label === caption) {
                const paint = flip(rect), x0 = left + Math.round((at.w - brand.w * unit) / 2), y0 = y - brand.h * unit; // (its top two rows under the code)
                for (const p of brand.pixels) {
                  paint(x0 + (p.x + 1) * unit, y0 + (brand.h - p.y - 2) * unit, .000002, unit, unit, ghost(deep(parseInt(p.color.slice(1), 16))));
                }
                if (daylight) for (const p of brand.pixels)
                  paint(x0+p.x*unit,y0+(brand.h-p.y-1)*unit,0,unit,unit,letter);
                hush(x0, x0 + (brand.w + 1) * unit, y0 - unit, y0 + brand.h * unit);
              } else {
                small(label, cx + unit, y - unit, 0.000002, unit, ghost(letter));
                small(label, cx, y, 0, unit, letter);
                hushSmall(label, cx, y);
              }
              let rowY = y - firstRowH * unit;
              if (addressRow) {
                rowY -= 2 * unit;
                let pen = left + Math.round((at.w - addressWidth) / 2); // (the mark's own left edge)
                for (let i = 0; i < addressRow.length; i++) {
                  if (i) pen += addressKern(i) * addressUnit;
                  const glyph = addressRow[i], width = smallWidth(glyph) * addressUnit;
                  const x = pen + width / 2;
                  const ink = daylight ? letter : addressInkAt(i,day);
                  small(glyph, x + unit, rowY - unit, .000002, addressUnit, ghost(ink));
                  small(glyph, x, rowY, 0, addressUnit, ink);
                  hushSmall(glyph, x, rowY);
                  pen += width;
                }
                rowY -= 10 * unit;
              }
              for (const line of checkLines) {
                small(line, cx + unit, rowY - unit, .000002, unit, ghost(letter));
                small(line, cx, rowY, 0, unit, letter);
                hushSmall(line, cx, rowY);
                rowY -= 10 * unit;
              }
            });
            const cols = at.w / unit - 2, rows = (captionTop - labelFoot) / unit - 2;
            const backing = Array.from({ length: reducedMotion?.matches ? 1 : 6 }, (_, frame) => model(({ quad, rect }) => {
              const x0 = -left - unit, x1 = -(left + at.w) + unit, bottom = labelFoot + unit, z = .000004, paint = flip(rect);
              quad([x1, bottom, z], [x0, bottom, z], [x0, captionTop - unit, z], [x1, captionTop - unit, z], plate);
              if (brand && label === caption) {
                const x0 = left + Math.round((at.w-brand.w*unit)/2);
                const y0 = captionTop - (fits ? 3 : 2)*unit;
                for (const p of brand.pixels)
                  paint(x0+p.x*unit,y0-(p.y+1)*unit,.000001,unit,unit,deep(logoInk(p,reducedMotion?.matches ? null : frame/6)));
              }
              for (const [x, y, w, ink] of labelFuzz(cols, rows, { frame, day, plate, sides: [sideL, sideR, sideUnder, sideOver], quiet }))
                paint(innerLeft + x * unit, innerTop - (y + 1) * unit, .0000035, w * unit, unit, ink);
            }));
            inviteMesh = { key, backing, mesh };
          }
          return true;
        }
      }
      return false;
    }
    // 👋 Just signed in (2026-11-30, @jeffrey: "showing braincells when logging into ac … like when authing into rax"): the handle, big, typed in a letter at a time, and under it the braincells counting up, purple; they leave from the end, as they came.
    // (Not drawn since 2026-12-03, @jeffrey: "lets lose the large name on center of screen when loading … its not necessary".)
    const drawHud5 = () => {
    if (arrival && false) {
      const U = hud.unit, brain = ['.##.##.', '#######', '###.###', '#######', '.##.##.'];
      const top = ywftLine(arrival.handle), cells = null; // (🔤 in YWFT Processing Bold, AC's own face, as its handles are on the web: 2026-12-03) // (the braincells are no longer counted up big under it: 2026-12-03, @jeffrey: "no need to show braincells large when loading / logging in")
      const s1 = Math.max(1, Math.min(U, Math.floor((W * 0.8) / (top.width + 2)))), s2 = Math.max(U, Math.min(2 * U, Math.floor((W * 0.8) / ((cells?.width || 0) + 11))));
      const kept = (i, n) => i < Math.ceil(n * (1 - arrival.out)) && arrival.t > i * 0.04;
      const m = model(({ rect: worldRect }) => {
        const rect = flip(worldRect);
        const letters = (line, s, left, foot, ink) => line.letters.forEach((pixels, i) => {
          if (!kept(i, line.letters.length)) return;
          for (const [x, y] of pixels) {
            rect(left + x * s + s, foot + y * s - s, 0.000002, s, s, INK); // (each letter over its shadow, a square down and across)
            rect(left + x * s, foot + y * s, 0.000001, s, s, ink(i));
          }
        });
        const foot1 = Math.round(H * 0.12);
        // 🎨 Each letter in the handle's own colour (2026-12-03, @jeffrey: "per color character the handle … so its cuter"): its saved colours, else AC's rainbow, as paint.mjs handleText has them.
        letters(top, s1, -Math.round((top.width * s1) / 2), foot1, i => handleInk(arrival.colors, i));
        if (cells && arrival.t > 0.25) {
          const wide = (cells.width + 9) * s2, left = -Math.round(wide / 2), foot2 = foot1 - 14 * s2;
          if (kept(0, 1)) brain.forEach((row, r) => [...row].forEach((on, c) => {
            if (on !== '#') return;
            rect(left + c * s2 + s2, foot2 + (6 - r) * s2 - s2, 0.000002, s2, s2, INK);
            rect(left + c * s2, foot2 + (6 - r) * s2, 0.000001, s2, s2, r === 2 && c === 3 ? 0x8e44ff : 0xb46bff);
          }));
          letters(cells, s2, left + 9 * s2, foot2, () => 0xd7a6ff);
        }
      });
      hudOverlay('arrival', m, W, H, false);
    }
    // Keep the space above the graph when the clock or invitation
    // disappears. Release it on resize or when the graph is closed.
    if (grid && !seats) {
      // Reserve the prompt badge on both sides of Escape so the chart
      // and the opening in the paper land on the same pixels.
      if (blueprint || stats) chartTop = Math.max(chartTop, hud.safeY + (badgeHeight + 3) * hud.unit);
      if (stats && playChart?.width === W && playChart.height === H)
        chartTop = Math.max(chartTop, playChart.top);
      if (playChart?.top !== chartTop || playChart.width !== W || playChart.height !== H)
        playChart = { width: W, height: H, top: chartTop };
    } else playChart = null;
    // Rax supplies scene readings and draws the shared AC panel as a HUD mesh.
    if (stats && (!seats || side === tvWindow().raxLocalSlots.at(-1))) {
      const { unit } = hud, at = camera || me;
      const GOOD = 0x77dda2, WARN = 0xffcf69, BAD = 0xff8580;
      const grade = v => v < .6 ? GOOD : v < .85 ? WARN : BAD; // (a reading's own colour: how near its limit it runs)
      const shortCount = n => n >= 10000 ? Math.round(n / 1000) + 'k' : n >= 1000 ? (n / 1000).toFixed(1) + 'k' : String(n);
      const signed = (n, d = 1) => (n >= 0 ? '+' : '') + n.toFixed(d);
      const groups = [], group = name => { groups.push({ name, ink: chartInk.get(name), rows: [] }); return groups.at(-1).rows; };
      const frame = group('frame'), under = Math.floor(below60Ms / 1000);
      frame.push({ icon: 'clock', label: 'u60', value: Math.min(1, under / 60), text: under + 's', ink: under ? grade(.6 + under / 150) : GOOD });
      frame.push({ icon: 'grid', label: 'qual', value: worldScale, text: Math.round(worldScale * 100) + '%', ink: grade(1.45 - worldScale) });
      frame.push({ icon: 'tri', label: 'tri', value: lensFull, text: Math.round(lensFull * 100) + '%', ink: grade(lensFull) });
      const last = host.frameGeometry;
      // (World, HUD and line triangles are one bar in three parts, and their sum.)
      if (last) frame.push({ icon: 'box', label: 'geo', parts: [[last.world, 0x8fb8ff], [last.hud, 0xd3b4ff], [last.strokes, 0xffc77e]], text: shortCount(last.world + last.hud + last.strokes), ink: chartInk.get('frame') });
      if (seats) {
        const link = group('link');
        for (const [index, data] of seats.entries()) {
          if (!data) continue;
          link.push({ icon: 'echo', label: 'P' + (index + 1), value: data.quality, text: Math.round(data.quality * 100) + '%', ink: grade(1.45 - data.quality) });
          if (data.physics) link.push({ icon: data.physics.grounded ? 'ground' : 'air', label: 'P' + (index + 1), value: Math.min(1, data.physics.speed / 12), text: data.physics.speed.toFixed(1) });
        }
      } else if (topConnection?.snapshotAge != null) {
        const link = group('link'), ms = (icon, label, n, full) => link.push({ icon, label, value: Math.min(1, n / full), text: Math.round(n) + 'ms', ink: grade(n / full) });
        ms('echo', 'echo', topConnection.jitter, 60);
        ms('wave', 'jit', topConnection.arrivalJitter, 60);
        ms('age', 'age', topConnection.snapshotAge, 250);
        link.push({ icon: 'queue', label: 'que', value: Math.min(1, topConnection.queued / 8192), text: shortCount(topConnection.queued), ink: grade(topConnection.queued / 8192) });
      }
      // 📡 The wire, the last second of it (wire.mjs; 2026-12-09, @jeffrey: "add to the ` debug menu"): how late the socket's snapshots landed, how many of the late ones the wire held up and how many this page did, the datagram lane (the share of the others' ticks it brought first, else on or off), how far the server's word moved this body, and how far behind the others are played.
      if (lanes && !seats) {
        const w = group('wire'), per = (n) => n ? grade(.6 + n / 20) : GOOD;
        w.push({ icon: 'wave', label: 'late', value: Math.min(1, lanes.late95 / 60), text: lanes.late95 + 'ms', ink: grade(lanes.late95 / 60) });
        w.push({ icon: 'bang', label: 'wire', value: Math.min(1, lanes.wire / 10), text: String(lanes.wire), ink: per(lanes.wire) });
        w.push({ icon: 'here', label: 'here', value: Math.min(1, lanes.own / 10), text: String(lanes.own), ink: per(lanes.own) });
        const ticks = lanes.first + lanes.wsFirst, share = ticks ? lanes.first / ticks : 0;
        w.push(!lanes.udp ? { icon: 'udp', label: 'udp', text: 'off', ink: WARN }
          : ticks ? { icon: 'udp', label: 'udp', value: share, text: Math.round(share * 100) + '%', ink: grade(1.45 - share) }
          : { icon: 'udp', label: 'udp', text: 'on', ink: GOOD });
        w.push({ icon: 'fix', label: 'fix', value: Math.min(1, lanes.fixMaxCm / 20), text: lanes.fixMaxCm + 'cm', ink: grade(lanes.fixMaxCm / 20) });
        if (lanes.delay) w.push({ icon: 'age', label: 'buf', value: Math.min(1, lanes.delay / 250), text: lanes.delay + 'ms', ink: grade(lanes.delay / 250) });
        if (lanes.ballFrames) {
          w.push({ icon: 'fix', label: 'ball', value: Math.min(1, lanes.ballJumpCm / 15), text: lanes.ballJumpCm + 'cm', ink: grade(lanes.ballJumpCm / 15) });
          w.push({ icon: 'age', label: 'gap', value: Math.min(1, lanes.ballGapMs / 250), text: lanes.ballGapMs + 'ms', ink: grade(lanes.ballGapMs / 250) });
          if (lanes.ballHolds) w.push({ icon: 'bang', label: 'hold', text: String(lanes.ballHolds), ink: BAD });
        }
      }
      // 🧮 The page this world sits in, so one panel reads for the whole window: its display frames, the worker's busy share and paint time, frames over 50 ms and memory.
      if (pageStats && !seats) {
        const p = group('page'), full = 60; // The same reference line as the sparkline.
        p.push({ icon: 'clock', label: 'ac', value: Math.min(1, pageStats.fps / full), text: Math.round(pageStats.fps) + 'fps', ink: grade(1.45 - Math.min(1, pageStats.fps / full)) });
        if (pageStats.work) {
          p.push({ icon: 'fast', label: 'wk', value: pageStats.work.busy, text: Math.round(pageStats.work.busy * 100) + '%', ink: grade(pageStats.work.busy) });
          p.push({ icon: 'box', label: 'pnt', value: Math.min(1, pageStats.work.paintMs / 16.7), text: pageStats.work.paintMs.toFixed(1) + 'ms', ink: grade(pageStats.work.paintMs / 16.7) });
        }
        if (pageStats.long) p.push({ icon: 'bang', label: 'long', text: pageStats.long + ' ' + pageStats.worstMs + 'ms', ink: WARN });
        if (pageStats.mb) p.push({ icon: 'grid', label: 'mem', value: Math.min(1, pageStats.mb / 4096), text: pageStats.mb >= 1024 ? (pageStats.mb / 1024).toFixed(1) + 'G' : Math.round(pageStats.mb) + 'M' });
      }
      if (debugRate !== null || (physicsDebug && !seats)) {
        const motion = group('motion');
        if (debugRate !== null) motion.push({ icon: 'fast', label: 'sim', text: debugRate + 'x' });
        if (physicsDebug && !seats) {
          const { grounded, speed, vy, hop } = physicsDebug;
          motion.push({ icon: grounded ? 'ground' : 'air', label: 'spd', value: Math.min(1, speed / 12), text: speed.toFixed(1) });
          motion.push({ icon: vy < 0 ? 's' : 'n', label: 'vert', swing: Math.max(-1, Math.min(1, vy / 10)), text: signed(vy) });
          if (paths?.duel) {
            const {distance,rows:[hand]}=paths.duel;
            motion.push({icon:'fix',label:'rng',text:distance.toFixed(2)+'m',
              ink:hand.inRange ? GOOD : WARN,value:Math.min(1,distance/(MOVES[hand.name]?.reach || 3))});
          }
          if (hop?.board && grounded) motion.push({ icon: 'fast', label: 'roll', text: signed(me.monowheel?.speed || 0) });
          else if (hop) motion.push({ icon: 'hop', label: 'hop', text: hop.steps + 't' }, { icon: 'plus', label: 'gain', swing: Math.max(-1, Math.min(1, hop.gain / 2)), text: signed(hop.gain, 2) });
        }
      }
      if (weather && at) {
        const air = airAt(weather, at.x + (place?.x || 0), at.y, at.z + (place?.z || 0), Date.now() / 1000, { day: sun(phase()) });
        const compass = ['n', 'ne', 'e', 'se', 's', 'sw', 'w', 'nw'][(Math.round(Math.atan2(air.x, air.z) / (Math.PI / 4)) + 8) % 8];
        const wind = Math.hypot(air.x, air.z);
        // (The wind's mark is an arrow the way it blows.)
        group('air').push({ icon: compass, label: compass, value: Math.min(1, wind / 10), text: wind.toFixed(1) },
          { icon: air.y < 0 ? 's' : 'n', label: 'lift', swing: Math.max(-1, Math.min(1, air.y / 4)), text: signed(air.y) });
      }
      // 📐 (It ends over the controls: the room it is given is only as far as the legend's top where the two share a column.)
      const legendBox = cornerHint?.box, sw = Math.floor(W / unit), margin = Math.floor(hud.safeX / unit), top0 = Math.ceil(chartTop / unit);
      const width = panelWidth(sw - 2 * margin);
      const right = W - hud.safeX;
      let floor = H - hud.safeY;
      if (legendBox && legendBox.x + legendBox.w > right - (width + 12)*unit)
        floor = Math.min(floor, legendBox.y - 2*unit);
      for (const r of hudPack.taken) {
        if (r.x + r.w + 2*unit > right - width*unit && r.y >= top0*unit)
          floor = Math.min(floor, r.y - 2*unit);
      }
      floor = floor / unit - top0;
      if (stallNote) {
        const stall = group('stall'), wide = width - 11;
        let line = '';
        for (const word of stallNote.split(' ')) {
          if (line && smallWidth(line + ' ' + word) > wide) { stall.push({ words: line }); line = ''; }
          line += (line ? ' ' : '') + word;
        }
        stall.push({ words: line });
        stall[0].icon = 'bang';
        for (const row of stall) row.ink = BAD;
      }
      const fit = fitFramePanel(groups, width, floor, backend);
      const { shown, height } = fit;
      const chart = hudPack.place('debug-chart', { x: right - width*unit, y: top0*unit, w: width*unit, h: height*unit });
      if (chart) {
        const left = chart.x - W / 2, top = H / 2 - chart.y;
        // Sample and submit every frame. Rebuild the glyphs at the AC
        // meter's 10 Hz, or immediately if the sheet changes their bounds.
        if (!chartMesh || now - chartMesh.at >= 100 || filmActors || seats ||
            chartMesh.left !== left || chartMesh.top !== top || chartMesh.unit !== unit ||
            chartMesh.width !== width || chartMesh.height !== height || chartMesh.backend !== backend ||
            chartMesh.stallNote !== stallNote || chartMesh.blueprint !== blueprint) {
          const face = model(({ rect: worldRect, small }) => {
            const rect = flip(worldRect);
            const box = (x, y, w, h, color, z = 2) => w > 0 && h > 0 && rect(left + x * unit, top - (y + h) * unit, z * 0.000001, w * unit, h * unit, color);
            const text = (line, x, y, color) => shadowed(small, line, left + (x + smallWidth(line) / 2) * unit, top - (y + 1) * unit, unit, color);
            frameChart.draw({ box, text, measure: smallWidth }, fit);
          }, undefined, filmActors ? null : chartKeep);
          const backing = model(({ rect }) => {
            const band = (y0, y1, ink) => rect(-left - width * unit, top - y1 * unit, .09, width * unit, (y1 - y0) * unit, blendInk(plateBase, ink, .34));
            band(0, shown[0]?.y ?? height, chartInk.get('frame'));
            for (const [i, g] of shown.entries()) band(g.y, shown[i + 1]?.y ?? height, g.ink);
          }, undefined, filmActors ? null : chartBackKeep);
          chartMesh = { face, backing, at: now, left, top, unit, width, height, backend, stallNote, blueprint };
        }
        projector.overlay(chartMesh.backing, W, H, true, .25);
        projector.overlay(chartMesh.face, W, H);
        if (filmActors || seats) chartMesh = null;
      } else chartMesh = null;
    } else chartMesh = null;
    // The two tracks use the same tick scale. The white cursor is the
    // visible hand, amber while pending. The dot below is the latest sample.
    if (paths?.duel && !radial) {
      const u=Math.max(1,Math.min(hud.unit,Math.floor((W-2*hud.safeX)/148)));
      const w=148*u, h=25*u;
      const at=hudPack.place('saber-timing',{x:Math.round((W-w)/2),y:Math.round(H*.84-h/2),w,h});
      if (at) {
        const left=at.x-W/2, top=H/2-at.y;
        projector.overlay(model(({rect:worldRect,small})=>{
          const rect=flip(worldRect);
          rect(left,top-h,.000008,w,h,0x10192e);
          const box=(x,y,w,h,c,z=4)=>rect(left+x*u,top-(y+h)*u,z*.000001,w*u,h*u,c);
          const text=(s,x,y,c)=>shadowed(small,s,left+(x+smallWidth(s)/2)*u,top-y*u,u,c);
          for (const [i,row] of paths.duel.rows.entries()) {
            const y=3+i*11, spec=MOVES[row.name], ink=row.pending ? 0xffaa42 : row.color;
            text(i ? 'foe' : 'you',3,y,row.color);
            text(row.name || '-',19,y,ink);
            text(timingLabel(row),110,y,row.phase==='contact' || row.phase==='guard' ? 0x65fa80 : PAPER);
            if (!spec) continue;
            const x=t=>47+Math.round(t*1.6);
            box(x(0),y+2,x(spec.ticks)-x(0),3,0x495575,7);
            if (spec.contact) box(x(0),y+2,x(spec.contact)-x(0),3,row.color,6);
            if (spec.guard || spec.contact)
              box(x(spec.contact || 0),y+1,spec.guard ? x(spec.guard)-x(0) : 2,5,0x65fa80,5);
            if (row.phase!=='ready') box(x(row.age),y,2,7,row.pending ? 0xffaa42 : PAPER);
            if (row.sample!=null) box(x(row.sample),y+7,2,2,0xff79db);
          }
        }),W,H);
      }
    }
    // The address locates the body or drone and returns to the prompt when tapped.
    // ⏳ (FF1) A pad nobody has touched is let go after a while: the warning is in the pane, in the game's own letters, as everything else is.
    if (idleSeconds) {
      const u=hud.unit, ink=idleSeconds<=3 ? 0xff6a5a : 0xffd485;
      const number=schemeText.centeredNumber(idleSeconds,2*u,ink);
      const caption='move your stick to stay';
      const scale=Math.min(2*u, Math.max(1,Math.floor((W-2*hud.safeX)/(smallWidth(caption)+1))));
      hudOverlay('idle-warning', model(({rect,small})=>{
        const top=14*u;
        small(caption,u,top-u,.000002,scale,INK);
        small(caption,0,top,0,scale,ink);
        schemeText.drawSchemeLine(flip(rect),number,number.offset,top-10*scale-2*u,INK);
      }),W,H);
    }
    // Tricks stack above the live count, leaving the landing spot clear.
    if (!focusedBowl && !bare && !xr && !replaying && seat >= 0) {
      const combo = trampolineCombo(me);
      // 🤸 The flips turned in this air, from the second, as the announcer counts them (trick-calls.mjs).
      const turned = flipsDone(me), flips = turned >= 2 ? 'x' + turned + ' flips' : null;
      // 🏅 A run that just ended: how many and where it placed, over the three longest (trick-hud.mjs).
      const ended = trickEnd && trickEndLines(trickEnd, TRICK_GAMES, myHandle ? '@' + myHandle : null);
      if (completedTrick || combo || bopCombo || flips || ended) {
        const u = hud.unit;
        let y = Math.max(12 * u, Math.round(H * .07)) + 4 * u;
        const award = (id, label, ink) => {
          hudOverlay(id, model(({ small }) => shadowed(small, label, 0, y, u, ink)), W, H);
          y += 12 * u;
        };
        if (combo && ship && stageScheme === 'practice') {
          const bounce = me.trampolineBeat, n = bounce.rebounds;
          if (bounceInk?.n !== n || bounceInk.W !== W || bounceInk.H !== H || bounceInk.safeX !== hud.safeX)
            bounceInk = bounceCounter(n, W, H, hud.safeX);
          const mesh = model(({ rect }) => bounceInk.draw(rect, bounce, reducedMotion?.matches), undefined, filmActors ? null : bounceKeep);
          const count = hudOverlay('trampoline-combo', mesh, W, H, false, { hit: bounceInk.bounds });
          if (count) {
            y = H / 2 - count.at.y + 12 * u;
            // Keep each expression beside its answer or omit it on a crowded HUD.
            if (!count.dx && !count.dy) bounceInk.sides.forEach((side, i) =>
              hudOverlay(i ? 'trampoline-right' : 'trampoline-left', side, W, H, false, { fixed: true }));
          }
        } else if (combo) {
          const launch = me.trampolineBeat.phase === 'rise' && me.trampolineBeat.progress < .25;
          award('trampoline-combo', combo, launch ? 0xffd485 : 0x80fcd1);
        }
        if (bopCombo) award('bop-combo', bopCombo, 0xff7ab8);
        if (flips) award('flip-combo', flips, 0xff9bd3);
        if (completedTrick) award('trick-award', completedTrick, 0xffd485);
        if (ended) hudOverlay('trick-end', model(({ small }) => {
          // Read down from the run to the third place, the whole card above any live line.
          let top = y + 10 * u * ended.rows.length;
          shadowed(small, ended.summary, 0, top, u, ended.record ? 0xffd485 : 0x80fcd1);
          for (const place of ended.rows) shadowed(small, place.text, 0, top -= 10 * u, u, place.own ? 0xfff4bc : 0xaebcc6);
        }), W, H);
      }
    }
    // ⏳ A death being watched: the seconds until the body stands by itself, over a bar that runs down (death-show.mjs SHOW.watch). Nothing to press.
    if (deathRise && !xr && !bare) {
      const u = hud.unit, secs = String(Math.max(1, Math.ceil(deathRise.left / 1000))), word = 'rise in ' + secs;
      const w = 64 * u, h = 17 * u, k = Math.max(0, Math.min(1, deathRise.left / deathRise.of));
      const at = { x: Math.round((W - w) / 2), y: Math.round(H * .78) };
      hudOverlay('death-rise', model(({ rect, small }) => {
        const box = (x, y, bw, bh, color, depth) => rect(W / 2 - at.x - x - bw, H / 2 - at.y - y - bh, depth, bw, bh, color);
        box(0, 0, w, h, 0x18252d, 0.000004);
        small(word, at.x + w / 2 - W / 2, H / 2 - at.y - 3 * u, 0.000001, u, 0xf3f1df);
        box(2 * u, 12 * u, w - 4 * u, 3 * u, 0x0b1418, 0.000003);
        box(2 * u, 12 * u, Math.round((w - 4 * u) * k / u) * u, 3 * u, deathRise.left < 3000 ? 0xff6a5a : 0x74dfac, 0.000002);
      }), W, H);
    }
    };
    drawHud5();
    // Reserve the rows immediately after the coordinates, before placing any notices.
    const drawHud6 = () => {
    const activeDrill = training && (training.seat===seat || pilotOwnsScheme) && training.phase!=='victory';
    if (activeDrill && !replaying) lastDrillResult=null;
    const result = !activeDrill && me?.alive && !deathRise && seat>=0 && trainingResult?.result;
    if (result && trainingResult.endedAt!==lastDrillResult) {
      lastDrillResult=trainingResult.endedAt;
      drillResultAt=now;
    }
    objective = undefined;
    const climb = !offline && obby && schemeText.obbyObjective(obby,seat,me,obbyTick,reducedMotion?.matches,members,padInk);
    const inDuel = duel && (duel.holders.includes(seat) || duel.result?.winner===seat || duel.result?.loser===seat);
    const bout = !offline && duel && (inDuel || (!flowerCard && !climb && soccer?.scheme!=='soccer')) &&
      schemeText.duelObjective(duel,members,seat,players,trainingTick,
        input==='pad' ? PROFILES[padLayoutShown()]?.use || 'RT' : input==='touch' && !freeCursor ? duel.kind==='rocket' ? 'Tap' : 'Strike' : 'F');
    if (survival && !offline) {
      objective = survivalObjective(survival,waveTick,me);
    } else if (fieldResult && !offline) {
      objective=fieldResult;
    } else if (bout && !fallingNow) {
      objective = bout;
    } else if (flowerCard && !fallingNow) {
      objective = flowerCard;
    } else if (climb) {
      objective = climb;
    } else if (!offline && (soccer?.scheme==='soccer' || (serveOffer && (soccer?.scores?.length || soccer?.bops?.length)))) {
      objective=schemeText.ballObjective(soccer,members,seat,trainingTick,combos);
    } else if (activeDrill || (result && now-drillResultAt<6000)) {
      const run=activeDrill?training:trainingResult;
      const heldGun=items?.some(it=>it.holder===training?.seat && it.kind==='shoot');
      const headline=schemeText.schemeHeadline(run,result,heldGun);
      objective={name:'TRAIN',progress:run.kills+'/'+run.goal,result,won:result==='won',
        elapsedTicks:(run.endedAt ?? trainingTick)-run.startedAt,pulse:trainingPulse && !reducedMotion?.matches,
        action:result?headline.phase:headline.action};
    } else if (waveGoal) {
      objective={name:'WAVE',progress:waveGoal.sub?.replace(/^wave /,'') || (waveGoal.tag==='clock'?'1':waveGoal.count+' HP'),action:waveGoal.tag==='clock'?'Get ready':waveGoal.sub?waveGoal.count:waveGoal.text,
        count:waveGoal.tag==='clock'?Number(waveGoal.count):0};
    }
    const nextScheme = objective && (objective.name + ':' + (
      objective.name==='RAXETTE' || objective.name==='ROCKET FIGHT' ? 'duel' : objective.name==='FF' ? objective.progress : objective.name==='RAX BALL' ? soccer.startedAt :
      objective.name==='OBBY' ? obby.startedAt : activeDrill ? training.startedAt : ''));
    if (nextScheme !== schemeKey) { schemeKey=nextScheme; schemeAt=now; schemeInk=null; }
    const showScheme = !bare && !xr && !replaying && !prompt?.open && !chat?.open && !wristOpen && !radial;
    let karaoke=false;
    if (showScheme && !offline && obby && (objective===climb || seat<0)) {
      const singer=seat<0 ? schemeText.obbySinger(obby,spectatorFocus?.seat) : seat;
      const score=seat<0 && singer!=null
        ? schemeText.obbyObjective(obby,singer,players[singer],obbyTick,reducedMotion?.matches,members,padInk)
        : climb;
      if (score?.syllable) {
        const frame=score.butterfly;
        const size=Math.floor(Math.min(H*.21,W*.33));
        const y=Math.max(hud.safeY+5*hud.unit,Math.round(H*.072));
        const key=[W,H,y,frame.song,frame.i,frame.phase,score.settled].join('/');
        if (karaokeInk?.key!==key)
          karaokeInk={key,mesh:model(({rect})=>cards.drawKaraoke(flip(rect),H/2-y,size,{...frame,settled:score.settled}))};
        karaoke=!!hudOverlay('obby-karaoke',karaokeInk.mesh,W,H,false);
      }
    }
    if (objective && showScheme) {
      const u=hud.unit, court=objective.name==='RAX BALL', obbyCard=objective.name==='OBBY', gap=court ? 6 : 0;
      const x=promptX+gap*u;
      let y=promptY+((cornerRows+buildLines.length)*10+3+gap)*u;
      // On phones, start below the clock so the whole board fits beside the action.
      if ((court || obbyCard) && clockBox && clockBox.x<x+166*u) y=Math.max(y,clockBox.y+clockBox.h+2*u);
      // Keep the centre open and leave room for the right-hand performance chart.
      const height=Math.max(20*u,Math.floor(Math.min(H*(court ? .38 : .32),H/2-y-8*u,obbyCard ? 55*u : survival ? 46*u : Infinity)));
      const right=Math.min(W-hud.safeX,...hudPack.taken
        .filter(r=>r.x>x && r.y<y+height && r.y+r.h>y).map(r=>r.x-2*u));
      const width=Math.max(0,Math.min(right-x,obbyCard ? 142*u : survival ? 164*u : Math.max(208*u,Math.floor(W*.5))));
      const painting=court && soccer.painting;
      const credit=painting && '#'+painting.code+' '+painting.artist;
      const open=reducedMotion?.matches ? 1 : clamp((now-schemeAt)/280,0,1);
      // Rebuild only when the visible second, pen, task or layout changes.
      const key=JSON.stringify([W,H,x,y,u,width,height,credit,open,karaoke,objective.name,objective.action,
        objective.progress,objective.count,objective.result,objective.won,objective.pulse,objective.leaders,
        objective.butterfly?.song,objective.butterfly?.i,objective.butterfly?.phase,objective.settled,Math.floor((objective.elapsedTicks || 0)/HZ)]);
      if (schemeInk?.key!==key || schemeInk.collection!==objective.collection) {
        const card=schemeText.schemeDisplay({...objective,credit,width,height,unit:u,karaoke},scoreBoard.raxballBoard);
        const mesh=model(({rect})=>{
          const left=x-W/2, top=H/2-y, paint=flip(rect);
          if (card.frame) return cards.drawSchemeCard(paint,card,left,top,open,schemeText.drawSchemeLine,scoreBoard.drawRaxballBoard);
          if (card.digit) schemeText.drawSchemeLine(paint,card.digit,left+7*u+card.digit.offset,top,INK);
          schemeText.drawSchemeLine(paint,card.title,left+card.inset,top,INK);
          schemeText.drawSchemeLine(paint,card.task,left+card.inset,top-10*u,INK);
          card.rows.forEach((row,i)=>schemeText.drawSchemeLine(paint,row,left+card.inset,top-(20+10*i)*u,INK));
        });
        schemeInk={key,card,mesh,collection:objective.collection};
      }
      const {card,mesh}=schemeInk;
      hudOverlay('scheme',mesh,W,H,!card.frame,card.frame ? undefined : {spacing:0});
      cornerRows+=Math.ceil((card.height+(3+gap)*u)/(10*u));
    }
    // The quiet invitation shares the top row. A blocked action owns
    // the centre of this player's canvas, including in split screen.
    if (trial && !bare && !mirrored && !xr && (!camera || docked) && !replaying && !orbit && !gibShop?.open) {
      const hint = handleHint(trial, freeCursor ? 'keys' : input, hudPack, W, H, hud.unit, pixelScale, now, reducedMotion?.matches);
      if (hint) {
        const {at, mesh, label} = hint, sx = pointerBox.width/W, sy = pointerBox.height/H;
        handleMesh = mesh;
        handleBounds = {label, left:pointerBox.left+at.x*sx, top:pointerBox.top+at.y*sy,
          width:at.w*sx, height:at.h*sy};
      }
    }
    // A shared idle clock stays visible after stepping away from the button.
    // Reserve it after the standings so the two games can run together.
    const remaining = showScheme && !offline ? obbyResetSeconds(obby,obbyTick) : null;
    if (remaining!=null) {
      const u=hud.unit, w=78*u, h=16*u;
      const at=hudPack.reserve('obby-reset','tr',w,h);
      if (at) {
        const left=at.x-W/2, top=H/2-at.y;
        if (obbyClock?.song!==obby.song || obbyClock?.remaining!==remaining || obbyClock.left!==left || obbyClock.top!==top || obbyClock.u!==u) {
          const color=remaining>10 ? 0x58ffda : remaining>5 ? 0xffd561 : 0xff74b6;
          const mesh=model(({rect:raw,small})=>{
            const rect=flip(raw);
            rect(left,top-h,.000004,w,h,0x0e142e);
            drawSymbol(rect,obby.song==='fire' ? 'campfire' : 'butterfly',left+3*u,top-2*u,u,color,false);
            const label=remaining ? 'OBBY RESET' : 'OBBY RESETTING';
            small(label,left+(15+smallWidth(label)/2)*u,top-3*u,0,u,remaining ? 0xe0ebff : color);
            if (remaining) {
              const time=remaining+'s';
              rect(left+57*u,top-13*u,.000003,21*u,13*u,color);
              small(time,left+(67+smallWidth(time)%2/2)*u,top-3*u,0,u,0x090e22);
              rect(left,top-h,.000003,w,2*u,0x303e5c);
              rect(left,top-h,.000002,Math.round(w/u*remaining/OBBY_IDLE_SECONDS)*u,2*u,color);
            }
          });
          obbyClock={song:obby.song,remaining,left,top,u,mesh};
        }
        projector.overlay(obbyClock.mesh,W,H);
      }
    }
    if (gauge && Number.isFinite(gauge.rpm) && !bare) {
      const { unit } = hud;
      const dt = flightDash ? now - flightDash.at : Infinity;
      const blend = reducedMotion?.matches || dt > 250 ? 1 : 1 - Math.exp(-Math.max(0, dt) / 85);
      const rpm = Math.round(gauge.rpm / 10) * 10, mph = Math.round(gauge.mph);
      const ease = (old, value) => Math.abs(value - old) < .06 || blend === 1 ? value : old + (value - old) * blend;
      flightDash = { at: now, mph: ease(flightDash?.mph ?? mph, mph), rpm: ease(flightDash?.rpm ?? rpm, rpm) };
      const size = W < 170 * unit ? unit : 2 * unit;
      const speedDigits = Math.max(3, String(Math.ceil(flightDash.mph)).length);
      const rpmDigits = Math.max(5, String(Math.ceil(flightDash.rpm)).length);
      const widths = [speedDigits * 5 * size, (rpmDigits * 5 + 4) * size, Math.max(15,5*String(Math.round(gauge.feet)).length) * size];
      // 📐 The same clear room on every side of what the dash says (2026-12-05, @jeffrey: "can the led sign have nice margin too … better padding"): the figures stood against the rule over them and against the left edge, and a label's descender in the plate's rim. Inside the rim: the rule, two clear rows, the figures, one, the labels, two; three clear columns at each side.
      const gap = 6 * unit, pad = 5 * unit;
      const w = widths.reduce((a,b) => a+b) + 2 * (gap+pad), h = 8 * size + 18 * unit;
      const at = hudPack.reserve('drone-gauges', 'bc', w, h, Math.round(H*.92 - h/2));
      if (at) {
        const left = at.x-W/2, top = H/2-at.y;
        projector.overlay(flightDashBacking(left,top,w,h,unit),W,H,true);
        const mesh = model(({ small,rect:raw }) => {
          const rect=flip(raw);
          const segment = (ch,cx,y,z,u,ink,l,r,b,t) => segmentedDigit(rect,ch,cx,y,u,ink,b,t);
          rect(left+2*unit,top-h+2*unit,.000003,w-4*unit,h-4*unit,0x172627);
          rect(left+2*unit,top-3*unit,.000002,w-4*unit,unit,0x425258);
          let x = left + pad;
          for (const [i, label] of ['mph', 'rpm', 'ft'].entries()) {
            const center = x + widths[i]/2, y = top-5*unit;
            if (i===2) {
              const digits=String(Math.round(gauge.feet));
              for (let n=0;n<digits.length;n++)
                segmentedDigit(rect,digits[n],center+(n-(digits.length-1)/2)*5*size,y-size,size,0xb2d9b6,y-8*size,y);
            } else flightDigits(segment, i===0 ? flightDash.mph : flightDash.rpm, i===0 ? speedDigits : rpmDigits,
              i===0 ? 1 : 10, center, y, size, i===0 ? 0xaeecd6 : 0x83d4d6, false);
            small(label, center, y-8*size-unit, 0, unit, 0xa8b8c6);
            x += widths[i] + gap;
          }
        });
        projector.overlay(mesh, W, H);
      }
    } else flightDash = null;
    // 🌀 The drift cursor (spin.mjs): the eye whirls with the body, the aim does not. The mark is in the room, where the aim points
    // (2026-12-13, @jeffrey: "can the yellow cursor dot make more sense spatially?"; it rode a ring round the middle of the screen): a spot
    // twelve metres out along the aim, so it sweeps across the picture as the room does and is on what a shot will fly at. With the aim out
    // of the picture it waits at the edge it will come back in by, pointing that way.
    if (Number.isFinite(spinAim) && !bare) {
      const u = hud.unit, f = projector.forward, e = projector.eye;
      const out = direction(Math.atan2(f[0], f[2]) * 180 / Math.PI + spinAim, me?.lookPitch ?? me?.pitch ?? 0);
      const s = projector.project(e.x + out.x * 12, e.y + out.y * 12, e.z + out.z * 12);
      const seen = s && Math.abs(s.x) < .94 && Math.abs(s.y) < .9;
      const left = ((spinAim % 360) + 360) % 360 < 180, edge = W / 2 - 9 * u; // (positive is to the left)
      const x = Math.round((seen ? s.x * W / 2 : left ? -edge : edge) / u) * u, y = seen ? Math.round(s.y * H / 2 / u) * u : 0;
      projector.overlay(model(({ rect: raw }) => {
        const rect = flip(raw);
        rect(x - 2.5 * u, y - 2.5 * u, 0.000002, 5 * u, 5 * u, INK);
        rect(x - 1.5 * u, y - 1.5 * u, 0, 3 * u, 3 * u, 0xffd750);
        if (!seen) for (let k = 1; k <= 3; k++) rect(x + (left ? -1 : 1) * (2.5 + k) * u - u / 2, y - (3.5 - k) * u, 0, u, (7 - 2 * k) * u, 0xffd750); // (an arrowhead out toward the edge)
      }), W, H);
    }
    const dashboardRide = me?.monowheel;
    const boardGauge = gauge && !bare && !Number.isFinite(gauge.rpm) && dashboardRide;
    if (boardGauge) {
      const skate = dashboardRide.type === 'skateboard', {unit:u} = hud;
      const dt = boardDash?.type === dashboardRide.type ? now - boardDash.at : Infinity;
      const value = reducedMotion?.matches || dt > 250 ? gauge.mph : boardDash.value + (gauge.mph - boardDash.value) * (1 - Math.exp(-dt / 80));
      boardDash = {at:now, type:dashboardRide.type, value};
      const mode = skate ? (!me.onGround ? 'air' : dashboardRide.stroke ? 'push' : dashboardRide.braking ? 'brake' : Math.abs(dashboardRide.lean || 0) > .18 ? 'carve' : value < 1 ? 'rest' : 'roll')
        : dashboardRide.turbo ? 'turbo' : dashboardRide.charge > 0 ? 'charge' : 'drive';
      const w = 70*u, h = 25*u, at = hudPack.reserve('vehicle-speed', 'bc', w, h, H-hud.safeY-h-2*u);
      if (at) {
        const left = at.x-W/2, top = H/2-at.y;
        const ink = skate ? 0xffdb99 : dashboardRide.turbo ? 0xe9abff : 0x98ecdc;
        projector.overlay(flightDashBacking(left,top,w,h,u,skate ? 0x302521 : 0x122d33),W,H,true);
        projector.overlay(model(({rect:raw,small})=>{
          const rect=flip(raw);
          flightDigits(small,value,Math.max(2,String(Math.round(value)).length),1,left+19*u,top-2*u,2*u,ink);
          small('mph',left+48*u,top-2*u,0,u,ink);
          small(mode,left+48*u,top-11*u,0,u,ink);
          const fill = skate ? Math.min(1,value/100) : dashboardRide.charge || 0;
          for (let i=0; i<10; i++) rect(left+(5+i*6)*u,top-h+2*u,0,4*u,2*u,i<fill*10 ? ink : skate ? 0x705548 : 0x355158);
        }),W,H);
      }
    } else boardDash=null;
    if (gauge && !Number.isFinite(gauge.rpm) && !boardGauge && !bare) {
      const { unit } = hud;
      const parts = Number.isFinite(gauge.spin) ? [[String(Math.round(gauge.spin)), 0xffd750], [' rpm', THEME.dim]] : [[String(Math.round(gauge.mph)), PAPER], [' mph', THEME.dim]];
      const width = parts.reduce((w, [t]) => w + smallWidth(t) + 1, 0) * unit;
      const at = placeMarker(W, H, { x: promptX, y: promptY + (cornerRows + promptRows + buildLines.length) * 10 * unit + 2 * unit,
        w: width, h: 10 * unit }, hudPack.taken, 2 * unit, hud);
      if (at) {
        hudPack.claim('vehicle-speed', at);
        const m = model(({ small }) => {
          let left = at.x - W / 2;
          const y = H / 2 - at.y - unit;
          for (const [t, ink] of parts) {
            const x = left + (smallWidth(t) / 2) * unit;
            if (t.trim()) { small(t, x + unit, y - unit, 0.000002, unit, INK); small(t, x, y, 0, unit, ink); }
            left += (smallWidth(t) + 1) * unit;
          }
        });
        projector.overlay(m, W, H);
      }
    }
    // 💬 RAX RADIO's DJ, in words: the line being said, at the foot of the screen over the portrait, in the tower's gold (client.mjs subtitleNow).
    if (subtitle && (!bare || episodeCamera) && !xr) {
      // 📐 (2026-12-03, @jeffrey: "make sure the radio captions dont overlap other ui elements": asked of the HUD's pack, over the portrait and the held gun, between the corners.)
      const { unit } = hud, most = Math.min(W * 0.8, layoutWidth * 0.5), lines = [];

      for (const word of subtitle.split(/\s+/)) {
        const tried = lines.length ? lines[lines.length - 1] + ' ' + word : word;
        if (lines.length && spanWidthOf([{ text: tried }], unit) <= most) lines[lines.length - 1] = tried;
        else lines.push(word);
      }
      const shown = lines.slice(-2);
      const base = -H / 2 + hud.safeY + 9 * unit;
      const m = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        shown.forEach((line, i) => drawSpans({ rect, text, small }, [{ text: line, color: 0xffd485 }], 0, base + (shown.length - 1 - i) * 10 * unit, unit, { shadow: INK }));
      });
      const avoid = gunEquipped ? [{ x: W/2-14*unit, y: H-hud.safeY-52*unit, w: 64*unit, h: 52*unit }] : [];
      hudOverlay('subtitle', m, W, H, true, { avoid });
    }
    // 🧭 At the foot of the screen (introRows, set with the controls): the first line coming in (how to move and where every other key is), a drone's keys, and a mode's own (in at a screen, chalk, the lift).
    if (introRows?.length && !bare && !xr) {
      const { unit } = hud;
      const wide = Math.ceil(Math.max(...introRows.map((row) => smallSpanWidth(row, unit))));
      const foot = footRows({ unit, width: W, height: H, safeX: hud.safeX, safeY: hud.safeY, wide, count: introRows.length }); // (hud-strips.mjs: uni's foot stands the same)
      // 🧍 (2026-12-03, @jeffrey: "make sure these commands dont overlap with avatar"): in third person the body's own place on the screen is taken first, so the rows stand clear of it.
      if (third && me?.alive) {
        const base = me.y - CFG.eyeHeight, turn = playerTurn(me);
        const pts = [-.1,2.05].flatMap(dy => [-.45,.45].map(dx => {
          const point = [me.x + dx, base + dy, me.z];
          return projector.project(...(turn ? turn.point(...point) : point));
        })).filter(Boolean);
        if (pts.length) {
          const xs = pts.map((p) => (p.x + 1) / 2 * layoutWidth), ys = pts.map((p) => (1 - p.y) / 2 * layoutHeight);
          const x0 = Math.max(0, Math.min(...xs)), x1 = Math.min(layoutWidth, Math.max(...xs)), y0 = Math.max(0, Math.min(...ys)), y1 = Math.min(layoutHeight, Math.max(...ys));
          if (x1 > x0 && y1 > y0) bodyBounds = { x: x0, y: y0, w: x1 - x0, h: y1 - y0 };
        }
      }
      // (Six rows up: a key's cap and its shadow hang six under the row's own foot, so their foot stands the screen's own margin from the edge, as the top strip's head does from the top. It was twelve on a tall screen, which left the foot's keys more than twice as far in as everything else: 2026-12-05, @jeffrey: "can our control bottom right margins equal the same top status bar margins".)
      const at = foot.box;
      const base = H/2 - at.y - at.h;
      const m = model(({ rect: worldRect, text, small }) => introRows.forEach((row, i) => drawSpans({ rect: flip(worldRect), text, small }, row, at.x + at.w / 2 - layoutWidth / 2, base + 4 * unit + foot.up(i), unit, { shadow: INK, tiny: true })));
      hudOverlay('intro', m, W, H, true, { avoid: controlClearance() });
    }
    // 📻 The station and what it is playing, for a few seconds when either changes (client.mjs nowPlayingShown): its name in the tower's gold, the title in paper, the artist dim, over the subtitles.
    if (nowPlaying && !bare && !xr && nowPlaying.out < 1) {
      const { unit } = hud;
      const spans = [{ text: nowPlaying.label, color: 0xffd485 }, ...(nowPlaying.title ? [{ text: '  ' + nowPlaying.title, color: PAPER }] : []), ...(nowPlaying.artist ? [{ text: '  ' + nowPlaying.artist, color: THEME.dim }] : [])];
      const base = -H / 2 + hud.safeY + 9 * unit;
      const m = model(({ rect: worldRect, text, small }) => drawSpans({ rect: flip(worldRect), text, small }, spans, 0, base + Math.round(nowPlaying.out * 6) * unit, unit, { shadow: INK }));
      hudOverlay('now-playing', m, W, H);
    }
    // 🪑 The seat let go after three idle minutes (room.mjs expireIdleSeats): said once on a small badge in the middle of the picture, a little over the crosshair, with the key that takes it back under it. It was a line of chat from "rax" up the left side (2026-12-05, @jeffrey: "i dont like rax seat released message formatting or placement or design", "more front and center", "a border and border radius").
    if (seatNotice && !confirmation && !bare && !xr && !radial && seatNotice.out < 1) {
      const { unit } = hud, pad = 5 * unit;
      const back = input === 'pad' ? 'hold [Y] return' : input === 'touch' ? '' : '{q} return';
      const title = [{ text: 'seat released', color: 0xffdb99 }];
      const under = [{ text: 'idle 3 min' + (back ? '   ' : ''), color: THEME.dim }, ...(back ? hintSpans(back, PAPER) : [])];
      const w = Math.ceil(Math.max(spanWidthOf(title, unit), smallSpanWidth(under, unit)) / unit) * unit + 2 * pad, h = 28 * unit;
      const at = hudPack.place('seat-notice', { x: Math.round((W - w) / 2), y: Math.round(H * 0.36 - h / 2) - Math.round(seatNotice.out * 6) * unit, w, h });
      if (at) {
        const left = at.x - W / 2, top = H / 2 - at.y, see = 1 - seatNotice.out;
        // (A row of the badge, `row` units down from its top: how far its rounded corner stands in from the side.)
        const rows = h / unit, corner = (row, round, of = rows) => { const k = Math.min(row, of - 1 - row); return k < round.length ? round[k] : 0; };
        const OUTER = [3, 2, 1], INNER = [2, 1];
        projector.overlay(model(({ rect: worldRect }) => {
          const rect = flip(worldRect);
          for (let row = 1; row < rows - 1; row++) { const inset = (1 + (corner(row - 1, INNER, rows - 2))) * unit; rect(left + inset, top - (row + 1) * unit, .000004, w - 2 * inset, unit, 0x1c1718); }
        }), W, H, true, see);
        projector.overlay(model(({ rect: worldRect, text, small }) => {
          const rect = flip(worldRect), pen = { rect, text, small }, cx = at.x + at.w / 2 - layoutWidth / 2;
          // The border: each row's outer span less its inner one.
          for (let row = 0; row < rows; row++) {
            const out = corner(row, OUTER) * unit, y = top - (row + 1) * unit;
            const inn = row === 0 || row === rows - 1 ? null : (1 + corner(row - 1, INNER, rows - 2)) * unit;
            if (inn === null) rect(left + out, y, .000003, w - 2 * out, unit, 0xb98f5a);
            else { rect(left + out, y, .000003, inn - out, unit, 0xb98f5a); rect(left + w - inn, y, .000003, inn - out, unit, 0xb98f5a); }
          }
          drawSpans(pen, title, cx, top - 5 * unit, unit, { shadow: INK });
          drawSpans(pen, under, cx, top - 16 * unit, unit, { shadow: INK, tiny: true });
        }), W, H, false, see);
      }
    }
    };
    drawHud6();
    // 📱 A scanned code, big in the middle of the picture (2026-12-07, @jeffrey: "when these codes are entered / read by rax we have a larger overlay … that doesnt add onto the sub qr code label … but shows on screen large … with a 180 second timeout … before it goes away and user has to retry to pair there"). The phone's sign-in page (hi.aesthetic.computer/activate) opens with the same eight letters in its box, and these are what they are checked against from across the room. They were one more line in the small label under the QR. They stay as long as the room keeps the scan (pairing.mjs PAIR_LIMITS.scanned, three minutes), the time left counting down under them, and go with it: the QR comes back new, to scan again. In the QR's own frame and plate, so the two read as one thing.
    // 📶 The headphones' link dropped: said on a small plate over the middle, the cut rune big beside why, while it lasts (2026-12-09, @jeffrey: "we can have a broken connection symbol on screen or something / with a bluetooth icon").
    const drawHud7 = () => {
    if (phonesLink && !phonesLink.linked && !bare && !xr && !radial && !(seatNotice && seatNotice.out < 1)) {
      const { unit } = hud, pad = 5 * unit, cell = 2 * unit, border = 0xa04a50;
      const title = [{ text: 'phones lost', color: 0xff9a9e }];
      const under = [{ text: phonesLink.why === 'down' ? 'drone down' : phonesLink.why === 'range' ? 'out of range' : 'no watch', color: THEME.dim }];
      const icon = 8 * cell, textW = Math.max(spanWidthOf(title, unit), smallSpanWidth(under, unit));
      const w = Math.ceil((icon + 5 * unit + textW) / unit) * unit + 2 * pad, h = 26 * unit;
      const at = hudPack.place('phones-lost', { x: Math.round((W - w) / 2), y: Math.round(H * 0.24 - h / 2), w, h });
      if (at) {
        const left = at.x - W / 2, top = H / 2 - at.y, see = Math.min(1, (phonesLink.lostFor || 0) / 200);
        projector.overlay(model(({ rect: worldRect }) => {
          const rect = flip(worldRect);
          rect(left + unit, top - h + unit, .000004, w - 2 * unit, h - 2 * unit, 0x1c1718);
        }), W, H, true, see);
        projector.overlay(model(({ rect: worldRect, text, small }) => {
          const rect = flip(worldRect), pen = { rect, text, small };
          rect(left + 2 * unit, top - unit, .000003, w - 4 * unit, unit, border);
          rect(left + 2 * unit, top - h, .000003, w - 4 * unit, unit, border);
          rect(left, top - h + 2 * unit, .000003, unit, h - 4 * unit, border);
          rect(left + w - unit, top - h + 2 * unit, .000003, unit, h - 4 * unit, border);
          drawSymbol(rect, 'bluetooth-lost', left + pad, top - (h - icon) / 2, cell, Math.floor(now / 400) % 2 ? 0xff5a5f : 0x8a3438, true);
          const cx = at.x + pad + icon + 5 * unit + textW / 2 - layoutWidth / 2;
          drawSpans(pen, title, cx, top - 6 * unit, unit, { shadow: INK });
          drawSpans(pen, under, cx, top - 17 * unit, unit, { shadow: INK, tiny: true });
        }), W, H, false, see);
      }
    }
    if (confirmation) {
      const active = onPairCode?.(confirmation.letters) ?? -1;
      projector.overlay(confirmation.draw(active), W, H);
    }
    // Brief optical streak across the shooter's own view of the muzzle.
    if (muzzleGlint) {
      const cx = -muzzleGlint.x * W / 2, cy = muzzleGlint.y * H / 2;
      const r = Math.min(W, H) * 0.032 * muzzleGlint.size;
      const mesh = model(({ tri }) => {
        const middle = [cx, cy, 0];
        const tips = [[cx - r, cy, 0], [cx, cy + r * 0.16, 0], [cx + r, cy, 0], [cx, cy - r * 0.16, 0]];
        for (let i = 0; i < tips.length; i++)
          tri(middle, tips[i], tips[(i + 1) % tips.length], [0xffffff, 0xffd586, 0xffd586]);
      });
      projector.overlay(mesh, W, H);
    }
    // Directional sound cue for another player's shot.
    if (shotFlashes.length && !xr) {
      const m = model(({ rect: worldRect }) => {
        const rect = flip(worldRect), deepest = Math.min(W, H);
        for (const f of shotFlashes) {
          const life = f.scatter ? 300 : f.auto ? 140 : 210, age = (now - f.at) / life;
          if (age < 0 || age >= 1) continue;
          const fade = (1 - age) ** 2, color = age < 0.25 ? 0xffffff : 0xffb300;
          if (f.own || !Number.isFinite(f.x)) continue;
          const r = projector.right, f2 = projector.forward, d = [f.x - eye.x, f.y - eye.y, f.z - eye.z], far = Math.hypot(...d) || 1;
          const side = (d[0] * r[0] + d[2] * r[2]) / far, ahead = (d[0] * f2[0] + d[2] * f2[2]) / far;
          const near = Math.max(0.15, Math.min(1, 6 / far)), wide = Math.max(hud.unit, Math.round((deepest * 0.025 * near * fade) / hud.unit) * hud.unit); // (thinner: a hint of the side it came from)
          if (Math.abs(side) >= Math.abs(ahead) || ahead < 0) { if (side >= 0) rect(W / 2 - wide, -H / 2, 0.000004, wide, H, color); else rect(-W / 2, -H / 2, 0.000004, wide, H, color); }
          if (ahead < -0.3) rect(-W / 2, -H / 2, 0.000004, W, wide, color); // (from behind: the foot too)
          if (Math.abs(ahead) > Math.abs(side) && ahead >= 0) rect(-W / 2, H / 2 - wide, 0.000004, W, wide, color); // (from before: the top)
        }
      });
      projector.overlay(m, W, H);
    }
    // ⎋ A step of Escape: the full border narrows over a third of a second.
    if (flash && now - flash.at < 360) {
      const wide = Math.max(1, Math.round(8 * (1 - (now - flash.at) / 360))) * hud.unit;
      const m = model(({ rect: worldRect }) => {
        const rect = flip(worldRect);
        rect(-W / 2, -H / 2, 0.000004, wide, H, flash.color);
        rect(W / 2 - wide, -H / 2, 0.000004, wide, H, flash.color);
        rect(-W / 2, H / 2 - wide, 0.000004, W, wide, flash.color);
        rect(-W / 2, -H / 2, 0.000004, W, wide, flash.color);
      });
      projector.overlay(m, W, H);
    }
    const occupiedRows = promptRows + buildLines.length + cornerRows;
    if (primaryHud && devLog.length) {
      // A live feed: each step types in a character at a time with a block
      // cursor, its code and commands as sublines beneath it; the stack eases
      // upward as lines arrive and older rows fade into the room.
      const { unit, safeX, safeY } = hud;
      const columns = Math.max(16, Math.floor((W * 0.45 - safeX) / (4 * unit)));
      const rows = [];
      for (const d of devLog) {
        rows.push({ d, spans: devSpans(d, THEME.text, true), at: d.at, sub: false });
        for (const line of d.detail || [])
          rows.push({
            d,
            spans: [{ text: line, color: line.startsWith('+') ? 0x8be28b : line.startsWith('-') ? 0xff8a8a : 0x7cc4ff }],
            at: d.at,
            sub: true,
          });
      }
      const LINE = 8 * unit,
        SHOWN = 9;
      const newest = devLog[devLog.length - 1].at;
      // Ease the whole stack up by one line over a quarter second per arrival.
      const ease = Math.min(1, (now - newest) / 250);
      const lift = (1 - (1 - ease) * (1 - ease)) * LINE;
      const visible = rows.slice(-SHOWN);
      const left = -W / 2 + safeX + 2;
      // Anchored at the top, under the corner block: lines start there,
      // newest lowest; once the stack is full it eases upward as each line arrives.
      const top = H / 2 - safeY - (occupiedRows ? (10 * occupiedRows + 3) * unit : 0);
      devModel = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        // Characters revealed so far, across an entry and its sublines.
        const typed = new Map();
        visible.forEach((r, i) => {
          const age = (now - r.at) / 1000;
          const budget = typed.has(r.d) ? typed.get(r.d) : Math.floor(age * 140);
          let spans = clipSpans(r.spans, columns);
          const length = spans.reduce((n, x) => n + x.text.length, 0);
          const shown = Math.max(0, Math.min(length, budget));
          typed.set(r.d, budget - shown);
          if (shown < length) {
            let left2 = shown;
            spans = spans
              .map((x) => {
                const t = x.text.slice(0, Math.max(0, left2));
                left2 -= x.text.length;
                return { ...x, text: t };
              })
              .filter((x) => x.text);
          }
          if (!spans.length && shown === 0) return;
          // Fade with age and with distance from the newest row.
          const fromNewest = visible.length - 1 - i;
          const fade = Math.max(0.18, Math.min(1, 1 - age / 90) * (1 - fromNewest * 0.09));
          spans = spans.map((x) => ({ ...x, color: tint(x.color, fade) }));
          const full = rows.length >= SHOWN;
          const y = top - i * LINE + (full ? lift - LINE : 0);
          const x0 = left + (r.sub ? 8 * unit : 0);
          const w = smallSpanWidth(spans, unit);
          drawSpans({ rect, text, small }, spans, x0 + w / 2, y, unit, { tiny: true, shadow: null });
          if (shown < length && now % 300 < 200)
            rect(x0 + w + unit, y - 7 * unit, 0, 3 * unit, 7 * unit, THEME.verb);
        });
      });
      hudOverlay('dev-log', devModel, W, H);
    }
    // Offline: no panel over the room. The top-left text spits the
    // connection's log a letter at a time under the corner block, as a
    // machine going down and coming back up would (2026-11-15).
    if (noSignal?.cut != null && !xr)
      projector.overlay(noSignalMesh(noSignal, hud.unit, now), W, H, false, signalOpacity(noSignal.cut));
    if (!offline) netSince = null;
    if (offline) {
      const { unit } = hud;
      netSince ??= now;
      const safeX = hud.safeX, safeY = hud.safeY;
      const cols = Math.max(12, Math.min(48, Math.floor((W - 2 * safeX) / (6 * unit))));
      const lines = reconnectLines(reconnect, cols, outageAge !== null);
      const readings = lines.length;
      if (debug && now - netSince >= 5000) {
        // Keep the current measurements on screen above the socket log.
        let from = 0;
        netLog.forEach((l, i) => { if (l.good && netLog.slice(i + 1).some((x) => x.bad)) from = i + 1; });
        for (const l of netLog.slice(from).slice(-6))
          lines.push({ text: `${l.when} ${l.text}`.slice(0, cols-1), color:l.bad ? 0xff857e : l.good ? THEME.string : THEME.text });
      }
      let budget = Math.floor((outageAge ?? (now - netSince)) / 16);
      const shown = [];
      for (const l of lines) {
        if (shown.length < readings) { shown.push({ ...l, done:true }); continue; }
        if (budget <= 0) break;
        shown.push({ ...l, text: l.text.slice(0, budget), done: budget >= l.text.length });
        budget -= l.text.length + 6;
      }
      const blink = (outageAge ?? now) % 600 < 400;
      const key = JSON.stringify([shown, W, H, safeX, safeY, occupiedRows, unit]);
      if (key !== netKey) {
        netKey = key;
        const lineModel = (cursor) => model(({ rect: worldRect, text }) => {
          const rect = flip(worldRect);
          shown.forEach((l, i) => {
            const last = i === shown.length - 1;
            const spans = [{ text: l.text, color: l.color }, ...(last && cursor ? [{ block: true }] : [])];
            const y = H / 2 - safeY - 2 * unit - (i + occupiedRows) * 10 * unit - (occupiedRows ? 3 * unit : 0); // (three clear rows under the corner's own line, as the prompt's rows keep)
            drawSpans({ rect, text }, spans, -W / 2 + safeX + spanWidthOf(spans, unit) / 2, y, unit, { shadow: INK });
          });
        });
        netModel = lineModel(true);
        netText = shown.at(-1)?.done ? lineModel(false) : netModel;
      }
      // Pack the full cursor and its shadow even between blinks. Otherwise
      // the shorter text mesh shifts against the top inset or a nearby row.
      hudOverlay('network', blink ? netModel : netText, W, H, true, { hit: hudBounds(netModel, W, H) });
    }
    // 📞 A line is being said: the speaker's picture comes up at the top left, under the corner's own line, with the words beside it, and stays a moment after the last word (caller.mjs). Always with its words: a line heard is a line read.
    if (call) callShown = { text: call, until: now + 450, since: callShown && now < callShown.until ? callShown.since : now };
    if (callShown && now < callShown.until && !bare && !xr && !prompt?.open) {
      const { unit } = hud, safeX = hud.safeX, safeY = hud.safeY;
      const left = -W / 2 + safeX + unit, top = H / 2 - safeY - Math.max(28, cornerRows * 10 + 2) * unit, open = !!call && Math.floor(now / 110) % 2 === 0;
      const lines = callerLines(callShown.text), coming = Math.min(1, (now - callShown.since) / 160); // (it opens from a line, as a set switched on)
      const m = model(({ rect: worldRect, small }) => {
        const rect = flip(worldRect), S = CALLER_SIZE, shown = Math.max(1, Math.round(S * coming)), from = Math.floor((S - shown) / 2);
        const loud = callerLoud(callShown.text), rows = callerRows({ open, loud, blink: now % 3700 < 140 });
        rect(left - unit, top - (S + 1) * unit, 0.000003, (S + 2) * unit, (S + 2) * unit, loud ? 0xff5a5f : 0x40aa68); // the frame (red for a line that is shouted)
        rect(left, top - S * unit, 0.000002, S * unit, S * unit, CALLER_GROUND);
        for (let r = from; r < from + shown; r++) {
          const dim = (r + Math.floor(now / 70)) % 3 === 0; // (scan lines, going down the glass)
          for (let c = 0; c < S; c++) {
            const ink = CALLER_INK[rows[r][c]];
            if (ink !== undefined) rect(left + c * unit, top - (r + 1) * unit, 0, unit, unit, dim ? tint(ink, 0.8) : ink);
          }
        }
        const wordsLeft = left + (S + 4) * unit;
        const say = (t, row, color) => { const cx = wordsLeft + (smallWidth(t) * unit) / 2, y = top - (2 + row * 9) * unit; small(t, cx + unit, y - unit, 0.000002, unit, INK); small(t, cx, y, 0, unit, color); };
        say('@jeffrey', 0, 0x40aa68);
        lines.forEach((l, i) => say(l, i + 1, 0xbeffd0));
      });
      hudOverlay('call', m, W, H);
    }
    // 📟 Not down, but worth a word: one line where the outage's log goes.
    if (wire && !offline && !prompt.open) {
      const { unit } = hud;
      const safeX = hud.safeX, safeY = hud.safeY;
      const top = safeY + occupiedRows * 10 * unit + (occupiedRows ? 3 * unit : 0); // (clear of the corner's line over it: its letters' tops stood against that line's foot, and its plate lay over it, 2026-12-05)
      const room = Math.max((W - 2 * safeX) / 2, Math.min(W - safeX, ...hudPack.taken.filter(r => r.x > safeX + unit && r.y < top + 20 * unit && r.y + r.h > top).map(r => r.x - 2 * unit)) - safeX); // (never under half the screen: one word a row says nothing)
      const color = wire.color ?? THEME.text, whole = [{ text: wire.text, color }];
      const compact = !!seats || cornerCompact || spanWidthOf(whole, unit) > room;
      const lines = [];
      const smallText = wire.text.replaceAll('·', '-'); // (the small face has no ·; the large one draws its · as a dash)
      if (compact && smallWidth(smallText) * unit > room) {
        for (const part of wire.text.split(' · ')) { // (a row a clause, then a word where a clause is still too long)
          let line = '';
          for (const word of part.split(' ')) {
            const next = line ? line + ' ' + word : word;
            if (line && smallWidth(next) * unit > room) { lines.push(line); line = word; }
            else line = next;
          }
          lines.push(line);
        }
      } else lines.push(compact ? smallText : wire.text);
      const m = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        lines.forEach((t, i) => {
          const spans = [{ text: t, color }];
          drawSpans({ rect, text, small }, spans, -W / 2 + safeX + (compact ? smallSpanWidth(spans, unit) : spanWidthOf(spans, unit)) / 2,
            H / 2 - top - 2 * unit - i * 10 * unit, unit, { shadow: INK, tiny: compact });
        });
      });
      hudOverlay('connection', m, W, H);
    }
    // A square reticle: four L-shaped corners on whole pixels, symmetric
    // about the centre, each with a one-pixel shadow. It opens with speed,
    // closes and colours on an object (green when yours), in pixel steps.
    // The prompt sheet keeps the ordinary reticle above its curtain.
    onPanel = !lockedOn && panels.some((p) => p.cursor); // 🖼️ on a world panel it is the panel's own mouse (below)
    // 💥 Down, the crosshair breaks apart: its four corners and its point are thrown out from the middle, turning red, and fall off the screen. It is whole again when the body stands.
    brokeAt = me && me.alive === false ? brokeAt || now : replaying ? brokeAt : 0;
    if (gunEquipped && brokeAt && now - brokeAt < 1600 && !bare && !xr && !radial) {
      const { unit } = hud, t = (now - brokeAt) / 1000, arm = 4 * unit, half = 7 * unit;
      const fade = Math.max(0, 1 - t / 1.6), ink = fade > 0.5 ? 0xff3b3b : 0x8a2a2a;
      const m = model(({ rect: worldRect }) => {
        const rect = flip(worldRect);
        const piece = (sx, sy, n) => {
          // (Each thrown its own way: out along its diagonal, with a kick up, then down under its weight; no two alike.)
          const vx = sx * (70 + n * 23) * unit, vy = (60 + ((n * 37) % 50)) * unit * (sy || 1) + 40 * unit;
          const x = Math.round(sx * half + vx * t), y = Math.round(sy * half + vy * t - 260 * unit * t * t);
          const L = (dx, dy, w, h) => { rect(x + dx + unit, y + dy - unit, 0.000002, w, h, INK); rect(x + dx, y + dy, 0, w, h, ink); };
          if (!sx && !sy) return L(-unit, -unit, 2 * unit, 2 * unit);
          L(sx < 0 ? 0 : -arm + unit, 0, arm, unit);
          L(sx < 0 ? 0 : 0, sy < 0 ? 0 : -arm + unit, unit, arm);
        };
        let n = 0;
        for (const sx of [-1, 1]) for (const sy of [-1, 1]) piece(sx, sy, n++);
        piece(0, 0, 4);
      });
      projector.overlay(m, W, H);
    }
    };
    drawHud7();
    let wristHit = null;
    if (wristCursor && wristDrawn && deckIn && !xr && !bare) {
      const [tl, tr, , bl] = wristCorners(wristDrawn, 0);
      const across = (1 + wristCursor.x) / 2, down = (1 - wristCursor.y) / 2;
      wristHit = projector.project(...tl.map((v, i) => v + (tr[i] - v) * across + (bl[i] - v) * down), EYE_NEAR);
    }
    showWristPointer(freeCursor && pointerSource === 'mouse' ? null : wristHit, faceCorners, wristPressure);
    if (wristHit && wristPushHint) {
      const x = Math.round(wristHit.x * W / 2), y = Math.round(wristHit.y * H / 2);
      const w = smallWidth(wristPushHint) * hud.unit;
      const cx = Math.max(-W / 2 + w / 2, Math.min(W / 2 - w / 2, x + 20 / pixelScale + w / 2));
      hudOverlay('wrist-hint', model(({ small }) => {
        small(wristPushHint, cx + hud.unit, y - hud.unit, 0.000002, hud.unit, INK);
        small(wristPushHint, cx, y, 0, hud.unit, 0xffe066);
      }), W, H);
    }
    const scanning = scanner && !bare && !xr && !radial && !replaying && !onPanel;
    if (lensNow) lensNow.scan = daylight ? 0 : scanning ? 1 : deathRise ? 0.75 : 0; // (🪽 a death watched is seen through the scan's tint, most of the way)
    const wind = droneBoost * (1 - droneChase);
    if (wind > 0.04 && !bare && !xr && !replaying && !radial) {
      const streaks = model(({quad}) => {
        const count = Math.ceil(wind * 16);
        for (let i = 0; i < count; i++) {
          const angle = i * 2.39996, phase = (i * .618 + now * (.00042 + .0008 * wind)) % 1;
          const radius = .53 + phase * .56, length = (.012 + .055 * wind) * (.25 + phase);
          const dx = Math.cos(angle) * W / 2, dy = Math.sin(angle) * H / 2;
          const x = Math.round(dx * radius), y = Math.round(dy * radius);
          const tx = x + Math.round(dx * length), ty = y + Math.round(dy * length);
          const nx = Math.abs(dx) < Math.abs(dy) ? hud.unit : 0, ny = nx ? 0 : hud.unit;
          const a = [x,y,0], b = [tx,ty,0], c = [tx+nx,ty+ny,0], d = [x+nx,y+ny,0];
          const ink = i % 3 ? 0x9bcad0 : PAPER;
          quad(a,b,c,d,ink); quad(d,c,b,a,ink);
        }
      });
      projector.overlay(streaks, W, H);
    }
    const scanStrokes = inspectHud && scanning ? [] : undefined;
    function drawScanMarks() {
      // Test each line and its shadow after every label has found a slot.
      // The full frame is mostly empty space and must not block the HUD.
      const avoid = [...nameBounds, ...markerObstacles];
      const mesh = model(({ rect: worldRect }) => {
        const rect = flip(worldRect), u = hud.unit;
        const stroke = (x, y, w, h, ink) => {
          const box = { x: W/2 + x, y: H/2 - y - h, w: w + u, h: h + u };
          if (!hudPack.clear(box, { avoid, spacing: u })) return;
          scanStrokes?.push(box);
          rect(x + u, y - u, 0.000002, w, h, 0x10131c);
          rect(x, y, 0, w, h, ink);
        };
        const corners = (x, y, w, h, ink, maxArm = 8) => {
          const arm = Math.max(2 * u, Math.min(maxArm * u, Math.round(Math.min(w, h) / 2)));
          for (const sx of [-1, 1]) for (const sy of [-1, 1]) {
            const l = Math.round(x + sx * w), b = Math.round(y + sy * h);
            stroke(sx < 0 ? l : l - arm + u, b, arm, u, ink);
            stroke(l, sy < 0 ? b : b - arm + u, u, arm, ink);
          }
        };
        const gate = Math.round(Math.min(W, H) * 0.13);
        corners(0, 0, Math.round(W * .42), Math.round(H * .37), 0xb1eee7, 16);
        corners(0, 0, gate, gate, 0x55e5d0);
        for (const sx of [-1, 1]) for (const sy of [-1, 1]) {
          const x = Math.round(sx * W / 6), y = Math.round(sy * H / 6);
          stroke(x - 2 * u, y, 5 * u, u, PAPER);
          stroke(x, y - 2 * u, u, 5 * u, PAPER);
        }
        const mark = (x, y, z, radius, height) => {
          const at = projector.project(x, y, z);
          if (!at || Math.abs(at.x) > 1 || Math.abs(at.y) > 1) return;
          const cx = at.x * W / 2, cy = at.y * H / 2;
          const inGate = Math.abs(cx) <= gate && Math.abs(cy) <= gate;
          corners(cx, cy, Math.max(3 * u, radius * projector.sx * W / (2 * at.depth)),
            Math.max(3 * u, height * projector.sy * H / (2 * at.depth)), inGate ? 0xffda76 : 0x55e5d0);
        };
        for (const p of players) if (p && p.alive !== false) mark(p.x, p.y - 0.65, p.z, 0.48, 1);
        for (const [, x, y, z] of heads) mark(x, y, z, 0.58, 0.58);
        if (focusObject && !lockedOn && focusObject.item !== 'shoot') {
          const item = poses.get(focusObject.id);
          const box = focusObject.box;
          if (box) mark((box.xMin + box.xMax) / 2, (box.yMin + box.yMax) / 2, (box.zMin + box.zMax) / 2,
            Math.max(box.xMax - box.xMin, box.zMax - box.zMin) / 2, (box.yMax - box.yMin) / 2);
          else if (item) mark(item.x, item.y + 0.2, item.z, 0.32, 0.32);
          else if (Number.isFinite(focusObject.x)) mark(focusObject.x, (focusObject.y || 0) + 0.5, focusObject.z, 0.5, 0.5);
        }
      });
      projector.overlay(mesh, W, H);
    }
    // 👂 And in that scan, where the sounds are (sound-sight.mjs; 2026-12-06, @jeffrey: "highlight sound sources / color them and when we are mousing over we can intensify them"): a ring at each, through walls, as wide as it is loud and in its kind's colour with its word under it; the one nearest the aim (the pointer where there is one, else the middle) is white-ringed and named, and louder in the mix.
    const drawHud8 = () => {
    if (scanning && sightOpen()) {
      const u = hud.unit, aim = freeCursor && cursor ? { x: cursor.x * W / canvas.clientWidth - W / 2, y: H / 2 - cursor.y * H / canvas.clientHeight } : { x: 0, y: 0 };
      const marks = sightMarks((x, y, z) => projector.project(x, y, z), W, H, u, aim, hudPack.taken);
      // (2026-12-09, @jeffrey: "when the drone zooms in on rax the circles are skippy / dont animate smoothly / i dislike the way those highlights of objects are broken down / can it be more like colored highlights / with the labels working like how $ labels work".) Each source is a glow in its kind's colour, see-through, under a whole ring: neither stepped to the HUD's pixels nor dotted, its size eased and its beat its own, so it slides and swells as the lens zooms. Its name is a label over it, as the $labels are (codeTags, above).
      const t = now / 1000, ease = 1 - Math.exp(-12 * Math.min(.1, camDt || 1 / 60)), live = new Set();
      for (const m of marks) {
        const was = sightRadii.get(m.id);
        m.r = was === undefined ? m.r : was + (m.r - was) * ease;
        sightRadii.set(m.id, m.r); live.add(m.id);
        m.beat = u * 1.6 * m.level * (.5 + .5 * Math.sin(t * 5.7 + m.phase));
      }
      for (const id of sightRadii.keys()) if (!live.has(id)) sightRadii.delete(id);
      if (marks.length) {
        const disc = (tri, cx, cy, r, ink, z) => {
          const n = Math.max(16, Math.min(48, Math.round(r / u * 2.5)));
          for (let i = 0; i < n; i++) {
            const a0 = i / n * Math.PI * 2, a1 = (i + 1) / n * Math.PI * 2;
            const p = [-cx, cy, z], q = [-(cx + Math.cos(a0) * r), cy + Math.sin(a0) * r, z], w = [-(cx + Math.cos(a1) * r), cy + Math.sin(a1) * r, z];
            tri(p, q, w, ink); // (one way round: nothing is culled, and twice would double the glow)
          }
        };
        const ring = (quad, cx, cy, r, width, ink, z) => {
          const n = Math.max(20, Math.min(64, Math.round(r / u * 3))), r0 = r - width / 2, r1 = r + width / 2;
          for (let i = 0; i < n; i++) {
            const a0 = i / n * Math.PI * 2, a1 = (i + 1) / n * Math.PI * 2, c0 = Math.cos(a0), s0 = Math.sin(a0), c1 = Math.cos(a1), s1 = Math.sin(a1);
            const A = [-(cx + c0 * r1), cy + s0 * r1, z], B = [-(cx + c1 * r1), cy + s1 * r1, z], C = [-(cx + c1 * r0), cy + s1 * r0, z], D = [-(cx + c0 * r0), cy + s0 * r0, z];
            quad(A, B, C, D, ink);
          }
        };
        // The glow: the hot one brighter.
        for (const hot of [false, true]) {
          const some = marks.filter((m) => !!m.hot === hot);
          if (some.length) projector.overlay(model(({ tri }) => { for (const m of some) disc(tri, m.x, m.y, m.r + m.beat, m.ink, .000003); }), W, H, true, hot ? .5 : .3);
        }
        projector.overlay(model(({ quad }) => {
          for (const m of marks) {
            const r = m.r + m.beat;
            ring(quad, m.x + u, m.y - u, r, u, INK, .000002);
            ring(quad, m.x, m.y, r, u, m.ink, 0);
            if (m.hot) { ring(quad, m.x + u, m.y - u, r + 3 * u, u, INK, .000002); ring(quad, m.x, m.y, r + 3 * u, u, 0xffffff, 0); }
          }
        }), W, H);
      }
    }
    if (bikeLock && me?.alive && !bare && !radial && !replaying && wristIn < 0.3) {
      const d = [bikeLock.x - eye.x, bikeLock.y - eye.y, bikeLock.z - eye.z];
      const dot = axis => d[0]*axis[0] + d[1]*axis[1] + d[2]*axis[2];
      const s = projector.project(bikeLock.x, bikeLock.y, bikeLock.z), u = hud.unit;
      let x = s ? s.x * W/2 : dot(projector.right) * W;
      let y = s ? s.y * H/2 : dot(projector.up) * H;
      if (!s || dot(projector.forward) <= 0) {
        x = dot(projector.right) * W;
        y = -Math.max(1, Math.abs(dot(projector.up)) * H);
        const edge = Math.max(Math.abs(x) / (W/2), Math.abs(y) / (H/2)) || 1;
        x /= edge; y /= edge;
      }
      const fit = Math.max(1, Math.abs(x) / Math.max(1,W/2-9*u), Math.abs(y) / Math.max(1,H/2-9*u));
      x = Math.round(x / fit); y = Math.round(y / fit);
      const mark = model(({ rect: worldRect }) => {
        const rect = flip(worldRect);
        for (const a of [-1, 1]) for (const b of [-1, 1]) {
          const cx = x + a * 5*u, cy = y + b * 5*u;
          rect(Math.min(cx, cx-a*3*u)-u, cy-u, 0.000002, 5*u, 3*u, INK);
          rect(cx-u, Math.min(cy, cy-b*3*u)-u, 0.000002, 3*u, 5*u, INK);
          rect(Math.min(cx, cx-a*3*u), cy, 0, 3*u, u, 0xffdf72);
          rect(cx, Math.min(cy, cy-b*3*u), 0, u, 3*u, 0xffdf72);
        }
      });
      markers.push({ id: 'bike-marker', mesh: mark });
    }
    stamp = gunEquipped && shareReticle ? [] : null;
    sheetAim = null;
    sheetFlying = sheetCursor?.traveling;
    const paintSight = spraySight && sprayCan && me?.alive && !bare && !mirrored && !watchOnly &&
      !xr && !replaying && !radial && !sheetFlying && !onPanel && scheme?.hud?.reticle !== false;
    if (paintSight) {
      // The single aim pixel covers the pointer or shifted forward ray.
      // HUD rectangles start at their lower edge, screen rows at the top.
      const {pointer} = spraySight;
      const x = Math.floor(pointer ? pointer.x * W / canvas.clientWidth : (1 + projector.shiftX) * W / 2) - W / 2;
      const y = H / 2 - 1 - Math.floor(pointer ? pointer.y * H / canvas.clientHeight : (1 - projector.shiftY) * H / 2);
      const tip = chalkLocal.at(-1);
      const ink = tip?.ink ?? sprayInk(sprayCan.sprayColor, waveTick);
      const edge = ink === 0 ? 0xffffff : INK;
      const ring = model(({rect: worldRect}) => {
        drawSprayReticle(flip(worldRect), x, y, ink, edge, tip, now, reducedMotion?.matches, spraySight);
      });
      markerObstacles.push({id:'spray-reticle', ...hudBounds(ring, W, H)});
      projector.overlay(ring, W, H);
      if (objectHintSpans && !tip && !sheetAim) offerAt = {x,y:y-22*hud.unit};
    } else if ((freeCursor || gunEquipped) && cursor && !sheetFlying && !bare && scheme?.hud?.reticle !== false) {
      const x = Math.round(cursor.x * W / canvas.clientWidth - W / 2);
      const y = Math.round(H / 2 - cursor.y * H / canvas.clientHeight);
      const u = hud.unit;
      // 🎯 Under the mouse it is a thing to take hold of: its arms drawn out in gold, a bracket at each corner, and what it does said under it (drag to look, click to fire, double-click to lock in), until it is let go of.
      const hot = cursorHover, open = hot ? 2 : 0, ink = hot ? 0xffd485 : 0x00ffff;
      // 🔘 The mouse coming to the sight: it grows to meet it, blinks, and under the mouse it is a button, its brackets joined round it with a lip under (2026-12-09, @jeffrey: "when in free look mode can the middle crosshair get larger the closer the svg crosshair is to it? … to make it more appealing and have it blink / become more button like").
      const away = freeCursor && pointerSource === 'mouse' && handlePoint && !hot ? Math.hypot(handlePoint.x - cursor.x, handlePoint.y - cursor.y) : Infinity;
      const reach = Math.max(0, Math.min(1, 1 - (away - 15) / SIGHT_REACH)), near = hot && !hot.dragging ? 1 : reach * reach * (3 - 2 * reach);
      const grow = Math.round(near * 4), arm = 3 + Math.round(near * 2), button = !!hot && !hot.dragging;
      const lit = near > 0.3 && Math.floor(now / (button ? 240 : 400)) % 2 === 0; // (on and off, quicker once it is under the mouse)
      // (One thing asked at a time, 2026-12-06, @jeffrey: "one c2a at a time": over it, drag to look, and once it has been dragged, double-click for mouse-look; in the hand, what a click does, a shot with a gun or a punch where fists are up, else nothing.)
      if (hot?.dragging) sightDragged = true;
      const rows = (!hot ? [] : hot.dragging
        ? (hot.gun ? [hintSpans('click: fire', THEME.text)] : hot.punch ? [hintSpans('click: punch', THEME.text)] : [])
        : [hintSpans(sightDragged ? 'double-click: mouse-look' : 'drag: look', THEME.text)]
      ).map((spans) => spans.map((sp, i) => (i === 0 ? { ...sp, color: 0xffd485 } : sp)));
      const cross = model(({ rect: worldRect }) => {
        const rect = flip(worldRect);
        const pixelBar = (dx, dy, w, h, color) => {
          rect(x + (dx + 1)*u, y + (dy - 1)*u, 0.000002, w*u, h*u, INK);
          rect(x + dx*u, y + dy*u, 0, w*u, h*u, color);
        };
        if (gunEquipped) {
          for (const bar of [[-6 - open, 0, 4, 1], [3 + open, 0, 4, 1], [0, -6 - open, 1, 4], [0, 3 + open, 1, 4]]) {
            pixelBar(...bar, ink);
          }
        }
        if (hot || !gunEquipped) {
          const radius = (gunEquipped ? 9 : 5) + grow;
          const color = lit ? 0xffffff : gunEquipped && !button ? 0x00ffff : hot ? 0xffd485 : mixInk(0x92e8d2, 0xffd485, near);
          if (button) {
            // (The button: one outline round the sight, a dark rim inside it, and a lip of deeper gold along its foot.)
            const side = radius * 2 + 1;
            pixelBar(-radius, radius, side, 1, color); pixelBar(-radius, -radius, side, 1, color);
            pixelBar(-radius, -radius, 1, side, color); pixelBar(radius, -radius, 1, side, color);
            pixelBar(-radius, -radius - 1, side, 1, 0xb07a2a);
            rect(x - (radius - 1) * u, y + (radius - 1) * u, 0.000001, (side - 2) * u, u, INK); rect(x - (radius - 1) * u, y - (radius - 1) * u, 0.000001, (side - 2) * u, u, INK);
            rect(x - (radius - 1) * u, y - (radius - 1) * u, 0.000001, u, (side - 2) * u, INK); rect(x + (radius - 1) * u, y - (radius - 1) * u, 0.000001, u, (side - 2) * u, INK);
          } else for (const [sx, sy] of [[-1, -1], [1, -1], [-1, 1], [1, 1]]) {
            pixelBar(sx * radius - (sx > 0 ? arm - 1 : 0), sy * radius, arm, 1, color);
            pixelBar(sx * radius, sy * radius - (sy > 0 ? arm - 1 : 0), 1, arm, color);
          }
        }
      });
      if (cross.length) markerObstacles.push({ id: 'cursor', ...hudBounds(cross, W, H) });
      projector.overlay(cross, W, H);
      if (rows.length) hudOverlay('cursor-hint', model(({ rect, text, small }) => {
        rows.forEach((spans, i) => drawSpans({ rect: flip(rect), text, small }, spans, x,
          y - (20 + grow + i * 11) * u, u, { shadow: INK, tiny: true }));
      }), W, H, false, { avoid: markerObstacles });
    }
    reticleFoot = null;

    // (With no gun in hand too, the crosshair is there over anything that can be chosen: 2026-12-12, @jeffrey: "it shoudl still like reticle over stuff like not hide what ur selecting".)
    const contextualAim = lockedOn || !!focusObject || screenCursor || objectHintSpans || flight?.forecast?.landingGain != null;
    if (!paintSight && !jungleRun?.opened && (gunEquipped || contextualAim) && !freeCursor && !sheetFlying && (!scanning || lockCursor || screenCursor) && !replaying && wristIn < 0.3 && (me?.alive || reticle || spectator) && !radial && (!bare || reticle) && !onPanel && scheme?.hud?.reticle !== false) {
      const { unit } = hud;
      const speed = me ? Math.min(1, Math.hypot(me.vx || 0, me.vz || 0) / 10) : 0;
      // At rest the reticle is the cyan of AC's own cursor (cursors/precise.svg).
      // 👹 Over a head that is coming for you, the crosshair is a threat's: red, drawn in tight, with how far off it is under it.
      let threat = null, core = null;
      for (const head of heads) {
        if (!isThreat(head[5],training)) continue;
        const [, hx, hy, hz] = head;
        if (isCat(head[5]) && Math.hypot(hx-eye.x,hz-eye.z)>JUNGLE.shot) continue;
        const at = projector.project(hx, hy, hz);
        if (!at) continue;
        const reach = (0.55 / at.depth) * projector.sx; // (a head's half-width, as wide as it looks from here)
        if (Math.hypot(at.x, (at.y * H) / W) < Math.max(reach, 0.02) && (!threat || at.depth < threat)) { threat = at.depth; core = at; }
      }
      // (It does not jump: over a fifth of a second the cyan turns red and the corners open out from the middle to the head.)
      // 😱 Off the roof and falling, the crosshair is a face that screams, all the way down.
      const falling = !cloudStage && roof && !!me && me.alive !== false && me.y < 1.2 && (me.vy ?? 0) < -5;
      const armed = gunEquipped, afraid = gunEquipped && falling;
      // (On to a head in a fifth of a second and off it in a sixth: red, the corners out round it, the point on its way. Leaving it went back at once, which read as the view jumping; 2026-11-29.)
      { const dt = Math.min(100, Math.max(0, now - threatWas)); threatWas = now; threatK = threat !== null && armed ? Math.min(1, threatK + dt / 200) : Math.max(0, threatK - dt / 160); }
      if (threat !== null && armed && core) threatCore = { x: core.x, y: core.y, depth: core.depth };
      else if (threatK <= 0) threatCore = threatBox = null;
      const eased = threatK * threatK * (3 - 2 * threatK);
      const mix = (a, b, k) => (Math.round(((a >> 16) & 255) + (((b >> 16) & 255) - ((a >> 16) & 255)) * k) << 16) | (Math.round(((a >> 8) & 255) + (((b >> 8) & 255) - ((a >> 8) & 255)) * k) << 8) | Math.round((a & 255) + ((b & 255) - (a & 255)) * k);
      let color = afraid ? 0xffe066 : threat !== null ? 0x00ffff : lockedOn ? 0xffe066 : focusObject ? (focusObject.owner === owner ? 0x3fb950 : THEME.verb) : 0x00ffff;
      // ⏳ (Each thing asked of the body can have a crosshair of its own. Waiting has: the wait's yellow, its corners dotted, since there is nothing to aim at yet.)
      const waiting = goal?.symbol === 'wait' && !afraid && threat === null && !lockedOn && !focusObject;
      if (waiting) color = 0xffe066;
      if (!afraid && eased > 0) color = mix(color, 0xff3b3b, eased); // (toward a threat's red and back from it, from whatever it was)
      // One beat drives the sight and the edge. Reduced motion holds the amber frame.
      const lockMode = (capsMode || lockEnemy) && !afraid;
      const amber=lockMode && (reducedMotion?.matches || Math.floor(now/480)%2===1);
      const lockInk=amber ? 0xffd74d : 0xff493e;
      if (lockMode && !bare && !xr) {
        const key=W+'x'+H+'x'+unit;
        if (lockEdge?.key!==key) lockEdge={key,meshes:[]};
        const phase=Number(amber), t=Math.max(1,unit);
        lockEdge.meshes[phase] ||= model(({rect:worldRect})=>{
          const rect=flip(worldRect);
          for (let band=0;band<3;band++) {
            const inset=band*t;
            const keep=i=>band===0 || (i+phase*(band===1?1:2))%(band===1?2:4)===0;
            for (let x=0;x<W;x+=t) if (keep(x/t)) {
              rect(-W/2+x,-H/2+inset,0,t,t,lockInk);rect(-W/2+x,H/2-inset-t,0,t,t,lockInk);
            }
            for (let y=3*t;y<H-3*t;y+=t) if (keep(y/t)) {
              rect(-W/2+inset,-H/2+y,0,t,t,lockInk);rect(W/2-inset-t,-H/2+y,0,t,t,lockInk);
            }
          }
        });
        projector.overlay(lockEdge.meshes[phase],W,H);
      }
      // 😱 (Falling, the face grows the whole way down: and it shakes harder as it does.)
      const fell = falling ? Math.min(1, Math.max(0, -me.y / TOWER_DROP)) : 0, faceK = 2 + Math.round(fell * 2); // (a little: two units a square at the edge, four at the street. Still a cursor. It grew to twelve, most of the screen, for an hour on 2026-11-28.)
      if (afraid) {
        const far = falling ? Math.max(0, me.y + TOWER_DROP - 1.6) : threat;
        const said = `${far.toFixed(0)}m`, close = !falling && threat < 6, quick = (falling || threat < 8) && Math.floor(now / 140) % 2, ink = falling ? [0xff3b3b, 0xffe066, 0x7dff7a, 0x00ffff, 0xb46bff, 0xff7ac8, 0xffffff][Math.floor(now / 90) % 7] : quick ? 0xff3b3b : 0xffe066; // (falling: every colour in turn)
        // (It lives: it blinks now and then; it cries, a tear running down from each eye in turn; and with the head right on it, it winces: eyes screwed shut, teeth set, shaking. Afraid, not angry.)
        // (Eleven squares by eleven, two units each, an empty row at the top and the bottom and an empty column each side: every face stands in the middle of its plate. It was seven by seven and its faces sat high in it.)
        const blinkNow = now % 2600 < 140, tear = Math.floor(now / 160) % 6, shake = close || falling ? (Math.floor(now / 50) % 2 ? 1 : -1) * unit * (1 + Math.round(fell * 2)) : 0;
        const brows = ['...........', '...#...#...', '.##.....##.', '...........'], frown = ['...........', '...........', '...#####...', '..#.....#..', '...........'];
        const face = falling ? screamFace(fell, now)
          : close
          ? ['...........', '.#.......#.', '..#.....#..', '...#...#...', '..#.....#..', '.#.......#.', '...........', '..#######..', '..#.#.#.#..', '..#######..', '...........']
          : [...brows, blinkNow ? '...........' : '..##...##..', '..##...##..', ...frown];
        const m = model(({ rect: worldRect, small }) => {
          const rect0f = flip(worldRect), rect = (x, y, z, w, h, c) => rect0f(x + shake, y, z, w, h, c);
          const k = faceK * unit, square = (c, r, color) => { stamp?.push([(c - 5.5) * k, (4.5 - r) * k, k, k, color]); rect((c - 5.5) * k + unit, (4.5 - r) * k - unit, 0.000002, k, k, INK); rect((c - 5.5) * k, (4.5 - r) * k, 0, k, k, color); };
          // (No dark plate behind it: each square has its shadow, which reads against anything.)
          // 💧 A tear under an eye, falling three squares and gone; the other eye's next.
          if (!close && !falling) square(tear < 3 ? 2 : 8, 6 + (tear % 3), 0x69bfff);
          face.forEach((row, r) => [...row].forEach((ch, c) => { if (ch === '#') square(c, r, ink); }));
          small(said, unit, -7 * k - 8 * unit - unit, 0.000002, unit, INK); small(said, 0, -7 * k - 8 * unit, 0, unit, ink);
        });
        projector.overlay(m, W, H);
      } else if (threat !== null) {
        // (A target cursor: it blinks red and white, its inner dot leaves the middle to sit on the head's own middle, and only the metres are said.)
      }
      aimReach = 0;
      let half = (threat !== null && armed ? 4 : afraid ? 7 * faceK : lockedOn ? 4 : focusObject ? 5 : 7 + Math.round(speed * 5 * (1 - Math.max(0, Math.min(1, (nearZoom - 1) / 1.2))))) * unit,
        arm = 4 * unit,
        t = unit;
      if (!lockedOn && !focusObject) half += Math.round(flipping.spread) * unit;
      // ⚡ A shot of this body's own: for a tenth of a second the corners jump out and go white.
      const shotFlash = !!trigger && now - trigger.firedAt < 100;
      if (shotFlash && !lockedOn && threat === null) half += 3 * unit;
      // 🔥 …and while the gun cools its corners stand out, by as much as it has left to cool, and are its heat's orange, coming back to their own as it comes ready.
      const coolLeft = trigger && trigger.kind !== 'smg' ? Math.max(0, Math.min(1, 1 - (now - (trigger.shotAt ?? -Infinity)) / (trigger.cool || 300))) : 0;
      if (coolLeft > 0 && !lockedOn) { half += Math.round(coolLeft * 5) * unit; color = mix(color, 0xff8a3d, coolLeft); }
      // Locked on: the corners surround the object on screen instead of
      // closing in on the centre. Its world box projects to a screen box,
      // padded a little and kept at least as big as the resting reticle.
      let box = null, cursorRegion = null;
      // 🚁 (A drone aimed at a gun: the corners go out round it as round a thing locked on to, so the crosshair identifies the gun, as it does over a body. 2026-11-30, @jeffrey: "expand the cross hair … like it is for the avatars".)
      if (focusObject && (lockedOn || (spectator && focusObject.item === 'shoot' && focusObject.box))) {
        let world = null;
        if (focusObject.box) world = focusObject.box; // (a standing screen, or a thing in another room: its box is told)
        else if (focusObject.wall) {
          const w = walls.find((x) => `wall:${x.code}` === focusObject.id);
          if (w) {
            const d = SCREEN - 0.03, top = 1.5 + 18;
            world = w.face === 'north'
              ? { xMin: -16, xMax: 16, yMin: 1.5, yMax: top, zMin: d, zMax: d }
              : { xMin: -d, xMax: -d, yMin: 1.5, yMax: top, zMin: -16, zMax: 16 };
          }
        } else if (focusObject.item) {
          const it = poses.get(focusObject.id);
          if (it) world = { xMin: it.x - 0.6, xMax: it.x + 0.6, yMin: it.y, yMax: it.y + 1.2, zMin: it.z - 0.6, zMax: it.z + 0.6 };
        } else {
          for (const b of objectBoxes([focusObject], worldTime)) {
            if (!world) world = { ...b };
            else {
              world.xMin = Math.min(world.xMin, b.xMin); world.xMax = Math.max(world.xMax, b.xMax);
              world.yMin = Math.min(world.yMin, b.yMin); world.yMax = Math.max(world.yMax, b.yMax);
              world.zMin = Math.min(world.zMin, b.zMin); world.zMax = Math.max(world.zMax, b.zMax);
            }
          }
        }
        if (world) {
          let l = Infinity, r = -Infinity, b = Infinity, u = -Infinity;
          for (const x of [world.xMin, world.xMax])
            for (const y of [world.yMin, world.yMax])
              for (const z of [world.zMin, world.zMax]) {
                const s = projector.project(x, y, z);
                if (!s) continue;
                l = Math.min(l, s.x); r = Math.max(r, s.x);
                b = Math.min(b, s.y); u = Math.max(u, s.y);
              }
          if (Number.isFinite(l) && Number.isFinite(r)) {
            const pad = 3 * unit;
            const clamp = (v, lim) => Math.max(-lim, Math.min(lim, v));
            // Leave an outside row for a locked head that fills or crosses the camera.
            const limitX = W / 2 - 2 * unit, limitY = H / 2 - (lockedHead ? 24 : 2) * unit;
            cursorRegion = {
              left: clamp(Math.round(l * W / 2), limitX), right: clamp(Math.round(r * W / 2), limitX),
              bottom: clamp(Math.round(b * H / 2), limitY), top: clamp(Math.round(u * H / 2), limitY),
            };
            box = {
              left: clamp(cursorRegion.left - pad, limitX), right: clamp(cursorRegion.right + pad, limitX),
              bottom: clamp(cursorRegion.bottom - pad, limitY), top: clamp(cursorRegion.top + pad, limitY),
            };
            // Arms grow with the box, up to a quarter of its shorter side.
            arm = Math.max(4 * unit, Math.min(12 * unit, Math.floor(Math.min(box.right - box.left, box.top - box.bottom) / 4 / unit) * unit));
          }
        }
      }
      // 🫳 Near a thing to grab, the crosshair begins to go to it: as the aim comes within a fifth of the screen of it, the corners lean out from the middle toward the thing and take its colour, and with the aim on it they stand round it. The word over the crosshair says what; this says which.
      let reach = 0;
      if (!lockSearching && gunEquipped && !box && threat === null && goal?.verb && goal.at) {
        const s = projector.project(goal.at.x, goal.at.y - (goal.lift || 0), goal.at.z); // (the thing itself: its marker stands `lift` over it)
        if (s && s.depth > 0.3) {
          const gx = (s.x * W) / 2, gy = (s.y * H) / 2, off = Math.hypot(gx, gy), within = Math.min(W, H) * 0.22;
          if (off < within) {
            reach = 1 - off / within; reach = reach * reach * (3 - 2 * reach);
            const r = Math.max(6 * unit, Math.round(((0.3 / s.depth) * projector.sx * W) / 2)) + 3 * unit, rest = 7 * unit, go = (from, to) => Math.round((from + (to - from) * reach) / unit) * unit;
            box = { left: go(-rest, gx - r), right: go(rest, gx + r), bottom: go(-rest, gy - r), top: go(rest, gy + r) };
            color = mix(color, goal.color, reach);
          }
        }
      }
      // 👹 Over a head the corners go out to surround it, as they do a thing locked on to: its own size on the screen, a little clear of it, following it as it comes.
      // (Where the crosshair rests when the mouse is free: on the cursor. A head's bracket leaves from there and goes back to there.)
      const freeK = layoutWidth / Math.max(1, canvas.clientWidth), restAt = !(projector.shiftX || projector.shiftY) && !reticleShift && cursor ? { x: Math.round(cursor.x * freeK - W / 2), y: Math.round(H / 2 - cursor.y * freeK) } : { x: 0, y: 0 };
      if (gunEquipped && threatK > 0 && threatCore && !afraid && !box) {
        const cx = Math.round((threatCore.x * W) / 2), cy = Math.round((threatCore.y * H) / 2);
        const r = Math.max(5 * unit, Math.round(((0.6 / threatCore.depth) * projector.sx * W) / 2)), pad = 3 * unit;
        const clampTo = (v, lim) => Math.max(-lim, Math.min(lim, v)), limitX = W / 2 - 2 * unit, limitY = H / 2 - 2 * unit;
        // (From the corners as they stand at rest, which is their size with no head under them, to the head's own; and back the same way.)
        const rest = (lockedOn ? 4 : focusObject ? 5 : 7 + Math.round(speed * 5 * (1 - Math.max(0, Math.min(1, (nearZoom - 1) / 1.2))))) * unit, go = (from, to) => from + (to - from) * eased;
        const want = { left: go(restAt.x - rest, clampTo(cx - r - pad, limitX)), right: go(restAt.x + rest, clampTo(cx + r + pad, limitX)), bottom: go(restAt.y - rest, clampTo(cy - r - pad, limitY)), top: go(restAt.y + rest, clampTo(cy + r + pad, limitY)) };
        // (The bracket follows the head a little behind it, so a head that steps to a side, or another head taking its place, draws the corners over and does not throw them.)
        const follow = threatBox ? 0.45 : 1;
        threatBox = { left: (threatBox?.left ?? want.left) + (want.left - (threatBox?.left ?? want.left)) * follow, right: (threatBox?.right ?? want.right) + (want.right - (threatBox?.right ?? want.right)) * follow, bottom: (threatBox?.bottom ?? want.bottom) + (want.bottom - (threatBox?.bottom ?? want.bottom)) * follow, top: (threatBox?.top ?? want.top) + (want.top - (threatBox?.top ?? want.top)) * follow };
        box = { left: Math.round(threatBox.left), right: Math.round(threatBox.right), bottom: Math.round(threatBox.bottom), top: Math.round(threatBox.top) };
        arm = Math.max(4 * unit, Math.min(12 * unit, Math.floor(Math.min(box.right - box.left, box.top - box.bottom) / 4 / unit) * unit));
        // (The metres under the bracket, wherever the head has taken it.)
        if (threat !== null) {
          const said = `${threat.toFixed(0)}m`, lx = (box.left + box.right) / 2, ly = box.bottom - 3 * unit;
          hudOverlay('target-distance', model(({ small }) => { small(said, lx + unit, ly - unit, 0.000002, unit, INK); small(said, lx, ly, 0, unit, lockMode ? lockInk : 0xff3b3b); }), W, H);
        }
      }
      // With a free mouse the reticle sits on the cursor (2026-11-03).
      const pxc = layoutWidth / Math.max(1, canvas.clientWidth);
      // In flight the reticle rides the lens shift: it sits on the room's
      // centre as the camera carries that from the corner to the middle.
      const shifted = projector.shiftX || projector.shiftY;
      // 🫳 (And the walk's wander: the crosshair stands where the gun bears, off the middle by the same angles the shot is.)
      let wanderX = 0, wanderY = 0;
      if ((swayYaw || swayPitch) && me && !third) { const d = direction(me.yaw + swayYaw, (me.pitch || 0) + swayPitch), at = projector.project(eye.x + d.x * 60, eye.y + d.y * 60, eye.z + d.z * 60), d0 = direction(me.yaw, me.pitch || 0), at0 = projector.project(eye.x + d0.x * 60, eye.y + d0.y * 60, eye.z + d0.z * 60); if (at && at0) { wanderX = Math.round(((at.x - at0.x) * W) / 2); wanderY = Math.round(((at.y - at0.y) * H) / 2); } }
      const aimingGun = flightDirection && !reticleShift && !sheetFlying && !screenCursor && (!lockCursor || gunLock);
      const impact = aimingGun ? shotPixel(projector, shotTarget, flightDirection, W, H) : null;
      const sightSpot = !flightDirection && shotTarget && !box && !shifted && !reticleShift && !sheetFlying ? projector.project(shotTarget.x, shotTarget.y, shotTarget.z) : null;
      const cx0 = impact && !box ? impact.x : sightSpot ? Math.round(sightSpot.x*W/2) : wanderX + (shifted ? Math.round((projector.shiftX * W) / 2) : reticleShift ? Math.round(reticleShift.x * W / Math.max(1, canvas.width)) : cursor && !box ? Math.round(cursor.x * pxc - W / 2) : 0),
        cy0 = impact && !box ? impact.y : sightSpot ? Math.round(sightSpot.y*H/2) : wanderY + (shifted ? Math.round((projector.shiftY * H) / 2) : reticleShift ? Math.round(reticleShift.y * H / Math.max(1, canvas.height)) : cursor && !box ? Math.round(H / 2 - cursor.y * pxc) : 0); // (🫧 the flight home is in buffer pixels: put on the grid's, however fine the buffer)
      let cursorX, cursorY;
      if (screenCursor) {
        const { face, cursor } = screenCursor;
        const across = (0.5 - cursor.x / face.cols) * face.w, angle = face.yaw * Math.PI / 180;
        const point = projector.project(face.x + across * Math.cos(angle), face.y + (0.5 - cursor.y / face.rows) * face.h, face.z - across * Math.sin(angle));
        if (point) { cursorX = Math.round(point.x * W / 2); cursorY = Math.round(point.y * H / 2); }
      } else if (lockCursor) {
        const region = cursorRegion || { left: -half, right: half, top: half, bottom: -half };
        cursorX = Math.round(region.left + (region.right - region.left) * lockCursor.x);
        cursorY = Math.round(region.top + (region.bottom - region.top) * lockCursor.y);
      }
      if (lockMode) color=lockInk;
      const m = model(({ rect: worldRect, text, small }) => {
        // rect(left, bottom, w, h): screen x right, y up, whole pixels.
        // 🎯 (On whole pixels always, 2026-11-30, @jeffrey: "the dot in cursor is always pixel centered … never a pixel off": on a picture an odd number of pixels across or high the middle falls between two, and every square of the crosshair is moved the half pixel on to the grid.)
        const flat = flip(worldRect), ox = (W % 2) / 2, oy = (H % 2) / 2;
        let capture = false;
        const rect0 = (x, y, z, w, h, color) => {
          if (capture && z === 0) stamp?.push([x, y, w, h, color]);
          flat(x + ox, y + oy, z, w, h, daylight ? (color === INK ? hudShadow : hudInk) : color);
        };
        const rect = lockCursor || screenCursor ? rect0 : (x, y, z, w, h, color) => rect0(x + cx0, y + cy0, z, w, h, color);
        const projectedGain = flight?.forecast?.landingGain;
        if (projectedGain != null && !screenCursor && !lockCursor && !hold && !afraid) {
          const gain = Math.abs(projectedGain) < .005 ? 0 : projectedGain;
          const label = `${gain > 0 ? '+' : ''}${gain.toFixed(2)} m/s`;
          const top = (box ? Math.min(cy0 - half, box.bottom) : cy0 - half) - (objectHintSpans ? 14 : 6) * unit;
          small(label, cx0 + unit, top - unit, 0.000002, unit, INK);
          small(label, cx0, top, 0, unit, gainInk(projectedGain));
        }
        // The highlighted object's offer, under its bracket (or the reticle).
        {
          const cx = box ? (box.left + box.right) / 2 : 0, under = (box ? box.bottom : -half) - 4 * unit;
          // 🧭 (Where the lock's or the aim's own keys go on from, under it: crossRows, drawn after the crosshair.)
          const moved = !(lockCursor || screenCursor);
          if (objectHintSpans && !sheetAim) offerAt = { x: cx + (moved ? cx0 : 0), y: under + (moved ? cy0 : 0) };
          reticleFoot = { x: cx + (moved ? cx0 : 0), y: under + (moved ? cy0 : 0) - (objectHintSpans ? 12 : 2) * unit };
        }
        capture = !afraid;
        const L = (x, y, w, h) => {
          if (waiting && !shotFlash && !box) { // (dotted: every other square of the arm, walking along it)
            const along = w > h, n = Math.round((along ? w : h) / t), step = Math.floor(now / 240) % 2;
            for (let k = 0; k < n; k++) if ((k + step) % 2 === 0) { const dx = along ? k * t : 0, dy = along ? 0 : k * t; rect(x + dx + t, y + dy - t, 0.000002, t, t, INK); rect(x + dx, y + dy, 0, t, t, color); }
            return;
          }
          rect(x + t, y - t, 0.000002, w, h, INK);
          rect(x, y, 0, w, h, shotFlash && !lockMode ? 0xffffff : color);
        };
        // ✳️ (A goal's symbol on the crosshair's middle is the point itself: no dot or cross is drawn under it. And a goal that is not about aiming at all, a window waiting for a click, has no crosshair: only its symbol.)
        const symbolPoint = !!goal?.symbol && !goal.at && !fallingNow && !bare && !radial && !prompt?.open, noCross = (!gunEquipped && !(lockedOn && box)) || (symbolPoint && (!!goal.plain || !box)); // (2026-11-29: with a symbol on the middle there is no aim cursor round it at all, no corners, stick square or dot: a gun to grab looked like something to shoot. A bracket round a thing aimed at stays.)
        // 🔴 Down the sights the crosshair is one hard red dot (2026-11-29, @jeffrey: "turn cursor into more of a red dot / something more sharp"): no corners, no stick square, nothing that moves with the walk. A bracket round a thing (a head, a lock) stays.
        const sight = !third && orbit <= 0 && (nearZoom - 1) / 1.2 > 0.12 && !box && !screenCursor && !lockCursor && !afraid && !noCross;
        if (stamp && symbolPoint) symbolSquares(goal.symbol, goal.color, (x, y, ink) => stamp.push([
          cx0 + (x - 4) * unit, cy0 + (3 - y) * unit, unit, unit, ink]));
        if ((!aimingGun || impact) && !daylight && sheetCursor?.aim && pointerSource === 'mouse' && !sight && !noCross && !afraid &&  !waiting && !threatK && !box && !lockCursor && !screenCursor) {
          const px = canvas.clientWidth / W;
          const x = impact ? impact.x + ox : orbit ? 0 : cx0;
          const y = impact ? impact.y + oy : orbit ? 0 : cy0;
          sheetAim = { x: pointerBox.left + (W / 2 + x) * px,
            y: pointerBox.top + (H / 2 - y) * canvas.clientHeight / H, pixel: unit * px, half: Math.round(half / unit), color: shotFlash && !lockMode ? 0xffffff : color };
          if (!stamp) return;
        }
        if (!sight && !noCross && !screenCursor && (box || (pointerSource !== 'touch' && (!aimingGun || impact)))) for (const sx of [-1, 1]) // (a pad has the corners too: they are what goes green on a thing of yours)
          for (const sy of [-1, 1]) {
            // The corner's outer pixel, then arms running inward.
            const x = box ? (sx < 0 ? box.left - t : box.right) : sx < 0 ? -half - t : half,
              y = box ? (sy < 0 ? box.bottom - t : box.top) : sy < 0 ? -half - t : half;
            aimReach = Math.max(aimReach, Math.abs(x) + t, Math.abs(y) + t);
            L(sx < 0 ? x : x - arm + t, y, arm, t);
            L(x, sy < 0 ? y : y - arm + t, t, arm);
          }
        // The brackets straddle a pixel boundary. An even-sized dot can sit
        // exactly on it at every HUD scale, including over a locked target.
        const dot = (x, y) => {
          rect(x - 2 * t, y - 2 * t, 0.000002, 4 * t, 4 * t, INK);
          rect(x - t, y - t, 0, 2 * t, 2 * t, lockMode ? lockInk : 0xffffff);
        };
        // (Over a head the bracket goes round the head, and the point stays where the aim truly is, inside it: a round strikes the very spot the point is on, so a shot is placed, not only landed. Empty-handed the point is the face, above.)
        if (!gunEquipped && lockedOn && box && me?.alive && !screenCursor) {
          const x = Math.round((box.left + box.right)/2), y = Math.round((box.top + box.bottom)/2);
          for (const side of [-1,1]) {
            L(x+side*3*t,y,t,t);
            L(x+side*2*t,y+t,t,t); L(x+side*2*t,y-t,t,t);
          }
          return;
        }
        if (!gunEquipped && !(screenCursor || lockCursor)) return;
        if (afraid) { /* the face */ }
        else if (aimingGun) {
          // Brackets and lock cursors animate independently of the projected hit.
          if (impact) {
            rect0(impact.x - 2 * t, impact.y - 2 * t, 0.000002, 4 * t, 4 * t, INK);
            rect0(impact.x - t, impact.y - t, 0, 2 * t, 2 * t, lockMode ? lockInk : threat !== null ? 0xff3b3b : 0xffffff);
          }
        }
        else if (threat !== null || (threatK > 0 && threatCore)) { const px = Math.round(restAt.x * (1 - eased)), py = Math.round(restAt.y * (1 - eased)); rect0(px - 2 * t, py - 2 * t, 0.000002, 4 * t, 4 * t, INK); rect0(px - t, py - t, 0, 2 * t, 2 * t, lockMode ? lockInk : threat !== null && eased >= 1 ? (Math.floor(now / 110) % 2 ? 0xff3b3b : 0xffffff) : color); } // (the point goes from where it rested to the true aim as the bracket opens, and blinks only once it is there)
        else if (sight) { rect(-2 * t, -2 * t, 0.000002, 4 * t, 4 * t, INK); rect(-t, -t, 0, 2 * t, 2 * t, (lockMode ? lockInk : 0xff2020)); }
        else if (pointerSource === 'touch' && touch?.home && gunEquipped && !third && !noCross && !screenCursor && !lockCursor) {
          dot(0, 0);
        }
        else if (symbolPoint && (!Number.isFinite(cursorX) || (Math.abs(cursorX) < 6 * t && Math.abs(cursorY) < 6 * t))) { /* the symbol is the point */ }
        else if (Number.isFinite(cursorX)) {
          if (pointerSource === 'pad') {
            dot(cursorX, cursorY);
          } else if (pointerSource === 'mouse') for (const [dx, dy, ink] of reticleStrokes) {
            const shadow = ink === cursorInks.shadow;
            rect(cursorX + dx * t, cursorY - dy * t, shadow ? 0.000002 : 0, t, t, shadow ? INK : 0x00ffff);
          }
        } else if (symbolPoint) { /* the symbol is the point */ }
        else if (!screenCursor && pointerSource === 'mouse') L(-t, -t, 2 * t, 2 * t);
        else if (!screenCursor && pointerSource === 'pad') {
          dot(0, 0);
        }
      });
      if (!sheetAim && m.length && lockedOn && focusObject) {
        if ((lockedHead || paths?.duel) && box) {
          lockedBracket = { x: W/2 + box.left - unit, y: H/2 - box.top - unit,
            w: box.right - box.left + 3*unit, h: box.top - box.bottom + 3*unit };
          bracketInk = m;
        } else {
          hudPack.claim('target-bracket', hudBounds(m, W, H));
          projector.overlay(m, W, H);
        }
      } else if (!sheetAim) {
        if (m.length) markerObstacles.push({ id: 'reticle', ...hudBounds(m, W, H) });
        projector.overlay(m, W, H);
      }
    }
    };
    drawHud8();
    const drawHud9 = () => {
    if (lockSearching && !bare && !xr && !prompt.open && !radial && !replaying && !deckIn && !hold) {
      const {unit} = hud, x = reticleFoot?.x ?? 0, y = (reticleFoot?.y ?? -10*unit) - 7*unit;
      hudOverlay('lock-search', model(({small}) => shadowed(small,'Searching...',x,y,unit,0xffc777)), W, H);
      reticleFoot = {x,y:y-3*unit};
    }
    if (shareReticle) shareReticle(stamp ? packReticle(stamp, hud.unit) : '');
    // 🧭 What is locked on or aimed at says its keys under the crosshair's bracket, row under row (the name first, in the verb's colour), not in a corner (2026-12-03). With no crosshair drawn, a little under the middle of the picture.
    const showCrossRows = crossRows?.length && !bare && !xr && !radial && wristIn < 0.3;
    warpLabel = spectator && focusObject?.peerWarp && input !== 'touch' && !docked;
    hintOpacity = warpLabel ? peerWarpAmount : 1;
    targetHintMesh = !handleActive && (flowerOffer || focusObject?.flowerPart == null) && hintOpacity >= 1/16 && (offerAt || showCrossRows) && model(({ rect, text, small }) => {
      const pen = { rect: flip(rect), text, small }, { unit } = hud;
      if (offerAt) drawSpans(pen, objectHintSpans, offerAt.x, offerAt.y, unit, { shadow: INK, inlineCaps: true });
      if (showCrossRows) {
        const glass = screenOffer || (paintOffer && held.context?.noPaint==='focus') ||
          (doorOffer && held.context.door.label && input!=='touch');
        const foot = glass ? {x:0,y:-Math.round(H*.19)} : paintOffer ? {x:0,y:-Math.round(H*.34)} :
          duelOffer ? {x:0,y:-Math.round(H*.28)} : reticleFoot || { x: 0, y: -Math.round(H * 0.12) };
        crossRows.forEach((row, i) => drawSpans(pen, row, foot.x, foot.y - i * 12 * unit, unit, { shadow: INK, tiny: true }));
      }
    });
    if (!sheetFlying) sheetCursor?.aim?.(sheetAim);
    // 🔫 The trigger's travel, bottom centre, with a gun in hand on a pad: its pressure over the last second as a line, the break point across it (the shot goes as the line crosses it) and under that the point it must come back to. The line is white, green for the moment after it breaks, and dim while the trigger has yet to be let back.
    if (trigger?.scan && !bare && !radial && !xr && !wristRect) {
      const { unit } = hud, g = trigger.geometry, gun = trigger.kind !== 'none';
      const width = Math.min(112, Math.floor(W * 0.46 / unit)), height = gun ? 66 : 22;
      const box = placeMarker(W, H, { x: W - hud.safeX - width * unit, y: (H - height * unit) / 2,
        w: width * unit, h: height * unit }, hudPack.taken, 2 * unit, hud);
      if (box) {
        hudPack.claim('scan', box);
        const mesh = model(({ rect: raw, small, tri }) => {
          const rect = flip(raw), x = box.x - W / 2, y = H / 2 - box.y;
          const word = (str, dy, ink) => {
            let t = str;
            while (t && smallWidth(t) > width - 3) t = t.slice(0, -1);
            const cx = x + (2 + smallWidth(t) / 2) * unit;
            small(t, cx + unit, y - (dy+1)*unit, 0.000002, unit, INK);
            small(t, cx, y - dy*unit, 0, unit, ink);
          };
          word([trigger.code && '$'+trigger.code, g?.name || trigger.kind].filter(Boolean).join(' '), 0, 0x76f3d7);
          if (!gun) return;
          if (g?.format === OBJECT_FORMAT) {
            const verts = sourceFrame(g, Math.floor(worldTime * 12) / 12).vertices;
            let ymin = Infinity, ymax = -Infinity, zmin = Infinity, zmax = -Infinity;
            for (let i=0; i<verts.length; i+=6) {
              ymin = Math.min(ymin,verts[i+1]); ymax = Math.max(ymax,verts[i+1]);
              zmin = Math.min(zmin,verts[i+2]); zmax = Math.max(zmax,verts[i+2]);
            }
            const k = Math.min((width-8)/Math.max(.001,zmax-zmin), 22/Math.max(.001,ymax-ymin))*unit;
            const point = i => [-(x + 3*unit + (verts[i+2]-zmin)*k), y-10*unit-(ymax-verts[i+1])*k,
              0.00001 - 0.000001*Math.tanh(verts[i])];
            for (let i=0; i<verts.length; i+=18) {
              const color = (Math.round(verts[i+3]*255)<<16) | (Math.round(verts[i+4]*255)<<8) | Math.round(verts[i+5]*255);
              tri(point(i),point(i+6),point(i+12),color);
            }
            rect(x + (2 + Math.floor((now % 1800)/1800*(width-4)))*unit,y-33*unit,0,unit,23*unit,0x6ae4c8);
          }
          word(trigger.kind === 'rocket' ? 'rocket' : trigger.kind === 'railgun' ? 'laser pulse' : trigger.kind === 'smg' ? 'automatic' : trigger.kind === 'shotgun' ? 'scatter shot' : 'single shot', 35, PAPER);
          word(g?.animated ? 'animated model' : 'static model', 44, 0xc0a4cf);
          const lines = g?.source?.split('\n').map(l => l.trim()).filter(l => l.startsWith('('));
          if (lines?.length) word(lines[Math.floor(now/2500)%lines.length], 54, 0x8dd3b4);
        });
        projector.overlay(mesh, W, H);
      }
    }
    if (chalkBox && chalkHudForm) {
      const u=hud.unit, x=chalkBox.x-W/2, y=H/2-chalkBox.y-chalkBox.h;
      const sprite=chalkSprite(chalkHudForm);
      projector.overlay(model(({rect:worldRect})=>{
        const paint=flip(worldRect);
        for(const shadow of [true,false]) for(const [col,row,width,ink] of sprite)
          paint(x+(col+Number(shadow))*u,y+(row-Number(shadow))*u,shadow?.000002:0,width*u,u,shadow?INK:ink);
        if(grinding) for(let j=0;j<3;j++){
          const t=(Math.floor(now/50)+j*2)%6;
          paint(x+(5+Math.round((chalkHudForm.nibZ-CHALK_BUTT)*47)+j)*u,y+(6+Math.round((chalkHudForm.nibZ-CHALK_BUTT)*11)-t+j)*u,0,u,u,blendInk(chalkHudForm.color,0xfffae5,.2));
        }
      }),W,H);
    }
    if (triggerBox) {
      // 🔫 One small picture, at the left: the gun from its side, and the finger's pressure drawn inside its slide (the line of the last moments, the break a red row across it), the trigger going back as it is squeezed, and the flash out of the muzzle at a shot. (It was a gun and a chart beside it, in the middle, until 2026-11-28.)
      const { unit } = hud, cols = 30, rows = 6;
      // (At the bottom of the screen in the middle, room asked of the pack, and on nothing: no plate behind it. It stood over the face cam at the left on a dark plate until 2026-11-28.)
      // (Its name over it and its rounds under it, neither on the other: the gun's own $code centred above the slide, and below the grip the rows of rounds, one mark for each the magazine holds, the spent ones dim and the last three red. No number: they are counted by looking. 2026-11-28.)
      const codeSaid = trigger.code ? `$${trigger.code}` : '', rounds = Number.isFinite(ammo) ? ammo : null, kind = trigger.kind || 'pistol';
      const at = triggerBox, gx = at.x - W / 2 + gunInset * unit, y = H / 2 - at.y - 35 * unit;
      const safetyAge = now - (trigger.safetyAt ?? -Infinity), safetyFlash = safetyAge < 700;
      const cock = safetyAge < 200 ? Math.round(3 * Math.sin(Math.PI * safetyAge / 200)) : 0;
      const fresh = !safetyFlash && now - trigger.firedAt < 160, ink = fresh ? 0x7dff7a : trigger.armed ? 0xffffff : 0x8b90a0;
      const m = model(({ rect: worldRect, text, small }) => {
        const rect = flip(worldRect);
        // (Every part over a hard shadow, a square down and across, as the screen's letters are: 2026-11-29, @jeffrey: "can the center gun graphic have sharp shadow". The shadows lie behind every part, so one part's shadow never falls on another.)
        const px = (cx, cy, w, h, c, z = 0.000002) => { if (c !== INK) rect(gx + (cx + 1) * unit, y + (cy - 1) * unit, 0.000006, w * unit, h * unit, INK); rect(gx + cx * unit, y + cy * unit, z, w * unit, h * unit, c); };
        if (codeSaid) drawSpans({ rect, text }, [{ text: '$', color: 0x5fd0d6 }, { text: codeSaid.slice(1), color: 0x7dff7a }], gx + 20 * unit, y + 30 * unit, unit, { shadow: INK }); // (in the large letters: it is the thing's name)
        else if (kind !== 'pistol' && kind !== 'none') drawSpans({ rect, text }, [{ text: kind, color: kind==='railgun' ? 0x41f8f9 : kind==='rocket' ? 0xff7a1a : 0x9be7a0 }], gx + 20 * unit, y + 30 * unit, unit, { shadow: INK }); // (a house gun with no $code of its own yet is said by what it is)
        if (kind === 'none') return;
        if (rounds !== null && magazine > 0) {
          for (let k=0;k<magazine;k++) {
            const row=Math.floor(k/ammoColumns), columns=Math.min(magazine-row*ammoColumns,ammoColumns);
            const x=Math.round(20-(columns*3-1)/2)+(k%ammoColumns)*3, bottom=-16-row*8;
            const color=k>=rounds ? 0x3a3f50 : kind==='rocket' ? (rounds===1 ? 0xff4873 : 0x69ffef) : rounds<=3 ? 0xff5a5f : 0xffc400;
            px(x,bottom,2,4,color,0); px(x,bottom+4,1,1,color,0);
          }
        }
        if (rounds === 0) {
          const label = revolver ? 'RELOAD' : 'THROW!', width = smallWidth(label) + 4;
          px(20 - width / 2, -18, width, 9, 0x272331, 0);
          small(label, gx + 20 * unit, y - 10 * unit, -0.000001, unit,
            Math.floor(now / 400) % 2 ? 0xffbd51 : 0xfff5bb);
        }
        const kick = fresh ? 2 : cock, pull = Math.round(Math.max(0, Math.min(1, trigger.value ?? 0)) * 4), dark = 0x5a5f70, sx = 4 - kick;
        px(sx, 9, cols + 2, rows + 3, 0x8b90a0); px(sx + 1, 10, cols, rows + 1, 0x1b1e26, 0.000001); // the slide, and the window in it
        // (Each gun is its own from the side, round the same window: the pistol's slide over a raked grip; the SMG's square body with a long magazine under it, a stock folded behind, a stub of barrel and its pink stripe; the shotgun's body with a wooden stock behind, a long barrel over a tube, a wooden grip to pump on it and its red band. 2026-11-28: all three were the pistol.)
        let muzzle = sx + cols + 2, muzzleY = 11;
        if (kind === 'smg') {
          const pink = 0xff78c8;
          px(sx + cols + 2, 12, 4, 3, 0x8b90a0); px(sx + cols + 6, 13, 1, 1, 0x10131c); // the barrel's stub
          px(sx + 6, 18, 2, 2, dark); px(sx + 26, 18, 2, 2, dark); px(sx + 6, 19, 22, 1, 0x4a4f5e); // the sights and the rail between
          px(6, 7, 24, 2, dark); px(6, 8, 20, 1, pink, 0); // the frame, and the stripe
          for (let r = 0; r < 6; r++) px(7, 6 - r, 5, 1, r % 2 ? 0x4a4f5e : dark); // the grip, short and square
          for (let r = 0; r < 12; r++) px(24, 6 - r, 4, 1, r % 3 === 2 ? 0x3a3f50 : 0x4a4f5e); // the magazine, long
          px(0, 15, 4, 1, dark); px(0, 11, 4, 1, dark); px(0, 11, 1, 5, dark); // the stock, folded
          px(14, 2, 8, 1, dark); px(21, 3, 1, 4, dark);
          muzzle = sx + cols + 7; muzzleY = 11;
        } else if (kind === 'rocket') {
          const pearl=0xe2efff, band=0xff4873, glow=0x69ffef;
          px(sx+cols+2,11,10,5,pearl); px(sx+cols+8,10,3,7,band,0); px(sx+cols+12,11,1,5,glow);
          px(0,10,4,7,0x716da9); px(2,10,1,7,glow,0); px(sx+1,9,cols,1,pearl,0);
          px(6,7,22,2,0x716da9);
          for (let r=0;r<7;r++) px(8-Math.floor(r/3),6-r,5,1,r===5 ? band : dark);
          for (let r=0;r<5;r++) px(25-Math.floor(r/2),6-r,4,1,dark);
          muzzle = sx + cols + 13; muzzleY = 12;
        } else if (kind === 'railgun') {
          px(sx + cols + 2, 15, 9, 1, dark); px(sx + cols + 2, 11, 9, 1, dark);
          px(sx + cols + 2, 13, 10, 1, 0x41f8f9);
          px(sx + 5, 8, 21, 1, 0x41f8f9); px(8, 2, 5, 6, dark);
          muzzle = sx + cols + 12; muzzleY = 12;
        } else if (kind === 'shotgun') {
          const wood = 0x966034, grain = 0x7a4c28, red = 0xe63c32;
          px(sx + cols + 2, 14, 9, 2, 0x8b90a0); px(sx + cols + 2, 11, 7, 2, 0x5a5f70); // the barrel, long, over its tube
          px(sx + cols - 6, 7, 10, 3, wood); px(sx + cols - 6, 7, 10, 1, grain); // the grip that is pumped
          px(sx + cols + 10, 16, 1, 1, dark); // the bead
          px(6, 7, 20, 2, dark); px(sx + 4, 18, 8, 1, red, 0); // the frame, and the band
          for (let r = 0; r < 8; r++) px(Math.max(0, 3 - Math.floor(r / 2)), 13 - r, 5 + Math.floor(r / 2), 1, r % 2 ? grain : wood); // the stock, falling away behind
          px(14, 2, 8, 1, dark); px(21, 3, 1, 4, dark);
          muzzle = sx + cols + 11; muzzleY = 12;
        } else {
          px(sx + 28, 18, 2, 1, dark); // the front sight
          px(6, 7, 22, 2, dark); // the frame
          for (let r = 0; r < 7; r++) px(5 + Math.floor(r / 3), 6 - r, 7, 1, r % 2 ? 0x4a4f5e : dark); // the grip, raked back
          px(14, 2, 9, 1, dark); px(22, 3, 1, 4, dark); // the guard
        }
        px(18 - pull, 3, 2, 4, fresh ? 0x7dff7a : pull ? 0xffe066 : 0xf2f2f2, 0); // the trigger
        if (fresh) { px(muzzle, muzzleY, 3, 5, 0xfff3c4, 0); px(muzzle + 3, muzzleY + 1, 3, 3, 0xffb000, 0); px(muzzle + 6, muzzleY + 2, 2, 1, 0xff5a5f, 0); } // the flash, out of the end
        // 🔥 Its cooling (2026-11-29, @jeffrey: "shotgun and pistol etc should show the kickback time / cooldown time … with smoke coming off the tip"): over the slide a bar that fills as the gun comes ready, orange while it cannot fire and white the moment it can; and smoke off the muzzle, puffs that rise and drift and thin, for as long as it cools and a little after.
        const since = now - (trigger.shotAt ?? -Infinity), cool = trigger.cool || 300, cooling = Math.max(0, Math.min(1, 1 - since / cool));
        if (since < cool + 1600 && kind !== 'smg') {
          const long = muzzle - sx, filled = Math.round(long * (1 - cooling));
          px(sx, 22, long, 1, 0x2c3040, 0.000001);
          px(sx, 22, filled, 1, cooling > 0 ? 0xff8a3d : since < cool + 200 ? 0xffffff : 0x7dff7a, 0);
        }
        const smokeFor = cool + 1400;
        if (since < smokeFor) for (let k = 0; k < 7; k++) {
          const t = since / 1000 - k * 0.09;
          if (t < 0 || t > smokeFor / 1000) continue;
          const thin = 1 - t / (smokeFor / 1000), rise = Math.round(t * 14), drift = Math.round(Math.sin(t * 5 + k) * 2 + t * 3), r = 1 + Math.floor(t * 2.5);
          if (thin <= 0 || (k / 7 > thin)) continue; // (fewer puffs as it thins)
          px(muzzle + 1 + drift, muzzleY + 3 + rise, r, r, t < 0.15 ? 0xd8d0c0 : 0xa8acb8, 0);
        }
        if (safetyFlash) {
          const label = 'safety on', plate = smallWidth(label) + 2, center = sx + 1 + cols / 2;
          px(Math.floor(center - plate / 2), 9, plate, 9, 0x272331, 0.0000005);
          small(label, gx + center * unit, y + 16 * unit, 0, unit, safetyAge < 180 ? 0xfff5bb : 0xffbd51);
          return;
        }
        px(sx + 1, 10 + Math.round(rows * trigger.breakAt), cols, 1, 0xff5a5f, 0.0000005);
        const curve = trigger.curve.length > 1 ? trigger.curve.slice(-cols) : [trigger.value ?? 0, trigger.value ?? 0], from = cols - curve.length;
        const hOf = (v) => Math.round(rows * Math.max(0, Math.min(1, v)));
        curve.forEach((v, n) => {
          // (Each column joined to the one before it, so a quick squeeze is a line and not a scatter.)
          const h = hOf(v), was = n ? hOf(curve[n - 1]) : h;
          px(sx + 1 + from + n, 10 + Math.min(h, was), 1, Math.abs(h - was) + 1, ink, 0);
        });
      });
      markerObstacles.push(hudBounds(m, W, H));
      projector.overlay(m, W, H);
      if (cardKeysBox) {
        const at = cardKeysBox, { unit: u } = hud;
        const labels = model(({ rect: worldRect, text, small }) => drawSpans({ rect: flip(worldRect), text, small }, colourRow(cardKeys), at.x + at.w / 2 - W / 2, H / 2 - at.y - at.h + 3 * u, u, { shadow: INK, tiny: true }));
        markerObstacles.push(hudBounds(labels, W, H));
        projector.overlay(labels, W, H);
      }
    }
    // 🔎 How far the lens is closed, at the bottom of the screen in the middle while it is (it stood under the reticle, in the way of the aim, until 2026-11-27): a bar that
    // fills as the trigger (or Z) is pressed home, and the power beside it. An
    // analog control shows how much of it is in use (2026-11-27).
    if (!zoomStage && gunSight && Math.abs(gunSight.x) < 1 && Math.abs(gunSight.y) < 1 && !radial && !deckIn && !wristRect) {
      const { unit } = hud, label = '[LT] aim';
      const spans = hintSpans(label, 0x9bdace), w = Math.ceil(smallSpanWidth(spans, unit)), h = 10*unit;
      const sx = (1+gunSight.x)*W/2, sy = (1-gunSight.y)*H/2;
      const box = placeMarker(W,H,{ x:sx+7*unit,y:sy+3*unit,w,h },hudPack.taken,2*unit,hud);
      if (box && Math.hypot(box.x-sx,box.y-sy) < 40*unit) {
        hudPack.claim('sight-control', box);
        projector.overlay(model(({rect,small,text}) => drawSpans({rect:flip(rect),small,text},spans,box.x-W/2+w/2,H/2-box.y,unit,{tiny:true,shadow:INK})),W,H);
      }
    }
    // ⇪ Caps lock is lock-on's mode (2026-12-02, @jeffrey: "when caps lock is enabled for lock on can it make a sound / be more of a mode"): while it is down, its key and the word stand at the top in the middle.
    if (capsMode && (input === 'keys' || (input === 'touch' && pointerSource === 'mouse')) && !bare && !xr && !prompt.open) {
      const { unit } = hud, spans = [{ cap: clickTrack ? (spectator ? 'click' : 'tab') : 'caps' }, { text: holding?.item === 'shoot' ? ' hunt' : ' watch', color: 0xffd485 }]; // (an outlined key, not a filled one: 2026-12-03, @jeffrey: "less full thing")
      // (Its room is the key's own height and its shadow, and it is drawn at the top of it: it was drawn eight rows down in a room ten tall, so the key hung out under what it had asked for and whatever was placed next lay over it. 2026-12-05, @jeffrey: "should also fit within its proper region".)
      const w = Math.ceil(smallSpanWidth(spans, unit)), h = 11 * unit, box = hudPack.reserve('caps-mode', 'tc', w, h);
      if (box) projector.overlay(model(({ rect, small, text }) => drawSpans({ rect: flip(rect), small, text }, spans, box.x - W / 2 + w / 2, H / 2 - box.y - unit, unit, { tiny: true, shadow: INK })), W, H);
    }
    // 🎯 Looking on, everyone's aim is on the screen too: where each body
    // looks (down its yaw and pitch to the floor, or forty metres out) is
    // projected into this view and marked with that seat's own small reticle,
    // drawn on whole pixels like your own (2026-11-27).
    if (spectator && !bare && !radial && !readingPaint) {
      const { unit } = hud;
      const marks = [];
      players.forEach((p, i) => {
        if (!p || p.alive === false || !Number.isFinite(p.yaw) || !hasGun(i)) return;
        const dir = direction(p.yaw, p.pitch || 0);
        let reach = dir.y < -0.02 ? Math.min(40, p.y / -dir.y) : 40;
        // (A body that faces this eye aims past it, out of the picture: its mark stands a little way in front of the body, so its aim is still read.)
        const ex = eye.x - p.x, ey = eye.y - p.y, ez = eye.z - p.z, far = Math.hypot(ex, ey, ez) || 1;
        const facing = (dir.x * ex + dir.y * ey + dir.z * ez) / far;
        if (facing > 0.25) reach = Math.min(reach, Math.max(1.2, far * 0.35));
        let at = along(p, dir, reach), s = projector.project(at.x, at.y, at.z);
        if (!(s && Math.abs(s.x) < 1 && Math.abs(s.y) < 1) && reach > 2.5) { at = along(p, dir, 2.5); s = projector.project(at.x, at.y, at.z); }
        if (!s || Math.abs(s.x) >= 1 || Math.abs(s.y) >= 1) return;
        const peer = members.find(m => m.seat === i);
        if (peer?.idle || peer?.reticle === '') return;
        let glyph = peerReticles.get(i);
        if (peer?.reticle && glyph?.stamp !== peer.reticle) {
          glyph = { stamp: peer.reticle, runs: reticleRuns(peer.reticle) };
          peerReticles.set(i, glyph);
        }
        marks.push({ x: Math.round(s.x * W / 2), y: Math.round(s.y * H / 2),
          runs: peer?.reticle ? glyph.runs : defaultPeerCursor });
      });
      if (marks.length) {
        const m = model(({ rect: worldRect }) => {
          const rect = flip(worldRect);
          for (const mark of marks) for (const [x, y, w, ink] of mark.runs) {
            const left = mark.x + x * unit, bottom = mark.y + y * unit;
            rect(left + unit, bottom - unit, 0.000002, w * unit, unit, INK);
            rect(left, bottom, 0, w * unit, unit, ink);
          }
        });
        projector.overlay(m, W, H);
      }
    }
    qrRect = codeAt || null;
    qrURL = codeURL;
    if (codeAt) {
      const { x, y, w } = codeAt, unit = hud.unit;
      const key = [codeURL, W, H, x, y, w, drawTagQr && tagSize, unit].join(':');
      if (qrModel?.key !== key) {
        const mesh = model(({ rect, small }) => {
          const left = x - W / 2, top = H / 2 - y;
          const cx = left + w / 2;
          small(codeLabel, cx + unit, top - 3 * unit, 0.000002, unit, INK);
          small(codeLabel, cx, top - 2 * unit, 0, unit, PAPER);
          if (drawTagQr) drawQr(flip(rect), codeTag, left + Math.floor((w - tagSize) / 2), top - tagHeight, codeSize);
        });
        qrModel = { key, mesh };
      }
      projector.overlay(qrModel.mesh, W, H);
    }
    if (notices.length) {
      // Build results, briefly, above the panel.
      const { unit, safeY } = hud;
      const base = (panelTop ?? -H / 2 + safeY) + 6 * unit;
      const m = model(({ rect: worldRect, text, small }) =>
        notices.forEach((n, i) => {
          const spans = [{ text: n.ok ? 'ready ' : 'failed ', color: n.ok ? 0x3fb950 : 0xff6b6b }, { text: n.text.slice(0, 80), color: THEME.text }];
          drawSpans({ rect: flip(worldRect), text, small }, spans, 0, base + (notices.length - i) * 10 * unit, unit, { tiny: true });
        }),
      );
      hudOverlay('build-notices', m, W, H);
    }
    };
    drawHud9();
    const drawHud10 = () => {
    if (face && !bare && !xr && !projector.worldOnly) {
      const { unit } = hud;
      const x0 = portraitX, y0 = portraitY, hp = face.health ?? 100;
      // A mirror or a replay can put another player's body in the camera.
      const wearer = me && (me.seat ?? seat) === face.seat ? me : players[face.seat];
      const wetCry = ship && wearer?.swimming && !!wearer.seaTicks;
      let cryDepth = null;
      if (wetCry) cryDepth = sinkPhase(wearer);
      else if (ship ? !wearer?.seaTicks : roof && !cloudStage) cryDepth = fallDepth(wearer, TOWER_DROP, ship);
      const member = members.find(m => m.seat === face.seat) ?? (self?.seat === face.seat ? self : null);
      const style = hairStyle(member?.handle);
      let sprite, fighter;
      if (cryDepth === null) {
        fighter = fighterFor(face.seat, member);
        sprite = portraitFor(member?.handle, fighter, wearer?.phones);
        const first = host.scene.triangleCount;
        projector.overlay(portraitMesh(sprite, x0, y0, unit), W, H);
        portraitTint(host.scene, first, face, now, reducedMotion?.matches);
      }
      const m = model(mesh => {
        const rect = flip(mesh.rect);
        const px = (x, y, w, h, c, z = 0) => rect(x0 + x * unit, y0 + y * unit, z, w * unit, h * unit, c);
        // The rim flashes red on a hit.
        const edge = now - face.hurtAt < 350 ? 0xff6b6b : 0x5a5f70;
        px(0, -2, 26, 1, INK);
        px(25, -1, 1, 25, INK);
        px(-1, -1, 26, 1, edge);
        px(-1, 24, 26, 1, edge);
        px(-1, 0, 1, 24, edge);
        px(24, 0, 1, 24, edge);
        for (const offset of [1, 0]) for (let heart = 0; heart < 4; heart++) {
          const filled = Math.ceil(Math.min(25, Math.max(0, hp - heart * 25)) / 5);
          const rows = [10, 31, 31, 14, 4];
          rows.forEach((mask, row) => {
            for (let col = 0; col < 5; col++) if (mask & (16 >> col)) {
              const normal = col < filled ? (row === 1 ? 0xff9cad : 0xff496e) : 0x49303d;
              const ink = daylight ? (offset ? hudShadow : col < filled ? hudInk : 0x888888) : offset ? INK : normal;
              px(heart * 6 + col + offset, -3 - row - offset, 1, 1, ink, offset * .000002);
            }
          });
        }
        if (cryDepth !== null) return drawCryPortrait(px, cryDepth, wetCry, now, reducedMotion?.matches, style?.hideEyes);
        const patches = portraitFace(px, sprite.eyeY, face.alive, fighter.lightMouth, style?.hideEyes);
        if (patches) liveFace(wearer || { yaw: 0, ...face }, face.seat, fighter, false, style, patches);
        const lens=wearer?.sunglasses && lensFor(wearer.sunglasses);
        if(patches && lens?.translucent) {
          const glass=paneRect(mesh);
          portraitGlasses((x,y,w,h,c,coverage)=>glass(-x0-(x+w)*unit,y0+y*unit,0,w*unit,h*unit,c,coverage),sprite.eyeY,lens);
        }
      }, undefined, portraitKeep);
      if (stats || inspectHud) hudParts.push({ id: 'avatar', parent: 'portrait', ...hudBounds(m, W, H) });
      projector.overlay(m, W, H);
    }
    };
    drawHud10();
    function profileReadings() {
      const { unit } = hud;
      return model(({ rect: worldRect, small }) => {
        const x0 = besideX, y0 = vitalsTop; // (over the name, beside the portrait)
        const rect = flip(worldRect);
        const px = (x, y, w, h, c, z = 0) => rect(x0 + x * unit, y0 + y * unit, z, w * unit, h * unit, c);
        const line = (width, draw) => {
          draw(readingColumns, 0);
          readingColumns += Math.ceil(width) + 4;
        };
        const word = (t, left, top, color) => {
          const cx = x0 + (left + smallWidth(t) / 2) * unit, cy = y0 + top * unit;
          small(t, cx + unit, cy - unit, 0.000002, unit, INK);
          small(t, cx, cy, 0, unit, color);
        };
        const icon = (rows, left, top, color) => {
          rows.forEach((row, r) => [...row].forEach((ch, c) => ch === '#' && px(left + c + 1, top - 1 - r - 1, 1, 1, INK, 0.000002)));
          rows.forEach((row, r) => [...row].forEach((ch, c) => ch === '#' && px(left + c, top - 1 - r, 1, 1, typeof color === 'function' ? color(r, c) : color)));
        };
        // The connection: four rising bars, its ping, and which server answers (its city, or its host).
        const ping = seats || clockBox || ff1Player ? '' : (connection?.label || '').toLowerCase(); // (with the time in the top right corner the connection is there too, on its line: clockFace)
        if (ping) {
          const bars = connection?.bars || 0;
          const good = 0x3fb950, fair = 0xffe066, poor = 0xff6b6b;
          const pingColor = bars >= 3 ? good : bars >= 2 ? fair : poor;
          line(13 + smallWidth(ping) + (served ? 5 + smallWidth(served) : 0), (left, top) => {
            const base = top - 7; // The bars' foot on the glyphs' foot.
            for (let i = 0; i < 4; i++) {
              const h = 2 + i * 2, lit = i < bars;
              px(left + i * 3 + 1, base - 1, 2, h, INK, 0.000002);
              px(left + i * 3, base, 2, h, lit ? pingColor : 0x2c3040, 0.000001);
              if (lit) px(left + i * 3, base + h - 1, 2, 1, tint(pingColor, 1.25));
            }
            word(ping, left + 13, top, pingColor);
            if (served) word(served, left + 13 + smallWidth(ping) + 5, top, 0x8b90a0);
          });
        }
        // Braincells: a pixel brain and the count, in purple.
        if (Number.isFinite(braincells)) {
          const n = compactCount.format(Math.round(braincells)).toLowerCase();
          line(9 + smallWidth(n), (left, top) => {
            icon(['.##.##.', '#######', '###.###', '#######', '.##.##.'], left, top, (r, c) => (r === 2 && c === 3 ? 0x8e44ff : 0xb46bff));
            word(n, left + 9, top, spending ? 0xf0d8ff : 0xd7a6ff);
            // Spending: purple pixels fly up and away from the count.
            if (spending && Math.random() < 0.7)
              cellBits.push({ x: left + 9 + Math.random() * n.length * 4, y: top + 1, vx: (Math.random() - 0.3) * 30, vy: 20 + Math.random() * 30, born: now });
            for (let k = cellBits.length - 1; k >= 0; k--) {
              const b = cellBits[k], t = (now - b.born) / 1000;
              if (t > 0.9) { cellBits.splice(k, 1); continue; }
              px(Math.round(b.x + b.vx * t), Math.round(b.y + b.vy * t - 20 * t * t), 1, 1, t < 0.3 ? 0xf0d8ff : t < 0.6 ? 0xb46bff : 0x8e44ff);
            }
          });
        }
        // 🔫 Rounds left in the gun in hand: a small round and the count, red when nearly out.
        if (Number.isFinite(ammo) && !trigger) {
          const n = `${ammo}`;
          line(9 + smallWidth(n), (left, top) => {
            icon(['.###.', '.###.', '.###.', '.###.', '..#..'], left + 1, top, 0xffc400);
            word(n, left + 9, top, ammo <= 3 ? 0xff6b6b : 0xffe066);
          });
        }
        const vitals = (me?.alive || me?.drowned || me?.health === 0) && rigs.get(face.seat);
        if (Number.isFinite(vitals?.bpm)) {
          const label = String(Math.round(vitals.bpm));
          // Hold space for three digits so the guide stays still across 99–100 BPM.
          line(9 + smallWidth('888'), (left, top) => {
            const dead = vitals.bpm === 0, heart = ['.#.#.', '#####', '#####', '.###.', '..#..'];
            const age = now - (vitals.pulseChanged ?? -Infinity);
            const t = reducedMotion?.matches ? 1 : Math.min(1,age/(dead ? 205 : 420));
            const flash = dead ? 0xff595f : 0x67ffcc;
            if (dead) icon(['#####'],left,top-2,t<1 ? 0xffac92 : 0xad525f);
            if (t<1) {
              // Split along the centre seam, then draw the same pixels home on respawn.
              const spread = dead ? t : 1-t;
              heart.forEach((row,r) => [...row].forEach((bit,c) => {
                if (bit !== '#' || spread > .72 + ((r*3+c)%4)*.09) return;
                const side = c<2 || (c===2 && r%2) ? -1 : 1;
                const x = left+c+side*Math.round(spread*(1+(r+c)%2));
                const y = top-1-r+Math.round(spread*(3-r+((c+r)%3)));
                px(x+1,y-1,1,1,INK,.000002);
                px(x,y,1,1,spread<.2 ? 0xfff9dd : flash);
              }));
            } else if (!dead) icon(heart,left,top,vitals.heartPhase<.2 ? 0xff797e : 0xad525f);
            word(label,left+8,top,t<1 ? flash : 0xf4bcc2);
          });
        }
      });
    }
    // ❄️ Snow falling into the open room (2026-11-03): small camera-facing
    // flakes in a volume over and around the room, depth-tested against the
    // walls, drifting as they fall, nearer ones a little larger.
    // 🌧️ Rain, when it rains over Los Angeles: thin streaks that fall fast and
    // lean with the wind, more of them the harder it comes down.
    const drawHud11 = () => {
    if (weather?.rain > 0) {
      if (!rain) {
        rain = [];
        for (let i = 0; i < 520; i++)
          rain.push({ x: (Math.random() - 0.5) * 34, y: Math.random() * 14, z: (Math.random() - 0.5) * 34, v: 9 + Math.random() * 5 });
      }
      const dt = Math.min(0.1, (now - (rainAt || now)) / 1000);
      rainAt = now;
      const r = projector.right, lean = Math.min(0.35, (weather.wind || 0) * 0.03), blown = heading(weather), count = Math.round(rain.length * worldScale * Math.min(1, 0.15 + weather.rain));
      const cx = eye?.x || 0, cy = eye?.y || 0, cz = eye?.z || 0;
      // 🌧️ Soft streaks (2026-12-03, @jeffrey: "less pixelated smoother rain"): on the card each drop is a tapering streak as long as it falls in a moment (and as far as the wind carries it then), its head the densest and the rest fading off in eighths behind it, laid over the world at the frame's end. An FF1 draws two steps of fade and a shorter streak; off the card, the solid dash.
      const soft = projector.card, cuts = ff1Player ? [0, 0.4, 1] : [0, 0.18, 0.45, 1], fade = ff1Player ? [5, 2] : [6, 4, 2], shutter = ff1Player ? 0.05 : 0.065, eighths = [];
      let impacts = 0;
      const m = model(({ quad }) => {
        for (let i = 0; i < count; i++) {
          const f = rain[i];
          f.y -= f.v * dt;
          f.x += f.v * lean * blown.x * dt;
          f.z += f.v * lean * blown.z * dt;
          if (f.y < 0.02) {
            const gain = 1 / (1 + f.x * f.x + f.z * f.z);
            const pan = Math.max(-1, Math.min(1, (f.x * r[0] + f.z * r[2]) / 6));
            rainImpacts[impacts++] = Math.max(0, dt - (0.02 - f.y) / f.v);
            rainImpacts[impacts++] = gain * (1 - pan);
            rainImpacts[impacts++] = gain * (1 + pan);
            f.y = 13 + Math.random(); f.x = (Math.random() - 0.5) * 34; f.z = (Math.random() - 0.5) * 34; }
          if (daylight) continue; // Keep rain impacts audible without outlining every drop.
          const x = cx + f.x, z = cz + f.z;
          if (yard && yard.boxes.some(b => b.yMax >= f.y && x >= b.xMin && x <= b.xMax &&
              z >= b.zMin && z <= b.zMax)) continue;
          if (!soft) {
            const w = 0.02, long = 0.5;
            quad([x - r[0] * w, f.y, z - r[2] * w], [x + r[0] * w, f.y, z + r[2] * w],
              [x + r[0] * w - blown.x * lean * long, f.y + long, z + r[2] * w - blown.z * lean * long], [x - r[0] * w - blown.x * lean * long, f.y + long, z - r[2] * w - blown.z * lean * long], 0x5f7fb0);
            continue;
          }
          // (never under about a pixel across, so a far one is a faint line and not a broken dash)
          const far = Math.hypot(f.x, f.y - cy, f.z), w = Math.max(f.w ??= 0.008 + Math.random() * 0.008, far * 0.0022);
          const long = f.v * shutter, ax = -blown.x * lean * long, az = -blown.z * lean * long, dim = far > 12 ? 1 : 0;
          for (let s = 0; s < fade.length; s++) {
            const t0 = cuts[s], t1 = cuts[s + 1], w0 = w * (1 - 0.6 * t0), w1 = w * (1 - 0.6 * t1);
            const x0 = x + ax * t0, y0 = f.y + long * t0, z0 = z + az * t0, x1 = x + ax * t1, y1 = f.y + long * t1, z1 = z + az * t1;
            quad([x0 - r[0] * w0, y0, z0 - r[2] * w0], [x0 + r[0] * w0, y0, z0 + r[2] * w0], [x1 + r[0] * w1, y1, z1 + r[2] * w1], [x1 - r[0] * w1, y1, z1 - r[2] * w1], 0x7088b0);
            eighths.push(Math.max(1, fade[s] - dim));
          }
        }
      });
      if (impacts) onRainHits?.(rainImpacts, impacts, dt);
      // (A quad is two triangles, six corners of six numbers: the red is the fourth, and 2k more says k - 1 eighths.)
      eighths.forEach((k, n) => { for (let v = 0; v < 6; v++) m[(n * 6 + v) * 6 + 3] += 2 * (k + 1); });
      if (soft) veiled.push(m);
      else draw(m, 0, 0, 0);
    }
    // 🌬️ The air seen: pale motes that ride it (air.mjs), each drawn as a
    // short streak along the way it is going, so the wind's set, its gusts
    // and what rises show. More of them the harder it blows.
    if (!daylight && weather && orbit <= 0) {
      if (!motes) {
        motes = [];
        for (let i = 0; i < 150; i++) motes.push({ x: (Math.random() - 0.5) * 36, y: Math.random() * 16 - 4, z: (Math.random() - 0.5) * 36, vx: 0, vy: 0, vz: 0 });
      }
      const dt = Math.min(0.1, (now - (motesAt || now)) / 1000);
      motesAt = now;
      const cx = eye.x, cy = eye.y, cz = eye.z, when = Date.now() / 1000, day = sun(phase());
      const count = Math.round(motes.length * Math.min(1, 0.35 + (weather.wind || 0) / 8 + (weather.gust || 0) / 24));
      const r = projector.right, ink = phase() > 0.27 && phase() < 0.73 ? 0xf2f6ff : 0x9fb0d0;
      moteStops.reset(cx, cz);
      const addStop = b => {
        if (b.water || b.round || !(b.xMin <= b.xMax)) return;
        if (cx > b.xMin && cx < b.xMax && cy > b.yMin && cy < b.yMax && cz > b.zMin && cz < b.zMax) return;
        if (b.xMax > cx-18 && b.xMin < cx+18 && b.zMax > cz-18 && b.zMin < cz+18 &&
            b.yMax > cy-4 && b.yMin < cy+12) moteStops.add(b);
      };
      airBoxes?.().forEach(addStop);
      objectBoxes(solidObjects, worldTime).forEach(addStop);
      for (let i=0; i<players.length; i++) {
        const p = players[i];
        if (p && p.alive !== false && i !== seat && p !== me) addStop(bodyBox(p));
      }
      const m = model(({ quad }) => {
        for (let i = 0; i < count; i++) {
          const f = motes[i];
          const a = airAt(weather, cx + f.x + (place?.x || 0), Math.max(0.3, cy + f.y), cz + f.z + (place?.z || 0), when, { day });
          f.vx = a.x; f.vy = a.y; f.vz = a.z;
          f.x += a.x * dt; f.y += a.y * dt; f.z += a.z * dt;
          // Out of the box round the eye: back in on the far side.
          if (f.x > 18) f.x -= 36; else if (f.x < -18) f.x += 36;
          if (f.z > 18) f.z -= 36; else if (f.z < -18) f.z += 36;
          if (f.y > 12) f.y -= 16; else if (f.y < -4 || cy + f.y < 0.2) f.y += 16;
          const x = cx + f.x, y = cy + f.y, z = cz + f.z, w = 0.012, tail = 0.16;
          // The trail is longer than a time step, so this also catches a mote
          // that crossed an entire wall between two pictures.
          if (moteStops.blocked(x, y, z, a, tail)) {
            f.x = (Math.random() - .5) * 36;
            f.y = Math.random() * 16 - 4;
            f.z = (Math.random() - .5) * 36;
            continue;
          }
          quad([x - r[0] * w, y - w, z - r[2] * w], [x + r[0] * w, y - w, z + r[2] * w],
            [x + r[0] * w - a.x * tail, y + w - a.y * tail, z + r[2] * w - a.z * tail], [x - r[0] * w - a.x * tail, y + w - a.y * tail, z - r[2] * w - a.z * tail], ink);
        }
      });
      draw(m, 0, 0, 0);
    }
    if (weather?.snow > 0) {
      if (!snow) {
        snow = [];
        for (let i = 0; i < 260; i++)
          snow.push({ x: (Math.random() - 0.5) * 30, y: Math.random() * 14, z: (Math.random() - 0.5) * 30, v: 0.5 + Math.random() * 0.7, p: Math.random() * 6.3, s: 0.025 + Math.random() * 0.035 });
      }
      const dt = Math.min(0.1, (now - (snowAt || now)) / 1000);
      snowAt = now;
      const r = projector.right, u = projector.up;
      // ❄️ (2026-12-03) On the card a flake is a little seen through, in a faint diamond of its own glow, so it reads as a soft flake and not a hard square; an FF1 leaves the glow out.
      const soft = projector.card, glow = soft && !ff1Player, eighths = [];
      const m = model(({ quad }) => {
        for (const f of snow) {
          f.y -= f.v * dt;
          f.x += Math.sin(now / 1700 + f.p) * 0.25 * dt;
          f.z += Math.cos(now / 2100 + f.p) * 0.2 * dt;
          if (f.y < 0.02) {
            f.y = 13 + Math.random();
            f.x = (Math.random() - 0.5) * 30;
            f.z = (Math.random() - 0.5) * 30;
          }
          const s = f.s;
          const c = (sx, sy) => [f.x + (r[0] * sx + u[0] * sy) * s, f.y + (r[1] * sx + u[1] * sy) * s, f.z + (r[2] * sx + u[2] * sy) * s];
          if (glow) { quad(c(0, -1.9), c(1.9, 0), c(0, 1.9), c(-1.9, 0), 0xf2f6ff); eighths.push(2); }
          quad(c(-1, -1), c(1, -1), c(1, 1), c(-1, 1), 0xe6eeff);
          if (soft) eighths.push(6);
        }
      });
      eighths.forEach((k, n) => { for (let v = 0; v < 6; v++) m[(n * 6 + v) * 6 + 3] += 2 * (k + 1); });
      if (soft) veiled.push(m);
      else draw(m, 0, 0, 0);
    }
    // Painted floor squares, rebuilt only when they change.
    const tilesKey = JSON.stringify(tiles);
    if (tilesKey !== tileCacheKey) {
      tileCacheKey = tilesKey;
      tileModel = model(({ quad }) => {
        for (const [key, c] of Object.entries(tiles)) {
          const [i, j] = key.split(',').map(Number);
          const x = -18 + i * 2, z = -18 + j * 2, col = TILE_COLORS[(c - 1) % TILE_COLORS.length];
          // Edge to edge: neighbours of one colour read as one field (2026-11-10).
          // 🧩 Laid as sixteen half-metre pieces, not one two-metre square: on a planet this small (and a floor of the tower bends with it) a straight two-metre edge cuts more than a centimetre under the round, and the floor beneath, cut finer, came up through the paint in dark shards (2026-11-20). Half a metre cuts under by less than a millimetre.
          for (let a = 0; a < 4; a++)
            for (let b = 0; b < 4; b++) {
              const x0 = x + a * 0.5, z0 = z + b * 0.5;
              quad([x0, 0.005, z0], [x0 + 0.5, 0.005, z0], [x0 + 0.5, 0.005, z0 + 0.5], [x0, 0.005, z0 + 0.5], col);
            }
        }
      });
    }
    if (tileModel) draw(tileModel, 0, 0, 0);
    // Chalk: a cached model per stroke, rebuilt only while it grows; your
    // own newest points draw at once, before the server echoes them.
    // Chalk as a rounded tube (2026-11-03): a six-sided prism per segment,
    // each side shaded by how it faces the light, every joint overlapped a
    // radius each way so corners read round. Points closer than a few
    // centimetres are skipped, so a long stroke stays a few hundred quads.
    const ribbon = (points, ink) =>
      model(({ quad }) => {
        const r = 0.045, N = 6;
        const kept = [];
        for (const p of points) {
          const l = kept[kept.length - 1];
          if (!l || Math.hypot(p.x - l.x, p.y - l.y, p.z - l.z) > 0.035) kept.push(p);
        }
        const last = points[points.length - 1];
        if (kept.length && kept[kept.length - 1] !== last && Math.hypot(last.x - kept[kept.length - 1].x, last.y - kept[kept.length - 1].y, last.z - kept[kept.length - 1].z) > 0.005) kept.push(last);
        if (kept.length < 2) return;
        for (let k = 1; k < kept.length; k++) {
          const a = kept[k - 1], b = kept[k];
          let tx = b.x - a.x, ty = b.y - a.y, tz = b.z - a.z;
          const len = Math.hypot(tx, ty, tz) || 1;
          tx /= len; ty /= len; tz /= len;
          // Two perpendiculars to the segment.
          const hx = Math.abs(ty) < 0.9 ? 0 : 1, hy = Math.abs(ty) < 0.9 ? 1 : 0;
          let n1x = ty * 0 - tz * hy, n1y = tz * hx - tx * 0, n1z = tx * hy - ty * hx;
          const n1l = Math.hypot(n1x, n1y, n1z) || 1;
          n1x /= n1l; n1y /= n1l; n1z /= n1l;
          const n2x = ty * n1z - tz * n1y, n2y = tz * n1x - tx * n1z, n2z = tx * n1y - ty * n1x;
          // The ends reach a radius past the points so neighbours overlap.
          const ax = a.x - tx * r, ay = a.y - ty * r, az = a.z - tz * r;
          const bx = b.x + tx * r, by = b.y + ty * r, bz = b.z + tz * r;
          const ring = (cx, cy, cz) => {
            const out = [];
            for (let i = 0; i < N; i++) {
              const th = (i / N) * Math.PI * 2, c = Math.cos(th), s = Math.sin(th);
              out.push([cx + r * (c * n1x + s * n2x), cy + r * (c * n1y + s * n2y), cz + r * (c * n1z + s * n2z)]);
            }
            return out;
          };
          const A = ring(ax, ay, az), B = ring(bx, by, bz);
          for (let i = 0; i < N; i++) {
            const j = (i + 1) % N, th = ((i + 0.5) / N) * Math.PI * 2;
            const ny = Math.cos(th) * n1y + Math.sin(th) * n2y; // the side's upward facing
            quad(A[i], B[i], B[j], A[j], tint(ink, 0.72 + 0.28 * (ny * 0.5 + 0.5)));
          }
        }
      });
    const chalkMesh = (points, ink) => practice
      ? model(({tri}) => drawBowlStroke(points, half, (a,b,c) => tri(a,b,c,ink)))
      : ribbon(points, ink);
    const chalkInk = i => practice ? blendInk(seatColor(i), 0xfffae5, .36) : tint(seatColor(i), 1.6);
    const liveChalk = new Set();
    if (!(practice ? paintedBowl : roomKey===STAGE && platformPaint)) chalk.forEach((strokes, seatIndex) => {
      (strokes || []).forEach(points => {
        if (!points?.length) return;
        const key = points;
        liveChalk.add(key);
        let cached = chalkModels.get(key);
        if (!cached || cached.practice !== practice || cached.half !== half || cached.length !== points.length ||
            cached.first !== points[0] || cached.last !== points.at(-1) || cached.seat !== seatIndex) {
          cached = { practice, half, seat:seatIndex, length:points.length, first:points[0], last:points.at(-1),
            model:chalkMesh(points, points[0].color ?? chalkInk(seatIndex)) };
          chalkModels.set(key, cached);
        }
        draw(cached.model,0,0,0);
      });
    });
    for (const key of chalkModels.keys()) if (!liveChalk.has(key)) chalkModels.delete(key);
    if (!spraying && chalkLocal.length && seat >= 0 && !(chalkLocal.at(-1).pressure != null && (paintedBowl || platformPaint))) {
      const mine = chalkLocalContinues && chalk[seat]?.at(-1)?.at(-1);
      const tail = mine ? [mine,...chalkLocal] : chalkLocal;
      draw(chalkMesh(tail,roomKey===STAGE ? (items.find(i=>i.holder===seat && i.kind==='chalk')?.chalkColor ?? 0xfff2d5) : chalkInk(seat)),0,0,0);
    }
    // The KidLisp cube: six programs on six faces, turning slowly above the
    // middle of the room. Rebuilt ten times a second; turned every frame.
    if (cubeFaces.some(Boolean)) {
      if (!cubeModel || now - cubeAt > 100) {
        cubeAt = now;
        const S = 2; // half size in metres
        const faces = [
          (u, v) => [u, v, S], (u, v) => [-u, v, -S], (u, v) => [S, v, -u],
          (u, v) => [-S, v, u], (u, v) => [u, S, -v], (u, v) => [u, -S, v],
        ];
        cubeModel = model(({ quad }) => {
          cubeFaces.forEach((face, f) => {
            if (!face) return;
            const px = face.step(), n = face.width, cell = (2 * S) / n, at = faces[f];
            for (let j = 0; j < n; j++)
              for (let i = 0; i < n; ) {
                const k = (j * n + i) * 4;
                let run = 1;
                while (i + run < n) {
                  const q = (j * n + i + run) * 4;
                  if (px[q] !== px[k] || px[q + 1] !== px[k + 1] || px[q + 2] !== px[k + 2]) break;
                  run++;
                }
                const u0 = S - i * cell, u1 = S - (i + run) * cell, v1 = S - j * cell, v0 = v1 - cell;
                quad(at(u0, v0), at(u1, v0), at(u1, v1), at(u0, v1), (px[k] << 16) | (px[k + 1] << 8) | px[k + 2]);
                i += run;
              }
          });
        });
      }
      draw(cubeModel, 0, 7.5, 0, now / 4000, Math.sin(now / 5000) * 0.4);
    }
    reflectionHold = false;
    // KidLisp walls: step each program about 20 times a second and lay its
    // pixels on the wall as a grid of cells, unmirrored from inside.
    for (const w of walls) {
      // 🕰️ On a plain roof the west wall's piece is the clock's face: one picture behind the hands, dimmed so the hours read over it (no frame, no legs, and Aesel's remix of it is not shown there).
      if (PLAIN_ROOF && roof && w.face === 'west') continue; // (the billboard's piece is not shown on a plain roof: it was the clock's face, and the tower is bare)
      if (false) {
        const c = CLOCK, key = keyOf(`$${w.code}:${WALL_TEXTURE}`), zq = c.z - c.r - 1.2 - 0.12;
        if (![[-1, -1], [1, -1], [-1, 1], [1, 1], [0, 0]].some(([u, v]) => { const at = projector.project(c.x + u * c.r, c.y + v * c.r, zq); return at && Math.abs(at.x) < 1.15 && Math.abs(at.y) < 1.15; })) continue;
        if (w.sheetKey !== key) {
          w.sheetKey = key;
          const made = model(({ quad }) => quad([c.x + c.r, c.y - c.r, zq], [c.x - c.r, c.y - c.r, zq], [c.x - c.r, c.y + c.r, zq], [c.x + c.r, c.y + c.r, zq], 0x8f8f8f));
          const tris = made.length / 18, skin = new Float32Array(tris * SKIN_FLOATS);
          for (let t = 0; t < tris; t++) {
            skin[t * SKIN_FLOATS] = key;
            for (let k = 0; k < 3; k++) {
              const o = t * 18 + k * 6;
              skin[t * SKIN_FLOATS + 1 + k * 2] = (c.x + c.r - made[o]) / (2 * c.r);
              skin[t * SKIN_FLOATS + 2 + k * 2] = 1 - (made[o + 1] - (c.y - c.r)) / (2 * c.r);
            }
          }
          setSkin(made, skin);
          w.sheet = screen(made);
        }
        if (textures.resolve(key) >= 0) draw(w.sheet, 0, 0, 0);
        continue;
      }
      const remixJob = jobs.find((j) => j.kind === 'kidlisp' && j.face === w.face);
      const remix = !!remixJob;
      // ⚡ A wall nobody is looking at costs nothing: its program is not stepped and it is not drawn while all of it is out of the picture (behind the eye, or off to a side). Seen, its picture is made again ten times a second, not twenty: a billboard a hundred and sixty squares across is thousands of faces each time.
      {
        const north = w.face === 'north', tallNow = (32 * w.height) / w.width;
        const seen = [[-16, 1.5], [16, 1.5], [-16, 1.5 + tallNow], [16, 1.5 + tallNow], [0, 1.5 + tallNow / 2]].some(([u, y]) => {
          const s = north ? projector.project(u, y, SCREEN) : projector.project(-SCREEN, y, u);
          return s && Math.abs(s.x) < 1.15 && Math.abs(s.y) < 1.15;
        });
        if (!seen && !remix) continue;
      }
      // 🖼️ The wall as one picture: two triangles wearing the piece as a texture (textures.mjs `$code`), which runs it and sends it to the GPU twenty times a second. It was a square of colour for every cell of the piece, ten thousand triangles turned in JavaScript every frame, and the frame rate went with them. The picture is the middle band of the texture's square, so nothing is stretched. (While Aesel remixes it the old grid stands, split in two.)
      if (!remix) {
        const key = keyOf(`$${w.code}:${WALL_TEXTURE}`);
        if (w.sheetKey !== key) {
          w.sheetKey = key;
          const tall = (32 * w.height) / w.width, base = 1.5, d = SCREEN - 0.03, north = w.face === 'north';
          const made = model(({ quad }) => {
            if (north) quad([16, base, d], [-16, base, d], [-16, base + tall, d], [16, base + tall, d], 0xffffff);
            else quad([-d, base, -16], [-d, base, 16], [-d, base + tall, 16], [-d, base + tall, -16], 0xffffff);
          });
          const tris = made.length / 18, skin = new Float32Array(tris * SKIN_FLOATS), band = tall / 32;
          for (let t = 0; t < tris; t++) {
            skin[t * SKIN_FLOATS] = key;
            for (let k = 0; k < 3; k++) {
              const o = t * 18 + k * 6, along = north ? (16 - made[o]) / 32 : (made[o + 2] + 16) / 32, up = (made[o + 1] - base) / tall;
              skin[t * SKIN_FLOATS + 1 + k * 2] = along;
              skin[t * SKIN_FLOATS + 2 + k * 2] = 0.5 + (0.5 - up) * band;
            }
          }
          setSkin(made, skin);
          w.sheet = screen(made);
        }
        if (textures.resolve(key) >= 0) draw(w.sheet, 0, 0, 0);
      } else
      if (!w.model || now - (w.at || 0) > 40 || w.wasRemix !== remix) { // (twenty-five times a second: a KidLisp piece moves by its frames, and at eight a second it crawled)
        w.at = now;
        w.wasRemix = remix;
        const px = w.step();
        const cols = w.width, rows = w.height;
        const span = w.face === 'north' ? 32 : 32, tall = (span * rows) / cols;
        const cell = span / cols, base = 1.5;
        w.model = screen(model(({ quad }) => {
          const north = w.face === 'north';
          const glass = glassAt(eye, north ? 0 : -SCREEN, base + tall / 2, north ? SCREEN : 0,
            north ? 0 : Math.PI / 2, span, today?.horizon ?? PALETTES[paletteName].sky, w.code, zoom);
          gridRuns(px, cols, rows, glass, (i, end, j, c) => {
            const u0 = span / 2 - i * cell, u1 = span / 2 - end * cell;
            const y1 = base + tall - j * cell, y0 = y1 - cell;
            const d = SCREEN - 0.03;
            // While Aesel remixes it, the screen splits in two in space:
            // the program keeps the left half, the new source the right.
            const sq = remix ? 0.5 : 1, shift = remix ? span / 4 : 0;
            const a = u0 * sq + shift, b = u1 * sq + shift;
            if (w.face === 'north') quad([a, y0, d], [b, y0, d], [b, y1, d], [a, y1, d], c);
            else quad([-d, y0, -a], [-d, y0, -b], [-d, y1, -b], [-d, y1, -a], c);
          });
        }));
      }
      if (remix && w.model) draw(w.model, 0, 0, 0);
      const tall = (32 * w.height) / w.width;
      if (remixJob) {
        // The new source streams onto the right half of the screen itself.
        const lines = (remixJob.code || '...').split('\n').filter((l) => l.trim()).slice(-14);
        const key = JSON.stringify(lines);
        if (w.remixKey !== key) {
          w.remixKey = key;
          w.remixModel = model(({ rect: worldRect, text }) => {
            const rect = (x, y, z, ww, hh, c) => worldRect(-x - ww, y, z, ww, hh, c);
            rect(-8, -tall, 0.01, 16, tall, 0x0b0c10);
            lines.forEach((l, k) => drawSpans({ rect, text }, codeSpans(l.slice(0, 40)), 0, -0.6 - k * 1.1, 0.06, { shadow: null, step: 0.002 }));
          });
        }
        const d = SCREEN - 0.05, top = 1.5 + tall;
        if (w.face === 'north') draw(w.remixModel, -8, top, d, Math.PI);
        else draw(w.remixModel, -d, top, -8, -Math.PI / 2);
      }
      // A frame and two legs, so each screen stands in the open.
      if (!w.frame || w.frameTall !== tall) {
        w.frameTall = tall;
        const d = SCREEN, span = 32, c = 0x2a2d3a, side = 0x22252f;
        w.frame = model(({ box }) => {
          if (w.face === 'north') {
            box(0, 1.5 + tall / 2, d + 0.25, span + 0.6, tall + 0.6, 0.4, c, side, c);
            box(-span / 2 + 1, 0.75, d + 0.25, 0.4, 1.5, 0.4, c, side, c);
            box(span / 2 - 1, 0.75, d + 0.25, 0.4, 1.5, 0.4, c, side, c);
          } else {
            box(-d - 0.25, 1.5 + tall / 2, 0, 0.4, tall + 0.6, span + 0.6, c, side, c);
            box(-d - 0.25, 0.75, -span / 2 + 1, 0.4, 1.5, 0.4, c, side, c);
            box(-d - 0.25, 0.75, span / 2 - 1, 0.4, 1.5, 0.4, c, side, c);
          }
        });
      }
      draw(w.frame, 0, 0, 0);
    }
    };
    drawHud11();
    // Standing KidLisp screens: each $code prompt stands its piece on the
    // field, facing whoever asked. How fine its grid is and how often its
    // program steps follow the eye (screen-lod.mjs): the screen says what
    // it wants, the page loads that grid, and it draws from the one it has
    // until then.
    const drawHud12 = () => {
    const gaze = Math.hypot(aim.x - eye.x, aim.z - eye.z) || 1;
    const look = { x: (aim.x - eye.x) / gaze, z: (aim.z - eye.z) / gaze };
    for (const s of screens) {
      const span = SCREEN_SPAN, base = 0.4, y = s.y || 0;
      const far = Math.hypot(s.x - eye.x, y + 1.525 - eye.y, s.z - eye.z) / zoom;
      const detail = screenDetail(far, { level: qualityLevel, cols: s.cols || 0, seen: screenSeen(eye, look, s) });
      const yaw = ((s.yaw || 0) * Math.PI) / 180;
      draw(standingFrame, s.x, y, s.z, yaw);
      if (scenery) scenery.screens.push({ id: s.id, x: s.x, y, z: s.z, cols: s.cols || 0 });
      s.want = detail.hz || far < 32 ? detail.cols : 0;
      const ready = screenPrograms.get(`${s.programKey}@${detail.cols}`);
      const w = s.pressed || ready || (s.cols && screenPrograms.get(`${s.programKey}@${s.cols}`));
      s.program = w;
      if (!w) {
        if (s.model) draw(s.model, s.x, y, s.z, yaw);
        continue;
      }
      w.usedAt = now;
      const cols = w.width, rows = w.height, cell = span / cols, tall = (span * rows) / cols;
      // Keep the current grid on screen until the next tier has pixels.
      if (w.steppedAt == null || (detail.hz && now - w.steppedAt >= 1000 / detail.hz)) {
        w.steppedAt = now;
        w.step();
        w.frames = (w.frames || 0) + 1;
      }
      const glass = detail.hz ? glassAt(eye, s.x, y + base + tall / 2, s.z, yaw, span, today?.horizon ?? PALETTES[paletteName].sky, s.id, zoom) : null;
      if (!s.model || s.cols !== cols || s.drawn !== w.frames || s.glassKey !== glass?.key) {
        s.glassKey = glass?.key;
        s.cols = cols;
        s.drawn = w.frames;
        const px = w.pixels;
        s.model = gridModel(px, cols, rows, span, tall, base, glass);
      }
      draw(s.model, s.x, y, s.z, yaw);
    }
    // 🖼️ World panels (panel.mjs): a piece's pixels on a rectangle in the
    // room, drawn as a standing screen's are, on a slab. Where the aim meets
    // one its virtual mouse is laid on the face: the crosshair, come to rest
    // on the panel (and so not drawn in the middle of the picture, above).
    for (const p of panels) {
      const yaw = ((p.yaw || 0) * Math.PI) / 180;
      const pitch = ((p.pitch || 0) * Math.PI) / 180;
      const stone = stoneScreens.get(p.jukebox ? 'oskie-panel' : p.id);
      const sleeping = !!p.cover || (p.id === 'pool-panel' && poolSurface === 'stone');
      if (p.id === 'pool-panel' && !sleeping && poolSurface !== 'asks') {
        const {x,y,z} = POOL_SPEAKER;
        const scale = .078, rise = 1.8*scale;
        draw(poolGrille, x, y, z, yaw, pitch, scale);
        const cone = speakerCones[16 + Math.round(clamp(speakerPressure, -1, 1) * 16)];
        draw(cone, x, y, z, yaw, pitch, 4.6*scale, 0, false);
        const {up} = panelAxes(p);
        draw(speakerCones[16], x+rise*up[0], y+rise*up[1], z+rise*up[2], yaw, pitch, 2.45*scale);
      }
      if (stone) {
        // Give the screen being read first use of the next upload budget.
        const far = camera?.face?.id === p.id ? 0 : Math.hypot(p.x-eye.x,p.y-eye.y,p.z-eye.z) / zoom;
        textures.hint(stone.key, far);
        // A small game stone reaches each screen tier sooner than a billboard.
        // At the pads the painting follows every display tick. Across the
        // bowl a viewer needs only the same preview rate as the other games.
        if (stone.wall && !sleeping && far <= 8.5) p.previewHz = 60;
        else if (stone.cabinet || stone.wall || sleeping) p.previewHz = screenDetail(far * SCREEN_SPAN / p.w, {
          level: qualityLevel, seen: screenSeen(eye, look, p),
        }).hz;
        const mesh = sleeping ? stone.ambient : p.id==='rail-sock-hop' && stone.snow ? stone.snow : stone.mesh;
        if (mesh && textures.resolve(stone.key) >= 0) draw(mesh,0,0,0);
        // Switch before the five-centimetre inlay breaks up between pixels.
        const rows = (host.worldPixels?.far[1] || layoutHeight) * projector.stretch;
        const pixel = 2 * far * zoom / (projector.sy * Math.min(host.canvas.height,rows));
        const rim = !sleeping && stone.controlsRim ? stone.controlsRim :
          pixel*THIN > STONE_INLAY ? stone.farRim : stone.rim;
        if (rim) neon.set(draw, projector.card ? glowLight : 0, now, !!reducedMotion?.matches, volumes, eye)(rim,0,0,0); // 🌃 (and its ring of bulbs after sunset)
        if (scenery) scenery.panels.push({id:p.id,x:p.x,y:p.y,z:p.z,cols:p.cols});
      } else if (!p.texturedFace) {
        let kept = panelModels.get(p.id);
        if (!kept) panelModels.set(p.id, (kept = { frame: -1 }));
        const glass = p.label || p.id === 'car-pad'
          ? glassAt(eye, p.x, p.y, p.z, yaw, p.w, today?.horizon ?? PALETTES[paletteName].sky, p.id, zoom) : null;
        const distance = Math.hypot(p.x - eye.x, p.y - eye.y, p.z - eye.z) / zoom;
        const tier = screenDetail(distance * SCREEN_SPAN / p.w, { level: qualityLevel, cols: kept.tier });
        kept.tier = tier.cols;
        const cols = p.cursor || (p.crisp && tier.cols >= 128) ? p.cols : Math.min(p.cols, tier.cols);
        if (kept.frame !== p.frame || kept.glassKey !== glass?.key || kept.cols !== cols) {
          kept.glassKey = glass?.key;
          kept.frame = p.frame;
          const rows = Math.max(1, Math.round(cols * p.rows / p.cols));
          if (cols !== p.cols) {
            if (kept.cols !== cols) kept.pixels = new Uint8ClampedArray(cols * rows * 4);
            carryPixels(p.pixels, p.cols, p.rows, kept.pixels, cols, rows);
          }
          kept.cols = cols;
          kept.face = gridModel(cols === p.cols ? p.pixels : kept.pixels, cols, rows, p.w, p.h, -p.h / 2, glass);
        }
        kept.slab ||= model(({ box }) => box(0, 0, 0.004 + p.deep / 2, p.w + 0.06, p.h + 0.06, p.deep, 0x2a2d3a, 0x22252f, 0x2a2d3a));
        draw(kept.slab, p.x, p.y, p.z, yaw, pitch);
        draw(kept.face, p.x, p.y, p.z, yaw, pitch);
        if (scenery) scenery.panels.push({ id: p.id, x: p.x, y: p.y, z: p.z, cols: kept.cols });
      }
      if (p.texturedFace || !p.cursor || pointerSource === 'touch' ||
          (stone?.wall && (!readingPaint || pointerSource!=='mouse' || p.aim || !document.pointerLockElement)) ||
          (stone?.cabinet && camera?.face?.id===p.id)) continue;
      if (sleeping || (p.id === 'pool-panel' && poolSurface === 'visualizer')) continue;
      if ((p.id === 'oskie-panel' || stone?.cabinet) && (!p.contains(p.cursor.x,p.cursor.y) ||
        (!p.cursor.down && p.cursor.x === p.cols/2 && p.cursor.y === p.rows/2))) continue;
      // The mouse: AC's one software cursor (lib/cursor-shape.mjs, the same mark a pad's stick moves on the prompt's paper), laid on the panel's own pixels a hair proud of the face: a soft dab of light, and over it a dot and four arms on their shadow; closed up and yellow while pressed.
      const cell = p.w / p.cols, row = p.h / p.rows, mx = Math.floor(p.cursor.x), my = Math.floor(p.cursor.y);
      // (Nothing here is see-through, so the glow is mixed into the panel's own pixels under it: lib/cursor-shape.mjs cursorOver. One face a pixel, a hair proud of the glass.)
      const lit = cursorOver((dx, dy) => {
        const px = mx + dx, py = my + dy;
        if (px < 0 || py < 0 || px >= p.cols || py >= p.rows) return null;
        const k = (py * p.cols + px) * 4;
        return [p.pixels[k], p.pixels[k + 1], p.pixels[k + 2]];
      }, !!p.cursor.down, pointerSource === 'mouse');
      projector.draw(model(({ quad }) => {
        for (const [key, [r, g, b]] of lit) {
          const [dx, dy] = key.split(',').map(Number), z = -0.003;
          const x = p.w / 2 - (mx + dx + 0.5) * cell, y = p.h / 2 - (my + dy + 0.5) * row;
          quad([x + cell / 2, y - row / 2, z], [x - cell / 2, y - row / 2, z], [x - cell / 2, y + row / 2, z], [x + cell / 2, y + row / 2, z], (Math.round(r) << 16) | (Math.round(g) << 8) | Math.round(b));
        }
      }), p.x, p.y, p.z, yaw, pitch);
    }
    if (deckReceiver) {
      const index=deckIndex(deckReceiver);
      deckSurface.present({clear:sky},DECK_MIRROR_LAYER+index);
      reflectionRows(deckReceiver,deckView,deckRows);
      deckStamps[index]=now;deckAt=now;deckTriangles=deckSurface.scene.triangleCount;
      deckReceiver=null;
    }
    bankReady = false;
    if (bankDrawing) {
      bankDrawing=false;
      // ⏱️ (The bank's reflection is traced a few milliseconds a frame, BANK_BUDGET, and sent to the card only when a whole pass is done: bank-reflection.mjs.)
      const bank = bankReflection.render(projector, backend === 'canvas2d', BANK_BUDGET);
      if (bank.fresh) host.texture(BANK_LAYER, bank);
      // A trace can span frames. Canvas has no texture until the first pass finishes.
      bankReady = !!bank.shown;
    }
    if (mirrorDrawing) {
      mirrorDrawing = false;
      mirrorSurface.present({ clear: sky, lens: { sx: 1, sy: 1, wide: 1, lens: 0, aa: 1, over: 1, fovea: 0 } });
      mirrorAt = now;
      mirrorReady = true;
    }
    if (glassDrawing) {
      glassDrawing = false;
      const lens = { sx: 1, sy: 1, wide: 1, lens: 0, aa: 1, over: 1, fovea: 0 };
      let metal;
      if (tileView && waterSheet && incomingWave(course.wash).age >= 4) {
        // Composite the same surface after the swimmers in each view. The
        // retained pool fits inside the glass, but the incoming wave can cross it.
        const reflected = course.surge || course.wash.age < FULL_AT
          ? beyondGlass(waterSheet, glassSide, 0, 0, 0, 0, 0, 1, 0, true) : waterSheet;
        if (reflected) {
          mirrorView.resident = tileResident;
          mirrorView.poolSheet = reflected;
          try {
            mirrorView.draw(reflected);
            if (washFire) {
              const fire=beyondGlass(washFire.mesh,glassSide,0,0,0,0,0,1,0,true);
              if (fire) mirrorView.draw(fire);
            }
          } finally { mirrorView.resident = null; }
        }
        lens.sx = -mirrorView.sx;
        lens.sy = mirrorView.sy;
        metal = shineOf(lamp, !lamp ? .8 : lamp === sunNow ? 1 : .5, -1, mirrorView, true);
        const { x, y, z } = mirrorView.eye;
        metal.seaEye = [x,y,z];
        metal.zenith = today ? rgb(today.zenith) : sky.slice(0, 3);
      }
      mirrorSurface.present({ tiles: tileView, clear: sky, lens, metal, softLayers });
      if (tileView) tileSample = glassFrame;
      glassShown = now;
    }
    if (modeBox) {
      const icon=model(({rect})=>{
        const screenRect=(x,y,z,w,h,color)=>rect(-x-w,y,z,w,h,color);
        drawIdentityIcon(screenRect,modeIcon,modeBox.x-W/2+hud.unit,H/2-modeBox.y-hud.unit,hud.unit);
      });
      projector.overlay(icon,W,H);
    }
    if (encounterPanels.length || lockedHead || bracketInk) {
      const u = hud.unit;
      const blocked = [...hudPack.taken, ...markerObstacles, ...nameBounds];
      if (clockInk) blocked.push(clockInk);
      if (screenFrame) blocked.push(screenFrame);
      const claim = (id, at) => {
        if (at) blocked.push(hudPack.claim(id, at));
        return at;
      };
      let panelY = hud.safeY;
      const panel = (id, w, h) => {
        const at = claim(id, placeMarker(W, H, { x: Math.round((W-w)/2), y: panelY, w, h },
          blocked, 2*u, hud));
        if (at) panelY = at.y + at.h + 2*u;
        return at;
      };
      for (const paint of encounterPanels) paint(panel);
      if (bracketInk) {
        // A close target can cover much of the screen. Omit bracket strokes crossing fixed HUD ink.
        const visible = [];
        for (let i=0; i<bracketInk.length; i+=18) {
          const l = W/2 - Math.max(bracketInk[i], bracketInk[i+6], bracketInk[i+12]);
          const r = W/2 - Math.min(bracketInk[i], bracketInk[i+6], bracketInk[i+12]);
          const t = H/2 - Math.max(bracketInk[i+1], bracketInk[i+7], bracketInk[i+13]);
          const b = H/2 - Math.min(bracketInk[i+1], bracketInk[i+7], bracketInk[i+13]);
          if (!blocked.some(q => l<q.x+q.w && r>q.x && t<q.y+q.h && b>q.y)) {
            for (let j=i; j<i+18; j++) visible.push(bracketInk[j]);
          }
        }
        projector.overlay(visible, W, H);
        claim('target-bracket', lockedBracket);
      }
      if (lockedHead && !bare && !xr && !radial && wristIn < .3 && !replaying) {
        const {code, hp, max} = lockedHead;
        const hpText = hp + '/' + max, label = [lockedHead.name?.toLowerCase(), code && '$' + code].filter(Boolean).join(' ');
        const h = (label ? 20 : 10)*u;
        const spot = projector.project(lockedHead.x, lockedHead.y, lockedHead.z);
        const anchor = lockedBracket || (spot && { x:clamp((1+spot.x)*W/2,0,W), y:clamp((1-spot.y)*H/2,0,H), w:0, h:0 });
        const slot = (w,h) => anchor && placeMarker(W,H,{
          x:Math.round(anchor.x+anchor.w/2-w/2), y:Math.ceil(anchor.y+anchor.h+3*u), w,h
        },blocked,2*u,hud);
        const full = slot((Math.max(smallWidth(label), smallWidth(hpText)+20)+4)*u, h);
        const narrow = !full && slot((Math.max(smallWidth(label),smallWidth(hpText))+4)*u, h);
        const oneLine = [label,hpText].filter(Boolean).join(' ');
        const at = claim('target-health', full || narrow || slot((smallWidth(oneLine)+4)*u,10*u));
        if (at) {
          const x = at.x-W/2+2*u, top=H/2-at.y-u, base=top-(label?10*u:0);
          const health = model(({rect:raw,small}) => {
            const rect=flip(raw);
            if (!full && !narrow) {
              shadowed(small,oneLine,x+smallWidth(oneLine)*u/2,top,u,PAPER);
              return;
            }
            if (label) shadowed(small,label,x+smallWidth(label)*u/2,top,u,0xffb4b9);
            if (full) {
              rect(x,base-6*u,.000002,16*u,4*u,INK);
              rect(x+u,base-5*u,0,Math.round(14*clamp(hp/Math.max(max,1),0,1))*u,2*u,0x86e39d);
            }
            shadowed(small,hpText,x+((full?19:0)+smallWidth(hpText)/2)*u,base,u,PAPER);
          });
          meshPlate('target-health', health);
          projector.overlay(health, W, H);
        }
      }
    }
    if (markers.length || drawWorldNames || drawObjectLabels) {
      const blocked = [...hudPack.taken, ...markerObstacles, ...(screenFrame ? [screenFrame] : [])];
      if (clockInk) blocked.push(clockInk);
      for (const { id, mesh } of markers) {
        const rect = hudBounds(mesh, W, H);
        const at = placeMarker(W, H, rect, blocked, hud.unit, hud);
        if (!at) continue;
        for (let i = 0; i < mesh.length; i += 6) { mesh[i] -= at.x - rect.x; mesh[i + 1] -= at.y - rect.y; }
        const worldOnly = projector.worldOnly;
        if (id === 'own-speech') {
          projector.worldOnly = false;
          speechPlaced = true;
        }
        projector.overlay(mesh, W, H);
        projector.worldOnly = worldOnly;
        blocked.push(at);
        nameBounds.push({ id, ...at });
        textPlate(id, at);
      }
      drawObjectLabels?.(blocked);
      drawWorldNames?.(blocked);
    }
    if ((mirrorHint || guestHint) && !bare && !blueprint && !replaying) {
      const u = hud.unit, bottom = -H / 2 + hud.safeY;
      const key = [mirrorHint?.action ?? guestHint, padLayout, u, W, hud.safeX, bottom, mirrorHold].join('/');
      if (guestHintMesh?.key !== key) {
        guestHintMesh = { key, mesh: model(({ rect, small, text }) => {
          const pen = { rect: flip(rect), text, small };
          if (mirrorHint) drawMirrorHint(pen, mirrorHint, W, bottom + 15 * u, hud, mirrorHold);
          else drawSpans(pen, hintSpans(guestHint, 0xffdf45), 0, bottom + 28 * u, u, { tiny: true, shadow: INK });
        }) };
      }
      hudOverlay(mirrorHint ? 'mirror-view' : 'guest-view', guestHintMesh.mesh, W, H, false, { avoid: nameBounds });
    }
    const hostSeat = liveCamera && !xr && !replaying && roomKey === STAGE ? speaker : -1;
    const markAlpha = streamMark(hostSeat, hostSeat >= 0 ? players[hostSeat] : null, frameAt ?? now);
    if (markAlpha >= 1/16) {
      const u = Math.min(Math.max(1, Math.round(W / 125)), W / 32, H / 40);
      const left = -Math.round(joinBrand.w * u / 2), top = Math.floor(.36 * H);
      const mark = model(({ rect }) => {
        const paint = flip(rect);
        for (const p of joinBrand.pixels) {
          const x = left + p.x*u, y = top - (1+p.y)*u;
          paint(x+u, y-u, .000002, u, u, INK);
          paint(x, y, 0, u, u, parseInt(p.color.slice(1), 16));
        }
      });
      const worldOnly = projector.worldOnly;
      projector.worldOnly = false;
      const slot = placeInk('stream-mark', mark, { avoid: nameBounds });
      if (slot) projector.overlay(slot.mesh, W, H, false, markAlpha);
      projector.worldOnly = worldOnly;
    }
    // Controls yield to the current frame's target, names, interaction panels and HUD.
    showTargetNav = canCycleTargets && lockedOn && !docked && !bare && !radial && !xr && !prompt?.open &&
      !replaying && wristIn < .3 && (input !== 'touch' || pointerSource === 'mouse');
    };
    drawHud12();
    const drawHud13 = () => {
    if (!guestLogin && (cornerHint || targetHintMesh?.length || showTargetNav)) {
      const blocked = [...markerObstacles, ...nameBounds];
      if (screenFrame) blocked.push(screenFrame);
      if (clockInk) blocked.push(clockInk);
      function placeHint(id, mesh, opacity = 1) {
        const avoid = id === 'controls' ? blocked.concat(controlClearance()) : blocked;
        const slot = placeInk(id, mesh, { avoid });
        if (!slot) return null;
        labelOverlay(slot.mesh, W, H, opacity);
        if (stats && !(warpLabel && id === 'target-hint')) textPlate(id, slot.at);
        return slot;
      }
      if (targetHintMesh?.length) placeHint(paintOffer ? 'no-paint-hint' : duelOffer ? held.context?.rocketFight ? 'rocket-hint' : 'saber-hint' : serveOffer ? 'serve-hint' : obbyOffer ? 'obby-hint' : flowerOffer ? 'flower-hint' : headsOffer ? 'heads-hint' : doorOffer ? held.context.door.stone + '-hint' : 'target-hint', targetHintMesh, hintOpacity);
      if (showTargetNav) {
        const {unit} = hud, pad = input === 'pad';
        const prev = pad ? '[D<]' : '{[}', next = pad ? '[D>]' : '{]}';
        for (const suffix of [' target', '']) {
          const spans = hintSpans(`${prev} prev${suffix}   ${next} next${suffix}`, PAPER);
          const mesh = model(({rect,text}) => {
            drawSpans({rect:flip(rect),text}, spans, 0, -H / 2 + hud.safeY + 11 * unit, unit, {shadow: INK});
          });
          if (placeHint('target-navigation', mesh)) break;
        }
      }
      if (cornerHint) {
        const slot = placeHint('controls', cornerHint.mesh);
        if (!slot) mouseLookRect = null;
        else if (mouseLookRect) {
          mouseLookRect.x += slot.dx;
          mouseLookRect.y += slot.dy;
        }
      }
    }
    previousRegions = hudPack.taken;
    if (!daylight && debugPlates?.length) {
      const panels = model(({ rect }) => {
        for (const { id, x, y, w, h } of debugPlates)
          rect(W / 2 - x - w, H / 2 - y - h, 0.09, w, h, blendInk(plateBase, plateInk[id] ?? 0xb7d7ff, .34));
      });
      projector.overlay(panels, W, H, true, .25);
    }
    if (!blueprint && waterMotion.particles.length)
      draw(model(mesh=>waterMotion.paint(mesh,projector)),0,0,0,0,0,1,0,false);
    // Light falling through the climbers and onto the pool floor.
    for (const [mesh,x,y,z,angle,pitch=0,roll=0] of obbyLights) draw(mesh,x,y,z,angle,pitch,1,roll,false);
    obbyLights.length=0;
    // Composite the translucent sheet over the court, its paint and swimmers.
    if (waterSheet) {
      projector.poolSheet = waterSheet;
      if (rcDrawing) rcCamera.poolSheet=waterSheet;
      draw(waterSheet,0,0,0,0,0,1,0,false);
      if (washFire) {
        draw(washFire.mesh,0,0,0,0,0,1,0,false);
        if (volumes) for (const [a,b,r] of washFire.lights)
          volumes.line(a,b,r,[1,.26,.035],.37);
      }
    }
    if (ship && !blueprint && !xr?.mixed) {
      const reflected=[];
      if (focusedBowl) reflected.push({x:0,z:0,y:0,width:.36,height:12,ink:0xd4f6ff});
      if (race) for (const c of race.cars)
        reflected.push({x:c.x,z:c.z,y:c.y+.12,width:.96,height:.39,ink:RC_COLORS[c.id][1]});
      for (const p of players) if (p?.alive && p.y>1 && Math.hypot(p.x,p.z)<WALK.railAt) {
        reflected.push({x:p.x,z:p.z,y:p.y-1.48,width:.45,height:1.26,ink:seatColor(p.seat)});
        reflected.push({x:p.x,z:p.z,y:p.y-.21,width:.34,height:.42,ink:0xfbe6c9});
      }
      const panes=glassPanels(model,eye,course.up,lamp,sky,today ? rgb(today.zenith) : sky,reflected,cuts);
      const {thin,resident}=projector;
      projector.thin=projector.resident=null;
      try { draw(panes,0,0,0,0,0,1,0,false); }
      finally { projector.thin=thin; projector.resident=resident; }
    }
    if (rcDrawing) {
      rcDrawing=false;
      rcSurface.present({lens:rcLens,clear:sky,roofLayer,softLayers},replayLayer);
      rcFeed++;
    }
    if (remoteVisible && !bare && !radial && !prompt?.open && !wristIn && !deckIn) {
      if (!chase && rcSurface && host.scene.triangleCount+512<host.scene.maxTriangles) {
        const {quad,face}=remoteFace(race,W,H,projector.card ? projector.stretch : 1,now,!!reducedMotion?.matches,input==='touch');
        const {under,hudRuns}=projector;
        projector.under=0;
        projector.hudRuns=null;
        projector.overlay(face,W,H);
        projector.under=under;
        projector.hudRuns=hudRuns;
        replayQuad(quad,replayLayer,rcSurface.flipY);
        for (const p of quad) projector.includeScreenPoint(p.x,p.y);
      }
      if (race.focus<.12 || chase)
        projector.overlay(rcHud(race,W,H,input,hud.unit,id=>{
          const m=members.find(member=>member.seat===id);
          return m?.handle ? '@'+m.handle.slice(0,14) : 'P'+(id+1);
        },hudPack),W,H);
    }
    // 🔮 Raxball's glass over the bowl, laid over the court and whoever is under it.
    // Only the court goes to the stadium camera. Reuse this frame's rolled
    // mesh, including its painting, without advancing the ball a second time.
    const programme = domeDisplay.show(raxball,soccer,shot=>{
      if (!domeSurface) {
        domeSurface=host.replayTarget();
        domeCamera=new Projector(domeSurface.scene);
        domeCamera.textures=key=>textures.resolve(key);
      }
      domeSurface.scene.beginFrame();
      const lens=domeCamera.replayCamera(shot,2.5,1,backend!=='canvas2d');
      lens.aa=1;
      lens.ring=[0,1,1,1];
      domeCamera.halvings=0;
      const take=(...args)=>domeCamera.draw(...args);
      if (matchBallMesh) {
        const {x,y,z}=balls[0];
        domeCamera.ringed='ball';
        take(matchBallMesh,x,y,z);
        domeCamera.ringed=false;
      }
      take(kickoffCircle());
      drawCovers(take,soccer,raxball);
      for (const i of soccer.players || []) {
        const p=i===seat && me ? me : players[i];
        if (!ballEffects.raxballRival(p)) continue;
        const member=members.find(m=>m.seat===i);
        tapeBody(take,p,i,now,fighterFor(i,member),'stadium',null,hairStyle(member?.handle));
      }
      if (tileWall) take(tileWall);
      domeCamera.replaySky(roomSky);
      if (waterSheet) {
        domeCamera.poolSheet=waterSheet;
        take(waterSheet);
      }
      const metal=filmLight(domeCamera);
      metal.shift=[0,0];
      metal.seaEye=[shot.eye.x,shot.eye.y,shot.eye.z];
      domeSurface.present({lens,lights,metal,clear:sky,roofLayer,flagstoneLayer,softLayers},DECK_MIRROR_LAYER);
      return !!domeSurface.flipY;
    },backend==='canvas2d' || slowDevice ? 10 : 20);
    const dome = raxball && ballEffects.domeMesh(raxball,programme,projector.eye);
    if (dome) draw(dome,0,0,0,0,0,1,0,false);
    const runoff = dome && ballEffects.wetDome(raxball,course.wash,projector.eye);
    if (runoff) draw(runoff,0,0,0,0,0,1,0,false);
    // Lay the translucent offshore plumes over the sky and sea, behind nearby spray.
    if (ship && orbit < 1 && !xr?.mixed && !blueprint)
      drawWaterFire(draw,course,windSeconds,clamp((sunNow?.y ?? 1)*3+.22,0,1),eye);
    // 🌫️ The smoke, after all the world and the far puffs first: each is laid over what is already there (lens-host.mjs).
    if (smokeShown.length) {
      filmActors = filmSample?.actors;
      drawClouds(projector,smokeShown,draw);
      filmActors = null;
      smokeShown.length = 0;
    }
    if (visor.spots.length) {
      const flecks=model(pen=>visor.draw(pen,Math.min(W,H),reducedMotion?.matches));
      projector.overlay(flecks,W,H,true,.72*Math.min(1,(1850-now+visor.last)/450));
    }
    if (lostLens && !xr) lostPicture(W,H,now);
    else if (lensMark) {
      const age = Math.max(0,(now-lensMark.born)/lensLife);
      const spots = model(pen => lensSpots(pen,lensMark.normal,Math.min(W,H),age,lensMark.ink));
      projector.overlay(spots,W,H,true,.76*Math.min(1,2*(1-age)));
    }
    // 🌧️ Rain and snow, half-clear, over all the world and its smoke.
    projector.resident = null; // 🧱 (from here on what is drawn must come after the world: the veiled, the bubble's skin, the shadows' solids)
    for (const m of veiled) draw(m, 0, 0, 0);
    veiled.length = 0;
    // 🫧 The bubble's skin, from inside the planet: after all the world, so what lies beyond shows through it (lens-host.mjs).
    if (under && projector.card && skyline && !ledges && orbit < 0.6 && !approachOnly) {
      const from = host.scene.triangleCount;
      projector.halvings = 13;
      projector.draw(towerParts().dome, skyline.dx, skyline.dy, skyline.dz);
      projector.halvings = 0;
      for (let v = host.scene.vertices, i = from * 18 + 3, end = host.scene.triangleCount * 18; i < end; i += 6) v[i] += 2;
    }
    // Keep the lower caption as a fallback when the spoken word can't fit overhead.
    if (episodeHud && !xr && (episodeHud.release || !Number.isInteger(episodeHud.said) ||
        (!speechPlaced && activeSpeechWord(chat?.vox)))) {
      const key = JSON.stringify([W,H,episodeHud]);
      if (episodePlate?.key !== key) {
        const mesh = model(({rect}) => episodeInk(W,H,episodeHud,(x,y,w,h,color) =>
          rect(W/2-x-w,H/2-y-h,0,w,h,color)));
        episodePlate = {key,mesh};
      }
      const worldOnly = projector.worldOnly;
      projector.worldOnly = false;
      hudOverlay('episode', episodePlate.mesh, W, H, false, { avoid: nameBounds });
      projector.worldOnly = worldOnly;
    }
    // Last HUD label, before the stencil volumes. Appending it after them
    // makes both GPU backends treat the volumes as opaque world geometry.
    if (now < densityUntil && !xr && !episodeCamera) {
      if (densityUntil === Infinity) densityUntil = now + 1200;
      const value = Number((grid?.pixel ?? pixelScale).toFixed(2)) + 'x';
      const label = W >= smallWidth('Density ' + value) + 10 ? 'Density ' : '';
      const width = smallWidth(label + value) + 10;
      const unit = Math.min(Math.max(1, Math.round(2 / pixelScale)), W / width, H / 18);
      const w = width * unit, h = 15 * unit;
      const left = Math.round((W - w) / 2) - W / 2;
      const top = H / 2 - Math.round(Math.min(hud.safeY, H - h));
      const m = model(({ rect, small }) => {
        // The clock and stats use depth zero. Cover their ink as well.
        rect(-left - w, top - h, -.000006, w, h, 0x120e1b);
        const y = top - 4 * unit, z = -.000008;
        if (label) small(label, left + (5 + smallWidth(label) / 2) * unit, y, z, unit, PAPER);
        small(value, left + w - (5 + smallWidth(value) / 2) * unit, y, z, unit, 0xffabe8);
      });
      hudOverlay('density', m, W, H, false, { avoid: [...nameBounds, ...markerObstacles] });
    }
    if (scanning) drawScanMarks();
    if (bursts.length && !bare && !xr && !scanning && !replaying && !fallingNow &&
        !daylight && !prompt?.open && !chat?.open && !wristOpen && !radial && !deckIn) {
      const hit=rocketHighlight(bursts,seat,projector,W,H,hud,!!reducedMotion?.matches);
      if (hit?.mark?.length) projector.overlay(hit.mark,W,H);
      if (hit) hudOverlay('rocket-hit',hit.label,W,H,false,{avoid:[...nameBounds,...markerObstacles]});
    }
    const pointers = (!replaying && objective?.pointers) || (raxball && objective?.name === 'RAX BALL' ? raxball :
      me?.alive && !replaying && !fallingNow && combatGuide(me,seat,hatchesOpen,items,heads,gunEquipped,flowerParts,duel,players,availableBay));
    if (pointers && !bare && !xr && !scanning &&
        !daylight && !prompt?.open && !chat?.open && !wristOpen && !radial && !deckIn) {
      const {mesh,spots} = ballEffects.matchPointers(pointers,projector,players,seat,W,H,hud,hudPack,
        [...nameBounds,...markerObstacles,...hudParts]);
      if (mesh.length) projector.overlay(mesh,W,H);
      if (inspectHud || stats) hudParts.push(...spots);
    }
    if (handleMesh) projector.overlay(handleMesh,W,H);
    // 🌑 The shadow volumes go last in the stream; the host counts them in
    // its stencil and shades what lies inside (scene3d-webgpu.mjs).
    shadow = null;
    if (casting && (rimCasts || casters.length || ballCasters.length || actorCasters.length || playerCasters.length)) {
      const first = host.scene.triangleCount;
      // What the shadows may take of the frame: a share of it, so they cost no more than a few milliseconds to work out.
      const most = Math.min(first + Math.round(SHADOW_MOST * worldScale * worldScale), host.scene.maxTriangles - 64);
      const light = { x: -lamp.x, y: -lamp.y, z: -lamp.z };
      let n = 0;
      for (let i = 0; i < casters.length && n < castFar.length; i += 6) {
        const x = casters[i + 1], y = casters[i + 2], z = casters[i + 3], yaw = casters[i + 4], scale = casters[i + 5];
        const cy = Math.cos(yaw), sy = Math.sin(yaw);
        for (const b of boxesOf(casters[i])) {
          if (n >= castFar.length) break;
          // Not the floor's dots and marks, nothing underground, nothing far overhead or far off.
          if (b.h * scale < 0.06 || Math.max(b.w, b.d) * scale < 0.06) continue;
          const top = (b.y + b.h / 2) * scale + y, foot = (b.y - b.h / 2) * scale + y;
          if (top < 0.05 || foot > eye.y + 40) continue;
          const wx = (b.x * cy + b.z * sy) * scale + x, wz = (-b.x * sy + b.z * cy) * scale + z, far = Math.hypot(wx - eye.x, wz - eye.z);
          if (far > shadowReach * zoom + Math.max(b.w, b.d) * scale) continue;
          castFar[n] = far / zoom; castFrom[n] = i; castBox[n] = b; castTop[n] = top; castOrder[n] = n; n++;
        }
      }
      // 🌑 Each box's solid is drawn by itself, the nearest the eye first
      // (one out of the picture costs nothing: project.mjs `unseen`). When
      // the frame can hold no more the far ones go without: a solid cut
      // short would shade wrongly, so each is there whole or not at all.
      // (Its edges are halved by the same rule as what it falls on: a
      // coarser one left lit patches inside a shadow.)
      castOrder.length = n;
      castOrder.sort((p, q) => castFar[p] - castFar[q]);
      projector.overflow = false;
      projector.horizon = Infinity; // (a solid is counted where it lies behind what is seen: its faces over the horizon are part of the count)
      projector.thin = null; // 🪡 (a solid's faces are counted in and out, pixel by pixel: one widened would count wrong)
      const lightYaw = Math.atan2(lamp.x, lamp.z), lightPitch = Math.acos(Math.min(1, lamp.y));
      // 🌑 The bowl's rim first (rimBox, above): the side of the ring toward the light, each box's solid run far enough to cross the bowl. All of it or none: a ring with boxes missing would notch the shade's edge.
      if (rimCasts) {
        const before = host.scene.triangleCount, flat = Math.hypot(light.x, light.z);
        const far = Math.min(reach(RIM_TOP, light), (2 * WALK.outer + 4) / Math.max(0.2, flat));
        for (let k = 0; k < RIM_SIDES; k++) {
          const a = (k + 0.5) * 2 * Math.PI / RIM_SIDES;
          if (flat > 0.05 && (Math.sin(a) * light.x + Math.cos(a) * light.z) / flat > 0.15) continue; // (the far side's shade falls under its own walkway)
          projector.draw(volumeFloats.subarray(0, shadowVolume(volumeFloats, 0, rimBox, 0, 0, 0, a, 1, light, 0.02, far)));
          if (projector.overflow || host.scene.triangleCount > most) { host.scene.triangleCount = before; projector.overflow = false; break; }
        }
      }
      for (let i = 0; i < ballCasters.length; i += 3) {
        const before = host.scene.triangleCount;
        projector.draw(ballVolume, ballCasters[i], ballCasters[i+1], ballCasters[i+2], lightYaw, lightPitch);
        if (projector.overflow || host.scene.triangleCount > most) {
          host.scene.triangleCount = before;
          break;
        }
      }
      // Submit a complete player at a time, nearest first. A partial
      // volume would leave the stencil open across the rest of the scene.
      playerCasters.sort((a, b) => a.distance - b.distance);
      for (const {distance, parts, film} of playerCasters) {
        const before = host.scene.triangleCount;
        const volume = playerShadow.volume(parts, light, Math.min(0.02, 0.003 + distance * 0.0007));
        if (film && volume.length) film.shadow={mesh:volume.slice(),shade};
        if (volume.length) projector.draw(volume);
        if (projector.overflow || host.scene.triangleCount > most) {
          host.scene.triangleCount = before;
          projector.overflow = false;
          break;
        }
      }
      for (const actor of actorCasters) {
        const { box, x, y, z, yaw, pitch, scale, roll } = actor;
        const before = host.scene.triangleCount;
        const end = shadowVolume(volumeFloats, 0, box, x, y, z, yaw, scale, light, 0.02, 30, pitch, roll);
        projector.draw(volumeFloats.subarray(0, end));
        if (projector.overflow || host.scene.triangleCount > most) {
          host.scene.triangleCount = before;
          projector.overflow = false;
          break;
        }
      }
      let spilt = 0;
      castFrame++;
      for (const k of castOrder) {
        const i = castFrom[k], before = host.scene.triangleCount;
        // (Each box's shadow is a low slab on the ground it stands on: shadow.mjs groundShadow. `?volumes` draws the long solids instead, to compare.)
        // A single ground plane misses the gallery floors and the raised market.
        const end = SOLIDS || yard
          ? shadowVolume(volumeFloats, 0, castBox[k], casters[i + 1], casters[i + 2], casters[i + 3], casters[i + 4], casters[i + 5], light, 0.02, reach(castTop[k], light))
          : groundShadow(volumeFloats, 0, castBox[k], casters[i + 1], casters[i + 2], casters[i + 3], casters[i + 4], casters[i + 5], light, casters[i + 2], reach(castTop[k], light));
        if (!end) continue;
        projector.draw(volumeFloats.subarray(0, end), 0, 0, 0);
        if (projector.overflow || host.scene.triangleCount > most) {
          // (One that does not fit is taken back, and with it everything
          // farther: the shadows' reach is drawn in to just short of it.)
          host.scene.triangleCount = before;
          shadowReach = Math.max(6, castFar[k] * 0.9);
          spilt++;
          projector.overflow = false;
          break;
        }
      }
      castBox.length = 0;
      const count = host.scene.triangleCount - first;
      // 🌑 How far from the eye a thing still casts is one distance, moved
      // with care so no shadow blinks: drawn in at once when they do not fit
      // or the drawing runs long (at most twice a second), let out again a
      // couple of metres a second and only while there is plenty to spare.
      if (cost > 12 && castFrame - reachCut > 30) { shadowReach = Math.max(6, shadowReach * 0.85); reachCut = castFrame; }
      else if (!spilt && cost < 8 && count < SHADOW_MOST * 0.55 && castFrame - reachCut > 120) shadowReach = Math.min(SHADOW_SIGHT, shadowReach + 0.03);
      if (spilt) reachCut = castFrame;
      if (count > 0) shadow = { first, count, shade };
    }
    casting = false;
    if (ship || blackout || visibleMetal || roofLayer >= 0 || flagstoneLayer >= 0 || LIT) {
      metalNow ||= shineOf(lamp, !lamp ? .8 : lamp === sunNow ? 1 : .5);
      if (ship || blackout) metalNow.seaEye=[eye.x,eye.y,eye.z];
      metalNow.zenith = today ? rgb(today.zenith) : sky.slice(0, 3);
    }
    // 🌊 In first person the cups are either side of the eye: the air at the left and right of the view is pushed by each ear.
    if ((me?.phones || ears?.debug) && !third && orbit <= 0 && !xr) for (const [x, push] of [[-1.02, earsEased.left], [1.02, earsEased.right]]) if (push > .03) warbleSeen.unshift([x, -.1, 1.15, push]);
    // Use the wrist speaker's displacement field for each voiced syllable.
    if (!xr && !reducedMotion?.matches) for (const p of players) {
      if (!p?.mouth || !p.episodeRole) continue;
      const dir = direction(p.yaw, p.pitch), amp = Math.min(1, p.mouth / 4);
      const at = projector.project(p.x + .17*dir.x, p.y-.10, p.z + .17*dir.z, .08);
      if (at && Math.abs(at.x)<1.55 && Math.abs(at.y)<1.55)
        warbleSeen.push([at.x, at.y, Math.min(.9,.68/Math.max(.35,at.depth)), amp*Math.min(1,3/at.depth)]);
    }
    // 🌊 The radio blaring from the watch warbles the air about the wrist, as headphones do about the head.
    if (blareEased.level > .03 && !xr) {
      const w = wristDrawn || wristSeen, at = w && Number.isFinite(w.x) ? projector.project(w.x, w.y, w.z, 0.05) : null;
      if (at && Math.abs(at.x) < 1.6 && Math.abs(at.y) < 1.6) warbleSeen.unshift([at.x, at.y, -Math.min(1, .45 / Math.max(at.depth, .1)), blareEased.level]); // (reach below zero: solid, the watch's screen warbles too: lens-host.mjs)
    }
    // 💓 The heart warbles the air from the chest, a little (2026-12-05, @jeffrey: "can my heartbeat displace the world with sound a bit from my chest too?"): lub on the beat, a softer dub after it, more as the pulse climbs (gait.mjs vitals).
    const heart = me?.alive && !xr ? rigs.get(seat) : null;
    if (heart?.bpm) {
      const ph = heart.heartPhase || 0, effort = Math.min(1, Math.max(0, (heart.bpm - 68) / 65));
      const thump = pulse ? Math.abs(pulse[0]) : (Math.exp(-ph * 22) + (ph > .17 ? .6 * Math.exp(-(ph - .17) * 22) : 0)) * (.22 + .5 * effort);
      if (lensNow && !lensNow.still) lensNow.floaterPulse = Math.min(1, thump + .30*effort);
      if (thump > .03) {
        if (inPlay && !third && !idleCamera && !replaying && seat >= 0) {
          warbleSeen.push(chestPulse(projector.sy, thump));
        } else {
          const a = (me.yaw || 0) * Math.PI / 180;
          const at = projector.project(me.x + Math.sin(a) * .22, me.y - .42, me.z + Math.cos(a) * .22, .05);
          if (at && Math.abs(at.x) < 1.6 && at.y > -2.6 && at.y < 1.6) {
            const y = Math.max(at.y, -1.9);
            const safe = (Math.hypot(at.x,y)-.32)/Math.max(Math.abs(projector.sx),Math.abs(projector.sy));
            if (safe > 0) warbleSeen.push([at.x,y,Math.min(safe,1.1,.5/Math.max(at.depth,.1)),thump]);
          }
        }
      }
    }
    if (warbleSeen.length && !reducedMotion?.matches) {
      worldWaves.warble = warbleSeen.slice(0, 4);
      worldWaves.warbleBass = [Math.max(earsEased.bass, blareEased.bass), Math.max(earsEased.left, earsEased.right, blareEased.level), 0, 0];
      worldWaves.unit = 1 / (layoutWidth * Math.sqrt(zoom));
      if (lensNow) Object.assign(lensNow, { warble: worldWaves.warble, warbleBass: worldWaves.warbleBass });
    }
    if (tvSubject >= 0 && lensNow) lensNow.ring = [...rgb(0xffdf45), 1];
    else if (targetRinged && lensNow) lensNow.ring = [...rgb(0x00ffff), 1];
    };
    drawHud13();
    const drawHud14 = () => {
    if (daylight && !xr) {
      monotoneLayers(host.scene, projector.hudRuns, stats ? hudStrokes : null);
      if (lensNow?.ring) lensNow.ring.fill(darkOutline ? 1 : 0, 0, 3);
    }
    // Filter the lens warp within the prompt grid, without supersampling.
    if (blueprint && lensNow) {
      // The exposed paper triangle is x + y >= width + height - side.
      // Express its diagonal in the wide world pass, before lens distortion.
      const side = grid?.raxCornerSize ? Math.max(0, grid.raxCornerSize + paperRight + paperBottom) : 0;
      const span = (layoutWidth + layoutHeight - 2 * side) * lensNow.wide;
      Object.assign(lensNow, {
        blueprint, wire: wireFine, aa: 1, over: 1, worldScale: 1, baseWidth: layoutWidth * wireFine,
        fovea: 0, readingDisplay: false, smooth: true,
        paperCorner: side && span > 0 ? [layoutWidth / span, -layoutHeight / span, lensNow.lens] : null,
      });
    }
    const presentAt = performance.now();
    const stones = lightWalk(projector.walkLayer, chimes?.pads, windSeconds, paintedBowl, paintDrop, volumes, chimes?.stones, eye);
    if (xr) xr.draw(host.scene, sky, xr.pose, xr.layer, projector, xr.mixed, xr.table?.scale || 1, fallWash,
      stones, textures.picture(walkMaterial), paintedBowl);
    else {
      const sceneFrame = approachClear ? { clear: approachClear, lens: lensNow, hudRuns: projector.hudRuns, daylight, darkOutline, strokes: stats ? hudStrokes : null } : { lights, stones, volumes: volumes || flareVolumes, blueprint, daylight, darkOutline, strokes: stats ? hudStrokes : null, portal:projector.portalUniforms(), portalLens:projector.lens, worldWaves, hudRuns: projector.hudRuns, clear: blueprint ? [.025,.105,.215,1] : sky, shadow, lens: lensNow, flight: hyperspace, metal: metalNow, roofLayer, stoneLayer, flagstoneLayer, softLayers, deckRows, mirrorReady, bankReady, glassCrop: glassFrame };
      if (host.present(sceneFrame) === false) return true;
    }
    const presentMs = performance.now() - presentAt;
    onSubmit?.();
    for (const index of remoteFaces.keys()) if (!wristFrames?.has(index)) remoteFaces.delete(index);
    publishWrist(shareWrist,seat,now,worldTime);
    metalNow = null;
    visibleMetal = false; roofLayer = -1; stoneLayer=-1;
    // ⏱️ (One frame in six is timed on the card, not every one: asking the card when each frame was done was itself a sixteenth of the main thread with four views, 2026-12-06. `gpu.max` is the longest of those asked about.)
    if (!xr && host.device && gpu.queued < 64 && gpu.tick++ % 6 === 0) {
      const handed = performance.now();
      gpu.queued++;
      const done = () => {
        gpu.queued--;
        gpu.max = Math.max(gpu.max, performance.now() - handed);
      };
      host.device.queue.onSubmittedWorkDone().then(done, done);
    }
    // Local inspection only; no telemetry, labels or DOM overlays.
    canvas.raxStats = {
      rc:race && {id:race.mine?.id,feed:rcFeed,focus:race.focus,chase:!!chase,near:race.near?.id},
      clearingPaint: !!paintDrop?.clear, paintDrop: paintDrop?.progress, paintLoading: !!paintedBowl?.loading,
      reflectedMist, visorDrops:visor.spots.length, lostLens:!!lostLens, lensPaint:!!lensMark, wash:course?.wash, spray:spraying, pigment:paintedBowl?.tiles?.size, wetPaint:paintedBowl?.pending?.size, aerosol,
      ...(scenery ? { scenery } : {}),
      backend: xr ? 'webxr' : backend,
      glass: now - glassShown < 100 ? { triangles: mirrorSurface.scene.triangleCount,
        residentFaces: tileResident?.faces || 0, at: Math.round(glassShown) } : null,
      wristDisplays, wristRange, scanning, scanStrokes, zoomStage, flashWash, cloudDepth: fallWash, headsetRects, headsetMessage: headsetControls?.message || '',
      bare, blueprint, tvMode, worldGlass: host.optics?.worldGlass,
      tool: 'hands',
      role: spectator ? 'spectator' : 'player',
      camera: camera || null,
      controller,
      members,
      connection,
      joinURL,
      hud,
      objects: objects.map((o) => ({
        id: o.id,
        owner: o.owner,
        version: o.version,
        name: o.geometry.name,
      })),
      promptOpen: !!prompt?.open,
      radial,
      ...(nadeArcDots ? {nadeTrajectory:{dots:nadeArcDots.length, pull:nadeDraw}} : {}),
      punchHands,
      deathWristRise, wristWarnings:wristAlerts?.lights || 0,
      grid: { width: layoutWidth, height: layoutHeight }, hudInset:{x:hud.safeX,y:hud.safeY,fullscreen:!!fullscreenInsets}, rideHint: stats ? rideHint : undefined, screenFrame, hudRegions: stats || inspectHud ? [...hudPack.taken, ...hudParts, ...nameBounds] : undefined, debugTextPlates: debugPlates,
      trampolineBeat: stats || inspectHud ? me?.trampolineBeat : undefined,
      matPhase: stats ? matPhase : undefined,
      input,
      devLog: devLog.map((d) => d.text),
      promptText: prompt?.text || '',
      promptMessage: prompt?.message || '',
      builder,
      owner,
      builds: builds.map((b) => ({ state: b.state, text: b.text, note: b.note, phase: b.phase, tries: b.tries, where: b.where || '' })),
      jobs: jobs.map((j) => ({
        id: j.id,
        phase: j.phase,
        parts: j.preview?.boxes.length || 0,
        code: j.code || '',
      })),
      animated: objects
        .filter((o) => o.geometry.motion || o.geometry.animated)
        .map((o) => {
          const p = poseObject(o, worldTime);
          return { id: o.id, x: p.x, z: p.z, boxes: p.geometry.boxes };
        }),
      frameGeometry: stats ? host.frameGeometry : undefined, triangles: host.scene.triangleCount, residentFaces: host.resident?.faces || 0, residentShapes: host.resident?.count || 0,
      arenaMeshes: inspectScenery ? arenas.size : undefined,
      drawCalls: 1,
      qualityLevel, worldScale, screenPass: readingDisplay ? host.worldPixels : undefined,
      cpuMs: (section(-1), performance.now() - start), sectionMs: sectionNow, presentMs,
      gpu,
    };
    };
    if (drawHud14()) return;
  }
  // 📡 No signal (no-signal.mjs; 2026-12-06, @jeffrey: "i dont even see why we should load the world while offline / or like we could probably be cooler"): the whole frame is that screen, as HUD rectangles, so the three renderers draw it alike and none of the world is built. The way to the prompt stays in its corner. `cut`: only what is left of it, laid over the world's first picture.
  let signalMesh = null, signalKey = '';
  function noSignalMesh(state, unit, now) {
    const W = layoutWidth, H = layoutHeight;
    const f = noSignalFrame({ W, H, unit, now, since: state.since, mild: !!state.mild, cut: state.cut ?? null, line: state.line || '', reconnect: state.reconnect });
    if (signalMesh && f.key === signalKey) return signalMesh;
    signalKey = f.key;
    return (signalMesh = model(({ rect, text, small }) => {
      const r = f.rects, n = r.length / 5;
      for (let i = 0; i < n; i++) rect(W / 2 - r[i * 5] - r[i * 5 + 2], H / 2 - r[i * 5 + 1] - r[i * 5 + 3], 0.000002 + (n - i) * 0.000001, r[i * 5 + 2], r[i * 5 + 3], r[i * 5 + 4]); // (later ones nearer)
      for (const w of f.words) {
        const wide = (w.small ? smallWidth(w.text) : w.text.length * 6 - 1) * w.unit, left = Math.round((w.x - W / 2 - wide / 2) / unit) * unit; // (on the HUD's own pixels: half of one off and the canvas renderer breaks the small face)
        (w.small ? small : text)(w.text, left + wide / 2, H / 2 - Math.round(w.y) - 4 * w.unit, 0, w.unit, w.color);
      } // (a line of type stands four of its pixels either side of the height it is given)
    }));
  }
  function drawNoSignal(state, hud, now, input) {
    const W = layoutWidth, H = layoutHeight, { unit, safeX, safeY } = hud;
    projector.under = 1;
    projector.overlay(noSignalMesh(state, unit, now), W, H);
    cornerRect = null;
    if (state.hint && !secondPlayer && !promptUnavailable()) {
      const hint = hintSpans(input === 'pad' ? (HOSTED ? '[START] to ' + exitTarget : 'hold [START] to ' + exitTarget) : input === 'touch' ? 'to ' + exitTarget : '{esc} to ' + exitTarget, THEME.dim);
      const w = smallSpanWidth(hint, unit);
      cornerRect = { x: safeX, y: safeY, w: input === 'touch' ? Math.max(w, 44 * unit) : w, h: input === 'touch' ? 44 * unit : 10 * unit };
      projector.overlay(model(({ rect: worldRect, text, small }) => drawSpans({ rect: (x, y, z, w, h, c) => worldRect(-x - w, y, z, w, h, c), text, small }, hint, -W / 2 + safeX + w / 2, H / 2 - safeY - 2 * unit, unit, { shadow: INK, tiny: true })), W, H);
    }
    lensNow = null;
    if (host.present({ hudRuns: projector.hudRuns, clear: [...rgb(SIGNAL_GROUND), 1], lens: null }) !== false) onSubmit?.();
  }
  return {
    canvas, stoneSong,
    // ⏱️ Each frame's drawing is timed (eased): when it runs long the lens
    // halves edges less finely and, longer still, the shadows are left out,
    // so a heavy view is a plainer picture and never a stopped one.
    render(params) {
      const began = performance.now();
      projector.worldOnly = !!params.episodeCamera;
      try { return drawRaxWorld(params); } finally {
        projector.worldOnly = false;
        filmActors = gibLayer = null;
        const took = performance.now() - began;
        cost += (took - cost) * (took > cost ? 0.5 : 0.08); // (quick to take fright, slow to trust again)
      }
    },
    effect,
    clearGore: keepPrint => { eyePaint.clear(); flashPulse = null; rocketBursts.length=0; gore.clear(); blood.clear(); lastPose.clear(); displayedGuns.clear(); gibWorld=impactRecord=null; if (!keepPrint) gib.clear(); }, // 🩸 (a room left: what fell there stays there)
    goreEvents: () => gore.takeEvents(), // 🔊 what gore did since last asked, for whoever has the sound (client.mjs)
    // 🖼️ The textures (textures.mjs): `stats()`, `config` for the bench, `register` for fn: sources.
    textures, domeDisplay, tramp,
    // 🎭 Models put on the stage by hand (the texture bench, demos): each
    // { model, x, y, z, yaw, pitch, scale, roll, textures: [key] }, drawn
    // every frame after the room, its textures told how far off it is.
    stage(list) { staged = Array.isArray(list) ? list : []; },
    // The host's pixel grid: { pixel, left, top } (CSS pixels per buffer
    // pixel, and where the prompt's canvas starts); null to stand alone.
    density: setDensity,
    densityTo,
    // Construct and check the entire batch before changing anything the frame uses.
    replaceVisuals(modules) {
      const water = modules['lens-water.mjs'], sign = modules['laklok-marquee.mjs'], hud = modules['hud-strips.mjs'];
      if (sign && typeof sign.drawMarquee !== 'function') return false;
      const next = [modules['scheme-scroll.mjs'] ?? cards, modules['scheme-line.mjs'] ?? schemeText,
        modules['raxball-board.mjs'] ?? scoreBoard, modules['raxball-effects.mjs'] ?? ballEffects,
        modules['chat-label.mjs'] ?? chatLabels, hud ?? initialStrips];
      const originals = [initialScroll, initialLines, initialBoard, initialEffects, initialLabels, initialStrips];
      if (originals.some((mod,i) => Object.keys(mod).some(k => typeof next[i][k] !== typeof mod[k]))) return false;
      if (water) {
        const next = new water.LensWater();
        if (typeof next.frame !== 'function') return false;
        next.dye = bowlDye;
        lensWater = next;
      }
      if (next[4] !== chatLabels) historyLayout = scrollbackLayout(next[4].chatLayout);
      [cards, schemeText, scoreBoard, ballEffects, chatLabels] = next;
      if (sign) drawMarquee = sign.drawMarquee;
      if (hud) {
        ({ ASK_ICON_W, placeSpans, topLeft, footRows, clockSpans, connectionStrip, fitTopRight, askRows, colourRow, legendSpanRows } = hud);
        clockSecond = askCache = null;
      }
      return true;
    },
    densityNow: () => acDensity(), // (the one this page keeps, whoever lays the grid)
    showDensity,
    toggleWorldGlass: host.toggleWorldGlass && ((source) => {
      const on = host.toggleWorldGlass();
      const keys = source === 'pad' ? '[BACK] [BACK]' : '{SHIFT} {P}';
      displayHint = keys + ' world glass ' + (on ? 'on' : 'off');
      displayHintUntil = performance.now() + 1600;
      return on;
    }),
    toggleDaylight() {
      daylight = !daylight;
      displayHint = '{\\} outline ' + (daylight ? 'on' : 'off');
      displayHintUntil = performance.now() + 1600;
      return daylight;
    },
    sampleQuality(now, active, work, gpuMs, pending) { quality.sample(now, active && backend !== 'canvas2d', work, gpuMs, pending); },
    // The host's theme: true for dark, false for light, null to follow the system.
    // 🫳 How far off the look the gun bears this frame, in degrees: what a shot is turned by.
    sway() { return { yaw: swayYaw, pitch: swayPitch }; },
    theme(dark) {
      hostDark = typeof dark === 'boolean' ? dark : null;
    },
    replayLook() {
      return { bend: projector.lens, time: performance.now() / 1000, scale: Math.max(projector.sx, projector.sy),
        deckReflection: deckStamps.length ? {updated:deckStamps.slice(),triangles:deckTriangles} : null,
        marbleMirror: mirrorReady ? { triangles: mirrorSurface.scene.triangleCount, at: mirrorAt, ...mirrorSurface.size } : null,
        focus: lensNow?.focus ?? 8, dof: lensNow?.dof ?? 1, blur: lensNow?.blur, glaze: host.glaze,
        asleep: lensNow?.asleep, scan: lensNow?.scan, flight: lensNow?.flight,
        idle: lensNow?.idle, dither: lensNow?.dither,
        bang: lensNow?.bang || null,
        radio: radioLook };
    },
    gib,
    replayTargets() { return gore.cameraTargets(); },
    // Fill the static scene on the first world draw after a death.
    keepDeathScenery(weather) { return (deathScenery = { parts: [], pictures: textures.stillPictures(), sky: sky.slice(), weather: weather && { ...weather } }); },
    exportTapeScene(live, draw) {
      drawTapeActors(draw, live, live.time, 'export');
      for (const part of live.roomParts || live.scenery?.parts || roomParts) draw(...part);
      return { ...tapeShot(live), hud: live.hud };
    },
    wristSpeaker() { return wristDrawn || wristSeen || null; },
    // 🛸 Where this page's own device is while it is out in the air (the watch, flown as the drone), or null while it is worn: what the headphones hear (client.mjs phonesLink).
    deviceAt() { return ownDeviceAt && performance.now() - ownDeviceAt.at < 250 ? ownDeviceAt : null; },
    wristWarning() {
      const at=wristDrawn || wristSeen;
      return at && wristAlerts?.nearest != null ? {at,near:wristAlerts.nearest} : null;
    },
    paper(open) {
      if (paperParked === !open) return;
      paperParked = !open;
      if (grid) resize();
    },
    grid(g) {
      const next = g && g.pixel > 0 ? { pixel: g.pixel, left: g.left || 0, top: g.top || 0, width: g.width, height: g.height, raxCornerSize: g.raxCornerSize, safeTop: g.safeTop || 0, safeRight: g.safeRight || 0, safeBottom: g.safeBottom || 0 } : null;
      if (JSON.stringify(next) === JSON.stringify(grid)) return;
      if (grid && next && next.pixel !== grid.pixel && !paperParked) showDensity();
      grid = next;
      if (grid) {
        // Prompt pauses during play. Measure its margins once so resizing the
        // window doesn't turn the change in viewport size into HUD padding.
        const margin = (extent, start, cells) => Number.isFinite(cells)
          ? Math.ceil((extent - start) / grid.pixel) - cells : 0;
        paperRightCells = margin(innerWidth, grid.left, grid.width);
        paperBottomCells = margin(innerHeight, grid.top, grid.height);
      } else canvas.style.cssText = '';
      resize();
    },
    // The camera's eye and the unit ray through a CSS point on the canvas,
    // so a free mouse aims where it points instead of at the view's centre.
    steamBounds: () => steamBounds,
    facecamBounds: () => facecamBounds,
    handleBounds: () => handleBounds,
    guestHopY: () => guestHopY,
    hudPixel: () => canvas.clientWidth / Math.max(1, layoutWidth),
    gunPose: id => displayedGuns.get(id)?.pose,
    heartRate: seat => rigs.get(seat)?.bpm,
    aimOrigin() {
      return lastEye;
    },
    // 🖥️ How large the picture draws a thing, zoom apart: one metre off the middle at one metre away is `sx` of the half-width across, `sy` of the half-height up.
    scale() {
      return natural;
    },
    // The camera's centre ray: exactly the crosshair's normal, bob, nod and
    // third-person offset included (2026-11-03).
    cameraUp() { return projector.up; },
    // 🛸 Where this page's device is while it is out: the camera's own place and the way it looks, for the room to be told (client.mjs). Nothing while it is docked, coming in, or shot down.
    returnToWrist(on) { returningToWrist = on; },
    deviceProgress() { return deviceOut; },
    device() {
      const f = projector.forward;
      return deviceAsked && lastEye && f ? { x: lastEye.x, y: lastEye.y, z: lastEye.z, yaw: Math.atan2(f[0], f[2]) * 180 / Math.PI, pitch: Math.asin(Math.max(-1, Math.min(1, f[1]))) * 180 / Math.PI } : null;
    },
    aimForward() {
      const f = projector.forward;
      return f && lastEye ? { x: f[0], y: f[1], z: f[2] } : null;
    },
    headsetHit(cssX, cssY) {
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight;
      return headsetRects.find(r => x >= r.x && x < r.x+r.w && y >= r.y && y < r.y+r.h)?.mode;
    },
    broadcastHit(cssX, cssY) {
      const r = broadcastRect;
      if (!r) return;
      const x = cssX * layoutWidth / canvas.clientWidth - r.x;
      const y = cssY * layoutHeight / canvas.clientHeight - r.y;
      if (x < 0 || x >= r.w || y < 0 || y >= r.h) return;
      if (r.button && x >= r.w - r.button - 1 && y < r.header) return r.center ? 'open' : 'cancel';
      return y < r.rowsAt ? 'menu' : r.choices[Math.floor((y - r.rowsAt) / r.row)];
    },
    micHit(cssX, cssY) {
      if (!micRect) return false;
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight;
      const r = micRect;
      // Expand toward open space on touch screens, never across another control.
      if (x < r.x || x >= r.x + r.w) return false;
      if (y >= r.y && y < r.y + r.h) return true;
      const pad = Math.max(0, (40 * layoutHeight / canvas.clientHeight - r.h) / 2);
      return y >= r.y - pad && y < r.y + r.h + pad &&
        !previousRegions.some(b => x >= b.x && x < b.x + b.w && y >= b.y && y < b.y + b.h);
    },
    handleHit(cssX, cssY) {
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight;
      return handleRect && x >= handleRect.x && y >= handleRect.y && x < handleRect.x + handleRect.w && y < handleRect.y + handleRect.h;
    },
    overHud(cssX, cssY) {
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight;
      return previousRegions.some(r => r.id !== 'target-bracket' && r.id !== 'target-hint' && x >= r.x && y >= r.y && x < r.x + r.w && y < r.y + r.h);
    },
    aimRay(cssX, cssY, steadySight = false) {
      if (!projector.forward || !lastEye) return null;
      const nx = 2 * cssX / Math.max(1, canvas.clientWidth) - 1, ny = 1 - 2 * cssY / Math.max(1, canvas.clientHeight);
      const [f, r, u] = [projector.forward, projector.right, projector.up];
      // (Under the lens a place on the screen is 2 tan(a/2) from the middle: back to tan(a).)
      let kx = (nx - projector.shiftX) / projector.sx, ky = (ny - projector.shiftY) / projector.sy;
      const radius = Math.hypot(kx, ky);
      if (projector.lens && radius > 0) {
        const scale = unlens(radius, projector.lens) / radius;
        kx *= scale;
        ky *= scale;
      }
      if (steadySight && sideBank) [kx, ky] = unbankSight(kx, ky, sideBank);
      let x = f[0] + r[0] * kx + u[0] * ky, y = f[1] + r[1] * kx + u[1] * ky, z = f[2] + r[2] * kx + u[2] * ky;
      const l = Math.hypot(x, y, z) || 1;
      return { x: x / l, y: y / l, z: z / l };
    },
    // 🔫 The gun's card, bottom middle: a finger on it fires (client.mjs).
    triggerHit(cssX, cssY) {
      if (!triggerAt) return false;
      const px = layoutWidth / Math.max(1, canvas.clientWidth), x = cssX * px, y = cssY * px, r = triggerAt;
      return x >= r.x && x <= r.x + r.w && y >= r.y && y <= r.y + r.h;
    },
    pairHit(cssX, cssY) {
      if (!pairAt) return false;
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight, r = pairAt.rect;
      return x >= r.x && x <= r.x + r.w && y >= r.y && y <= r.y + r.h;
    },
    linkAt(cssX, cssY) {
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight;
      const inside = r => r && x >= r.x && x < r.x + r.w && y >= r.y && y < r.y + r.h;
      return inside(qrRect) ? qrURL : inside(inviteRect) ? 'https://rax.ac/' : null;
    },
    // 👆 Is this the worn watch, under a finger? (first person only: the client asks only then)
    wornWristHit(cssX, cssY) {
      if (!wornHitBox) return false;
      const x = cssX * layoutWidth / canvas.clientWidth, y = cssY * layoutHeight / canvas.clientHeight, r = wornHitBox;
      return x >= r.x && x <= r.x + r.w && y >= r.y && y <= r.y + r.h;
    },
    mouseLookBounds() {
      const r = mouseLookRect;
      const sx = canvas.clientWidth / layoutWidth, sy = canvas.clientHeight / layoutHeight;
      return r && { x: r.x * sx, y: r.y * sy, w: r.w * sx, h: r.h * sy };
    },
    wearerFaceVisible() { return wearerFaceVisible; },
    wristBounds() {
      const r = wristHitBox;
      return r && { x: r.x * canvas.clientWidth / layoutWidth, y: r.y * canvas.clientHeight / layoutHeight,
        w: r.w * canvas.clientWidth / layoutWidth, h: r.h * canvas.clientHeight / layoutHeight };
    },
    wristPoint(cssX, cssY, captured = false) {
      if (!wristHitBox) return null;
      const r = wristHitBox;
      const x = (cssX * layoutWidth / canvas.clientWidth - r.x) / r.w;
      const y = (cssY * layoutHeight / canvas.clientHeight - r.y) / r.h;
      return captured || (x >= 0 && x <= 1 && y >= 0 && y <= 1) ? { x: Math.max(-1, Math.min(1, 2*x-1)), y: Math.max(-1, Math.min(1, 1-2*y)) } : null;
    },
    // 🗣️ The voiced chat line whose speaker chip is under this point, or null.
    chatVoxAt(cssX, cssY) {
      const fx = cssX / canvas.clientWidth, fy = cssY / canvas.clientHeight;
      return chatVoxBoxes.find(b => fx >= b.x0 && fx <= b.x1 && fy >= b.y0 && fy <= b.y1)?.line || null;
    },
    cornerHit(cssX, cssY) {
      if (!cornerRect) return false;
      const px = layoutWidth / Math.max(1, canvas.clientWidth);
      const x = cssX * px,
        y = cssY * px,
        slack = 6 * px;
      return x >= cornerRect.x - slack && y >= cornerRect.y - slack &&
        x <= cornerRect.x + cornerRect.w + slack && y <= cornerRect.y + cornerRect.h + slack;
    },
    destroy() {
      pointerLayer.remove();
      observer.disconnect();
      removeEventListener('resize', resize);
      deckSurface?.destroy();
      rcSurface?.destroy();
      mirrorSurface?.destroy();
      replaySurface?.destroy();
      for (const hair of hairByStyle.values()) hair.destroy();
      domeSurface?.destroy();
      domeDisplay.destroy();
      textures.destroy();
      host.destroy();
    },
  };
}
