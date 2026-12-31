import { GLOW_INK, RAINBOW, RAINBOW_CAN, ZEBRA_CAN, sprayColors } from './skate-bowl.mjs';
import { CHALK_COLORS } from './bowl-chalk.mjs';
import { rackSlotX, NADE_SLOTS, NADE_TABLE, nadeSlotX, GEAR_TABLE, gearSlotX } from './stage-furniture.mjs';
import { PHONE_INKS } from './phones.mjs';
import { WING_CODE } from './wings.mjs';
// 🔫 The rack beside the ball dispenser (ball.mjs DISPENSER): house guns
// anyone can pick up to try. They belong to the house, so nobody edits or
// clears them; the store lists them with the lobby's own things
// (object-store.mjs objects). One left lying anywhere goes back to its slot
// after a while (match.mjs), so the rack fills itself again.
import { BALL, DISPENSER } from './ball.mjs';
import { STAGE, STAGE_RACK, MAX_PLAYERS } from './world.mjs';
import { JUNGLE_ROOM, jungleSpawn, jungleGun } from './jungle.mjs';
import { FUNGUS_ROOM, FUNGUS_GUNS } from './fungus-room.mjs';
import { FOUNDRY } from './partitions.mjs';
import { BLACKOUT, battlefield } from './battlefields.mjs';
import { sourceGeometry, fitItemSource } from './object-language.mjs';
import { BERETTA, BERETTA_FRAME } from './beretta.mjs';

export const HOUSE = 'house';
export const RACK_ROOM = BALL.room;
export const RACK_RETURN_SECONDS = 15;

// 🎯 Each gun is v1 now (2026-11-29, @jeffrey: "modify the guns to have ads sights in their designs"): a rear notch, two ears with the centre line open between them, and a front post with a bright tip that stands in the notch when the gun is brought up (sights.mjs holds it there).
// @jeffrey's $qrr pistol, without its beep (three side by side would chatter). (With sights it is $m6e, a version of $qrr.)
const PISTOL = `; Pistol
(move 0 0 (* -.04 (abs (sin (* time 3))))
  (ink 48 44 42)
  (slab -.04 0 -.07 .04 .28 .07)
  (ink 72 74 80)
  (slab -.04 .28 -.09 .04 .40 .32)
  (slab -.035 .40 -.08 .035 .43 -.04)
  (ink 90 92 98)
  (capsule 0 .345 .28 0 .345 .40 .034 6)
  (ink black)
  (orb 0 .345 .405 .018 6)
  (ink 60 62 66)
  (capsule 0 .17 .06 0 .17 .17 .022 6)
  (capsule 0 .17 .17 0 .27 .175 .022 6)
  (ink 30 30 32)
  (slab -.012 .19 .07 .012 .26 .10)
  (ink 80 82 88)
  (slab -.03 .40 -.10 -.012 .48 -.06)
  (slab .012 .40 -.10 .03 .48 -.06)
  (slab -.007 .40 .27 .007 .44 .30)
  (ink 255 72 48)
  (slab -.007 .44 .27 .007 .455 .30))`;

// 🔫 The SMG: short and square, a long magazine under it, a stock folded behind. It fires for as long as its trigger is held (match.mjs useItem, `auto`), and each round is the pistol's own crack a step further up an arpeggio and down again (sfx.mjs shot).
const SMG = `; SMG
(move 0 0 (* -.02 (abs (sin (* time 14))))
  (ink 40 42 48)
  (slab -.045 .30 -.16 .045 .44 .30)
  (ink 28 28 32)
  (slab -.035 0 -.02 .035 .30 .06)
  (slab -.03 -.02 .12 .03 .30 .20)
  (ink 70 72 80)
  (slab -.03 .44 -.12 .03 .47 .22)
  (slab -.03 .47 -.10 -.012 .53 -.07)
  (slab .012 .47 -.10 .03 .53 -.07)
  (slab -.007 .47 .17 .007 .49 .20)
  (ink 255 120 200)
  (slab -.007 .49 .17 .007 .505 .20)
  (ink 90 92 98)
  (capsule 0 .37 .30 0 .37 .46 .03 6)
  (ink black)
  (orb 0 .37 .465 .016 6)
  (ink 56 58 64)
  (slab -.02 .36 -.40 .02 .40 -.16)
  (slab -.03 .26 -.44 .03 .42 -.40)
  (ink 255 120 200)
  (slab -.046 .36 .02 .046 .38 .22))`;

// 🔫 The shotgun: a long barrel over a tube, a wooden stock and a wooden grip to pump. One pull throws a spread of shot (match.mjs useItem, `scatter`), and it is slow to be ready again.
const SHOTGUN = `; Shotgun
(move 0 0 (* -.05 (abs (sin (* time 2))))
  (ink 120 78 44)
  (slab -.035 .20 -.52 .035 .36 -.16)
  (slab -.03 .10 -.22 .03 .26 -.12)
  (ink 44 46 52)
  (slab -.04 .28 -.18 .04 .42 .12)
  (ink 78 80 88)
  (capsule 0 .385 .12 0 .385 .74 .028 6)
  (ink 52 54 60)
  (capsule 0 .32 .12 0 .32 .62 .024 6)
  (ink 150 96 52)
  (slab -.038 .28 .30 .038 .36 .50)
  (ink black)
  (orb 0 .385 .745 .017 6)
  (ink 30 30 32)
  (slab -.012 .20 -.06 .012 .28 -.02)
  (ink 230 60 50)
  (slab -.041 .40 -.10 .041 .42 .02)
  (ink 44 46 52)
  (slab -.03 .42 -.08 -.012 .46 -.05)
  (slab .012 .42 -.08 .03 .46 -.05)
  (ink 240 200 90)
  (slab -.006 .41 .70 .006 .445 .73))`;

const RAILGUN = `; Railgun
(move 0 0 (* -.025 (abs (sin (* time 2))))
  (ink 48 52 72)
  (slab -.04 0 -.16 .04 .29 -.06)
  (slab -.055 .26 -.28 .055 .40 .22)
  (ink 86 94 122)
  (slab -.062 .30 .17 -.024 .38 .72)
  (slab .024 .30 .17 .062 .38 .72)
  (ink 65 248 249)
  (slab -.023 .325 .20 .023 .355 .73)
  (slab -.056 .32 -.20 .056 .35 .12)
  (ink 86 94 122)
  (slab -.044 .40 -.20 -.021 .48 -.14)
  (slab .021 .40 -.20 .044 .48 -.14)
  (ink 65 248 249)
  (slab -.007 .38 .65 .007 .42 .68))`;
let railGeometry;

// The pearl shell, swept grips, two rear ears and forward post are the
// actual $rox program. Keep its six lines for the KidLisp short code.
// Only the front sleeve slides. The grip and the live display stay fixed.
const ROX = `; rox
; one pocket rocket with five charges
; x across, y up, z along the barrel
(ink 35 28 69) (slab -.034 0 -.052 .034 .108 .026) (capsule 0 .065 -.013 0 .332 .055 .084 6) (capsule 0 .162 .216 0 .335 .316 .062 6) (ink 255 65 104) (slab -.036 .018 -.056 .036 .05 .03) (slab -.019 .211 .083 .019 .291 .105)
(ink 37 29 69) (capsule 0 .4 -.269 0 .4 .547 .16 8) (ink 226 239 255) (capsule 0 .4 -.16 0 .4 .212 .211 8) (ink 250 65 103) (capsule 0 .4 -.191 0 .4 -.16 .213 8) (ink 78 244 248) (capsule 0 .4 -.212 0 .4 -.191 .19 8) (capsule 0 .4 .212 0 .4 .227 .19 8) (ink 105 101 170) (capsule 0 .4 -.263 0 .4 -.212 .179 8)
(move 0 0 (* -.05 (abs (sin (* time 2)))) (ink 211 231 255) (capsule 0 .4 .27 0 .4 .424 .174 8) (ink 255 72 100) (capsule 0 .4 .433 0 .4 .513 .191 8) (ink 58 51 99) (capsule 0 .4 .512 0 .4 .54 .169 8) (ink 103 252 250) (capsule 0 .4 .54 0 .4 .55 .153 8)) (ink 15 11 35) (capsule 0 .4 .558 0 .4 .582 .09 8) (ink 42 32 82) (slab -.037 .482 -.105 -.017 .534 -.068) (slab .017 .482 -.105 .037 .534 -.068) (slab -.008 .47 .38 .008 .529 .408) (ink 89 255 239) (slab -.008 .529 .38 .008 .541 .408)`;
let roxGeometry;

// 🦋 The butterfly-wing backpack (wings.mjs): a purple pack, two orange wings a side, upper and lower. Worn on the back, not held; view.mjs draws it from wings.mjs, this is what the store lists and the lens scans.
const WINGS = `; Wings
(ink 91 58 140)
(slab -.13 0 -.06 .13 .34 .06)
(ink 255 122 26)
(slab .15 .2 -.01 .75 .7 .01)
(slab -.75 .2 -.01 -.15 .7 .01)
(slab .15 -.2 -.01 .55 .15 .01)
(slab -.55 -.2 -.01 -.15 .15 .01)
(ink 27 20 36)
(slab .13 .15 -.015 .17 .7 .015)
(slab -.17 .15 -.015 -.13 .7 .015)
(ink 255 50 150)
(slab .2 .25 -.015 .3 .35 .015)
(slab -.3 .25 -.015 -.2 .35 .015)`;
let wingsGeometry;

// 🎧 Headphones (phones.mjs): a band over two big cups. Worn on the head, not held; view.mjs draws them from phones.mjs, this is what the store lists and the lens scans.
const PHONES = `; Headphones
(ink 255 63 164)
(slab -.22 .36 -.03 .22 .40 .03)
(slab -.26 .14 -.03 -.22 .38 .03)
(slab .22 .14 -.03 .26 .38 .03)
(slab -.30 0 -.085 -.20 .19 .085)
(slab .20 0 -.085 .30 .19 .085)
(ink 127 246 255)
(slab -.31 .07 -.03 -.30 .12 .03)
(slab .30 .07 -.03 .31 .12 .03)`;
let phonesGeometry;

// Authored KidLisp sources for the house rack.
export const HOUSE_SOURCES = { pistol: PISTOL, smg: SMG, shotgun: SHOTGUN, railgun: RAILGUN, rox: ROX, wings: WINGS, phones: PHONES };
let geometry = null, burst = null, pump = null;
const shotgun = () => (pump ||= sourceGeometry({ name: 'Shotgun', source: fitItemSource(SHOTGUN) }));
const smg = () => (burst ||= sourceGeometry({ name: 'SMG', source: fitItemSource(SMG) }));
const pistol = () => (geometry ||= sourceGeometry({ name: 'Pistol', source: fitItemSource(PISTOL) }));

// The six chambers, frame and rifled barrel share their muzzle with the shot.
// The cylinder is a separate rotating mesh in the first-person close-up.
let sixGun;
const revolver=()=>sixGun ||= sourceGeometry({name:'Revolver',source:fitItemSource(`; Revolver
(ink 57 32 23) (slab -.042 0 -.078 .042 .225 .053)
(ink 107 63 38) (capsule 0 .047 -.048 0 .227 .03 .062 8)
(ink 77 91 107) (slab -.05 .20 -.071 .05 .353 .172)
(ink 42 47 56) (capsule 0 .299 .03 0 .299 .148 .082 8)
(ink 139 149 157) (slab -.029 .371 -.08 .029 .39 .183)
(ink 99 112 132) (capsule 0 .338 .164 0 .338 .45 .041 8)
(ink 24 29 39) (slab -.023 .274 .17 .023 .32 .427)
(ink 178 157 85) (slab -.013 .376 .371 .013 .41 .418)
(ink 10 12 14) (capsule 0 .338 .48 0 .338 .49 .021 8)
(ink 89 98 106) (capsule 0 .124 .051 0 .124 .129 .014 6)
(capsule 0 .124 .129 0 .21 .142 .014 6)
(ink 179 123 53) (capsule 0 .17 .087 0 .213 .089 .012 6)
(ink 70 79 90) (slab -.016 .344 -.111 .016 .407 -.057)`) });

// Hand contacts in the animated handle's local frame, relative to its center.
const pistolGrip = {
  part: 0,
  wrist: [-0.036, -0.047, -0.136],
  palm: [-0.045, 0.003, -0.046],
  thumb: [0.046, 0.065, 0.012],
  fingers: [
    [-0.042, 0.080, 0.094],
    [0.022, 0.035, 0.074],
    [0.017, -0.002, 0.074],
    [0.010, -0.039, 0.072],
  ],
};

// 🎯 A straw man on a post, to shoot at (match.mjs strike).
const SCARECROW = `; Scarecrow
(ink 120 84 48)
(slab -.06 0 -.06 .06 1.5 .06)
(slab -.7 1.25 -.05 .7 1.35 .05)
(ink 196 64 52)
(slab -.32 .85 -.16 .32 1.45 .16)
(ink 222 196 120)
(orb 0 1.68 0 .2 8)
(ink 70 48 30)
(slab -.26 1.82 -.26 .26 1.86 .26)
(slab -.14 1.86 -.14 .14 2.02 .14)`;
let straw = null;
const scarecrow = () => (straw ||= sourceGeometry({ name: 'Scarecrow', source: SCARECROW }));

// 🧟 A zombie, to shoot at: green, stooped, arms out (match.mjs strike).
const ZOMBIE = `; Zombie
(ink 62 66 110)
(slab -.2 0 -.12 -.04 .85 .12)
(slab .04 0 -.12 .2 .85 .12)
(ink 96 78 60)
(slab -.28 .85 -.17 .28 1.45 .17)
(ink 120 160 96)
(slab -.44 1.2 .1 -.28 1.32 .85)
(slab .28 1.2 .1 .44 1.32 .85)
(orb 0 1.66 .04 .21 8)
(ink 200 40 40)
(orb -.08 1.7 .22 .035 6)
(orb .08 1.7 .22 .035 6)
(ink 40 30 30)
(slab -.08 1.58 .2 .08 1.6 .24)`;
let undead = null;
const zombie = () => (undead ||= sourceGeometry({ name: 'Zombie', source: ZOMBIE }));

// Three slots in a row on the dispenser's east side (its chute opens west).
const LOBBY = [-0.5, 0, 0.5].map((dz, i) => ({ id: `house-gun-${i + 1}`, x: DISPENSER.x + DISPENSER.width / 2 + 0.9, z: DISPENSER.z + dz }));
// 🛰️ The east room (world.mjs ROOM_HOSTS): a rack in the middle and two straw men down the far end.
const EAST = [-0.6, 0, 0.6].map((dx, i) => ({ id: `house-gun-e${i + 1}`, x: dx, z: -2 }));
const EAST_TARGETS = [-3, 3].map((x, i) => ({ id: `house-target-e${i + 1}`, x, z: 7 }));
const EAST_ZOMBIES = [-1, 1].map((x, i) => ({ id: `house-zombie-e${i + 1}`, x, z: 5 }));
// 🧟 The lobby's range: along the plaza's east wall, in line with the rack, clear of the planters and the spawn ring.
const RANGE_ZOMBIES = [-5, -3].map((z, i) => ({ id: `house-zombie-${i + 1}`, x: 7, z }));
const RANGE_TARGETS = [-6.7, -1.3].map((z, i) => ({ id: `house-target-${i + 1}`, x: 7, z }));

export const houseSmg = ({ id, x, z }) => ({ id, owner: HOUSE, x, z, item: 'shoot', auto: true, effect: null, house: true,
    version: 3, code: '754', geometry: smg(), first: '$754' });

// 🚀 The Rox, lent by the rocket stone in the bowl.
export const houseRox = ({ id, x, z }) => ({ id, owner: HOUSE, x, z, item: 'shoot', rocket: true, effect: null, house: true,
    version: 3, code: 'rox', first: '$rox', geometry: roxGeometry ||= sourceGeometry({ name: 'Rox', source: fitItemSource(ROX) }) });

// A room's house things, shaped as the store lists a room's things.

// 🔫 The Beretta (beretta.mjs), on top of the maypole.
let berettaGeometry;
export const berettaRack = () => [{ id: BERETTA.id, owner: HOUSE, x: 0, z: 0, shelf: BERETTA.shelf, item: 'shoot', effect: null, house: true, version: 1,
  grip: pistolGrip, first: BERETTA.name, geometry: berettaGeometry ||= sourceGeometry({ name: BERETTA.name, source: BERETTA_FRAME }) }];
export function rackFor(room, combatSlots = null, hatches = null) {
  if (room === FUNGUS_ROOM) return FUNGUS_GUNS.map(houseSmg); // ✏️ (on the floor in front of the arrivals)
  const gun = (s) => ({ id: s.id, owner: HOUSE, x: s.x, z: s.z, item: 'shoot', effect: null, house: true,
    version: 2, code: 'm6e', grip: pistolGrip, geometry: pistol(), first: '$m6e' });
  const scatter = (s) => ({ id: s.id, owner: HOUSE, x: s.x, z: s.z, item: 'shoot', scatter: true, effect: null, house: true,
    version: 3, code: 'wvj', geometry: shotgun(), first: '$wvj' }); // (published as @jeffrey's $2mk, 2026-11-28; with sights it is $wvj, a version of it, 2026-11-29)
  if (room === JUNGLE_ROOM) return Array.from({length: MAX_PLAYERS}, (_, seat) =>
    scatter({id: jungleGun(seat), ...jungleSpawn(seat)}));
  const field = battlefield(room);
  if (field?.key===BLACKOUT.key) return field.starts.map(({x,z,floor},i)=>({
    id:'house-blackout-'+i,x,z,shelf:floor,owner:HOUSE,item:'shoot',effect:null,house:true,
    version:1,grip:pistolGrip,geometry:revolver(),first:'Revolver',
  }));
  if (field) return field.starts.map(({x,z,floor}, i) => {
    const make = field.key === FOUNDRY.key ? houseRox : i % 8 < 4 ? houseSmg : scatter;
    return {...make({id:`house-${field.name}-${i}`, x, z}), shelf:floor};
  });
  const railgun = (s) => ({ ...s, owner: HOUSE, item: 'shoot', rail: true, effect: null, house: true,
    version: 3, code: '867', first: '$867', geometry: railGeometry ||= sourceGeometry({ name: 'Railgun', source: fitItemSource(RAILGUN) }) }); // (published as @jeffrey's $867, its coils breathing as the others' bodies do: 2026-12-03, @jeffrey: "says its kidlisp code / is properly made")
  const target = (s, geometry, first) => ({ id: s.id, owner: HOUSE, x: s.x, z: s.z, item: null,
    target: true, effect: null, house: true, version: 0, code: null, geometry, first });
  if (room === RACK_ROOM) return [gun(LOBBY[0]), houseSmg(LOBBY[1]), scatter(LOBBY[2]), ...RANGE_TARGETS.map((s) => target(s, scarecrow(), 'a scarecrow')),
    ...RANGE_ZOMBIES.map((s) => target(s, zombie(), 'a zombie'))];
  if (room === 'east') return [gun(EAST[0]), houseSmg(EAST[1]), scatter(EAST[2]), ...EAST_TARGETS.map((s) => target(s, scarecrow(), 'a scarecrow')),
    ...EAST_ZOMBIES.map((s) => target(s, zombie(), 'a zombie'))];
  if (room === STAGE) {
    if (combatSlots) return combatSlots.flatMap(slot => {
      const angle = slot * Math.PI * (3 - Math.sqrt(5)), radius = 1.6 * Math.sqrt(slot);
      // Flying Heads keeps the full multiplayer supply behind its own stone.
      const at = hatches?.[0] || { x: Math.cos(angle) * radius, z: Math.sin(angle) * radius };
      const variants = [gun, houseSmg, scatter, railgun].map((make, i) =>
        make({ ...at, id: 'house-wave-' + ['pistol','smg','shotgun','railgun'][i] + '-' + slot }));
      return variants.map(o => ({ ...o, stageSlot: hatches ? 0 : slot, ...(hatches && {shelf:at.y}), twin: variants.filter(t => t !== o).map(t => t.id) }));
    });
    return [gun, houseSmg, scatter, railgun].map((make, i) => ({
      ...make({ id: ['house-gun-stage', 'house-smg-stage', 'house-shotgun-stage', 'house-railgun-stage'][i],
        x: rackSlotX(i), z: STAGE_RACK.z }),
      shelf: STAGE_RACK.height,
    }));
  }
  return [];
}
// 🦋 A room's house wing bags (wings.mjs), listed with its rack (object-store.mjs objects): one on the round roof, off to a side of the guns' shaft.
// A long hexagonal sidewalk chalk stick with a fixed rear sleeve and paper stripe.
const CHALK = `; Sidewalk chalk
(move 0 .073 0
  (repeat 6 side (rotate z (* side 1.047198)
    (ink (+ 204 (* side 6)) (+ 191 (* side 6)) (+ 162 (* side 6)))
    (quad -.040 .069 -.183 .040 .069 -.183 .040 .069 .555 -.040 .069 .555)
    (ink 247 235 208)
    (tri -.040 .069 .555 .040 .069 .555 0 0 .635)
    (tri .040 .069 -.183 -.040 .069 -.183 0 0 -.183)
    (ink (+ 80 (* side 4)) (+ 63 (* side 3)) (+ 133 (* side 5)))
    (quad -.042 .072 -.125 .042 .072 -.125 .042 .072 .038 -.042 .072 .038)
    (ink 224 148 102)
    (quad -.042 .0725 -.104 .042 .0725 -.104 .042 .0725 -.087 -.042 .0725 -.087)
  )))`;
let chalkModel;
export const chalkGeometry = () => chalkModel ||= sourceGeometry({ name:'Sidewalk chalk', source:CHALK });

const nadeGeometry = new Map();
const nadeCodes = {smoke:'3mv', flash:'5sn', bang:'dwz'};
const nadeShapes = {
  smoke: '(ink 90 167 166) (orb 0 .13 0 .13 8) (ink 151 218 209) (orb .06 .23 0 .09 8)',
  flash: '(ink 230 195 111) (slab -.05 .01 -.05 .05 .31 .05) (slab -.15 .11 -.05 .15 .21 .05) (slab -.05 .11 -.15 .05 .21 .15)',
  bang: '(ink 179 93 71) (slab -.13 0 -.13 .13 .25 .13) (ink 236 157 113) (slab -.145 .09 -.145 .145 .15 .145)',
};
export function nadesFor(room) {
  if (room !== STAGE) return [];
  return NADE_SLOTS.map(({ effect }, index) => {
    if (!nadeGeometry.has(effect)) nadeGeometry.set(effect, sourceGeometry({ name: effect, source: nadeShapes[effect] }));
    return { id: 'house-nade-' + effect, owner: HOUSE, house: true, item: 'throw', effect, first: '$'+nadeCodes[effect], code: nadeCodes[effect],
      x: NADE_TABLE.x + nadeSlotX(index), z: NADE_TABLE.z + NADE_TABLE.depth / 2 - .05, shelf: NADE_TABLE.height,
      version: 1, geometry: nadeGeometry.get(effect) };
  });
}

// Upright aerosol can. The last band is the crimp, above it the nozzle.
export function waveSprays(cycle, held, night = false) {
  const used = new Set(held.map(can => can.sprayColor));
  // Regular courts alternate chalk and paint. Raxball passes twice the
  // wave number, so both advance one step per spray delivery.
  const drop = Math.floor(cycle / 2);
  const start = drop * (night ? 1 : 2) % sprayColors.length;
  const colors = sprayColors.slice(start).concat(sprayColors.slice(0, start))
    .filter(color => !used.has(color)).slice(0, 3);
  const patterns = drop % 2 ? [RAINBOW_CAN, ZEBRA_CAN] : [ZEBRA_CAN, RAINBOW_CAN];
  const pattern = patterns.find(color => !used.has(color));
  const batch = pattern === undefined ? colors : [colors[0], pattern, colors[1]];
  if (night && !used.has(GLOW_INK)) batch[2] = GLOW_INK;
  return batch.map(sprayCan);
}

const sprayModels = new Map();
const zebraBands = [0, 0xffffff, 0, 0xffffff, 0, 0xffffff, 0];
const glowBands = [GLOW_INK, 0x102234, 0x102234, 0x38ff98, 0x102234, 0x102234, GLOW_INK];
function sprayCan(sprayColor) {
  const bands = sprayColor === GLOW_INK ? glowBands :
    sprayColor === RAINBOW_CAN ? RAINBOW : sprayColor === ZEBRA_CAN ? zebraBands : null;
  const channels = c => [c >> 16, c >> 8 & 255, c & 255];
  const rgb = channels(bands?.[0] ?? sprayColor);
  const stripes = bands ? bands.map((c,i) => {
    const lo = (.02 + i*.035).toFixed(3), hi = (.055 + i*.035).toFixed(3);
    return `(ink ${channels(c).join(' ')}) (slab -.079 ${lo} -.079 .079 ${hi} .079)`;
  }).join(' ') : '';
  const shade = rgb.map(c => `(+ ${Math.floor(c*.50)} (* ${(c*.07).toFixed(2)} i))`).join(' ');
  const shine = rgb.map(c => Math.round(c*.46+135)).join(' ');
  if (!sprayModels.has(sprayColor)) sprayModels.set(sprayColor, sourceGeometry({name:'Spray paint',source:`
    (repeat 8 i (rotate y (* i .785398)
      (ink ${shade})
      (quad -.033 0 .078 .033 0 .078 .033 .282 .078 -.033 .282 .078)
      (ink 205 222 229)
      (tri -.033 .282 .078 .033 .282 .078 0 .349 0)))
    ${stripes}
    (repeat 2 j (rotate y (* j 3.141593)
      (ink ${shine})
      (quad -.021 .016 .081 -.011 .016 .081 -.006 .272 .081 -.016 .272 .081)
      (ink 255 255 250)
      (quad .014 .202 .082 .018 .227 .082 .014 .252 .082 .010 .227 .082)
      (quad -.003 .227 .082 .014 .223 .082 .031 .227 .082 .014 .231 .082)))
    (ink 48 48 62) (slab -.025 .319 -.025 .025 .339 .025)
    (ink ${rgb.join(" ")}) (slab -.021 .333 -.021 .021 .372 .021)
    (ink 36 27 53) (slab -.01 .344 .021 .01 .361 .03)`}));
  return {id:'house-spraypaint',owner:HOUSE,house:true,item:'spraypaint',x:-2.2,z:-1.2,
    sprayColor,geometry:sprayModels.get(sprayColor),version:1};
}

export function sprayFor(room) {
  return room === STAGE ? [sprayCan(sprayColors[0])] : [];
}

const chalkNames = ['cream', 'coral', 'gold', 'mint', 'sky', 'lilac', 'rose'];
export function chalkFor(room) {
  if (room !== STAGE) return [];
  // Keep the cream pickup at its original spot and leave the trampoline entrance clear.
  const columns = [0, 1, 2, -1, -.5, .5, 1.5];
  return chalkNames.map((name, i) => ({
    id: i ? 'house-chalk-stage-' + name : 'house-chalk-stage',
    owner: HOUSE, house: true, item: 'chalk', chalkColor: CHALK_COLORS[i],
    x: -4.2 + columns[i] * 1.25, z: 4.6 + (i >= 4 ? 1.55 : 0),
    first: '$vwh', geometry: { ...chalkGeometry(), name: name + ' chalk' }, version: 2, code: 'vwh',
  }));
}
export const wearableCodes = Object.freeze({wings:WING_CODE, phones:'78n'});
export function wingsFor(room) {
  if (room !== STAGE) return [];
  return [{ id: 'house-wings-stage', x: 4, z: -4, owner: HOUSE, item: 'wings', effect: null, house: true, version: 1, code: wearableCodes.wings, first: '$' + wearableCodes.wings,
    geometry: wingsGeometry ||= sourceGeometry({ name: 'Wings', source: WINGS }) }];
}
// 🎧 The roof's headphones: a pair of each colour on the gear table (stage-furniture.mjs GEAR_TABLE), at its front edge where a body walking up takes one.
export function phonesFor(room) {
  if (room !== STAGE) return [];
  phonesGeometry ||= sourceGeometry({ name: 'Headphones', source: PHONES });
  return PHONE_INKS.map((_, i) => ({ id: 'house-phones-' + (i + 1), owner: HOUSE, house: true, item: 'phones', tint: i + 1, effect: null, version: 1, code: wearableCodes.phones, first: '$' + wearableCodes.phones,
    x: GEAR_TABLE.x + gearSlotX(i), z: GEAR_TABLE.z + GEAR_TABLE.depth / 2 - .14, shelf: GEAR_TABLE.height, geometry: phonesGeometry }));
}
export const isHouse = (id) => typeof id === 'string' && id.startsWith('house-');
