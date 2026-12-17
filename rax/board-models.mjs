// Each published KidLisp object and each in-game mesh use these same model parts.
import { isRollerSkates } from './monowheel.mjs';
import { SKATE } from './skateboard.mjs';
import { sourceFrame, sourceGeometry } from './object-language.mjs';
import { objectSkin, setSkin } from './skin.mjs';

// 🛞 After the Onewheel XR: one wide kart tyre through the middle of a board,
// two rails (in the board's colour, violet in turbo) at axle height from nose
// to tail, a footpad each side of the wheel
// (the front one in two halves, as the XR's sensor pad is), bumpers on the
// ends with the lamp bars in them, white ahead and red behind.
const monoTire = `(ink 30 31 36)
(repeat 5 block (rotate x (* block 1.256637) (slab -.165 .13 -.092 .165 .28 .092)))
(ink 47 48 56)
(repeat 5 block (rotate x (+ .628319 (* block 1.256637)) (slab -.165 .13 -.092 .165 .28 .092)))
(repeat 2 side (move (+ -.168 (* side .336)) 0 0
  (ink 40 40 47)
  (scale .1 1 1 (orb 0 0 0 .2 6))
  (ink 184 186 193)
  (move (* .012 (- (* side 2) 1)) 0 0 (scale .1 1 1 (orb 0 0 0 .075 6)))
  (ink 205 65 117)
  (repeat 3 mark (rotate x (* mark 2.094395) (slab -.02 .085 -.014 .02 .15 .014)))))`;
const monoDeck = `(ink 205 65 117)
(slab -.225 -.03 -.66 -.19 .034 .66)
(slab .19 -.03 -.66 .225 .034 .66)
(ink 52 53 61)
(slab -.19 -.022 -.66 .19 .03 -.31)
(slab -.19 -.022 .31 .19 .03 .66)
(ink 28 28 33)
(slab -.225 .034 -.66 .225 .087 -.31)
(slab -.225 .034 .31 -.006 .087 .66)
(slab .006 .034 .31 .225 .087 .66)
(ink 40 41 48)
(slab -.225 -.03 -.71 .225 .06 -.66)
(slab -.225 -.03 .66 .225 .06 .71)
(ink 238 247 252)
(slab -.15 0 .708 .15 .034 .716)
(ink 239 57 66)
(slab -.15 0 -.716 .15 .034 -.708)`;
// @jeffrey's underside graphic is also part of the immutable KidLisp score.
export const SKATE_PAINTING = '#yig';
export const SKATE_AXLES = [-SKATE.axle, SKATE.axle];
const skateTruck = `; #surface metal
  (ink 151 159 169) (slab -.050 .080 -.061 .050 .091 .061)
  (ink 171 177 182) (capsule 0 .077 .040 0 .010 .008 .034 5)
  (ink 180 188 195) (capsule -.107 0 0 .107 0 0 .040 6)
  (ink 99 107 118) (slab -.155 -.008 -.008 .155 .008 .008)
  (ink 191 194 199) (capsule 0 .075 -.037 0 .015 -.013 .014 5)
; #surface plain
(ink 168 76 45) (rotate x -.36 (slab -.021 .035 -.036 .021 .065 -.006))`;
const skateWheels = `(repeat 2 side (move (+ -.125 (* side .25)) 0 0
  (ink 231 219 185) (capsule -.019 0 0 .019 0 0 .14 8)
  (ink 217 204 172) (rotate z (/ pi 2) (scale 1 .48 1 (orb 0 0 0 .07 6)))
  ; #surface metal
  (ink 100 109 118)
    (move (+ -.032 (* side .064)) 0 0 (scale .29 1 1 (orb 0 0 0 .026 4)))))`;
const skateDeck = `(ink 203 156 98) (slab -.148 .094 -.34 .148 .112 .34)
(ink 47 46 52) (slab -.147 .111 -.34 .147 .118 .34)
(repeat 2 end (rotate y (* end pi)
  (move 0 .103 .34 (rotate x -.33
    (ink 203 156 98) (scale 1 .075 .94 (orb 0 0 0 .148 8))
    (ink 47 46 52) (move 0 .009 0 (scale 1 .058 .94 (orb 0 0 0 .146 6)))))))
(ink 100 40 30) (quad -.148 .0935 -.34 .148 .0935 -.34 .148 .0935 .34 -.148 .0935 .34)
(ink white)
; #surface ${SKATE_PAINTING}
  (quad .146 .0928 -.12 -.146 .0928 -.12 -.146 .0928 .12 .146 .0928 .12)
; #surface plain`;

export const BOARD_ASSETS = {
  monowheel: {
    code: '6oj',
    name: 'Monowheel',
    radius: 0.28,
    axles: [0],
    tire: monoTire,
    deck: monoDeck,
  },
  skateboard: {
    code: 'm9o',
    name: 'Frog Skateboard',
    radius: .07,
    axles: SKATE_AXLES,
    tire: skateTruck + '\n' + skateWheels,
    deck: skateDeck,
  },
};
export function boardSource(type) {
  const a = BOARD_ASSETS[type];
  return (
    '; ' +
    a.name +
    '\n(move 0 ' +
    a.radius +
    ' 0\n' +
    a.deck +
    '\n' +
    a.axles.map((z) => '(move 0 0 ' + z + '\n' + (type === 'skateboard' && z > 0 ? '(rotate y pi\n' + a.tire + ')' : a.tire) + '\n)').join('\n') +
    '\n)'
  );
}
const meshes = new Map();
function axleMesh(name, source) {
  const shape = sourceGeometry({ name, source: `(move 0 2 0\n${source}\n)` });
  const frame = sourceFrame(shape, 0), local = frame.vertices, mesh = local.slice();
  for (let i = 1; i < mesh.length; i += 6) mesh[i] -= 2;
  const skin = objectSkin(frame);
  if (skin) setSkin(mesh, skin);
  return mesh;
}

export function skateboardTruck() {
  return axleMesh('Truck', skateTruck);
}

export function boardMeshes(type, turbo) {
  const key = type + (turbo ? '-turbo' : '');
  if (!meshes.has(key)) {
    const asset = BOARD_ASSETS[type];
    const part = source => axleMesh(asset.name, turbo ? source.replaceAll('205 65 117', '174 83 250') : source);
    meshes.set(key, { deck: part(asset.deck), tire: part(asset.tire) });
  }
  return meshes.get(key);
}

// The room already replicates the vehicle id, pose and rider together in its bike tuple.
export function boardObject(row, type, eyeHeight) {
  if (!row || row[5] >= 0) return null;
  const [id, x, riderY, z, yaw, rider] = row,
    asset = isRollerSkates(id) ? {name:'Roller skates'} : BOARD_ASSETS[type] || {name:'Cabin hoverbike',code:'te7'};
  const base = riderY - eyeHeight,
    angle = (yaw * Math.PI) / 180;
  const length = isRollerSkates(id) ? .22 : !type ? 1.15 : type === 'monowheel' ? .71 : .56, width = isRollerSkates(id) ? .28 : type ? .23 : .38;
  const dx = Math.abs(Math.sin(angle)) * length + Math.abs(Math.cos(angle)) * width;
  const dz = Math.abs(Math.cos(angle)) * length + Math.abs(Math.sin(angle)) * width;
  const yMin=type ? base : base-.65;
  const yMax=base+(isRollerSkates(id) ? .41 : !type ? 1.88 : type==='monowheel' ? asset.radius*2 : .22);
  return {
    id,
    vehicle: true,
    rider,
    code: asset.code,
    name: asset.name,
    x,
    y: (yMin + yMax) / 2,
    z,
    box: {
      xMin: x - dx,
      xMax: x + dx,
      yMin,
      yMax,
      zMin: z - dz,
      zMax: z + dz,
    },
  };
}
