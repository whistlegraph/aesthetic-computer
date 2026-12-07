// Each published KidLisp object and each in-game mesh use these same model parts.
import { sourceFrame, sourceGeometry } from './object-language.mjs';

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
const skateTire = `(repeat 2 side (move (+ -.165 (* side .33)) 0 0
  (ink 234 200 129) (scale .68 1 1 (orb 0 0 0 .083 6))
  (ink 81 56 44) (scale .78 1 1 (orb 0 0 0 .046 5))))
(ink 155 173 185)
(slab -.152 -.012 -.016 .152 .012 .016)`;
const skateDeck = `(ink 200 116 66)
(slab -.18 .05 -.43 .18 .09 .43)
(rotate x -.19 (slab -.17 .12 .37 .17 .16 .55))
(rotate x .19 (slab -.17 .12 -.55 .17 .16 -.37))
(ink 34 36 43)
(slab -.18 .09 -.43 .18 .106 .43)
(ink 72 188 175)
(slab -.15 .108 -.32 .15 .113 -.29)`;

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
    code: 'mq3',
    name: 'Skateboard',
    radius: 0.083,
    axles: [-0.3, 0.3],
    tire: skateTire,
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
    a.axles.map((z) => '(move 0 0 ' + z + '\n' + a.tire + '\n)').join('\n') +
    '\n)'
  );
}
const meshes = new Map();
export function boardMeshes(type, turbo) {
  const key = type + (turbo ? '-turbo' : '');
  if (!meshes.has(key)) {
    const asset = BOARD_ASSETS[type];
    // A part is drawn about its axle, so it reaches below y = 0, and a source
    // that does is lifted to stand on the ground (`fitSource`). That put the
    // wheel a radius above its board. Compile it raised, then set it back down.
    const RAISE = 2;
    const part = (source) => {
      const made = Float64Array.from(
        sourceFrame(
          sourceGeometry({
            name: asset.name,
            source: `(move 0 ${RAISE} 0\n${turbo ? source.replaceAll('205 65 117', '174 83 250') : source}\n)`,
          }),
          0
        ).vertices
      );
      for (let i = 1; i < made.length; i += 6) made[i] -= RAISE;
      return made;
    };
    meshes.set(key, { deck: part(asset.deck), tire: part(asset.tire) });
  }
  return meshes.get(key);
}

// The room already replicates the vehicle id, pose and rider together in its bike tuple.
export function boardObject(row, type, eyeHeight) {
  if (!row || row[5] >= 0) return null;
  const [id, x, riderY, z, yaw, rider] = row,
    asset = BOARD_ASSETS[type] || {name:'Cabin hoverbike',code:'te7'};
  const base = riderY - eyeHeight,
    angle = (yaw * Math.PI) / 180;
  const length = !type ? 1.15 : type === 'monowheel' ? .71 : .56, width = type ? .23 : .38;
  const dx = Math.abs(Math.sin(angle)) * length + Math.abs(Math.cos(angle)) * width;
  const dz = Math.abs(Math.cos(angle)) * length + Math.abs(Math.sin(angle)) * width;
  const yMin=type ? base : base-.65;
  const yMax=base+(!type ? 1.88 : type==='monowheel' ? asset.radius*2 : .22);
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
