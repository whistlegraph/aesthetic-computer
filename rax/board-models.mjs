// Each published KidLisp object and each in-game mesh use these same model parts.
import { sourceFrame, sourceGeometry } from './object-language.mjs';

const monoTire = `(ink 34 35 41)
(scale .62 1 1 (orb 0 0 0 .28 8))
(ink 67 67 76)
(repeat 10 tread (rotate x (* tread .628319) (slab -.11 .245 -.045 .11 .278 .045)))
(repeat 2 side (move (+ -.155 (* side .31)) 0 0
  (ink 184 186 193)
  (scale .12 1 1 (orb 0 0 0 .18 6))
  (ink 50 49 58)
  (move (* .009 (- (* side 2) 1)) 0 0 (scale .13 1 1 (orb 0 0 0 .15 6)))
  (ink 205 65 117)
  (repeat 5 spoke (rotate x (* spoke 1.256637) (slab -.017 .018 -.012 .017 .148 .012)))))`;
const monoDeck = `(ink 205 65 117)
(slab -.22 .017 -.70 .22 .066 -.23)
(slab -.22 .017 .23 .22 .066 .70)
(ink 39 39 46)
(slab -.22 .066 -.70 .22 .087 -.23)
(slab -.22 .066 .23 .22 .087 .70)
(ink 238 247 252)
(slab -.16 .033 .695 .16 .066 .706)
(ink 239 57 66)
(slab -.16 .033 -.706 .16 .066 -.695)`;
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
    const part = (source) =>
      sourceFrame(
        sourceGeometry({
          name: asset.name,
          source: turbo ? source.replaceAll('205 65 117', '174 83 250') : source,
        }),
        0
      ).vertices;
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
