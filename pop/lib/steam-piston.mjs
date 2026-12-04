// A piston stroke pushes air past a flexible flap. All levels are synth units.
import { pistonLiquid } from "./piston-liquid.mjs";

import { rattleTray } from "./piston-aftermath.mjs";
import { pistonRooms, recordPistonRoom } from "./piston-room.mjs";

export function steamPiston({ voice = "piston", pressure = 0.78, flap = 0.4, wet = 0.7, viscosity = 0.6, seed = 1, tail, aftermath = !!tail, room = { rail: "tunnel", rocket: "hangar", piston: "workshop" }[voice] } = {}) {
  if (!["piston", "rail", "rocket"].includes(voice)) throw new RangeError("voice must be piston, rail or rocket");
  if (tail !== undefined && !["pipes", "grate"].includes(tail)) throw new RangeError("tail must be pipes or grate");
  if (room !== "dry" && !Object.hasOwn(pistonRooms, room)) throw new RangeError("room must be tunnel, hangar, workshop or dry");
  for (const [name, value] of Object.entries({ pressure, flap, wet, viscosity })) {
    if (!Number.isFinite(value) || value < 0 || value > 1) {
      throw new RangeError(`${name} must be between 0 and 1`);
    }
  }

  const sr = 48_000;
  // [start, stroke length, push]. The last stroke holds long enough to sputter out.
  const strokes = voice === "rail" ? [[0.06, 0.12, 1]] : voice === "rocket" ? [[0.06, 0.95, 1]] : [
    [0.06, 0.18, 0.9],
    [0.75, 0.08, 0.9], [0.92, 0.08, 0.95], [1.09, 0.08, 1],
    [1.65, 0.54, 1],
  ];
  const sourceSeconds = voice === "piston" ? 2.55 : voice === "rocket" ? 1.65 : 1.15;
  const dry = new Float32Array(Math.round((sourceSeconds + (tail ? 2.4 : aftermath ? 1.2 : 0)) * sr));
  const side = aftermath ? new Float32Array(dry.length) : null;
  const sceneSeed = seed;
  let firstOpening = -1, impact = 0, lowBody = 0, lowSpeed = 0;
  let coverLoad = 0, maxLoad = 0, releaseAt = -1;
  const coverSlew = 1 - Math.exp(-1 / (sr * 0.042));
  const impactDecay = Math.exp(-1 / (sr * 0.04));
  const slew = (hz) => 1 - Math.exp(-2 * Math.PI * hz / sr);
  const flapSlew = slew(280 + 700 * flap);
  const bodySlew = slew(120 + 75 * flap);
  const dcSlew = slew(32);
  const airSlew = slew(2700);
  let stored = 0, lifted = false, gap = 0, body = 0, air = 0, dc = 0;
  const liquid = pistonLiquid(sr, viscosity, seed ^ 0x55aa);
  const exhaustSlew = slew(320);
  const plumeDecay = Math.exp(-1 / (sr * (voice === "rocket" ? 0.16 : 0.085)));
  let plume = 0;
  let exhaust = 0, bore = 0, boreSpeed = 0;
  let railPhase = 0, ring = 0, lastDrive = 0;
  const railDecay = Math.exp(-1 / (0.17 * sr));
  let stroke = 0, openings = 0;

  for (let i = 0; i < dry.length; i++) {
    const t = i / sr;
    if (stroke + 1 < strokes.length && t >= strokes[stroke + 1][0]) stroke++;
    const [start, length, push] = strokes[stroke];
    const age = (t - start) / length;
    const drive = age >= 0 && age < 1 ? pressure * push * Math.min(1, (t - start) / 0.003) * (1 - age ** 2) : 0;

    // It takes more pressure to lift the flap than to hold it open.
    if (!lifted && stored >= 0.22 + 0.14 * flap) {
      lifted = true;
      openings++;
      if (firstOpening < 0) {
        firstOpening = i;
        impact = drive;
      }
    } else if (lifted && stored <= 0.09) {
      lifted = false;
    }
    gap += flapSlew * (Number(lifted) - gap);
    const flow = gap * Math.sqrt(stored);
    stored = Math.max(0, stored + (drive * 25 - flow * (85 + 50 * flap) - 4 * stored) / sr);

    seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
    const noise = seed / 0x80000000 - 1;
    air += airSlew * (noise - air);
    body += bodySlew * (flow - body);
    // The rocket bleeds past the flap during the whole stroke.
    const jet = flow + (voice === "rocket" ? 0.8 * drive : 0);
    exhaust += exhaustSlew * (noise - exhaust);
    boreSpeed += ((jet - bore) * (2 * Math.PI * 86) ** 2 - 65 * boreSpeed) / sr;
    bore += boreSpeed / sr;
    plume = Math.max(jet, plume * plumeDecay);
    const breath = plume * (0.8 * air + 2.4 * exhaust);
    let sound = 1.35 * bore + 0.8 * body + 0.52 * flow + breath;
    if (aftermath) {
      coverLoad += coverSlew * (jet - coverLoad);
      maxLoad = Math.max(maxLoad, coverLoad);
      // The rushing jet props up the rocket's cover until the flow subsides.
      if (releaseAt < 0 && maxLoad > 0.05 && coverLoad < 0.4 * maxLoad) releaseAt = i;
      impact *= impactDecay;
      // A low shell mode carries the initial knock and the rocket's turbulent air.
      const load = impact * 3.5 + (voice === "rocket" ? 5 * plume * exhaust : 0);
      const hz = voice === "rail" ? 68 : 56;
      lowSpeed += ((load - lowBody) * (2 * Math.PI * hz) ** 2 - 32 * lowSpeed) / sr;
      lowBody += lowSpeed / sr;
      sound = 0.56 * sound + lowBody;
    }
    if (wet > 0) sound += (aftermath ? 0.24 : 1) * wet * liquid(jet);
    if (voice === "rail") {
      // An electronic snap excites inharmonic partials that bend down together.
      ring = railDecay * ring + Math.max(0, drive - lastDrive);
      railPhase += 2 * Math.PI * (260 + 1800 * ring * ring) / sr;
      sound += (aftermath ? 0.35 : 1) * ring * (Math.sin(railPhase) + 0.5 * Math.sin(2.67 * railPhase) + 0.24 * Math.sin(4.17 * railPhase));
    }
    lastDrive = drive;
    dc += dcSlew * (sound - dc);
    dry[i] = sound - dc;
  }
  if (aftermath && firstOpening >= 0) {
    const release = voice === "rocket" && releaseAt >= 0 ? releaseAt : firstOpening;
    const kick = Math.min(1.25, Math.sqrt(pressure * maxLoad) * 1.6);
    rattleTray(dry, side, sr, release / sr, kick, sceneSeed, tail, firstOpening / sr);
  }
  return { sr, ...recordPistonRoom(dry, sr, room, side), openings, room };
}
