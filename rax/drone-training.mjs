// The last hit earns the point. Each player advances through the drills independently.
export const TRAINING = 'drone-training';
export const TRAINING_GUN = 'house-smg-stage';
export const DRILLS = [
  { label: 'Down drones', goal: 3, counts: () => true },
  { label: 'Finish while moving', goal: 2, counts: p => Math.hypot(p.vx || 0,p.vz || 0) >= 2 },
  { label: 'Finish with a throw', goal: 1, counts: (p, thrown) => thrown },
];
export const drillFor = round => DRILLS[round % DRILLS.length];
