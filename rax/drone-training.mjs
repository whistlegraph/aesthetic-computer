export const TRAINING = 'drone-training';
// Older open clients can still load the scroll renderer across a release.
export const TRAINING_THEME = 'scheme-theme:scroll';
export const TRAINING_SIGN_IN = 'Sign in to train';
export const TRAINING_GUN = 'house-smg-stage';
export const WEAPONS = {SMG:TRAINING_GUN, Pistol:'house-gun-stage', Shotgun:'house-shotgun-stage', Railgun:'house-railgun-stage'};
export const trainingWeapon = it => it.rail ? 'Railgun' : it.scatter ? 'Shotgun' : it.auto ? 'SMG' : 'Pistol';
export const trainingLoan = weapon => 'training-loan-'+weapon.toLowerCase();
export function trainingOptions({weapon='SMG',goal=3} = {}) {
  if (!Object.hasOwn(WEAPONS,weapon) || !Number.isInteger(goal) || goal<1 || goal>99) return null;
  return {weapon,goal};
}
export const trainerRows = snap => snap?.practiceDrone ? [snap.practiceDrone,...(snap.friendlyDrones || [])] : snap?.friendlyDrones || snap?.heads || [];

export const isSchemeDrone = kind => kind==='practice-drone' || kind==='friendly-drone';
export const isThreat = (kind,training) => !isSchemeDrone(kind) || (kind==='practice-drone' && training?.phase==='attack');
