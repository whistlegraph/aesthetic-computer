export const TRAINING = 'drone-training';
export const TRAINING_THEME = 'scheme-theme:scroll';
export const TRAINING_GUN = 'house-smg-stage';
export const WEAPONS = {SMG:TRAINING_GUN, Pistol:'house-gun-stage', Shotgun:'house-shotgun-stage', Railgun:'house-railgun-stage'};
export const trainingWeapon = it => it.rail ? 'Railgun' : it.scatter ? 'Shotgun' : it.auto ? 'SMG' : 'Pistol';
export const trainingLoan = weapon => 'training-loan-'+weapon.toLowerCase();
export const RULES = ['Any hit','While moving','Thrown finish'];
export function trainingOptions({weapon='SMG',goal=3,rule=RULES[0]} = {}) {
  if (!Object.hasOwn(WEAPONS,weapon) || !Number.isInteger(goal) || goal<1 || goal>99 || !RULES.includes(rule)) return null;
  return {weapon,goal,rule};
}
export const trainerRows = snap => snap?.practiceDrone ? [snap.practiceDrone] : snap?.friendlyDrones || snap?.heads || [];
