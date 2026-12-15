// The worker proposes one setting. Only this code supplies source text.
// The server and the worker use the same ranges and units.
const seats = new Map([
  [23.12, 'const garden = stoneScreen(-6,-11,{x:-6.176,y:3.413,z:-11.792},-152.3,20.5,1.67);'],
  [26.53, 'const garden = stoneScreen(-12,-4,{x:-12.834,y:3.424,z:-3.919},-106.75,13.7,1.46);'],
]);
export const settings = new Map([
  ['garden', { name:'Garden gap', file:'bowl-walk.mjs', unit:'m', choices:[...seats.keys()] }],
  ['radius', { name:'Radio radius', file:'radio-field.mjs', unit:'m', min:1, max:15, prefix:'export const RADIO_RADIUS = ' }],
  ['chalk', { name:'Chalk reach', file:'skate-bowl.mjs', unit:'m', min:1, max:9, prefix:'export const BOWL_CHALK_REACH = ' }],
  ['spray', { name:'Spray reach', file:'skate-bowl.mjs', unit:'m', min:1, max:12, prefix:'export const SPRAY_REACH = ' }],
  ['speed', { name:'Skate speed', file:'skateboard.mjs', unit:'m/s', min:10, max:32, prefix:'  pushTop: ' }],
  ['kick', { name:'Skate kick', file:'skateboard.mjs', unit:'m/s', min:1, max:5, prefix:'  kick: ' }],
]);

function valid(setting,n) {
  if (!Number.isFinite(n) || Math.round(n*100)/100 !== n) return false;
  return setting.choices ? setting.choices.includes(n) : n >= setting.min && n <= setting.max;
}

export function describeChange(change,files) {
  const setting = settings.get(change?.key);
  if (!setting || files.length !== 1 || files[0] !== setting.file ||
      !valid(setting,change.from) || !valid(setting,change.to) || change.from === change.to) return;
  return { name:setting.name, values:change.from+' to '+change.to+' '+setting.unit };
}

// Match a single existing declaration. If it was moved, rewritten or
// duplicated upstream the next proposal must wait for a human.
function declaration(source,key) {
  const setting = settings.get(key);
  if (!setting) return;
  const lines = source.split('\n'), {prefix} = setting;
  const matches = lines.flatMap((line,i) => line.startsWith(prefix ?? 'const garden = ') ? [i] : []);
  if (matches.length !== 1) return;
  const [i] = matches, line = lines[i];
  if (key === 'garden') {
    const value = [...seats].find(([,row]) => row === line)?.[0];
    if (value) return {value,lines,i,replace:to => seats.get(to)};
    return;
  }
  const number = /^\d+(?:\.\d+)?(?=[,;])/.exec(line.slice(prefix.length))?.[0];
  if (!number || !valid(setting,Number(number))) return;
  return {value:Number(number),lines,i,replace:to => prefix + to + line.slice(prefix.length+number.length)};
}

export function currentSetting(source,key) {
  return declaration(source,key)?.value;
}

export function editSetting(source,key,to) {
  const row = declaration(source,key);
  if (!row) return;
  const change = {key,from:row.value,to};
  if (!describeChange(change,[settings.get(key).file])) return;
  const {lines,i,replace} = row;
  lines[i] = replace(to);
  return { source:lines.join('\n'), change };
}
