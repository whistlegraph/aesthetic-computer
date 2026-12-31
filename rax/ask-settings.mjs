import { codeFiles, regression } from './ask-code.mjs';

// A single setting can be applied deterministically.
// The server and the worker use the same ranges and units.
// Keep the old stone declarations readable for a release being verified.
const stones = new Map([
  [23.12, 'const garden = stoneScreen(-6,-11,{x:-6.176,y:3.413,z:-11.792},-152.3,20.5,1.67);'],
  [26.53, 'const garden = stoneScreen(-12,-4,{x:-12.834,y:3.424,z:-3.919},-106.75,13.7,1.46);'],
]);
// Horizontal distance from the rotating Oskie panel to POOL_PANEL, in metres.
const seats = new Map([
  [23.2, 'const yaw = -152.3, angle = yaw*Math.PI/180, width = 1.12, cut = 14;'],
  [26.51, 'const yaw = -106.75, angle = yaw*Math.PI/180, width = 1.12, cut = 14;'],
]);
export const settings = new Map([
  ['garden', { name:'Garden gap', file:'bowl-walk.mjs', unit:'m', choices:[...seats.keys()] }],
  ['radius', { name:'Radio radius', file:'radio-field.mjs', unit:'m', min:1, max:15, prefix:'export const RADIO_RADIUS = ' }],
  ['chalk', { name:'Chalk reach', file:'skate-bowl.mjs', unit:'m', min:1, max:9, prefix:'export const BOWL_CHALK_REACH = ' }],
  ['spray', { name:'Spray reach', file:'skate-bowl.mjs', unit:'m', min:1, max:12, prefix:'export const SPRAY_REACH = ' }],
  ['speed', { name:'Skate speed', file:'skateboard.mjs', unit:'m/s', min:10, max:32, prefix:'  pushTop: ' }],
  ['kick', { name:'Skate kick', file:'skateboard.mjs', unit:'m/s', min:1, max:5, prefix:'  kick: ' }],
]);

// Ranges are absolute so repeated requests cannot walk a value outside
// the playable range. This table addresses gameplay declarations only.
for (const [key,name,unit,min,max] of [
  ['pushRate','Push rate','Hz',1,6], ['pushAccel','Skate acceleration','m/s2',15,48],
  ['cruiseCadence','Push cadence','s',.25,1], ['roll','Rolling resistance','m/s2',.03,.5],
  ['drag','Skate drag','',.02,.12], ['looseDrag','Loose board drag','',.25,.9],
  ['brake','Skate braking','m/s2',2,12], ['pump','Skate pump','',.1,.6],
  ['airTurn','Air turn','deg/s',90,360], ['kickturn','Kickturn','deg/s',120,420],
  ['pop','Ollie boost','m/s',.5,3], ['flip','Flip duration','s',.18,.75],
  ['wind','Ollie crouch','s',.2,.8], ['slide','Skate slide','m/s2',6,22],
  ['bail','Bail recovery','s',.25,1.2], ['lift','Lip lift','m/s',1,4],
]) settings.set(key,{name,unit,min,max,file:'skateboard.mjs',prefix:'  '+key+': '});
for (const [key,name,unit,min,max,prefix] of [
  ['motor','Monowheel motor','m/s2',16,48,'const MOTOR = '],
  ['rolling','Monowheel roll','m/s2',.5,3,'const ROLL = '],
  ['wheelPump','Monowheel pump','',10,30,'const PUMP = '],
  ['wheelJump','Monowheel jump','m/s',5,10,'  jumpVelocity: '],
]) settings.set(key,{name,unit,min,max,file:'monowheel.mjs',prefix});
settings.set('chalkLength',{name:'Chalk length',unit:'m',min:12,max:96,
  file:'bowl-chalk.mjs',prefix:'export const CHALK_METRES = '});
settings.set('spacing',{name:'Trail spacing',unit:'m',min:.1,max:.5,
  file:'chalk-trail.mjs',prefix:'const spacing = '});

// Palette slots are one-based in the game. A six-digit RGB value can
// replace exactly one existing swatch, never the declaration around it.
for (const [key,name,file,prefix,count] of [
  ['stone','Stone','flagstones.mjs','const palette = [',6],
  ['chalkColor','Chalk','bowl-chalk.mjs','export const CHALK_COLORS = Object.freeze([',7],
  ['rainbow','Rainbow','skate-bowl.mjs','export const RAINBOW = [',7],
  ['pearl','Water pearl','water-motion.mjs','const pearl = [',8],
  ['waterSpray','Water spray','water-motion.mjs','const spray = [',8],
]) for (let i=0;i<count;i++) {
  settings.set(key+(i+1),{name:name+' color '+(i+1),file,prefix,index:i,count,unit:'RGB'});
}

function valid(setting,n) {
  if (setting.unit === 'RGB') return typeof n === 'string' && /^#[0-9a-f]{6}$/.test(n);
  if (!Number.isFinite(n) || Math.round(n*100)/100 !== n) return false;
  return setting.choices ? setting.choices.includes(n) : n >= setting.min && n <= setting.max;
}

export function describeChange(change,files) {
  if (change?.key === 'code') {
    if (codeFiles(files)) {
      const tests = files.filter(regression).length, modules = files.length-tests;
      return {name:'Gameplay code',values:modules+' module'+(modules === 1 ? '' : 's')+' + '+(tests === 1 ? 'test' : tests+' tests')};
    }
    return;
  }
  const setting = settings.get(change?.key);
  const legacy = change?.key === 'garden' && stones.has(change.from) && stones.has(change.to);
  if (!setting || files.length !== 1 || files[0] !== setting.file ||
      (!legacy && (!valid(setting,change.from) || !valid(setting,change.to))) || change.from === change.to) return;
  const values = change.from+' to '+change.to;
  if (setting.unit === 'RGB') return { name:setting.name,values,colors:[change.from,change.to] };
  return { name:setting.name, values:setting.unit ? values+' '+setting.unit : values };
}

// Match a single existing declaration. If it was moved, rewritten or
// duplicated upstream the next proposal must wait for a human.
function declaration(source,key) {
  const setting = settings.get(key);
  if (!setting) return;
  const lines = source.split('\n'), {prefix} = setting;
  const matches = lines.flatMap((line,i) => (key === 'garden' ? /^const (garden|yaw) = /.test(line) : line.startsWith(prefix)) ? [i] : []);
  if (matches.length !== 1) return;
  const [i] = matches, line = lines[i];
  if (key === 'garden') {
    const layout = line.startsWith('const garden') ? stones : seats;
    if (layout === seats && (!lines.includes('  x:13.39*Math.sin(angle), y:3.35, z:13.39*Math.cos(angle), yaw, pitch:13.6,') ||
        !lines.includes('const radio = stoneScreen(11,0,{x:13.333,y:3.12,z:.62},87.4,16,1.66,.06,-.12);'))) return;
    const value = [...layout].find(([,row]) => row === line)?.[0];
    if (value) return {value,lines,i,replace:to => layout.get(to)};
    return;
  }
  if (setting.unit === 'RGB') {
    const list = line.slice(prefix.length).split(']')[0];
    if (!line.includes(']') || !/^\s*0x[\da-f]{6}(?:,\s*0x[\da-f]{6})*\s*$/i.test(list)) return;
    const colors = [...list.matchAll(/0x([\da-f]{6})/gi)];
    if (colors.length !== setting.count) return;
    const color = colors[setting.index], at = prefix.length+color.index+2;
    return {value:'#'+color[1].toLowerCase(),lines,i,
      replace:to => line.slice(0,at)+to.slice(1)+line.slice(at+6)};
  }
  const number = /^(?:\d+(?:\.\d+)?|\.\d+)(?=[,;])/.exec(line.slice(prefix.length))?.[0];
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
