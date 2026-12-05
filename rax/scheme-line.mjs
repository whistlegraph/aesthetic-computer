import { smallSpanWidth, THEME } from './highlight.mjs';
import { HZ } from './world.mjs';

// Pixel emoji share the HUD's grid on the FF1 and in browsers.
const icons = {
  drone: ['xx   xx',' x   x ','  xxx  ',' x o x ','  xxx  ',' x   x ','xx   xx'],
  parcel: [' xxxxx ','xxxooxx','xxxooxx','xxxxxxx','xxxxxxx','xxxxxxx',' xxxxx '],
  trophy: [' xxxxx ','xxoooxx',' xooox ','  xxx  ','   x   ','   x   ',' xxxxx '],
  broken: [' xx xx ','xxxxoxx','xxxoxxx',' xxoxx ','  xox  ','   x   ','       '],
};
const phases = {
  approach: ['approach', 'Meet', 0x83c6ff, 'drone'],
  giving: ['handoff', 'Take', 0xffdd79, 'parcel'],
  resupply: ['resupply', 'Refill', 0xffdd79, 'parcel'],
  positioning: ['moving', 'Find', 0xffae72, 'drone'],
  rebuild: ['rebuild', 'Wait for', 0xd5a7ff, 'drone'],
  attack: ['attack', 'Gib', 0xff9993, 'drone'],
};
const outcomes = {won:'Won',failed:'Lost',interrupted:'Interrupted',finished:'Finished'};

export function schemeHeadline(run, result, heldGun) {
  if (result) return {phase:outcomes[result] || 'Finished',action:'Free skate',color:result==='won'?0x89eda7:0xffafa0,icon:result==='won'?'trophy':'broken'};
  const [phase,verb,color,icon]=phases[run.phase] || phases.attack;
  const needsGun=run.phase==='attack' && !heldGun;
  const object=needsGun || ['giving','resupply'].includes(run.phase) ? run.weapon : run.name;
  return {phase,action:(needsGun?'Pick up':verb)+' '+object,color,icon};
}

export function schemeLine(run, headline, {age,elapsedTicks,result,reduced,pulse,width,unit}) {
  const {phase,action,color,icon}=headline;
  const seconds=Math.max(0,Math.floor((elapsedTicks || 0)/HZ));
  const timer=Math.floor(seconds/60)+':'+String(seconds%60).padStart(2,'0');
  const token=(text,color)=>({text,color});
  const mark={art:{rows:icons[icon],ink:{x:color,o:0x504b64}}};
  const divider=token(' | ',0x93a1ab);
  const cursor=token('_',reduced || Math.floor(age/560)%2===0 ? color : 0x85949e);
  const count=token(run.kills+'/'+run.goal,pulse && !reduced ? 0xffffff : THEME.number);
  const compact=[token(timer,THEME.head),divider];
  const expanded=[mark,token(phase.toUpperCase(),color),divider,token('Gibs ',THEME.key),count,divider];
  const open=result || age<2800;
  const actionInk=result ? THEME.text : THEME.string;
  let prefix=open ? expanded : compact;
  let size=open && smallSpanWidth([...prefix,token(action,actionInk),cursor],2*unit)<=width ? 2*unit : unit;
  const full=()=>[...prefix,token(action,actionInk),cursor];
  // Keep the action and score together on narrow viewports.
  if (open && smallSpanWidth(full(),size)>width) prefix=[token(phase.toUpperCase(),color),divider,count,divider];
  if (smallSpanWidth(full(),size)>width) size=Math.min(size,width/smallSpanWidth(full(),1));
  const fullWidth=Math.ceil(smallSpanWidth(full(),size));
  const shown=!reduced && open ? action.slice(0,Math.max(1,Math.floor(age/22)+1)) : action;
  const spans=[...prefix,token(shown,actionInk),cursor];
  return {spans,unit:size,width:fullWidth,visibleWidth:smallSpanWidth(spans,size)};
}
