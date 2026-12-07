import { TRAINING_SIGN_IN } from './drone-training.mjs';
import { THEME } from './highlight.mjs';
import { glyphs } from './chunky-font.mjs';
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

export function schemeLine(run, headline, {age,elapsedTicks,result,reduced,pulse,width,unit,font=regular}) {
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
  const measure = text => lineWidth([...prefix,token(text,actionInk),cursor],font)*unit;
  if (open && measure(action)>width) prefix=[token(phase.toUpperCase(),color),divider,count,divider];
  if (measure(action)>width) prefix=open ? [count,divider] : compact;
  let fitted=action;
  if (measure(fitted)>width) {
    while (fitted && measure(fitted+'.')>width) fitted=fitted.slice(0,-1);
    fitted+='.';
  }
  const shown=!reduced && open ? fitted.slice(0,Math.max(1,Math.floor(age/22)+1)) : fitted;
  const spans=[...prefix,token(shown,actionInk),cursor];
  return {spans,unit,font,width:measure(fitted),height:(font.height+1)*unit,visibleWidth:lineWidth(spans,font)*unit};
}

// Keep editable fields on one baseline. A narrow split follows the selected field.
export function schemeSetupLine(menu,signedIn,width,unit,touch=false,font=regular) {
  const field=(text,color)=>({text,color});
  const divider=field(' | ',0x93a1ab);
  if (!signedIn) {
    const spans=[field(TRAINING_SIGN_IN,THEME.verb)];
    return {spans,unit,font,width:lineWidth(spans,font)*unit,height:(font.height+3)*unit,fields:[]};
  }
  const choices=[
    [field('Weapon ',THEME.key),field(menu.weapon,THEME.string)],
    [field('Gibs ',THEME.key),field(String(menu.goal),THEME.number)],
    [field(menu.restart?'Restart':'Start',THEME.string)],
    [field(menu.restart?'Finish':'Back',THEME.text)],
  ];
  if (touch) for (const parts of choices.slice(0,2)) {
    parts.unshift(field('- ',THEME.dim));
    parts.push(field(' +',THEME.dim));
  }
  let first=0,last=choices.length-1;
  const prefix=[field('SET',THEME.head),divider];
  const advance=parts=>(lineWidth(parts,font)-1)*unit;
  const size=()=>advance(prefix)+choices.slice(first,last+1).reduce((w,parts)=>w+advance(parts),0)+(last-first)*advance([divider])+unit;
  while (size()>width && first<last) {
    if (menu.row-first>last-menu.row) first++; else last--;
  }
  if (size()>width) prefix.length=0;
  if (size()>width && first===last && first<2) choices[first]=choices[first].filter(span=>span.color!==THEME.key);
  const spans=[...prefix],fields=[];
  let pen=advance(prefix);
  for (let i=first;i<=last;i++) {
    if (i>first) {spans.push(divider);pen+=advance([divider]);}
    const w=advance(choices[i]);
    fields.push({index:i,x:pen,w});
    spans.push(...choices[i]);
    pen+=w;
  }
  return {spans,fields,unit,font,width:pen+unit,height:(font.height+3)*unit};
}

// 🔡 The line is set in the HUD's own small type (MatrixChunky8, paint.mjs `small`) on the HUD's own pixel, as the keys and words beside it are
// (2026-12-06, @jeffrey: "the 'training' display on drone pixels come out way too small and scaled / can we fix that ui there?").
// It was YWFT Processing Bold at one screen pixel a font pixel, whatever the density: smaller than everything round it, and on a TV's
// coarse grid an 8 px shrink of it in three greys that could not be read. Each row's run of ink is one rectangle, eight rows to the cell.
const HEIGHT = 8;
const regular = {height:HEIGHT,letters:Object.fromEntries(Object.entries(glyphs).map(([ch,[width,height,left,lift,advance,rows]])=>{
  const strokes=rows.flatMap((bits,row)=>{
    const runs=[];
    for (let col=0;col<width;) {
      if (!(bits & (0x80>>col))) { col++; continue; }
      const start=col++;
      while (col<width && (bits & (0x80>>col))) col++;
      runs.push([left+start,row+HEIGHT-height-lift,col-start]);
    }
    return runs;
  });
  return [ch,{advance,strokes}];
}))};

// The HUD's pixel and type for the line (view.mjs hands it `hud.unit`).
export const schemeType = unit => ({unit,font:regular});
function lineWidth(spans,{letters}) {
  let width=0;
  for (const span of spans) {
    if (span.art) width+=span.art.rows[0].length+2;
    else for (const ch of span.text) width+=(letters[ch] || letters['?']).advance;
  }
  return width+1; // The shadow extends a pixel beyond the ink.
}
// 🔢 The count and the clock of a running scheme, large, for the top corners (2026-12-06, @jeffrey: "it should keep a clear score / kill count maybe larger stuff when running a scheme … more in top left and top right").
export function schemeCorners(run, elapsedTicks, unit, pulse = false, font = regular) {
  const seconds = Math.max(0, Math.floor((elapsedTicks || 0) / HZ));
  const timer = Math.floor(seconds / 60) + ':' + String(seconds % 60).padStart(2, '0');
  const line = spans => ({ spans, unit, font, width: lineWidth(spans, font) * unit, height: (font.height + 1) * unit });
  return {
    count: line([{ art: { rows: icons.drone, ink: { x: 0xff9993, o: 0x504b64 } } }, { text: run.kills + '/' + run.goal, color: pulse ? 0xffffff : THEME.number }]),
    clock: line([{ text: timer, color: THEME.head }]),
  };
}
export function drawSchemeLine(rect,line,left,top,shadow) {
  const u=line.unit, {letters}=line.font;
  let pen=left;
  const stroke=(x,y,w,color)=>{
    rect(pen+(x+1)*u,top-(y+2)*u,.000002,w*u,u,shadow);
    rect(pen+x*u,top-(y+1)*u,0,w*u,u,color);
  };
  for (const span of line.spans) {
    if (span.art) {
      span.art.rows.forEach((row,y)=>Array.from(row).forEach((pixel,x)=>{
        if (pixel!==' ') stroke(x,y,1,span.art.ink[pixel]);
      }));
      pen+=(span.art.rows[0].length+2)*u;
    } else {
      for (const ch of span.text) {
        const glyph=letters[ch] || letters['?'];
        for (const [x,y,w] of glyph.strokes) stroke(x,y,w,span.color);
        pen+=glyph.advance*u;
      }
    }
  }
}
