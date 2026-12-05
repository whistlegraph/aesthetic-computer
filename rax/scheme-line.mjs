import { TRAINING_SIGN_IN } from './drone-training.mjs';
import { THEME } from './highlight.mjs';
import { glyphs, HEIGHT, compactGlyphs, COMPACT_HEIGHT } from './ywft-hud.mjs';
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

// Keep the native YWFT advances and batch each horizontal stroke into one rectangle.
const strokesFor = glyphs => Object.fromEntries(Object.entries(glyphs).map(([ch,[advance,left,rows]])=>{
  const strokes=rows.flatMap((row,y)=>Array.from(row.matchAll(/([#:+])\1*/g),m=>[left+m.index,y,m[0].length,m[1]]));
  return [ch,{advance,strokes}];
}));
const regular = {letters:strokesFor(glyphs),height:HEIGHT};
const compactType = {letters:strokesFor(compactGlyphs),height:COMPACT_HEIGHT};

export function schemeType(pixelScale, pixelsPerCell) {
  // At a coarse resolution the small native bitmap still has one sample per stroke.
  const compact = pixelsPerCell / pixelScale < .75;
  const unit = compact ? Math.max(1/pixelsPerCell,2/pixelScale) : 1/pixelScale;
  return {unit,font:compact ? compactType : regular};
}
function lineWidth(spans,{letters}) {
  let width=0;
  for (const span of spans) {
    if (span.art) width+=span.art.rows[0].length+2;
    else for (const ch of span.text) width+=(letters[ch] || letters['?']).advance;
  }
  return width+1; // The shadow extends a pixel beyond the ink.
}
function shade(ink,shadow,amount) {
  const channel = shift => Math.round(((ink>>>shift)&255)*amount+((shadow>>>shift)&255)*(1-amount));
  return (channel(16)<<16) | (channel(8)<<8) | channel(0);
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
        if (pixel!==' ') stroke(x,y+2,1,span.art.ink[pixel]);
      }));
      pen+=(span.art.rows[0].length+2)*u;
    } else {
      const ink = {'#':span.color, '+':shade(span.color,shadow,2/3), ':':shade(span.color,shadow,1/3)};
      for (const ch of span.text) {
        const glyph=letters[ch] || letters['?'];
        for (const [x,y,w,coverage] of glyph.strokes) stroke(x,y,w,ink[coverage]);
        pen+=glyph.advance*u;
      }
    }
  }
}
