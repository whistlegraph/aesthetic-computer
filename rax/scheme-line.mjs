import { TRAINING_SIGN_IN } from './drone-training.mjs';
import { THEME } from './highlight.mjs';
import { glyphs } from './chunky-font.mjs';
import { HZ, SCHEME_LEAD } from './world.mjs';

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

// One reading order, with a different material and ink for each activity.
const themes = {
  'RAX BALL': {paper:'parchment', icon:'soccer', title:0x392033, score:0x8e2943, time:0x245454, ink:0x392a28, shade:0xe3b677},
  TRAIN: {paper:'notebook', icon:'drone', title:0x162f70, score:0xb72f54, time:0x1d5681, ink:0x153761, shade:0xb8d4e6},
  WAVE: {paper:'marquee', icon:'head', title:0xffcd46, score:0xff85be, time:0x82edff, ink:0x8bfff6, shade:0x602481},
};

// Heading, instruction and frame in whole HUD pixels, largest first.
const sizes = [[6,5,3],[4,4,2],[4,3,2],[3,3,1],[3,2,1],[2,2,1],[2,1,1],[1,1,1]];

// The clock and countdown follow the room tick, even for a late arrival.
// Fit whole font pixels. Keep the same space for the seal and clock at launch.
export function schemeDisplay({name, action, progress, elapsedTicks, count, result, pulse, width, height = Infinity, unit, credit, won}) {
  const elapsed = Math.max(0, elapsedTicks || 0);
  const remaining = result ? 0 : count ?? Math.ceil((SCHEME_LEAD - elapsed) / HZ);
  const seconds = Math.floor(Math.max(0, elapsed - SCHEME_LEAD) / HZ);
  const timer = Math.floor(seconds / 60) + ':' + String(seconds % 60).padStart(2,'0');
  const span = (text,color) => ({text,color});
  const row = (spans, scale) => ({spans, unit:scale, font:regular,
    width:lineWidth(spans,regular)*scale, height:9*scale});
  const theme = themes[name] || themes['RAX BALL'];
  const score = span(progress, pulse ? 0x00785a : theme.score);
  const header = [span(name+' ',theme.title), score];
  if (elapsedTicks != null) header.push(span('  '+timer,theme.time));
  const label = span(action,result ? (won ? 0x006642 : 0x912142) : theme.ink);
  const note = credit && span(credit,0x68452e);
  const headingWidth = lineWidth(header,regular), actionWidth = lineWidth([label],regular);
  const creditWidth = note ? lineWidth([note],regular) : 0;
  // Leave enough paper for the full instruction when a short result replaces it.
  // Keep the ball score close to the HUD's own type. Larger paper,
  // seals and digits would cover the playfield on wide displays.
  for (const [head,body,frame] of sizes) {
    if (name === 'RAX BALL' && (head > 2 || body > 1 || frame > 1)) continue;
    const u = frame*unit, inset = 38*u;
    const letters = Math.max(headingWidth*head, Math.max(76,actionWidth)*body, creditWidth*frame);
    const w = inset + (Math.ceil(letters/frame)+9)*u;
    const h = Math.max(42,17 + Math.ceil(9*(head+body)/frame) + (note ? 9 : 0))*u;
    if (w>width || h>height) continue;
    const digit = remaining > 0 ? centeredNumber(remaining, 3*u, 0xfff4bc) : null;
    if (digit) digit.offset = Math.round(digit.offset/unit)*unit;
    const title = row(digit ? header.slice(0,2) : header, head*unit);
    const task = row([label],body*unit), caption = note && row([note],u);
    return {title,task,caption,digit,inset,width:w,height:h,frame:u,theme,pulse,won};
  }
  // A narrow split may only have room for two lines. Keep the count first.
  const digit = remaining > 0 && width>=40*unit ? centeredNumber(remaining,2*unit,0xffd485) : null;
  const inset = digit ? 16*unit : 0, room = width-inset;
  if (digit || row(header,unit).width>room) header.splice(2);
  if (row(header,unit).width>room) header.shift();
  const fit = (s,color) => {
    let text = s.text;
    if (row([s],unit).width>room) {
      while (text && row([span(text+'.')],unit).width>room) text=text.slice(0,-1);
      text = text ? text+'.' : '';
    }
    return span(text,color);
  };
  const title = row(header.map(s=>fit(s,s===score ? THEME.number : s===header[2] ? THEME.dim : THEME.head)),unit);
  const task = row([fit(label,result ? 0xffd485 : THEME.string)],unit);
  return {title,task,digit,inset,width:inset+Math.max(title.width,task.width),height:20*unit};
}

// Centre the visible strokes, including the narrow 1, independent of font bearings.
export function centeredNumber(value, unit, color) {
  const text = String(value);
  let left=Infinity, right=-Infinity, pen=0;
  for (const ch of text) {
    const glyph=regular.letters[ch];
    for (const [x,,w] of glyph.strokes) {
      left=Math.min(left,pen+x);
      right=Math.max(right,pen+x+w);
    }
    pen+=glyph.advance;
  }
  return {spans:[{text,color}],unit,font:regular,offset:-Math.round((left+right)*unit/2)};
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

function lineWidth(spans,{letters}) {
  let width=0;
  for (const span of spans) {
    for (const ch of span.text) width+=(letters[ch] || letters['?']).advance;
  }
  return width+1; // The shadow extends a pixel beyond the ink.
}
export function drawSchemeLine(rect,line,left,top,shadow,shift=line.unit) {
  const u=line.unit, {letters}=line.font;
  let pen=left;
  const stroke=(x,y,w,color)=>{
    rect(pen+x*u+shift,top-(y+1)*u-shift,.000002,w*u,u,shadow);
    rect(pen+x*u,top-(y+1)*u,0,w*u,u,color);
  };
  for (const span of line.spans) {
    for (const ch of span.text) {
      const glyph=letters[ch] || letters['?'];
      for (const [x,y,w] of glyph.strokes) stroke(x,y,w,span.color);
      pen+=glyph.advance*u;
    }
  }
}
