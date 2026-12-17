import { TRAINING_SIGN_IN } from './drone-training.mjs';
import { THEME } from './highlight.mjs';
import { glyphs } from './chunky-font.mjs';
import { HZ, SCHEME_LEAD } from './world.mjs';
import { atObby, STONES } from './obby.mjs';
import { butterflyFrame } from './stone-glyphs.mjs';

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

// The stones are shared, but the score follows the person doing the jump.
export function obbyObjective(run,seat,player,tick=Infinity,still=false) {
  if (!run || seat < 0 || !player?.alive) return null;
  const [,n=0,landed] = run.steps.find(([s])=>s===seat) || [];
  if (!n && !atObby(player)) return null;
  const won = n === STONES.length;
  const start = n ? landed : run.startedAt;
  const butterfly = butterflyFrame(n,start==null ? null : (tick-start)/HZ,still);
  return {name:'OBBY', progress:n+'/'+STONES.length, count:0, won, butterfly,
    syllable:n ? butterfly.syllable : null,
    action:won ? 'Summit' : n ? STONES[n-1].y.toFixed(1)+' m' : 'Climb the spiral'};
}

export function ballObjective(panel,members,seat,tick,combos=[]) {
  const {winner,phase,lastTouch,startedAt,endedAt,scores}=panel;
  const ready=phase==='ready', done=['drop','close','scored'].includes(phase);
  const totals=new Map(scores), hits=new Map(panel.bops);
  const leaders=members.filter(m=>m.seat>=0).map(m=>({
    seat:m.seat, name:m.handle ? '@'+m.handle : 'P'+(m.seat+1),
    own:m.seat===seat, goals:totals.get(m.seat) || 0,
    bops:hits.get(m.seat) || 0, chain:phase==='play' ? combos[m.seat]?.[0] || 0 : 0,
  })).sort((a,b)=>b.goals-a.goals || b.bops-a.bops || a.seat-b.seat);
  leaders.forEach((p,i)=>{
    const prior=leaders[i-1];
    p.rank=prior?.goals===p.goals && prior.bops===p.bops ? prior.rank : i+1;
  });
  const who=id=>id===seat ? 'You' : leaders.find(p=>p.seat===id)?.name || 'P'+(id+1);
  const action=done ? (winner==null ? 'No goal' : who(winner)+' scored!') :
    lastTouch!=null ? 'Last kick  '+who(lastTouch) : 'Kick back into stone';
  return {name:'RAX BALL',playing:phase==='play',progress:ready?'Ready':winner==null?'0/1':'1/1',result:done,
    count:ready?0:undefined,elapsedTicks:ready?null:(endedAt ?? tick)-startedAt,
    won:done && winner!=null,action,leaders};
}

// One reading order, with a different material and ink for each activity.
const themes = {
  OBBY: {paper:'scoreboard', icon:'butterfly', title:0xffedba, score:0xffcb55, time:0x79f6d5, ink:0xf4ead6, shade:0x17142a},
  'RAX BALL': {paper:'scoreboard', icon:'soccer', title:0xfff4d4, score:0xffce64, time:0x69f3df, ink:0xe6f0ff, shade:0x101329},
  TRAIN: {paper:'notebook', icon:'drone', title:0x162f70, score:0xb72f54, time:0x1d5681, ink:0x153761, shade:0xb8d4e6},
  WAVE: {paper:'marquee', icon:'head', title:0xffcd46, score:0xff85be, time:0x82edff, ink:0x8bfff6, shade:0x602481},
};

// Heading, instruction and frame in whole HUD pixels, largest first.
const sizes = [[6,5,3],[4,4,2],[4,3,2],[3,3,1],[3,2,1],[2,2,1],[2,1,1],[1,1,1]];

// The clock and countdown follow the room tick, even for a late arrival.
// Fit whole font pixels. Keep the same space for the seal and clock at launch.
export function schemeDisplay({name, action, progress, elapsedTicks, count, result, pulse, width, height = Infinity, unit, credit, won, playing=false, leaders=[], butterfly, syllable}) {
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
  const board = theme.paper==='scoreboard';
  const label = span(action,!result ? theme.ink : board ? (won ? theme.time : 0xff93ae) : (won ? 0x006642 : 0x912142));
  const instruction = syllable ? [span(syllable+'  ',0xff9bd3),label] : [label];
  const note = credit && span(credit,board ? 0xadbfdb : 0x68452e);
  // Keep the top places and the local player's actual rank on short screens.
  const standings=(limit,room,bare=false)=>{
    const visible=leaders.slice(0,Math.min(4,Math.max(0,limit)));
    const mine=leaders.find(p=>p.own);
    if(visible.length>1 && mine && !visible.includes(mine)) visible[visible.length-1]=mine;
    if (!visible.length) return [];
    const measure = t=>lineWidth([{text:t}],regular);
    const column = fn=>Math.max(...visible.map(p=>measure(fn(p))));
    const rankWidth=column(p=>p.rank+'. ');
    const chain=p=>p.chain>1 ? ' x'+p.chain : '';
    const compact=room/unit < rankWidth+column(p=>p.goals+' goals')+column(p=>p.bops+' bops'+chain(p))+40;
    const goals=p=>p.goals+(compact?'G':p.goals===1?' goal':' goals');
    const hits=p=>p.bops+(compact?'B':p.bops===1?' bop':' bops')+chain(p);
    const nameRoom=Math.floor(room/unit)-rankWidth-column(goals)-column(hits)-8;
    if (nameRoom<5) return [];
    const goalX=rankWidth+Math.min(nameRoom,column(p=>p.name))+4;
    const bopX=goalX+column(goals)+4;
    return visible.map(p=>{
      const rank=span(p.rank+'. ',bare?THEME.number:theme.score);
      let name=p.name;
      while (name && measure(name)>nameRoom) name=name.slice(0,-1);
      const player=span(name,bare?(p.own?THEME.string:THEME.head):(p.own?theme.score:theme.ink));
      const line=row([rank,{...player,x:rankWidth},
        {...span(goals(p),bare?THEME.number:theme.time),x:goalX},
        {...span(hits(p),p.chain>1?0xffed79:0xff9ac6),x:bopX}],unit);
      line.own=p.own;
      return line;
    });
  };
  const headingWidth = lineWidth(header,regular), actionWidth = lineWidth(instruction,regular);
  const creditWidth = note ? lineWidth([note],regular) : 0;
  // Leave enough paper for the full instruction when a short result replaces it.
  // Keep the ball score close to the HUD's own type. Larger paper,
  // seals and digits would cover the playfield on wide displays.
  for (const [head,body,frame] of sizes) {
    if (board && (head > (playing ? 1 : 2) || body > 1 || frame > 1)) continue;
    const u = frame*unit, inset = 38*u;
    const letters = Math.max(headingWidth*head, Math.max(76,actionWidth)*body, creditWidth*frame);
    const base=17 + Math.ceil(9*(head+body)/frame) + (note ? 9 : 0);
    const rows=standings(Math.floor((height/u-base)/9),width-inset-9*u);
    if (rows.length<Math.min(2,leaders.length)) continue;
    const w = inset + Math.max(Math.ceil(letters/frame)*u,...rows.map(r=>r.width))+9*u;
    const h = Math.max(42,base+rows.length*9)*u;
    if (w>width || h>height) continue;
    const digit = remaining > 0 ? centeredNumber(remaining, 3*u, 0xfff4bc) : null;
    if (digit) digit.offset = Math.round(digit.offset/unit)*unit;
    const title = row(digit ? header.slice(0,2) : header, head*unit);
    const task = row(instruction,body*unit), caption = note && row([note],u);
    return {title,task,caption,rows,digit,inset,width:w,height:h,frame:u,theme,pulse,won,butterfly};
  }
  // A narrow split may only have room for two lines. Keep the count first.
  const digit = remaining > 0 && width>=40*unit ? centeredNumber(remaining,2*unit,0xffd485) : null;
  const inset = digit ? 16*unit : 0, room = width-inset;
  if (digit || row(header,unit).width>room) header.splice(2);
  if (row(header,unit).width>room) header.shift();
  let bareTitle=header.map(s=>span(s.text,s===score ? THEME.number : s===header[2] ? THEME.dim : THEME.head));
  // On a half-resolution split the portrait leaves room for just two lines.
  // Put the leader and goal count beside the clock instead of losing the board.
  if (leaders.length && height<30*unit) {
    const first=leaders[0];
    const tally=first.goals+'G '+first.bops+'B';
    const leader=span('  1. '+(first.own?'You':first.name)+' '+tally,THEME.number);
    const compact=[span('BALL',THEME.head)];
    if (!digit && elapsedTicks!=null) compact.push(span(' '+timer,THEME.dim));
    compact.push(leader);
    if(row(compact,unit).width>room && compact.length===3) compact.splice(1,1);
    if(row(compact,unit).width>room) leader.text=' P'+(first.seat+1)+' '+tally;
    if(row(compact,unit).width<=room) bareTitle=compact;
  }
  const fit = (s,color) => {
    let text = s.text;
    if (row([s],unit).width>room) {
      while (text && row([span(text+'.')],unit).width>room) text=text.slice(0,-1);
      text = text ? text+'.' : '';
    }
    return span(text,color);
  };
  const title = row(bareTitle.map(s=>fit(s,s.color)),unit);
  const task = row(syllable && actionWidth*unit<=room ? instruction :
    [fit(label,result ? 0xffd485 : THEME.string)],unit);
  const rows=standings(Math.floor((height/unit-20)/10),room,true);
  return {title,task,rows,digit,inset,width:inset+Math.max(title.width,task.width,...rows.map(r=>r.width)),height:(20+rows.length*10)*unit};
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
    if (span.x != null) width=span.x;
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
    if (span.x != null) pen=left+span.x*u;
    for (const ch of span.text) {
      const glyph=letters[ch] || letters['?'];
      for (const [x,y,w] of glyph.strokes) stroke(x,y,w,span.color);
      pen+=glyph.advance*u;
    }
  }
}
