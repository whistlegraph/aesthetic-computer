import { TRAINING_SIGN_IN } from './drone-training.mjs';
import { THEME } from './highlight.mjs';
import { glyphs } from './chunky-font.mjs';
import { HZ, SCHEME_LEAD, SCHEME_CELEBRATION } from './world.mjs';
import { atObby, climberPads, visitedPads, stonesFor, nextFirePad, fireRole, stoneAt, stoneRise } from './obby.mjs';
import { strokeFrame } from './stone-glyphs.mjs';
import { raxballBoard } from './raxball-board.mjs';
import { atRack, duelCount, SABERS, ROCKET_BUTTON } from './raxette.mjs';
import { FLOWER_COUNT, flowerStage, flowerTitle } from './freaky-flower.mjs';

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

// The first summit wins. Until then, compare the highest landing, then
// the number of different stones played. A tie gets one shared rank.
function obbyLeaders(scores,winner,seat,members,stones) {
  const leaders=[];
  for (const [id,bits] of scores) {
    const high=32-Math.clz32(bits);
    if (!stones[high-1]) continue;
    let pads=0;
    for (let b=bits;b;b&=b-1) pads++;
    const member=members.find(m=>m.seat===id);
    leaders.push({seat:id,own:id===seat,won:winner===id,high,pads,
      name:member?.handle ? '@'+member.handle : member?.name || 'P'+(id+1)});
  }
  leaders.sort((a,b)=>b.won-a.won || b.high-a.high || b.pads-a.pads || a.seat-b.seat);
  leaders.forEach((p,i)=>{
    const prior=leaders[i-1];
    p.rank=prior && prior.won===p.won && prior.high===p.high && prior.pads===p.pads ? prior.rank : i+1;
  });
  return leaders;
}

// Follow the camera's climber, otherwise the most recent singer.
export function obbySinger(run,focus) {
  if (run.summitAt!=null) return run.winner;
  let seat, latest=-Infinity;
  for (const [i,,at] of run.steps) {
    if (i===focus) return i;
    if (at!=null && at>latest) { latest=at; seat=i; }
  }
  return seat;
}

// The stones are shared, but the score follows each player's own contacts.
export function obbyObjective(run,seat,player,tick=Infinity,still=false,members=[],strokes) {
  if (!run || seat < 0 || !player?.alive) return null;
  const stones=stonesFor(run);
  const [,n=0,landed] = run.steps.find(([s])=>s===seat) || [];
  const target=nextFirePad(run,seat,player);
  const summit=run.summitAt!=null;
  const won=summit ? run.winner===seat : n===stones.length && run.predicted!==seat;
  if (summit && tick-run.summitAt>=SCHEME_CELEBRATION) return null;
  if (n ? !stones[n-1] : !won && !target && !player.obbyGrip && !atObby(player,run.song)) return null;
  const scores=climberPads(run), leaders=obbyLeaders(scores,run.winner,seat,members,stones);
  // At the wall follow the room until your first landing. The final
  // card shows the winner's drawing, including any gaps in their route.
  const step=summit ? stones.length : n;
  const start=summit ? run.steps.find(([,k,t])=>k===step && t!=null)?.[2] : landed;
  const marks=scores.get(summit ? run.winner : seat) ?? visitedPads(run);
  // A lift reveals your saved gold mark, even if another rider is
  // still drawing on the same stone.
  const settled=start==null ? marks : marks & ~(1<<(step-1));
  const active=start!=null ? strokes?.get(step) : null;
  const butterfly=active ?? (step ? strokeFrame(step,start==null ? 0 : (tick-start)/HZ,still,run.song)
    : {i:-1,phase:0,syllable:'',...(run.song && {song:run.song})});
  let pointers;
  if (target && Number.isFinite(tick) && stoneRise(run,tick,target.n-1)===1) {
    const {x,y,z}=stoneAt(target,run,tick);
    pointers={scheme:'campfire',targets:[{x,y,z,r:target.radius,n:target.n}]};
  }
  let action=won ? 'Summit' : summit ? 'Complete' : n ? stones[n-1].y.toFixed(1)+' m' : 'Climb the spiral';
  if (run.song==='fire') {
    if (won) action='Ride home';
    else if (!summit) action=!target ? 'At the fire' : run.lifts?.[target.n] ? 'Wait for pad '+target.n :
      fireRole(run,player)==='passenger' ? 'Passenger on pad '+n :
      landed!=null ? 'Steer to pad '+target.n : 'Step on pad '+target.n;
  }
  return {name:'OBBY', pointers, progress:step+'/'+stones.length, count:0, won, butterfly, settled, leaders,
    syllable:butterfly.syllable || null,action};
}

export function flowerCollection(collection) {
  if (!collection) return null;
  return {name:'FF', progress:collection.fought.length+'/'+FLOWER_COUNT+' fought',
    action:collection.beaten.length+'/'+FLOWER_COUNT+' won', count:0, collection};
}

export function flowerObjective(flower) {
  if (!flower?.number) return null;
  const {number} = flower;
  const won = flowerStage(flower)==='down';
  return {name:'FF', progress:String(number), action:flowerTitle(number),
    count:0, result:won, won};
}

export function duelObjective(duel,members,seat,players,tick,use='F') {
  if (!duel) return null;
  const {result,holders}=duel;
  const rockets=duel.kind==='rocket', mine=holders.includes(seat);
  if (!mine && result?.winner!==seat && result?.loser!==seat && seat>=0 && !atRack(players[seat],rockets ? ROCKET_BUTTON : undefined)) return null;
  const name=id=>{
    const m=members.find(m=>m.seat===id);
    return id===seat ? 'You' : m?.handle ? '@'+m.handle.slice(0,14) : 'P'+(id+1);
  };
  const title=rockets ? 'ROCKET FIGHT' : 'RAXETTE';
  if (result) return {name:title,progress:'',count:0,result:true,won:seat===result.winner,
    action:name(result.winner)+' won!'};
  if (rockets && duel.startedAt==null) return {name:title,progress:'Solo',count:0,
    action:mine ? use+' to fire' : name(holders.find(id=>id!=null))+' is practicing'};
  if (duel.startedAt==null) return {name:title,progress:'1/2',count:0,
    action:mine ? 'Waiting for a rival' : name(holders.find(id=>id!=null))+' is ready'};
  const count=duelCount(duel,tick);
  const fighters=holders.map((id,i)=>({name:name(id),hp:players[id]?.health ?? 0,color:SABERS[i].color}));
  const elapsed=tick-duel.startedAt-SCHEME_LEAD;
  const tips=rockets ? [use+' to fire','Direct hit wins','Splash hurts you too'] :
    [use+' to slash', 'Forward + '+use+' thrust', 'Duck + '+use+' parry','Jump + '+use+' air cut'];
  const matchup=fighters.map(f=>f.name).join(' vs ');
  const action=!mine || count || elapsed<0 ? matchup : tips[Math.floor(elapsed/(3*HZ))%tips.length];
  return {name:title,progress:fighters.map(f=>f.hp).join(' v '),count,action,fighters};
}

export function ballObjective(panel,members,seat,tick,combos=[]) {
  const {winner,phase,lastTouch,startedAt,endedAt,scores}=panel;
  const ready=phase==='ready', done=['drop','close','scored'].includes(phase);
  const totals=new Map(scores), hits=new Map(panel.bops);
  const roster = !ready && panel.players;
  const leaders=members.filter(m=>m.seat>=0 && (!roster || roster.includes(m.seat))).map(m=>({
    seat:m.seat, name:m.handle ? '@'+m.handle : 'P'+(m.seat+1),
    colors:m.handle && m.colors, own:m.seat===seat, active:m.seat===(done ? winner : lastTouch),
    goals:totals.get(m.seat) || 0,
    bops:hits.get(m.seat) || 0, chain:phase==='play' ? combos[m.seat]?.[0] || 0 : 0,
  })).sort((a,b)=>b.goals-a.goals || b.bops-a.bops || a.seat-b.seat);
  leaders.forEach((p,i)=>{
    const prior=leaders[i-1];
    p.rank=prior?.goals===p.goals && prior.bops===p.bops ? prior.rank : i+1;
  });
  const who=id=>id===seat ? 'You' : leaders.find(p=>p.seat===id)?.name || 'P'+(id+1);
  const role = roster && (roster.includes(seat) ? 'Playing' : 'Watching');
  const action=ready ? 'Serve again' : done ? (winner==null ? 'No goal' : who(winner)+' scored!') :
    lastTouch!=null ? 'Last kick  '+who(lastTouch) : role==='Watching' ? 'Enter before next serve' : 'Kick back into stone';
  return {name:'RAX BALL',progress:ready?'Ready':role && !done ? role : winner==null?'0/1':'1/1',result:done,
    count:ready?0:undefined,elapsedTicks:ready?null:(endedAt ?? tick)-startedAt,
    won:done && winner!=null,action,leaders};
}

// One reading order, with a different material and ink for each activity.
const themes = {
  RAXETTE: {paper:'scoreboard',icon:'sabers',title:0xffe29c,score:0xfff5dd,time:0x79f6d5,ink:0xfff5dd,shade:0x17142a},
  'ROCKET FIGHT': {paper:'scoreboard',icon:'rocket',title:0xffab6b,score:0xfff5dd,time:0x79f6d5,ink:0xfff5dd,shade:0x241922},
  FF: {paper:'scoreboard', icon:'flower', title:0xff99cf, score:0xffdc67, time:0x79f6d5, ink:0xfff2ed, shade:0x17142a},
  OBBY: {paper:'scoreboard', icon:'butterfly', title:0xffedba, score:0xffcb55, time:0x79f6d5, ink:0xf4ead6, shade:0x17142a},
  'RAX BALL': {paper:'court', title:0xfff4d4, score:0xffce64, time:0x69f3df, ink:0xe6f0ff},
  TRAIN: {paper:'notebook', icon:'drone', title:0x162f70, score:0xb72f54, time:0x1d5681, ink:0x153761, shade:0xb8d4e6},
  PVP: {paper:'scoreboard',icon:'rocket',title:0xffab6b,score:0xfff5dd,time:0x79f6d5,ink:0xfff5dd,shade:0x241922},
  WAVE: {paper:'marquee', icon:'head', title:0xffcd46, score:0xff85be, time:0x82edff, ink:0x8bfff6, shade:0x602481},
};

// Heading, instruction and frame in whole HUD pixels, largest first.
const sizes = [[6,5,3],[4,4,2],[4,3,2],[3,3,1],[3,2,1],[2,2,1],[2,1,1],[1,1,1]];
const span = (text,color) => ({text,color});
const row = (spans, scale) => ({spans, unit:scale, font:regular,
  width:lineWidth(spans,regular)*scale, height:9*scale});

// Leave room for the next jump. Keep the leader and, when possible, the
// local climber on screen even in a full room. Ranks stay room-wide.
function obbyCard({progress,action,won,butterfly,syllable,leaders,width,height,unit,karaoke}) {
  const stones=stonesFor(butterfly), fire=butterfly.song==='fire';
  const theme=fire ? {...themes.OBBY,icon:'campfire'} : themes.OBBY, pink=fire ? 0xffac62 : 0xff9bd3;
  const available=Math.floor(width/unit), h=Math.floor(height/unit);
  const measure=text=>lineWidth([{text}],regular)-1;
  const name=p=>p.own ? 'You' : p.name;
  const shorten=(text,room)=>{
    if (measure(text)<=room) return text;
    while (text && measure(text+'.')>room) text=text.slice(0,-1);
    return text ? text+'.' : '';
  };
  const best=p=>fire ? '#'+p.high : stones[p.high-1].y.toFixed(1)+'m';
  const title=span(won ? 'WON ' : fire ? 'FIRE ' : 'OBBY ',theme.title), score=span(progress,theme.score);
  const word=span(syllable || butterfly.syllable,pink);
  if (available<(karaoke ? 96 : 121) || h<36) {
    // A short split screen has just two text lines.
    const fit=(parts)=>{
      while (parts.length && row(parts,unit).width>width) parts.pop();
      return row(parts,unit);
    };
    const first=leaders[0];
    const task=first ? fit([span('1 '+shorten(name(first),Math.max(16,available-65)),theme.score),
      span('  '+best(first),theme.ink),span('  '+first.pads+(first.pads===1 ? ' pad' : ' pads'),theme.time)]) :
      fit([span(action,theme.ink)]);
    return {title:fit(karaoke ? [title,score] : [score,span('  '+word.text,pink)]),task,rows:[],digit:null,inset:0,
      width:available*unit,height:20*unit};
  }
  const count=h>=55 ? 3 : h>=45 ? 2 : 1;
  const visible=leaders.slice(0,count), own=leaders.find(p=>p.own);
  if (count>1 && own && !visible.includes(own)) visible[count-1]=own;
  const tall=visible.length===3, stack=h>=48;
  const size=tall ? 55 : Math.min(48,h);
  // Reserve the face, two rank digits and both numeric columns before
  // fitting names. Keep the same width as players trade places.
  const inset=karaoke ? 7 : 34, margin=4, columns=44, nameX=18;
  const fixed=inset+margin+columns+nameX;
  const target=leaders.length ? Math.max(karaoke ? 97 : 124,...leaders.map(p=>fixed+measure(name(p)))) : 106;
  const w=Math.min(142,available,target), end=w-inset-margin;
  const right=(text,color,x)=>({text,color,x:x-measure(text)});
  const header=leaders[0]?.won && !won ? [span('WINNER',theme.score)] :
    [stack || karaoke ? title : span(word.text+' ',pink),score];
  if (visible.length) header.push(right('PADS',0xc4b5de,end-25),right('BEST',0xc4b5de,end));
  const rows=visible.map(p=>{
    const color=p.rank===1 ? theme.score : p.own ? theme.time : theme.ink;
    const rank=String(p.rank), x=10+measure(rank);
    const label=shorten(name(p),end-columns-x);
    return {...row([{text:rank,color,x:8},{text:label,color,x},
      right(String(p.pads),theme.ink,end-25),right(best(p),color,end)],unit),
      seat:p.seat,own:p.own,won:p.won};
  });
  if (!rows.length) rows.push(row([span(action,theme.ink)],unit));
  return {title:row(header,unit),task:row([word],unit),rows,stack,
    inset:inset*unit,width:w*unit,height:size*unit,frame:unit,theme,won,butterfly,karaoke,traceSize:tall ? 30 : 24};
}

// The clock and countdown follow the room tick, even for a late arrival.
// Fit whole font pixels. Keep the same space for the seal and clock at launch.
export function schemeDisplay({name, action, progress, elapsedTicks, count, result, pulse, width, height = Infinity, unit, credit, won, leaders=[], butterfly, settled, syllable, fighters, collection, karaoke}, makeBoard = raxballBoard) {
  const elapsed = Math.max(0, elapsedTicks || 0);
  const remaining = result ? 0 : count ?? Math.ceil((SCHEME_LEAD - elapsed) / HZ);
  const seconds = Math.floor(Math.max(0, elapsed - SCHEME_LEAD) / HZ);
  const timer = Math.floor(seconds / 60) + ':' + String(seconds % 60).padStart(2,'0');
  if (name==='OBBY' && butterfly)
    return obbyCard({progress,action,won,butterfly:{...butterfly,settled},syllable,leaders,width,height,unit,karaoke});
  const theme = themes[name] || themes['RAX BALL'];
  if (theme.paper==='court') {
    const card=makeBoard({theme,action,progress,timer:elapsedTicks==null ? null : timer,remaining,
      result,won,leaders,credit,width,height,unit});
    if (card) return card;
  }
  const score = span(progress, collection ? theme.time : pulse ? 0x00785a : theme.score);
  const header = [span(name+' ',theme.title), score];
  if (fighters) header.splice(1,1,span(String(fighters[0].hp),fighters[0].color),span(' v ',theme.ink),
    span(String(fighters[1].hp),fighters[1].color));
  if (elapsedTicks != null) header.push(span('  '+timer,theme.time));
  const board = theme.paper==='scoreboard';
  const label = span(action,collection ? theme.score : !result ? theme.ink : board ? (won ? theme.time : 0xff93ae) : (won ? 0x006642 : 0x912142));
  const instruction = syllable ? [span(syllable+'  ',0xff9bd3),label] : [label];
  const note = credit && span(credit,board ? 0xadbfdb : 0x68452e);
  const headingWidth = lineWidth(header,regular), actionWidth = lineWidth(instruction,regular);
  const creditWidth = note ? lineWidth([note],regular) : 0;
  // Leave enough paper for the full instruction when a short result replaces it.
  for (const [head,body,frame] of sizes) {
    if (theme.paper==='court') break;
    if (board && (head>2 || body>1 || frame>1)) continue;
    const u = frame*unit, inset = (collection ? 58 : 38)*u;
    const letters = Math.max(headingWidth*head, Math.max(fighters ? 128 : 76,actionWidth)*body, creditWidth*frame);
    const base=17 + Math.ceil(9*(head+body)/frame) + (note ? 9 : 0);
    const w=inset+Math.ceil(letters/frame)*u+9*u;
    const h=Math.max(42,base+(fighters ? 6 : 0))*u;
    if (w>width || h>height) continue;
    const digit = remaining > 0 ? centeredNumber(remaining, 3*u, 0xfff4bc) : null;
    if (digit) digit.offset = Math.round(digit.offset/unit)*unit;
    const title = row(digit && !fighters ? header.slice(0,2) : header, head*unit);
    const task = row(instruction,body*unit), caption = note && row([note],u);
    const card = {title,task,caption,rows:[],digit,inset,width:w,height:h,frame:u,theme,pulse,won,butterfly,fighters};
    if (collection) card.flowers = Array.from({length:FLOWER_COUNT}, (_,i)=>
      collection.beaten.includes(i+1) ? theme.score : collection.fought.includes(i+1) ? theme.time : null);
    return card;
  }
  // A narrow split may only have room for two lines. Keep the count first.
  const digit = remaining > 0 && width>=40*unit ? centeredNumber(remaining,2*unit,0xffd485) : null;
  const inset = digit ? 16*unit : 0, room = width-inset;
  if (fighters) header.splice(1,3,score);
  if (digit || row(header,unit).width>room) header.splice(2);
  if (row(header,unit).width>room) header.shift();
  let bareTitle=header.map(s=>span(s.text,s===score ? THEME.number : s===header[2] ? THEME.dim : THEME.head));
  // On a half-resolution split the portrait leaves room for just two lines.
  // Put the leader and goal count beside the clock instead of losing the board.
  if (leaders.length) {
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
  // Keep long flower names legible in a narrow split, including FF 128.
  if (name==='FF' && actionWidth*unit>room && height>=30*unit) {
    const wrap=text=>row([span(text,result ? 0xffd485 : THEME.string)],unit);
    for (let i=action.lastIndexOf(' ');i>0;i=action.lastIndexOf(' ',i-1)) {
      const task=wrap(action.slice(0,i)), extra=wrap(action.slice(i+1));
      const w=Math.max(title.width,task.width,extra.width);
      if (w<=room) return {title,task,rows:[extra],digit,inset,width:inset+w,height:30*unit};
    }
  }
  const task = row(syllable && actionWidth*unit<=room ? instruction :
    [fit(label,result ? 0xffd485 : THEME.string)],unit);
  return {title,task,rows:[],digit,inset,width:inset+Math.max(title.width,task.width),height:20*unit};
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
