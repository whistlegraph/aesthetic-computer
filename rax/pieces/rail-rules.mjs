// The cartridge, the stone's controls and the scorekeeper share this 60 Hz
// clock. A run is completely determined by the game and its timed shots.
export const rides = Object.freeze([
  {slug:'floss-boss', title:'Floss Boss', rule:'Hold on each bug', unit:'bugs', goal:10, waves:15, tint:0x72fff0},
  {slug:'egg-moon', title:'Egg Moon', rule:'Crack eggs twice', unit:'yolks', goal:13, waves:21, tint:0xffcb38},
  {slug:'sock-hop', title:'Sock Hop', rule:'Match the socks', unit:'pairs', goal:6, waves:9, tint:0xfda2ff},
  {slug:'croak', title:'Croak', rule:'Feed open mouths', unit:'frogs', goal:12, waves:20, tint:0xb3ff45},
  {slug:'ghost-post', title:'Ghost Post', rule:'Skip red skulls', unit:'zombies', goal:11, waves:17, tint:0x8ae2ff},
  {slug:'cow-tow', title:'Cow Tow', rule:'Cut tractor beams', unit:'cows', goal:10, waves:16, tint:0xff8850},
].map(Object.freeze));
export const rideFor = slug => rides.find(r => r.slug === slug);
export const duration = 30 * 60, cooldown = 9, resultTicks = 90;
const { sin, cos, abs, round, min, max, hypot } = Math;
const clamp = (x, a, b) => max(a, min(x, b));
const tracks = new Map();
for (const ride of rides) {
  const {slug, waves} = ride;
  const socks = slug === 'sock-hop', ghosts = slug === 'ghost-post', frogs = slug === 'croak';
  const life = socks ? 177 : frogs ? 139 : ghosts ? 126 : 144;
  const last = duration - life - 24;
  const turns = [];
  for (let i=0; i<waves; i++) {
    const u = i/(waves-1);
    // Shorter gaps on the home stretch. The frogs keep straight time.
    const enter = frogs ? 10+84*i : 15+round((last-15)*u*(1.18-.18*u));
    turns.push({i, enter, life, last:waves-1, count:socks ? 3 : ghosts ? 2 : 1});
  }
  tracks.set(slug, turns);
}

// World metres. X points right, Y up, Z into the ride. Both the room and
// the cartridge put the sight on the *same point* of each moving model.
export const FOCAL=152;
export const speed=slug=>slug==='ghost-post' ? 4 : slug==='egg-moon' ? 8 : slug==='croak' ? 4.8 : 6;
const ramp=(z,a,b)=>clamp((z-a)/(b-a),0,1);
function bend(z,a,b) { const u=ramp(z,a,b); return u*u*(3-2*u); }
export function railX(slug,z) {
  switch (slug) {
    case 'ghost-post': return 4.9*bend(z,24,38)-8.9*bend(z,40,58)+4*bend(z,76,93);
    case 'sock-hop': return 3.7*sin(z*.085)+1.47*sin(.133*z);
    case 'egg-moon': return 7*sin(z*.069)-2.3*sin(.107*z);
    case 'floss-boss': return 4*sin(.105*z)+1.7*cos(.091*z);
    case 'croak': return 5.2*sin(.109*z)-2.2*cos(.068*z);
    default: return 5.3*sin(.08*z)+1.6*cos(.108*z);
  }
}
export function floorAt(slug,z) {
  switch (slug) {
    case 'ghost-post':
      return 4.8*ramp(z,12,24) - 4.8*ramp(z,60,72)+4.8*ramp(z,96,108);
    case 'sock-hop': return 1.25*cos(.102*z)-z*.135+1.25*bend(z,62,70)-1.25*bend(z,74,82);
    case 'egg-moon': return 2.9*sin(.088*z)-1.3*cos(.108*z);
    case 'floss-boss': return 1.75*sin(z*.12);
    case 'croak': return .16*sin(.19*z);
    default: return 1.12*cos(.097*z)+.4*sin(.18*z);
  }
}
export function eyeAt(t,slug) {
  const z=t*speed(slug)/60, walk=slug==='ghost-post', snow=slug==='sock-hop';
  const x=railX(slug,z), h=floorAt(slug,z), ahead=walk?8:10;
  const yaw=Math.atan2(railX(slug,z+ahead)-x,ahead);
  const pitch=Math.atan2(floorAt(slug,z+ahead)-h,ahead)-(walk ? .014 : .069);
  const roll=clamp((railX(slug,z+6)+railX(slug,z-6)-2*x)*.034,-.09,.09);
  const y=h+(walk ? 1.78+.047*sin(z*4.2) : snow ? 1.46 : slug==='croak' ? 1.26 : slug==='cow-tow' ? 2 : 2.6);
  return {x:x+(walk ? .065*sin(z*2.1) : 0),y,z,c:cos(yaw),s:sin(yaw),cp:cos(pitch),sp:sin(pitch),
    cr:cos(roll),sr:sin(roll)};
}
export function project(e,x,y,z) {
  const dx=x-e.x, dy=y-e.y, dz=z-e.z;
  const side=dx*e.c-dz*e.s, f=dz*e.c+dx*e.s;
  const up=dy*e.cp-f*e.sp, depth=f*e.cp+dy*e.sp;
  const k=FOCAL/max(.12,depth);
  return {x:128+k*(side*e.cr+up*e.sr), y:128-k*(up*e.cr-side*e.sr), k,depth};
}

const lanes = [-1,1,0,-1,1,-1,0,1,0,-1,1];
function target(slug, eye, wave, j, age, g) {
  const {i,life} = wave, u=age/life, phase=i*2.4+age*.043;
  const lane=lanes[i%lanes.length], v=sin(phase), w=cos(phase*.7);
  const ground=slug==='ghost-post'||slug==='sock-hop';
  // Walkers rush the carriage. The other actors keep their own station
  // beside the route as the player sails past them.
  // The sled catches the snowmen from behind as they ski away.
  const z=slug==='sock-hop' ? eye.z+4.7+(1-u)*8.4 :
    (wave.enter+life)*speed(slug)/60+(ground ? 3.95 : slug==='cow-tow' ? 6.25 : 5.15)
    +(ground ? 2.2*(1-u) : 0);
  let side=0, height=0, size=1;
  const d={i,j,age,phase,u,z};
  switch (slug) {
    case 'floss-boss':
      side=lane*1.85+1.35*v; height=2.48+1.34*w;
      size=1.05;
      d.drill=g.mark===i ? g.charge : 0;
      break;
    case 'egg-moon':
      d.yolk=!!(g.cracked & (1<<i));
      side=lane*2.25+1.12*cos(phase)+(d.yolk ? (lane===1 ? -.94 : .94) : 0);
      height=2.32+1.18*v+(d.yolk ? 1.22 : 0);
      size=d.yolk ? .96 : 1.28;
      break;
    case 'sock-hop': {
      const odd=[2,0,1,0,2,1,2,1,0][i];
      d.pattern=(i+(j===odd ? 1 : 0))%3;
      side=(j-1)*(2.03+1.39*(1-u))+.18*sin(phase+j);
      height=1.48+.32*max(0,cos(phase+j*2.1));
      size=.91;
      d.selected=g.mark===i && g.pick===j;
      break;
    }
    case 'croak':
      side=lane*2.4+.72*v;
      height=.89+1.22*max(0,w);
      size=1.08;
      d.beat=(age+3)%60-30;
      d.open=abs(d.beat)<=16;
      break;
    case 'ghost-post':
      d.skull=j===1;
      d.boss=!d.skull && i===wave.last;
      d.armor=d.boss ? 3-(g.mark===i?g.charge:0) : 0;
      side=(j ? -1 : 1)*(i%3===1 ? -1 : 1)*(j ? 1.72+.45*v : 1.36+.5*v);
      height=j ? 2.62+.6*w : 1.63+.085*cos(phase*2);
      size=j ? .6 : .76;
      if (d.boss) { size=1.13; height+=.76; side*=.6; }
      break;
    case 'cow-tow':
      side=lane*2.59+1.36*v; height=2.48+.36*w;
      size=.93;
      break;
  }
  d.wx=railX(slug,z)+side;
  d.wy=floorAt(slug,z)+height;
  // On the outside of a bend, keep a fair gap between a target and the
  // bezel. Move its body along the road, never just its on-screen hit box.
  let p=project(eye,d.wx,d.wy,z);
  const margin=max(32,10+size*p.k);
  const shift=clamp(p.x,margin,256-margin)-p.x;
  if (shift) {
    const slope=eye.c*eye.cr-eye.s*eye.sp*eye.sr-(p.x+shift-128)*eye.s*eye.cp/FOCAL;
    d.wx+=shift/(slope*p.k);
    p=project(eye,d.wx,d.wy,z);
  }
  d.x=p.x; d.y=p.y; d.depth=p.depth;
  d.scale=size; d.r=size*p.k;
  if (slug==='cow-tow') d.beam=1.76*p.k;
  return d;
}

// Front to back. Bit i stands for one encounter, including an entire pair.
export function targets(g, t=g.frame) {
  const list=[], eye=eyeAt(t,g.slug);
  for (const wave of tracks.get(g.slug)) {
    const age=t-wave.enter;
    if (age<0) break;
    if (age>=wave.life || (g.done & (1<<wave.i))) continue;
    for (let j=0;j<wave.count;j++) list.push(target(g.slug,eye,wave,j,age,g));
  }
  return list;
}
export function hitAt(g) {
  const {frame,hit,part}=g.flash;
  const wave=tracks.get(g.slug)[hit];
  return target(g.slug,eyeAt(frame,g.slug),wave,part,frame-wave.enter,g);
}
export function fresh(slug) {
  return {slug, mode:'ready', frame:0, x:128, y:124, down:false, hits:0, score:0, best:0,
    done:0, traps:0, cracked:0, mark:-1, pick:-1, charge:0, combo:0, fired:-cooldown, contact:-30,
    flash:null, misses:0, result:0};
}
export function start(g) {
  const {slug,best,x,y,down,px,py}=g;
  Object.assign(g,fresh(slug),{mode:'ride',best,x,y,down,px,py});
}
function fault(g,x,y,word,tone,fx) {
  g.combo=0;
  g.flash={frame:g.frame, x,y, word, bad:true};
  fx?.(word==='SKULL' || word==='BITTEN' ? 'danger' : 'miss');
  tone?.(98,.09);
}
function fire(g,tone,fx) {
  g.fired=g.frame;
  const {x,y,slug}=g;
  const d=targets(g).find(d=>!(d.skull && (g.traps & (1<<d.i))) && (slug==='cow-tow'
    ? abs(x-d.x)<=d.r+4 && abs(y-d.y)<=d.beam
    : hypot(x-d.x,y-d.y)<=d.r+5));
  if (!d) { fx?.('fire'); tone?.(145,.027); return; }
  const {i,j}=d;
  if (d.skull) {
    g.traps|=1<<i;
    g.score=max(0,g.score-150);
    fault(g,x,y,'SKULL',tone,fx);
    return;
  }
  if (slug==='croak' && !d.open) {
    fault(g,x,y,'WAIT',tone,fx);
    return;
  }
  if (slug==='sock-hop') {
    if (g.mark!==i) {
      g.mark=i; g.pick=j; g.charge=d.pattern;
      fx?.('contact');
      tone?.(520,.07);
      return;
    }
    if (j===g.pick) return;
    if (d.pattern!==g.charge) {
      g.mark=-1;
      fault(g,x,y,'ODD',tone,fx);
      return;
    }
  }
  if (slug==='floss-boss'||d.boss) {
    g.charge=g.mark===i ? g.charge+1 : 1;
    g.mark=i; g.contact=g.frame;
    if (g.charge<3) {
      fx?.('contact');
      tone?.((d.boss?130:260)*g.charge,.06);
      return;
    }
  }
  if (slug==='egg-moon' && !d.yolk) {
    g.cracked|=1<<i;
    fx?.('contact');
    tone?.(760,.04);
    tone?.(210,.09);
    return;
  }
  if (g.mark===i) g.mark=-1;
  g.done|=1<<i;
  g.hits++;
  g.combo=min(5,g.combo+1);
  const precise=hypot(x-d.x,y-d.y)<d.r*.5;
  const bonus=slug==='croak' ? abs(d.beat)<=5 : d.u<.45;
  const value=100+25*(g.combo-1)+Number(precise)*25+Number(bonus)*50;
  g.score+=value;
  // The encounter index locates flying fragments on other players' screens
  // too. No pose, pixel data or extra input messages travel with the hit.
  g.flash={frame:g.frame,x:d.x,y:d.y,word:'+'+value,hit:i,part:j};
  fx?.('hit');
  const note=[330,494,294,392,440,247][rides.indexOf(rideFor(slug))];
  tone?.(note*2**(g.combo/5),.11);
  tone?.(note/2,.07);
}

// Score only shots that could have been fired by the cartridge. The server
// advances through the quiet ticks too, so misses break the same streak.
export function tick(g, shot, tone, fx) {
  g.frame++;
  if (g.slug==='floss-boss' && g.frame-g.contact>13) g.mark=-1;
  for (const wave of tracks.get(g.slug)) {
    if (wave.enter+wave.life>g.frame) break;
    if (wave.enter+wave.life!==g.frame || (g.done & (1<<wave.i))) continue;
    if (g.mark===wave.i) g.mark=-1;
    g.misses++;
    fault(g,128,182,g.slug==='sock-hop'?'SPLAT':g.slug==='ghost-post'?'BITTEN':'MISSED',tone,fx);
  }
  if (shot && g.frame-g.fired>=cooldown) fire(g,tone,fx);
  if (g.frame===960) g.ahead=g.hits*2>=rideFor(g.slug).goal;
  if (g.frame===duration) {
    const won=g.hits>=rideFor(g.slug).goal;
    g.mode=won ? 'win' : 'lose';
    if (won) g.score+=5000;
    g.best=max(g.best,g.score);
    for (const hz of won ? [392,494,587,784] : [146,174]) tone?.(hz,.48);
  }
}

export function controls(g, {keys, pad, pointer:p, width=1080, height=1080}, tone, fx) {
  const has=key=>keys.includes(key) || !!pad?.down.includes(key);
  const axis=(a,b)=>abs(b)>.17 ? b : abs(a)>.17 ? a : 0;
  const dx=axis(pad?.leftX,pad?.rightX)+Number(has('ArrowRight')||has('KeyD'))-Number(has('ArrowLeft')||has('KeyA'));
  const dy=-axis(pad?.leftY,pad?.rightY)+Number(has('ArrowDown')||has('KeyS'))-Number(has('ArrowUp')||has('KeyW'));
  if (dx || dy) {
    g.x+=3.6*clamp(dx,-1,1);
    g.y+=3.6*clamp(dy,-1,1);
  } else if (p.active && (p.down || p.x!==g.px || p.y!==g.py)) {
    const k=256/min(width,height);
    g.x=128+(p.x-width/2)*k;
    g.y=128+(p.y-height/2)*k;
  }
  g.px=p.x; g.py=p.y;
  g.x=clamp(g.x,14,242); g.y=clamp(g.y,34,218);
  const down=!!(p.down || has('Space') || has('Enter') || has('KeyK') || has('KeyF') || has('A') || has('RightTrigger'));
  const press=down && !g.down;
  g.down=down;
  if (g.mode!=='ride') {
    if (g.mode==='win' || g.mode==='lose') {
      if (++g.result>=resultTicks) g.mode='board';
    } else if (press) {
      start(g);
      tone?.(392,.1); tone?.(587,.16);
    }
    return;
  }
  // Integer aim samples travel on the wire. Keep the fractional stick
  // position between shots so a slight deflection can still move the sight.
  if (down && g.frame+1-g.fired>=cooldown) {
    g.x=round(g.x); g.y=round(g.y);
  }
  tick(g,down,tone,fx);
}
