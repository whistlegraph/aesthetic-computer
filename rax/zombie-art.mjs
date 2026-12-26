// The feet and head share the server's body box. Separate pivots let a
// shuffling walk turn into a reach without stretching the silhouette.
import { model } from './paint.mjs';
import { CFG, HZ } from './world.mjs';

const boot=0x211e35, bone=0xffefbf, socket=0x292039;
function infected(skin,shade,coat,trim,eye,width,kind) {
  const torso=model(({box})=>{
    box(0,.08,0,width*.83,.49,.33,coat,shade,coat);
    box(0,.29,0,width,.27,.37,coat,shade,coat);
    box(0,-.145,0,width*.82,.09,.35,boot,boot,boot);
    box(-.09,.10,.173,.043,.4,.018,trim,trim,trim);
    box(.1,.19,.189,.11,.077,.019,trim,trim,trim);
    box(.14,-.21,0,.09,.1,.3,coat,shade,coat);
    box(0,.47,.043,.21,.19,.21,shade,shade,shade);
    if (kind==='brute') for (const side of [-1,1]) {
      box(side*.29,.36,.02,.24,.24,.44,trim,coat,trim);
      box(side*.29,.37,.247,.145,.06,.018,boot);
    }
    if (kind==='spitter') for (const side of [-1,1])
      box(side*.215,.37,-.14,.15,.28,.23,eye,trim,eye);
  });
  const head=model(({box})=>{
    box(0,.01,0,.395,.373,.366,skin,shade,skin);
    box(-.052,.205,-.04,.26,.04,.25,shade,shade,shade);
    box(.115,.208,.034,.09,.042,.12,trim,trim,trim);
    box(0,.045,.185,.346,.113,.024,socket,socket,socket);
    box(-.09,.031,.201,.064,.05,.02,eye,eye,eye);
    box(.083,.055,.201,.091,.077,.02,eye,eye,eye);
    box(.01,-.094,.192,.226,.106,.027,socket,socket,socket);
    box(.068,-.062,.212,.042,.042,.012,bone,bone,bone);
    box(-.044,-.136,.212,.049,.052,.012,bone,bone,bone);
    if (kind==='spitter') box(-.008,-.125,.233,.119,.135,.086,eye,trim,eye);
    if (kind==='runner') box(0,.143,0,.411,.06,.385,coat,coat,coat);
  });
  const arm=model(({box})=>{
    box(0,-.087,0,.171,.278,.224,coat,shade,coat);
    box(0,-.243,0,.154,.058,.194,trim,trim,trim);
    box(0,-.395,.024,.135,.26,.147,skin,shade,skin);
    box(0,-.566,.05,.161,.122,.157,skin,shade,skin);
    for(const dx of [-.05,.03]) box(dx,-.661,.052,.054,.083,.086,skin,shade,skin);
  });
  const leg=model(({box})=>{
    box(0,-.178,0,.214,.384,.243,0x37364c,boot,boot);
    box(0,-.451,.008,.179,.197,.201,shade,shade,skin);
    box(0,-.625,.033,.2,.247,.266,boot,boot,boot);
    box(0,-.71,.119,.224,.144,.224,boot,boot,0x38354a);
  });
  return {torso,head,arm,leg,width};
}
const parts={
  walker:infected(0x94e29c,0x468580,0x327398,0xffd966,0xffdf43,.50,'walker'),
  runner:infected(0xff9d77,0xad4556,0xe82d39,0xffb149,0xfff698,.41,'runner'),
  brute:infected(0xcf9bfc,0x804da5,0x644087,0xe859b7,0xffaa44,.64,'brute'),
  spitter:infected(0xb5ee54,0x479348,0x427545,0x91d321,0xe7ff42,.49,'spitter'),
};
const ring=model(({quad})=>{
  const point=(i,r)=>[Math.sin(i*Math.PI/12)*r,0,Math.cos(i*Math.PI/12)*r];
  for(let i=0;i<24;i++)
    quad(point(i,1.33),point(i,1.45),point(i+1,1.45),point(i+1,1.33),i%2 ? 0xf2ff3b : 0x73ef28);
});

export function drawZombie(draw,p,tick,volumes) {
  const {torso,head,arm,leg,width}=parts[p.kind];
  const yaw=p.yaw*Math.PI/180, dx=Math.cos(yaw), dz=-Math.sin(yaw);
  const runner=p.kind==='runner', heavy=p.kind==='brute', wind=p.wind;
  const t=wind ? Math.min(1,Math.max(0,(tick-wind.start)/(wind.end-wind.start))) : 0;
  const phase=tick/HZ*(runner ? 13 : heavy ? 5.3 : 7.3) + Number(p.id.slice(1))*2.4;
  const stride=Math.sin(phase)*Math.min(1,(p.speed||0)/1.8);
  const y=p.y-CFG.eyeHeight+.78+.034*Math.abs(stride);
  const lean=.18+.075*stride-.43*Math.sin(Math.PI*t)+.2*t;
  draw(torso,p.x,y+.19,p.z,yaw,lean,1,.036*stride);
  draw(head,p.x-dz*.102,y+.864,p.z+dx*.102,yaw,lean*.45,1,.16+.065*Math.sin(phase*.5));
  for(const side of [-1,1]) {
    const hop=side*stride;
    draw(leg,p.x+dx*side*.125,y,p.z+dz*side*.125,yaw,hop*(runner ? .76 : .48));
    const reach=(runner ? -.62 : -1.19)+.21*side-hop*(runner ? .87 : .26);
    draw(arm,p.x+dx*side*width*.56,y+.47,p.z+dz*side*width*.56,yaw,
      reach-1.17*Math.sin(t*Math.PI)+.29*t,heavy ? 1.19 : 1,side*.1);
  }
  if (!wind) return;
  volumes?.glint([p.x-dz*.34,p.y-.04,p.z+dx*.34],.41+.36*t,wind.aim ? [.66,1,.04] : [1,.22,.03],.84);
  if (wind.aim) {
    const [x,floor,z]=wind.aim;
    draw(ring,x,floor+.027,z,0);
    draw(ring,x,floor+.032,z,0,0,Math.max(.035,1-t));
  }
}

// Use the same delayed presentation clock as the players, with immediate
// removal on a kill. IDs are unique across runs in a room.
export function sampleSurvival(history,tick) {
  const latest=history.at(-1)?.survival;
  if (!latest || !latest.foes.length) return latest;
  let i=Math.max(0,history.length-2);
  while(i>0 && history[i].tick>tick) i--;
  const a=history[i], b=history[i+1] || a;
  if (!a.survival || !b.survival) return latest;
  const span=Math.max(1,b.tick-a.tick), t=Math.max(0,Math.min(1,(tick-a.tick)/span));
  return {...latest,foes:latest.foes.map(p=>{
    const from=a.survival.foes.find(z=>z.id===p.id), to=b.survival.foes.find(z=>z.id===p.id);
    if (!from || !to) return p;
    const dx=to.x-from.x,dz=to.z-from.z,turn=((to.yaw-from.yaw+540)%360)-180;
    return {...p,x:from.x+t*dx,y:from.y+(to.y-from.y)*t,z:from.z+t*dz,
      yaw:from.yaw+t*turn,speed:Math.hypot(dx,dz)*HZ/span};
  })};
}

export function survivalObjective({phase,wave,space,total,foes,until,kills,waiting},tick,me,field) {
  if (phase==='ready' && !until)
    return {name:'WAVE',progress:'1/'+total,action:'Sign in to play',count:0};
  const seconds=Math.max(1,Math.ceil((until-tick)/HZ));
  const progress=Math.min(total,phase==='break' && field?.gates ? wave+1 : wave || 1)+'/'+total;
  const gate=phase==='break' && field?.gates?.find(g=>g.open && g.wave===wave+1);
  if (gate?.loop) {
    const inside=me?.alive && field.through(me);
    return {name:'WAVE',progress:wave+'/'+total,count:until ? seconds : 0,
      action:inside && waiting ? 'Waiting for '+waiting+' more' : gate.home ? 'Back to the yard ('+gate.side+')' : 'On to the '+gate.name+' ('+gate.side+')'};
  }
  if (phase==='won' && field?.loop) return {name:'WAVE',progress:progress+' WON',count:0,action:kills+' kills / South window'};
  const danger=me?.alive && foes.some(({wind})=>wind?.aim && wind.seat===me.seat &&
    Math.hypot(me.x-wind.aim[0],me.y-CFG.eyeHeight-wind.aim[1],me.z-wind.aim[2])<=1.45);
  const action=danger ? 'Dodge the spit!' : phase==='fight' ? foes.length+(foes.length===1 ? ' zombie left' : ' zombies left')
    : gate ? gate.name+' open ('+gate.side+')'
    : phase==='break' && field?.loop ? 'Door shut. Next wave in '+seconds
    : phase==='break' ? 'Clear! Next wave in '+seconds
    : phase==='ready' ? 'Zombies in '+seconds
    : kills+(kills===1 ? ' kill' : ' kills')+' / Bowl in '+seconds;
  const result=phase==='won' ? ' WON' : phase==='lost' ? ' LOST' : '';
  return {name:'WAVE',progress:progress+result,action,count:gate ? seconds : 0};
}
