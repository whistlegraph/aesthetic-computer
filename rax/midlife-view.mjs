import { model } from './paint.mjs';
import { gate, lift, warning, swimAxes } from './midlife.mjs';

const gold = 0xffdf93, pearl = 0xffffde, aqua = 0x73ffef, ink = 0x062844;
const hull = model(({box}) => {
  const {z} = gate, x = -gate.x;
  // Stacked galleries behind the glass, with a narrow band of light at each sill.
  for (let i=-3;i<=3;i++) {
    const y=i*3.8;
    for (const side of [-1,1]) {
      const cx=x+side*10;
      box(cx,y,z+3,15,3.8,3,ink);
      box(cx,y-1.35,z+1.25,15,.65,.8,0x155374);
      box(cx,y-1,z+.81,15,.085,.1,aqua);
      for (let j=0;j<10;j++) {
        const u=x+side*(3.25+j*1.5);
        box(u,y+.22,z+1.32,1.34,2,.18,[0x196282,0x23688d,0x1a456e,0x438b9c][(j+3*i+12)%4]);
        box(u,y+1,z+1.19,1.1,.09,.1,(i+j)%3 ? 0x81ccdd : gold);
        box(u,y-.62,z+1.1,.74,.3,.14,0x245574);
      }
    }
  }
  box(x,7.5,z+1,5,11,1,ink);
  box(x,-7.5,z+1,5,11,1,ink);

  for (const side of [-1,1]) box(x+side*2.27,0,z+.45,.65,4,1,ink);
  for (let ring=0;ring<3;ring++) for (let i=0;i<48;i++) {
    const a=i*Math.PI/24, r=gate.radius+.21*ring;
    box(x+r*Math.cos(a),r*Math.sin(a),z+.1*ring,.22,.22,.22,[pearl,gold,0x3187a0][ring]);
  }
});
const doors = [-1,1].map(side=>model(({box})=>{
  for (let i=-16;i<=16;i++) {
    const y=i/10, width=Math.sqrt(gate.radius**2-y*y);
    box(side*width/2,y,0,width,.101,.12,gold);
    box(side*width/2,y,-.085,width-.06,.101,.06,pearl);
  }
}));
const hall = model(({box,text})=>{
  box(0,-1.81,21,14,.2,22,0x134965);
  box(0,7,21,14,.2,22,0x0c5576);
  for (let i=-6;i<=6;i+=2) box(i,-1.7,21,.03,.02,22,0x339399);
  for (let i=12;i<=30;i+=2) {
    box(0,-1.7,i,14,.02,.03,0x339399);
    box(0,6.7,i,14,.35,.25,ink);
    for (const side of [-1,1]) {
      box(6*side,2.5,i,.35,8.5,.28,0x236584);
      box(6*side,2.5,i-.17,.09,8,.04,aqua);
      box(side*4,-1.68,i,.1,.03,1.6,gold);
    }
  }
  for (const side of [-1,1]) {
    for (let i=0;i<5;i++) {
      const x=side*(2.5+i*.66);
      box(x,4.6-i*.23,20,.72,.24,16,0x1a7888);
      box(x,4.45-i*.23,20,.08,.05,16,aqua);
    }
    for (let i=0;i<5;i++) {
      const z=16+2*i;
      box(-lift.x+side*1.45,-1.67,z,.11,.04,1.45,pearl);
    }
  }
  box(0,2,28,14,10,.4,ink);
  text('MIDLIFE',0,3.4,20,.086,aqua,true);
  box(-lift.x,.4,lift.z,3.6,4.2,.4,0x40868f);
  box(-lift.x,.25,lift.z-.25,3.25,3.9,.2,pearl);
  text('respawn',lift.x,1.2,lift.z-.4,.068,ink);
  for (const side of [-1,1]) {
    box(side*5,2,20,2,.33,14,0x185377);
    box(side*4,2,20,.1,.11,14,gold);
  }
});
const mote = model(({box})=>box(0,0,0,.045,.045,.045,0x70bcca));
const fish = model(({box})=>{
  box(0,0,0,.52,.16,.15,0x0c3954);
  box(-.3,0,0,.12,.25,.1,0x0c3954);
  box(.17,.025,-.08,.04,.04,.02,aqua);
});

export function drawMidlife(p, state, aspect, time, still, look = state) {
  const {phase,x,y,z} = state;
  const opening = phase==='lock' ? Math.min(1,state.time/.55) : 0;
  const walk = phase==='hall';
  const k = phase==='lock' ? Math.max(0,(state.time-.4)/.8) : 0;
  const eye = {x:-x+(x-gate.x)*k,y:y*(1-k),z:z-1.2+5.2*k+(walk?1.2:0)};
  const t = still ? 0 : time;
  p.look();
  p.planet=0;
  p.shiftX=p.shiftY=0;
  if (phase==='sink') {
    const {forward} = swimAxes(look.yaw,look.pitch);
    p.camera(eye,{x:eye.x-forward.x,y:eye.y+forward.y,z:eye.z+forward.z},aspect,0,72);
  } else {
    const target = walk ? -lift.x : -gate.x;
    const pan = walk ? .35 : .65;
    p.camera(eye,{x:eye.x+(target-eye.x)*pan,y:eye.y,z:eye.z+Math.max(3,(walk?lift.z:gate.z)-eye.z)},aspect,0,72);
  }
  if (walk || opening) p.draw(hall);
  if (!walk) {
    p.draw(hull);
    doors.forEach((door,i)=>p.draw(door,-gate.x+(i?1:-1)*2*opening,0,gate.z+.4));
    // Keep parallax visible when facing out to sea or swimming backward.
    for(let i=0;i<380;i++) p.draw(mote,20*Math.sin(i*17),((i*3.73+t*.53)%23)-10,(i*7.13%34)-23);
    // The only instruction hangs in the water just beneath the opening.
    if (phase==='sink') {
      const pulse = !still && y<=-warning ? 1+.12*Math.sin(10*t) : 1;
      p.draw(hint, -gate.x, -3.25, gate.z-.25,0,0,pulse);
    }
  }
  for (let i=0;i<16;i++) {
    const u = (t*.85+i*1.13)%25-12;
    p.draw(fish,u,(walk?3.65:2.7)+Math.sin(i*13)+.16*Math.sin(3*t+i),walk?26:(i%2 ? 7+i%3 : -11+i%5));
  }
}
const hint = model(({box,text})=>{
  text('keep swimming',0,0,0,.083,pearl);
  box(0,.7,0,.09,.46,.04,pearl);
  for (const side of [-1,1]) for(let i=1;i<=3;i++) box(side*i*.085,.93-i*.085,0,.095,.095,.04,pearl);
});
