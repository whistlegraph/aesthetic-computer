import { model } from './paint.mjs';
import { gate, chamber, swimAxes } from './midlife.mjs';

// A single opening seen from both sides. Fade the light into the wall.
const threshold = model(({quad})=>{
  const {radius:r,z} = gate;
  const bands = [
    [r,0xe1fff0], [r+.064,0xbef7e9], [r+.08,0x488895],
    [r+.32,0x15445b], [r+1.8,0x072238], [32,0x031529],
  ];
  const point = (i,radius) => {
    const a = i*Math.PI/48;
    return [-gate.x+radius*Math.cos(a),radius*Math.sin(a),z];
  };
  for(let i=0;i<96;i++) for(let j=1;j<bands.length;j++) {
    const [a,c] = bands[j-1], [b,d] = bands[j];
    quad(point(i,a),point(i+1,a),point(i+1,b),point(i,b),[c,c,d,d]);
  }
});

const room = model(({quad})=>{
  const {width:w,height:h,end} = chamber;
  const z=gate.z, deep=0x042336, light=0x217487;
  const wall = (a,b,c,d)=>quad(a,b,c,d,[light,light,deep,deep]);
  wall([-w,h,end],[w,h,end],[w,-h,end],[-w,-h,end]);
  for (const x of [-w,w]) wall([x,h,z],[x,h,end],[x,-h,end],[x,-h,z]);
  quad([-w,h,z],[w,h,z],[w,h,end],[-w,h,end],0x318594);
  quad([-w,-h,z],[w,-h,z],[w,-h,end],[-w,-h,end],0x093249);
});
const mote = model(({box})=>box(0,0,0,.03,.03,.03,0x4c8796));

export function drawMidlife(p, state, aspect, time, still, look = state) {
  const {x,y,z} = state;
  const eye = {x:-x,y,z};
  const {forward} = swimAxes(state.phase ? look.yaw : 0,state.phase ? look.pitch : 0);
  p.look();
  p.planet=0;
  p.shiftX=p.shiftY=0;
  p.camera(eye,{x:eye.x-forward.x,y:y+forward.y,z:z+forward.z},aspect,0,72);
  p.draw(room);
  p.draw(threshold);
  // A few specks give depth when the opening is out of sight.
  const t = still ? 0 : time;
  for(let i=0;i<120;i++) p.draw(mote,17*Math.sin(i*17),((i*3.73+t*.17)%18)-9,(i*7.13%46)-19);
}
