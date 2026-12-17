import { placement, proof } from './gib-t-product.mjs';
import { keyOf } from './textures.mjs';
import { model } from './paint.mjs';
import { gate, chamber, swimAxes, pullSeconds } from './midlife.mjs';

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

export function drawMidlife(p, state, aspect, time, still, look = state, display = null) {
  const {x,y,z} = state;
  const eye = {x:-x,y,z};
  const pull = still ? 0 : (state.pull || 0)/pullSeconds;
  const tilt = pull*pull*(3-2*pull);
  const pitch = state.phase ? look.pitch ?? 0 : 0;
  const {forward} = swimAxes(state.phase ? look.yaw : 0,pitch-(pitch+66)*tilt);
  p.look();
  p.planet=0;
  p.shiftX=p.shiftY=0;
  p.camera(eye,{x:eye.x-forward.x,y:y+forward.y,z:z+forward.z},aspect,0,72+12*tilt);
  p.draw(room);
  p.draw(threshold);
  // A few specks give depth when the opening is out of sight.
  // Specks below the lip rush up past the swimmer even facing open water.
  if (pull) for(let i=0;i<64;i++) {
    const a = i*2.4, r = 1.3+i%7*.42;
    p.draw(mote,-gate.x+r*Math.cos(a),-2-i*.32,gate.z-2+r*Math.sin(a));
  }
  const t = still ? 0 : time;
  if (display && state.phase === 'hall') {
    const drift = still ? 0 : Math.sin(t*.9);
    p.draw(display.mesh,0,.14*drift,chamber.end-.8,.065*drift,0,1,.02*drift);
  }
  for(let i=0;i<120;i++) p.draw(mote,17*Math.sin(i*17),((i*3.73+t*.17)%18)-9,(i*7.13%46)-19);
}

// An unlisted, local texture. It must never join the stills in a death tape.
export function gibDisplay(textures) {
  const texture = keyOf('fn:gib-t:256');
  let frame = null, changed = false;
  textures.register('gib-t', (pixels,width,height) => {
    if (!changed) return false;
    changed = false;
    if (!frame) { pixels.fill(0); return; }
    const mini = document.createElement('canvas');
    mini.width = width;
    mini.height = height;
    const g = mini.getContext('2d');
    g.drawImage(frame.canvas,0,0,width,height);
    pixels.set(g.getImageData(0,0,width,height).data);
  });
  return {
    get frame() { return frame; },
    clear() {
      if (!frame) return;
      frame = null;
      changed = true;
    },
    // Called in the same task as present(), before the GPU discards the buffer.
    capture(surface, seat, life, room) {
      let source;
      try { source = surface(); } catch { return; }
      if (!source.width || !source.height) return;
      const canvas = document.createElement('canvas');
      const k = Math.min(1,2048/Math.max(source.width,source.height));
      canvas.width = Math.round(source.width*k);
      canvas.height = Math.round(source.height*k);
      const g = canvas.getContext('2d',{alpha:false});
      try {
        g.drawImage(source,0,0,canvas.width,canvas.height);
        g.getImageData(0,0,1,1); // Skip a tainted surface without breaking play.
      } catch { return; }
      const patch = placement(canvas.width,canvas.height);
      frame = { seat, life, room, canvas, patch, mesh:garment(texture,patch) };
      changed = true;
      textures.resolve(texture);
    },
  };
}

function garment(texture, patch) {
  return model(({quad,tri})=>{
    // Cloth faces the entrance. The side seams and sleeves turn away from it.
    const point = ([x,y,z=0]) => [(240-x)/60,(240-y)/60,z];
    const panel = (points,ink,wear) => quad(...points.map(point),ink,wear);
    const black = 0x080c13, fold = 0x1a2632, rim = 0x7bd5ce;
    panel([[100,96],[380,96],[385,443],[95,443]],[fold,black,fold,black]);
    for (const side of [-1,1]) {
      const half = (points,ink) => panel(points.map(([x,y,z])=>[240+side*x,y,z]),ink);
      half([[52,31],[142,61,.08],[140,96],[0,96]],[0x31434b,fold,black,fold]);
      half([[142,61,.08],[231,178,.44],[152,223,.39],[140,197]],[0x334453,fold,black,fold]);
      half([[140,96],[142,61,.08],[140,197,-.02],[119,265,-.04]],[black,fold,black,0x212f39]);
      half([[225,170,.39],[230,177,.41],[152,222,.36],[151,215,.34]],0x405963);
      half([[142,61,.08],[144,60,.08],[233,178,.44],[231,178,.44]],rim);
      half([[51,30],[53,32],[142,63,.08],[144,60,.08]],rim);
      half([[140,197],[142,197],[147,445],[145,443]],0x3a676e);
      half([[0,96],[0,70],[52,31],[90,96]],fold);
    }
    for (let i=0;i<24;i++) {
      const edge = (j,r) => [240+r*Math.cos(j*Math.PI/24),31+.68*r*Math.sin(j*Math.PI/24),-.04];
      tri(point([240,38]),point(edge(i,52)),point(edge(i+1,52)),0x050a10);
      panel([edge(i,52),edge(i+1,52),edge(i+1,58),edge(i,58)],0x42616b);
    }
    panel([[96,437,-.01],[384,437,-.01],[385,443,-.01],[95,443,-.01]],0x273642);
    const x=proof.left+patch.left/10, y=proof.top+patch.top/10;
    const r=x+patch.width/10, b=y+patch.height/10;
    panel([[x,y,-.05],[r,y,-.05],[r,b,-.05],[x,b,-.05]],0xffffff,{ texture });
  });
}
