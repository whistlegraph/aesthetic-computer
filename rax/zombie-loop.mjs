// 🔁 Foundry Zombies goes round. The yard is the way in and the way out. Four
// halls wrap it clockwise, each open at one end to the last and at the other
// to the next: Forge (north), Depot (east), Mill (south), Press (west), yard.
//
// A run counts its spaces: 1 is the yard, shut. 2 is the yard with the door
// to the Forge open, 3 is the Forge, shut, and so on to 9, the Press. 10 opens
// the Press to the yard, and 11 is the yard again, won. Only the halls in play
// have a floor, so nobody can be left in one, nor get ahead.
const LO = -15.5, HI = 29.5, NEAR = 16; // inside faces, before the turn
export const HALLS = Object.freeze(['Forge','Depot','Mill','Press']);
export const LOOP_SPACES = 11;
const compass = ['north','east','south','west'];

// Every hall is laid out as the northern one: a runs along it, b out from the
// yard. k quarter turns clockwise put it on its own side.
export const turn = (k,a,b) => k===0 ? {x:a,z:b} : k===1 ? {x:b,z:-a} : k===2 ? {x:-a,z:-b} : {x:-b,z:a};

// Each hall is one idea and its own hour of the day. `far` is how deep it goes,
// `stand` the four rows its sixteen places stand in.
const clear = {rain:0,snow:0,cloud:.04,wind:1.2,gust:2,from:155};
const plans = [
  // Forge. A low tunnel that winds between furnaces, from one wall and the other.
  {far:26.5, stand:[17.6,20.1,22.6,25.1], sun:.92, weather:clear, layout(block) {
    block('ceiling',LO,HI,NEAR,26.5,4.6,5);
    for (const a of [-1,13]) block('kiln',a-1.2,a+1.2,21,26.5,0,4.6);
    for (const a of [6,18.4]) block('kiln',a-1.2,a+1.2,NEAR,21.5,0,4.6);
  }},
  // Depot. A wide yard in the sun, with a few great containers to go round.
  {far:39.5, stand:[19,25,30,36], sun:.5, weather:clear, layout(block) {
    const box = (tone,a,A,b,B,y=0) => block('container',a,A,b,B,y,y+2.8,{tone});
    box(0,-4,2.5,31,34); box(1,1,4,19,25.5);
    box(2,9,15.5,26,29); box(3,10.5,17,26,29,2.8);
    box(1,10,16.5,35,38); box(0,22,25,28,34.5);
  }},
  // Mill. A stepped hill fills the room. Go over the top, or round its foot.
  {far:37.5, stand:[17.6,24,30,35.9], sun:.33, weather:{...clear,cloud:.3}, layout(block) {
    for (let i=0;i<12;i++) block('bank',-6+i/2,20-i/2,18.5+i/2,35-i/2,0,(i+1)*.3,{tone:i%2});
    block('pier',6.25,7.75,26,27.5,3.6,9.4);
  }},
  // Press. One block to the full height, so the room is a ring.
  {far:37.5, stand:[19,25,30,35], sun:.745, weather:{...clear,cloud:.2}, layout(block) {
    block('press',1,15,22.5,31.5,0,9.4);
  }},
];
export const hallFar = k => plans[k].far;

export function zombieLoop(base, room, space) {
  const height = base.boxes.find(b=>b.field==='wall').yMax;
  const open = space%2===0, stage = Math.ceil(space/2); // the wave last begun here
  const here = stage>5 ? -1 : stage-2;                  // hall 0 to 3, or -1 for the yard
  const next = open ? (stage===5 ? -1 : stage-1) : here;
  const halls = [...new Set([here,next])], yard = halls.includes(-1);
  const boxes = [], gates = [];
  const add = (k,field,a,A,b,B,y,Y,more) => {
    const p=turn(k,a,b), q=turn(k,A,B);
    boxes.push(Object.freeze({type:'box',field,...(k>=0 && {hall:k}),xMin:Math.min(p.x,q.x),xMax:Math.max(p.x,q.x),
      zMin:Math.min(p.z,q.z),zMax:Math.max(p.z,q.z),yMin:y,yMax:Y,...more}));
  };
  const slab = k => k===here && {slab:true,fieldKey:room,space};
  // A wall along a, with a doorway four metres wide and three and a half tall.
  const wall = (k,a,A,b,B,door,more) => {
    if (door==null) return add(k,'wall',a,A,b,B,0,height,more);
    add(k,'wall',a,door-2,b,B,0,height,more);
    add(k,'wall',door-2,door+2,b,B,3.5,height,more);
    add(k,'wall',door+2,A,b,B,0,height,more);
  };
  for (const k of halls) {
    if (k<0) {
      add(0,'floor',-16,16,-16,16,-.6,0,{...slab(k),hall:null});
      // The hall beyond an open door brings the wall it shares.
      for (let i=0;i<4;i++) if (!halls.includes(i)) wall(i,i%2 || (i===0 && halls.includes(3)) ? LO : -16,i%2 || (i===2 && halls.includes(3)) ? -LO : 16,-LO,16,null,{hall:null});
      boxes.push(...base.boxes.filter(b=>!b.slab && b.field!=='wall'));
      continue;
    }
    const {far,layout} = plans[k], next = k<3 && halls.includes(k+1);
    add(k,'floor',-16,30,16,far+.5,-.6,0,slab(k));
    wall(k,-16,30,far,far+.5);
    add(k,'wall',HI,30,NEAR,far,0,height);
    if (k===0 || !halls.includes(k-1)) add(k,'wall',-16,LO,NEAR,far,0,height);
    // The shared wall reaches as far as the deeper of its two rooms.
    wall(k,halls.includes(k-1) && k ? LO : -16,next ? Math.max(30,plans[k+1].far+.5) : 30,-LO,NEAR,k===0 && yard ? -6.5 : k===3 && yard ? 6.5 : next ? 23 : null);
    layout((field,a,A,b,B,y,Y,more)=>add(k,field,a,A,b,B,y,Y,more));
  }
  // A door stands on the near face of its wall, and points the way through.
  function gate(from, more) {
    const out = from<0, k = out ? 0 : from;
    const at = out ? {x:-6.5,z:-LO} : turn(k,from===3 ? 6.5 : 23,NEAR);
    const way = turn(k,0,out ? 1 : -1);
    const dx=way.x || 0, dz=way.z || 0;
    const side = compass[dz>0 ? 0 : dx>0 ? 1 : dz<0 ? 2 : 3];
    // Seen from the room it leads into, it is on the other face, turned about.
    gates.push(Object.freeze({side,floor:0,loop:true,
      ...(more.shut ? {dx:-dx,dz:-dz,x:at.x+dx*.5,z:at.z+dz*.5} : {dx,dz,...at}),...more}));
  }
  const leaves = {wave:stage+1,name:HALLS[stage-1] ?? 'Yard',home:stage===5};
  const shut = name => ({wave:0,name,open:false,shut:true});
  if (stage<=5) gate(here,{...leaves,open});
  if (here>=0) gate(here-1,shut(HALLS[here]));
  if (yard && stage!==5) gate(3,shut('Yard'));
  if (yard && stage>1) gates.push(Object.freeze({wave:0,name:HALLS[0],open:false,dx:0,dz:1,x:-6.5,z:-LO,side:'north',floor:0,loop:true,closed:true}));

  // Come back to life, and find the guns, in the room the team is bound for.
  const starts = next<0 ? base.starts : Object.freeze(Array.from({length:16},(_,i)=>Object.freeze({
    ...turn(next,-14+2.3*(i>>2),plans[next].stand[i%4]),floor:0,yaw:90*(next+1),pitch:0})));
  // Clear of the sill, so a closing door meets nobody.
  const through = p => {
    if (next<0) return p.x>-14.8 && p.x<16 && Math.abs(p.z)<16;
    const q = turn((4-next)%4,p.x,p.z);
    return q.x>(next ? -14.8 : -16) && q.x<30 && q.z>(next ? NEAR : 16.7) && q.z<plans[next].far+.5;
  };
  const list = Object.freeze(boxes);
  return Object.freeze({...base,space,loop:true,open,yard,won:stage>5,halls:Object.freeze(halls.filter(k=>k>=0)),
    slab:list.find(b=>b.slab),boxes:list,gates:Object.freeze(gates),starts,through,
    // The sky is the room's own, from the moment its door shuts.
    ...(here>=0 && {sun:plans[here].sun,weather:Object.freeze(plans[here].weather)}),
    half:Math.max(...halls.map(k=>k<0 ? base.half : Math.max(30,plans[k].far+.5)))});
}
