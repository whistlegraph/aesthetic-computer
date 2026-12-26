// 🔁 Foundry Zombies goes round. The yard is the way in and the way out. Four
// halls wrap it clockwise, each open at one end to the last and at the other
// to the next: Forge (north), Depot (east), Mill (south), Press (west), yard.
//
// A run counts its spaces: 1 is the yard, shut. 2 is the yard with the door
// to the Forge open, 3 is the Forge, shut, and so on to 9, the Press. 10 opens
// the Press to the yard, and 11 is the yard again, won. Only the halls in play
// have a floor, so nobody can be left in one, nor get ahead.
const LO = -15.5, HI = 29.5, NEAR = 16, FAR = 29.5; // inside faces, before the turn
export const HALLS = Object.freeze(['Forge','Depot','Mill','Press']);
export const LOOP_SPACES = 11;
const compass = ['north','east','south','west'];

// Every hall is laid out as the northern one: a runs along it, b out from the
// yard. k quarter turns clockwise put it on its own side.
export const turn = (k,a,b) => k===0 ? {x:a,z:b} : k===1 ? {x:b,z:-a} : k===2 ? {x:-a,z:-b} : {x:-b,z:a};

const layouts = [
  // Three furnaces down the middle, under a gallery with a stair at each end.
  ({block,stairs}) => {
    for (const a of [2,10,18]) block('kiln',a-1.2,a+1.2,21.5,24.5,0,5.9);
    stairs(-5,2,27,FAR); block('deck',2,20,27,FAR,3.25,3.6); stairs(27,20,27,FAR);
    for (const a of [6,14]) block('crate',a-1,a+1,16.6,18.6,0,1.25);
  },
  // Containers from alternate walls. The way through winds between them.
  ({block}) => {
    [-4,2,8,14,20].forEach((a,i)=>{
      const inner = i%2===1;
      block('baffle',a-1.4,a+1.4,inner ? NEAR : 24,inner ? 21.5 : FAR,0,i%2 ? 2.5 : 5);
      if (i<4) block('crate',a+2.2,a+3.6,inner ? 27 : 17.4,inner ? 28.4 : 18.8,0,1.25);
    });
  },
  // Up the stair, over the millrace deck and down, or round between the posts.
  ({block,stairs}) => {
    stairs(-5,2,20.6,24.9); block('deck',2,14,20.6,24.9,3.25,3.6); stairs(21,14,20.6,24.9);
    for (const a of [3,8,13]) for (const b of [18.4,27.1]) block('pier',a-.7,a+.7,b-.7,b+.7,0,5);
    for (const a of [4.6,11.4]) block('pier',a-.5,a+.5,22.25,23.25,0,3.25);
  },
  // Two gates of steel, then an open floor round the press itself.
  ({block}) => {
    block('baffle',-4.5,-3.5,NEAR,24.2,0,5);
    block('baffle',1.5,2.5,21.3,FAR,0,5);
    block('pier',16.4,19.6,21.2,24.4,0,7);
    for (const [a,b] of [[12,18.5],[12,27],[24,18.5],[24,27]]) block('crate',a-1,a+1,b-1,b+1,0,1.25);
  },
];

export function zombieLoop(base, room, space) {
  const height = base.boxes.find(b=>b.field==='wall').yMax;
  const open = space%2===0, stage = Math.ceil(space/2); // the wave last begun here
  const here = stage>5 ? -1 : stage-2;                  // hall 0 to 3, or -1 for the yard
  const next = open ? (stage===5 ? -1 : stage-1) : here;
  const halls = [...new Set([here,next])], yard = halls.includes(-1);
  const boxes = [], gates = [];
  const add = (k,field,a,A,b,B,y,Y,more) => {
    const p=turn(k,a,b), q=turn(k,A,B);
    boxes.push(Object.freeze({type:'box',field,xMin:Math.min(p.x,q.x),xMax:Math.max(p.x,q.x),
      zMin:Math.min(p.z,q.z),zMax:Math.max(p.z,q.z),yMin:y,yMax:Y,...more}));
  };
  const slab = k => k===here && {slab:true,fieldKey:room,space};
  // A wall along a, with a doorway four metres wide and three and a half tall.
  const wall = (k,a,A,b,B,door) => {
    if (door==null) return add(k,'wall',a,A,b,B,0,height);
    add(k,'wall',a,door-2,b,B,0,height);
    add(k,'wall',door-2,door+2,b,B,3.5,height);
    add(k,'wall',door+2,A,b,B,0,height);
  };
  for (const k of halls) {
    if (k<0) {
      add(0,'floor',-16,16,-16,16,-.6,0,slab(k));
      // The hall beyond an open door brings the wall it shares.
      for (let i=0;i<4;i++) if (!halls.includes(i)) wall(i,i%2 ? LO : -16,i%2 ? -LO : 16,-LO,16);
      boxes.push(...base.boxes.filter(b=>!b.slab && b.field!=='wall'));
      continue;
    }
    add(k,'floor',-16,30,16,30,-.6,0,slab(k));
    wall(k,-16,30,FAR,30);
    add(k,'wall',HI,30,NEAR,FAR,0,height);
    if (k===0 || !halls.includes(k-1)) add(k,'wall',-16,LO,NEAR,FAR,0,height);
    wall(k,-16,30,-LO,NEAR,k===0 && yard ? -6.5 : k===3 && yard ? 6.5 : k<3 && halls.includes(k+1) ? 23 : null);
    layouts[k]({
      block:(field,a,A,b,B,y,Y)=>add(k,field,a,A,b,B,y,Y),
      // Twelve treads of 30 cm, climbing from one end of the run to the other.
      stairs(from,to,b,B) {
        const at=i=>from+(to-from)*i/12, s=Math.sign(to-from);
        for (let i=0;i<12;i++) {
          const p=turn(k,at(i),b), q=turn(k,at(i)+.09*s,B);
          add(k,'step',Math.min(at(i),at(i+1)),Math.max(at(i),at(i+1)),b,B,0,(i+1)*.3,
            {lip:[Math.min(p.x,q.x),Math.max(p.x,q.x),Math.min(p.z,q.z),Math.max(p.z,q.z)]});
        }
      },
    });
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
    ...turn(next,-14+2.3*(i>>2),[21,25,18,28][i%4]),floor:0,yaw:90*(next+1),pitch:0})));
  // Clear of the sill, so a closing door meets nobody.
  const through = p => {
    if (next<0) return p.x>-14.8 && p.x<16 && Math.abs(p.z)<16;
    const q = turn((4-next)%4,p.x,p.z);
    return q.x>(next ? -14.8 : -16) && q.x<30 && q.z>(next ? NEAR : 16.7) && q.z<30;
  };
  const list = Object.freeze(boxes);
  return Object.freeze({...base,space,loop:true,open,yard,won:stage>5,halls:Object.freeze(halls.filter(k=>k>=0)),
    slab:list.find(b=>b.slab),boxes:list,gates:Object.freeze(gates),starts,through,
    half:halls.length===1 && yard ? base.half : 30});
}
