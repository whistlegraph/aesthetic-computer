// Breakwater circuit. Build a closed, arc-length sampled centreline so
// steering, the road mesh and the chase camera all use metres along the lap.
const bends=[
  [-112,0,-66],[-112,0,-12],[-114,1,54],[-86,5,101],[-37,8,102],
  [6,4,70],[43,1,75],[86,.2,100],[126,0,77],[128,1,31],
  [93,3,3],[60,6,-15],[59,7,-53],[91,4,-92],[66,2,-133],
  [4,0,-129],[-65,0,-136],[-106,0,-116],
];
const {hypot,min,max,atan2,floor,PI}=Math;
export const clamp=(x,a,b)=>max(a,min(b,x));
export const mix=(x,y,t)=>x+(y-x)*t;
export const angle=a=>a-2*PI*floor((a+PI)/(2*PI));
export const roadHalf=6.6;
export const stations=384;
export const tint=[0xff5033,0x22deff];
function build() {
  const curve=[], count=bends.length;
  let distance=0;
  for(let i=0;i<=count*64;i++) {
    const j=floor(i/64),t=i/64-j;
    const [x,y,z]=[0,1,2].map(k=>{
      const a=bends[(j+count-1)%count][k], b=bends[j%count][k];
      const c=bends[(j+1)%count][k], d=bends[(j+2)%count][k];
      return b+t*.5*((c-a)+t*(2*a-5*b+4*c-d+t*(3*(b-c)+d-a)));
    });
    const p=curve.at(-1);
    if(p)distance+=hypot(x-p.x,y-p.y,z-p.z);
    curve.push({x,y,z,distance});
  }
  const points=[], stride=distance/stations;
  let k=1;
  for(let i=0;i<stations;i++) {
    const at=i*stride;
    while(curve[k].distance<at) k++;
    const a=curve[k-1], b=curve[k], t=(at-a.distance)/(b.distance-a.distance);
    points.push({x:mix(a.x,b.x,t),y:mix(a.y,b.y,t),z:mix(a.z,b.z,t)});
  }
  for(const [i,p] of points.entries()) {
    const a=points[(i+stations-1)%stations], b=points[(i+1)%stations];
    p.yaw=atan2(b.x-a.x,b.z-a.z);
    p.grade=(b.y-a.y)/(2*stride);
  }
  for(const [i,p] of points.entries()) {
    const a=points[(i+stations-2)%stations], b=points[(i+2)%stations];
    p.curve=angle(b.yaw-a.yaw)/(4*stride);
    p.bank=clamp(-p.curve*3.1,-.12,.12);
  }
  return {points,distance,stride};
}
const {points,distance,stride}=build();
export const length=distance, step=stride;
export function road(s) {
  const n=s/step, k=floor(n), i=((k%stations)+stations)%stations;
  const a=points[i], b=points[(i+1)%stations], t=n-k;
  const yaw=a.yaw+angle(b.yaw-a.yaw)*t;
  return {x:mix(a.x,b.x,t),y:mix(a.y,b.y,t),z:mix(a.z,b.z,t),yaw,
    c:Math.cos(yaw),s:Math.sin(yaw),grade:mix(a.grade,b.grade,t),
    bank:mix(a.bank,b.bank,t),curve:mix(a.curve,b.curve,t)};
}
export const point=(p,side,height=0,forward=0)=>[
  p.x+p.c*side+p.s*forward,p.y+height+p.bank*side+p.grade*forward,p.z-p.s*side+p.c*forward,
];
export const separation=(a,b)=>a-b-length*floor((a-b)/length+.5);
