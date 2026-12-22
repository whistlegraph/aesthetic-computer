// The shell and the sights are the handheld's KidLisp program (armory.mjs).
// Mount the glass and its lights on the upper facet facing the player.
// These are actual parts of the gun, also visible on the rack and in films.
import { model } from './paint.mjs';
import { HZ } from './world.mjs';
import { isLauncher, ROCKET_CLIP, rocketCooldown } from './raxette.mjs';

const mint=0x69ffef, ice=0xd9fcff, coral=0xff4873, shell=0xe2efff, dark=0x191634;
const tau=2*Math.PI;

// The two swept handles in $rox are capsules 1 and 2. Work in their
// own axes so the glove stays put when the sleeve recoils or the eye tilts.
export const roxGrip = {
  part: 1, pitch: Math.atan2(.068, .267),
  wrist: [-.046,-.093,-.118], palm: [-.062,0,-.044], thumb: [.052,.043,.012],
  fingers: [[-.002,.068,.064],[.025,.027,.058],[.022,-.012,.058],[.018,-.05,.056]],
  support: {
    part: 2, pitch: Math.atan2(.1, .173), offset: -.023, curl: .049,
    wrist: [.051,-.105,-.106], palm: [.055,0,-.038], thumb: [-.046,.052,.007],
    fingers: [[-.041,.056,.027],[-.04,.019,.027],[-.039,-.018,.028],[-.035,-.055,.03]],
  },
};

export const roxCase=model(({quad,tri})=>{
  // Taper the sleeve into the barrel and sweep the two side vanes back.
  const ring=(n,r,z)=>[Math.sin(n*tau/8)*r,.4+Math.cos(n*tau/8)*r,z];
  for (let i=0;i<8;i++) {
    const bevel=(a,b,r,s,ink,edge)=>quad(ring(i,r,a),ring(i+1,r,a),ring(i+1,s,b),ring(i,s,b),
      [ink,ink,edge,edge]);
    bevel(-.28,-.259,.066,.091,0x262041,0x918be0);
    tri(ring(i,.066,-.28),ring(i+1,.066,-.28),[0,.4,-.279],[0x17132e,0x17132e,0x463765]);
    bevel(-.261,-.214,.091,.096,0x494284,0x968eff);
    bevel(.227,.271,.096,.088,0x9393d4,shell);
    bevel(.422,.442,.088,.097,shell,coral);
    // The dark aperture down the centre of the luminous muzzle.
    bevel(.55,.581,.076,.046,0x1d2441,0x08091c);
  }
  for (const side of [-1,1]) {
    const p=(x,y,z)=>[x*side,y,z];
    const a=p(.072,.406,.41), b=p(.136,.354,.202), c=p(.069,.338,.17), d=p(.087,.373,.313);
    tri(a,b,d,[shell,coral,0xb8b9ff]);
    tri(d,b,c,[0x8782c9,0xfe576c,0x342965]);
    tri(a,c,b,0x524486);
    tri(a,d,c,0x454067);
    // Three cooling slots cut across the pearl nose.
    for (let i=0;i<3;i++) {
      const z=.285+i*.036;
      quad(p(.082,.419,z),p(.082,.419,z+.017),p(.066,.454,z+.044),p(.066,.454,z+.027),dark);
    }
  }
});

// Local u runs towards the back of the launcher, v towards the sights.
// Round a rectangle on the tilted display without a screen texture.
function panel({quad,tri}) {
  const point=(u,v,h)=>[.8*h-.6*v,.4+.6*h+.8*v,.03-u];
  return (x,y,w,h,r,depth,ink,skirt)=>{
    const p=(a,b)=>point(x+a,y+b,depth);
    if (!r) return quad(p(-w/2,h/2),p(w/2,h/2),p(w/2,-h/2),p(-w/2,-h/2),ink);
    const center=p(0,0), corners=[];
    for (let j=0;j<4;j++) {
      const a=(j===0 || j===3 ? 1 : -1)*(w/2-r), b=(j<2 ? 1 : -1)*(h/2-r);
      for (let k=0;k<=3;k++) {
        const t=(j+k/3)*tau/4;
        corners.push(p(a+r*Math.cos(t),b+r*Math.sin(t)));
      }
    }
    for (let i=0;i<corners.length;i++) {
      const a=corners[i], b=corners[(i+1)%corners.length];
      tri(center,a,b,ink);
      if (skirt) {
        const base=([x,y,z])=>[x-.04,y-.03,z];
        quad(a,b,base(b),base(a),[ink,ink,skirt,skirt]);
      }
    }
  };
}

export const roxGlass=model(art=>{
  // A rounded bezel with a dark lower lip, inset glass and a glint.
  const pad=panel(art);
  pad(0,0,.282,.144,.039,.105,0x958cde,0x3e357a);
  pad(0,0,.274,.138,.036,.107,0xf6f5ff);
  pad(0,0,.258,.124,.031,.109,0x211c48);
  pad(0,0,.243,.111,.027,.110,0x0b102c);
  pad(-.042,.048,.112,.003,0,.111,0x46548b);
});

export function roxState(item,tick,still=false) {
  const ammo=item.ammo ?? ROCKET_CLIP;
  const age=item.shotAt==null ? Infinity : Math.max(0,(tick-item.shotAt)/HZ);
  const charge=Math.min(1,age/rocketCooldown(item));
  const filling=charge<1 && ammo===ROCKET_CLIP && isLauncher(item.id);
  const cells=filling ? Math.floor(charge*ROCKET_CLIP) : ammo;
  const blink=!still && tick%(4*HZ)<.09*HZ;
  const face=charge<1 ? (age<.18 && !still ? 'squint' : 'o') : blink ? 'blink' : 'smile';
  return {cells,face,charge:Math.floor(8*charge)};
}

// A fixed palette of immutable meshes. A wrist recording may keep one
// while the next frame lights another cell or changes expression.
const displays=new Map();
export function roxDisplay(item,tick,still) {
  const {cells,face,charge}=roxState(item,tick,still), key=face+cells+charge;
  if (displays.has(key)) return displays.get(key);
  const made=model(art=>{
    const pad=panel(art);
    const pixel=(x,y,w,h,ink,depth=.112)=>pad(x*.001,y*.001,w*.001,h*.001,0,depth,ink);
    const ink=charge===8 ? mint : 0xffcc62;
    for (const side of [-1,1]) {
      const x=side*41;
      if (face==='squint') {
        for (let k=-2;k<=2;k++) pixel(x+side*Math.abs(k)*7,12+k*6,11,7,ice);
      } else if (face==='blink') pixel(x,8,27,6,ink);
      else {
        pixel(x,12,16,24,ink);
        pixel(x,12,10,31,ink);
        pixel(x-3,19,6,7,0xffffff,.113);
      }
      pixel(side*66,-2,17,7,coral);
      // Twin dots frame the sights, leaving the centre clear when raised.
      const p=(x,y)=>[side*x,y,-.106];
      art.quad(p(.021,.516),p(.033,.516),p(.033,.527),p(.021,.527),ink);
    }
    if (face==='o') {
      pixel(0,-2,13,17,ice);
      pixel(0,-2,6,9,0x10142e,.113);
    } else {
      pixel(0,-9,23,5,ice);
      for (const side of [-1,1]) pixel(side*12,-5,6,9,ice);
    }
    for (let i=0;i<ROCKET_CLIP;i++) pixel((i-2)*35,-33,27,9,
      i<cells ? cells===1 ? coral : mint : 0x393762);
    // A continuous charge strip on the nose can be read even in profile.
    const rail=(a,b,color)=>art.quad([.055,.464,a],[.03,.479,a],[.03,.479,b],[.055,.464,b],color);
    const end=.272+.148*charge/8;
    if (charge>0) rail(.272,end,ink);
    if (charge<8) rail(end,.42,0x453962);
    // A thin light pipe wraps the tail. The shooter sees it while reloading.
    const point=(i,z)=>[.095*Math.sin(i*tau/8),.4+.095*Math.cos(i*tau/8),z];
    // The tail cap fills clockwise, one eighth of the recharge per segment.
    const cap=(i,r)=>[r*Math.sin(i*tau/8),.4+r*Math.cos(i*tau/8),-.281];
    for (let i=0;i<8;i++) {
      art.quad(point(i,-.249),point(i+1,-.249),point(i+1,-.241),point(i,-.241),charge===8 ? mint : coral);
      const a=.09+i, b=.91+i;
      art.quad(cap(a,.048),cap(b,.048),cap(b,.055),cap(a,.055),i<charge ? ink : 0x493c65);
      art.tri(cap(i,i%2 ? .011 : .034),cap(i+1,i%2 ? .034 : .011),cap(0,0),
        [charge===8 ? mint : coral,charge===8 ? mint : coral,ice]);
    }
  });
  displays.set(key,made);
  return made;
}
