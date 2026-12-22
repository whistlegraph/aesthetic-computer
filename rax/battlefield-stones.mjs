// The two east-bank pairs and the northwest flashlight each replace one whole
// flagstone in both bowl modes. Travel leaves the bowl game running.
import { bankButton, atDoorStone, facesStone } from './bank-stone.mjs';
import { FOUNDRY, SILT } from './partitions.mjs';
import { BLACKOUT } from './battlefields.mjs';
import { stonePlug } from './stone-plug.mjs';
import { stoneSign } from './neon.mjs';
import { model } from './paint.mjs';
import { screen } from './project.mjs';

function entrance(part, site, zombies) {
  const id=part===BLACKOUT ? part.key : part.name+(zombies ? '-zombies' : '');
  const label=part===BLACKOUT ? 'Blackout Zombies' : (part===FOUNDRY ? 'Foundry' : 'Silt')+(zombies ? ' Zombies' : ' PvP');
  // Keep the same reach as the Jungle door as a wave lifts and sets down a player.
  const near=p=>atDoorStone(p,site);
  return Object.freeze({id,site,part,label,zombies,near,to:zombies ? id : part.key});
}

function pair(part, green, red) {
  const a=green*Math.PI/180, b=red*Math.PI/180;
  return [entrance(part,bankButton(a,[b]),true),entrance(part,bankButton(b,[a]),false)];
}

export const fieldDoors=Object.freeze([
  ...pair(FOUNDRY,63,75), ...pair(SILT,132,160),
  // A tighter socket between the palm and butterfly leaves both neighbours intact.
  entrance(BLACKOUT,bankButton(-.768,[],1.5),true),
]);
export const fieldDoor=id=>fieldDoors.find(d=>d.id===id);

// At the edges of the two reach circles, use the stone in the player's
// sights. The narrower cone leaves the radio and No Paint buttons free.
export function facingField(p,aim) {
  if (!aim) return null;
  let target=null, best=.74;
  for (const {id,site,near} of fieldDoors) {
    if (!near(p) || !facesStone(p,site,aim)) continue;
    const x=site.x-p.x,z=site.z-p.z,d=Math.hypot(x,z);
    if (d<.6) return id;
    const dot=(x*aim.x+z*aim.z)/(d*Math.hypot(aim.x,aim.z));
    if (dot>best) { best=dot; target=id; }
  }
  return target;
}

const letters={
  F:['111','100','110','100','100'], O:['111','101','101','101','111'],
  U:['101','101','101','101','111'], N:['101','111','111','101','101'],
  D:['110','101','101','101','110'], R:['110','101','110','101','101'],
  Y:['101','101','010','010','010'], S:['111','100','111','001','111'],
  I:['111','010','010','010','111'], L:['100','100','100','100','111'],
  T:['111','010','010','010','010'], B:['110','101','110','101','110'],
  A:['010','101','111','101','101'], C:['111','100','100','100','111'],
  K:['101','101','110','101','101'],
};
const walker=[
  '..ggg..ggg..',
  '.gaaaaaaaag.',
  '.gagaagaaag.',
  '.gkkkggkkkg.',
  '.gkykggkyyk.',
  '.gkkkggkkkg.',
  '.ggggkkgggg.',
  '..gkkkkkkg..',
  '..gkwkkwkg..',
  '..gggggggg..',
];
const sights=[
  '.....ww.....',
  '...rrwwrr...',
  '..r..ww..r..',
  '.r........r.',
  'www..rr..www',
  'www..rr..www',
  '.r........r.',
  '..r..ww..r..',
  '...rrwwrr...',
  '.....ww.....',
];
const torch=[
  '...y.y.y....',
  '..y..y..y...',
  '...yyyyy....',
  '...wwwww....',
  '...wkkkw....',
  '....www.....',
  '....wyw.....',
  '....wkw.....',
  '....wkw.....',
  '....www.....',
];
const inks={g:0x71e363,a:0xc3ff81,k:0x1d142d,y:0xffff51,w:0xfff5d1,r:0xff5143};

export function makeFieldStones(texture) {
  return fieldDoors.map(({id,site,part,zombies})=>{
    const plug=stonePlug(site), steel=part===FOUNDRY, dark=part===BLACKOUT;
    const trim=dark ? 0xd495ff : steel ? 0xff9736 : 0x49dcff;
    const tile=dark ? 0x341854 : steel ? 0x422433 : 0x132f57;
    function rect(quad,x,y,w,h,ink,depth=.009) {
      const {face}=plug;
      quad(face(x,y,depth),face(x+w,y,depth),face(x+w,y-h,depth),face(x,y-h,depth),ink);
    }
    // Local u runs left as seen from the court. Keep the name just above the
    // lightbox so even the fine strokes stay clear with the coarse night sign.
    const title=screen(model(({quad})=>{
      const name=part.name.toUpperCase(), half=name.length*2, px=.034;
      rect(quad,-(half+1)*px,15*px,(2*half+1)*px,7*px,0x101325,.018);
      [...name].forEach((c,i)=>letters[c].forEach((row,j)=>{
        for(let k=0;k<row.length;k++) if(row[k]==='1')
          rect(quad,(half-i*4-k-1)*px,(14-j)*px,px,px,trim,.022);
      }));
    }));
    const px=.068;
    const carve=lit=>plug.plug(texture,({quad})=>{
      const border=lit ? 0xfff8bb : trim;
      for (let i=0;i<6;i++) {
        const w=(steel ? 7 : [4,6,7,7,7,7][i])*px, y=(4-i*2)*px;
        rect(quad,-w,y,2*w,2*px,tile,.002);
        for(const x of [-w,w-px]) rect(quad,x,y,px,2*px,border);
      }
      const top=(steel ? 6 : 3)*px;
      rect(quad,-top,4*px,2*top,px,border);
      (dark ? torch : zombies ? walker : sights).forEach((row,i)=>{
        for(let j=0;j<row.length;j++) if(inks[row[j]])
          rect(quad,(5-j)*px,(3-i)*px,px,px,inks[row[j]]);
      });
    });
    const idle=carve(false), hot=carve(true);
    stoneSign(id,plug.plane,[idle,hot],[hot],{pitch:px,depth:-.017,above:-.025});
    return {id, socket:plug.socket, draw(draw,near) {
      plug.press(draw,near ? hot : idle,0);
      draw(title,0,0,0);
    }};
  });
}
