// A camera-relative pair of articulated, three-dimensional props. The other
// players still see the KidLisp gun at the authoritative grip and muzzle.
import { model } from './paint.mjs';
import { HZ } from './world.mjs';
import { REVOLVER } from './battlefields.mjs';
import { turned } from './blackout-art.mjs';
import { lightTransform } from './light-volume.mjs';

const blue=0x536878, metal=0x9cabb0, edge=0xdee3de, iron=0x313841, black=0x131619;
const brass=0xdba449, bronze=0x935a28, hide=0x5c4836, cuff=0x394443, leather=0x302b29;
const axial=(x,y)=>(u,v,z)=>[u+x,v+y,z];

function glove(m,side) {
  // Taper the sleeve into the glove around the handle. The glove and weapon
  // share a frame so no joint opens up when the gun kicks.
  const {box}=m;
  const sleeve=(u,v,z)=>[u*1.06-side*.24*z,v-.112+.42*z,z];
  turned(m,sleeve,[[-.43,.125],[-.24,.102,cuff],[-.185,.087,iron],[-.16,.088,hide],
    [-.135,.081,leather],[-.08,.082,hide],[.038,.07,hide],[.08,.043,leather],[.085,0,leather]],10);
  for(let i=0;i<4;i++) {
    const y=-.069-i*.03;
    turned(m,(u,v,t)=>[side*(.037+u),y+v,t],[[.004,.02],[.042,.022,i?hide:leather],
      [.068,.02,hide],[.076,0,leather]],7);
    box(0,y,.065,.075,.026,.04,hide,leather,hide);
  }
  turned(m,(u,v,t)=>[side*(.03+t*.2+u),v-.105+.49*t,t],[[0,.032],[.069,.029,hide],[.1,0,leather]],8);
  for (const z of [-.165,-.18]) turned(m,sleeve,[[z,.091],[z+.007,.091,bronze]],10);
}

function kit() {
  const frame=model(m=>{
    const {box}=m;
    glove(m,-1);
    box(0,-.123,-.008,.077,.199,.088,0x562d1b,0x783f27,hide);
    box(0,-.028,-.016,.092,.11,.085,iron,blue,metal);
    box(0,.029,.065,.076,.024,.203,iron,blue,metal);
    box(0,-.071,.075,.07,.021,.13,iron,blue,metal);
    // Octagonal barrel with a raised, vented sight rib and a brass bead.
    turned(m,axial(0,.012),[[.127,.045],[.173,.042,blue],[.182,.035,metal],
      [.389,.035,blue],[.396,.031,edge],[.396,.02,iron],[.39,0,black]],12);
    box(0,-.03,.26,.045,.045,.207,iron,blue,blue);
    for(let i=0;i<5;i++)box(0,.049,.158+i*.052,.023,.015,.026,metal,blue,metal);
    box(0,.06,.263,.031,.009,.25,blue,iron,metal);
    box(0,.078,.366,.013,.027,.036,black);
    box(0,.084,.345,.009,.011,.008,0xff7938);
    for(const s of [-1,1]) {
      box(s*.022,.061,-.022,.018,.038,.029,iron,black,metal);
      box(s*.021,.07,-.039,.007,.007,.004,cream);
      box(s*.041,.03,.072,.006,.011,.119,metal);
    }
    box(0,.006,-.063,.023,.059,.033,blue);
    box(0,.032,-.079,.033,.013,.041,metal);
    for(let i=0;i<6;i++)box(0,.039,-.094+.006*i,.033,.003,.003,iron);
  });
  const drum=model(m=>{
    turned(m,axial(0,0),[[-.012,0],[-.012,.055,iron],[-.006,.059,metal],[.103,.059,blue],[.11,.054,metal],[.11,0,iron]],18);
    for(let i=0;i<6;i++){
      const a=i*Math.PI/3, x=Math.cos(a), y=Math.sin(a);
      turned(m,axial(x*.034,y*.034),[[-.016,0],[-.016,.006,metal],[-.015,.014,brass],[-.012,.015,bronze]],8);
      turned(m,axial(x*.054,y*.054),[[.017,.012],[.089,.012,iron]],7);
    }
  });
  const lamp=model(m=>{
    turned(m,axial(0,0),[[-.137,0],[-.137,.033,black],[-.132,.046,metal],[-.123,.048,blue],
      [-.104,.048,black],[-.1,.045,brass],[.04,.044,iron],[.055,.045,brass],
      [.065,.051,black],[.104,.073,blue],[.146,.073,iron],[.15,.071,brass],[.16,.071,iron],
      [.16,.059,blue],[.151,0,cream]],16);
    for(let i=0;i<5;i++) turned(m,axial(0,0),[[.072+i*.009,.057+i*.005],[.076+i*.009,.057+i*.005,iron]],14);
    for(let i=0;i<8;i++) {
      const a=i*Math.PI/4;
      m.box(.046*Math.sin(a),.046*Math.cos(a),-.06,.006,.006,.066,blue);
    }
    m.box(0,.048,-.044,.029,.014,.035,iron,black,brass);
    glove(m,1);
  });
  return {frame,drum,lamp};
}
const cream=0xe7e5c5;
let models;
export function flashlight(draw,at,yaw,pitch) {
  draw((models??=kit()).lamp,...at,yaw,pitch,.81,0,false);
}
export function drawKit(draw,eye,projector,weapon,tick,now,age,raise,motion,still,volumes) {
  const {frame,drum,lamp}=models??=kit();
  const f=projector.forward, yaw=Math.atan2(f[0],f[2]), pitch=-Math.asin(f[1]);
  const transform=lightTransform(eye.x,eye.y,eye.z,yaw,pitch), head=(...p)=>transform(p);
  const step=still?0:Math.sin(now*.012)*Math.min(.012,motion*.0016);
  const bob=step+(still?0:.003*Math.cos(now*.0022));
  const kick=age<0 || age>.34 ? 0 : (still?.12:1)*Math.sin(Math.min(1,age*11)*Math.PI*.5)*Math.exp(-age*11)*2.55;
  const reload=weapon?.reloadUntil ? Math.max(0,Math.min(1,(weapon.reloadUntil-tick)/(HZ*REVOLVER.reload))) : 0;
  const turn=Math.sin(Math.PI*reload), aim=raise*(1-turn);
  const spread=Math.min(1,1.03/projector.sx), size=Math.min(1,1.13/projector.sy);
  const gun=head(-(.225+step*.56)*spread*(1-aim),(-.201+bob+.04*kick-.11*turn)*(1-aim)-.077*aim,.49-.06*kick+.033*aim);
  const barrel=[yaw+.12*(1-aim)+.25*turn,pitch-.085*(1-aim)-.19*kick-.35*turn,size,-.115*(1-aim)-.74*turn];
  if (weapon) {
    const place=lightTransform(...gun,...barrel);
    draw(frame,...gun,...barrel,false);
    draw(drum,...place([turn*.09,-.014,.026]),...barrel.slice(0,3),
      barrel[3]+(REVOLVER.shots-weapon.ammo)*Math.PI/3+.35*kick+reload*Math.PI*4,false);
    if(age>=0 && age<.094) {
      const muzzle=place([0,.012,.406]), bright=(1-age/.094)*(still?.32:1);
      volumes?.glint(muzzle,.22,[1,.62,.24],bright*2);
      volumes?.point(muzzle,.85,[1,.29,.06],.7*bright);
    }
  }
  const hand=head((.243+.033*aim-step)*spread,-.185-bob-.066*turn,.451);
  draw(lamp,...hand,yaw-.16,pitch-.103,size,.23,false);
  // Floating dust is a volume with the world's depth mask. The opaque walls
  // and the moving subjects themselves are lit by the fragment shader.
  volumes?.beam(head(.21,-.13,.61),head(0,0,8),.039,2.11,[.82,.87,1],.039,34);
}
