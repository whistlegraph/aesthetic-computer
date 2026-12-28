import { local, child } from "./geometry.mjs";
import { arc, ease, mix, unit } from "./score.mjs";
const { sin, cos, PI } = Math;
const cream = 0xfffbe8, blue = 0x2452ff, ink = 0x10102c, candy = 0xff335b, gold = 0xffb719;
const pink = 0xff629e, white = 0xffffff, sky = 0x67defb;

export function vanishing(t) { return [-0.105 * sin(t * 1.2), 0.069 * cos(t * 1.54)]; }

function pip(draw, body, t, front, look) {
  const limb = t * 10.1, tail = sin(9.9 * t);
  const float = 0.5 + 0.5 * cos(6 * t);
  const yaw = 0.17 * sin(2.76 * t) + look * 0.07;
  const head = child(body, 0, 0.295 + 0.048 * float, 0.54, 0.122 - 0.068 * sin(t * 5), yaw,
    0.088 * sin(4.5 * t));
  const bead = (root, col, kind, x,y,z, w,h,d, ax=0,ay=0,az=0) =>
    draw("bead",child(root,x,y,z,ax,ay,az,w,h,d),col,kind);
  const ball = (root, col, kind, x,y,z, w,h,d, ax=0,ay=0,az=0) =>
    draw("ball",child(root,x,y,z,ax,ay,az,w,h,d),col,kind);

  // A flattened teardrop skull, floppy ears swept back in the same slipstream
  // as the bandanna, and a bent double tuft at the crown.
  ball(head, cream, 0, 0,0,0, .825,.782,.826);
  for(const s of [-1,1]) {
    const beat = sin(t * 7.9 + s * 0.44);
    const ear = child(head,s*.58,.398,-.09,.52 + .143*beat, .14*s,
      s * (1.03 + .24 * beat + .19 * front),.456,.713,.46);
    draw("ear", ear, blue, 1);
    draw("tuft", child(head,.077*s,.606,.023, .36,.18,-.34*s+.26,
      .171,s>0?.245:.176,.165),cream);
  }
  // The eyes look at the stick independently of the head turn.
  const wink = 1-.94*arc(unit(t,1.29,1.44))-.94*arc(unit(t,5.38,5.55));
  const shout = ease(t, 1.96, 2.28) - ease(t, 4.60, 5.04);
  for (const s of [-1,1]) {
    const eye = child(head,s*.239,.241,.633,-.12,.19*s,-s*.10, 1,wink,1);
    ball(eye,ink,2,0,0,0, .248,.357,.192);
    ball(eye,white,0,0,0,.017, .223,.334,.187);
    const ix = -.049*s+.066*look, iy = -.051 + .039*cos(4.24*t)+.058*front;
    ball(eye,ink,2,ix,iy,.164, .136-.026*shout,.205-.025*shout,.092);
    bead(eye,white,3,ix-.042,iy+.073,.244, .038,.051,.017);
    bead(eye,sky,3,ix+.046,iy-.069,.248, .016,.019,.012);
    draw("brow",child(head,s*.315,.579+.048*shout,.532,-.17,s*.39,-s*.29,.155,.115,.118),ink,2);
    ball(head,sky,0,s*.48,-.15,.568,.218,.157,.105,0,s*.63,.11*s);
  }

  const lip = child(head,0,-.281,.698,.03,0,.027 * sin(t*8));
  ball(lip,cream,0,0,-.072*shout,0,.381,.239+.109*shout,.288);
  ball(lip,ink,2,0,-.042*shout,.088,.344-.13*shout,.219+.1*shout,.258);
  ball(lip,pink,1,0,-.184+.031*float,.273,.189-.057*shout,.24-.181*shout,.091,-.18,0, -.2*tail);
  if (shout < .67) bead(lip,candy,0,0,-.126,.368,.014,.095,.008);
  for (const s of [-1,1]) {
    ball(head,cream,0,s*.225,-.095,.785,.331,.223,.33,0,s*.14,.155*s);
    for (const [x,y,z] of [[.322,-.102,1.099],[.409,-.079,1.059],[.375,-.154,1.068]]) {
      bead(head,ink,2,x*s,y,z,.022,.023,.02);
    }
  }
  draw("nose", child(head,0,.033,1.081,-.105,0,0,.238,.169,.173),ink,2);
  bead(head,white,3,-.078,.109,1.216,.068,.029,.012,-.34,-.22,.206);

  // The back legs kick in opposition to the reaching forepaws. The wrist
  // turns the pads toward camera during the long floating close-up.
  ball(body,cream,0,0,-.377,-.539,.542,.535,1.06,-.03);
  ball(body,blue,1,.387,-.279,-.833,.168,.287,.481,-.28,.03);
  for (const s of [-1,1]) {
    const kick=sin(limb+s*.92), beat=cos(limb+s*.92);
    const rear=child(body,.307*s,-.39,-1.077,-.41+.44*kick, -.16*s, .16*s);
    ball(rear,cream,0,0,-.153,-.343,.231,.267,.516,-.31);
    ball(rear,cream,0,0,-.394,-.771,.218,.214,.29,.31);
    for(let j=-1;j<=1;++j)bead(rear,cream,0,.122*j,-.446,-.932,.102,.126,.154);
    const joint=child(body,s*.361,-.458,-.049,.486-.36*beat-.071*front,s*.36,s*.22);
    ball(joint,cream,0,0,0,.382,.182,.205,.566);
    const wrist=child(joint,0,.055,.94,-.16 + .38*front, -.15*s, -.16*s);
    ball(wrist,cream,0,0,0,0,.261,.219,.238);
    ball(wrist,pink,0,0,-.139,.156,.129,.088,.039,.55);
    for (let j=-1; j<=1; ++j) {
      bead(wrist,cream,0,.155*j,.031,.136-.033*Math.abs(j),.113,.164,.163);
      bead(wrist,pink,0,.155*j,-.034,.277-.033*Math.abs(j),.046,.054,.019);
    }
  }
  draw("tail",child(body,0,-.17,-1.421,.04,tail*.71,tail*.34),cream,8);
  const neck=child(body,0,-.319,.24,-1.18,0,-.09);
  draw("cuff",child(neck,0,0,0,0,0,0,.545,.517,.648),candy,1);
  bead(body,gold,1,0,-.635,.751,.158,.182,.091);
  for(const s of [-1,1]) {
    draw("ribbon",child(body,-.405,.02,.083,.03,.33+s*.14,.31*s,.266,.261,1.82+s*.46),candy,6);
  }
}

function stick(draw, root) {
  draw("stick", root, candy, 1);
  draw("stick", child(root,.399,.274,0,0,0,.947,.36,1,1), candy, 1);
  draw("ball",child(root,.221,.035,0,0,0,0,.1,.105,.076),candy,1);
}

// The camera flies along the center of the rings. The star field moves
// more slowly, and the knots at the lip of the tunnel nearly clip the lens.
export function flight(draw, t, show = {}) {
  const [fx, fy] = vanishing(t);
  const ramp = ease(t,0,1.7) - ease(t,6.53,8.3);
  const travel = t*3.81 + 1.9*ramp;
  for(let i=0; i<6; i++) {
    const z = ((travel + 5*i) % 30) - 22;
    const u = i*.91 + t*.51;
    const rad = 3.61 + .12*sin(u*3);
    const center = local(fx*(7-z)*.55,fy*(7-z)*.6,z,.139*sin(u),.16*cos(u),u,rad);
    draw(i%2 ? "wave" : "hoop",center,i%3===1?0xf47cf8:0x2cc7f3,i%3===0?7:4);
    if(i%2===0)draw("wave",child(center,0,0,-.24,0,0,.63,1.04),0x9335fa,1);
  }
  for(let i=0;i<8;i++) {
    const z = ((travel*.93 + i*2.71)%21.68)-15.6;
    const a = i*2.399+t*.37;
    const k = .41 + .17*sin(i*6.64);
    draw("knot",local(3.16*cos(a),3.16*sin(a),z,t*1.21+a,a-t*.68,t+i,k),
      [0x16dbdf,0xff3a91,0xffb535][i%3],1);
  }
  for(let i=0;i<68;i++) {
    const z = ((travel*1.31 + i*3.84)%25.75)-19.7;
    const a = i*2.63 - t*.245, d=2.52+1.31*(.5+.5*sin(8*i));
    const k = (i%4===0?.263:.086)*(.9+.37*sin(i+t*3.44));
    draw(i%4===0?"star":"bead",local(d*cos(a),d*sin(a),z,.44*cos(t*2),.74*sin(t*2+i),i+t*2,k),
      [gold,white,0x46f9ed,0xff6790][i%4],4);
  }

  if(show.poster) {
    const cover = show.poster === "cover";
    const dog = local(-.44,cover ? -.99 : -.72,-.5,.13,.26,-.16,cover ? 1.11 : .99);
    pip(draw,dog,2.435,1,.89);
    stick(draw,local(1.49,-.72,.81,.11,-.21,.72,.75));
    return;
  }
  const front = ease(t,.98,2.51)-ease(t,4.92,6.03);
  const mid = arc(unit(t,2,5.25));
  const pan = ease(t,5.05,6.37) - ease(t,7.11,8.33);
  const roll = -.176*cos(t*2.56) + .064*sin(t*7.) + PI*2*ease(t,5.05,6.73);
  const x = mix(-.85,.83,pan)*(1-front) + .24*sin(t*3.13);
  const y = -.09 + .19*cos(t*4.5) - .12*front;
  const z = -.71 + 1.75 * front + .24*sin(t*4.09) + .32*mid;
  const turn = mix(.89,-.91,pan)*(1-front) - .13 * sin(t*2.5);
  const dog = local(x,y,z,.046 + .068*sin(t*4.15),turn,roll,.98 + .087*mid);
  pip(draw,dog,t,front,(1-pan*2)*(.89-.79*front));

  const exit = ease(t,1.53,2.74), back = ease(t,4.47,5.9);
  const zoom = exit - back;
  const sx = mix(1.47,-1.49,pan) + .15*sin(4.8*t);
  const sy = .035 + .48*sin(t*4.27) + zoom*2.81 + 1.26*arc(unit(t,7.11,8.33));
  const size = .766 - .16*zoom;
  stick(draw,local(sx,sy,.77+3.23*zoom,.47*cos(t*2.58),.6*sin(3*t),t*4.38,size));
}
