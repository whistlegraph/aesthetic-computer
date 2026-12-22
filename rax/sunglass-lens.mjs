// Each lens is 54.4 x 34 mm. Its centre sits 3.74 mm towards the
// temple from the pupil, one half-height forward. A slight wrap brings
// the hinges closer. All distances below are in units of a half-height.
export const SUNGLASS_ASPECT = 16/10;
export const REFLECTION_HEIGHT = 1.46;

// The optics live in the world pass. The HUD, another camera and the
// print on the shirt all keep their own colours.
export function sunglassView(lens,picture,[x,y,z],still,lamp,age=Infinity) {
  const rgb=lens.color;
  const sunward=still || !lamp ? .5 : .5+.5*(x*lamp.x+y*lamp.y+z*lamp.z);
  const t=still ? 1 : Math.min(1,Math.max(0,age/380));
  return {
    tint:[(rgb>>16)/255,(rgb>>8&255)/255,(rgb&255)/255,lens.opacity],
    fit:[still?0:x,still?0:y,sunward,t*t*(3-2*t)],
    picture,
  };
}

// Trace one ray from its own eye to the tilted plane. x runs outwards on
// both lenses. y points up. z is signed distance to the rounded rim.
// The eye rotates about a point behind its pupil, hence the extra travel.
export function sunglassShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec2', rgb=wgsl?'let':'vec3';
  const v2=wgsl?'vec2f':'vec2', v3=wgsl?'vec3f':'vec3', u=wgsl?'pair.':'';
  return `
${wgsl?'fn sunglassFrame(ray:vec2f, side:f32, cone:vec4f) -> vec3f':'vec3 sunglassFrame(vec2 ray, float side, vec4 cone)'} {
  ${f} fitting=1.-${u}shadeFit.w;
  ${v} glance=cone.zw-${v2}(cone.x*cone.y,0.);
  ${v} dir=ray+1.6*glance+${v2}(0.,.29*${u}shadeFit.y+.26*fitting);
  ${f} reach=(1.+.32*fitting)/max(.18,1.+.11*side*dir.x);
  ${f} x=(side*dir.x*reach-.22)/${SUNGLASS_ASPECT};
  ${f} y=dir.y*reach;
  ${f} brow=.976-.074*x*x+.034*x;
  ${f} nose=-.99+.52*smoothstep(.02,.93,-x)+.11*x*x;
  ${v} d=${v2}((abs(x)-.987-.058*y)*${SUNGLASS_ASPECT},max(y-brow,nose-y))+.39;
  ${f} edge=min(max(d.x,d.y),0.)+length(max(d,${v2}(0.)))-.39;
  return ${v3}(x,y,edge);
}
// A weak prism at a grazing angle. Deflect this eye's world sample
// before combining it with the other one. The optical axis stays put.
${wgsl?'fn refraction(frame:vec3f) -> f32':'float refraction(vec3 frame)'} {
  return -.028*${u}shadeFit.w*smoothstep(-.36,-.02,frame.z)*(1.-smoothstep(.01,.11,frame.z));
}
${wgsl?'fn rimCover(edge:f32) -> f32':'float rimCover(float edge)'} {
  return smoothstep(-.105,.041,edge)*(1.-smoothstep(.068,.24,edge));
}
${wgsl?'fn throughGlass(scene: vec3f, frame: vec3f, side:f32) -> vec3f':'vec3 throughGlass(vec3 scene, vec3 frame, float side)'} {
  ${v} at = ${v2}(side*frame.x,frame.y);
  ${f} edge = frame.z;
  ${rgb} hue = ${u}shadeTint.rgb;
  ${f} amount = ${u}shadeTint.a;
  ${v} glance = ${u}shadeFit.xy;
  ${f} sunward = ${u}shadeFit.z;
  ${f} settled = ${u}shadeFit.w;
  ${f} x = frame.x;
  ${f} y = at.y;
  ${rgb} base = clamp(scene,${v3}(0.),${v3}(1.));
  ${rgb} world = mix(base,${u}shadeWash.rgb,${u}shadeWash.a);
  if (edge >= .24) { return world; }
  // Selective transmission and a soft highlight shoulder preserve blacks,
  // pulling sky and pale stone towards the lens colour.
  // Bloom can exceed display white. Keep the contrast curve monotone.
  ${f} inside = 1. - smoothstep(-.09,.07,edge);
  ${f} nearRim = smoothstep(-.30,.0,edge);
  ${f} luma = dot(world,${v3}(.2126,.7152,.0722));
  ${rgb} light = mix(world,${v3}(luma),.22);
  ${rgb} film = mix(world,light*hue,amount*1.49) + hue*(.018+.16*luma)*(1.-.68*world);
  ${rgb} dyed = (film + .14*film*(1.-film)*(2.*film-1.)) * (1.-.105*nearRim);
  ${wgsl?'var':'vec3'} c = mix(world,dyed,inside);
  if (edge < .0 && x > .14) {
    // A thumbnail of the actual wearer, mirrored and bent along the two
    // temples. The outer edge catches more of the face at a grazing angle.
    ${v} offset = ${v2}(at.x-side*.58-.067*glance.x, y+.033+.085*glance.y);
    ${v} curved = ${v2}(offset.x*(1.06+.44*offset.y*offset.y) + side*.123*offset.y*offset.y,
      offset.y*(1.+side*.64*offset.x) - side*.17*offset.x);
    ${v} uv = ${v2}(.5,.5) - curved * ${v2}(${SUNGLASS_ASPECT},1.) / ${REFLECTION_HEIGHT};
    ${wgsl?'let':'vec4'} face = ${wgsl?'textureSampleLevel(shadeFace,linear,uv,0.)':'textureLod(shadeFace,uv,0.)'};
    ${f} fade = smoothstep(.14,.44,x) * (1.-smoothstep(.26,.48,abs(uv.y-.5)))
      * (1.-smoothstep(.39,.49,abs(uv.x-.5))) * (1.-smoothstep(-.21,-.015,edge));
    ${f} sheen = .21 + .136*sunward + .11*side*glance.x;
    ${rgb} reflection = face.rgb*(.76+.41*hue) + .032*hue;
    c = mix(c,reflection,face.a*fade*sheen);
    // Two window streaks travel over the curved surface on a turn.
    ${f} line = at.x - .29*y - side*(.51+.095*y*y) - .18*glance.x + .4*(1.-settled);
    ${f} streak = (1.-smoothstep(.006,.036,abs(line))) + .44*(1.-smoothstep(.0,.016,abs(line+.061)));
    ${f} glint = smoothstep(.20,.44,x) * (1.-smoothstep(-.075,.0,edge));
    c += (.65+.35*hue) * streak * glint * smoothstep(.17,.68,y) * (.056+.082*sunward);
  }
  // A dark acetate frame with a polished outer lip, a coloured inner
  // bevel and a pair of brass hinge pins. Defocus it at eye distance.
  ${f} rim = rimCover(edge);
  ${f} shine = .5+.5*sin(8.*at.x + 3.*y + 2.*glance.x);
  ${f} lip = 1.-smoothstep(.0,.081,abs(edge-.128));
  ${f} inner = 1.-smoothstep(.001,.043,abs(edge+.06));
  ${rgb} acetate = ${v3}(.036,.028,.063) + (.033+.038*shine)*hue + lip*(.04+.19*shine)*(.55+.45*hue);
  c = mix(c,acetate,rim*.88);
  c += inner*(.07+.22*shine)*hue;
  ${v} pin = ${v2}(edge-.053,abs(y-.51)-.076);
  ${rgb} brass = ${v3}(.97,.79,.48)*smoothstep(.65,.95,x)*.61*(1.-smoothstep(.008,.066,length(pin)));
  return mix(world,c+brass,settled);
}`;
}

// The same two surface intersections on the software rasterizer. Store
// the hit in scratch space shared across a scanline.
const ease = (a,b,v) => {
  const t=Math.max(0,Math.min(1,(v-a)/(b-a)));
  return t*t*(3-2*t);
};
export function sunglassRay(hit,rx,ry,side,cone,fit) {
  const fitting=1-fit[3];
  const dx=rx+1.6*(cone[2]-cone[0]*cone[1]), dy=ry+1.6*cone[3]+.29*fit[1]+.26*fitting;
  const reach=(1+.32*fitting)/Math.max(.18,1+.11*side*dx);
  const x=(side*dx*reach-.22)/SUNGLASS_ASPECT, y=dy*reach;
  const brow=.976-.074*x*x+.034*x;
  const nose=-.99+.52*ease(.02,.93,-x)+.11*x*x;
  const a=(Math.abs(x)-.987-.058*y)*SUNGLASS_ASPECT+.39, b=Math.max(y-brow,nose-y)+.39;
  const edge=(a>0 && b>0 ? Math.sqrt(a*a+b*b) : Math.max(a,b))-.39;
  hit[0]=x; hit[1]=y; hit[2]=edge;
  return 1-.028*fit[3]*ease(-.36,-.02,edge)*(1-ease(.01,.11,edge));
}

export function transmit(hit,side,src,p,{tint,fit,picture,wash}) {
  const x=hit[0], y=hit[1], edge=hit[2];
  const turn=fit[0], tilt=fit[1], sun=fit[2], settled=fit[3];
  const amount=tint[3]*1.49;
  const inside=1-ease(-.09,.07,edge);
  const rim=ease(-.105,.041,edge)*(1-ease(.068,.24,edge))*.88;
  const bevel=1-ease(.001,.043,Math.abs(edge+.06));
  const light=1-.105*ease(-.30,0,edge);
  const luma=.2126*src[p]+.7152*src[p+1]+.0722*src[p+2];
  let reflection=0, i=0;
  if(x>.14 && edge<0 && picture) {
    const dx=side*(x-.58)-.067*turn, dy=y+.033+.085*tilt;
    const fx=.5-(dx*(1.06+.44*dy*dy)+side*.123*dy*dy)*SUNGLASS_ASPECT/REFLECTION_HEIGHT;
    const fy=.5-(dy*(1+side*.64*dx)-side*.17*dx)/REFLECTION_HEIGHT;
    if(fx>=0 && fx<1 && fy>=0 && fy<1) {
      i=4*(Math.floor(fy*picture.height)*picture.width+Math.floor(fx*picture.width));
      reflection=picture.rgba[i+3]/255*(.21+.136*sun+.11*side*turn)*ease(.14,.44,x)
        *(1-ease(.26,.48,Math.abs(fy-.5)))*(1-ease(-.21,-.015,edge));
    }
  }
  for(let c=0;c<3;c++) {
    const hue=tint[c];
    let pixel=src[p+c];
    if(wash) pixel+=wash[3]*(255*wash[c]-pixel);
    const film=light*((1-amount)*pixel+amount*(.78*pixel+.22*luma)*hue+
      hue*(4.59+.16*luma)*(1-.68*pixel/255));
    let color=pixel+inside*(film-pixel);
    if(reflection) color+=reflection*(picture.rgba[i+c]*(.76+.41*hue)+8*hue-color);
    hit[c]=pixel+settled*(color+rim*(10+18*hue-color)+bevel*39*hue-pixel);
  }
}
