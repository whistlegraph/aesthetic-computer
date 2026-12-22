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

// One pair of lenses in binocular vision. Their clear fields overlap at
// the reticle. Only the brow, hinges and lower nose cut enter the picture.
// Negative distances are inside the glass, positive ones outside the rim.
export function sunglassShader(wgsl) {
  const f=wgsl?'let':'float', v=wgsl?'let':'vec2', rgb=wgsl?'let':'vec3';
  const v2=wgsl?'vec2f':'vec2', v3=wgsl?'vec3f':'vec3', u=wgsl?'u.':'';
  return `
${wgsl?'fn sunglassEdge(at: vec2f) -> f32':'float sunglassEdge(vec2 at)'} {
  ${f} fitting = 1. - ${u}shadeFit.w;
  ${f} x = abs(at.x)*(1.-.06*fitting);
  ${f} y = at.y + .045 * ${u}shadeFit.y + .12*fitting;
  ${f} brow = .955 - .126 * (1. - smoothstep(.0,.21,x)) - .044*x*x;
  ${f} nose = -.935 + .32 * (1. - smoothstep(.0,.19,x)) + .084*x*x;
  ${v} d = ${v2}(x - .949 - .042*y, max(y-brow,nose-y)) + .255;
  return min(max(d.x,d.y),0.) + length(max(d,${v2}(0.))) - .255;
}
// Use the depth already acquired under the reticle. Retain some motion
// at the edges, and do not pull a close hand into focus across the vista.
${wgsl?'fn sunglassFocus(rim: f32, depth: f32) -> f32':'float sunglassFocus(float rim, float depth)'} {
  if (${u}shadeTint.a == 0.) { return 0.; }
  ${f} nearPlane = 1. - smoothstep(.10,.50,abs(depth-${u}focus));
  return ${u}shadeFit.w * (.56 + .42*nearPlane) * (1. - smoothstep(.56,1.14,rim));
}
${wgsl?'fn throughGlass(scene: vec3f, at: vec2f, edge: f32) -> vec3f':'vec3 throughGlass(vec3 scene, vec2 at, float edge)'} {
  ${rgb} hue = ${u}shadeTint.rgb;
  ${f} amount = ${u}shadeTint.a;
  ${v} glance = ${u}shadeFit.xy;
  ${f} sunward = ${u}shadeFit.z;
  ${f} settled = ${u}shadeFit.w;
  ${f} aspect = ${u}sy/${u}sx;
  ${f} x = abs(at.x);
  ${f} y = at.y + .045*glance.y + .12*(1.-settled);
  ${f} inside = 1. - smoothstep(-.025,.015,edge);
  ${f} nearRim = smoothstep(-.30,.0,edge);
  // Selective transmission and a soft highlight shoulder preserve blacks,
  // pulling sky and pale stone towards the lens colour.
  // Bloom can exceed display white. Keep the contrast curve monotone.
  ${rgb} base = clamp(scene,${v3}(0.),${v3}(1.));
  ${rgb} world = mix(base,${u}shadeWash.rgb,${u}shadeWash.a);
  ${f} luma = dot(world,${v3}(.2126,.7152,.0722));
  ${rgb} light = mix(world,${v3}(luma),.22);
  ${rgb} film = mix(world,light*hue,amount*1.49) + hue*(.018+.16*luma)*(1.-.68*world);
  ${rgb} dyed = (film + .14*film*(1.-film)*(2.*film-1.)) * (1.-.105*nearRim);
  ${wgsl?'var':'vec3'} c = mix(world,dyed,inside);
  if (edge < .0 && x > .38) {
    // A thumbnail of the actual wearer, mirrored and bent along the two
    // temples. The outer edge catches more of the face at a grazing angle.
    ${f} side = sign(at.x);
    ${f} h = min(1.46,1.54*aspect);
    ${v} offset = ${v2}(at.x-side*.741-.046*glance.x, y+.033+.085*glance.y);
    ${v} curved = ${v2}(offset.x*(1.06+.44*offset.y*offset.y) + side*.123*offset.y*offset.y,
      offset.y*(1.+side*.64*offset.x) - side*.17*offset.x);
    ${v} uv = ${v2}(.5,.5) - curved * ${v2}(aspect,1.) / h;
    ${wgsl?'let':'vec4'} face = ${wgsl?'textureSampleLevel(shadeFace,atmosphere,uv,0.)':'textureLod(shadeFace,uv,0.)'};
    ${f} fade = smoothstep(.38,.65,x) * (1.-smoothstep(.26,.48,abs(uv.y-.5)))
      * (1.-smoothstep(.39,.49,abs(uv.x-.5))) * (1.-smoothstep(-.21,-.015,edge));
    ${f} sheen = .21 + .136*sunward + .11*side*glance.x;
    ${rgb} reflection = face.rgb*(.76+.41*hue) + .032*hue;
    c = mix(c,reflection,face.a*fade*sheen);
    // Two window streaks travel over the curved surface on a turn.
    ${f} line = at.x - .29*y - side*(.62+.095*y*y) - .18*glance.x + .4*(1.-settled);
    ${f} streak = (1.-smoothstep(.006,.036,abs(line))) + .44*(1.-smoothstep(.0,.016,abs(line+.061)));
    ${f} glint = smoothstep(.38,.52,x) * (1.-smoothstep(-.075,.0,edge));
    c += (.65+.35*hue) * streak * glint * smoothstep(.17,.68,y) * (.056+.082*sunward);
  }
  // A dark acetate frame with a polished outer lip, a coloured inner
  // bevel and a pair of brass hinge pins. Defocus it at eye distance.
  ${f} rim = smoothstep(-.025,.012,edge)*(1.-smoothstep(.044,.079,edge));
  ${f} shine = .5+.5*sin(8.*at.x + 3.*y + 2.*glance.x);
  ${f} lip = 1.-smoothstep(.0,.018,abs(edge-.047));
  ${f} inner = 1.-smoothstep(.001,.022,abs(edge+.013));
  ${rgb} acetate = ${v3}(.036,.028,.063) + (.033+.038*shine)*hue + lip*(.04+.19*shine)*(.55+.45*hue);
  c = mix(c,acetate,rim*.96);
  c += inner*(.07+.22*shine)*hue;
  ${v} pin = ${v2}((edge-.022)*min(aspect,2.),abs(y-.54)-.039);
  ${rgb} brass = ${v3}(.97,.79,.48)*.84*(1.-smoothstep(.006,.024,length(pin)));
  return mix(world,c+brass,settled);
}`;
}
