// All color choices are display-referred. The final ink and lacquer passes
// deliberately share the same warm highlights and indigo shadows.
export const quad = `#version 300 es
out vec2 uv;
void main() {
  uv = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2));
  gl_Position = vec4(uv * 2. - 1., 0., 1.);
}`;

const header = `#version 300 es
precision highp float;
in vec2 uv;
out vec4 pixel;
uniform vec2 size;
uniform float clock;
const float tau = 6.283185307;
float hash(vec2 p) {
  vec3 k = fract(p.xyx * vec3(.1031,.1030,.0973));
  k += dot(k, k.yzx + 33.33);
  return fract((k.x + k.y) * k.z);
}
float sq(float v){ return v * v; }
vec2 stage(){return (uv-.5)*size/min(size.x,size.y);}
`;

// The tunnel's polar coordinates scroll past the camera. Long arcs pass
// through the near plane at different depths from the solid enamel rings.
export const sky = header + `
uniform vec2 focus;
void main() {
  vec2 pos = stage() - focus;
  float s = clock;
  float r = length(pos) + .005;
  float a = atan(pos.y,pos.x) + s * .17;
  float spin = sin(3.*a + s * 1.73 - 5.*r);
  float k = a + .78 * log(r+.04) - .06 * s + .055 * spin;
  vec3 deep = vec3(.044,.035,.216);
  vec3 col = mix(deep,vec3(.155,.070,.468),.5+.5*cos(3.*k+.76*s));
  float light = sin(k*2. + .61*s);
  vec3 tint = mix(vec3(.125,.52,1.),vec3(1.,.155,.72),smoothstep(-.58,.64,light));
  float bend = 8.5*r + .84*s + 2.6*sin(k*2.+.27*s);
  float cloud = .14+.075*cos(7.*k-bend) + .085*sin(4.*k+.2*s);
  col += tint * cloud;
  for(int i=0; i<4; i++) {
    float z = float(i);
    float ph = 6.*k + z * .19 + sin(2.*a + s*.44 - r*5.)*.31;
    float d = abs(sin(.5*ph));
    col += tint * (.053+z*.033)*exp(-d*(5.+z*14.));
  }
  float hz = 1./(.48+r*1.81) + .61*s;
  float wave = abs(fract(4.*hz + .217*spin)-.5);
  col += tint * .067 * exp(-wave*30.);
  // Fine dashes cut across broad, slowly turning bands of candy color.
  for (int i=0; i<3; i++) {
    float n = 82.+float(i)*44.;
    float af = (a/tau+.021*r)*n;
    float id = floor(af);
    float seed = hash(vec2(id,n));
    float d = abs(fract(af)-.5);
    float dash = fract(.40/(r+.1) + s*(.69+seed*.91) + seed*9.);
    float ht = max(0.,1.-abs(dash-.5)*9.);
    float width = .027 + seed*.036;
    float strength = smoothstep(.12,.5,r) * smoothstep(.48,.84,seed);
    col += (.5+tint) * strength * ht * exp(-sq(d/width));
  }
  col += vec3(.21,.57,1.) * exp(-6.*r);
  col += vec3(.46,.55,1.) * exp(-29.*r);
  col += .017*(hash(gl_FragCoord.xy)-.5);
  pixel=vec4(col,1.);
}`;

export const enamelVertex = `#version 300 es
precision highp float;
layout(location=0) in vec3 position;
layout(location=1) in vec3 normal;
layout(location=2) in vec2 uvIn;
uniform mat4 model;
uniform vec2 scale;
uniform float clock;
uniform highp int material;
out vec3 N;
out vec3 P;
out vec2 st;
void main(){
  st=uvIn;
  vec3 p = position;
  if(material == 6) {
    float q = uvIn.x;
    p.y += q*(.62*sin(9.*q-clock*12.)+.69);
    p.x += q*(.35*sin(5.*q-clock*8.));
  }
  P = (model * vec4(p,1.)).xyz;
  N = transpose(inverse(mat3(model))) * normal;
  float d = 7.-P.z;
  gl_Position=vec4(P.xy * scale, 1.0025*d - .20025,d);
}`;

export const enamel = `#version 300 es
precision highp float;
in vec3 N;
in vec3 P;
in vec2 st;
uniform vec3 pigment;
uniform float clock;
uniform highp int material;
out vec4 pixel;
const float tau=6.283185307;
void main() {
  vec3 eye = normalize(vec3(0.,0.,7.)-P);
  vec3 n = normalize(N);
  if(material == 6) n = normalize(cross(dFdx(P),dFdy(P)));
  if(dot(n,eye)<0.) n = -n;
  vec3 r = reflect(-eye,n);
  float nv = clamp(dot(n,eye),0.,1.);
  vec3 base = pigment;
  if (material==7) {
    float stripe = fract(22.*st.x - clock*.65 + .4*st.y);
    base = mix(pigment,vec3(1.,.97,.8),smoothstep(.303,.334,stripe)-smoothstep(.69,.72,stripe));
  }
  if (material==8) {
    float band = st.x + .075*sin(tau*st.y);
    base = mix(base,vec3(.14,.32,.98),smoothstep(.71,.717,band));
  }
  vec3 warm = normalize(vec3(-.52,.78,.53));
  float facing = dot(n,warm);
  float key = smoothstep(-.27,.56,facing);
  float cut = smoothstep(-.075,-.045,facing);
  vec3 shade = mix(base * vec3(.64,.59,.86) + vec3(.04,.025,.089),base,.56*key+.44*cut);
  shade += base*vec3(.18,.16,.08)*max(0.,facing);
  float edge = pow(1.-nv,2.);
  vec3 rim = mix(vec3(.025,.82,1.),vec3(1.,.17,.58),smoothstep(-.31,.61,n.x));
  shade += rim * smoothstep(.28,.81,abs(n.x)) * (.16+.91*edge);
  shade += vec3(.055,.095,.18)*max(0.,-n.y);
  if(material == 2) shade = mix(base,vec3(.18,.135,.32),smoothstep(.34,1.,n.y));
  // Two rectangular light boxes and a thin reflected strip along the underside.
  float strip = smoothstep(.88,.96,dot(r,normalize(vec3(.11,-1.,-.31))));
  float spec = pow(max(0.,dot(r,warm)),25.);
  float reflection = smoothstep(.75,.86,dot(r,normalize(vec3(-.24,.62,.53))));
  float hard = smoothstep(.905,.918,dot(r,normalize(vec3(-.42,.76,.38))));
  float shine = material==0 ? .17 : material==2 ? .49 : 1.;
  shade += shine*(.18*reflection + .57*hard + spec*.58) * vec3(1.,1.,.94);
  shade += shine * vec3(.34,.53,.98)*.52*strip;
  if(material==3) shade=base;
  if(material==4 || material==7) {
    shade += (.21+edge*.55)*base;
    shade += vec3(.26,.04,.1)*pow(max(0.,-n.y),4.);
  }
  if(material!=3 && material!=4 && material!=7 && material!=6) {
    float edgeWidth = clamp(fwidth(nv)*1.9,.11,.28);
    shade = mix(vec3(.049,.035,.154),shade,smoothstep(edgeWidth-.052,edgeWidth+.025,nv));
  }
  float mist = smoothstep(2.,19.,-P.z);
  pixel=vec4(mix(shade,vec3(.27,.205,.63),mist*.87),1.);
}`;

// The ink pass leaves the contours intact. The exposed paper and the
// paint take different screens. A ripped, luminous edge opens into the sky.
export const print = header + `
uniform sampler2D sheet;
uniform float opening;
uniform vec2 gate;
vec3 inkAt(vec2 v) { return texture(sheet, v).rgb; }
float dark(vec3 p){return 1.-smoothstep(.12,.48,dot(p,vec3(.28,.63,.09)));}
void main(){
  vec2 p = stage();
  vec2 xy = gl_FragCoord.xy;
  float small = min(size.x,size.y);
  vec2 pen = 1./size;
  float t = floor(clock*12.);
  float fiber = hash(floor(xy*.75)+floor(t/7.));
  float dust = hash(floor(xy*vec2(.26,.84))+floor(t/7.));
  vec2 pt = uv + pen * vec2(fiber-.5,dust-.5)*.29;
  vec3 base = inkAt(pt);
  if (opening==0. && base.r+base.g+base.b<.45) {pixel=vec4(base,1.);return;}
  float key = dark(base);
  vec2 shift = (small/640.)*pen;
  float shadow = dark(inkAt(pt + shift*vec2(-2.,3.3)))*.50
    + dark(inkAt(pt + shift*vec2(-2.7,4.6)))*.32
    + dark(inkAt(pt + shift*vec2(-3.8,5.2)))*.18;
  float edge = dark(inkAt(pt + shift*vec2(1.,-1.3)));
  float light = smoothstep(-.6,.6,p.y-p.x*.38);
  float sat = max(base.r,max(base.g,base.b))-min(base.r,min(base.g,base.b));
  vec3 paint = base * mix(vec3(.918,.868,1.04),vec3(1.09,1.065,1.),light);
  paint += vec3(.025,.01,.036)*light;
  paint *= 1.-(1.-key)*.24*shadow;
  paint += vec3(.22,.24,.19)*edge*(1.-key);
  vec2 screen = mat2(.866,.5,-.5,.866)*xy/max(3.65,small/156.);
  float dotRadius = .105*(1.-light) + .08 * sat;
  float tone = 1.-smoothstep(dotRadius-.06,dotRadius+.05,length(fract(screen)-.5));
  paint -= .11 * sat * tone;
  paint += ((fiber-.5)*.043 + (dust-.5)*.019) * (.54+sat);
  paint *= 1.-min(.135,.12*dot(p,p));
  float foil = smoothstep(.79,1.,base.r)*smoothstep(.62,.84,base.g)*(1.-smoothstep(.14,.58,base.b));
  float sheen = exp(-sq((p.x + p.y*.43 - mod(clock*.82,4.) + .65)*9.));
  paint += foil * sheen * vec3(.4,.34,.73);
  if (opening>0.) {
    vec2 delta = p - gate;
    float a=atan(delta.y,delta.x);
    float fray = .065*sin(7.*a+.63*clock)+.033*sin(19.*a)+.012*sin(57.*a);
    float edgeDistance = length(delta) * (1.+fray) - opening;
    edgeDistance += (hash(floor(xy/3.))-.5)*.008;
    if(edgeDistance<0.) discard;
    vec3 rim = mix(vec3(.16,.94,1.),vec3(1.,.21,.63),.5+.5*sin(4.*a+clock*4.));
    paint = mix(paint,rim,exp(-edgeDistance*21.)*.86);
    paint += rim * exp(-edgeDistance*56.);
    if(edgeDistance<.009)paint=vec3(1.,1.,.9);
  }
  pixel = vec4(mix(paint,base,.29*key),1.);
}`;
