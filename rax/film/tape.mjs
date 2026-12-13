// 📼 A film's look on the way out (2026-12-10, @jeffrey: "a phosphor / screen style filter … like ac prompt glaze style … skate tape vhs style … gpu shader on the output"):
// each composed frame (stage.mjs: the world, then its words) goes through one fragment shader on the GPU, and the recorder records what comes out.
//
// It is a camcorder tape played back on a tube, and it borrows the prompt glaze's own moves (aesthetic.computer/lib/glazes/prompt/prompt.wgsl): rows jostled sideways by
// a tracking error that changes thirty times a second, a smear across with red pulled one way and blue the other, scanlines crawling up the glass and a soft bright bar
// rolling down it every seven seconds, its saturation and its S-curve. Under those, tape: the picture split into brightness and colour (YIQ, as NTSC carries it), the
// colour smeared wide and late across the line (a VHS deck keeps about a sixth of the brightness's detail for it), the brightness softened and then sharpened back,
// which rings a light halo round every edge as a camcorder's does, and the head-switching tear along the bottom. Over it, the tube: the last frame left glowing
// under this one (phosphor persistence), a little bloom off the bright parts, the shadow mask's three stripes, the glass's curve and its darker corners, and grain.

const VERTEX = `#version 300 es
void main() { vec2 p = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2)); gl_Position = vec4(p * 2.0 - 1.0, 0.0, 1.0); }`;

const FRAGMENT = `#version 300 es
precision highp float;
uniform sampler2D frame;   // this frame, as composed
uniform sampler2D last;    // what the tube showed last frame
uniform vec2 size;
uniform float focus, underwater, dryAge;
uniform float time;        // seconds since the roll
out vec4 outColor;

float hash(vec2 p) { vec3 v = fract(vec3(p.xyx) * 0.1031); v += dot(v, v.yzx + 33.33); return fract((v.x + v.y) * v.z); }
const mat3 TO_YIQ = mat3(0.299, 0.596, 0.211, 0.587, -0.274, -0.523, 0.114, -0.322, 0.312);
const mat3 TO_RGB = mat3(1.0, 1.0, 1.0, 0.956, -0.272, -1.106, 0.621, -0.647, 1.703);
vec3 yiq(vec2 uv) { return TO_YIQ * texture(frame, uv).rgb; }

void main() {
  vec2 uv = gl_FragCoord.xy / size;
  // The glass bulges a little: the picture is drawn from a slightly pinched place, overscanned as a set overscans it, so its corners reach the
  // frame's corners and the curve never shows black past the picture's edge (2026-12-11, @jeffrey: "the edges are still black … after the tv bubbling").
  vec2 c = uv * 2.0 - 1.0;
  c *= mix((1.0 + 0.018 * dot(c, c)) / 1.036, 1.0, focus);
  uv = clamp(c * 0.5 + 0.5, 0.0, 1.0);
  float px = 1.0 / size.x, rows = size.y / 480.0, k = size.x / 1080.0; // (the tape has about 480 lines however big the film is; widths are as at 1080 across)
  float line = floor(uv.y * 480.0);
  // Tracking: each line nudged sideways, a new throw 30 times a second (as the prompt glaze does), a slow wobble under it, and the tear at the bottom where the heads switch.
  float jitter = (hash(vec2(floor(time * 30.0), line)) - 0.5) * 1.6 * px * rows;
  jitter += sin(time * 1.3 + uv.y * 9.0) * 0.6 * px * rows;
  float tear = smoothstep(0.028, 0.0, uv.y);
  jitter += tear * (0.012 + 0.03 * hash(vec2(line, floor(time * 60.0))));
  vec2 at = uv + vec2(jitter * (1.0-focus*.94), 0.0);
  float rim = 0.0;
  float drying = (1.0-smoothstep(.45, 2.3, dryAge)) * (1.0-underwater);
  if (drying > .001) {
    // A draining film, followed by individual beads sliding down the glass.
    float front = 1.08 - dryAge*2.6 + .035*sin(uv.x*14.0) + .017*cos(uv.x*37.0);
    float edge = exp(-50.0*abs(uv.y-front));
    at.y += .009*edge*drying;
    vec2 grid = vec2(8.0, 8.0*size.y/size.x);
    for (int i=0; i<2; i++) {
      float layer = float(i);
      vec2 pos = uv*grid + vec2(layer*3.6, layer*8.1 + dryAge*(1.1+.85*layer));
      vec2 cell = floor(pos);
      vec2 drop = fract(pos) - vec2(.23+.54*hash(cell+13.0), .24+.48*hash(cell+7.0));
      drop.y *= .70;
      float r = length(drop), radius = .09 + .13*hash(cell+4.0);
      float bead = (1.0-smoothstep(radius*.65,radius,r))*step(.57,hash(cell+5.0));
      at -= drying * bead * drop/grid*.70;
      rim += bead*smoothstep(radius*.35,radius,r)*max(0.0,drop.y/radius);
    }
    rim = (rim + edge*.22)*drying;
  }
  at = clamp(at, 0.0, 1.0);
  // Brightness: a little soft, then sharpened back, so every edge rings.
  float y0 = yiq(at).x;
  float soft = 0.5 * y0 + 0.25 * (yiq(at - vec2(2.0 * k * px, 0.0)).x + yiq(at + vec2(2.0 * k * px, 0.0)).x);
  float wide = (yiq(at - vec2(6.0 * k * px, 0.0)).x + yiq(at + vec2(6.0 * k * px, 0.0)).x + soft * 2.0) * 0.25;
  float Y = soft + 0.7 * (soft - wide);
  // Colour: smeared wide across the line and a little late (a fraction of the brightness's detail), red pulled one way and blue the other.
  vec2 IQ = vec2(0.0);
  float reach = size.x / 160.0;
  for (int j = -4; j <= 4; j++) IQ += yiq(at - vec2((3.0 * k + float(j) * reach * 0.5) * px, 0.0)).yz * (1.0 - abs(float(j)) / 5.0);
  IQ /= 5.0;
  vec3 color = TO_RGB * vec3(Y, IQ * 1.12);
  color.r = mix(color.r, (TO_RGB * vec3(yiq(at + vec2(2.0 * k * px, 0.0)).x, IQ * 1.12)).r, 0.35);
  color.b = mix(color.b, (TO_RGB * vec3(yiq(at - vec2(2.0 * k * px, 0.0)).x, IQ * 1.12)).b, 0.35);
  // The glaze's tone: a touch more colour, an S-curve, blacks lifted to the tape's grey and a warm cast.
  color = clamp(color, 0.0, 1.0);
  color = mix(vec3(dot(color, vec3(0.299, 0.587, 0.114))), color, 1.12);
  color = mix(color, color * color * (3.0 - 2.0 * color), 0.45);
  color = clamp(color, 0.0, 1.0) * vec3(1.03, 1.0, 0.94) * 0.94 + 0.035;
  // The tube: a bloom off the bright parts, and the last frame still glowing under this one.
  vec3 glow = vec3(0.0);
  for (int j = 0; j < 8; j++) { float a = float(j) * 0.7854; vec2 o = vec2(cos(a), sin(a)) * (j % 2 == 0 ? 8.0 : 16.0) * k / size; glow += max(texture(frame, at + o).rgb - 0.6, 0.0); }
  // Submerged surfaces keep broad tonal bands and a restrained reflected highlight.
  vec3 band = floor(color*18.0+.5)/18.0;
  color = mix(color, band, underwater*.53);
  color += glow * mix(.12, .025, underwater) + rim*vec3(.08,.11,.13);
  vec3 before = texture(last, gl_FragCoord.xy / size).rgb;
  color = max(color, before * 0.6);
  color = mix(color, before, 0.08);
  // Scanlines crawling up the glass and a soft bright bar rolling down it every seven seconds (the prompt glaze's own), the shadow mask's stripes, grain, the corners.
  float scan = fract((gl_FragCoord.y / rows + time * 5.0) / 2.0);
  color *= 1.0 - 0.09 * step(0.5, scan);
  float bar = fract(uv.y - time / 7.0);
  color *= 1.0 + 0.07 * smoothstep(0.0, 0.12, bar) * (1.0 - smoothstep(0.12, 0.3, bar));
  int stripe = int(mod(gl_FragCoord.x, 3.0));
  color *= stripe == 0 ? vec3(1.06, 0.97, 0.97) : stripe == 1 ? vec3(0.97, 1.06, 0.97) : vec3(0.97, 0.97, 1.06);
  color += (hash(gl_FragCoord.xy + fract(time * 7.0) * 289.0) - 0.5) * 0.045;
  color += tear * (hash(vec2(gl_FragCoord.x * 0.3, line + time)) - 0.5) * 0.25;
  color *= 1.0 - 0.14 * pow(length(c) / 1.414, 2.2); // (the corners a shade darker, not dark)
  outColor = vec4(clamp(color, 0.0, 1.0), 1.0);
}`;

// 🎞️ The offline take's frame as ffmpeg's yuv420p (BT.601, limited range: what ffmpeg's own conversion from RGBA makes), packed four bytes
// to a texel so it reads back as RGBA: rows 0..H-1 are Y, then U, then V, each chroma row of the image half a packed row. A quarter
// of the bytes of RGBA a pixel go up the line (Chrome's WebSocket carries an 8 MB frame slowly). Needs width a multiple of 8, height of 4.
const YUV = `#version 300 es
precision highp float;
uniform sampler2D img;
uniform vec2 size;
out vec4 outColor;
vec3 px(float x, float y) { return texelFetch(img, ivec2(int(x), int(size.y - 1.0 - y)), 0).rgb; }
float Y(vec3 c) { return (16.0 + 65.481 * c.r + 128.553 * c.g + 24.966 * c.b) / 255.0; }
float U(vec3 c) { return (128.0 - 37.797 * c.r - 74.203 * c.g + 112.0 * c.b) / 255.0; }
float V(vec3 c) { return (128.0 + 112.0 * c.r - 93.786 * c.g - 18.214 * c.b) / 255.0; }
void main() {
  float r = floor(gl_FragCoord.y), cx = floor(gl_FragCoord.x), W = size.x, H = size.y;
  vec4 v;
  if (r < H) {
    for (int i = 0; i < 4; i++) v[i] = Y(px(cx * 4.0 + float(i), r));
  } else {
    float q = r - H; bool isV = q >= H / 4.0; if (isV) q -= H / 4.0;
    float halfRow = W / 8.0, second = cx >= halfRow ? 1.0 : 0.0, y2 = 2.0 * (2.0 * q + second), x0 = (cx - second * halfRow) * 4.0;
    for (int i = 0; i < 4; i++) {
      float x2 = 2.0 * (x0 + float(i));
      vec3 c = (px(x2, y2) + px(x2 + 1.0, y2) + px(x2, y2 + 1.0) + px(x2 + 1.0, y2 + 1.0)) * 0.25;
      v[i] = isV ? V(c) : U(c);
    }
  }
  outColor = v;
}`;

// A tape for frames `width` by `height`: `draw(source, seconds)` puts a composed canvas through it; `canvas` is what to record.
export function createTape(width, height, { yuv = false } = {}) {
  const canvas = document.createElement('canvas');
  canvas.width = width; canvas.height = height;
  const gl = canvas.getContext('webgl2', { antialias: false, preserveDrawingBuffer: true });
  if (!gl) throw Error('no WebGL2 for the tape');
  const shader = (type, source) => {
    const s = gl.createShader(type);
    gl.shaderSource(s, source); gl.compileShader(s);
    if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw Error('tape shader: ' + gl.getShaderInfoLog(s));
    return s;
  };
  const link = (fragment) => {
    const p = gl.createProgram();
    gl.attachShader(p, shader(gl.VERTEX_SHADER, VERTEX));
    gl.attachShader(p, shader(gl.FRAGMENT_SHADER, fragment));
    gl.linkProgram(p);
    if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw Error('tape program: ' + gl.getProgramInfoLog(p));
    return p;
  };
  const program = link(FRAGMENT);
  const texture = (w = width, h = height) => {
    const t = gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D, t);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA8, w, h, 0, gl.RGBA, gl.UNSIGNED_BYTE, null);
    for (const [k, v] of [[gl.TEXTURE_MIN_FILTER, gl.LINEAR], [gl.TEXTURE_MAG_FILTER, gl.LINEAR], [gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE], [gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE]]) gl.texParameteri(gl.TEXTURE_2D, k, v);
    return t;
  };
  const source = texture(), screens = [texture(), texture()];
  const buffers = screens.map((t) => { const f = gl.createFramebuffer(); gl.bindFramebuffer(gl.FRAMEBUFFER, f); gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, t, 0); return f; });
  gl.useProgram(program);
  const at = (name) => gl.getUniformLocation(program, name);
  gl.uniform1i(at('frame'), 0); gl.uniform1i(at('last'), 1); gl.uniform2f(at('size'), width, height);
  let k = 0;
  const RING = 4, pending = [], spare = [], overflow = []; let upright = null, grabChecked = false, yuvProgram = null; // (🎞️ the offline readback ring: grab, ready)
  if (yuv && (width % 8 || height % 4)) throw Error(`a yuv tape needs a width a multiple of 8 and a height of 4, not ${width}x${height}`);
  const packedW = width / 4, packedH = height * 1.5, bytesPerFrame = yuv ? width * height * 1.5 : width * height * 4;
  return {
    canvas,
    overflow, // (frames a full ring had to wait for, ahead of ready()'s: whoever sends takes these first)
    draw(from, seconds, focus = 0, underwater = 0, dryAge = 4) {
      gl.viewport(0, 0, width, height);
      gl.activeTexture(gl.TEXTURE0); gl.bindTexture(gl.TEXTURE_2D, source);
      gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);
      gl.texSubImage2D(gl.TEXTURE_2D, 0, 0, 0, gl.RGBA, gl.UNSIGNED_BYTE, from);
      gl.activeTexture(gl.TEXTURE1); gl.bindTexture(gl.TEXTURE_2D, screens[1 - k]);
      gl.uniform1f(at('time'), seconds);
      gl.uniform1f(at('focus'), focus); gl.uniform1f(at('underwater'), underwater); gl.uniform1f(at('dryAge'), dryAge);
      gl.bindFramebuffer(gl.FRAMEBUFFER, buffers[k]);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
      // (and the same onto the glass the recorder watches)
      gl.bindFramebuffer(gl.READ_FRAMEBUFFER, buffers[k]); gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, null);
      gl.blitFramebuffer(0, 0, width, height, 0, 0, width, height, gl.COLOR_BUFFER_BIT, gl.NEAREST);
      gl.bindFramebuffer(gl.FRAMEBUFFER, null);
      k = 1 - k;
    },
    // 🎞️ An offline take's frames leave the GPU without waiting for it (2026-12-13, @jeffrey: "dump to gpu texture then export … async
    // then refill"): `grab()` turns the frame just drawn upright into a texture of its own, starts reading it into one of a few pixel
    // buffers and fences it, and returns at once; `ready()` hands over the frames whose fences are through, oldest first, as RGBA rows
    // top first (what ffmpeg reads). With `wait` it waits for every one (the end of a take). The ring holds RING frames: a grab with
    // the ring full waits for the oldest first.
    grab() {
      if (!upright) {
        upright = gl.createFramebuffer(); gl.bindFramebuffer(gl.FRAMEBUFFER, upright);
        gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, yuv ? texture(packedW, packedH) : texture(), 0);
        gl.bindFramebuffer(gl.FRAMEBUFFER, null);
        if (yuv) { yuvProgram = link(YUV); gl.useProgram(yuvProgram); gl.uniform1i(gl.getUniformLocation(yuvProgram, 'img'), 0); gl.uniform2f(gl.getUniformLocation(yuvProgram, 'size'), width, height); gl.useProgram(program); }
      }
      if (pending.length >= RING) handOver(true, 1);
      const pbo = spare.pop() || gl.createBuffer();
      gl.bindBuffer(gl.PIXEL_PACK_BUFFER, pbo);
      if (!pbo.sized) { gl.bufferData(gl.PIXEL_PACK_BUFFER, bytesPerFrame, gl.STREAM_READ); pbo.sized = true; }
      // (the frame just drawn is in buffers[1 - k]; GL's rows run from the bottom, so it is turned upright on the way, or packed as yuv420p)
      if (yuv) {
        gl.bindFramebuffer(gl.FRAMEBUFFER, upright);
        gl.viewport(0, 0, packedW, packedH);
        gl.useProgram(yuvProgram);
        gl.activeTexture(gl.TEXTURE0); gl.bindTexture(gl.TEXTURE_2D, screens[1 - k]);
        gl.drawArrays(gl.TRIANGLES, 0, 3);
        gl.useProgram(program);
      } else {
        gl.bindFramebuffer(gl.READ_FRAMEBUFFER, buffers[1 - k]); gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, upright);
        gl.blitFramebuffer(0, 0, width, height, 0, height, width, 0, gl.COLOR_BUFFER_BIT, gl.NEAREST);
      }
      gl.bindFramebuffer(gl.READ_FRAMEBUFFER, upright);
      gl.readPixels(0, 0, yuv ? packedW : width, yuv ? packedH : height, gl.RGBA, gl.UNSIGNED_BYTE, 0);
      gl.bindBuffer(gl.PIXEL_PACK_BUFFER, null);
      gl.bindFramebuffer(gl.FRAMEBUFFER, null);
      pending.push({ pbo, fence: gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0) });
      if (!grabChecked) { grabChecked = true; const e = gl.getError(); if (e) console.warn(`tape grab: GL error ${e}`); }
      gl.flush();
    },
    ready(wait = false) { const out = []; handOver(wait, Infinity, out); return out; },
    get pending() { return pending.length; },
  };
  // (a frame is handed over when its fence is through: `send(bytes)` is called with a view that is reused, so it must be sent or copied at once)
  function handOver(wait, most, out = null) {
    while (pending.length && most-- > 0) {
      const { pbo, fence } = pending[0];
      if (!wait && gl.getSyncParameter(fence, gl.SYNC_STATUS) !== gl.SIGNALED) break;
      pending.shift();
      gl.deleteSync(fence);
      gl.bindBuffer(gl.PIXEL_PACK_BUFFER, pbo);
      const bytes = new Uint8Array(bytesPerFrame);
      gl.getBufferSubData(gl.PIXEL_PACK_BUFFER, 0, bytes);
      gl.bindBuffer(gl.PIXEL_PACK_BUFFER, null);
      spare.push(pbo);
      (out || overflow).push(bytes);
    }
  }
}
