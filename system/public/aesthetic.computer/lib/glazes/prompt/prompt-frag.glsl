#version 300 es
precision highp float;

// Only the default, bounded lighting settings use half-precision color math.
// Ray positions stay highp; customized settings retain the general highp path.
#ifndef LIGHT_PRECISION
#define LIGHT_PRECISION highp
#endif

in vec2 v_texc;
out vec4 endColor;

uniform sampler2D iTexture;
uniform sampler2D iTexturePost;

uniform float iTime;
uniform float iDay;
uniform vec2 iMouse;
uniform vec2 iResolution;

uniform int fogIterations;
uniform int shadowIterations;

uniform int freezeGrain;

const bool colorMode = true;

uniform float focalLength;
uniform float screenScale;
uniform float shadowRange;
uniform float cameraDistance;
uniform float volumeRadius;
uniform float inputRadius;
uniform float innerDensity;
uniform float outerDensity;
uniform float anisotropy;
uniform float lightPower;
uniform float radialBlurAmount;
uniform vec3 lightDirection;
uniform vec3 bgColor;
uniform vec3 lightColor;
uniform vec4 hud; // The fps HUD's box in the image, as uv (x, y, w, h); w 0 is none.
uniform vec4 glow; // A glow on the glass, as uv (x, y, radius, hue); radius 0 is none, hue >= 1 rings it.

vec3 normLightDirection;

// Constants
const float PI = 3.14159265359;
const float PI_4 = PI/4.;
const float EPSILON = 1e-10;
const vec3 PLANE_NORMAL = vec3(0., 0., -1.);
const float SHADOW_SOFTNESS = 0.06; // 🌫️ shadow penumbra jitter (fuzzy shadows)
const float SWAY_PERIOD = 4.0;      // 🚶 seconds per back-and-forth (walking cadence)
const float SWAY_AMOUNT = 0.13;     // 🚶 horizontal wobble magnitude (added to lightDirection.x)
// 🫁 One breath drives the light's power, its depth and the fog's spread.
const float BREATH_PERIOD = 5.6;    // seconds: in for two, out for three, a short rest
const float BREATH_LIGHT = 0.2;     // how much brighter the light is at the top of a breath
const float BREATH_DEPTH = 0.08;    // how far the light tips toward the glass (longer shadows)
const float BREATH_SPREAD = 0.5;    // how much wider the fog's radial smear is, full
// 📼 VHS finish, applied over the volume.
const float VHS_SOURCE = 0.55;      // how much of the canvas's own colour comes back (screen blend)
const float VHS_BLEED = 0.7;        // red/blue sideways offset, in canvas pixels
const float VHS_SMEAR = 0.8;        // horizontal blur reach, in canvas pixels
const float VHS_WOBBLE = 0.35;      // per-line tracking jitter, in canvas pixels
const float VHS_SATURATION = 1.3;
const float VHS_CONTRAST = 0.85;    // 0 = none, 1 = full smoothstep S-curve
const float VHS_GAMMA = 1.7;        // >1 deepens the mid-tones
const float VHS_SCANLINE = 0.07;    // darkening on every other band
const float VHS_GRAIN = 0.012;
// ☀️ By day the page is ink on light paper, and small type sits in the
// corners, where the fog's radial smear is widest: the glaze holds its look
// but keeps its hands off the letterforms.
const float DAY_RADIAL = 0.25;      // share of the fog's radial smear kept by day
const float DAY_SMEAR = 0.3;        // share of the sideways blur kept by day
const float DAY_BLEED = 0.6;        // share of the red/blue offset kept by day
const float DAY_WOBBLE = 0.4;       // share of the tracking jitter kept by day

// Utils
float random(vec2 p)
{
    vec3 p3 = fract(vec3(p.xyx) * .1031);
    p3 += dot(p3, p3.yzx + 33.33);
    return fract((p3.x + p3.y) * p3.z);
}

float sRGB(float x)
{
    if (x <= 0.00031308)
        return 12.92 * x;
    else
        return 1.055*pow(x, (1.0 / 2.4)) - 0.055;
}

float maxv(vec3 v)
{
    return max(max(v.x, v.y), v.z);
}

bool inBounds(vec2 coords)
{
    return coords.x >= 0. && coords.x <= 1. && coords.y >= 0. && coords.y <= 1.;
}

mat4 rotationMatrix(vec3 axis, float angle)
{
    axis = normalize(axis);
    float s = sin(angle);
    float c = cos(angle);
    float oc = 1.0 - c;
    return mat4(oc * axis.x * axis.x + c,
            oc * axis.x * axis.y - axis.z * s,
            oc * axis.z * axis.x + axis.y * s,
            0.0,
            oc * axis.x * axis.y + axis.z * s,
            oc * axis.y * axis.y + c,
            oc * axis.y * axis.z - axis.x * s,
            0.0,
            oc * axis.z * axis.x - axis.y * s,
            oc * axis.y * axis.z + axis.x * s,
            oc * axis.z * axis.z + c,
            0.0,
            0.0,
            0.0,
            0.0,
            1.0);
}

// 🫁 0 at rest, 1 with the lungs full: a quick rise, a slower fall, a pause.
float breathe(float t)
{
    float p = fract(t / BREATH_PERIOD);
    return smoothstep(0.0, 0.38, p) * (1.0 - smoothstep(0.42, 0.92, p));
}

// Guts
float hgPhase(vec3 dirIn, vec3 dirOut)
{
    return PI_4 * (1. - anisotropy * anisotropy) / pow(1. + anisotropy * (anisotropy - 2. * dot(dirIn, dirOut)), 1.5);
}

vec2 worldToDensityMap(vec2 coords)
{
    return .5 * (screenScale/-cameraDistance) * coords / vec2(iResolution.x / iResolution.y, 1.0) - vec2(.5);
}

vec4 getColor(vec3 pos)
{
    // if (pos.z <= 0.0 && pos.z < -volumeRadius * 2.0)
    if (abs(pos.z) > volumeRadius * 1.0)
    {
      return vec4(0.);
    }
    vec4 outColor = vec4(bgColor, outerDensity);
    vec2 imgCoords = worldToDensityMap(pos.xy) + vec2(1.);
    if (abs(pos.z) < inputRadius && inBounds(imgCoords))
    {
        outColor.xyz = texture(iTexture, imgCoords).xyz;
        if (iDay > 0.5) outColor.xyz = 1.0 - outColor.xyz;
        outColor.w = maxv(outColor.xyz) * innerDensity;
    }
    return outColor;
}

float zPlaneIntersect(vec3 ro, vec3 rd, float z)
{
    float denom = dot(rd, PLANE_NORMAL);
    if (abs(denom) < EPSILON)
    {
        denom = EPSILON;
    }
    return -(dot(ro, PLANE_NORMAL) + z) / dot(rd, PLANE_NORMAL);
}

vec3 directLight(vec3 pos, vec3 ldir, float headStart)
{
    vec3 ro = pos;
    // Multiplying per-step exp(-depth) equals exp(-sum(depth)).
    LIGHT_PRECISION vec3 opticalDepth = vec3(0.);

    float nearIntersectionDist = zPlaneIntersect(ro, ldir, 0.0);
    float farIntersectionDist = zPlaneIntersect(ro, ldir, volumeRadius * 2.0);

    float traceDist = max(nearIntersectionDist, farIntersectionDist);
    traceDist = min(traceDist, shadowRange);

    // A straight ray has equal steps; only the first includes the jitter.
    float sampleDistance = length(ldir * traceDist) / float(shadowIterations);
    for (int i = 1; i < shadowIterations + 1; i += 1)
    {
        pos = ro - ldir * (float(i) + headStart) / float(shadowIterations) * traceDist;
        // Once this monotone ray leaves the slab, all later samples are empty.
        if (abs(pos.z) > volumeRadius && pos.z * (-ldir.z * traceDist) >= 0.0) break;
        LIGHT_PRECISION vec4 colorValue = getColor(pos);
        opticalDepth += colorValue.w * sampleDistance * (i == 1 ? 1.0 + headStart : 1.0) * colorValue.xyz;
    }
    return exp(-opticalDepth);
}

vec3 post(vec3 col)
{
    col.x = sRGB(col.x);
    col.y = sRGB(col.y);
    col.z = sRGB(col.z);
    // Tame blown-out highlights: roll the brightest values off toward 1.0
    // instead of clipping to a harsh white. Neutral — no color shift.
    float hi = smoothstep(0.7, 1.0, maxv(col));
    col /= (1.0 + hi * 0.3);   // soft highlight roll-off (less harsh bright)
    return clamp(col, 0.0, 1.0);
}

void main()
{
    // 🚶 Handheld "walking" wobble — the light angle sways back and forth as if
    // the person holding the device is in motion. A primary cadence plus a
    // smaller faster bob keeps it organic rather than mechanical. Neutral white,
    // intensity unchanged — only the angle moves, so shadows are always present
    // and gently shifting (a perfectly vertical light makes some shadows vanish).
    float t = iTime * 0.001; // iTime is ms
    float wobble = sin(t * (2.0 * PI / SWAY_PERIOD))
                 + 0.3 * sin(t * (2.0 * PI / SWAY_PERIOD) * 2.3 + 1.7);
    // 🫁 It breathes. Breathing in, the light brightens and tips toward the
    // glass, so every shadow grows longer and the page stands deeper; breathing
    // out, it settles back. The tip never reaches the glass: at zero the
    // shadows would run the whole range and flip sides.
    float air = breathe(t);
    float breath = 1.0 - 0.3 * BREATH_LIGHT + BREATH_LIGHT * air;
    vec3 swayLight = vec3(
        lightDirection.x + wobble * SWAY_AMOUNT,
        lightDirection.y,
        lightDirection.z + (air - 0.75) * BREATH_DEPTH + 0.015 * sin(t * 0.31));
    normLightDirection = normalize(swayLight);

    vec2 uv = v_texc * 2. - vec2(1.);
    uv.x *= iResolution.x / iResolution.y;

    vec3 ro = vec3(0., 0., cameraDistance);
    vec3 rd = normalize(vec3(uv, 1.0));

    float nearIntersectionDist = zPlaneIntersect(ro, rd, 0.0);
    float farIntersectionDist = zPlaneIntersect(ro, rd, volumeRadius * 2.0);
    float traceDist = abs(nearIntersectionDist - farIntersectionDist) + volumeRadius;

    vec3 volCol = vec3(0.);
    vec3 volAbs = vec3(1.);
    vec3 pos = ro + rd * nearIntersectionDist;
    vec3 stepAbs, stepCol;

    // A new dither pattern 24 times a second: held still it is a fixed
    // speckle on the glass, the same dots whatever is drawn under them.
    float offset = floor(t * 24.0) * 17.0;
    if (freezeGrain != 0)
    {
        offset = 0.0;
    }
    // Per-pixel raymarch jitter. Use per-axis pixel coordinates (v_texc *
    // iResolution) so the grain stays isotropic on wide screens, and wrap with
    // mod() so the hash input never grows large enough to lose float precision
    // at high resolutions — both were sources of edge distortion when the screen
    // got really big (the old `iResolution.x * v_texc` scaled y by the width).
    vec2 grainCoord = mod(v_texc * iResolution, 289.0);
    // Keep a little sampling dither without a strong fixed pixel texture.
    // Motion still comes from the swaying light and VHS tracking.
    float headStartCam = mix(0.5, random(grainCoord - mod(offset, 289.0)), 0.25);
    float headStartShadow = mix(0.5, random(grainCoord + mod(offset, 289.0)), 0.25);

    float day = step(0.5, iDay);
    vec3 refractionDir = mix(vec3(0, 0, 1), rd, radialBlurAmount * mix(1.0, DAY_RADIAL, day)
        * (1.0 - 0.4 * BREATH_SPREAD + BREATH_SPREAD * air));

    // 🌫️ Fuzzy shadows: jitter the shadow ray direction a touch per pixel so the
    // penumbra softens instead of casting a hard edge.
    vec3 ldir = normalize(normLightDirection + vec3(
        (headStartShadow - 0.5) * SHADOW_SOFTNESS,
        (random(refractionDir.xy + headStartShadow) - 0.5) * SHADOW_SOFTNESS,
        0.0));

    float phase = hgPhase(-ldir, refractionDir);
    float fogStepDistance = length(traceDist * refractionDir) / float(fogIterations);

    for (int i = 0; i < fogIterations; i++)
    {
        pos = ro + rd * nearIntersectionDist;
        pos += traceDist * refractionDir * (float(i)+headStartCam) / float(fogIterations);
        if (abs(pos.z) > volumeRadius && pos.z * refractionDir.z >= 0.0) break;
        LIGHT_PRECISION vec4 colorValue = getColor(pos);
        // Empty volume contributes neither absorption nor light. Skip the
        // shadow march for these samples without changing the accumulated color.
        if (colorValue.w == 0.0) continue;
        stepAbs = exp(-colorValue.w * fogStepDistance * (i == 0 ? headStartCam : 1.0) * colorValue.xyz);
        stepCol = vec3(1.) - stepAbs;
        volCol += stepCol * volAbs * (lightPower * breath * lightColor * directLight(pos, ldir, headStartShadow) * phase);
        volAbs *= stepAbs;
    }

    vec3 color = post(volCol);

    // 📼 VHS: bring the canvas's own colour back over the fog, smeared
    // sideways with red and blue bleeding apart, then saturate, add contrast,
    // scanlines and a rolling grain.
    float tt = iTime * 0.001;
    vec2 texel = 1.0 / vec2(textureSize(iTexture, 0));
    float band = floor(v_texc.y / texel.y);
    float tracking = (random(vec2(floor(tt * 30.0), band)) - 0.5) * VHS_WOBBLE * mix(1.0, DAY_WOBBLE, day) * texel.x;
    vec3 p0 = ro + rd * nearIntersectionDist;
    vec2 clean = worldToDensityMap(p0.xy) + vec2(1.0);
    // 🧴 The fps HUD is not part of the lit screen: a label under plastic
    // wrap. Crisp pixels, a slow crinkled sheen, gloss up top, a bright edge.
    if (hud.z > 0.0 && all(greaterThanEqual(clean, hud.xy)) && all(lessThan(clean, hud.xy + hud.zw))) {
        ivec2 dims = textureSize(iTexture, 0);
        vec4 raw = texelFetch(iTexture, clamp(ivec2(floor(clean * vec2(dims))), ivec2(0), dims - 1), 0);
        vec2 at = (clean - hud.xy) / hud.zw;
        vec2 px = (clean - hud.xy) / texel;
        vec2 size = hud.zw / texel;
        float crease = sin(px.x * 0.31 + px.y * 0.17 + 2.0 * sin(px.y * 0.11 + tt * 0.2))
                     * sin(px.x * 0.07 - px.y * 0.23 + 1.5 * sin(px.x * 0.05 - tt * 0.13));
        float sheen = pow(max(crease, 0.0), 6.0) * 0.14;
        float gloss = 0.07 * (1.0 - at.y) * (1.0 - at.y);
        float edge = min(min(px.x, px.y), min(size.x - px.x, size.y - px.y));
        float rim = 0.22 * (1.0 - smoothstep(0.0, 1.0, edge));
        endColor = vec4(clamp(raw.rgb + sheen + gloss + rim, 0.0, 1.0) * raw.a, raw.a);
        return;
    }
    vec2 suv = clean + vec2(tracking, 0.0);
    vec2 reach = vec2(VHS_SMEAR * mix(1.0, DAY_SMEAR, day) * texel.x, 0.0);
    vec4 centre = texture(iTexture, suv);
    vec4 left = texture(iTexture, suv - reach);
    vec4 right = texture(iTexture, suv + reach);
    vec3 smear = (2.0 * centre.rgb + left.rgb + right.rgb) * 0.25;
    // How much of the canvas covers this pixel; where it is clear, whatever
    // lies beneath the page shows through the glaze.
    float cover = (2.0 * centre.a + left.a + right.a) * 0.25;
    vec2 bleed = vec2(VHS_BLEED * mix(1.0, DAY_BLEED, day) * texel.x, 0.0);
    vec3 src = vec3(texture(iTexture, suv - bleed).r, smear.g, texture(iTexture, suv + bleed).b);
    src = mix(smear, src, 0.65);
    if (iDay > 0.5) src = 1.0 - src;
    color = 1.0 - (1.0 - color) * (1.0 - src * VHS_SOURCE);

    float luma = dot(color, vec3(0.299, 0.587, 0.114));
    color = clamp(mix(vec3(luma), color, VHS_SATURATION), 0.0, 1.0);
    color = pow(color, vec3(VHS_GAMMA));
    color = mix(color, color * color * (3.0 - 2.0 * color), VHS_CONTRAST);
    // Scanlines crawl up the glass, and a soft bright bar rolls down it
    // every seven seconds, as on a tube out of step with the camera.
    color *= 1.0 - VHS_SCANLINE * step(0.5, fract((gl_FragCoord.y + tt * 5.0) / 3.0));
    float bar = fract((1.0 - v_texc.y) - tt / 7.0);
    color *= 1.0 + 0.06 * smoothstep(0.0, 0.12, bar) * (1.0 - smoothstep(0.12, 0.3, bar));
    color += (random(gl_FragCoord.xy + fract(tt * 7.0) * 289.0) - 0.5) * VHS_GRAIN;

    color = clamp(color, 0.0, 1.0);

    // Daylight treats the image as ink on light paper through the same glaze.
    if (iDay > 0.5) color = mix(1.0 - src, 1.0 - color, 0.35);

    // 👶 December Baby's light: a soft glow of its mood's hue where it
    // stands, a slow pulse, and for an angel a ring of light around it.
    if (glow.z > 0.0) {
        vec2 d = (clean - glow.xy) * vec2(iResolution.x / iResolution.y, 1.0);
        float r = glow.z;
        float g = exp(-dot(d, d) / (r * r));
        float angel = step(1.0, glow.w);
        vec3 tint = mix(clamp(abs(fract(fract(glow.w) + vec3(0.0, 2.0 / 3.0, 1.0 / 3.0)) * 6.0 - 3.0) - 1.0, 0.0, 1.0), vec3(1.0), 0.35);
        float edge = (length(d) - r * 0.9) / (r * 0.12);
        float ring = angel * exp(-edge * edge);
        float pulse = 0.85 + 0.15 * sin(tt * 5.0);
        color = 1.0 - (1.0 - color) * (1.0 - tint * (g * 0.22 * pulse + ring * 0.3));
    }

    // Premultiplied out: opaque pixels are exactly the old glaze; a veil
    // keeps a little more of the glaze than its own alpha, so the look reads
    // over the world without hiding it.
    float alpha = pow(cover, 1.1); // lighter over the world, so its colour shows through
    endColor = vec4(color * alpha, alpha);
}
