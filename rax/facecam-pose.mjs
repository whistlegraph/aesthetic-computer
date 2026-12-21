// The worker reduces one person to a mirrored, bounded puppet pose. Landmark
// coordinates and camera frames never enter the game or its movement packets.
const clamp = (n, min = 0, max = 1) => Math.max(min, Math.min(max, n));
export const rest = Object.freeze({
  yaw:0, pitch:0, roll:0, left:0, right:0, gazeX:0, gazeY:0,
  brow:0, jaw:0, smile:0, pucker:0, bodyYaw:0, bodyRoll:0, lean:0, shrug:0,
});
export const asleep = Object.freeze({ ...rest, left:1, right:1, pitch:-.14 });

export function puppetPose(result) {
  const m = result?.facialTransformationMatrixes?.[0]?.data;
  const shapes = result?.faceBlendshapes?.[0]?.categories;
  if (!m || m.length !== 16 || !m.every(Number.isFinite) || !shapes?.length) return null;
  const s = Object.create(null);
  for (const {categoryName, score} of shapes) if (Number.isFinite(score)) s[categoryName] = clamp(score);
  const both = key => ((s[key+'Left'] || 0) + (s[key+'Right'] || 0)) / 2;
  const blink = n => clamp(((n || 0) - .12) * 1.55);
  // MediaPipe supplies the rotated axes as columns. Reflect the horizontal
  // axis for the mirror but keep the wearer's left eyelid on screen left.
  return {
    ...rest,
    yaw:clamp(-Math.atan2(m[8], m[10]), -.73, .73),
    pitch:clamp(Math.atan2(m[9], Math.hypot(m[8],m[10])), -.48, .48),
    roll:clamp(-Math.atan2(m[1], m[0]), -.58, .58),
    left:blink(s.eyeBlinkLeft), right:blink(s.eyeBlinkRight),
    gazeX:clamp((s.eyeLookInLeft || 0) + (s.eyeLookOutRight || 0) -
      (s.eyeLookOutLeft || 0) - (s.eyeLookInRight || 0), -1, 1),
    gazeY:clamp(2 * (both('eyeLookUp') - both('eyeLookDown')), -1, 1),
    brow:clamp((s.browInnerUp || 0) + both('browOuterUp') - both('browDown'), -1, 1),
    jaw:clamp(((s.jawOpen || 0) - .04) * 1.85),
    smile:clamp((both('mouthSmile') - both('mouthFrown')) * 1.45, -1, 1),
    pucker:clamp(((s.mouthPucker || 0) - .15) * 1.4),
  };
}

// Measure shoulders in image pixels (z uses the image width). Mirror the
// wearer's left shoulder to the left of the puppet. The pose detector can
// infer joints outside the crop, or follow someone else behind the player.
export function shoulderPose(result, width, height, faceNose) {
  const points = result?.landmarks?.[0];
  const nose = points?.[0], left = points?.[11], right = points?.[12];
  if (!(width > 0 && height > 0) || ![width,height,faceNose?.x,faceNose?.y].every(Number.isFinite)) return null;
  for (const p of [nose,left,right]) {
    if (!p || ![p.x,p.y,p.z].every(Number.isFinite) || p.x < 0 || p.x > 1 || p.y < 0 || p.y > 1 ||
        !(p.visibility >= .55) || !((p.presence ?? 1) >= .5)) return null;
  }
  const across = (left.x-right.x)*width, up = (left.y-right.y)*height;
  if (across < width*.12 || Math.hypot((nose.x-faceNose.x)*width, (nose.y-faceNose.y)*height) > across*.28) return null;
  const forward = (right.z-left.z)*width;
  const span = Math.hypot(across, up, forward);
  const gap = ((left.y+right.y)/2-nose.y)*height/span;
  if (gap < .02 || gap > 1.1) return null;
  return {
    bodyYaw:clamp(Math.atan2(forward, across), -.68, .68),
    bodyRoll:clamp(Math.atan2(up, across), -.42, .42),
    lean:clamp(((left.x+right.x)/2-nose.x)*width/span*3, -1, 1),
    shrug:clamp((.44-gap)*4.5, -.25, 1),
  };
}

export function easePose(pose, next, elapsed) {
  const k = 1 - Math.exp(-Math.max(0, elapsed) / 55);
  for (const key in rest) {
    // Even a single camera frame can carry a blink.
    const fast = key === 'left' || key === 'right' || key === 'jaw';
    pose[key] += ((next[key] ?? rest[key]) - pose[key]) * (fast ? 1 - (1-k)**3 : k);
  }
}

export function previewPose(now) {
  const t = now / 1000;
  const blink = Math.max(0, Math.cos(t*2)) ** 100;
  const wink = clamp((Math.sin(t) - .96)*42);
  const pucker = Math.max(0, -Math.sin(t)) ** 16;
  return { yaw:.43*Math.sin(t*2), pitch:.13*Math.cos(t*3), roll:.19*Math.sin(t*2+.6),
    bodyYaw:.29*Math.cos(t*1.3), bodyRoll:.18*Math.sin(t*2.5), lean:.65*Math.sin(t*1.6),
    shrug:.83*Math.max(0, Math.sin(t*2.2))**8,
    left:Math.max(wink,blink), right:blink, gazeX:Math.sin(t*2+.4), gazeY:.5*Math.cos(t*3),
    brow:.7*Math.cos(t*4), smile:.88-pucker, pucker, jaw:.32+.30*Math.sin(t*9) };
}
