import { model } from './paint.mjs';
import { paintProfile } from './profile.mjs';
import { phonesModel } from './phones.mjs';

const SIDE = 24, SHOULDER = 1.21, EYE = 1.625;
const SKY = [0x62588a, 0x75699f, 0x8d7db1, 0xad8fc1, 0xd8a4c7, 0xffc19e];

// A fixed head-and-shoulders pose, turned slightly towards the game. Use
// the cut at rest so a gust, a blink or a moving camera can't enter the cache.
function capture(fighter, hair, phones) {
  const pixels = new Int32Array(SIDE * SIDE).fill(-1);
  const target = { cols: SIDE, rows: SIDE, pixels, depth: new Float32Array(pixels.length).fill(-Infinity) };
  const top = Math.max(phones ? 2.03 : 1.95, hair ? 1.99 + (hair.lift || 0) * 1.55 : 0);
  const scale = SIDE / (top - SHOULDER);
  function part(mesh, shoulder = 0) {
    paintProfile(target, mesh, i => {
      // Upper arms hang down from the shoulders along their local +Z.
      const x = mesh[i] + shoulder;
      const y = shoulder ? SHOULDER - mesh[i+2] : mesh[i+1];
      const z = shoulder ? mesh[i+1] : mesh[i+2];
      const depth = .98*z - .2*x;
      return [SIDE/2 + (.98*x + .2*z)*scale, (top - y + .1*depth)*scale, depth + .1*y];
    }, true);
  }
  part(fighter.bust ?? fighter.torso); // (the picture has no textures)
  part(fighter.upperArm, -.21);
  part(fighter.upperArm, .21);
  part(fighter.head);
  if (hair) part(hair.mesh);
  if (phones) part(phonesModel(model, phones));
  // A one-pixel outline keeps the silhouette readable on similar colours.
  const { depth } = target;
  for (let i = 0; i < pixels.length; i++) {
    if (pixels[i] >= 0) continue;
    const column = i % SIDE;
    if (depth[i-SIDE] > -Infinity || depth[i+SIDE] > -Infinity ||
        (column && depth[i-1] > -Infinity) || (column < SIDE-1 && depth[i+1] > -Infinity))
      pixels[i] = 0x251936;
  }
  // The eye patches sit .19 in front of the head (avatarFace).
  return { pixels, eyeY: Math.floor((EYE - .1 * .19 - SHOULDER) * scale) };
}

// One bounded cache per view, shared across room changes. The fighter key
// includes the actual palette (or the seat colour while it's still loading).
export function createPortraits(hairStyle) {
  const looks = new Map();
  return (handle, fighter, phones = 0) => {
    const key = `${handle?.toLowerCase() || ''}|${fighter.key}|${phones || 0}`;
    let sprite = looks.get(key);
    if (!sprite) {
      sprite = capture(fighter, hairStyle(handle), phones);
      if (looks.size >= 32) looks.delete(looks.keys().next().value);
      looks.set(key, sprite);
    }
    return sprite;
  };
}

// HUDs on all three renderers use solid runs. Reposition the cached pixels
// only when the HUD moves or changes density. The pool wash sits behind them.
export function portraitMesh(sprite, x, y, unit) {
  const { placed, pixels } = sprite;
  if (placed && placed.x === x && placed.y === y && placed.unit === unit) return placed.mesh;
  const mesh = model(({ rect }) => {
    const stripe = SIDE * unit / SKY.length;
    SKY.forEach((ink, i) => rect(-x - SIDE*unit, y + (SKY.length-1-i)*stripe, .000006, SIDE*unit, stripe, ink));
    for (let row = 0; row < SIDE; row++) {
      for (let col = 0; col < SIDE;) {
        const first = col, ink = pixels[row*SIDE + col++];
        while (col < SIDE && pixels[row*SIDE + col] === ink) col++;
        if (ink >= 0) rect(-x - col*unit, y + (SIDE-1-row)*unit, .000004, (col-first)*unit, unit, ink);
      }
    }
  });
  sprite.placed = { x, y, unit, mesh };
  return mesh;
}

// Keep the world's gaze, mouth poses and candy on a pixel grid. Give the
// glints and the thinnest strokes at least one pixel even on a tall cut.
export function portraitFace(px, eyeY, alive, light, hideEyes) {
  const tall = eyeY <= 10, center = tall ? 12 : 13;
  if (alive === false) {
    const ink = light ? 0xffe5ee : 0x181818, spread = tall ? 2 : 3;
    if (!hideEyes) for (const eye of [center-spread, center+spread]) for (const k of [-1, 0, 1]) {
      px(eye+k, eyeY+k, 1, 1, ink);
      if (k) px(eye-k, eyeY+k, 1, 1, ink);
    }
    px(center-2, eyeY-4, 5, 1, ink);
    return null;
  }
  return (x, y, z, w, h, ink) => {
    // With high hair, tuck the eyes in and shorten the candy stick. Keep
    // the mouth at full scale so its corners can move a whole pixel.
    const sx = tall && y >= 1.59 ? 22 : 32;
    const sy = tall && z > .192 ? 25 : 32;
    const width = Math.max(1, Math.round(w*32)), height = Math.max(1, Math.round(h*36));
    const left = Math.round(center + .5 + (x + w/2)*sx - width/2);
    const bottom = Math.round(eyeY + .5 + (y + h/2 - EYE)*sy - height/2);
    px(left, bottom, width, height, ink, z > .19 ? 0 : .000002);
  };
}

// A 24-pixel portrait needs a whole pixel on each side of an eye. Keep
// the two openings distinct even when tall hair brings the eyes closer.
export function portraitGlasses(px, eyeY, lens) {
  const tall=eyeY<=10, center=tall?12:13, spread=tall?2:3;
  const rim=0x151325, half=tall?1:2;
  px(center-2,eyeY+1,5,1,rim);
  for(const side of [-1,1]) {
    const x=center+side*spread, left=x-half, width=2*half+1;
    px(left-1,eyeY+2,width+2,1,rim);
    px(left-1,eyeY-1,1,3,rim);
    px(left+width,eyeY-1,1,3,rim);
    px(left,eyeY-2,width,1,rim);
    px(left,eyeY-1,width,3,lens.color,3);
    px(x+side*half,eyeY+1,1,1,0xffebdc);
  }
}

// Reuse the actual head, palette, hair and headphones from the HUD. Add
// the current expression on the inside of the glasses, without drawing
// the glasses again. Only send a texture when a pixel changes.
export function createReflection() {
  const pixels=new Int32Array(SIDE*SIDE), last=new Int32Array(pixels.length).fill(-2);
  const image={width:SIDE,height:SIDE,rgba:new Uint8Array(pixels.length*4),version:0};
  function patch(x,y,w,h,ink) {
    for(let row=y;row<y+h;row++) {
      const start=(SIDE-1-row)*SIDE+x;
      pixels.fill(ink,start,start+w);
    }
  }
  return (sprite,paint)=>{
    pixels.set(sprite.pixels);
    paint(portraitFace(patch,sprite.eyeY,true));
    let changed=false;
    for(let i=0;i<pixels.length;i++) {
      const color=pixels[i];
      if (last[i]===color) continue;
      changed=true;
      last[i]=color;
      const k=i*4;
      image.rgba[k]=color>>16;
      image.rgba[k+1]=color>>8;
      image.rgba[k+2]=color;
      image.rgba[k+3]=color<0 ? 0 : 255;
    }
    if(changed) image.version++;
    return image;
  };
}

// Tint the copy already submitted to this frame. Damage never stains a
// cached look, even if the first frame for that handle is a death.
export function portraitTint(scene, first, face, now, still) {
  const hurt = now - face.hurtAt, hp = face.health ?? 100;
  const flash = hurt >= 0 && hurt < 350 ? (1 - hurt / 350) * .55 : 0;
  const grey = face.alive === false ? .75 : 0;
  const pulse = !grey && hp < 35 ? (still ? .5 : .5 + .5 * Math.sin(now / 160)) * .25 * (1 - hp / 35) : 0;
  const red = Math.max(flash, pulse);
  if (!red && !grey) return;
  const v = scene.vertices;
  for (let i = first * 18 + 3; i < scene.triangleCount * 18; i += 6) {
    const mean = (v[i] + v[i+1] + v[i+2]) / 3;
    const r = v[i] + (mean - v[i]) * grey;
    v[i] = r + (1 - r) * red;
    v[i+1] = (v[i+1] + (mean - v[i+1]) * grey) * (1 - red * .7);
    v[i+2] = (v[i+2] + (mean - v[i+2]) * grey) * (1 - red * .7);
  }
}
