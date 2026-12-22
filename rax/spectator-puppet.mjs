// The small read-only rooftop viewer uses the same HUD mesh as the game.
import { avatarParts, avatarPaint, createSwathe, lightMouth } from './ac/lib/rax-avatar.mjs';
import { createPuppet, puppetSlot } from './facecam-puppet.mjs';
import { hairStyle } from './hair.mjs';
import { model, tint } from './paint.mjs';
import { Projector } from './project.mjs';
import { seatColor } from './spectator-models.mjs';

export function spectatorPuppet(scene) {
  const projector = new Projector(scene), puppet = createPuppet();
  projector.under = 1;
  const parts = avatarParts(), swathe = createSwathe(tint);
  const part = (shape,ink) => model(({tri}) => swathe(tri,shape,ink));
  let unit, fighter;
  function layout(pack, width, height) {
    unit = Math.max(1,Math.round(Math.min(width,height)/240));
    return puppetSlot(pack,width,height,{unit,safeX:12});
  }
  function draw(frame, box, width, height, now) {
    const {handle,seat,colors} = frame.look;
    const inks = colors?.length ? colors.map(c => typeof c === 'number' ? c : c.r<<16 | c.g<<8 | c.b) : [seatColor(seat)];
    const key = inks.join(',');
    if (fighter?.key !== key) {
      const paint = avatarPaint(inks);
      fighter = {key, lightMouth:lightMouth(paint.centerInk), torso:part(parts.torso,paint.torsoInk),
        head:part(parts.head,paint.faceInk), upperArm:part(parts.upperArm,paint.armInk)};
    }
    projector.overlay(puppet(frame,fighter,hairStyle(handle),null,box,width,height,unit,now),width,height);
  }
  return {layout, draw};
}
