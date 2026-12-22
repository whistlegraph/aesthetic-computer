import test from 'node:test';
import assert from 'node:assert/strict';
import { avatarFace, avatarPaint, avatarParts, createSwathe } from '../../system/public/aesthetic.computer/lib/rax-avatar.mjs';
import { model, tint } from '../paint.mjs';
import { hairStyle } from '../hair.mjs';
import { popOnFace } from '../pop.mjs';
import { createPortraits, createReflection, portraitFace, portraitMesh, portraitTint } from '../portrait.mjs';

const parts = avatarParts(), swathe = createSwathe(tint);
function fighter(...inks) {
  const paint = avatarPaint(inks);
  const part = (shape, ink) => model(({tri}) => swathe(tri, shape, ink));
  return {key:inks.join(','), head:part(parts.head, paint.faceInk),
    torso:part(parts.torso, paint.torsoInk), upperArm:part(parts.upperArm, paint.armInk)};
}
const pink = fighter(0xff6699, 0xfeccee), blue = fighter(0x44bbff, 0x2233aa);

test('reflection tracks blinks, colour changes and candy without changing the portrait cache', () => {
  const sprite=createPortraits(hairStyle), reflect=createReflection();
  const head=sprite('jeffrey',pink), saved=head.pixels.slice();
  const paint=rect=>avatarFace(rect,0,0,.07,'smile',false);
  const image=reflect(head,paint), open=image.rgba.slice();
  assert.equal(image.version,1);
  assert.equal(image.width*image.height*4,open.length);
  assert.equal(reflect(head,paint),image);
  assert.equal(image.version,1);
  reflect(head,rect=>avatarFace(rect,0,0,.012,'smile',false));
  assert.equal(image.version,2);
  assert.notDeepEqual(image.rgba,open);
  reflect(head,rect=>{paint(rect);popOnFace(rect);});
  assert.equal(image.version,3);
  assert.notDeepEqual(image.rgba,open);
  reflect(sprite('jeffrey',blue),paint);
  assert.equal(image.version,4);
  assert.notDeepEqual(image.rgba,open);
  assert.deepEqual(head.pixels,saved);
  assert.deepEqual(reflect(head,paint).rgba,open);
});

test('the portrait follows the handle, palette and headphones across seat changes', () => {
  const portrait = createPortraits(hairStyle);
  const guest = portrait(null, pink);
  const first = portrait('jeffrey', pink);
  assert.equal(first.pixels.length, 24*24);
  assert.notDeepEqual(first.pixels, guest.pixels);
  assert.notDeepEqual(first.pixels, portrait('lenko', pink).pixels);
  assert.notDeepEqual(first.pixels, portrait('jeffrey', blue).pixels);
  const phones = portrait('jeffrey', pink, 1);
  assert.notDeepEqual(phones.pixels, first.pixels);
  assert.notDeepEqual(phones.pixels, portrait('jeffrey', pink, 2).pixels);
  assert.equal(portrait('Jeffrey', {...pink}, 0), first);
  assert.equal(portrait(undefined, pink), guest);
  assert.notEqual(createPortraits(hairStyle)('jeffrey', pink), first);
});

test('a view retains at most 32 looks and resizes without recapturing a head', () => {
  let captures = 0;
  const portrait = createPortraits(handle => { captures++; return hairStyle(handle); });
  const first = portrait('jeffrey', pink);
  const mesh = portraitMesh(first, -30, -20, 1);
  assert.equal(portraitMesh(portrait('jeffrey', pink), -30, -20, 1), mesh);
  assert.notEqual(portraitMesh(first, -60, -40, 2), mesh);
  assert.equal(captures, 1);
  for (let i = 0; i < 32; i++) portrait('player'+i, blue);
  assert.notEqual(portrait('jeffrey', pink), first);
  assert.equal(captures, 34);
});

test('damage tints only the current portrait and leaves the cached colours intact', () => {
  const sprite = createPortraits(hairStyle)('fifi', blue);
  const base = portraitMesh(sprite, 0, 0, 1), saved = base.slice();
  const vertices = new Float32Array(base.length + 18);
  vertices.set(base, 18);
  const scene = { vertices, triangleCount: vertices.length / 18 };
  portraitTint(scene, 1, {health:100}, 500);
  assert.deepEqual(vertices.subarray(18), saved);
  portraitTint(scene, 1, {health:20, hurtAt:450}, 500);
  assert.ok(vertices[21] > saved[3] && vertices[22] < saved[4]);
  assert.deepEqual(vertices.subarray(0,18), new Float32Array(18));
  assert.deepEqual(portraitMesh(sprite, 0, 0, 1), saved);
});

test('zero eye height preserves expressions and the eyeless portrait skips the X marks', () => {
  const {eyeY} = createPortraits(hairStyle)('alexf', pink);
  const marks = [], px = (...args) => marks.push(args);
  const rect = portraitFace(px, eyeY, true, false, true);
  for (const mouth of ['smile', 'wince', 'talk', 2]) {
    marks.length = 0;
    avatarFace(rect, -3, 3, 0, mouth, false);
    const lips = marks.splice(0);
    assert.ok(lips.length > 0);
    avatarFace(rect, 3, -3, .07, mouth, false);
    assert.deepEqual(marks.slice(4), lips);
  }
  marks.length = 0;
  assert.equal(portraitFace(px, eyeY, false, false, true), null);
  assert.equal(marks.length, 1);
  assert.ok(marks[0][1] < eyeY);
});

test('gaze, smiles, frowns and candy fit even under tall hair', () => {
  const portrait = createPortraits(hairStyle);
  for (const handle of [null, 'jeffrey', 'fifi']) for (const phones of [0, 1]) {
    const {eyeY} = portrait(handle, pink, phones);
    const marks = [];
    const rect = portraitFace((x, y, w, h) => {
      assert.ok(x >= 0 && y >= 0 && x+w <= 24 && y+h <= 24, [handle,x,y,w,h].join(' '));
      marks.push({x,y,w,h});
    }, eyeY, true);
    for (const h of [.07, .02]) for (let x = -3; x <= 3; x++) for (let y = -3; y <= 3; y++) {
      marks.length = 0;
      avatarFace(rect, x, y, h, 'cheer', false);
      for (const i of [0,2]) {
        const eye = marks[i], dot = marks[i+1];
        assert.ok(dot.x >= eye.x && dot.x+dot.w <= eye.x+eye.w);
        assert.ok(dot.y >= eye.y && dot.y+dot.h <= eye.y+eye.h);
      }
    }
    for (const [pose, step] of [['smile', 1], ['frown', -1]]) {
      marks.length = 0;
      avatarFace(rect, 0, 0, .07, pose, false);
      const [lip, left, right] = marks.slice(-3);
      assert.equal(left.y - lip.y, step);
      assert.equal(right.y - lip.y, step);
    }
    popOnFace(rect);
  }
});
