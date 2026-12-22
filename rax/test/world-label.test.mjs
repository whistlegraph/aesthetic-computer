import test from 'node:test';
import assert from 'node:assert/strict';
import { INK, PAPER, smallWidth } from '../paint.mjs';
import { unifontLine } from '../unifont.mjs';
import { worldFace, worldLabel, drawWorldLabel, handleSpans } from '../world-label.mjs';

test('the label changes font on approach and waits for a clear reversal', () => {
  let face;
  const path = [13, 9, 8.5, 8, 5, 3.1, 2.8, 3, 3.4, 3.6, 9.7, 10];
  assert.deepEqual(path.map(d => face = worldFace(d, face)), [0,0,0,1,1,1,2,2,2,1,1,0]);
  assert.equal(worldFace(12, undefined, 32), 1);
  assert.equal(worldFace(12, undefined, 14), 0);
  assert.equal(worldFace(.8, undefined, 14), 2);
  assert.equal(worldFace(.8, undefined, 14, true), 1);
});

test('each face measures its own coloured ink and draws only letters and one-cell shadows', () => {
  const colors = [{r:240,g:75,b:158},{r:64,g:242,b:205}];
  const spans = handleSpans('@ab', colors);
  assert.deepEqual(spans.map(s => s.color), [0xf04b9e, 0x40f2cd, PAPER]);
  const widths = [smallWidth('@ab')+1,18,unifontLine('@ab').width];
  for (let face=0;face<3;face++) {
    const unit = 2, label = worldLabel(spans,face,unit);
    assert.equal(label.width, widths[face]*unit);
    const marks = [];
    const letter = kind => (glyph,x,y,z,u,color) => marks.push({kind,glyph,x,y,z,color});
    const rect = (x,y,z,w,h,color) => {
      assert.equal(w,unit);
      assert.equal(h,unit);
      marks.push({kind:'pixel',x,y,z,color});
    };
    drawWorldLabel({rect,text:letter('text'),small:letter('small')},label,80,40,unit);
    assert.ok(marks.length >= 6);
    assert.deepEqual(new Set(marks.map(m => m.color)),new Set([INK,...spans.map(s => s.color)]));
    for (let i=0;i<marks.length;i+=2) {
      const a=marks[i], b=marks[i+1];
      assert.equal(a.kind,['small','text','pixel'][face]);
      assert.equal(a.color,INK);
      assert.equal(a.x,b.x+unit);
      assert.equal(a.y,b.y-unit);
      assert.ok(a.z>b.z);
    }
  }
});

test('a health bar can still be measured and drawn without a code label', () => {
  for (const face of [0,1,2]) {
    const label = worldLabel([],face,1);
    assert.equal(label.width,0);
    drawWorldLabel({},label,0,0,1);
  }
});
