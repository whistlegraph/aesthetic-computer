import {test} from 'node:test';
import assert from 'node:assert/strict';
import {glyphRows} from '../handle-font.mjs';
import {model} from '../paint.mjs';
import {unifontLine} from '../unifont.mjs';

test('the mirror uses both bytes of U+1FA9E and leaves neighbouring letters intact', () => {
  const mirror = unifontLine('🪞');
  assert.deepEqual(mirror, unifontLine('🪞\uFE0F'));
  assert.equal(mirror.letters.length, 1);
  assert.equal(mirror.letters[0].length, 60);
  assert.equal(mirror.width, 14);
  const mixed = unifontLine('Q🪞Q');
  const key = unifontLine('Q');
  assert.deepEqual(mixed.letters[0], key.letters[0]);
  assert.equal(mixed.letters[2].left, key.width + mirror.width + 2);
  assert.equal(mixed.width, mixed.letters[2].left + key.width);
});

test('a code stands a whole Unifont cell to a letter, with each letter\'s own pixels', () => {
  const code = unifontLine('QW-0 8', true);
  assert.equal(code.width, 6 * 8);
  [...'QW-0 8'].forEach((ch, i) => {
    assert.equal(code.letters[i].left, 8 * i);
    assert.deepEqual(code.letters[i].map(([x, y]) => [x - 8 * i, y]), [...unifontLine(ch).letters[0]]);
  });
});

test('label and handle geometry covers every source glyph pixel once, including at double scale',()=>{
  let faces=0, originalPixels=0;
  for(const [letter,rows] of Object.entries(glyphRows)) {
    for(const unit of [1,2]) for(const handle of [false,true]) {
      const ink=0xe438b8, depth=.2, rects=[];
      const mesh=model(draw=>{
        if(handle) draw.handleText(letter,2.5*unit,0,depth,unit,[{r:228,g:56,b:184}]);
        else draw.text(letter,2.5*unit,-unit,depth,unit,ink,true);
      },make=> (x,y,z,w,h,color)=>{
        rects.push([x,y,w,h]); assert.equal(color,ink); assert.equal(z,depth);
        make(x,y,z,w,h,color);
      });
      assert.equal(mesh.length,rects.length*36);
      for(let row=-1;row<=10;row++) for(let col=-1;col<=6;col++) {
        const x=-(col+.5)*unit, y=(.5-row)*unit;
        const hits=rects.filter(([l,b,w,h])=>x>=l && x<l+w && y>=b && y<b+h).length;
        const pixel=col>=0 && col<6 && !!(rows[row] & (1<<col));
        assert.equal(hits,Number(pixel),JSON.stringify({letter,col,row,handle,unit}));
        if(handle && unit===1) originalPixels+=Number(pixel);
      }
      if(handle && unit===1) faces+=rects.length;
    }
  }
  assert(faces<originalPixels*.62,JSON.stringify({faces,originalPixels}));
});
