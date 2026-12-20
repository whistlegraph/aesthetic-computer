import test from 'node:test';
import assert from 'node:assert/strict';
import { chatLayout, chatColors, chatGlyphCache, drawChatLabel, drawChatLetters } from '../chat-label.mjs';
import { PAPER, smallWidth } from '../paint.mjs';
import { commentProfile } from '../comment-voice.mjs';

test('received chat keeps its local time, platform mark, MatrixChunky8 advances and voice indices', () => {
  const receivedAt = new Date(2026, 0, 2, 9, 5, 3).getTime();
  const line = {source:'tiktok',name:'TikTok @Rae',text:'hi hello 🛹',receivedAt,at:20};
  const layout = chatLayout(line,40);
  assert.equal(layout.stamp,'09:05:03');
  assert.equal(layout.pitch,1);
  assert.equal(layout.rows[0][1].offset,smallWidth('hi') + 1 + 3);
  assert.equal(layout.rows[0][1].width,smallWidth('hello') + 1);
  assert.equal(layout.rows[0][2].width,12);
  assert.deepEqual(layout.rows[0].map(w=>w.index),[0,1,2]);
  const text=[],dots=[];
  const pen = {unit:1,rect:(...args)=>dots.push(args),text:()=>assert.fail('expected MatrixChunky8'),
    small:(s,x,y,z)=>{if (!z) text.push([s,x]);}};
  drawChatLabel(pen,layout,null,0,0);
  assert.ok(dots.some(([x,,z,,,ink])=>x<10 && !z && ink===0x41f8f9));
  assert.equal(text[0][0],'09:05:03');
  assert.equal(text.slice(1).map(([s])=>s).join(''),'@Rae');
  const first=layout.rows[0][0];
  assert.equal(drawChatLetters(pen,first.letters,layout.indent,0,PAPER),layout.indent+first.width);
  line.at=9999;
  assert.equal(chatLayout(line,12).stamp,'09:05');
  assert.equal(chatLayout(line,40).stamp,'09:05:03');
  assert.equal(chatLayout({...line,receivedAt:undefined},40).stamp,'');
  assert.equal(chatLayout({...line,receivedAt:new Date(2026,0,3,0,0,0).getTime()},40).stamp,'00:00:00');
});

test('timed comments wrap inside their measured width without cutting composed emoji', () => {
  const line={receivedAt:Date.now(),name:'Twitch @long_handle_here',source:'twitch',
    text:'WMW i 🧑🏽‍🎨 hello '.repeat(6).trim()};
  for (const columns of [12,14,16,17,18,24,48,60]) {
    const full=chatLayout(line,columns);
    const letters=full.rows.flat().flatMap(r=>r.letters.map(g=>g.ch));
    assert.ok(letters.includes('🧑🏽‍🎨'));
    assert.equal(letters.join(''),line.text.replaceAll(' ',''));
    for (const layout of [full,chatLayout(line,columns,true)]) {
      assert.ok(layout.name.length);
      for (const {offset,width} of layout.rows.flat()) assert.ok(offset+width+layout.indent<=columns*6);
    }
  }
});

test('only TikTok comments replace the prefix with the icon and reserve its width', () => {
  const line = { source: 'tiktok', name: 'TikTok @🧑🏽‍🎨🇯🇵❤️', text: 'hello' };
  const label = chatLayout(line, 32);
  assert.deepEqual(label.name.map(g => g.ch), ['@', '🧑🏽‍🎨', '🇯🇵', '❤️']);
  assert.equal(label.indent, 10);
  assert.equal(chatLayout(line, 32), label);
  assert.deepEqual(chatLayout(line, 12).name.map(g => g.ch), ['@', '🧑🏽‍🎨']);
  assert.equal(chatLayout({ ...line, source: undefined }, 32).name[0].ch, 'T');
  const dots = [];
  drawChatLabel({ rect: (...args) => dots.push(args), text() {}, unit: 1 }, label, [], 0, 0);
  assert.ok(dots.some(([x, , z, , , ink]) => x < 10 && z === 0 && ink === 0x41f8f9));
});

test('AC colors start at @ and follow handles across seat changes', () => {
  const colors = [{ r: 4, g: 23, b: 77 }, { r: 200, g: 110, b: 20 }];
  const line = { handle: 'A', seat: 1, text: 'ok' };
  const members = [{ seat: 1, handle: 'another', colors: [] }, { seat: 2, handle: 'a', colors }];
  const inks = [];
  const paint = { unit: 1, text: (ch, x, y, z, unit, ink) => { if (!z) inks.push([ch, ink]); } };
  drawChatLabel(paint, chatLayout(line, 24), chatColors(line, members), 0, 0);
  assert.deepEqual(inks, [['@', 0x04174d], ['A', 0xc86e14]]);
  assert.equal(chatColors({ ...line, colors }, []), colors);
  assert.equal(chatColors({ ...line, source: 'tiktok' }, members), null);
});

test('AC handles keep their colors, guest labels stay plain and viewer tags match their voices', () => {
  for (const line of [
    { handle: 'Ab', text: 'hi' },
    { name: '@Ab', seat: 2, text: 'hi' },
    { source: 'tiktok', name: 'TikTok @Ab', text: 'hi' },
  ]) {
    const inks = [];
    const pen = { unit: 1, rect() {}, text(ch, x, y, z, unit, ink) { if (!z) inks.push([ch, ink]); } };
    drawChatLabel(pen, chatLayout(line, 24), chatColors(line, []), 0, 0);
    const color = line.source ? commentProfile('ab').color : PAPER;
    assert.deepEqual(inks, line.handle ? [['@', 0xff69b4], ['A', 0xc498ff], ['b', 0xc498ff]] : [['@', color], ['A', color], ['b', color]]);
  }
});

test('wrapped graphemes retain their speech index and measured word offset', () => {
  const layout = chatLayout({ name: 'Bob', text: 'hi 🥳 1234567👨‍👧' }, 12);
  assert.deepEqual(layout.rows.map(row => row.map(({ index, offset, width }) => [index, offset, width])),
    [[[0, 0, 2], [1, 3, 2]], [[2, 0, 7]], [[2, 0, 2]]]);
  assert.equal(layout.rows.at(-1)[0].letters[0].ch, '👨‍👧');
});

test('glyph cache reads each cluster once, merges pixels and evicts old entries', () => {
  let reads = 0;
  const data = new Uint8ClampedArray(400);
  data.set([255, 0, 0, 255, 255, 0, 0, 255]);
  const cache = chatGlyphCache(() => ({ getContext: () => ({
    clearRect() {}, fillText() {}, getImageData() { reads++; return { data }; },
  }) }));
  assert.deepEqual(cache('💜'), [{ x: 0, y: 0, ink: 0xff0000, w: 2 }]);
  cache('💜');
  assert.equal(reads, 1);
  for (let i = 0; i < 128; i++) cache(String(i));
  cache('💜');
  assert.equal(reads, 130);
  assert.deepEqual(chatGlyphCache(() => null)('💜'), []);
});

test('compact chat previews leave room for others and reopen without losing text', () => {
  for (const columns of [12, 18, 32, 64]) {
    for (const text of ['word '.repeat(56).trim(), 'x'.repeat(280), '🌈'.repeat(140)]) {
      const line = { handle: 'jeffrey', text };
      const preview = chatLayout(line, columns, true);
      assert.equal(preview.rows.length, 2);
      assert.equal(preview.rows[1].at(-1).letters.map(g => g.ch).join(''), '...');
      for (const run of preview.rows.flat()) {
        assert(run.offset + run.width + preview.indent <= columns);
        assert.equal(run.width, run.letters.reduce((w, g) => w + g.width, 0));
      }
      const full = chatLayout(line, columns);
      assert.equal(full.rows.flat().flatMap(r => r.letters.map(g => g.ch)).join(''), text.replaceAll(' ', ''));
      assert.deepEqual(chatLayout(line, columns, true), preview);
    }
    const short = { handle: 'jeffrey', text: 'hi' };
    assert.deepEqual(chatLayout(short, columns, true).rows, chatLayout(short, columns).rows);
  }
});

test('Aesel queue receipts use the two-cell stub and keep the ID and status', () => {
  const line = { seat: -1, name: 'Aesel', text: 'Ask 2dc89a queued' };
  for (const columns of [12, 24, 64]) {
    const { rows, indent } = chatLayout(line, columns);
    const words = rows.flat();
    assert.deepEqual(words.map(run => run.letters.map(g => g.ch).join('')), ['🗣', '2dc89a', 'queued']);
    assert.deepEqual(words.map(run => run.index), [0, 1, 2]);
    assert.equal(words[0].width, 2);
    assert.ok(words.every(run => indent + run.offset + run.width <= columns));
  }
  const dots = [];
  const pen = { unit: 2, rect: (...args) => dots.push(args), text: () => assert.fail('font fallback') };
  const stub = chatLayout(line, 24).rows[0][0];
  assert.equal(drawChatLetters(pen, stub.letters, 4, 10, PAPER), 28);
  assert.ok(dots.some(([x, , z, w, , ink]) => x === 4 && z === 0 && w === 22 && ink === 0xffd56b)); // (the bubble's full row)
  assert.ok(dots.every(([x, , , w]) => x >= 4 && x + w <= 28));
  assert.equal(line.text, 'Ask 2dc89a queued');
  for (const other of [{ seat: 0 }, { handle: 'guest' }, { name: 'else' }, { source: 'tiktok' },
    { text: 'Ask 2dc89a not queued' }, { text: 'Ask 2dc89a delivery unknown' }]) {
    const first = chatLayout({ ...line, ...other }, 64).rows[0][0];
    assert.equal(first.letters.map(g => g.ch).join(''), 'Ask');
  }
});
