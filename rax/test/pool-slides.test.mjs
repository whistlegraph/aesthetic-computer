import assert from 'node:assert/strict';
import test from 'node:test';
import { setImmediate } from 'node:timers/promises';
import { POOL_PANEL } from '../bowl-walk.mjs';
import { createPanel } from '../panel.mjs';
import { mimeSlides, poolPiece, poolSlides } from '../pieces/pool-panel.mjs';

const a = 'https://aesthetic.computer/media/paintings/abc.png';
const b = 'https://aesthetic.computer/media/paintings/def.png';

test('public Mime boards interleave artists and media without following post URLs', async () => {
  const post = (kind,code,author,url) => ({op:{media:{kind,code,author,url},file:{url:'https://example.org/private'}}});
  const fake = async url => ({json:async () => ({threads:
    url.includes('image/png') ? [
      post('painting','abc','@one'),post('painting','abc','@one'),post('painting','ghi','@one'),
      post('painting','def','@two'),post('painting','../secret'),post('piece','wrong-board')] :
    url.includes('text/x-lisp') ? [post('kidlisp','8ny'),post('kidlisp','bad?'),post('kidlisp','y7g')] :
    [post('piece','x2f','@me','https://aesthetic.computer/@me/example'),
     post('piece','foo','@me','https://aesthetic.computer/@me/x?private')]
  })});
  const urls = await mimeSlides(0,fake);
  assert.deepEqual(urls, [a,
    'https://oven.aesthetic.computer/grab/webp/128/128/%248ny?duration=4000&cacheKey=tile30',
    'https://oven.aesthetic.computer/grab/png/208/156/@me/example', b,
    'https://oven.aesthetic.computer/grab/webp/128/128/%24y7g?duration=4000&cacheKey=tile30',
    'https://aesthetic.computer/media/paintings/ghi.png']);
  assert.deepEqual(await mimeSlides(0,async url => {
    if (!url.includes('text/x-lisp')) throw Error('offline');
    return fake(url);
  }),[urls[1],urls[4]]);
});

test('a failed refresh keeps the last good bank image', async () => {
  let count=0;
  const gallery = poolSlides(async () => ++count === 1 ? [a] : [],async url=>url);
  gallery(0,208,156);
  await setImmediate();
  assert.equal(gallery(900000,208,156),a);
  await setImmediate();
  assert.equal(gallery(900001,208,156),a);
  assert.equal(count,2);
});

test('UTC controls slide order, failed images are skipped, and frames are cached', async () => {
  const calls = [];
  const gallery = poolSlides(async () => [a, b, 'broken/3.png'], async (url,w,h) => {
    calls.push(url);
    assert.deepEqual([w,h],[208,156]);
    if (url.endsWith('/3.png')) throw Error('unavailable');
    return url;
  });
  const show = utc => gallery(utc,208,156);
  assert.equal(show(8000),null);
  await setImmediate();
  assert.deepEqual(calls,[b,'broken/3.png',a]);
  assert.equal(show(8000),b);
  assert.equal(show(16000),a);
  assert.equal(show(24000),a);
  assert.equal(show(32000),b);
  assert.equal(calls.length,3);
});

test('collection failure leaves the bank bare and retries once a minute', async () => {
  let count = 0;
  const gallery = poolSlides(async () => { if (++count === 1) throw Error('offline'); return [b]; }, async url=>url);
  const show = utc => gallery(utc,208,156);
  assert.equal(show(0),null);
  await setImmediate();
  assert.equal(show(59999),null);
  assert.equal(count,1);
  show(60000);
  await setImmediate();
  assert.equal(show(60001),b);
});

test('the radio stays on a plain background when idle and after leaving a tab', () => {
  let station;
  const piece = poolPiece({clock:()=>0,stations:()=>[{id:'ac',label:'ac'}],
    current:()=>null,tune:id=>station=id,status:()=>'off',signal:()=>({})});
  const panel = createPanel({piece,...POOL_PANEL});
  panel.step();
  assert.equal(piece.surface,'radio');
  assert.deepEqual([...panel.pixels.slice(0,4)], [9,23,38,255]);
  panel.act('touch',50,75);
  panel.act('lift',50,75);
  panel.step();
  assert.equal(station,'ac');
  piece.receive({waiting:0,asks:[]},performance.now());
  panel.step();
  assert.equal(piece.surface,'radio'); // An empty feed leaves the station visible.
  panel.act('touch',160,194);
  panel.act('lift',160,194);
  panel.step();
  const asksShown=panel.pixels.slice();
  panel.act('move',-1,-1);
  panel.step();
  assert.equal(piece.surface,'asks');
  assert.deepEqual(panel.pixels,asksShown);
});
