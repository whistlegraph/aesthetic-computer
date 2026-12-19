import test from 'node:test';
import assert from 'node:assert/strict';
import { ChatScroll } from '../chat-scroll.mjs';

const feed = n => {
  const s = new ChatScroll();
  for (let i=0;i<n;i++) s.push({name:'Bo',text:String(i),room:'bowl',vox:{},ahead:()=>42},true);
  return s;
};
const text = (s,size=4) => s.page(28,size).map(r=>r.line.text).reverse();

test('scrollback retains original receipt time after speech moves the animation clock',()=>{
  const s=new ChatScroll();
  const receivedAt=new Date(2026,0,2,18,7,32).getTime();
  const line={name:'TikTok @bird',source:'tiktok',text:'+1 👋',receivedAt,at:123};
  s.push(line,true);
  line.at=4567;
  for(let i=0;i<8;i++) s.push({name:'Tim',text:'more'},true);
  s.key('Home');
  const first=s.page(36,3).at(-1);
  assert.equal(first.line.receivedAt,receivedAt);
  assert.equal(first.layout.stamp,'18:07:32');
  assert.equal(first.line.text,'+1 👋');
  assert.equal(first.line.at,undefined);
});

test('a live label update redraws the cached rows without jumping to the latest chat',()=>{
  const s=feed(20);
  s.key('Home');
  const rows=s.page(28,4);
  const layout = () => ({rows:[[]],updated:true});
  const refreshed=s.page(28,4,layout);
  assert.ok(refreshed.every(row=>row.layout.updated));
  assert.deepEqual(refreshed.map(row=>row.index),rows.map(row=>row.index));
  assert.equal(s.page(28,4,layout),refreshed);
});

test('the entire tab scrolls, only eight lines retain replay data, new arrivals leave the page still',()=>{
  const s=feed(12000);
  assert.equal(s.recent.length,8);
  assert.equal(s.older.length,11992);
  assert.deepEqual(text(s),['11996','11997','11998','11999']);
  assert.ok(s.recent[0].ahead);
  assert.ok(!s.older[0].vox && !s.older[0].ahead);
  s.scroll(-96);
  const before=text(s);
  assert.deepEqual(before,['11993','11994','11995','11996']);
  for (let i=0;i<15;i++) s.push({name:'A',text:'new'+i,room:'roof'},true);
  assert.deepEqual(text(s),before);
  s.key('Home');
  assert.deepEqual(text(s),['0','1','2','3']);
  s.scroll(-80,1);
  assert.deepEqual(text(s),['0','1','2','3']);
  s.key('PageDown');
  assert.deepEqual(text(s),['3','4','5','6']);
  s.key('End');
  assert.deepEqual(text(s),['new11','new12','new13','new14']);
  assert.equal(s.bottom,null);
});

test('trackpad, keyboard and resize can reach every wrapped row, including the middle of a single message',()=>{
  const s = new ChatScroll();
  s.push({name:'Bo',text:'123456789'.repeat(12)},true);
  const rows=()=>s.page(12,3).map(r=>r.row);
  assert.deepEqual(rows(),[11,10,9]);
  for (let n=0;n<8;n++) s.scroll(-4);
  assert.deepEqual(rows(),[10,9,8]);
  s.key('ArrowUp');
  assert.deepEqual(rows(),[9,8,7]);
  s.key('PageUp');
  assert.deepEqual(rows(),[7,6,5]);
  s.scroll(-1,2);
  assert.deepEqual(rows(),[4,3,2]);
  s.key('Home');
  assert.deepEqual(rows(),[2,1,0]);
  assert.equal(s.key('End',true),false);
  assert.equal(s.key('Home',true),false);
  assert.equal(s.key('ArrowLeft',true),false);
  s.key('ArrowDown');
  assert.deepEqual(rows(),[3,2,1]);
  assert.deepEqual(s.page(24,4).map(r=>r.row),[3,2,1,0]);
  s.scroll(6,2);
  assert.deepEqual(rows(),[11,10,9]);
  assert.equal(s.bottom,null);
});

test('private notices age out, replay removes live comments, account switches drop the whole session',()=>{
  const s=new ChatScroll();
  s.push({text:'Aesel receipt'});
  s.push({text:'first',source:'tiktok'},true);
  for (let i=0;i<12;i++) s.push({text:'hi'},true);
  s.push({text:'last',source:'tiktok'},true);
  assert.ok(!s.older.some(l=>l.text.includes('receipt')));
  s.muteComments();
  assert.deepEqual(text(s,30),Array(12).fill('hi'));
  s.clear();
  assert.deepEqual(text(s),[]);
});
