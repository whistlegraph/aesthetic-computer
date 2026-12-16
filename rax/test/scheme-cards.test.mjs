import test from 'node:test';
import assert from 'node:assert/strict';
import { schemeDisplay } from '../scheme-line.mjs';
import { drawSchemeCard } from '../scheme-scroll.mjs';
import { model } from '../paint.mjs';
import { HZ, SCHEME_LEAD } from '../world.mjs';

const ball = {name:'RAX BALL', progress:'0/1', action:'Kick it back in first', credit:'#ugv @jeffrey'};
const activities = [
  [ball,'parchment'],
  [{name:'TRAIN',progress:'3/12',action:'Meet Sprout'}, 'notebook'],
  [{name:'WAVE',progress:'3',action:'8 left',count:0}, 'marquee'],
];

test('each activity has its own material, readable type and a steady score through launch', () => {
  for (const [activity,paper] of activities) {
    const layout = ticks => schemeDisplay({...activity,elapsedTicks:ticks,width:208,height:63,unit:1});
    const card = layout(SCHEME_LEAD);
    assert.equal(card.theme.paper,paper);
    assert.ok(card.title.unit>=2);
    assert.ok(card.task.unit>=(activity===ball ? 1 : 2));
    assert.equal(card.task.spans[0].text,activity.action);
    assert.equal(card.title.spans[1].text,activity.progress);
    if (activity===ball) assert.equal(card.caption.spans[0].text,ball.credit);
    for (const tick of [0,HZ,2*HZ,SCHEME_LEAD]) {
      const now = layout(tick);
      assert.deepEqual([now.width,now.height,now.inset],[card.width,card.height,card.inset]);
      if (tick<SCHEME_LEAD && activity.count!==0) {
        assert.equal(now.digit.spans[0].text,String(3-tick/HZ));
        assert.equal(now.title.spans.length,2);
      } else assert.equal(now.digit,null);
    }
  }
});

test('RAX BALL stays compact on wide screens at either HUD density',()=>{
  for (const unit of [1,2]) {
    const card = schemeDisplay({...ball,width:960*unit,height:320*unit,unit,elapsedTicks:0});
    assert.deepEqual([card.frame,card.title.unit,card.task.unit,card.caption.unit],[unit,2*unit,unit,unit]);
    assert.ok(card.width<=240*unit && card.height<=55*unit);
    assert.equal(card.digit.unit,3*unit);
  }
});

test('the whole animated mesh stays inside the claimed HUD rectangle at each density', () => {
  for (const [activity] of activities) {
    for (const [width,height,unit] of [[150,48,1],[208,63,1],[320,115,1],[490,154,1],[640,210,1],[480,150,2]]) {
      for (const tick of [0,SCHEME_LEAD+HZ]) {
        const card = schemeDisplay({...activity,width,height,unit,elapsedTicks:tick});
        assert.ok(card.frame && card.width<=width && card.height<=height);
        for (const open of [0,.25,.6,1]) {
          const mesh = model(({rect})=>drawSchemeCard(rect,card,0,0,open));
          assert.ok(mesh.length>0);
          for (let i=0; i<mesh.length; i+=6) {
            const x=mesh[i], y=-mesh[i+1];
            if (x<0 || x>card.width || y<0 || y>card.height || x%unit || y%unit)
              assert.fail(activity.name+' ink at '+x+','+y+' on '+card.width+'x'+card.height);
          }
        }
      }
    }
  }
});

test('short splits keep the bare countdown and score, and a win replaces the seal with a trophy',()=>{
  const small=schemeDisplay({...ball,width:100,height:22,unit:1,elapsedTicks:0});
  assert.ok(!small.frame && small.height<=22 && small.width<=100);
  assert.equal(small.digit.spans[0].text,'3');
  assert.equal(small.title.spans[1].text,'0/1');
  const win=schemeDisplay({...ball,width:208,height:63,unit:1,elapsedTicks:HZ,result:true,won:true,progress:'1/1',action:'You win!'});
  assert.equal(win.digit,null);
  const inks=new Set();
  drawSchemeCard((x,y,z,w,h,ink)=>inks.add(ink),win,0,0);
  assert.ok(inks.has(0xffe066));
});
