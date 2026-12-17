import test from 'node:test';
import assert from 'node:assert/strict';
import { ballObjective, obbyObjective, schemeDisplay } from '../scheme-line.mjs';
import { drawSchemeCard } from '../scheme-scroll.mjs';
import { model } from '../paint.mjs';
import { HZ, SCHEME_LEAD } from '../world.mjs';

const ball = {name:'RAX BALL', progress:'0/1', action:'Kick it back in first', credit:'#ugv @jeffrey'};
const activities = [
  [ball,'scoreboard'],
  [{name:'TRAIN',progress:'3/12',action:'Meet Sprout'}, 'notebook'],
  [{name:'WAVE',progress:'3',action:'8 left',count:0}, 'marquee'],
];

test('the obby badge draws all 25 gestures, keeping both eyes and the mouth separate',()=>{
  for (const unit of [1,2]) {
    const stages=new Set();
    for (let n=1;n<=25;n++) {
      const objective=obbyObjective({steps:[[0,n,0]]},0,{alive:true},2*HZ);
      const card=schemeDisplay({...objective,width:160*unit,height:48*unit,unit});
      assert.equal(card.task.spans[0].text.trim(),objective.syllable);
      const trace=new Set();
      drawSchemeCard((x,y,z,w,h,ink)=>{
        if (x>=card.inset || (ink!==0xffefa7 && ink!==0xff89c6)) return;
        assert.equal(w,unit);
        assert.equal(h,unit);
        trace.add([x/unit,-y/unit-1].join(','));
      },card,0,0);
      stages.add([...trace].join(' '));
      assert.equal(trace.has('18,12'),n>=23);
      assert.equal(trace.has('20,12'),n>=24);
      assert.ok(!trace.has('19,12'));
      assert.equal(trace.has('19,14'),n===25);
    }
    assert.equal(stages.size,25);
  }
});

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

test('ball players share standings, with tied ranks and the local seat visible',()=>{
  const members=[0,1,2,3,4,5].map(seat=>({seat,handle:'player'+seat}));
  members.push({seat:-1});
  const state={phase:'play',startedAt:25,scores:[[2,3],[1,3],[3,2]],lastTouch:0};
  const score=ballObjective(state,members,5,25+SCHEME_LEAD+2*HZ);
  assert.equal(score.action,'Last kick  @player0');
  assert.deepEqual(score.leaders.map(p=>p.rank),[1,1,3,4,4,4]);
  assert.equal(score.leaders[0].seat,1);
  for(const [width,height,unit] of [[208,64,1],[160,40,1],[640,200,2]]) {
    const card=schemeDisplay({...score,width,height,unit,credit:ball.credit});
    assert.ok(card.width<=width && card.height<=height);
    assert.ok(card.rows.length>=2);
    assert.equal(card.rows[0].spans[2].text.trim(),'3 goals');
    assert.equal(card.rows.at(-1).spans[1].text,'@player5');
    assert.ok(card.title.spans.some(s=>s.text.includes('0:02')));
    if(card.frame) {
      const mesh=model(({rect})=>drawSchemeCard(rect,card,0,0));
      for(let i=0;i<mesh.length;i+=6)
        assert.ok(mesh[i]>=0 && mesh[i]<=card.width && mesh[i+1]<=0 && mesh[i+1]>=-card.height);
    }
  }
  const ready=ballObjective({phase:'ready',scores:state.scores},members,5,1000);
  assert.equal(ready.count,0);
  assert.equal(ready.elapsedTicks,null);
  const tiny=schemeDisplay({...score,width:106,height:20,unit:1});
  assert.ok(tiny.width<=106 && tiny.height<=20);
  assert.ok(tiny.title.spans.some(s=>s.text.includes('1. @player1 3')));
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

test('bops break goal ties, the live chain stays beside its count and score columns line up',()=>{
  const members=[{seat:0,handle:'jeffrey'},{seat:1,handle:'nofo'},{seat:2,handle:'abcdefghijklmno'}];
  const panel={phase:'play',startedAt:0,scores:[[0,1],[1,1]],bops:[[0,11],[1,12],[2,32]]};
  const score=ballObjective(panel,members,0,5*HZ,[0,[3,6],0]);
  assert.deepEqual(score.leaders.map(p=>p.seat),[1,0,2]);
  for (const [width,height] of [[240,110],[160,40],[116,40]]) {
    const card=schemeDisplay({...score,width,height,unit:1});
    const [first,second]=card.rows;
    assert.ok(card.width<=width && card.height<=height);
    assert.equal(first.spans[2].x,second.spans[2].x);
    assert.equal(first.spans[3].x,second.spans[3].x);
    assert.match(first.spans[3].text,/^12( bops|B) x3$/);
    assert.match(second.spans[3].text,/^11( bops|B)$/);
    assert.ok(second.own);
  }
});
