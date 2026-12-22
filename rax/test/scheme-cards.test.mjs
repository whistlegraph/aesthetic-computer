import test from 'node:test';
import assert from 'node:assert/strict';
import { ballObjective, flowerCollection, flowerObjective, obbyObjective, schemeDisplay } from '../scheme-line.mjs';
import { drawSchemeCard } from '../scheme-scroll.mjs';
import { handleInk, model, smallWidth } from '../paint.mjs';
import { HZ, SCHEME_LEAD } from '../world.mjs';
import { STONES } from '../obby.mjs';
import { strokeFrames } from '../stone-glyphs.mjs';
import { FLOWER_COUNT, flowerTitle, plantFlower } from '../freaky-flower.mjs';

const ball = {name:'RAX BALL', progress:'0/1', action:'Kick it back in first', credit:'#ugv @jeffrey'};
const activities = [
  [ball,'court'],
  [{name:'TRAIN',progress:'3/12',action:'Meet Sprout'}, 'notebook'],
  [{name:'WAVE',progress:'3',action:'8 left',count:0}, 'marquee'],
];

test('the stone shows personal totals and one mark per flower in number order', () => {
  assert.equal(flowerCollection(null),null);
  const progress={fought:[1,16,17,128], beaten:[16,128]};
  const summary=flowerCollection(progress);
  for (const unit of [1,2]) {
    const card=schemeDisplay({...summary,width:186*unit,height:52*unit,unit});
    assert.equal(card.title.spans.map(s=>s.text).join(''),'FF 4/128 fought');
    assert.equal(card.task.spans[0].text,'2/128 won');
    assert.equal(card.flowers.length,FLOWER_COUNT);
    assert.equal(card.flowers[0],card.theme.time);
    assert.equal(card.flowers[1],null);
    assert.equal(card.flowers.at(-1),card.theme.score);
    const marks=[];
    drawSchemeCard((x,y,z,w,h,ink)=>{
      if (x>=6*unit && x<card.inset && w===2*unit && (h===unit || h===2*unit)) marks.push([x/unit,-y/unit-h/unit,ink]);
    },card,0,0);
    assert.equal(marks.length,128);
    assert.equal(new Set(marks.map(([x,y])=>x+','+y)).size,128);
    assert.equal(marks[0][0],marks[16][0]);
    assert.equal(marks[0][1],marks[15][1]);
    assert.equal(marks[127][2],card.theme.score);
    const full=Array.from({length:FLOWER_COUNT},(_,i)=>i+1);
    for (const width of [104,164,208]) {
      const all=schemeDisplay({...flowerCollection({fought:full,beaten:full}),width:width*unit,height:48*unit,unit});
      assert.ok(all.width<=width*unit);
      assert.ok(all.height<=48*unit);
      assert.match(all.title.spans.map(s=>s.text).join(''),/128\/128 fought/);
      assert.equal(all.task.spans[0].text,'128/128 won');
    }
  }
});

test('each flower win keeps its name and trophy without a countdown', () => {
  assert.equal(flowerObjective(null),null);
  for (let n=1;n<=FLOWER_COUNT;n++) {
    const f=plantFlower(2,n), run=flowerObjective(f);
    assert.equal(run.progress,String(n));
    assert.equal(run.action,flowerTitle(n));
    assert.deepEqual(flowerObjective({...f,charge:{seat:0,at:6}}),run);
    for (const unit of [1,2]) for (const width of [104,164]) {
      const card=schemeDisplay({...run,width:width*unit,height:48*unit,unit});
      assert.ok(card.width<=width*unit);
      assert.equal(card.title.spans.map(s=>s.text).join(''),'FF '+n);
      assert.ok(card.height<=48*unit);
      assert.equal([card.task,...card.rows].map(line=>line.spans[0].text).join(' '),flowerTitle(n));
      for (const line of [card.title,card.task,...card.rows])
        assert.ok(line.width+card.inset<=card.width);
      if (width===164) {
        assert.equal(card.theme.icon,'flower');
        assert.equal(card.digit,null);
        drawSchemeCard(()=>{},card,0,0);
      }
    }
    const down={...f,hp:Array(5).fill(0),hit:Array(5).fill(10)};
    const ended=flowerObjective(down);
    assert.equal(ended.action,run.action);
    assert.equal(ended.progress,run.progress);
    assert.equal(ended.count,0);
    const card=schemeDisplay({...ended,width:164,height:48,unit:1});
    assert.equal(card.won,true);
    assert.equal(card.digit,null);
    drawSchemeCard(()=>{},card,0,0);
  }
});

test('the obby badge draws one mark per stone, keeping both eyes and the mouth separate',()=>{
  const last=STONES.length;
  for (const unit of [1,2]) {
    const stages=new Set();
    for (let n=1;n<=last;n++) {
      const objective=obbyObjective({steps:[[0,n,0]],scores:[[0,(1<<n)-1]]},0,{alive:true},2*HZ);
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
      assert.equal(trace.has('16,8'),n>=last-2);
      assert.equal(trace.has('18,8'),n>=last-1);
      assert.ok(!trace.has('17,8'));
      assert.equal(trace.has('17,10'),n===last);
    }
    assert.equal(stages.size,last);
  }
});

function butterflyPixels(card,ink,layer) {
  const pixels=new Set();
  drawSchemeCard((x,y,z,w,h,color)=>{
    if (x<card.inset && color===ink && Math.round(z*1e6)===layer) pixels.add(x+','+y);
  },card,0,0);
  return pixels;
}

test('the butterfly keeps only landed strokes through skips, backtracking and a fall',()=>{
  const player={alive:true,obbyGrip:{n:1}};
  const run={startedAt:0,steps:[]};
  const read=(seat=0)=>schemeDisplay({...obbyObjective(run,seat,player,800),width:142,height:48,unit:1});
  const done=card=>butterflyPixels(card,0xffefa7,4);
  const active=card=>butterflyPixels(card,0xff89c6,3);
  const empty=read();
  assert.equal(done(empty).size+active(empty).size,0,'waiting does not earn strokes');
  run.steps=[[0,1,10],[1,3,30]];
  const first=active(read()), third=active(read(1));
  assert.ok(first.size && third.size);
  run.steps[0]=[0,4,100];
  run.scores=[[0,9],[1,4]];
  run.visited=13;
  const skipped=read(), fourth=active(skipped);
  assert.deepEqual(done(skipped),first,'skipped steps and other players stay dim');
  run.steps[0]=[0,2,200];
  run.scores[0][1]=11;
  const back=read(), second=active(back);
  assert.deepEqual(done(back),new Set([...first,...fourth]));
  run.steps[0][2]=null;
  assert.equal(active(read()).size,0,'the pink pen returns to rest');
  assert.deepEqual(done(read()),new Set([...first,...second,...fourth]));
  run.steps.shift();
  run.visited=15;
  assert.deepEqual(done(read()),new Set([...first,...second,...fourth]));
  assert.equal(active(read()).size,0);
  assert.deepEqual(done(read(2)),new Set([...first,...second,...third,...fourth]),'wall spectator');
  run.scores[0][1]=13;
  assert.deepEqual(done(read()),new Set([...first,...third,...fourth]),'correction with same count and best');
  run.steps=[[1,20,500]];
  run.summitAt=500;
  run.winner=1;
  const end=schemeDisplay({...obbyObjective(run,0,player,501,true),width:142,height:48,unit:1});
  assert.deepEqual(done(end),third,'the winner drew 3 and 20');
  assert.ok(active(end).size);
});

test('each badge stroke fills the exact guide without losing pixels at a bend',()=>{
  for (const height of [36,48,55]) for (const {n} of STONES) {
    const objective=obbyObjective({steps:[[0,n,0]]},0,{alive:true},0);
    const card=schemeDisplay({...objective,width:142,height,unit:1});
    const groove=butterflyPixels(card,0x07081c,5);
    assert.ok(groove.size,'empty guide at '+n+' / '+height);
    let previous=new Set();
    const frames=strokeFrames[n-1];
    for (let i=0;i<=frames;i++) {
      card.butterfly.phase=i/frames;
      const pink=butterflyPixels(card,0xff89c6,3);
      for (const p of previous) assert.ok(pink.has(p),'lost '+p+' on '+n);
      for (const p of pink) assert.ok(groove.has(p),'stray '+p+' on '+n);
      previous=pink;
    }
    assert.deepEqual(previous,groove);
  }
});

test('the compact Obby card fits the stroke and syllable through every landing',()=>{
  for (const unit of [1,2]) for (const [w,h] of [[131,96],[127,68],[172,82],[200,66],[270,82],[316,98],[480,155]]) {
    const layouts=new Set();
    for (const {n} of STONES) {
      const objective=obbyObjective({steps:[[0,n,0]],scores:[[0,(1<<n)-1]]},0,{alive:true},4);
      const card=schemeDisplay({...objective,width:w*unit,height:h*unit,unit});
      assert.ok(card.traceSize>=24 && card.task.unit===unit);
      assert.ok(card.width<=w*unit && card.height<=h*unit);
      assert.ok(card.width<=124*unit && card.height<=48*unit);
      assert.equal(card.task.spans[0].text.trim(),objective.syllable);
      assert.equal(card.title.spans[1].text,objective.progress);
      layouts.add([card.width,card.height,card.inset,card.title.unit,card.task.unit].join());
      const colors=new Set();
      drawSchemeCard((x,y,z,width,height,ink)=>{
        assert.ok(x>=0 && x+width<=card.width && y>=-card.height && y+height<=0);
        if (x<card.inset) colors.add(ink);
      },card,0,0);
      assert.ok(colors.has(0xffffff) && colors.has(0x07081c) && colors.has(0x80688e),'nib and bevelled groove');
      assert.equal(colors.has(0x51496f),false,'no ghost of the future strokes');
    }
    assert.equal(layouts.size,1,'card stays put at '+w+' x '+h);
  }
});

test('Obby ranks the highest landing, counts distinct pads and honours the first summit',()=>{
  const members=[{seat:0,handle:'clover'},{seat:1,handle:'drew'},{seat:2,handle:'reed'},{seat:3,name:'leaf'}];
  const run={scores:[[0,7],[1,8],[2,9],[3,12]],steps:[[0,2,5],[1,4,null]]};
  const score=()=>obbyObjective(run,0,{alive:true},10,false,members);
  const board=score();
  assert.equal(board.progress,'2/20','the current step stays separate from the best');
  assert.deepEqual(board.leaders.map(p=>[p.rank,p.name,p.high,p.pads]),[
    [1,'@reed',4,2],[1,'leaf',4,2],[3,'@drew',4,1],[4,'@clover',3,3],
  ]);
  run.predicted=0;
  run.steps[0]=[0,5,9];
  assert.deepEqual(score().leaders[0],{seat:0,name:'@clover',own:true,won:false,rank:1,high:5,pads:4});
  assert.equal(run.scores[0][1],7,'prediction leaves the confirmed snapshot intact');
  run.steps[0]=[0,2,5];
  assert.deepEqual(score().leaders,board.leaders,'a corrected jump cannot leave points behind');
  run.summitAt=9;
  run.winner=1;
  run.steps=[[0,20,10],[1,20,9]];
  assert.deepEqual(score().leaders.slice(0,2).map(p=>[p.seat,p.rank,p.won]),[[1,1,true],[0,2,false]]);
  const finish=schemeDisplay({...score(),width:144,height:56,unit:1});
  assert.equal(finish.title.spans[0].text,'WINNER');
  assert.equal(finish.rows[0].spans[1].text,'@drew');
});

test('the Obby board keeps the leader and my rank visible in a full room',()=>{
  const members=Array.from({length:16},(_,seat)=>({seat,handle:'long_handle_number_'+seat}));
  const run={steps:members.map(({seat})=>[seat,16-seat,2])};
  const board=obbyObjective(run,15,{alive:true},8,false,members);
  for (const unit of [1,2]) for (const [w,h] of [[121,36],[125,45],[142,48],[134,55],[480,162]]) {
    const card=schemeDisplay({...board,width:w*unit,height:h*unit,unit});
    assert.ok(card.width<=Math.min(w,142)*unit && card.height<=Math.min(h,55)*unit);
    assert.equal(card.rows[0].seat,0);
    assert.equal(card.rows[0].spans[2].text,'1');
    assert.equal(card.rows[0].spans[3].text,STONES[15].y.toFixed(1)+'m');
    if (h>=45) {
      assert.equal(card.rows.at(-1).seat,15);
      assert.deepEqual(card.rows.at(-1).spans.slice(0,2).map(s=>s.text),['16','You']);
    }
    for (const line of [card.title,...card.rows]) {
      let end=0;
      for (const s of line.spans) {
        assert.ok((s.x ?? end)>=end,'the score columns do not overlap');
        end=(s.x ?? end)+smallWidth(s.text)+1;
      }
    }
    for (const open of [0,.3,1]) drawSchemeCard((x,y,z,width,height)=>{
      assert.ok(x>=0 && x+width<=card.width && y>=-card.height && y+height<=0);
    },card,0,0,open);
  }
  const tiny=schemeDisplay({...board,width:98,height:20,unit:1});
  assert.ok(tiny.task.width<=98);
  assert.match(tiny.task.spans.map(s=>s.text).join(''),/^1 @long.*21\.8m.*1 pad$/);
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
    if (activity===ball) assert.equal(card.caption.spans.map(s=>s.text).join(' '),ball.credit);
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
    assert.equal(card.rows[0].spans[2].text,card.headers ? '3' : '3G');
    assert.deepEqual(card.task.spans.map(s=>s.text),['LAST KICK','@player0']);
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
  assert.equal(ready.action,'Serve again');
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
    assert.equal(card.digit.unit,card.title.unit);
    assert.ok(card.digit.unit>=2*unit);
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

test('short splits keep the bare countdown and score, and a win turns the clock gold',()=>{
  const small=schemeDisplay({...ball,width:100,height:22,unit:1,elapsedTicks:0});
  assert.ok(!small.frame && small.height<=22 && small.width<=100);
  assert.equal(small.digit.spans[0].text,'3');
  assert.equal(small.title.spans[1].text,'0/1');
  const win=schemeDisplay({...ball,width:208,height:63,unit:1,elapsedTicks:HZ,result:true,won:true,progress:'1/1',action:'You win!'});
  assert.equal(win.digit,null);
  const inks=new Set();
  drawSchemeCard((x,y,z,w,h,ink)=>inks.add(ink),win,0,0);
  assert.equal(win.title.spans.at(-1).color,0xffd561);
  assert.ok(inks.has(win.accent));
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
    assert.equal(first.spans[3].text,card.headers ? '12' : '12B');
    assert.equal(first.spans[4].text,'x3');
    assert.notEqual(first.spans[4].color,first.spans[3].color);
    assert.equal(second.spans[3].text,card.headers ? '11' : '11B');
    assert.equal(second.spans.length,4);
    assert.ok(second.own);
  }
});

test('the court follows the winning handle, its saved palette and the painting through the round',()=>{
  const colors=[{r:242,g:99,b:217},{r:114,g:255,b:222},{r:0,g:0,b:2}];
  const members=[{seat:0,handle:'jeffrey',colors},{seat:1,handle:'fox'},{seat:2},{seat:3,handle:'bird'}];
  const layout=(phase,winner=null)=>schemeDisplay({
    ...ballObjective({phase,startedAt:0,lastTouch:phase==='play'?0:null,winner,
      scores:[[1,3],[0,2]]},members,2,phase==='countdown'?HZ:5*HZ),
    width:240,height:140,unit:1,credit:ball.credit,
  });
  const play=layout('play'), goal=layout('scored',0), miss=layout('close'), count=layout('countdown');
  assert.equal(new Set([play.accent,goal.accent,miss.accent,count.accent]).size,4);
  assert.deepEqual(play.headers.spans.map(s=>s.text),['PLAYER','GOALS','BOPS']);
  assert.ok(play.pitch>=14);
  assert.equal(play.rows.length,4);
  const [lead,active,own]=play.rows;
  assert.ok(lead.lead && active.active && own.own);
  assert.equal(new Set(play.rows.map(r=>r.stripe)).size,4);
  assert.equal(active.stripe,play.accent);
  assert.equal(own.spans[1].text,'P3');
  assert.equal(own.spans[1].inks,undefined);
  assert.equal(lead.spans[1].inks[0],handleInk(null,0));
  assert.equal(lead.spans[1].inks[1],handleInk(null,1));
  const saved=active.spans[1].inks;
  assert.deepEqual(saved.slice(0,2),[handleInk(colors,0),handleInk(colors,1)]);
  assert.notEqual(saved[2],handleInk(colors,2),'a very dark letter stays visible');
  assert.deepEqual(play.task.spans[1].inks,saved);
  assert.deepEqual(play.caption.spans[1].inks,saved);
  assert.deepEqual(goal.task.spans.map(s=>s.text),['GOAL','@jeffrey']);
  assert.equal(goal.rows[1].stripe,goal.accent);
  assert.equal(miss.task.spans[0].text,'No goal');
  assert.equal(count.digit.spans[0].text,'2');
  const ink=new Set();
  drawSchemeCard((x,y,z,w,h,color)=>ink.add(color),play,0,0);
  for (const color of [...saved,...play.rows.map(r=>r.stripe)]) assert.ok(ink.has(color));
});

test('long names and chains clear both number columns and the clock at every density',()=>{
  const members=Array.from({length:16},(_,seat)=>({seat,handle:'longplayername'+seat}));
  const score=ballObjective({phase:'play',startedAt:0,lastTouch:0,
    scores:[[0,120],[1,12],[2,1]],bops:[[0,101],[1,36]]},members,15,785*HZ,[[12],[3]]);
  for (const unit of [1,2]) for (const [w,h] of [[78,40],[116,64],[160,100],[208,134]]) {
    const card=schemeDisplay({...score,width:w*unit,height:h*unit,unit,credit:ball.credit});
    assert.equal(card.rows.at(-1).own,true);
    assert.ok(card.width<=w*unit && card.height<=h*unit);
    for (const line of [card.task,card.headers,...card.rows,card.caption].filter(Boolean)) {
      let end=0;
      for (const {text,x,wide} of line.spans) {
        assert.ok(text.length && x>=end,`${text} overlaps on ${w}x${h}`);
        end=x+(wide ? text.length*6+Number(text.startsWith('@')) : smallWidth(text)+1);
        assert.ok(end<=card.width/unit);
      }
    }
    for (const open of [0,.45,1]) drawSchemeCard((x,y,z,bw,bh)=>{
      assert.ok(x>=0 && y+bh<=0 && x+bw<=card.width && -y<=card.height);
      assert.ok(bw>0 && bh>0 && !(x%unit || y%unit || bw%unit || bh%unit));
    },card,0,0,open);
  }
});

test('the centred score follows a spectator’s climber or the latest voice, including a guided hop',async()=>{
  const {obbySinger}=await import('../scheme-line.mjs');
  const {drawKaraoke}=await import('../scheme-scroll.mjs');
  const {fireLetters}=await import('../fire-lettering.mjs');
  const {campfire}=await import('../stone-glyphs.mjs');
  assert.equal(fireLetters.length,campfire.length);
  for (const [i,[word]] of campfire.entries()) {
    const run={song:'fire',steps:[[2,1,10],[5,i+1,null,1,[30,6,0,0,0]]]};
    assert.equal(obbySinger(run,2),2);
    assert.equal(obbySinger(run),5);
    const card=obbyObjective(run,5,{alive:true},42);
    assert.equal(card.syllable,word);
    const mesh=model(({rect})=>drawKaraoke(rect,0,96,{...card.butterfly,settled:card.settled}));
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    assert.ok(fireLetters[i].rects.length>0);
  }
});
