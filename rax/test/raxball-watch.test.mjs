import assert from 'node:assert/strict';
import test from 'node:test';
import { links, watchBall, watchKick } from './raxball-watch.mjs';

test('local kicks keep moving through delayed, slower and angled confirmations', () => {
  for (const display of [{fps:30},{fps:60},{fps:120},{fps:144},{cadence:[8,17,50,9,16,33,17]}]) {
    for (const link of [{rtt:80},{rtt:200},{rtt:350,measured:50},{rtt:450,measured:50}]) {
      for (const stride of [{},{pace:6},{pace:6,side:.23},{side:.27}]) {
        const row=watchKick({...display,...link,...stride});
        const why=JSON.stringify({display,link,stride,row});
        assert.equal(row.confirms,1,why);
        assert.equal(row.holds+row.skips,0,why);
        assert.ok(row.min>.2 && row.max<21,why);
        assert.ok(row.change<8,why);
        assert.ok(row.driftCm<3,why);
      }
    }
  }
});

test('a kick keeps moving between 15 Hz updates when only the fast channel gets through', () => {
  for (const fps of [30,60,120,144]) {
    for (const rtt of [110,150,350,450]) {
      for (const stride of [{},{pace:6,side:.23}]) {
        const row=watchKick({fps,rtt,measured:50,fast:true,...stride});
        const why=JSON.stringify({stride,row});
        assert.equal(row.confirms,1,why);
        assert.equal(row.holds+row.skips,0,why);
        assert.ok(row.min>.2 && row.max<21,why);
        // At 450 ms RTT even the next on-time packet can arrive outside
        // the 250 ms prediction limit. Allow the picture to trail the room.
        assert.ok(row.driftCm < (rtt>350 ? 36 : 9),why);
      }
    }
  }
});

test('the ball changes speed gradually whether the first kick or its retry arrives', () => {
  for (const display of [{fps:30},{fps:60},{fps:120},{fps:144},{cadence:[8,17,50,9,16,33,17]}]) {
    for (const rtt of [90,240,290,320,400,420,450]) {
      for (const dropKick of [false,true]) {
        for (const stride of [{},{pace:6,side:.23}]) {
          const row=watchKick({...display,rtt,measured:50,fast:true,dropKick,...stride});
          const why=JSON.stringify({display,dropKick,stride,row});
          assert.equal(row.confirms,1,why);
          assert.equal(row.holds+row.skips,0,why);
          assert.ok(row.min>.2 && row.max<21,why);
          assert.ok(row.change<9,why);
          assert.ok(row.driftCm < (dropKick ? 45 : 30),why);
        }
      }
    }
  }
});

test('a slow display finishes an angled correction without a jump at one second', () => {
  const row=watchKick({fps:15,rtt:350,measured:50,pace:6,side:.23,after:1300});
  assert.equal(row.skips,0);
  assert.ok(row.min>0 && row.driftCm<1);
});

test('open passes track the room through jitter, a clock change and a bank shot', () => {
  for (const fps of [30,60,120,144]) {
    for (const seed of [1,11,21]) {
      for (const link of [...Object.values(links),{...links.clock,shift:-5}]) {
        const row = watchBall({...link,fps,seed});
        const why = JSON.stringify({link,seed,row});
        assert.equal(row.holds,0,why);
        assert.equal(row.reversals,0,why);
        assert.equal(row.skips,0,why);
        assert.ok(row.worstStepCm < 5,why);
        // Constant extra buffering would also smooth a shot. Check how
        // far the picture falls behind the actual ball throughout the pass.
        assert.ok(row.drift95Cm < (link.shift ? 40 : 16),why);
      }
    }
  }
});

test('a guarded pass waits for the room during a backlog, with an unordered way through', () => {
  // A runner can intercept but stays off the line of this pass.
  const seats = [{player:{alive:true,x:1,z:5}}];
  const ws = watchBall({...links.backlog,seats});
  assert.equal(ws.ageMs,250);
  assert.ok(ws.gapMs>=360 && ws.holds>0 && ws.skips>0);
  assert.equal(ws.heldFrames,ws.holds);
  const both = watchBall({...links.loss,seats});
  assert.ok(both.fast>0 && both.gapMs < ws.gapMs && both.ageMs < ws.ageMs);
  assert.equal(both.holds,0);
  assert.equal(both.skips,0);
  assert.deepEqual(watchBall({...links.loss,seats,loss:1}),ws);
});

test('even a clear pass has a finite prediction window', () => {
  const stalled = watchBall({...links.backlog,stall:800});
  assert.equal(stalled.ageMs,450);
  assert.ok(stalled.heldFrames>0 && stalled.gapMs>=800);
});

test('batched network callbacks and uneven frames do not reverse an open pass', () => {
  const cadence = [17,50,17,16,34,83,17,17,66,100,17];
  for (const link of Object.values(links)) {
    const row = watchBall({...link,cadence});
    assert.equal(row.holds,0);
    assert.equal(row.reversals,0);
    assert.equal(row.skips,0);
    assert.ok(row.worstStepCm<15);
  }
});
