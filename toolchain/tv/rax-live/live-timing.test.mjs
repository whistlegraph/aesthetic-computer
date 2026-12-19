import test from "node:test";
import assert from "node:assert/strict";
import { broadcastTiming, cameraFrames, videoRates } from "./live-timing.mjs";

test("a 720p follow camera halves the video rate while manual and full HD cameras keep their presets",()=>{
  assert.deepEqual(videoRates(720,30,true),["3000k","3000k","4500k"]);
  for (const preset of [[1080,30,true],[720,60,true],[720,30,false]]) {
    assert.deepEqual(videoRates(...preset),["6000k","6000k","9000k"]);
  }
  assert.deepEqual(videoRates(540,30,false),["3500k","4000k","5500k"]);
});

test("full HD compensates the later capture without resetting audio on fallback",()=>{
  const full = broadcastTiming(1080), lighter = broadcastTiming(720);
  assert.equal(full.audioMs,lighter.audioMs);
  assert.equal(full.blendMs,lighter.blendMs);
  assert.ok(full.pictureMs < lighter.pictureMs);
  assert.equal(broadcastTiming(540).pictureMs,150);
});

for (const width of [720,1080]) test(`a changing capture rate cannot change lag or reverse a ${width}px picture`,()=>{
  const {pictureMs} = broadcastTiming(width);
  const queue = cameraFrames(pictureMs);
  let capture=0,last=-Infinity;
  for(let due=0;due<20000;due+=1000/30) {
    while(capture <= due) {
      queue.push({at:capture},capture);
      const fps = [30,60,45,90,120][Math.floor(capture/2000)%5];
      capture += 1000/fps;
    }
    const frame=queue.take(due);
    assert.ok(frame.at >= last);
    if(due>=pictureMs) assert.ok(Math.abs(frame.at-(due-pictureMs))<=17);
    last=frame.at;
  }
});
test("a missed capture holds the last good frame and a new scene drops the old queue",()=>{
  const queue=cameraFrames(150);
  assert.equal(queue.take(100),undefined);
  queue.push("a",100);
  queue.push("b",140);
  queue.push("late",120);
  queue.push("invalid",NaN);
  assert.equal(queue.take(253),"a");
  assert.equal(queue.take(280),"b");
  assert.equal(queue.take(900),"b");
  queue.clear();
  assert.equal(queue.take(920),undefined);
});
test("a 400 ms encoder stall can replay the original frame times during catch-up",()=>{
  const queue=cameraFrames(190);
  for(let n=0;n<60;n++)queue.push(n,1000*n/60);
  for(let n=24;n<48;n+=2)assert.equal(queue.take(190+1000*n/60),n);
});

test("a fresh picture just beyond the midpoint is preferable to a repeat",()=>{
  const queue=cameraFrames(190);
  queue.push("first",20);
  queue.push("next",51);
  queue.push("later",110);
  assert.equal(queue.take(190),"first");
  assert.equal(queue.take(224),"next");
  assert.equal(queue.take(257),"next");
  assert.equal(queue.take(290),"later");
});
