import test from "node:test";
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { inspect,soundLevel } from "./live-probe.mjs";
import { publicVideo } from "./live-status.mjs";

test("silence is measured in consecutive 10 ms stereo blocks",()=>{
  const pcm = Buffer.alloc(1920*20);
  pcm.writeInt16LE(16384,1920*6);
  const stats=soundLevel(pcm);
  assert.equal(stats.peak,.5);
  assert.equal(stats.quietMs,130);
  assert.throws(()=>soundLevel(Buffer.alloc(1)));
});

test("an untrusted redirect, host or alternate protocol cannot become a playback input",async t=>{
  let calls=0,flv;
  t.mock.method(globalThis,"fetch",async (input,options)=>{
    calls++;
    if (input instanceof URL) {
      assert.equal(options.redirect,"error");
      return new Response("FLV");
    }
    const streamData={pull_data:{stream_data:JSON.stringify({data:{hd:{main:{flv}}}})}};
    const liveRoomUserInfo={user:{uniqueId:"whistlegraph",id:"6747493538319287301"},
      liveRoom:{status:2,streamId:"1",streamData}};
    return new Response('<script id="SIGI_STATE">'+JSON.stringify({LiveRoom:{liveRoomUserInfo}})+'</script>');
  });
  for (flv of ["http://a.tiktokcdn.com/v","https://host.tiktokcdn-us.com.example.org/file",
    "https://example.org/v","file:///tmp/local","https://user@host.tiktokcdn.com/v"])
    await assert.rejects(publicVideo(1000));
  assert.equal(calls,5);
  flv="https://a.tiktokcdn-us.com/fixture";
  assert.equal((await publicVideo(1000)).toString(),"FLV");
  assert.equal(calls,7);
});

test("the playback probe flags frozen silent video even with clean packet timestamps",async()=>{
  const clip=execFileSync("ffmpeg",["-v","error","-nostdin","-f","lavfi","-i","color=s=180x320:r=30",
    "-f","lavfi","-i","anullsrc=r=48000:cl=stereo","-t","2","-c:v","libx264","-preset","ultrafast",
    "-threads","1","-c:a","aac","-f","flv","pipe:1"]);
  const report=await inspect(clip);
  assert.equal(report.ok,false);
  assert.equal(Math.round(report.video.fps),30);
  assert.ok(report.video.repeatedThumbnails>=58);
  assert.ok(report.audio.quietMs>=1900);
  assert.deepEqual(report.warnings,["resolution","repeats","quiet"]);
  await assert.rejects(inspect(Buffer.from("unavailable")));
});
