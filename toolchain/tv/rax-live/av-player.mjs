// Realtime playback of a private MP4. Chrome fetches only the local test
// page and clip. The ordinary check stays muted. The isolated speaker test
// uses a virtual device so that the player needs no second Web Audio graph.
import assert from "node:assert/strict";
import { spawn, execFileSync } from "node:child_process";
import { once } from "node:events";
import { closeSync, existsSync, openSync, readSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import { chromium } from "playwright-core";

const speaker = process.argv[3] === "--speaker";
const live = speaker && process.argv[4] === "--live";
const filename = process.argv[2];
if (!speaker && !filename?.endsWith(".mp4")) throw Error("Use av-player.mjs PRIVATE.mp4");
if (speaker) {
  // Only av-speaker may select a sink, inside the device-free namespace.
  assert.equal(import.meta.filename,"/test.mjs");
  assert.equal(filename,"/input");
  assert.equal(process.env.PULSE_SERVER,"unix:/tmp/runtime/only-virtual");
  assert.ok(!existsSync("/dev/snd") && !existsSync("/run/user"));
  assert.match(execFileSync("pactl",["list","short","sources"],{encoding:"utf8"}),
    /^\d+\s+private\.monitor\s+module-null-sink[^\n]*\n?$/);
}

async function playback({marked,live}) {
  const v=document.querySelector("video");
  let bufferedAtPlayMs;
  async function pump() {
    // The sender is still playing. Feed the browser only the fragments
    // already received and start with half a second of playable media.
    const media=new MediaSource();
    const opened=new Promise(ok=>media.onsourceopen=ok);
    v.src=URL.createObjectURL(media);
    await opened;
    let buffer, offset=0, started=false;
    for (;;) {
      const response=await fetch("/chunk/"+offset,{cache:"no-store"});
      if (response.status===204) break;
      const bytes=new Uint8Array(await response.arrayBuffer());
      if (!bytes.length) {
        await new Promise(ok=>setTimeout(ok,25));
        continue;
      }
      if (!buffer) {
        // Read the actual H.264 profile and level from the init fragment.
        const avcc=bytes.findIndex((b,i)=>b===97 && bytes[i+1]===118 && bytes[i+2]===99 && bytes[i+3]===67);
        if (avcc<0 || avcc+8>bytes.length) throw Error("Missing AVC configuration");
        const codec=Array.from(bytes.slice(avcc+5,avcc+8),v=>v.toString(16).padStart(2,"0")).join("");
        buffer=media.addSourceBuffer('video/mp4; codecs="avc1.'+codec+',mp4a.40.2"');
      }
      await new Promise((ok,fail)=>{
        buffer.onupdateend=ok;
        buffer.onerror=()=>fail(Error("Bad MP4 fragment"));
        buffer.appendBuffer(bytes);
      });
      offset+=bytes.length;
      if (!started && v.buffered.length && v.buffered.end(0)>=.5) {
        started=true;
        bufferedAtPlayMs=Math.round(v.buffered.end(0)*1000);
        await v.play();
      }
    }
    if (!started) throw Error("No playable stream");
    media.endOfStream();
  }
  if (!live && v.readyState < 2) await new Promise((ok,fail)=>{
    v.onloadeddata=ok;
    v.onerror=()=>fail(Error("Cannot decode MP4"));
  });
  if (!live && (!Number.isFinite(v.duration) || v.duration>120)) throw Error("Use a clip up to two minutes");
  let peak=0,stereo=0,audible=0,lit=false,waits=0;
  let reading;
  if (!marked) {
    const track = v.captureStream().getAudioTracks()[0];
    const reader = new MediaStreamTrackProcessor({track}).readable.getReader();
    reading = (async()=>{
      for (;;) {
        const {value:f,done} = await reader.read();
        if (done) break;
        try {
          if(f.numberOfChannels!==2 || f.sampleRate!==48000) throw Error("Expected 48 kHz stereo");
          const l=new Float32Array(f.numberOfFrames), r=new Float32Array(f.numberOfFrames);
          f.copyTo(l,{format:"f32-planar",planeIndex:0});
          f.copyTo(r,{format:"f32-planar",planeIndex:1});
          let level=0;
          for(let i=0;i<l.length;i++) {
            level=Math.max(level,Math.abs(l[i]),Math.abs(r[i]));
            stereo+=Math.abs(l[i]-r[i]);
          }
          peak=Math.max(peak,level);
          if (level>1/32768) audible+=l.length;
        } finally { f.close(); }
      }
    })();
  }
  const pixel=document.createElement("canvas");
  pixel.width=live ? 250 : 1;
  pixel.height=1;
  const paint=pixel.getContext("2d",{willReadFrequently:true});
  const flashes=[],images=[];
  function inspect(now,frame) {
    const {expectedDisplayTime:display,mediaTime}=frame;
    images.push(display);
    if(marked) {
      if(live) paint.drawImage(v,0,32,250,1,0,0,250,1);
      else paint.drawImage(v,28,28,8,8,0,0,1,1);
      const line=paint.getImageData(0,0,pixel.width,1).data;
      const bright=live ? line[32*4+1]>160 && line[72*4+1]>192 && line[246*4+1]<64 : line[1]>160;
      if(bright && !lit) {
        const sample=[mediaTime*1000,performance.timeOrigin+display];
        if (live) {
          let stamp=0;
          for(let i=0;i<20;i++) if(line[(84+8*i)*4+1]>128) stamp|=1<<i;
          sample.push(stamp);
        }
        flashes.push(sample);
      }
      lit=bright;
    }
    v.requestVideoFrameCallback(inspect);
  }
  v.requestVideoFrameCallback(inspect);
  const ended=new Promise((ok,fail)=>{
    v.onended=ok;
    v.onerror=()=>fail(Error(v.error.message));
    setTimeout(()=>fail(Error("Playback timed out")),live ? 135000 : v.duration*1000+5000);
  });
  v.onwaiting=()=>{if(v.currentTime>0)waits++;};
  await Promise.all([ended,reading,live ? pump() : v.play()]);
  const {totalVideoFrames,droppedVideoFrames}=v.getVideoPlaybackQuality();
  const gaps=images.slice(1).map((f,i)=>f-images[i]);
  const spacing=gaps.toSorted((a,b)=>a-b);
  return {width:v.videoWidth,height:v.videoHeight,duration:v.duration,totalVideoFrames,droppedVideoFrames,
    callbacks:images.length,waits,bufferedAtPlayMs,displayP95ms:+spacing[Math.round((spacing.length-1)*.95)]?.toFixed(2),
    longDisplays:spacing.filter(ms=>ms>67).length,maxDisplayMs:+spacing.at(-1)?.toFixed(2),
    longestAtMs:Math.round(images[gaps.indexOf(spacing.at(-1))]-images[0]),
    ...(marked ? {flashes} : {peak,stereo:stereo>0,audibleSeconds:audible/48000})};
}

const browser=await chromium.launch({channel:"chrome",headless:true,
  ignoreDefaultArgs:speaker?["--mute-audio"]:[],
  args:["--autoplay-policy=no-user-gesture-required",...(speaker?[]:["--mute-audio"])]});
let recorder;
try {
  const page=await browser.newPage();
  const base="http://127.0.0.1/";
  await page.route("**/*",route=>{
    const url=route.request().url();
    if(url===base) return route.fulfill({contentType:"text/html",body:
      '<video preload="auto" '+(live ? '' : 'src="/feed.mp4"')+' style="height:95vh"></video>'});
    if(!live && url===base+"feed.mp4") return route.fulfill({path:resolve(filename),contentType:"video/mp4"});
    if (live && url.startsWith(base+"chunk/")) {
      const at=Number(url.slice((base+"chunk/").length));
      if (!Number.isSafeInteger(at) || at<0) return route.abort();
      const bytes=Buffer.alloc(512*1024);
      let n=0;
      const done=existsSync("/input/done");
      if (existsSync("/input/feed.mp4")) {
        const fd=openSync("/input/feed.mp4","r");
        try { n=readSync(fd,bytes,0,bytes.length,at); } finally { closeSync(fd); }
      }
      return route.fulfill({status:!n && done ? 204 : 200,body:bytes.subarray(0,n)});
    }
    return route.abort();
  });
  await page.goto(base);
  let stopped;
  if (speaker) {
    recorder=spawn("ffmpeg",["-nostdin","-hide_banner","-loglevel","error","-copyts","-f","pulse",
      "-wallclock","1","-server",process.env.PULSE_SERVER,"-fragment_size","1920","-sample_rate","48000",
      "-channels","2","-i","private.monitor","-c:a","copy","-f","nut","speaker.nut"],
      {stdio:["ignore","ignore","inherit"]});
    stopped=once(recorder,"exit");
    await page.waitForTimeout(850);
    assert.equal(recorder.exitCode,null);
    if (live) {
      while (!existsSync("/input/feed.mp4") && !existsSync("/input/done")) await page.waitForTimeout(50);
    }
  }
  const result=await page.evaluate(playback,{marked:speaker,live});
  if (speaker) {
    await page.waitForTimeout(600);
    recorder.kill("SIGINT");
    await stopped;
    writeFileSync("screen.json",JSON.stringify(result));
  } else {
    console.log(JSON.stringify(result,null,2));
    assert.ok(result.stereo && result.peak<1 && result.audibleSeconds>=result.duration*.98,"Missing, clipped or mono sound");
    assert.ok(result.totalVideoFrames>0 && result.droppedVideoFrames===0 && !result.waits,"Playback stall or dropped picture");
  }
} finally {
  if(recorder?.exitCode===null) recorder.kill("SIGTERM");
  await browser.close();
}
