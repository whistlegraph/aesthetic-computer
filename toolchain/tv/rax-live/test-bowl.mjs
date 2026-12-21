// Exercise the browser, a real local Origin server, camera proof, reader
// proof, four sample sources and the room’s real local voice encoder.
import { chromium } from "playwright-core";
import WebSocket from "ws";
import { sign,generateKeyPairSync } from "node:crypto";
import { once } from "node:events";
import {writeFile} from "node:fs/promises";
import assert from "node:assert/strict";
import { setTimeout as sleep } from "node:timers/promises";
import { createRaxServer } from "../../../rax/server.mjs";
import { originQuery } from "../../../rax/spectator-state.mjs";
import { instagramComments } from "./studio-instagram-chat.mjs";
import { freshRows } from "./studio-chat.mjs";


const {privateKey,publicKey}=generateKeyPairSync("ed25519");
const prove=(domain,nonce)=>sign(null,Buffer.from("rax:"+domain+":"+nonce),privateKey).toString("base64");
let paidCalls=0;
const app=createRaxServer({guests:true,viewerCharacters:0,cameraKeys:[publicKey],listHandles:async()=>[],
  sayFetch:async()=>{paidCalls++;throw Error("External comments should never use paid TTS");}});
const sources=["youtube","twitch","tiktok","instagram"];
const texts=["Turn left at the blue gate.","A little more spray!","Take us back to the Bowl.","I like the pink rail."];
const peers=[],errors=[];
let timer,browser;
try {
  await app.ready;
  app.server.listen(0,"127.0.0.1");
  await once(app.server,"listening");
  const host="127.0.0.1:"+app.server.address().port;
  const until=async fn=>{
    const end=Date.now()+5000;
    while(!fn() && Date.now()<end) await sleep(30);
    assert.ok(fn(),String(fn));
  };
  async function watch(camera){
    const ws=new WebSocket("ws://"+host+"/play?"+originQuery+"&camera="+camera);
    const p={ws,heard:0,send:data=>{
      const raw=JSON.stringify(data);
      assert.ok(Buffer.byteLength(raw)<=8192);
      ws.send(raw);
    }};
    peers.push(p);
    ws.on("message",raw=>{
      const m=JSON.parse(raw);
      if ((m.type==="said" && m.studio) || m.type==="voiced") p.heard++;
      if (m.type==="welcome" || m.type==="studio-ready" || m.type==="beyond")p[m.type]=m;
    });
    await until(()=>p.welcome);
    return p;
  }
  browser=await chromium.launch({channel:"chrome",chromiumSandbox:true,args:[
    "--mute-audio","--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1",
    "--enable-unsafe-webgpu","--enable-unsafe-swiftshader",...(process.env.DISPLAY?["--enable-gpu","--use-angle=gl"]:[])]});
  const page=await browser.newPage({viewport:{width:1000,height:660}});
  const delivered=[];
  page.on("websocket",ws=>ws.on("framereceived",({payload})=>{
    if(typeof payload!=="string" || !payload.startsWith("{"))return;
    const message=JSON.parse(payload);
    if(message.type==="voiced")delivered.push(message.text);
  }));
  await page.route("**/*",route=>new URL(route.request().url()).host===host?route.continue():route.abort());
  page.on("pageerror",error=>errors.push(error.message.slice(0,90)));
  await page.addInitScript(()=>Object.defineProperty(globalThis,"speechSynthesis",{
    value:{getVoices:()=>[],speak(){throw Error("Unexpected system voice");},cancel(){}}
  }));
  await page.goto("http://"+host+"/?debug&room=origin",{waitUntil:"domcontentloaded"});
  await page.waitForFunction(()=>globalThis.raxDebug?.().seat>=0 && raxDebug().player?.y<3);
  await page.keyboard.press("Shift");
  await page.waitForFunction(()=>raxDebug().audible && raxSfx.ready);
  const body=await page.evaluate(()=>{
    window.heard=[];
    const original=raxSfx.speech.bind(raxSfx);
    raxSfx.speech=(buffer,at,options)=>{
      const voice=original(buffer,at,options);
      if (options?.spatial===false) {
        const peak=buffer.getChannelData(0).reduce((n,v)=>Math.max(n,Math.abs(v)),0);
        heard.push({peak,at:voice?.began,duration:buffer.duration});
      }
      return voice;
    };
    raxLook({yaw:0,pitch:0});
    return raxDebug().player;
  });
  const [eye,reader]=await Promise.all([watch("tiktok"),watch("studio-chat")]);
  reader.send({type:"studio-proof",proof:prove("studio-chat",reader.welcome.studioChallenge)});
  await until(()=>reader["studio-ready"]);

  const pose={type:"tv-eye",pose:[body.x,2.85,body.z+4.5,180,0],platforms:sources};
  eye.send({...pose,proof:prove("tiktok",eye.welcome.cameraChallenge)});
  timer=setInterval(()=>eye.send(pose),120);
  await until(()=>reader.beyond?.tvPlatforms?.length===sources.length);
  if(process.env.RAX_BOWL_MOVIE) {
    await page.evaluate(async()=>{
      await raxSfx.protected;
      const output=raxSfx.audio.createMediaStreamDestination();
      raxSfx.masterVolume.connect(output);
      const stream=document.getElementById("game").captureStream(30);
      stream.addTrack(output.stream.getAudioTracks()[0]);
      const recorder=new MediaRecorder(stream,{mimeType:"video/webm;codecs=vp8,opus",videoBitsPerSecond:4500000});
      const parts=[];
      recorder.ondataavailable=e=>parts.push(e.data);
      window.finishBowl=()=>new Promise(resolve=>{
        recorder.onstop=()=>{
          const reader=new FileReader();
          reader.onload=()=>resolve(reader.result.split(",")[1]);
          reader.readAsDataURL(new Blob(parts,{type:"video/webm"}));
        };
        recorder.stop();
      });
      recorder.start();
    });
    await sleep(620);
  }
  const incoming=instagramComments(), filter=freshRows();
  incoming({kind:"api",rows:[]});
  for(const [i,source] of sources.entries()){
    const row=source==="instagram" ? filter(incoming({kind:"api",rows:[
      {id:"12345678",from:{username:"ink"},timestamp:new Date().toISOString(),text:texts[i]}]})[0])
      : {source,user:["moss","fern","lark"][i],text:texts[i]};
    assert.equal(row.source,source);
    reader.send({type:"studio-comment",...row});
    await page.waitForFunction(text=>rax.state().said.some(line=>line.text===text),row.text,{timeout:5500});
    await sleep(820);
  }
  await page.waitForFunction(count=>heard.length===count,sources.length,{timeout:24000});
  if(process.env.RAX_BOWL_PREVIEW)await page.screenshot({path:process.env.RAX_BOWL_PREVIEW});
  const heard=await page.evaluate(()=>window.heard);
  if(process.env.RAX_BOWL_MOVIE) {
    await sleep(heard.at(-1).duration*1000+700);
    const bytes=Buffer.from(await page.evaluate(()=>window.finishBowl()),"base64");
    await writeFile(process.env.RAX_BOWL_MOVIE,bytes,{mode:0o600,flag:"wx"});
  }
  assert.ok(heard.every((p,i)=>p.peak>.02 && p.at>0 && p.duration>.4 &&
    (!i || p.at>=heard[i-1].at+heard[i-1].duration)));
  assert.deepEqual(delivered,texts);
  const muted="The blue gate is open.";
  const setVoice=async value=>{
    await page.keyboard.press("t");
    await page.keyboard.type("/livevoice "+value);
    await page.keyboard.press("Enter");
  };
  await setVoice("off");
  reader.send({type:"studio-comment",source:"youtube",user:"moss",text:muted});
  await until(()=>delivered.includes(muted));
  await page.waitForFunction(text=>rax.state().said.some(line=>line.text===text),muted,{timeout:3500});
  await sleep(850);
  assert.equal(await page.evaluate(()=>window.heard.length),sources.length);
  await setVoice("on");
  reader.send({type:"studio-comment",source:"twitch",user:"fern",text:"Welcome back to the Bowl."});
  await page.waitForFunction(count=>heard.length===count+1,sources.length,{timeout:5500});
  assert.equal(paidCalls,0);
  for(const p of peers)assert.equal(p.heard,0);
  assert.deepEqual(errors,[]);
  console.log("All four comments displayed and played in order. Voice off/on passed. No watcher delivery or paid TTS.",JSON.stringify(heard));
} finally {
  clearInterval(timer);
  for(const p of peers)p.ws.terminate();
  await browser?.close();
  await app.close();
}
