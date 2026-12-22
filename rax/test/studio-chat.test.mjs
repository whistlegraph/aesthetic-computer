import { generateKeyPairSync, sign } from "node:crypto";
import { once } from "node:events";
import { setTimeout as delay } from "node:timers/promises";
import assert from "node:assert/strict";
import test from "node:test";
import WebSocket from "ws";
import { createRaxServer } from "../server.mjs";
import { originQuery } from "../spectator-state.mjs";
import { commentVoice } from "../comment-voice.mjs";
import { chatLayout, drawChatLabel } from "../chat-label.mjs";
import { ChatScroll } from "../chat-scroll.mjs";
import { SYMBOLS } from "../symbols.mjs";
import { streamWall, wallCounts, WALL_LINES, WALL_MS } from "../stream-wall.mjs";

const platforms=["tiktok","youtube","twitch","instagram"];
const names=["TikTok","YouTube","Twitch","Instagram"];

test("studio identity is separate from the eye and chat is audible only at player seats", {timeout:16000}, async () => {
  const {publicKey,privateKey}=generateKeyPairSync("ed25519");
  const app=createRaxServer({cameraKeys:[publicKey], guests:true,listHandles:async()=>[],readComment:null,sayFetch:async()=>{throw Error("Unexpected player voice")}});
  const peers=[];
  const until=async test=>{
    for (let i=0;i<180;i++) {if(test())return;await delay(15);}
    assert.fail(String(test));
  };
  let tick;
  try {
    await app.ready;
    app.server.listen(0,"127.0.0.1");
    await once(app.server,"listening");
    async function connect(query=originQuery) {
      const ws=new WebSocket("ws://127.0.0.1:"+app.server.address().port+"/play?"+query);
      const peer={ws,rows:[],receipts:[],send:data=>ws.send(JSON.stringify(data))};
      peers.push(peer);
      ws.on("message",raw=>{
        const m=JSON.parse(raw);
        if (m.type==="said" || m.type==="voiced") peer.rows.push(m);
        if (m.type==="studio-receipt") peer.receipts.push(m.source);
        if (["welcome","studio-ready","beyond"].includes(m.type)) peer[m.type]=m;
      });
      await until(()=>peer.welcome);
      return peer;
    }
    const [reader,eye,guest,player,other,impostor]=await Promise.all([
      connect(originQuery+"&camera=studio-chat"),connect(originQuery+"&camera=tiktok"),connect(),
      connect(originQuery.replace("&watch=1","")),connect(originQuery.replace("&watch=1","")),
      connect(originQuery+"&camera=studio-chat")]);
    assert.ok(player.welcome.seat>=0 && other.welcome.seat>=0);
    assert.equal(reader.welcome.seat,-1);
    assert.equal(reader.welcome.cameraChallenge,undefined);
    const prove=(domain,nonce)=>sign(null,Buffer.from("rax:"+domain+":"+nonce),privateKey).toString("base64");
    const proof={type:"studio-proof",proof:prove("studio-chat",reader.welcome.studioChallenge)};
    impostor.send(proof);
    reader.send(proof);
    await until(()=>reader["studio-ready"]);
    assert.equal(impostor["studio-ready"],undefined);
    const row={type:"studio-comment",source:"twitch",user:"@guest",text:"a fresh line",seat:0,handle:"jeffrey"};
    reader.send(row);
    const pose={type:"tv-eye",pose:[0,2,4,180,0],platforms:platforms.slice(0,3)};
    eye.send({...pose,proof:prove("tiktok",eye.welcome.cameraChallenge)});
    tick=setInterval(()=>eye.send(pose),150);
    await until(()=>guest.beyond?.tvPlatforms?.length===3);
    assert.deepEqual(guest.beyond.tvPlatforms,platforms.slice(0,3));
    reader.send({...row,source:"instagram"}); // The signed eye has not confirmed it yet.
    reader.send({...row,source:"constructor"});
    impostor.send(row);
    guest.send(row);
    eye.send(row);
    await delay(140);
    assert.equal(player.rows.length,0);
    pose.platforms=platforms;
    await until(()=>guest.beyond?.tvPlatforms?.includes("instagram"));
    reader.send({...row,source:"instagram",join:true,text:"+1 👋"});
    for (const [index,source] of platforms.entries()) {
      if (index) await delay(770);
      reader.send({...row,source});
      reader.send({...row,source,text:"duplicate burst"});
      await until(()=>reader.receipts.includes(source));
      await until(()=>player.rows.length===index+1 && other.rows.length===index+1);
      assert.deepEqual(player.rows[index],{type:"said",source,studio:true,seat:-1,
        name:names[index]+" @guest",text:row.text});
    }
    assert.deepEqual(reader.receipts,platforms);
    await delay(770);
    reader.send({...row,user:"p.h.4.g.0.t",text:"hey Ph4G07"});
    await until(()=>player.rows.length===5 && other.rows.length===5);
    assert.equal(player.rows.at(-1).name,"Twitch @___________");
    assert.equal(player.rows.at(-1).text,"hey ______");
    assert.deepEqual(player.rows,other.rows);
    for(const peer of [eye,reader,guest,impostor]) assert.deepEqual(peer.rows,[]);
    clearInterval(tick);
    eye.ws.close();
    await until(()=>!guest.beyond?.tvEye);
    await delay(750);
    reader.send({...row,text:"after camera left"});
    await delay(100);
    assert.equal(player.rows.length,5);
  } finally {
    clearInterval(tick);
    for (const {ws} of peers) ws.close();
    await app.close();
  }
});

test("four source marks with one label each, silent arrivals and ordered speech",async()=>{
  const spoken=[],scroll=new ChatScroll();
  const voice=commentVoice({SpeechSynthesisUtterance:class {constructor(t){this.text=t;}},
    speechSynthesis:{getVoices:()=>[{lang:"en",localService:true}],speak:l=>spoken.push(l),cancel(){}}});
  for(const [i,source] of platforms.entries()) {
    const row={type:"said",source,seat:-1,name:names[i]+" @guest",studio:true,text:"channel "+i};
    const layout=chatLayout(row,36);
    assert.equal(layout.platform,source);
    assert.equal(layout.name.map(g=>g.ch).join(""),"@guest");
    const inks=new Set();
    drawChatLabel({unit:1,rect:(x,y,z,w,h,ink)=>inks.add(ink),text(){}},layout,null,0,0);
    assert.ok(inks.has([0x41f8f9,0xff5a5f,0x9146ff,0xff78c8][i]));
    assert.ok(SYMBOLS[source].every(r=>r.length===10));
    scroll.push(row,true);
    for (const text of ["+1 👋","https://example.com","/voice on"]) voice.say({...row,text},1);
    voice.say(row,1);
  }
  assert.equal(spoken.length,1);
  for(let i=0;i<platforms.length;i++) {
    assert.equal(spoken[i]?.text,"guest says, channel "+i);
    spoken[i].onend();
    await delay(60);
  }
  assert.equal(spoken.length,platforms.length);
  scroll.muteComments();
  assert.equal(scroll.recent.length,0);
});

test("a signed-out TV wall shows stream chat and counts, silently; cameras, films and other guests never do", {timeout:20000}, async () => {
  const {publicKey,privateKey}=generateKeyPairSync("ed25519");
  let reads=0;
  const app=createRaxServer({cameraKeys:[publicKey],guests:false,listHandles:async()=>[],resolveHandleColors:async()=>null,
    verifyIdentity:async token=>({handle:token,sub:"test-"+token}),sayFetch:async()=>{throw Error("Unexpected player voice")},
    readComment:async()=>{reads++;return {bytes:Buffer.alloc(8),voice:{audio:"vox/test",words:[{s:0,e:.2}]}};}});
  const peers=[], prove=(domain,nonce)=>sign(null,Buffer.from("rax:"+domain+":"+nonce),privateKey).toString("base64");
  const until=async test=>{
    for (let i=0;i<240;i++) {if(test())return;await delay(15);}
    assert.fail(String(test));
  };
  let tick, station;
  try {
    await app.ready;
    app.server.listen(0,"127.0.0.1");
    await once(app.server,"listening");
    const host="ws://127.0.0.1:"+app.server.address().port;
    async function connect(query) {
      const ws=new WebSocket(host+"/play?"+query);
      const peer={ws,rows:[],voiced:[],audience:[],receipts:[],send:data=>ws.send(JSON.stringify(data))};
      peers.push(peer);
      ws.on("message",raw=>{
        const m=JSON.parse(raw);
        if (m.type==="said") peer.rows.push(m);
        if (m.type==="voiced") peer.voiced.push(m);
        if (m.type==="stream-audience") peer.audience.push(m.studio);
        if (m.type==="studio-receipt") peer.receipts.push(m.source);
        if (["welcome","studio-ready","presence"].includes(m.type)) peer[m.type]=m;
      });
      await until(()=>peer.welcome);
      return peer;
    }
    const open=originQuery.replace("&watch=1","");
    const [reader,eye,wall,film,guest]=await Promise.all([connect(originQuery+"&camera=studio-chat"),
      connect(originQuery+"&camera=tiktok"),connect(open),connect(originQuery),connect(open)]);
    assert.equal(wall.welcome.seat,-1);
    wall.send({type:"stream-wall",on:true});
    film.send({type:"stream-wall",on:true});
    await until(()=>wall.audience.length===1);
    assert.equal(wall.audience[0],null);
    // The signed station's counts reach the wall when they change, not every report.
    let studio={tiktok:1234,twitch:null,instagram:7};
    station=new WebSocket(host+"/tv");
    station.on("message",raw=>{
      const m=JSON.parse(raw);
      if (m.type==="tv-challenge") station.send(JSON.stringify({type:"tv-auth",proof:prove("tv-control",m.nonce)}));
      else if (m.type==="tv-presence") station.send(JSON.stringify({type:"tv-status",phase:"live",chat:"incoming",studio}));
    });
    await until(()=>wall.audience.at(-1)?.tiktok===1234);
    assert.deepEqual(wall.audience.at(-1),{tiktok:1234,twitch:null,instagram:7});
    studio={tiktok:1300,twitch:7};
    await until(()=>wall.audience.at(-1)?.twitch===7);
    const join=await connect(originQuery);
    join.send({type:"stream-counts",on:true});
    await until(()=>join.audience.length===1);
    assert.deepEqual(join.audience[0],studio);
    const heard=wall.audience.length;
    await delay(2200);
    assert.equal(wall.audience.length,heard);
    // Only a stream comment with no seat to hear it: shown on the wall, never voiced.
    reader.send({type:"studio-proof",proof:prove("studio-chat",reader.welcome.studioChallenge)});
    await until(()=>reader["studio-ready"]);
    const pose={type:"tv-eye",pose:[0,2,4,180,0],platforms:["tiktok","twitch"]};
    eye.send({...pose,proof:prove("tiktok",eye.welcome.cameraChallenge)});
    tick=setInterval(()=>eye.send(pose),150);
    await delay(200);
    reader.send({type:"studio-comment",source:"tiktok",user:"luna",text:"hi from the couch"});
    await until(()=>wall.rows.length===1 && reader.receipts.length===1);
    assert.deepEqual(wall.rows[0],{type:"said",source:"tiktok",studio:true,seat:-1,name:"TikTok @luna",text:"hi from the couch"});
    assert.equal(reads,0);
    // A seat still hears it. The wall keeps the text and never the voice.
    const player=await connect(open+"&account=1");
    player.send({type:"account",accessToken:"sue"});
    await until(()=>player.presence?.self?.signedIn && player.presence.self.seat>=0);
    await delay(750);
    reader.send({type:"studio-comment",source:"twitch",user:"bird",text:"try the blue ramp"});
    await until(()=>player.voiced.length===1 && wall.rows.length===2);
    assert.equal(reads,1);
    assert.ok(player.rows.at(-1).lineId && player.rows.at(-1).voiceId);
    assert.deepEqual(wall.rows[1],{type:"said",source:"twitch",studio:true,seat:-1,name:"Twitch @bird",text:"try the blue ramp"});
    await delay(100);
    assert.equal(wall.voiced.length,0);
    for (const peer of [film,guest,eye,reader]) assert.deepEqual([peer.rows,peer.audience],[[],[]]);
    // The station ending clears the counts. A wall that is switched off hears nothing more.
    station.close();
    await until(()=>wall.audience.at(-1)===null && join.audience.at(-1)===null);
    assert.deepEqual(join.rows,[]);
    assert.deepEqual(join.voiced,[]);
    wall.send({type:"stream-wall",on:false});
    await delay(750);
    reader.send({type:"studio-comment",source:"tiktok",user:"luna",text:"one more"});
    await until(()=>player.rows.length===2);
    await delay(100);
    assert.equal(wall.rows.length,2);
  } finally {
    clearInterval(tick);
    station?.terminate();
    for (const {ws} of peers) ws.close();
    await app.close();
  }
});

test("the wall keeps one object until a line or count changes, and falls back to the camera's services", () => {
  assert.equal(wallCounts([1]),null);
  assert.deepEqual(wallCounts({tiktok:3,twitch:-1,instagram:9,other:2}),{tiktok:3,twitch:null,instagram:9});
  const wall=streamWall(), log=[];
  assert.equal(wall.read(log,0,null),null);
  const camera=wall.read(log,0,["tiktok","instagram"]);
  assert.deepEqual(camera.channels.map(c=>[c.platform,c.value]),[["tiktok",null],["instagram",null]]);
  wall.audience({tiktok:5});
  assert.deepEqual(wall.read(log,0,["tiktok","twitch"]).channels.map(c=>[c.platform,c.value]),[["tiktok","5"],["twitch",null]]);
  wall.audience({tiktok:12,youtube:0,twitch:3,instagram:2});
  const counted=wall.read(log,0,["tiktok"]);
  assert.deepEqual(counted.channels.map(c=>c.value),["12","0","3","2"]);
  for (let i=0;i<WALL_LINES+2;i++) log.push({at:i*1000,source:"tiktok",name:"TikTok @v"+i,text:"line "+i,seat:-1});
  const full=wall.read(log,8000,null);
  assert.equal(full.lines.length,WALL_LINES);
  assert.equal(full.lines.at(-1),log.at(-1));
  assert.equal(wall.read(log,8500,null),full);
  assert.equal(wall.read(log,WALL_MS+2500,null).lines.length,WALL_LINES-1);
  wall.audience(null);
  assert.equal(wall.read(log,WALL_MS+8000,null),null);
});
