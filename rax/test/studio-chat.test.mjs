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

const platforms=["tiktok","youtube","twitch"];
const names=["TikTok","YouTube","Twitch"];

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
    const pose={type:"tv-eye",pose:[0,2,4,180,0],platforms};
    eye.send({...pose,proof:prove("tiktok",eye.welcome.cameraChallenge)});
    tick=setInterval(()=>eye.send(pose),150);
    await until(()=>guest.beyond?.tvPlatforms?.length===3);
    assert.deepEqual(guest.beyond.tvPlatforms,platforms);
    reader.send({...row,source:"instagram"});
    impostor.send(row);
    guest.send(row);
    eye.send(row);
    await delay(140);
    assert.equal(player.rows.length,0);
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
    await until(()=>player.rows.length===4 && other.rows.length===4);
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
    assert.equal(player.rows.length,4);
  } finally {
    clearInterval(tick);
    for (const {ws} of peers) ws.close();
    await app.close();
  }
});

test("three source marks with one label each, silent arrivals and ordered speech",async()=>{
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
    assert.ok(inks.has([0x41f8f9,0xff5a5f,0x9146ff][i]));
    assert.ok(SYMBOLS[source].every(r=>r.length===10));
    scroll.push(row,true);
    for (const text of ["+1 👋","https://example.com","/voice on"]) voice.say({...row,text},1);
    voice.say(row,1);
  }
  assert.equal(spoken.length,1);
  for(let i=0;i<3;i++) {
    assert.equal(spoken[i]?.text,"guest says, channel "+i);
    spoken[i].onend();
    await delay(60);
  }
  assert.equal(spoken.length,3);
  scroll.muteComments();
  assert.equal(scroll.recent.length,0);
});
