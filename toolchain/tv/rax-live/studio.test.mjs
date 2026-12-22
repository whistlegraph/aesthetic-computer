import test from "node:test";
import assert from "node:assert/strict";
import { createHash } from "node:crypto";
import { readFile, mkdtemp, rm, stat } from "node:fs/promises";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { freshRows, speakable } from "./studio-chat.mjs";
import { twitchLine } from "./studio-listeners.mjs";
import { createShow, dedicatedStream, transition, youtubeRow } from "./studio-youtube.mjs";
import { currentViewers, pictureSize, receiving, skipsYoutube, studioMinutes, streamInfo } from "./studio-control.mjs";
import { studioSession } from "./studio.mjs";
import { visitingPlayer, patchHandles } from "./live-overlay.mjs";

test("studio starts only on an explicit timed command, isolates a private show",async()=>{
  assert.equal(studioSession(undefined),null);
  for (const bad of ["",".","x".repeat(20),"a".repeat(20)+"; echo foo","a".repeat(21)])
    assert.throws(()=>studioSession(bad));
  assert.match(studioSession("a".repeat(20)).command,/studio\.py live$/);
  assert.equal(studioMinutes("45m"),45);
  for (const s of ["24h","1m","0m","-2m","121m","45","1h"]) assert.throws(()=>studioMinutes(s));
  for (const args of [["studio"],["studio","45m"],["studio","--publish","123m"],["studio-stop","no"],
       ["studio-stop","--youtube","now"],["studio","--publish","until-cut","--rent-gpu","--instagram"],
       ["studio","--publish","3m","--station","--instagram"],["studio-check","--instagram"]])
    await assert.rejects(promisify(execFile)(join(import.meta.dirname,"rax-tv"),args),e=>e.code===2);
  // Only YouTube can sit a show out, and only a saved-input show can do without it.
  assert.equal(skipsYoutube(undefined),false);
  assert.equal(skipsYoutube(""),false);
  assert.equal(skipsYoutube("youtube"),true);
  for (const bad of ["twitch","tiktok","youtube,twitch","YouTube","1"]) assert.throws(()=>skipsYoutube(bad));
  for (const [skip,args] of [["twitch",["studio","--publish","45m","--rent-gpu"]],["youtube",["studio","--publish","45m"]]])
    await assert.rejects(promisify(execFile)(join(import.meta.dirname,"rax-tv"),args,
      {env:{...process.env,RAX_TV_SKIP:skip}}),e=>e.code===2 && /RAX_TV_SKIP/.test(e.stdout));
  // Every show carries the bowl's radio. The camera loads the game's mixer as it is,
  // and the game mixes the tower and the public wrists for a live camera.
  const mixer=await readFile(new URL("../../../rax/sfx.mjs",import.meta.url),"utf8");
  assert.match(mixer,/^\s*roomRadio\(speaker,[^\n{]+\{$/m);
  const camera=await readFile(new URL("./full-client.mjs",import.meta.url),"utf8");
  assert.match(camera,/installGameAudio\(page, sound\);/);
  assert.doesNotMatch(camera,/studioSound/);
  const game=await readFile(new URL("../../../rax/client.mjs",import.meta.url),"utf8");
  assert.match(game,/globalThis\.liveQR && watchOnly && room === STAGE\) \{\s*liveRadios\(sfx,/);
});

test("studio status shows only fresh per-platform counts and keeps zero distinct from unknown",()=>{
  const at=45500;
  const sample={at,studio:{tiktok:0,twitch:2,youtube:null,instagram:4,other:99},chat:"discard"};
  assert.deepEqual(currentViewers(sample,at+14999),{tiktok:0,twitch:2,youtube:null,instagram:4});
  assert.deepEqual(currentViewers({at,studio:{youtube:-1,twitch:"3",tiktok:1e9}},at),
    {tiktok:null,twitch:null,youtube:null});
  for(const row of [null,{at},{at,studio:[]},{...sample,at:at+1},{...sample,at:at-15000}])
    assert.equal(currentViewers(row,at),null);
});

test("only current public IRC and YouTube text becomes a guest voice",()=>{
  const now=Date.now();
  const line="@id=aaaaaaaa-aaaa-bbbb-cccc-111111111111;tmi-sent-ts="+now+
    " :guest!guest@guest.tmi.twitch.tv PRIVMSG #whistlegraph :a blue bowl";
  assert.equal(twitchLine(line.replace("#whistlegraph","#another")),undefined);
  assert.equal(twitchLine(line.replace("PRIVMSG","WHISPER")),undefined);
  assert.equal(twitchLine(line,now+25000),undefined);
  const entry={id:"unique",authorDetails:{displayName:"@guest"},snippet:{
    type:"textMessageEvent",publishedAt:new Date(now).toISOString(),textMessageDetails:{messageText:"a blue bowl"}}};
  assert.equal(youtubeRow(entry,now+1000,now),undefined);
  assert.equal(youtubeRow({...entry,snippet:{...entry.snippet,type:"messageDeletedEvent"}},now-500,now),undefined);
  const fresh=freshRows(()=>now);
  const twitch=twitchLine(line), youtube=youtubeRow(entry,now-500,now);
  for(const row of [twitch,youtube,{source:"instagram",user:"guest",text:"a blue bowl",at:now},{source:"tiktok",user:"guest",text:"a blue bowl",at:now}]) {
    const actual=fresh({...row,hostId:"fake",handle:"jeffrey",seat:3,colors:["pink"]});
    assert.equal(actual.source,row.source);
    assert.equal(actual.user,"guest");
    assert.ok(speakable(actual));
    assert.equal(actual.seat,undefined);
    assert.equal(actual.handle,undefined);
    assert.equal(actual.hostId,undefined);
    assert.equal(fresh(row),undefined);
  }
  assert.equal(fresh({user:"guest",source:"other",text:"hi",at:now}),undefined);
  assert.equal(fresh({user:"test",source:"youtube",at:now-21000,text:"old"}),undefined);
  for (const text of ["+1 👋","www.example.com","/voice on","<speak>bad</speak>","!add","_____"])
    assert.equal(speakable({text}),false);
});

test("portrait name follows only the filmed player, with no alternate identity or overlay",async()=>{
  const source=await readFile(new URL("../../../rax/view.mjs",import.meta.url),"utf8");
  const patched=patchHandles(source);
  assert.match(patched,/liveRadius/);
  assert.doesNotMatch(patched,/const band = 0x100f1d/);
  assert.match(patched,/drawWorldLabel\(member/);
  assert.match(patched,/finally \{ projector.worldOnly = worldOnly/);
  assert.match(patched,/liveCamera \|\| t.spans \|\| paperHandle/);
  assert.equal(patchHandles("changed"),"changed");
  const tag={at:{},seat:2}, station={host:1,subject:2}, members=[{seat:2,role:"player",handle:"free"}];
  assert.ok(visitingPlayer(tag,station,members));
  for (const extra of [{seat:1},{pop:true},{departure:true},{label:"external"},{at:null}])
    assert.ok(!visitingPlayer({...tag,...extra},station,members));
  assert.ok(!visitingPlayer(tag,station,[]));
  assert.ok(!visitingPlayer(tag,station,members,false,false,true));
  assert.ok(!visitingPlayer(tag,{host:2,subject:2},members,true));
});

test("VPS health requires a fresh feed of the right shape for each destination",()=>{
  const tall={video:11,audio:20,age:.1,width:720,height:1280};
  const wide={...tall,width:1280,height:720};
  const h={at:9000,youtube:wide,twitch:wide,tiktok:tall};
  assert.equal(pictureSize(wide),"1280x720");
  assert.equal(pictureSize(tall),"720x1280");
  for (const row of [null,{}, {...wide,width:"1280"}, {...tall,height:-1}])
    assert.equal(pictureSize(row),null);
  for (const name of ["youtube","twitch","tiktok"]) {
    assert.equal(receiving(h,name,9100,"vps"),true);
    const swapped={...h,[name]:name==="tiktok"?wide:tall};
    assert.equal(receiving(swapped,name,9100,"vps"),false);
    assert.equal(receiving(h,name,9100,"gpu"),true);
    assert.equal(receiving(swapped,name,9100,"gpu"),false);
    assert.equal(receiving(swapped,name,9100,"local"),true);
  }
});

test("active relay health needs fresh media in each output",()=>{
  const h={at:9000,youtube:{video:11,audio:22,age:.2},twitch:{video:20,audio:0,age:.05}};
  assert.equal(receiving(h,"youtube",9100),true);
  assert.equal(receiving(h,"twitch",9100),false);
  assert.equal(receiving(h,"tiktok",9100),false);
  assert.equal(receiving(h,"youtube",17000),false);
  assert.equal(receiving({...h,youtube:{video:1,audio:1,age:null}},"youtube",9100),false);
});

test("only a verified dedicated input is bound and only the requested event can transition",async t=>{
  const dir=await mkdtemp(join(tmpdir(),"rax-studio-"));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const file=join(dir,"event");
  const streamId="input",channelId="channel",id="test-event0";
  let name="raX", other=false,auto=false,health="bad",lifecycle="ready",writes=0;
  const api=async(resource,params,method,body)=>{
    if(resource==="liveStreams") return {items:[{id:streamId,snippet:{title:name},contentDetails:{isReusable:true},
      status:{streamStatus:params.id?"active":"inactive",healthStatus:{status:health}},
      cdn:{ingestionInfo:{streamName:"fake-input"}}}]};
    if(resource==="liveBroadcasts" && params.broadcastStatus) return {items:params.broadcastStatus==="upcoming"?
      [{status:{privacyStatus:"private"},contentDetails:{boundStreamId:streamId,enableAutoStart:auto}}]:[]};
    if(resource==="liveBroadcasts" && method==="POST") {
      assert.equal(body.snippet.title,"raX");
      assert.ok(body.snippet.description.includes("#InteractiveArt"));
      assert.equal(body.contentDetails.enableAutoStart,false);
      writes++;
      return {id};
    }
    const b={id,snippet:{channelId},status:{lifeCycleStatus:lifecycle,privacyStatus:"public"},
      contentDetails:{boundStreamId:other?"other":streamId,enableAutoStart:false,enableAutoStop:false}};
    if(resource==="liveBroadcasts/bind") {assert.equal(params.streamId,streamId);return b;}
    if(resource==="liveBroadcasts/transition") {assert.equal(params.id,id);writes++;return {status:{lifeCycleStatus:params.broadcastStatus}};}
    return {items:[b]};
  };
  const digest=createHash("sha256").update("fake-input").digest("hex");
  await assert.rejects(dedicatedStream(api,"wrong"));
  name="default";await assert.rejects(dedicatedStream(api,digest));
  name="raX";auto=true;await assert.rejects(dedicatedStream(api,digest));
  auto=false;assert.equal(await dedicatedStream(api,digest),streamId);
  const options={...streamInfo,streamId,channelId};
  const event=await createShow(api,file,options);
  assert.equal((await stat(file)).mode & 0o777,0o600);
  await assert.rejects(createShow(api,file,options));
  assert.equal(await transition(api,event,"live"),"ready");
  assert.equal(writes,1);
  health="good";assert.equal(await transition(api,event,"live"),"live");
  lifecycle="live";other=true;await assert.rejects(transition(api,event,"complete"));
  other=false;assert.equal(await transition(api,event,"complete"),"complete");
  assert.equal(writes,3);
});
