import test from "node:test";
import assert from "node:assert/strict";
import { twitchClient } from "./studio-twitch.mjs";

const account={clientId:"demo",token:"fixture",key:"live_234_testfixture"};
const brand={title:"raX Splash Party",tags:["Art","Multiplayer"]};
function fake(){
  const grant={client_id:"demo",user_id:"234",login:"whistlegraph",
    scopes:["channel:manage:broadcast","channel:read:stream_key"],expires_in:8000};
  const state={grant,validated:0,now:0,writes:0,key:account.key};
  const request=async(raw,opts)=>{
    const url=new URL(raw);
    assert.equal(opts.redirect,"error");
    assert.ok(!raw.includes(account.token));
    assert.ok(!raw.includes(account.key));
    if(url.origin==="https://id.twitch.tv"){
      state.validated++;
      assert.equal(opts.headers.Authorization,"OAuth "+account.token);
      return Response.json(grant);
    }
    assert.equal(url.origin,"https://api.twitch.tv");
    assert.equal(opts.headers["Client-Id"],account.clientId);
    assert.equal(opts.headers.Authorization,"Bearer "+account.token);
    if(url.pathname==="/helix/streams"){
      assert.equal(url.searchParams.get("user_id"),"234");
      return Response.json({data:state.live?[state.live]:[]});
    }
    if(url.pathname==="/helix/games"){
      assert.equal(url.searchParams.get("name"),"Art");
      return Response.json({data:[{id:"98",name:"Art"}]});
    }
    assert.equal(url.searchParams.get("broadcaster_id"),"234");
    if(url.pathname==="/helix/streams/key")return Response.json({data:[{stream_key:state.key}]});
    assert.equal(url.pathname,"/helix/channels");
    if(opts.method==="PATCH"){
      state.writes++;
      state.channel=JSON.parse(opts.body);
      assert.deepEqual(state.channel,{...brand,game_id:"98"});
      return new Response(null,{status:204});
    }
    return Response.json({data:[{broadcaster_id:"234",broadcaster_login:"whistlegraph",...state.channel}]});
  };
  state.open=()=>twitchClient(account,request,()=>state.now);
  return state;
}

test("Helix checks ownership without changing the channel and verifies the requested title on publish",async()=>{
  const s=fake(),client=await s.open();
  assert.deepEqual(await client.preflight(),{metadata:true,verifiedKey:true});
  assert.equal(s.writes,0);
  assert.equal(await client.update(brand),true);
  assert.equal(s.writes,1);
  s.live={type:"live",user_login:"whistlegraph",user_id:"234",viewer_count:0};
  assert.deepEqual(await client.sample(),{viewers:0});
  assert.deepEqual(await client.status(),{helix:true,metadata:true,live:true,viewers:0,
    title:brand.title,category:undefined,tags:brand.tags});
  await assert.rejects(()=>client.update(brand));
  assert.equal(s.writes,1);
  s.now+=3600000;
  s.grant.user_id="456";
  await assert.rejects(()=>client.sample());
  assert.equal(s.validated,2);
});

test("Helix rejects an unrelated user, client, expired token, key or existing live before a write",async()=>{
  for(const bad of [{user_id:"123"},{client_id:"other"},{login:"another"},{expires_in:0}]){
    const s=fake();Object.assign(s.grant,bad);
    await assert.rejects(()=>s.open());
  }
  const s=fake(),client=await s.open();
  s.key="other";
  await assert.rejects(()=>client.preflight());
  s.key=account.key;
  s.live={type:"live",user_login:"whistlegraph",user_id:"234",viewer_count:2};
  await assert.rejects(()=>client.preflight());
  assert.equal(s.writes,0);
});

test("a read-only grant leaves the Twitch title and input alone",async()=>{
  const s=fake();
  s.grant.scopes=[];
  const client=await s.open();
  assert.deepEqual(await client.preflight(),{metadata:false,verifiedKey:false});
  assert.equal(await client.update(brand),false);
  assert.equal(s.writes,0);
});

test("the device grant updates the listing without requesting the stream key",async()=>{
  const s=fake();
  s.grant.scopes=["channel:manage:broadcast"];
  s.key="must not read this";
  const client=await s.open();
  assert.deepEqual(await client.preflight(),{metadata:true,verifiedKey:false});
  await client.update(brand);
  assert.equal(s.writes,1);
  assert.equal((await client.status()).live,false);
});
