import test from "node:test";
import assert from "node:assert/strict";
import { activation, authorize, refresh, verifyPair } from "./studio-twitch-login.mjs";

const id="c".repeat(30), code="AB12XY90", scope="channel:manage:broadcast";
const uri="https://www.twitch.tv/activate?device-code="+code;
const issued={access_token:"a".repeat(30),refresh_token:"r".repeat(30),token_type:"bearer",expires_in:14400};
const validated={client_id:id,login:"whistlegraph",user_id:"42",expires_in:14399,scopes:[scope]};
const device={device_code:"d".repeat(28),user_code:code,verification_uri:uri,expires_in:300,interval:5};

test("only the Twitch activation page for the supplied device is opened",()=>{
  for(const url of [uri,uri+"&public=true"])assert.equal(activation(url,code),url);
  for(const url of [uri.replace("https:","http:"),uri.replace(".tv/",".tv.example.org/"),
    uri.replace("www","guest@www"),uri.replace("activate","other"),uri+"#next",
    uri+"&public=false",uri+"&device-code="+code,uri+"&next=https://example.org",
    uri+"&public=true&public=true",uri.replace(code,""),uri.replace(code,"ANOTHER1")])
    assert.throws(()=>activation(url,code));
});

test("public device flow waits through pending and slow_down then validates the broadcaster",async()=>{
  let now=0;
  const waits=[],shown=[],polls=["authorization_pending","slow_down"];
  const request=async(url,opts)=>{
    assert.equal(opts.redirect,"error");
    assert.equal(url.startsWith("https://id.twitch.tv/oauth2/"),true);
    assert.ok(!url.includes(issued.access_token));
    if(url.endsWith("/validate")){
      assert.equal(opts.headers.Authorization,"OAuth "+issued.access_token);
      return Response.json(validated);
    }
    assert.equal(opts.method,"POST");
    const body=Object.fromEntries(opts.body);
    if(url.endsWith("/device")){
      assert.deepEqual(body,{client_id:id,scopes:scope});
      return Response.json(device);
    }
    assert.ok(url.endsWith("/token"));
    assert.deepEqual(body,{client_id:id,scopes:scope,device_code:device.device_code,
      grant_type:"urn:ietf:params:oauth:grant-type:device_code"});
    return polls.length?Response.json({message:polls.shift()},{status:400}):Response.json(issued);
  };
  const pair=await authorize(id,url=>shown.push(url),{request,now:()=>now,wait:ms=>{now+=ms;waits.push(ms);}});
  assert.deepEqual(shown,[uri]);
  assert.deepEqual(waits,[5000,5000,10000]);
  assert.deepEqual(pair,{id:"42",clientId:id,token:issued.access_token,refresh:issued.refresh_token,
    expires:now+validated.expires_in*1000});
});

test("denied, expired or mismatched device requests never yield a grant",async()=>{
  for(const patch of [{user_code:"ZXY00000"},{expires_in:4},{interval:0},{verification_uri:"https://example.org/"},{}]){
    let now=0,calls=0;
    await assert.rejects(authorize(id,()=>{},{
      request:async()=>++calls===1?Response.json({...device,...patch}):Response.json({message:"access_denied"},{status:400}),
      now:()=>now,wait:ms=>{now+=ms;}
    }));
    assert.equal(calls,Object.keys(patch).length?1:2);
  }
  await assert.rejects(authorize("not an id",()=>assert.fail(),{request:()=>assert.fail()}));
});

test("a token pair must be valid for the exact app, user, scope and maximum show length",async()=>{
  for(const patch of [{login:"other"},{client_id:"other"},{user_id:"0"},{expires_in:120*60},
      {scopes:[]},{scopes:[scope,"channel:read:stream_key"]},{scopes:["user:read:email"]}]){
    await assert.rejects(verifyPair(issued,id,async()=>Response.json({...validated,...patch})));
  }
  for(const patch of [{refresh_token:""},{access_token:"bad\nvalue"},{token_type:"Basic"},{expires_in:7000}])
    await assert.rejects(verifyPair({...issued,...patch},id,async()=>Response.json(validated)));
  await assert.rejects(verifyPair(issued,id,async()=>new Response(null,{status:401})));
});

test("a rotated grant replaces both tokens and cannot change the broadcaster",async()=>{
  const saved={id:"42",clientId:id,refresh:"old".repeat(11)};
  const request=async(url,opts)=>{
    if(url.endsWith("/validate"))return Response.json(validated);
    assert.equal(url,"https://id.twitch.tv/oauth2/token");
    assert.deepEqual(Object.fromEntries(opts.body),{grant_type:"refresh_token",client_id:id,refresh_token:saved.refresh});
    return Response.json(issued);
  };
  const pair=await refresh(saved,request);
  assert.equal(pair.refresh,issued.refresh_token);
  assert.notEqual(pair.refresh,saved.refresh);
  assert.equal(pair.token,issued.access_token);
  await assert.rejects(refresh({...saved,id:"43"},request));
});
