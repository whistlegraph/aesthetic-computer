import test from "node:test";
import assert from "node:assert/strict";
import { switchRequest, switchResult } from "./live-switch.mjs";
import { validateRequest } from "./studio-switch.mjs";

test("the game's channels become one of the three shows the operator can put on",()=>{
  const on=(channels,minutes=30)=>switchRequest({action:"on",channels,minutes});
  assert.deepEqual(on(["tiktok"]),{target:"live",action:"on",minutes:30,rentGpu:true,only:"tiktok"});
  assert.deepEqual(on(["twitch","tiktok","youtube"]),{target:"live",action:"on",minutes:30,rentGpu:true,instagram:false});
  assert.deepEqual(on(["tiktok","youtube","twitch","instagram"]),{target:"live",action:"on",minutes:30,rentGpu:true});
  for(const request of [on(["tiktok"]),on(["tiktok","youtube","twitch"]),on(["tiktok","youtube","twitch","instagram"]),
      switchRequest({action:"check",channels:["tiktok"]}),switchRequest({action:"off"}),switchRequest({action:"status"})])
    assert.deepEqual(validateRequest(request),request);
  for(const channels of [["youtube"],["instagram"],["tiktok","instagram"],[],undefined]) assert.equal(on(channels),null);
  assert.equal(switchRequest({action:"rent"}),null);
  assert.throws(()=>validateRequest(on(["tiktok"],200)));
  assert.throws(()=>validateRequest({...on(["tiktok"]),title:"raX"}));
});

test("only a state, a reason, channels and time left go back to the game",()=>{
  const show={action:"on",channels:["tiktok"],minutes:30};
  assert.deepEqual(switchResult(4,show,{ok:true,target:"live",state:"accepted",minutes:30,hourlyUSD:0.76,
    channels:{tiktok:"live-key"}}),{type:"tv-show-result",id:4,ok:true,state:"accepted",channels:["tiktok"]});
  assert.deepEqual(switchResult(5,show,{ok:false,error:"seat-connection-lost-check-status"}),
    {type:"tv-show-result",id:5,ok:false,error:"seat-connection-lost-check-status"});
  assert.deepEqual(switchResult(6,show,{ok:false,error:"rm -rf /"}),
    {type:"tv-show-result",id:6,ok:false,error:"request-failed-check-status"});
  assert.deepEqual(switchResult(7,{action:"status"},{ok:true,state:"running",only:"tiktok",
    remote:{until:new Date(600000).toISOString(),name:"private"},operator:{active:false}},0),
    {type:"tv-show-result",id:7,ok:true,state:"running",channels:["tiktok"],left:600});
  assert.deepEqual(switchResult(8,{action:"status"},{ok:true,state:"running",
    operator:{active:true,until:new Date(60000).toISOString(),twitch:false,links:{youtube:"x"},
      relay:{youtube:true,twitch:true,tiktok:false}}},0),
    {type:"tv-show-result",id:8,ok:true,state:"running",channels:["tiktok","youtube","twitch"],left:60});
  assert.deepEqual(switchResult(9,{action:"off"},{ok:true,state:"off",operator:{active:false}}),
    {type:"tv-show-result",id:9,ok:true,state:"off"});
});
