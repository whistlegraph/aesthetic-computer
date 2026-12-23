import test from "node:test";
import assert from "node:assert/strict";
import { EventEmitter } from "node:events";
import { instagramTarget, graph, liveApi, producer, instagramUrl, joinInstagram,
  runInstagram, endInstagram } from "./studio-instagram.mjs";
import { instagramComments } from "./studio-instagram-chat.mjs";
import { freshRows } from "./studio-chat.mjs";
import { audienceState } from "./studio-audience.mjs";
import { receiving } from "./studio-control.mjs";

const account = "12345678", id = "987654321";
const url = "rtmps://live-upload.instagram.com:443/rtmp/";
const key = "12345.example?sig=sample-key";
const profile = {username:"whistlegraph",id:account,user_id:account,followers_count:1500};
const show = (mode = "api") => ({mode:"gpu",session:"a".repeat(20),saved:true,published:true,
  until:Date.now()+90000,instagram:{mode,title:"raX",phase:"requested"}});
function harness(client) {
  const calls = [], saves = [], counts = audienceState(), ctrl = new AbortController();
  const options = {client,events:new EventEmitter(),signal:ctrl.signal,log:()=>{},
    save:async value => {saves.push(structuredClone(value));},
    receiving:async () => true,
    audience:value => counts.update("instagram",value),
    remote:async (command,input) => {
      assert.ok(!command.includes(key));
      if (input) assert.deepEqual(JSON.parse(input),[url,key]);
      calls.push(command);
    },
    wait:async (test,ms,signal) => {
      signal.throwIfAborted();
      assert.ok(await test(), "condition failed");
    }};
  return {calls,saves,counts,ctrl,options};
}

function apiSetup() {
  const mutations = [];
  const row = {id,live_status:"PREVIEW",live_title:"raX",live_url:instagramUrl,
    ingest_state:"RECEIVING",ingest_is_ready_to_start:true,ingest_video_width:720,
    ingest_video_height:1280,ingest_last_heartbeat_time:Math.floor(Date.now()/1000),
    current_live_viewer_count:3};
  const config = {profile:{...profile},active:[],page:{data:[]},row};
  async function call(path, params, post) {
    if (post) {
      mutations.push([path,{...params}]);
      if (path === account+"/live_media") {
        config.active = [row];
        return {id,status:"preview",ingest_url:url,ingest_key:key};
      }
      assert.equal(path,id);
      assert.ok(["started","ended"].includes(params.status));
      row.live_status = params.status === "started" ? "STARTED" : "STOPPED";
      return {success:true};
    }
    if (path === "me") return {instagram_business_account:{id:account}};
    if (path === account) return config.profile;
    if (path === account + "/live_media") return {data:config.active};
    if (path === id + "/comments") return config.page;
    assert.equal(path,id);
    return row;
  }
  return {...harness(liveApi(call)), config, mutations};
}

test("fixed provider origins, bearer headers, no redirects, no comment writes or error bodies", async () => {
  const calls = [];
  for (const mode of ["api","producer"]) {
    const request = graph("synthetic",mode,async (url,opts)=>{
      assert.equal(url.origin,mode==="api" ? "https://graph.facebook.com" : "https://graph.instagram.com");
      assert.ok(!url.href.includes("synthetic"));
      assert.equal(opts.headers.Authorization,"Bearer synthetic");
      assert.equal(opts.redirect,"error");
      calls.push(opts.method);
      return {ok:true,json:async()=>({error:{message:key}})};
    });
    await assert.rejects(request(id+"/comments",{fields:"id"}),error=>!error.message.includes(key));
    await assert.rejects(request(id+"/comments",{message:"hi"},true));
    await assert.rejects(request("https://example.invalid",{}));
    if (mode==="producer") await assert.rejects(request(id,{status:"started"},true));
  }
  assert.deepEqual(calls,["GET","GET"]);
  for (const pair of [["rtmp://live-upload.instagram.com/rtmp/",key],[url+"extra/",key],
       [url,"bad/../key"],["rtmps://live-upload.instagram.com.example.net:443/rtmp/",key],
       ["rtmps://edgetee-upload-west.xx.fbcdn.net.invalid:443/rtmp/",key],
       ["rtmps://edgetee-upload-west.xx.fbcdn.net:443/rtmp/extra/",key],
       ["rtmps://edgetee-upload-west.xx.fbcdn.net@elsewhere.example:443/rtmp/",key],
       [url,key+"\n"]]) assert.throws(()=>instagramTarget(...pair));
  const edge="rtmps://edgetee-upload-west-1.xx.fbcdn.net:443/rtmp/";
  assert.deepEqual(instagramTarget(edge,key),[edge,key]);
});

test("native lifecycle binds the private input to one broadcast and confirms live before the badge", async () => {
  const {calls,options,saves,mutations} = apiSetup();
  const s = show();
  await joinInstagram(s,options);
  assert.equal(s.instagram.phase,"live");
  assert.equal(s.instagram.account,account);
  assert.equal(s.instagram.id,id);
  assert.deepEqual(await options.client.sample(s.instagram),{status:"STARTED",viewers:3});
  assert.ok(saves.find(row=>row.instagram.phase==="preparing" && row.instagram.id === id));
  assert.ok(!JSON.stringify(saves).includes(key));
  assert.equal(calls.length,2);
  assert.match(calls[0],/umask 077.*instagram\.go/);
  assert.match(calls[1],/touch instagram\.public/);
  await endInstagram(s,options.remote,options.client);
  await endInstagram(s,options.remote,options.client);
  assert.equal(s.instagram.phase,"ended");
  assert.deepEqual(mutations,[[account+"/live_media",{title:"raX",is_practice:"false"}],
    [id,{status:"started"}],[id,{status:"ended"}]]);
  assert.match(calls.at(-1),/instagram\.stop/);
});

test("wrong profile, busy account, unbounded or ending show make no preview",async()=>{
  for (const condition of ["username","eligibility","occupied","unbounded","cutoff","not live","cancel"]) {
    const {options,config,mutations,ctrl,calls} = apiSetup();
    const s=show();
    if(condition==="username")config.profile.username="another";
    if(condition==="eligibility")config.profile.followers_count=200;
    if(condition==="occupied")config.active=[config.row];
    if(condition==="unbounded")s.until=null;
    if(condition==="cutoff")s.until=Date.now()+3000;
    if(condition==="not live")s.published=false;
    if(condition==="cancel")ctrl.abort();
    await assert.rejects(joinInstagram(s,options));
    assert.deepEqual(mutations,[]);
    assert.deepEqual(calls,[]);
  }
});

test("a frozen preview, wrong dimensions, muted input or a missing relay cannot be started",async()=>{
  for (const bad of [{ingest_last_heartbeat_time:1},{ingest_video_height:720},{ingest_video_width:1280},
       {ingest_is_ready_to_start:false},{ingest_state:"AWAITING_INGEST"},{relay:false}]) {
    const {options,config,mutations,calls}=apiSetup();
    Object.assign(config.row,bad);
    if (bad.relay===false) options.receiving=async()=>false;
    const s=show();
    await assert.rejects(joinInstagram(s,options));
    assert.equal(s.instagram.phase,"unconfirmed");
    assert.ok(!calls.some(cmd=>cmd.includes("instagram.public")));
    await endInstagram(s,options.remote,options.client);
    assert.deepEqual(mutations.map(m=>m[1].status),[undefined,"ended"]);
  }
  const media = {video:30,audio:55,age:.2,width:720,height:1280};
  for (const bad of [{width:1280},{audio:0},{age:4}])
    assert.equal(receiving({at:100,instagram:{...media,...bad}},"instagram",100,"gpu"),false);
  assert.equal(receiving({at:100,instagram:media},"instagram",100,"gpu"),true);
});

test("shutdown cannot end another account's broadcast, even if the journal has its ID",async()=>{
  const {options,config,calls,mutations} = apiSetup();
  const s=show();
  await joinInstagram(s,options);
  config.active = [{id:"11111111",live_status:"STARTED"}];
  await assert.rejects(endInstagram(s,options.remote,options.client));
  assert.match(calls.at(-1),/instagram\.stop/);
  assert.equal(mutations.length,2);
});

function producerSetup() {
  const config = {status:"PREVIEW", room:null, canStart:true, match:true, media:[]};
  const actions = [];
  const window = {xid:"0x10000001",pid:40};
  const client = producer(async (path, _, post) => {
    assert.ok(!post);
    if (path === "me") return profile;
    if (path === "me/live_media") return {data:config.room ? [
      {username:"whistlegraph",id:config.room,media_type:"BROADCAST"}] : []};
    assert.equal(path,id+"/comments");
    return {data:config.media};
  },{server:url,key,user:account},async (task,state,preset)=>{
    actions.push(task);
    if (task==="check") return true;
    if (task==="open") return window;
    assert.deepEqual(state.window,window);
    if (["prepare","ready","publish"].includes(task)) assert.deepEqual(preset,[url,key]);
    if (task==="prepare") {config.room=id;return config.match;}
    if (task==="ready") return config.canStart;
    if (task==="publish") {config.status="STARTED";return true;}
    if (task==="status") return config.status;
    if (task==="sample") return {status:config.status,viewers:config.viewers};
    if (task==="comments") return [{username:"guest",text:"Test comment"}];
    if (task==="end") config.room=null;
    return true;
  });
  return {...harness(client),config,actions};
}

test("Live Producer verifies the preset, publishes once and only stops the matching room", async()=>{
  const {options,actions,config,saves} = producerSetup();
  const s=show("producer");
  await joinInstagram(s,options);
  assert.equal(s.instagram.phase,"live");
  assert.deepEqual(actions,["check","open","prepare","ready","publish","sample"]);
  assert.ok(!JSON.stringify(saves).includes(key));
  for (const viewers of [undefined,0,14,-1,1e9,"3"]) {
    config.viewers=viewers;
    assert.deepEqual(await options.client.sample(s.instagram),
      {status:"STARTED",viewers:[0,14].includes(viewers) ? viewers : null});
  }
  assert.equal((await options.client.comments(s.instagram)).kind,"producer");
  config.media = [{id:"123456"}];
  assert.equal((await options.client.comments(s.instagram)).kind,"api");
  config.room="99999999";
  await assert.rejects(endInstagram(s,options.remote,options.client));
  assert.ok(!actions.includes("end"));
  config.room=id;
  await endInstagram(s,options.remote,options.client);
  assert.deepEqual(actions.slice(-2),["end","close"]);
});

test("a changed preset, a disabled button or a preview without a live confirmation stays off the wall",async()=>{
  for (const mode of ["match","canStart","status"]) {
    const {options,config,actions,calls} = producerSetup();
    const s=show("producer");
    if(mode==="status")options.client.start=async()=>{};
    else config[mode]=false;
    await assert.rejects(joinInstagram(s,options));
    assert.ok(!actions.includes("publish"));
    assert.ok(!calls.some(c=>c.includes("instagram.public")));
    if (mode==="match")assert.deepEqual(calls,[]);
    await endInstagram(s,options.remote,options.client);
    assert.equal(config.room,null);
    assert.deepEqual(actions.slice(-2),["end","close"]);
  }
});

test("a cut during final ownership or heartbeat checks prevents publication",async()=>{
  for (const mode of ["api","producer"]) {
    const {options,ctrl,actions,mutations}=mode==="api"?apiSetup():producerSetup();
    const s=show(mode);
    const start=options.client.start.bind(options.client);
    options.client.start=async(state,validate,signal)=>{
      const cancel=()=>{ctrl.abort();validate();};
      return start(state,cancel,signal);
    };
    await assert.rejects(joinInstagram(s,options));
    assert.equal(s.instagram.phase,"unconfirmed");
    if(mode==="api")assert.equal(mutations.length,1);
    else assert.ok(!actions.includes("publish"));
    await endInstagram(s,options.remote,options.client);
    assert.equal(s.instagram.phase,"ended");
  }
});

test("fresh Instagram comments use guest labels and never grant commands or identity",()=>{
  let clock=Date.now();
  const read=instagramComments(()=>clock);
  const normalize=freshRows(()=>clock);
  const row=(id,text,delta=0)=>({id,text,timestamp:new Date(clock+delta).toISOString(),from:{username:"Ink.1"}});
  const page=(...rows)=>({kind:"api",rows});
  assert.deepEqual(read(page(row("12001","prior chat"))),[]);
  clock+=3500;
  const rows = read(page({...row("12002","great  bowl"),handle:"jeffrey",role:"host",seat:10},
    row("12001","prior chat",-3500),row("12003","earlier",-1000),
    {...row("12004","wrong"),username:"@invalid"},row("12005","future",6000),
    {...row("12006","deleted"),deleted:true},row("12007","stale",-20000)));
  assert.deepEqual(rows.map(r=>r.text),["earlier","great  bowl"]);
  assert.deepEqual(normalize(rows[1]),{source:"instagram",user:"Ink.1",text:"great bowl",join:false,at:clock});
  assert.deepEqual(read(page(row("12002","great  bowl"))),[]);
  assert.deepEqual(read({kind:"producer",rows:[{username:"Ink.1",text:"first snapshot"}]}),[]);
  assert.deepEqual(read({kind:"producer",rows:[{username:"Ink.1",text:"great bowl"}]}),[]);
  const incoming=read({kind:"producer",rows:[{username:"Ink.1",text:"thanks",hostId:"fake",join:true}]});
  assert.equal(normalize(incoming[0]).join,false);
  clock+=30000;
  assert.deepEqual(read({kind:"producer",rows:[{username:"Ink.1",text:"backlog"}]}),[]);
});

test("the live worker drops its marker, badges and reader when the show is cut", async()=>{
  const {options,config,ctrl,counts,mutations,calls}=apiSetup();
  const s=show();
  let samples=0;
  options.client.comments=async()=>{
    assert.deepEqual(counts.read(),{instagram:3});
    if (!samples++) return {kind:"api",rows:[]};
    return {kind:"api",rows:[{id:"123456",username:"bird",text:"nice color",
      timestamp:new Date().toISOString()}]};
  };
  const delivered=[];
  options.events.on("comment",row=>{delivered.push(row);ctrl.abort();});
  const limit=setTimeout(()=>ctrl.abort(),8000);
  try {await runInstagram(s,options);} finally {clearTimeout(limit);}
  assert.equal(s.instagram.phase,"ended");
  assert.equal(config.row.live_status,"STOPPED");
  assert.equal(delivered.length,1);
  assert.equal(delivered[0].source,"instagram");
  assert.equal(mutations.length,3);
  assert.deepEqual(counts.read(),{});
  assert.match(calls.at(-1),/instagram.stop/);
});
