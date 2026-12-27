import assert from "node:assert/strict";
import {createHash} from "node:crypto";
import {chmod,mkdtemp,readFile,readdir,rm,stat,symlink} from "node:fs/promises";
import {tmpdir} from "node:os";
import {join} from "node:path";
import test from "node:test";
import {capacity,addWorker} from "../bin/fleet-capacity.mjs";
import {privateJson,serviceCredential} from "../bin/fleet-config.mjs";
import {enroll,probeSandbox,providerGate} from "../bin/fleet-worker.mjs";

const hash = v=>createHash("sha256").update(v).digest("hex");
test("both slots require real model access once and share the non-generating refresh",async ()=>{
  let at=1000, turns=0, reads=0;
  const gate = providerGate("model-x",{now:()=>at,
    account:async({model})=>{reads++; return model==="model-x";},
    turn:async({model,content,tools,signal})=>{
      turns++;
      assert.equal(model,"model-x");
      assert.deepEqual(content,{ready:true});
      assert.deepEqual(tools,[]);
      assert.equal(signal.aborted,false);
      return {text:'{"ready":true}'};
    }});
  assert.deepEqual(await Promise.all([gate.ready(),gate.ready()]),[true,true]);
  assert.equal(await gate.ready(),true);
  assert.deepEqual([reads,turns],[1,1]);
  at+=300000;
  assert.equal(await gate.ready(),true);
  assert.deepEqual([reads,turns],[2,1]);
  gate.reset();
  assert.equal(await gate.ready(),true);
  assert.deepEqual([reads,turns],[3,2]);
});

test("a missing model or a rejected first turn keeps the whole worker offline until recovery",async ()=>{
  let at=0, reads=0, turns=0;
  const gate = providerGate("model-x",{now:()=>at,account:async()=>++reads>1,turn:async()=>{
    if (++turns===1) throw Error("private provider detail");
    return {text:turns===2?'{"ready":false}':'{"ready":true}'};
  }});
  assert.equal(await gate.ready(),false);
  assert.equal(turns,0);
  at+=60000;
  assert.deepEqual(await Promise.all([gate.ready(),gate.ready()]),[false,false]);
  at+=119999;
  assert.equal(await gate.ready(),false);
  assert.deepEqual([reads,turns],[2,1]);
  at++;
  assert.equal(await gate.ready(),false);
  at+=240000;
  assert.equal(await gate.ready(),true);
  assert.deepEqual([reads,turns],[4,3]);
});

test("a stale readiness result cannot reopen slots after a sign-in failure",async ()=>{
  const reply=Promise.withResolvers(),started=Promise.withResolvers();
  const gate=providerGate("model-x",{account:async()=>true,turn:()=>{ started.resolve(); return reply.promise; }});
  const pending=gate.ready();
  await started.promise;
  gate.reset();
  reply.resolve({text:'{"ready":true}'});
  assert.equal(await pending,false);
  assert.equal(await gate.ready(),false);
});

async function fixture(t) {
  const directory = await mkdtemp(join(tmpdir(),"doctl-test-"));
  t.after(()=>rm(directory,{recursive:true,force:true}));
  const config = {team:hash("my-team"),allowCreate:true,maxDroplets:2,maxMonthlyUSD:96,sshKey:8};
  const calls = [],droplets = [];
  const size = {slug:"s-4vcpu-8gb",available:true,regions:["sfo3"],memory:8192,vcpus:4,disk:160,price_hourly:0.07143,price_monthly:48};
  const machine = name=>({name,status:"active",id:42,size_slug:size.slug,region:{slug:"sfo3"},tags:["aesel-worker"]});
  const api = async (...args)=>{
    calls.push(args);
    switch (args.slice(0,3).join(" ")) {
      case "account get": return [{status:"active",team:{uuid:"my-team"},droplet_limit:6}];
      case "compute size list": return [size];
      case "compute droplet list": return droplets;
      case "compute image get": return {slug:"ubuntu-24-04-x64",public:true,status:"available",regions:["sfo3"]};
      case "compute ssh-key get": return [{id:8,public_key:"ssh-ed25519 test"}];
      case "compute droplet create": return [machine(args[3])];
      default: throw Error("Unexpected provider call");
    }
  };
  const orders = ()=>calls.filter(a=>a[2]==="create");
  return {directory,config,api,calls,droplets,size,machine,orders};
}

test("the default plan and demand lookup are read-only and omit credentials and non-runnable work",async t=>{
  const env = await fixture(t);
  const basic = await capacity({},env);
  assert.equal(basic.blocked,"droplet cap");
  assert.equal(basic.next.monthly,48);
  assert.equal(basic.next.slots,2);
  const observer = "b".repeat(64);
  const readDemand = async key=>{
    assert.equal(key,observer);
    return {online:2,active:1,waiting:20,runnable:0,unexpected:"secret"};
  };
  const plan = await capacity({...env.config,observer},{...env,readDemand});
  assert.equal(plan.target,2);
  assert.equal(plan.blocked,"covered");
  assert.equal(plan.slotsNeeded,0);
  assert.doesNotMatch(JSON.stringify(plan),/secret|my-team|b{64}/);
  assert.equal(env.orders().length,0);
});

test("team, count, price, location, a stale plan or missing opt-in block spending",async t=>{
  const env = await fixture(t);
  const {config,droplets,size} = env;
  const {next} = await capacity(config,env);
  for (const change of [{allowCreate:false},{team:hash("other")},{maxDroplets:0},{maxMonthlyUSD:47},
    {maxDroplets:99},{region:"nyc1"},{sshKey:9},{warm:0}]) {
    await assert.rejects(addWorker({...config,...change},next.name,env));
  }
  await assert.rejects(addWorker(config,"another-name",env));
  size.available=false;
  await assert.rejects(addWorker(config,next.name,env));
  size.available=true;
  droplets.push(env.machine("worker"));
  await assert.rejects(addWorker({...config,warm:4,maxMonthlyUSD:95},(await capacity(config,env)).next.name,env));
  assert.equal(env.orders().length,0);
});

test("a two-host plan with demand checks waits for the first worker and respects the combined monthly cap",async t=>{
  const env=await fixture(t);
  Object.assign(env.size,{slug:"s-2vcpu-4gb",memory:4096,vcpus:2,disk:80,price_hourly:0.03571,price_monthly:24});
  const config={...env.config,size:env.size.slug,warm:2,observer:"c".repeat(64),maxMonthlyUSD:48};
  const live={online:0,waiting:0,active:0,runnable:0};
  env.readDemand=async()=>live;
  for (let n=0;n<2;n++) {
    const plan=await capacity(config,env);
    assert.equal(plan.slotsNeeded,2-n);
    assert.equal(plan.next.totalMonthly,(n+1)*24);
    assert.equal(plan.next.slots,1);
    const order=await addWorker(config,plan.next.name,env);
    env.droplets.push({...env.machine(order.name),id:n+1});
    assert.equal((await capacity(config,env)).blocked,"check existing workers");
    live.online++;
  }
  assert.equal((await capacity(config,env)).blocked,"covered");
  live.waiting=live.runnable=2;
  const more=await capacity({...config,maxDroplets:3},env);
  assert.equal(more.blocked,"monthly cap");
  assert.equal(env.orders().length,2);
});

test("only one concurrent call can place the bounded order and no secrets enter cloud-init",async t=>{
  const env = await fixture(t);
  const {next} = await capacity(env.config,env);
  const result = await Promise.allSettled([1,2].map(()=>addWorker(env.config,next.name,env)));
  assert.equal(result.filter(r=>r.status==="fulfilled").length,1);
  assert.equal(result.find(r=>r.status==="fulfilled").value.id,42);
  assert.deepEqual(env.orders(),[["compute","droplet","create",next.name,"--image","ubuntu-24-04-x64",
    "--region","sfo3","--size","s-4vcpu-8gb","--ssh-keys","8","--tag-names","aesel-worker"]]);
  assert.equal((await stat(join(env.directory,next.name+".json"))).mode&0o777,0o600);
  assert.equal(await readFile(join(env.directory,next.name+".json.id"),"utf8"),"42\n");
});

test("an ambiguous provider answer leaves a durable fence, including on restart",async t=>{
  const env = await fixture(t);
  const {next} = await capacity(env.config,env);
  const api = async (...args)=>{
    const result=await env.api(...args);
    if (args[2]==="create") throw Error("never echo this");
    return result;
  };
  await assert.rejects(addWorker(env.config,next.name,{...env,api}),/Unconfirmed order/);
  await assert.rejects(addWorker(env.config,next.name,env),/Reconcile/);
  assert.equal(env.orders().length,1);
  assert.deepEqual(await readdir(env.directory),[next.name+".json"]);
});

test("only the worker can read a root ACL credential in its own systemd service mount",async t=>{
  const dir="/run/credentials/aesel-worker.service";
  const info={uid:0,gid:0,nlink:1,mode:0o100440};
  const file=dir+"/worker.json";
  assert.equal(serviceCredential(file,info,dir),true);
  for (const bad of [{uid:10},{gid:10},{nlink:2},{mode:0o100444},{mode:0o100640}])
    assert.equal(serviceCredential(file,{...info,...bad},dir),false);
  assert.equal(serviceCredential(file,info,"/run/credentials/different.service"),false);
  assert.equal(serviceCredential(dir+"/other.json",info,dir),false);
  const {directory}=await fixture(t);
  const ordinary=join(directory,"worker.json");
  await enroll(ordinary,"worker",1,"model-x");
  await chmod(ordinary,0o440);
  assert.equal(serviceCredential(ordinary,info,directory),false);
  await assert.rejects(privateJson(ordinary,{worker:true}),/private/);
  await assert.rejects(privateJson(ordinary),/private/);
});

test("enrollment creates a private key once and only a digest is for the coordinator",async t=>{
  const {directory} = await fixture(t);
  const file = join(directory,"worker.json");
  const approved = await enroll(file,"slotbox",2,"model-x");
  const config = await privateJson(file);
  assert.deepEqual(approved,{name:"slotbox",slots:2,sha256:hash(config.token)});
  assert.notEqual(approved.sha256,config.token);
  await assert.rejects(enroll(file,"slotbox",2,"model-x"),{code:"EEXIST"});
  await symlink(file,file+".link");
  await assert.rejects(privateJson(file+".link"));
  await chmod(file,0o644);
  await assert.rejects(privateJson(file),/private/);
  const pack = {ac:new Map(),rax:new Map(),fixtures:{ac:[],rax:[]}};
  await assert.rejects(probeSandbox(async()=>"inconclusive",pack),/isolation/);
  const probes=[];
  await probeSandbox(async({project,sources})=>{
    probes.push(project);
    assert.match(sources.at(-1)[1],project==="ac"?/prompt\.mjs/:/view\.mjs/);
    return "passed";
  },pack);
  assert.deepEqual(probes,["ac","rax"]);
});
