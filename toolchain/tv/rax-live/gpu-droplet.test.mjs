import assert from "node:assert/strict";
import test from "node:test";
import { mkdtemp, readFile, rm, stat } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { dropletLease, plan, providerFailure } from "./gpu-droplet.mjs";

test("doctl JSON and legacy errors acknowledge only a 404 on this exact Droplet",()=>{
  const args = ["compute","droplet","get","123"];
  const url = "https://api.digitalocean.com/v2/droplets";
  const failure = detail=>({stdout:JSON.stringify({errors:[{detail}]})});
  assert.equal(providerFailure(args,failure("GET "+url+"/123: 404 removed")),null);
  assert.equal(providerFailure(args,{stderr:"Error: GET "+url+"/123: 404 removed"}),null);
  for (const detail of ["GET "+url+"/321: 404","GET "+url+"/123: 500","POST "+url+": 404","timeout 404"])
    assert.throws(()=>providerFailure(args,failure(detail)),/did not complete/);
  const post = ["compute","droplet","create","new"];
  assert.throws(()=>providerFailure(post,failure("POST "+url+": 422 unavailable")),{code:"GPU_UNAVAILABLE"});
  assert.throws(()=>providerFailure(post,failure("POST "+url+": 500 timeout")),/did not complete/);
});

// The fake responds only to the expected doctl argument vectors.
async function rig(t) {
  const dir = await mkdtemp(join(tmpdir(),"rax-lease-"));
  t.after(() => rm(dir,{recursive:true,force:true}));
  const path = join(dir,"order.json");
  const phases = [], requests = [], deletes = [];
  const state = { team:"demo", price:0.76, available:true, orders:0, now:0, readyAt:6000 };
  const cancel = new AbortController();
  const api = async (...args) => {
    requests.push(args);
    const cmd = args.slice(0,3).join(" ");
    if (cmd === "account get") return {team:{uuid:state.team},status:"active"};
    if (cmd === "compute size list") return [{slug:plan.slug,available:state.available,price_hourly:state.price}];
    if (cmd === "compute image get") return [{slug:plan.image,public:true,regions:["tor1"],status:"available"}];
    if (cmd === "compute droplet list") return state.machine && state.now >= (state.listAt || 0) ? [state.machine] : [];
    if (cmd === "compute droplet create") {
      state.orders++;
      if (state.refused) throw Object.assign(Error("rejected"),{code:"GPU_UNAVAILABLE"});
      state.machine = {id:123,name:args[3],region:{slug:"tor1"},size_slug:plan.slug,tags:[plan.tag],
        networks:{v4:[{type:"public",ip_address:"192.0.2.2"}]}};
      if (state.cancelDuringPost) cancel.abort();
      if (state.lost) throw Error("response lost");
      return [state.machine];
    }
    if (cmd === "compute droplet get") {
      assert.equal(args[3],"123");
      if (state.unreachable) throw Error("no network");
      if (state.now >= state.deletedAt) state.machine = null;
      if (!state.machine) return null;
      if (state.retiring && state.deletedAt) return [{...state.machine, tags:[]}];
      return [{...state.machine,status:state.now >= state.readyAt ? "active" : "new"}];
    }
    if (cmd === "compute droplet delete") {
      deletes.push(args.slice(3));
      if (state.locked) throw Error("still provisioning");
      state.deletedAt = state.now + 6000;
      return;
    }
    throw Error("unexpected call");
  };
  const lease = () => dropletLease({path,api,now:()=>state.now,wait:async ms => { state.now += ms; }});
  const gpu = lease();
  const create = () => gpu.create({signal:cancel.signal,stage:p=>phases.push(p),key:"456"});
  return {gpu,lease,state,create,cancel,phases,path,requests,deletes};
}

test("only the Toronto RTX is ordered and a delete response alone never ends the meter",async t => {
  const {gpu,state,create,phases,path,requests,deletes} = await rig(t);
  assert.deepEqual(await create(),{id:123,address:"192.0.2.2"});
  assert.deepEqual(phases,["ordering","booting"]);
  assert.equal((await stat(path)).mode & 0o777,0o600);
  const order = JSON.parse(await readFile(path));
  assert.deepEqual(Object.keys(order).sort(),["id","name","team"]);
  assert.match(order.name,/^rax-rtx-[a-f0-9]{24}$/);
  assert.deepEqual(requests.find(a=>a[2] === "create"),["compute","droplet","create",order.name,
    "--region","tor1","--size","gpu-4000adax1-20gb","--image","gpu-h100x1-base",
    "--ssh-keys","456","--tag-names","rax-live-rtx"]);
  await gpu.release();
  assert.equal(state.now,12000);
  assert.equal(state.machine,null);
  await gpu.release();
  assert.deepEqual(deletes,[["123","--force"]]);
  await assert.rejects(stat(path),{code:"ENOENT"});
});

test("an interrupted request can only find its own machine, even with delayed visibility",async t => {
  const {gpu,state,create,lease,deletes,path} = await rig(t);
  state.lost = true;
  state.listAt = 24000;
  await assert.rejects(create(),/lost/);
  assert.equal(JSON.parse(await readFile(path)).id,undefined);
  await assert.rejects(lease().create({key:456,signal:new AbortController().signal,stage:()=>{}}),{code:"GPU_CLEANUP"});
  assert.equal(state.orders,1);
  await gpu.release();
  assert.equal(state.machine,null);
  assert.equal(state.now,30000);
  assert.deepEqual(deletes,[["123","--force"]]);
});

test("wait for the exact ID to disappear when a retiring GPU loses its tags", async t => {
  const {gpu,state,create,deletes,path} = await rig(t);
  await create();
  state.retiring = true;
  await gpu.release();
  assert.deepEqual(deletes,[["123","--force"]]);
  assert.equal(state.machine,null);
  await assert.rejects(stat(path),{code:"ENOENT"});
});

test("cancel before and during ordering never launches a camera or loses the machine ID",async t => {
  for (const started of [false,true]) {
    const {gpu,state,create,cancel,phases,deletes} = await rig(t);
    if (started) state.cancelDuringPost = true;
    else cancel.abort();
    await assert.rejects(create(),{name:"AbortError"});
    assert.deepEqual(phases,started ? ["ordering"] : []);
    await gpu.release();
    assert.equal(state.orders,Number(started));
    assert.equal(deletes.length,state.orders);
    assert.ok(!state.machine);
  }
});

test("no substitution, stale leases, or retry on a rejected or more expensive order",async t => {
  for (const change of [{price:0.77},{available:false},{refused:true}]) {
    const {gpu,state,create,path,deletes} = await rig(t);
    Object.assign(state,change);
    await assert.rejects(create(),{code:"GPU_UNAVAILABLE"});
    await gpu.release();
    assert.equal(state.orders,Number(!!change.refused));
    assert.equal(deletes.length,0);
    await assert.rejects(stat(path),{code:"ENOENT"});
  }
});

test("recovery after operator exit verifies the team, ID, name, plan, region and tag",async t => {
  for (const field of ["team","id","name","size_slug","region","tags"]) {
    const {state,create,lease,deletes,path} = await rig(t);
    await create();
    if (field === "team") state.team = "other";
    else state.machine[field] = field === "id" ? 321 : "other";
    await assert.rejects(lease().recover(),{code:"GPU_CLEANUP"});
    assert.equal(deletes.length,0);
    assert.ok(await stat(path));
  }
});

test("a remote show only releases its own journal, even within the same team",async t => {
  const {gpu,lease,state,path,cancel,deletes} = await rig(t);
  const orderName = "rax-rtx-"+"a".repeat(24);
  const options = {key:"456",signal:cancel.signal,stage:()=>{},orderName};
  await assert.rejects(gpu.create({...options,expectedTeam:"unrelated"}),{code:"GPU_CLEANUP"});
  assert.equal(state.orders,0);
  await gpu.create(options);
  assert.equal(JSON.parse(await readFile(path)).name,orderName);
  await assert.rejects(lease().recover("rax-rtx-"+"b".repeat(24)),{code:"GPU_CLEANUP"});
  assert.deepEqual(deletes,[]);
  await lease().recover(orderName);
  assert.deepEqual(deletes,[["123","--force"]]);
});

test("network and delete failures retain the order for explicit recovery",async t => {
  for (const field of ["unreachable","locked"]) {
    const {gpu,state,create,lease,deletes,path} = await rig(t);
    await create();
    state[field] = true;
    await assert.rejects(gpu.release(),{code:"GPU_CLEANUP"});
    assert.ok(await stat(path));
    if (field === "unreachable") assert.deepEqual(deletes,[]);
    state[field] = false;
    await lease().recover();
    await lease().recover();
    assert.ok(!state.machine);
    await assert.rejects(stat(path),{code:"ENOENT"});
  }
});

test("RAX_TV_GPU=l40s or rtx6000 rents a fallback, and no other name is a plan", async () => {
  const { execFileSync } = await import("node:child_process");
  const show = (gpu) => execFileSync(process.execPath, ["--input-type=module", "-e",
    'import {plan} from "./gpu-droplet.mjs"; console.log(plan.slug, plan.maxHourly, plan.region)'],
    { cwd: import.meta.dirname, env: { ...process.env, ...(gpu ? { RAX_TV_GPU: gpu } : {}) }, encoding: "utf8", stdio: ["ignore", "pipe", "pipe"] }).trim();
  const clean = { ...process.env }; delete clean.RAX_TV_GPU;
  assert.equal(show("l40s"), "gpu-l40sx1-48gb 1.57 tor1");
  assert.equal(show("rtx6000"), "gpu-6000adax1-48gb 1.57 tor1");
  assert.equal(show("rtx4000"), "gpu-4000adax1-20gb 0.76 tor1");
  assert.throws(() => show("h100"), /RAX_TV_GPU/);
});
