import assert from "node:assert/strict";
import test from "node:test";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { mkdtemp, mkdir, rm, symlink, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { privateCheck, startVps, stopVps, studioArchive } from "./studio-vps.mjs";
import { camera, landscape, portrait, wideCamera } from "./camera.mjs";
import { projection } from "../../../rax/spectator-scene.mjs";
import { bowlHeight } from "../../../rax/skate-bowl.mjs";

const run = promisify(execFile);
const session = "b".repeat(20);
const skater = {kind:"player",seat:1,x:0,y:1.7,z:0,yaw:0};
const dist = (a,b) => Math.hypot(a.x-b.x,a.y-b.y,a.z-b.z);

test("native cameras open on independent angles and return to the bowl without a host",async()=>{
  const player = {...skater,x:1,z:1};
  const views = [];
  for (const mode of ["portrait","wide"]) {
    let eye;
    const render = await camera({half:14,shapes:[]},pose=>{eye=pose},mode);
    const opening = Buffer.from(render(null,[],[],0));
    assert.equal(opening.length,360*640*4);
    const shot = render(player,[player],[],0);
    assert.ok(!shot.equals(opening));
    const distance = Math.hypot(eye.x-player.x,eye.z-player.z);
    if (mode==="portrait") assert.ok(distance<1.2);
    else assert.ok(distance>3);
    assert.ok(opening.equals(render(null,[],[],0)));
    views.push(opening);
  }
  assert.ok(!views[0].equals(views[1]));
});

test("wide framing follows nearby skaters without zooming toward a drone", () => {
  assert.deepEqual([landscape.width,landscape.height], [640,360]);
  assert.deepEqual([portrait.width,portrait.height], [360,640]);
  const alone = wideCamera(16)(skater, [skater], 0);
  const nearby = {...skater,seat:2,x:4};
  const other = [{...nearby,kind:"drone"},{...nearby,seat:3,z:10}];
  const follow = wideCamera(16);
  assert.deepEqual(follow(skater,[skater,...other],0), alone);
  const start = follow(skater,[skater,nearby],1/30);
  const end = wideCamera(16)(skater,[skater,nearby],1/30);
  assert.ok(dist(start,alone) < 1);
  assert.ok(dist(end,skater) > dist(alone,skater) + 2);
  assert.ok(end.y > start.y && start.y > alone.y);
  assert.deepEqual(follow(skater,[skater,nearby],1), wideCamera(16)(skater,[skater,nearby],1));
});

test("wide camera eases across 180 degrees and cuts on a teleport", () => {
  const follow = wideCamera(16);
  const from = follow({...skater,yaw:179},[],0);
  const to = follow({...skater,yaw:-179},[],1/30);
  assert.ok(dist(from,to) < .08);
  const rim = {...skater,x:14,y:5.8,yaw:90};
  const shot = follow(rim,[],2/30);
  assert.ok(Object.values(shot).every(Number.isFinite));
  assert.ok(shot.x < rim.x);
  assert.deepEqual(shot,wideCamera(16)(rim,[],2/30));
});

test("wide view keeps the entire skater in frame during a jump and fast turns", () => {
  const half = 14, follow = wideCamera(half);
  for (let frame=0;frame<540;frame++) {
    const seconds = frame/30, phase = seconds*24/half;
    const x = half*Math.sin(phase), z = 1.6*Math.cos(2*phase);
    const y = 1.7 + bowlHeight(Math.min(half,Math.hypot(x,z)),0,half)
      + 3*Math.max(0,Math.sin(phase*3));
    const player = {...skater,x,y,z,yaw:phase*90};
    const actors = [player];
    if (frame%180 >= 90) actors.push({...player,seat:2,x:x+3.7,y:y+1.2});
    const eye = follow(player,actors,seconds);
    const {width,height} = landscape;
    const view = projection(eye,width,height,()=>{});
    for (const dx of [-.3,.3]) for (const dz of [-.3,.3]) for (const dy of [-1.7,.1]) {
      const [u,v] = view.point([x+dx,y+dy,z+dz]);
      assert.ok(u >= .05*width && u <= .95*width && v >= .05*height && v <= .95*height,
        "lost skater at frame "+frame);
    }
  }
});

async function entries(archive) {
  const job = run("tar", ["tf", "-"]);
  job.child.stdin.end(archive);
  return (await job).stdout.trim().split("\n").sort();
}

test("VPS includes only the native camera, projector and relay", async () => {
  const files = await entries(await studioArchive({vps:true}));
  assert.deepEqual(files, [
    "relay.py", "simulcast.py", "studio.py",
    ...["spectator-state", "spectator-scene", "spectator-models", "guest-eye",
      "bowl-surface", "flagstones", "skate-bowl", "wasm/project", "film/camera"]
      .map(f => "rax/" + f + ".mjs"),
    "rax/wasm/project.wasm",
    ...["camera", "live-shot", "station", "soundtrack"].map(f => "toolchain/tv/rax-live/" + f + ".mjs")
  ].sort());
});

test("rehearsal is bounded and has no path to the live command", async () => {
  const check = async (script, archive, timeout) => {
    assert.match(script, /--wait --pipe/);
    assert.match(script, /RuntimeMaxSec=40s/);
    assert.match(script, /station\.mjs render \| .*studio-rehearse\.py/);
    assert.match(script, /trap .* EXIT/);
    assert.doesNotMatch(script, /saved-inputs|\.py live|\.go|key\.json|eye\.pem|RAX_TV_ON_RELAY/);
    assert.equal(timeout, 55000);
    assert.ok((await entries(archive)).includes("studio-rehearse.py"));
    return "private";
  };
  assert.equal(await privateCheck(check,{rehearsal:true}), "private");
  await privateCheck(async (script,archive) => {
    assert.match(script, /studio\.py check/);
    for (const name of ["matroska","libx264","drawtext"]) assert.ok(script.includes(name));
    assert.doesNotMatch(script, /\.py live|station\.mjs|\.go/);
    assert.deepEqual(await entries(archive), ["relay.py","simulcast.py","studio.py"]);
  },{vps:true});
});

test("VPS camera and shutdown are bound to one saved studio session", () => {
  const show = {session, mode:"vps", saved:true, until:Date.now()+45000};
  const cmd = startVps(show);
  assert.match(cmd, /test -f saved-inputs && test -f tiktok.go && test ! -e stop/);
  assert.match(cmd, /RuntimeMaxSec=4[45]s/);
  assert.ok(cmd.includes("--unit=rax-studio-"+session+" "));
  assert.match(cmd, /station\.mjs studio \| .*studio\.py live --dual'/);
  assert.doesNotMatch(cmd, /chrome|playwright|npm|gpu-run/);
  assert.ok(stopVps(session).includes("stop rax-studio-"+session+".service"));
  assert.match(stopVps(session), /inactive\|failed/);
  for (const patch of [{mode:"gpu"},{saved:false},{until:Date.now()-1},
    {until:Infinity},{until:Date.now()+7300000}]) assert.throws(()=>startVps({...show,...patch}));
  for (const id of [null, undefined, "", "a".repeat(21), session+";echo"]) {
    assert.throws(()=>startVps({...show,session:id}));
    assert.throws(()=>stopVps(id));
  }
});

// Deliberately exclude node, ssh, systemctl and systemd-run from the real
// executable path. This exercises the shell flags without any account access.
async function fakeOperator(t) {
  const root = await mkdtemp(join(tmpdir(),"rax-operator-"));
  t.after(()=>rm(root,{recursive:true,force:true}));
  const bin = join(root,"bin");
  await mkdir(bin);
  for (const name of ["readlink","dirname","mkdir","flock"])
    await symlink("/usr/bin/"+name,join(bin,name));
  const fake = (name,body) => writeFile(join(bin,name),"#!/bin/bash\n"+body+"\n",{mode:0o700});
  await fake("systemctl","exit 3");
  await fake("systemd-run",'echo "service $*"');
  await fake("node",'echo "worker $*"\nif [[ $2 == inputs && $MISSING == yes ]]; then exit 1; fi');
  const cli = join(import.meta.dirname,"rax-tv");
  return async (args, missing=false) =>
    run("/bin/bash",[cli,...args],{env:{PATH:bin,HOME:root,MISSING:missing?"yes":"no"},timeout:4000})
      .then(r=>({...r,code:0}),err=>err);
}

test("operator never starts a service for a check, rehearsal or unsafe options", async t => {
  const cli = await fakeOperator(t);
  assert.equal((await cli(["studio-check","--station"])).stdout,"worker studio-control.mjs check --station\n");
  assert.equal((await cli(["studio-rehearse"])).stdout,"worker studio-control.mjs rehearse\n");
  for (const bad of [["studio-rehearse","--publish"],["studio-check","--rent-gpu"],
    ["studio","--station"],["studio","--publish","2m","--station"],
    ["studio","--publish","45m","--station","--rent-gpu"],
    ["studio","--publish","45m","--station","--set-channel-picture","/tmp/x.png"]]) {
    const answer = await cli(bad);
    assert.equal(answer.code,2);
    assert.doesNotMatch(answer.stdout,/service |worker /);
  }
});

test("the old --vps name is refused with a pointer to the real game", async t => {
  const cli = await fakeOperator(t);
  for (const old of [["studio","--publish","45m","--vps"],["studio-check","--vps"]]) {
    const answer = await cli(old);
    assert.equal(answer.code,2);
    assert.doesNotMatch(answer.stdout,/service |worker /);
    assert.match(answer.stderr,/not the Rax game/);
    assert.match(answer.stderr,/--rent-gpu/);
  }
});

test("only an explicit GPU studio publication may run until cut", async t => {
  const cli=await fakeOperator(t);
  for (const args of [[],["--station"],["--saved-inputs"],["--rent-gpu","extra"]]) {
    const reply=await cli(["studio","--publish","until-cut",...args]);
    assert.equal(reply.code,2);
    assert.doesNotMatch(reply.stdout,/service|gpu-run/);
  }
  const args=["studio","--publish","until-cut","--rent-gpu"];
  assert.equal((await cli(args,true)).code,1);
  const reply=await cli(args);
  assert.equal(reply.code,0);
  assert.match(reply.stderr,/Billing continues until release/);
  assert.match(reply.stdout,/RuntimeMaxSec=infinity/);
  assert.match(reply.stdout,/Restart=no/);
  assert.match(reply.stdout,/gpu-run --studio until-cut\n$/);
});

test("the explicit rental switch is the only studio path to gpu-run", async t => {
  const cli = await fakeOperator(t);
  for (const mode of ["--station","--rent-gpu","--saved-inputs"]) {
    const args=["studio","--publish","45m",mode];
    const stopped=await cli(args,true);
    assert.equal(stopped.code,1);
    assert.equal(stopped.stdout,"worker studio-control.mjs inputs\n");
    const {code,stdout}=await cli(args);
    assert.equal(code,0);
    assert.match(stdout,/^worker studio-control.mjs inputs\nservice /);
    assert.match(stdout,/--property=RuntimeMaxSec=2790s/);
    assert.match(stdout,/--property=UMask=0077/);
    if (mode==="--rent-gpu") assert.match(stdout,/gpu-run --studio 45m\n$/);
    else {
      assert.doesNotMatch(stdout,/gpu-run|--rent-gpu/);
      assert.ok(stdout.endsWith("/studio-control.mjs --publish 45m "+mode+"\n"));
    }
    // Every saved-input show reaches LIVE Center to confirm and end TikTok.
    assert.match(stdout,/--setenv=WAYLAND_DISPLAY/);
  }
});
