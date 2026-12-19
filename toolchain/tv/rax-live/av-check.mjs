// Private Rax -> Chrome/Web Audio -> NVENC -> PyAV -> loopback RTMP ->
// decoded audio and video. All URL changes live in a disposable test copy.
import assert from "node:assert/strict";
import { spawn, execFileSync } from "node:child_process";
import { generateKeyPairSync, sign } from "node:crypto";
import { EventEmitter, once } from "node:events";
import { createServer } from "node:net";
import { createRequire } from "node:module";
import { mkdir, mkdtemp, readFile, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir, homedir } from "node:os";
import { join, dirname, resolve } from "node:path";
import { setTimeout as delay } from "node:timers/promises";
import WebSocket from "ws";
import { createRaxServer } from "../../../rax/server.mjs";
import { PROTOCOL, STAGE, direction } from "../../../rax/world.mjs";
import { waveSprays } from "../../../rax/armory.mjs";
import { RAINBOW_CAN, bowlHeight } from "../../../rax/skate-bowl.mjs";
import { cameraArchive, previewCommand, privateTrial } from "./gpu.mjs";
import { bridgeCamera } from "./gpu-camera.mjs";
import { installProbe } from "./av-probe.mjs";
import { shopTour, shopRoute } from "./av-shop.mjs";

const dir = import.meta.dirname;
const python = process.env.AV_PYTHON || "python3";
const seconds = Number(process.env.AV_SECONDS || 40);
const profile = process.env.AV_DENSITY || "720";
const flags = process.argv.slice(3);
const trial = flags.includes("--preview-worker");
const clean = trial || flags.includes("--clean");
const viaRelay = flags.includes("--jasellite");
const echo = flags.includes("--jasellite-echo");
const playout = flags.includes("--playout");
const paint = flags.includes("--paint");
const shop = flags.includes("--shop");
const chat = flags.includes("--relay-chat");
const delayPCM = flags.includes("--delay-pcm");
if (!process.argv[2] || process.argv[2].startsWith("-") || (trial && flags.length !== 1) ||
    flags.some(f=>!["--clean","--jasellite","--jasellite-echo","--preview-worker","--playout","--paint","--shop","--delay-pcm","--relay-chat"].includes(f)) ||
    (shop && (paint || seconds < 30)) ||
    (delayPCM && clean) ||
    (viaRelay && echo) ||
    (playout && (clean || seconds > 100)) ||
    !["720","1080","auto"].includes(profile) || !Number.isInteger(seconds) || seconds<10 || seconds>600)
  throw Error("Use av-check.mjs NEW_FOLDER [--paint | --shop (30s minimum)] [--relay-chat] [--clean | --playout (up to 100s)] [--delay-pcm] [--jasellite | --jasellite-echo] or NEW_FOLDER --preview-worker");
const output = resolve(process.argv[2]);
await mkdir(output,{mode:0o700});
if (playout) await mkdir(join(output,"stream"),{mode:0o700});
const tmp = await mkdtemp(join(tmpdir(),"rax-av-"));
const folder = join(tmp,"toolchain","tv","rax-live");
const {publicKey,privateKey} = generateKeyPairSync("ed25519");
const phrase = "Hello from the bowl";
const receipts = [];
// Exercise the actual signed eye, Rax voice ticket and browser audio path
// with a local neutral voice. Nothing is submitted to a voice service.
async function sayFixture(_,options) {
  const body = JSON.parse(options.body);
  if (!chat || body.from!==phrase || body.provider!=="jeffrey") return {ok:false};
  const wav = execFileSync("espeak-ng",["--stdin","--stdout","-v","en-us","-s","148"],{input:phrase});
  const bytes = execFileSync("ffmpeg",["-nostdin","-v","error","-i","pipe:0","-f","mp3","pipe:1"],{input:wav});
  await writeFile(join(output,"reference.mp3"),bytes,{mode:0o600});
  const characters = Array.from(phrase);
  return {ok:true,json:async()=>({
    url:"https://art.aesthetic.computer/tts-cache/loopback.mp3", audio:bytes.toString("base64"),
    alignment:{characters,character_start_times_seconds:characters.map((_,i)=>i*.065),
      character_end_times_seconds:characters.map((_,i)=>(i+1)*.065)},
  })};
}
const app = createRaxServer({cameraKeys:[publicKey],guests:true,oneRoom:true,
  listHandles:async()=>[],resolveHandleColors:async()=>null,sayFetch:sayFixture,
  verifyIdentity:async handle=>({handle,sub:"local-test:"+handle})});
const started = performance.now();
const events = [], markers = [];
function note(text) {
  const entry = {seconds:+((performance.now()-started)/1000).toFixed(3),text};
  events.push(entry);
  console.log(entry.seconds,text);
}
async function change(name,edits) {
  const path = join(folder,name);
  let body = await readFile(path,"utf8");
  for (const [from,to] of edits) {
    assert.ok(body.includes(from),"Test hook missing in "+name);
    body = body.replaceAll(from,to);
  }
  await writeFile(path,body);
}
// Installed only in the disposable marked camera, after the encoder starts.
// Hold about ten worklet packets in order without blocking picture capture.
function delayAudio(mix) {
  const game = mix.game;
  let queue;
  mix.game=(...args)=>queue ? queue.push(args) : game(...args);
  setTimeout(()=>{
    queue=[];
    setTimeout(()=>{
      const packets=queue;
      queue=null;
      for(const args of packets) game(...args);
      console.error("Delayed PCM blocks",packets.length);
    },210);
  },4300);
}
async function cameraFiles(address) {
  execFileSync("tar",["-C",tmp,"-xf","-"],{input:await cameraArchive()});
  const modules = dirname(dirname(createRequire(import.meta.url).resolve("playwright-core/package.json")));
  await symlink(modules,join(tmp,"node_modules"));
  await mkdir(join(tmp,".cache"));
  await symlink(process.env.PLAYWRIGHT_BROWSERS_PATH || join(homedir(),".cache","ms-playwright"),
    join(tmp,".cache","ms-playwright"));
  const origin = "http://"+address;
  const patch = ["https://rax.ac",origin];
  await change("live-director.mjs",[patch]);
  await change("gpu-worker.mjs",[
    ['["ignore","ignore","ignore","ipc",1]','["ignore",2,2,"ipc",1]'],
    ['RAX_TV_DENSITY:process.argv[3] === "720" ? "720" : "auto"','RAX_TV_DENSITY:"'+profile+'"'],
  ]);
  const hook = "await page.addInitScript(nativeCameraPixels);";
  const edits = [
    patch,
    ['"--enable-gpu",','"--enable-gpu", "--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1",'],
    [hook, 'await page.route("**/*",r => new URL(r.request().url()).host === "'+address+'" ? r.continue() : r.abort());\n'+
      'page.on("console",m=>{if(/^rax-av-marker [0-9]+$/.test(m.text())) console.error(m.text())});\n'+hook],
  ];
  if (shop) {
    // Record only transitions seen in the renderer, not the server's intent.
    await change("live-shop.mjs", [
      ["return printed;", "{ if (!subject.seen) { subject.seen = true; console.info('rax-sample ' + kind); } return printed; }"],
      ["if (visit) {", `const visitPhase = visit?.phase || "bowl";
       if (globalThis.lastVisit !== visitPhase) console.info("rax-visit " + (globalThis.lastVisit = visitPhase));
       if (visit) {`],
    ]);
    edits.push([hook,'page.on("console", m=>{ if (/^rax-(visit|sample) [a-z]+$/.test(m.text())) console.error(m.text()) });\n'+hook]);
  }
  if (!clean) {
    await change("live-audio.mjs",[["volume.connect(tap).connect(audio.destination);",
      "volume.connect(tap).connect(audio.destination); globalThis.avTap={audio,tap};"]]);
    edits.push(["frames = 0;\n  let previousFrame",
      "await page.addInitScript("+installProbe.toString()+");\n  await page.evaluate("+installProbe.toString()+");\n  "+
      (delayPCM ? "("+delayAudio.toString()+")(mix);\n  " : "")+"frames = 0;\n  let previousFrame"]);
  }
  await change("full-client.mjs",edits);
  await writeFile(join(folder,"live-sign.mjs"),'export function signChallenge(){throw Error("No live key in test");}');
}
let camera, host, pump, bot, source, receiver, decoded, relay, stopped, hop;
let viewer, viewed;
function observe(label, child) {
  child.once("exit",(code,signal)=>{
    if (!stopped) note(label+" exited "+(signal ?? code));
  });
  return child;
}
function sshHop(command) {
  return observe("SSH",spawn("ssh",["-T","-oBatchMode=yes","-oClearAllForwardings=yes","-oForwardAgent=no",
    "-oConnectTimeout=6","-oServerAliveInterval=5","-oServerAliveCountMax=2","jasellite",command],
    {stdio:["pipe","pipe","ignore"]}));
}
const ready = Promise.withResolvers(), lost = Promise.withResolvers();
try {
  await app.ready;
  app.server.listen(0,"127.0.0.1");
  await once(app.server,"listening");
  const address = "127.0.0.1:"+app.server.address().port;
  await cameraFiles(address);
  const reserve = createServer();
  reserve.listen(0,"127.0.0.1");
  await once(reserve,"listening");
  const port = String(reserve.address().port);
  await new Promise(resolve=>reserve.close(resolve));
  host = new WebSocket("ws://"+address+"/play?protocol="+PROTOCOL+"&room=origin&account=1");
  let active=false,seq=0;
  host.on("message",raw=>{
    if(raw[0]!==123) return;
    const msg = JSON.parse(raw);
    if(msg.type==="presence" && msg.self?.signedIn) active=true;
    if(msg.type==="welcome") host.send(JSON.stringify({type:"account",accessToken:"jeffrey"}));
  });
  await once(host,"open");
  for(let i=0;!active && i<100;i++) await delay(50);
  assert.ok(active);
  // Drive the loopback player with Rax inputs. Only this in-memory room
  // can stage the entrances or hand the player a spray can.
  const match = app.rooms.get(STAGE).match;
  const visit = shop && shopTour(match);
  let shopStart = Infinity;
  const painter = paint && match.seats.find(s=>s?.player)?.player;
  let spraying=0;
  if (paint) {
    assert.ok(painter && match.bowlPaint);
    const can=waveSprays(3,[]).find(can=>can.sprayColor===RAINBOW_CAN);
    can.id="local-av-can";
    // A new camera connection reloads objects from the room store.
    match.waveItems=[...(match.waveItems||[]),can];
    match.onWaveItems(match.waveItems);
    match.setObjects(app.store.objects(STAGE));
    match.items.get(can.id).holder=painter.seat;
  }
  bot=setInterval(()=>{
    const fwd = seq%100 < 50 ? 1 : -1;
    const command={seq:++seq,fwd,right:Math.sin(seq/14),yaw:20+Math.sin(seq/26)*24,pitch:0};
    const player=painter && match.seats[painter.seat]?.player;
    if (player) {
      if (match.held(painter.seat)?.sprayTip) spraying++;
      command.buttons=seq%140===111 ? 1 : 0;
      if (seq%140 < 102) {
        const ray=direction(command.yaw+Math.sin(seq/8)*46);
        const reach=2.3+Math.cos(seq/11)*1.1;
        const x=player.x+ray.x*reach,z=player.z+ray.z*reach;
        command.pitch=-32;
        command.chalk={x,z,y:bowlHeight(x,z,match.half),pressure:.9};
      }
    }
    if (visit) visit(command, performance.now() - shopStart);
    host.send(JSON.stringify({type:"input",commands:[command]}));
  },50);
  if (trial) {
    // Exercise the paid preview's exact unsigned command on a local GPU.
    // There is no DigitalOcean client, SSH connection, relay or live key.
    await privateTrial(join(output,"preview.flv"),{log:note,gpu:{
      async acquire(){ note("Local GPU only"); },
      async preview(signal,started) {
        const [program,...args]=previewCommand.split(" ");
        source=spawn(program,args,{cwd:folder,env:{HOME:tmp,PATH:process.env.PATH},signal,timeout:95000});
        const chunks=[];
        source.stdout.once("data",started);
        source.stdout.on("data",chunk=>chunks.push(chunk));
        source.stderr.resume();
        assert.equal((await once(source,"close"))[0],0);
        return Buffer.concat(chunks);
      },
      async release(){ note("Local test finished"); },
    }});
  } else {
    // With the operator on Jasellite the GPU's SSH channel is already open
    // while the browser starts. Mirror that timing using only a byte echo.
    if (echo) {
      hop=sshHop("timeout "+(seconds+80)+" cat");
      hop.on("error",()=>ready.resolve(false));
    }
    // Warm the private browser alongside the camera. Starting it after the
    // encoder would add its process launch time to every latency sample.
    if (playout) {
      viewer=observe("Viewer",spawn("bash",[join(dir,"av-speaker"),join(output,"stream"),join(output,"player"),"--live"],
        {detached:true,cwd:dir,stdio:["ignore","inherit","inherit"]}));
      viewed=once(viewer,"exit");
    }
    note("Local camera starting");
    source=observe("Worker",spawn(process.execPath,[join(folder,"gpu-worker.mjs"),chat?"relay":"off"],{
      cwd:folder,env:{HOME:tmp,PATH:process.env.PATH},
    }));
    let lines = "";
    source.stderr.on("data",data=>{
      lines+=data;
      const all = lines.split("\n");
      lines=all.pop();
      for(const line of all) {
        if (shop && /^rax-(visit|sample) [a-z]+$/.test(line)) note(line);
        if(/^rax-av-marker \d+$/.test(line)) markers.push(Number(line.split(" ")[1]));
        if(/^(1080p|Standby|Following|Selecting|Game audio|Delayed PCM blocks|\d+ frames|(?:Abort|Timeout)?Error:|.*(seconds:|underruns:|retimed:|peak:)|Bowl flyover|Resumed stage)/.test(line))
          note(line.slice(0,120));
      }
    });
    camera=bridgeCamera(source,{sign:async(nonce,domain)=>{
      assert.equal(domain,"tiktok");
      return sign(null,Buffer.from("rax:"+domain+":"+nonce),privateKey).toString("base64");
    },relay:()=>{
      assert.ok(receiver);
      note("Encoded FLV arrived");
      relay = spawn(python,["-B","-c",'import relay,sys;relay.relay("rtmp://127.0.0.1:"+sys.argv[1]+"/live/calibration",confirm=True)',port],
        {cwd:dir,stdio:["pipe","pipe","inherit"]});
      observe("Relay",relay);
      if (!viaRelay && !echo) return relay;
      // With --jasellite only the synthetic, signed-out scene takes the SSH
      // round trip. The remote muxer writes straight back to stdout. It never
      // loads destinations, opens a listener or writes a file on Jasellite.
      // --jasellite-echo measures the updated local muxer with the same
      // network hop, without adding the installed muxer's own probe delay.
      if (viaRelay) hop=sshHop("cd ~/rax-live/toolchain/tv/rax-live && timeout " + (seconds+24) +
        " .venv/bin/python -B -c 'import relay;relay.relay(\"pipe:1\")'");
      assert.equal(hop.exitCode,null);
      const link = Object.assign(new EventEmitter(),{
        stdin:hop.stdin, stdout:relay.stdout, kill:()=>{hop.kill();relay.kill();},
      });
      for (const child of [hop,relay]) {
        child.once("exit",()=>link.emit("exit"));
        child.on("error",()=>link.emit("exit"));
      }
      relay.stdin.on("error",()=>link.emit("exit"));
      hop.stdout.on("error",()=>link.emit("exit"));
      hop.stdout.pipe(relay.stdin);
      note(echo ? "Private SSH echo" : "Private SSH round trip");
      return link;
    }});
    camera.on("message",msg=>{
      if(msg.type==="receipt") {
        receipts.push(msg.kind);
        note("Origin "+msg.kind);
      }
      if(msg.type==="quality") note("Camera "+msg.fps+" fps, audio "+msg.audio);
      if(msg.type==="encoding" && !receiver) {
        note("Encoder started");
        const receive=["-B",join(dir,"av-check.py"),"receive",output,port];
        if (playout) receive.push("--playout");
        receiver=observe("Receiver",spawn(python,receive,{cwd:dir,stdio:["ignore","inherit","inherit"]}));
        decoded=once(receiver,"exit");
      }
      if(msg.type==="feeding") {note("Video reached the relay");ready.resolve(true);}
    });
    camera.once("exit",()=>{ready.resolve(false);lost.resolve(false);});
    let feeding = false;
    const sample=()=>camera.send({type:"lease",present:true,live:chat && feeding});
    sample();
    pump=setInterval(sample,750);
    assert.ok(await Promise.race([ready.promise,delay(60000,false,{ref:false})]),"No video at the private relay");
    if (chat) {
      feeding = true;
      sample();
      camera.comment({user:"viewer",text:"+1 👋",join:true});
      camera.comment({user:"viewer",text:"A test comment"});
      camera.comment({user:"whistlegraph",text:phrase,hostId:"6747493538319287301",commentId:"1234567891234567890"});
    }
    if (shop) shopStart = performance.now();
    assert.ok(await Promise.race([delay(seconds*1000,true,{ref:false}),lost.promise]),"Camera lost during sample");
    note("Stopping local camera");
    stopped=once(source,"exit");
    camera.stop();
    await stopped;
    note("Camera exited");
    assert.equal((await Promise.race([decoded,delay(12000,[1],{ref:false})]))[0],0,"Decoder did not finish");
    await writeFile(join(output,"source.json"),JSON.stringify({events,markers,seconds,profile,clean,viaRelay,echo,playout,paint,spraying,shop,delayPCM,chat,receipts}));
    if (chat) assert.deepEqual(receipts.slice().sort(),["comment","host","join","voice"]);
    if (shop) {
      assert.deepEqual(events.filter(e=>e.text.startsWith("rax-visit ")).map(e=>e.text.slice(10)), shopRoute);
      assert.deepEqual(events.filter(e=>e.text.startsWith("rax-sample ")).map(e=>e.text.slice(11)), ["air","water"]);
    }
    if (playout) {
      await writeFile(join(output,"stream","done"),"");
      assert.equal((await Promise.race([viewed,delay(20000,[1],{ref:false})]))[0],0,"Live playback failed");
    }
    if (paint) assert.ok(spraying>=20,"Expected at least one second of spraying");
    if (delayPCM) assert.ok(events.some(e=>/^Delayed PCM blocks ([89]|[1-9]\d+)$/.test(e.text)),"Missing delayed PCM burst");
  }
} finally {
  clearInterval(bot);
  clearInterval(pump);
  camera?.stop();
  // On a broken SSH or RTMP connection, stop the private speaker and all
  // its sandbox processes, even if the stream never got an end marker.
  if (viewer?.pid && viewer.exitCode===null && viewer.signalCode===null) {
    try { process.kill(-viewer.pid,"SIGTERM"); } catch {}
  }
  for (const child of [source,hop,relay,receiver]) if (child?.exitCode===null) child.kill("SIGTERM");
  host?.terminate();
  await app.close();
  await rm(tmp,{recursive:true,force:true});
}
