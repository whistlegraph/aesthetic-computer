// One paid show. The local process owns the bill and the recovery journal.
// Jasellite owns the session, the temporary GPU SSH key and all media I/O.
import { execFile, spawn } from "node:child_process";
import { randomBytes } from "node:crypto";
import { access, mkdir, readFile, unlink, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { setTimeout as wait } from "node:timers/promises";
import { promisify } from "node:util";
import { account, checkPlan, doctl, dropletLease, plan } from "./gpu-droplet.mjs";
import { relayArchive } from "./gpu.mjs";
import { checkPublic, markPublic } from "./live-status.mjs";
import { studioSession, untilCut } from "./studio.mjs";

const run = promisify(execFile);
const state = join(homedir(),".local/state/rax-tv");
const showPath = join(state,"remote-show.json");
const started = performance.now();
const log = label => console.log(((performance.now()-started)/1000).toFixed(1)+"s "+label);
const ssh = ["-T","-oBatchMode=yes","-oForwardAgent=no","-oClearAllForwardings=yes",
  "-oConnectTimeout=7","-oServerAliveInterval=4","-oServerAliveCountMax=2","jasellite"];
async function send(command,input,timeout=15000) {
  const result = run("ssh",[...ssh,command],{timeout,maxBuffer:1048576});
  result.child.stdin.on("error",()=>{});
  result.child.stdin.end(input);
  return (await result).stdout.trim();
}
const remote = (script,timeout) => send("bash -se",script+"\n",timeout);
const unit = async (name,property) => (await run("systemctl",["--user","show",name,"-p",property,"--value"],{timeout:5000})).stdout.trim();
const keyData = key => key?.trim().split(/\s+/).slice(0,2).join(" ");
const base = name => ".local/state/rax-tv/"+name;
const folder = name => base(name)+"/toolchain/tv/rax-live";
const validName = name => /^rax-tv-[a-f0-9]{24}$/.test(name);
const machineName = name => name.replace(/^rax-tv-/,"rax-rtx-");
const first = x => Array.isArray(x)?x[0]:x;
const hasOrder = () => access(join(state,"order.json")).then(()=>true,e=>{
  if (e.code!=="ENOENT") throw e;
  return false;
});

// Only allowlisted stage durations from a single systemd invocation are
// exposed. Nothing from an SSH command, machine ID or chat gets copied.
const stages = new Map([
  ["ordering","order"],["booting","boot"],["connecting","connect"],
  ["preparing","setup"],["camera","camera"],["ready","ready"],
  ["handoff","handoff"],["live","video"],["TikTok public","public"],
  ["releasing","release"],["temporary key removed","clean"],
]);
export function parseTiming(journal, invocation) {
  const seconds = {};
  for (const line of journal.split("\n").reverse()) {
    let event;
    try { event = JSON.parse(line); } catch { continue; }
    const id = event?._SYSTEMD_INVOCATION_ID;
    if (!/^[0-9a-f]{32}$/.test(id) || invocation && id !== invocation) continue;
    const match = /^(\d{1,5}\.\d)s (.+)$/.exec(event.MESSAGE);
    if (!match) continue;
    const key = stages.get(match[2]);
    const deletion = /^GPU deletion verified in (\d{1,5}\.\d)s$/.exec(match[2]);
    if (!key && !deletion) continue;
    invocation = id;
    if (key) seconds[key] = Number(match[1]);
    if (deletion) seconds.delete = Number(deletion[1]);
  }
  return Object.keys(seconds).length ? seconds : undefined;
}
async function timings(active) {
  try {
    const id = active && await unit("rax-tv-remote","InvocationID");
    if (active && !id) return;
    const {stdout} = await run("journalctl",["--user","-u","rax-tv-remote.service","-n","125",
      "--no-pager","-o","json","--output-fields=MESSAGE,_SYSTEMD_INVOCATION_ID"],{timeout:3000});
    return parseTiming(stdout,id);
  } catch { /* reported timings are optional when journald is unavailable */ }
}

export function parseQuality(text, now=Date.now()) {
  const lines = text.split("\n").reverse();
  const camera = lines.map(line=>/^Camera (\d{1,2}) fps audio (ok|peak|gap|quiet)$/.exec(line)).find(Boolean);
  const chat = lines.map(line=>/^Chat (incoming|waiting|off|lost)$/.exec(line)).find(Boolean);
  let reader,quality;
  try {
    const r = JSON.parse(lines.find(l=>l.startsWith("{")));
    if (Number.isSafeInteger(r?.at) && Math.abs(now-r.at) <= 10000 &&
        ["incoming","off","waiting","lost"].includes(r.state)) reader = r.state;
    const q = r?.quality;
    if (Number.isSafeInteger(q?.at) && Math.abs(now-q.at)<=10000 && Number.isInteger(q.fps) &&
        q.fps>=0 && q.fps<=30 && ["ok","peak","gap","quiet"].includes(q.audio)) quality=q;
  } catch {}
  return {
    fps: quality?.fps ?? (camera && Number(camera[1])<=30 ? Number(camera[1]) : null),
    audio: quality?.audio || camera?.[2] || null,
    chat: reader || chat?.[1] || null,
    ...(reader && reader!=="off" ? {chatSource:"jasellite"} : {}),
  };
}

async function statusReport() {
  const raw = await readFile(showPath,"utf8").catch(e=>{if(e.code!=="ENOENT")throw e;});
  const show = raw && JSON.parse(raw);
  const running = await unit(show?.server?"rax-tv-server-seat":show?.studio?"rax-tv-studio":show?.presence?"rax-tv-follow":"rax-tv-remote","ActiveState").catch(()=>null);
  if (!raw) {
    if (["active","activating","deactivating"].includes(running))
      return {phase:running==="deactivating" ? "releasing" : "starting"};
    const lastRunSeconds=await timings(false);
    const billable=lastRunSeconds?.release + lastRunSeconds?.delete - lastRunSeconds?.order;
    return {phase:await hasOrder() ? "check-order" : "idle",lastRunSeconds,
      ...(Number.isFinite(billable) && billable>=0 ?
        {lastRunMaxComputeUsd:+(Math.max(60,billable)*plan.maxHourly/3600).toFixed(4)} : {})};
  }
  const {name,until,presence} = show;
  const manual=show.manual===true && !!studioSession(show.studio);
  if (!validName(name) || !(Number.isSafeInteger(until) || (manual && until===null))) throw Error("Bad operator state");
  const [report, visible, seconds] = await Promise.all([
    remote(`cd ${folder(name)} || exit 1
      if [[ -r phase ]]; then cat phase; else echo pending; fi
      journalctl --user -u ${name}.service --since '12 seconds ago' -o cat -n 100 --no-pager | grep -E '^(Camera|Chat) ' || :
      if [[ -r reader-status ]]; then cat reader-status; fi`).catch(()=>null),
    checkPublic().catch(()=>null),presence || show.studio ? undefined : timings(true)
  ]);
  const phase = report?.split("\n")[0];
  return {phase:running==="deactivating" || running==="active" && seconds?.release !== undefined ? "releasing" :
    running !== "active" ? "check-cleanup" :
    phase==="live" && visible!==true ? (visible===false?"checking":"unknown") :
    !report && seconds?.video !== undefined ? "unknown" :
    /^(connecting|preparing|camera|ready|live|ended|failed)$/.test(phase) ? phase :
    seconds?.boot !== undefined ? "booting" : seconds?.order !== undefined ? "ordering" : "starting",
    public:visible, until:manual ? null : new Date(until).toISOString(),
    secondsLeft:manual ? null : Math.max(0,Math.ceil((until-Date.now())/1000)),
    gpu:plan.slug, region:plan.region, mode:show.studio?"studio":presence?"follow":"once", ...parseQuality(report||""),seconds};
}

// Producer can keep showing a disconnected room. Billing and publication
// are separate facts. Ending a room in the browser is a deliberate action.
export async function roomReport(check=checkPublic) {
  const visible=await check().catch(()=>null);
  return {public:visible,...(visible!==false?{
    action:visible===true?"end-in-live-center":"verify-in-live-center",
    center:"https://livecenter.tiktok.com/producer",
  }:{})};
}

async function waitForPublic(timeout=480) {
  if (!Number.isInteger(timeout) || timeout<1 || timeout>7200) throw Error("Use a wait of 1 to 7200 seconds");
  const end = Date.now()+timeout*1000;
  for (;;) {
    const state = await statusReport();
    if (state.phase==="live" && state.public===true) return state;
    if (["idle","ended","failed","check-cleanup","check-order","releasing"].includes(state.phase) || Date.now()>=end) {
      process.exitCode = 1;
      return state;
    }
    await wait(Math.min(2200,end-Date.now()));
  }
}

async function stageRemote(name,handoff,session) {
  const dir = base(name);
  const archive = await relayArchive();
  await remote(`umask 077
    test ! -e "${dir}"
    if systemctl --user is-active --quiet rax-tv-follow; then exit 1; fi
    if systemctl --user is-active --quiet rax-live; then exit 1; fi
    if [[ -e .local/state/rax-tv/remote.lock ]]; then flock -n .local/state/rax-tv/remote.lock true; fi
    ${handoff ? "" : "flock -n .config/rax-live true"}
    test -r .config/rax-live/eye.pem
    test -x rax-live/toolchain/tv/rax-live/.venv/bin/python
    ${session ? `(cd ${session.directory}
      test -f saved-inputs
      test ! -e stop
      expect='Studio ready: youtube, twitch, tiktok'
      if [[ -f no-youtube ]]; then expect='Studio ready: twitch, tiktok'; fi
      ~/rax-live/toolchain/tv/rax-live/.venv/bin/python -B studio.py check | grep -Fxq "$expect")` : ""}
    mkdir -p -m700 "${dir}"`);
  await send("tar -xf - -C "+dir,archive);
  const pub = await remote(`umask 077
    cd ${folder(name)}
    ln -s "$HOME/rax-live/toolchain/tv/rax-live/.venv" .venv
    .venv/bin/python -B relay.py check confirm | grep -q 'video confirmation'
    ${process.env.RAX_TV_CHAT==="off" ? "" : "command -v google-chrome >/dev/null"}
    npm install --prefer-offline --no-fund --no-audit --no-save --ignore-scripts playwright-core@1.60.0 >/dev/null
    node -e "import('./gpu-show.mjs')"
    ssh-keygen -q -N '' -t ed25519 -C ${name} -f identity
    cat identity.pub`,45000);
  if (!new RegExp("^ssh-ed25519 [A-Za-z0-9+/=]+ "+name+"$").test(pub)) throw Error("Bad ephemeral key");
  return pub;
}

export function verifiedKey(keys,name,pub) {
  if (!validName(name) || !Array.isArray(keys)) throw Error("Unknown key inventory");
  const matches = keys.filter(row=>row.name===name);
  if (!matches.length) return;
  if (matches.length!==1 || !Number.isSafeInteger(matches[0].id) || matches[0].id<=0 ||
      !pub || keyData(matches[0].public_key)!==keyData(pub)) throw Error("Operator key mismatch");
  return String(matches[0].id);
}
async function register(name,pub) {
  const path = join(state,name+".pub");
  await writeFile(path,pub+"\n",{mode:0o600,flag:"wx"});
  const saved = first(await doctl("compute","ssh-key","import",name,"--public-key-file",path));
  const key = verifiedKey([saved],name,pub);
  if (!key) throw Error("Provider key unavailable");
  return key;
}
async function forget({name,team}) {
  if (!validName(name) || await account(doctl)!==team) throw Error("Wrong account");
  const file = join(state,name+".pub");
  const pub = await readFile(file,"utf8").catch(e=>{if(e.code!=="ENOENT")throw e;});
  const keys = () => doctl("compute","ssh-key","list");
  const id = verifiedKey(await keys(),name,pub);
  if (id) {
    // A lost DELETE response can still mean the provider removed the key.
    // Trust only a fresh inventory from the same account.
    await doctl("compute","ssh-key","delete",id,"--force").catch(()=>{});
    if (await account(doctl)!==team) throw Error("Wrong account");
    if (verifiedKey(await keys(),name,pub)) throw Error("Temporary key still registered");
  }
  await remote(`systemctl --user stop ${name}.service >/dev/null 2>&1 || :
    if systemctl --user is-active --quiet ${name}.service; then exit 1; fi
    rm -rf -- ${base(name)}`);
  if (pub) await unlink(file);
  await unlink(showPath);
  log("temporary key removed");
}
export async function recover(studio) {
  studioSession(studio);
  const raw = await readFile(showPath,"utf8").catch(e=>{if(e.code!=="ENOENT")throw e;});
  if (!raw) {
    if (await hasOrder()) throw Error("Check the independent GPU order");
    return;
  }
  const show = JSON.parse(raw);
  if (show.studio!==studio) throw Error("Camera belongs to a different show");
  if (!validName(show.name) || await account(doctl)!==show.team) throw Error("Wrong operator state");
  if (show.orderName !== undefined && show.orderName !== machineName(show.name)) throw Error("Wrong order name");
  await dropletLease().recover(show.orderName);
  await forget(show);
  await markPublic(false).catch(()=>{});
}

// One acquisition path for timed shows and presence. The latter carries
// only lease state and health over its control pipe. Media stays remote.
export function remoteSession({presence=false,studio,deferLaunch=false}={}) {
  const session=studioSession(studio);
  if (session && presence || deferLaunch && !session) throw Error("Conflicting camera modes");
  let launch;
  const name = "rax-tv-"+randomBytes(12).toString("hex"), dir = folder(name);
  const lease = dropletLease();
  const orderName = machineName(name);
  let acquired = false, owner, ready = false;
  async function acquire({signal,until,handoff=false,stage=log}) {
    const manual=!!session && until===untilCut;
    if (owner || session && handoff || (!manual &&
        (!Number.isSafeInteger(until) || until-Date.now()<118000 || until-Date.now()>7200000)))
      throw Error("Use a cutoff 2 to 120 minutes away");
    const [team,rate] = await Promise.all([account(doctl),checkPlan()]);
    signal.throwIfAborted();
    await mkdir(state,{mode:0o700,recursive:true});
    const record = {name,team,until:manual ? null : until,...(manual && {manual:true}),...(deferLaunch && {server:true}),orderName,presence,studio};
    await writeFile(showPath,JSON.stringify(record),{mode:0o600,flag:"wx",flush:true});
    owner = record;
    log("preparing relay at $"+rate+"/h");
    const pub = await stageRemote(name,handoff,session);
    signal.throwIfAborted();
    const key = await register(name,pub);
    log("temporary key verified");
    const {address,id} = await lease.create({key,signal,stage,expectedTeam:team,orderName});
    acquired = true;
    signal.throwIfAborted();
    const left = manual ? Infinity : Math.floor((until-Date.now())/1000);
    if (left<=30) throw Error("Not enough time");
    const command = `cd ${dir}
      exec systemd-run --quiet --user --collect ${presence?"--wait --pipe":""} --unit=${name} --working-directory="$PWD" \\
        --property=RuntimeMaxSec=${manual?"infinity":left+"s"} --property=TimeoutStopSec=5s \\
        --setenv=RAX_TV_ON_RELAY=1 --setenv=RAX_TV_CHAT=${session || process.env.RAX_TV_CHAT==="off"?"off":"incoming"} --setenv=PATH \\
        --setenv=RAX_TV_DENSITY=${!session && process.env.RAX_TV_DENSITY==="auto"?"auto":"720"} \\
        --setenv=RAX_TV_UNATTENDED=${!session && !presence && process.env.RAX_TV_UNATTENDED==="1"?"1":"0"} \\
        /usr/bin/flock -n -F "$HOME/.local/state/rax-tv/remote.lock" "$(command -v node)" gpu-show.mjs ${id} ${address} ${key} ${until}${session?" --studio "+studio:presence?" --presence":""}`;
    // A server show binds a new YouTube event between provisioning and
    // camera startup. Keep that API latency outside the short go window.
    if (deferLaunch) {launch=()=>remote(command);return;}
    if (!presence) return remote(command);
    // All variable arguments above are generated names, IDs, validated
    // IPv4 addresses or a fixed set of options. No credentials are passed.
    if (command.includes("'")) throw Error("Unexpected relay command");
    return spawn("ssh",[...ssh,"bash -ec '"+command+"'"],{stdio:["pipe","pipe","ignore"]});
  }
  const status = async () => remote(`cd ${dir}
    if ! systemctl --user is-active --quiet ${name}.service; then echo stopped
    elif [[ -f phase ]]; then cat phase; else echo starting; fi`,8000);
  async function waitReady(signal) {
    if (!session || !owner || !acquired || ready) throw Error("No pending studio camera");
    signal.throwIfAborted();
    if (launch) {
      if (Date.now()>=owner.until) throw Error("Show ended");
      const start=launch;
      launch=null;
      await start();
    }
    const end=Math.min(owner.manual ? Infinity : owner.until,Date.now()+360000);
    let last, heard=Date.now();
    while (Date.now()<end) {
      signal.throwIfAborted();
      // One stalled SSH status call must not end a paid rental. Only a
      // relay that stays silent for 45 seconds counts as lost.
      const phase=await status().catch(()=>null);
      if (phase===null) {
        if (Date.now()-heard>45000) throw Error("Studio camera unreachable");
        await wait(1000,null,{signal});
        continue;
      }
      heard=Date.now();
      if (!["starting","connecting","preparing","camera","ready"].includes(phase))
        throw Error("Studio camera unavailable: "+phase.slice(0,40));
      if (phase!==last) log(phase);
      last=phase;
      if (phase==="ready") {ready=true;return;}
      await wait(1000,null,{signal});
    }
    throw Error("Studio camera startup timed out");
  }
  async function activate(signal) {
    signal.throwIfAborted();
    if (!session || !owner || !ready || (!owner.manual && Date.now()>=owner.until)) throw Error("Unready studio camera");
    ready=false;
    await remote(`cd ${dir}
      test "$(cat phase)" = ready
      test -f ${session.directory}/tiktok.go
      test ! -e ${session.directory}/stop
      touch go`);
    log("handoff");
  }
  async function release() {
    if (!owner) return;
    const time = performance.now();
    log("releasing");
    // Never make billing cleanup wait for the SSH connection.
    const stop = remote("systemctl --user stop "+name+".service >/dev/null 2>&1 || :").catch(()=>{});
    await lease.release();
    if (acquired) log("GPU deletion verified in "+((performance.now()-time)/1000).toFixed(1)+"s");
    await stop;
    await forget(owner);
    owner = null;
  }
  return {name,dir,acquire,release,status,waitReady,activate};
}

async function publish(until,local,signal) {
  if (!/^(?:rax-full-live(?:-next)?|none)$/.test(local)) throw Error("Invalid local camera");
  const handoff = local!=="none";
  const original = handoff && await unit(local,"InvocationID");
  if (handoff && (!original || await unit(local,"ActiveState")!=="active" || !await checkPublic()))
    throw Error("No active public handoff");
  const {dir,acquire,release,status} = remoteSession();
  let onAir = false;
  try {
    await acquire({signal,until,handoff});
    const deadline = Math.min(Date.now()+360000,until);
    let last, authorized = false, live = false;
    while (Date.now()<deadline) {
      signal.throwIfAborted();
      const phase = await status();
      if (last!==phase) log(phase);
      last = phase;
      if (phase==="live") { onAir = live = true; break; }
      if (["failed","ended","stopped"].includes(phase)) throw Error("Camera unavailable");
      if (phase==="ready" && !authorized) {
        if (handoff) {
          if (await unit(local,"InvocationID")!==original || await unit(local,"ActiveState")!=="active" ||
              !await checkPublic()) throw Error("Original show changed");
          signal.throwIfAborted();
          await run("systemctl",["--user","stop",local],{timeout:11000});
        }
        signal.throwIfAborted();
        await remote("touch "+dir+"/go");
        authorized = true;
        log("handoff");
      }
      await wait(phase==="preparing"?1500:250,null,{signal});
    }
    if (!live) throw Error("Camera startup timed out");
    let confirmed = false, seen = Date.now(), errors = 0;
    while (Date.now()<until) {
      const active = await status().catch(()=>null);
      if (active==="live") errors = 0;
      else if (active || ++errors>=4) throw Error("Remote session lost");
      const visible = await checkPublic().catch(()=>null);
      if (visible) {
        if (!confirmed) log("TikTok public");
        confirmed = true;
        seen = Date.now();
      }
      if (visible!==null) await markPublic(visible).catch(()=>{});
      if (Date.now()-seen>120000) throw Error("No public confirmation");
      await wait(Math.max(0,Math.min(10000,until-Date.now())),null,{signal});
    }
  } finally {
    if (onAir) void markPublic(false).catch(()=>{});
    await release();
    if (onAir && !signal.aborted) {
      const room=await roomReport();
      if (room.action) console.warn("Check LIVE Center after disconnect",room.center);
    }
  }
}

if (import.meta.main) {
  const controller = new AbortController();
  for (const event of ["SIGTERM","SIGINT","SIGHUP"]) process.once(event,()=>controller.abort());
  const [mode,until,local] = process.argv.slice(2);
  try {
    if (mode==="status") console.log(JSON.stringify(await statusReport()));
    else if (mode==="public" || mode==="stopped") {
      const [status,room]=await Promise.all([mode==="stopped"?statusReport():{},roomReport()]);
      console.log(JSON.stringify({...status,...room}));
      if (mode==="stopped" && status.phase!=="idle") process.exitCode=1;
      else if (mode==="stopped" && room.public!==false) process.exitCode=3;
      else if (room.public===null) process.exitCode=1;
    }
    else if (mode==="wait") console.log(JSON.stringify(await waitForPublic(until===undefined?undefined:Number(until))));
    else if (mode==="cleanup") await recover();
    else if (mode==="--publish") await publish(Number(until),local,controller.signal);
    else throw Error("Invalid mode");
  } catch (error) {
    if (error.name!=="AbortError") {
      console.error(error.code==="GPU_UNAVAILABLE" ? "RTX 4000 unavailable" :
        error.cmd ? "Operator command failed" : error.message.slice(0,100));
      process.exitCode=1;
    }
  }
}
