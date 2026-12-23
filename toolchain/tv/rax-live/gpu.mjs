import { execFile, spawn } from "node:child_process";
import { lstat, mkdtemp, open, rm, stat } from "node:fs/promises";
import { tmpdir } from "node:os";
import { isAbsolute, join } from "node:path";
import { setTimeout as delay } from "node:timers/promises";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";
import { bridgeCamera } from "./gpu-camera.mjs";
import { checkPlan, doctl, dropletLease } from "./gpu-droplet.mjs";

const run = promisify(execFile);
const root = fileURLToPath(new URL("../../../",import.meta.url));
const station = "toolchain/tv/rax-live/";
const files = ["gpu-setup","gpu-worker.mjs","gpu-browser.mjs","full-client.mjs",
  ...["audio","call","chant","chat","director","overlay","pickup","recovery","shop","shot","sign","tide","timing","tour","voice"]
    .map(name=>"live-"+name+".mjs")].map(file=>station+file);

// Whitelist only code used by the spectator. Never ship the checkout, home,
// relay, local browser profile, operator scripts or doctl configuration.
async function archive(members) {
  const args = ["-cf","-","rax/film/camera.mjs",...files,...members];
  const {stdout} = await run("tar",args,{cwd:root,encoding:"buffer",maxBuffer:2**20,timeout:10000});
  return stdout;
}
export const cameraArchive = () => archive([]);

// An independent allowlist keeps relay code off the GPU. Ship the entire
// relay checkout in one SSH transfer, before the meter starts.
export const relayArchive = () => archive(["gpu.mjs","gpu-camera.mjs",
  "gpu-droplet.mjs","gpu-show.mjs","studio.mjs","relay.py"].map(name=>station+name));

export async function credentials(config = process.env, api = doctl) {
  const key = config.RAX_TV_GPU_KEY_ID, identity = config.RAX_TV_GPU_IDENTITY;
  if (!/^[1-9]\d{0,15}$/.test(key || "") || !identity || !isAbsolute(identity) ||
      /[\s%]/.test(identity)) throw Error("Set RAX_TV_GPU_KEY_ID and RAX_TV_GPU_IDENTITY");
  const info = await stat(identity);
  if (!info.isFile() || info.mode & 0o077) throw Error("GPU identity must be private");
  const record = await api("compute","ssh-key","get",key);
  const known = Array.isArray(record) ? record[0] : record;
  // Fail before creating an instance if unattended SSH cannot use this key.
  const publicKey = await run("ssh-keygen",["-y","-P","","-f",identity],{timeout:5000});
  const parts = value => value?.trim().split(/\s+/).slice(0,2).join(" ");
  if (String(known?.id) !== key || parts(known.public_key) !== parts(publicKey.stdout))
    throw Error("GPU key does not match");
  return {key,identity};
}

function sshArgs(address,identity,directory) {
  return ["-F","/dev/null","-T","-oBatchMode=yes","-oIdentitiesOnly=yes","-oForwardAgent=no",
    "-oClearAllForwardings=yes","-oConnectTimeout=5","-oServerAliveInterval=5","-oServerAliveCountMax=2",
    "-oStrictHostKeyChecking=accept-new","-oUserKnownHostsFile="+join(directory,"hosts"),
    "-oGlobalKnownHostsFile=/dev/null","-i",identity,"root@"+address];
}
function prepare(args,id,archive,signal) {
  const command = "set -eu; test \"$(curl --noproxy '*' -fsS --max-time 3 " +
    "http://169.254.169.254/metadata/v1/id)\" = " + id +
    "; mkdir -m 755 /opt/rax; tar -C /opt/rax -xf -; bash /opt/rax/" + station + "gpu-setup " + id;
  const result = run("ssh",[...args,command],{signal,timeout:285000,maxBuffer:4*1024*1024});
  result.child.stdin.on("error",()=>{});
  result.child.stdin.end(archive);
  return result;
}
const asCamera = "cd /opt/rax/" + station + " && exec runuser -u rax -- ";

// Run only the unsigned preview path. The SSH command has no output
// filename, relay, account session or destination supplied by the caller.
export const previewCommand = "env RAX_TV_DENSITY=auto RAX_TV_FPS=30 RAX_TV_GPU=1 " +
  "RAX_TV_PREVIEW_ORBIT=1 RAX_TV_CHAT=off node full-client.mjs preview pipe:1";
async function readPreview(ssh,signal,started) {
  const capture = run("ssh",[...ssh,asCamera+previewCommand],{
    signal,timeout:95000,encoding:"buffer",maxBuffer:48*1024*1024,
  });
  capture.child.stdout.once("data",started);
  return (await capture).stdout;
}

export function createGpu({lease = dropletLease(), auth = credentials, archive = cameraArchive,
  probe = run, setup = prepare, wait = delay, launch = spawn, bridge = bridgeCamera,
  capture = readPreview} = {}) {
  let dir, ssh;
  async function acquire({signal,stage}) {
    const {key,identity} = await auth();
    const payload = await archive();
    signal.throwIfAborted();
    dir = await mkdtemp(join(tmpdir(),"rax-rtx-"));
    const {address,id} = await lease.create({key,signal,stage});
    const args = sshArgs(address,identity,dir);
    for (let attempt = 0; attempt < 40; attempt++) {
      signal.throwIfAborted();
      try {
        await probe("ssh",[...args,"true"],{timeout:7500,signal});
        break;
      } catch {
        if (attempt === 39) throw Error("GPU SSH unavailable");
        await wait(2500,null,{signal});
      }
    }
    signal.throwIfAborted();
    stage("preparing");
    const {stdout} = await setup(args,id,payload,signal);
    if (!stdout.trimEnd().endsWith("RTX camera ready")) throw Error("Camera preflight failed");
    signal.throwIfAborted();
    ssh = args;
  }

  return {
    acquire,
    preview(signal,started) {
      if (!ssh) throw Error("Camera is not ready");
      return capture(ssh,signal,started);
    },
    launch({relayChat = false, density = "auto", studio = false, manual = false, unattended = false} = {}) {
      if (!ssh) throw Error("Camera is not ready");
      if (manual && !studio) throw Error("Manual cutoff requires a studio");
      if (unattended && studio) throw Error("A studio is already unattended");
      const chat = studio ? "studio" : process.env.RAX_TV_CHAT === "off" ? "off" : relayChat ? "relay" : "incoming";
      const resolution = density === "720" ? " 720" : "";
      return bridge(launch("ssh",[...ssh,asCamera+"node gpu-worker.mjs "+chat+resolution+(manual ? " --until-cut" : "")+
        (unattended ? " --unattended" : "")]));
    },
    async release() {
      ssh = null;
      try { await lease.release(); }
      finally {
        if (dir) await rm(dir,{recursive:true,force:true});
        dir = null;
      }
    },
  };
}

// The first supervised rental can measure the cold start and destruction
// without an armed station, a signed camera or an active TikTok destination.
export async function privateTrial(path,{gpu,signal=AbortSignal.timeout(480000),log=console.log,clock=()=>performance.now()}) {
  if (!path || !isAbsolute(path) || !path.endsWith(".flv")) throw Error("Choose a new absolute FLV path");
  const file = await open(path,"wx",0o600);
  const start = clock();
  const stage = name => log(((clock()-start)/1000).toFixed(1)+"s "+name);
  let bytes;
  try {
    try {
      signal.throwIfAborted();
      await gpu.acquire({signal,stage});
      signal.throwIfAborted();
      stage("camera");
      bytes = await gpu.preview(signal,()=>stage("first video bytes"));
      if (bytes.length < 9 || bytes.toString("hex",0,9) !== "464c56010500000009")
        throw Error("No stereo camera stream");
    } finally {
      stage("checking removal");
      await gpu.release();
      stage("no pending GPU");
    }
    await file.writeFile(bytes);
  } finally {
    const saved = await file.stat();
    await file.close();
    if (!saved.size) {
      const item = await lstat(path).catch(()=>null);
      if (item && item.dev===saved.dev && item.ino===saved.ino) await rm(path);
    }
  }
}

async function runTrial(path) {
  const cancel = new AbortController();
  const stop = () => cancel.abort();
  for (const event of ["SIGINT","SIGTERM","SIGHUP"]) process.once(event,stop);
  try {
    await privateTrial(path,{gpu:createGpu(),signal:AbortSignal.any([cancel.signal,AbortSignal.timeout(480000)])});
  } finally {
    for (const event of ["SIGINT","SIGTERM","SIGHUP"]) process.off(event,stop);
  }
  const {stdout} = await run("ffprobe",["-v","error","-f","flv","-count_packets","-show_streams","-of","json",path],
    {timeout:15000});
  const {streams} = JSON.parse(stdout);
  if (!streams.some(s=>s.codec_name==="h264" && Number(s.nb_read_packets)>=750) ||
      !streams.some(s=>s.codec_name==="aac" && s.channels===2 && Number(s.sample_rate)===48000 &&
        Number(s.nb_read_packets)>=1150)) throw Error("Incomplete private recording");
  console.log("Private H.264 and stereo AAC preview verified");
}

if (import.meta.main) {
  try {
    const mode = process.argv[2];
    if (mode === "--rent-preview" && process.argv.length === 4) {
      await runTrial(process.argv[3]);
    } else if (process.argv.length !== 3) throw Error("Unexpected arguments");
    else if (mode === "plan" || mode === "check") {
      const rate = await checkPlan();
      await cameraArchive();
      console.log("RTX 4000 Ada · Toronto · $" + rate.toFixed(2) + "/hr · catalog only, no GPU ordered");
      if (mode === "check" || process.env.RAX_TV_GPU_KEY_ID || process.env.RAX_TV_GPU_IDENTITY) {
        await credentials();
        console.log("Registered key matches the local identity");
      } else console.log("Remote shows create a temporary SSH key. Private GPU previews and --rtx need a registered key.");
    } else if (mode === "cleanup") {
      await dropletLease().recover();
      console.log("No pending local GPU order");
    } else throw Error("Unknown GPU command");
  } catch {
    console.error(process.argv[2] === "--rent-preview" ? "Private trial failed. Check the output path and GPU removal." :
      process.argv[2] === "cleanup" ? "Removal unconfirmed. Check DigitalOcean and the local order." :
      "Check the DigitalOcean context, RTX plan, SSH identity and camera files. No GPU ordered.");
    process.exitCode = 1;
  }
}
