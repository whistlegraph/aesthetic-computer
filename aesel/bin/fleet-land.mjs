#!/usr/bin/env node
// The keeper's lander. A fleet worker ends at a reviewed private patch and
// holds no key that can publish. This runs beside the keeper's own session,
// on a host that can push: it claims each of the keeper's ready patches,
// checks it again on the knot's current main, commits it with comswizzle,
// releases it with ac-deploy and tells the queue it is live.
//
//   node aesel/bin/fleet-land.mjs --live [--projects rax,ac] [--once]
//
// Run it only from a clone made for it (git config aesel.lander true): every
// job resets that clone to the knot's main. See aesel/FLEET.md.
import {spawn} from "node:child_process";
import {existsSync} from "node:fs";
import {chmod,mkdtemp,rm,writeFile} from "node:fs/promises";
import {tmpdir} from "node:os";
import {join,resolve} from "node:path";
import {setTimeout as delay} from "node:timers/promises";

const fail = (reason,detail) => { throw Object.assign(Error(reason),{reason,detail}); };
const plain = file => typeof file==="string" && /^[A-Za-z0-9_@.\/-]{1,200}$/.test(file) && !file.includes("..");
const prefixes = {rax:"rax/",ac:"system/"};
// The commit's subject is the request's first sentence, cut at a word.
export function headline(task,limit=96) {
  const first = task.trim().replace(/\s+/g," ").split(/(?<=[.!?]) /)[0].replace(/[.!?]+$/,"");
  return first.length<=limit ? first : first.slice(0,first.lastIndexOf(" ",limit)>40 ? first.lastIndexOf(" ",limit) : limit)+"…";
}

// One child, its output kept in memory. A candidate's own output never
// leaves this function: callers read the exit status alone.
function exec(cmd,args,{cwd,env,timeout=60000,quiet=false}={}) {
  return new Promise((done,reject) => {
    const child = spawn(cmd,args,{cwd,env,stdio:["ignore","pipe",quiet?"ignore":"pipe"]});
    let stdout = "", stderr = "";
    const timer = setTimeout(()=>child.kill("SIGKILL"),timeout);
    child.stdout.on("data",chunk=>{ if (stdout.length<4<<20) stdout += chunk; });
    child.stderr?.on("data",chunk=>{ if (stderr.length<1<<16) stderr += chunk; });
    child.on("error",reject);
    child.on("close",code=>{ clearTimeout(timer); done({code,stdout,stderr}); });
  });
}

// Which files a reviewed patch may touch is decided here again, on the
// trusted side: the same lists the worker's source pack is built from.
export async function patchFiles(git,file,project,{allowed,isTest}) {
  const prefix = prefixes[project];
  if (!prefix) fail("scope");
  const stat = await git("apply","--numstat","--summary",file);
  if (stat.code!==0) fail("scope");
  const files = [], created = [];
  for (const line of stat.stdout.split("\n").filter(Boolean)) {
    const row = /^(\d+)\t(\d+)\t(.+)$/.exec(line);
    if (row) { files.push(row[3]); continue; }
    const made = /^ create mode 100644 (.+)$/.exec(line);
    if (!made) fail("scope"); // a removal, a rename, a mode change or a binary file
    created.push(made[1]);
  }
  const inside = files.map(path=>plain(path) && path.startsWith(prefix) ? path.slice(prefix.length) : fail("scope"));
  if (files.length<2 || files.length>12 || new Set(files).size!==files.length ||
      !inside.every(file=>allowed(file)) || !inside.some(isTest) ||
      !created.every(path=>files.includes(path) && isTest(path.slice(prefix.length)))) fail("scope");
  return {files,tests:files.filter(path=>isTest(path.slice(prefix.length)))};
}

const snapshot = ["rax","xbox/live/*.mjs","shared","lith/*.mjs","lith/package.json","system/tests",
  "system/public/aesthetic.computer/lib/*.mjs",":!system/public/aesthetic.computer/lib/disk.worker.*",
  "system/public/aesthetic.computer/disks","system/public/aesthetic.computer/systems",
  "system/public/aesthetic.computer/dep/@akamfoad","system/public/aesthetic.computer/boot.mjs"];

// The candidate's regression runs once more, against today's main, in a
// transient unit with no network, home, credentials or checkout. Only the
// snapshot of public source is mounted, read-only.
export async function isolatedCheck({root,project,tests,files,git}) {
  const stage = await mkdtemp(join(tmpdir(),"aesel-land-"));
  try {
    const env = {...process.env,GIT_INDEX_FILE:join(stage,"index")};
    const own = (...args)=>exec("git",["-C",root,...args],{env});
    if ((await own("read-tree","HEAD")).code!==0 || (await own("update-index","--add","--",...files)).code!==0) fail("release");
    const tree = (await own("write-tree")).stdout.trim();
    if (!/^[0-9a-f]{40}$/.test(tree)) fail("release");
    const dir = join(stage,"work");
    const packed = await exec("bash",["-c",'set -o pipefail; mkdir "$1" && git -C "$0" archive "$2" -- "${@:3}" | tar -xf - -C "$1" && chmod -R a+rX "$1"',
      root,dir,tree,...snapshot],{timeout:120000});
    if (packed.code!==0) fail("release");
    await chmod(stage,0o755);
    for (const test of tests) {
      const run = await exec("sudo",["-n","/usr/bin/systemd-run","--wait","--pipe","--quiet","--collect",
        "-p","DynamicUser=yes","-p","PrivateNetwork=yes","-p","ProtectHome=tmpfs","-p","ProtectSystem=strict",
        "-p","PrivateTmp=yes","-p","NoNewPrivileges=yes","-p","PrivateDevices=yes","-p","ProtectProc=invisible",
        "-p","MemoryMax=1024M","-p","TasksMax=64","-p","CPUQuota=200%","-p","Nice=12","-p","RuntimeMaxSec=120",
        "-p","RestrictSUIDSGID=yes","-p","TemporaryFileSystem=/run:ro",
        "-p","InaccessiblePaths=-/opt -/mnt -/srv -/media -/var/lib -/var/log -/etc/aesthetic-computer -/etc/ssh -/etc/aesel",
        "-p","BindReadOnlyPaths="+dir+":/work","-p","WorkingDirectory=/work","-E","HOME=/tmp","--",
        "/usr/local/bin/node",...(project==="rax" ? ["--import","./rax/bin/ask-node.mjs"] : []),
        "--test","--test-reporter=tap",test],{timeout:150000,quiet:true});
      if (run.code!==0 || !/^# pass [1-9]\d*$/m.test(run.stdout) || !/^# fail 0$/m.test(run.stdout)) fail("regression");
    }
  } finally { await rm(stage,{recursive:true,force:true}); }
}

export function lander({work,root,projects,rules,check=isolatedCheck,commit,deploy,log=()=>{},pollMs=10000,retryMs=60000,tries=3}) {
  const git = (...args)=>exec("git",["-C",root,...args]);
  const must = async (...args)=>{
    const run = await git(...args);
    if (run.code!==0) fail("release",args[0]);
    return run.stdout.trim();
  };
  const attempts = new Map();
  let stopped = false, wake;

  async function land({ask,task,patch}) {
    const {id,project,prox} = ask, short = id.slice(0,6);
    if (typeof patch!=="string" || !patch.startsWith("diff --git ") || typeof task!=="string") fail("scope");
    const stage = await mkdtemp(join(tmpdir(),"aesel-patch-"));
    try {
      const file = join(stage,"ask.patch");
      await writeFile(file,patch,{mode:0o600});
      // Every job starts from the knot's main. Nothing else lives in this clone.
      await must("fetch","-q","--no-tags","origin","main");
      await must("checkout","-q","-f","-B","main","refs/remotes/origin/main");
      await must("clean","-fdq","--","rax","system");
      const {files,tests} = await patchFiles(git,file,project,rules[project]);
      let rev;
      // A lander that stopped after its push finds the patch already on main.
      if ((await git("apply","--check","--reverse",file)).code===0) {
        rev = await must("rev-parse","refs/remotes/origin/main");
        log(short,"already on main",rev.slice(0,10));
      } else {
        if ((await git("apply","--check",file)).code!==0) fail("stale");
        await must("apply",file);
        log(short,"testing");
        await check({root,project,tests,files,git});
        const subject = (project==="rax" ? "Rax: " : "AC: ")+headline(task)+" (Aesel "+prox+" "+short+")";
        rev = await commit({root,message:subject,files});
        if (!/^[0-9a-f]{40}$/.test(rev)) fail("release","commit");
        log(short,"committed",rev.slice(0,10));
      }
      log(short,"deploying",rev.slice(0,10));
      await deploy({root,project,files,rev});
      return rev;
    } finally { await rm(stage,{recursive:true,force:true}); }
  }

  async function once() {
    const job = await work.release.next(projects);
    if (!job?.ask) return false;
    const id = job.ask.id, short = id.slice(0,6);
    log(short,"claimed",job.ask.project,job.ask.prox);
    try {
      const rev = await land(job);
      await work.release.live(id);
      attempts.delete(id);
      log(short,"live",rev.slice(0,10));
    } catch (error) {
      const reason = ["stale","scope","regression","release"].includes(error?.reason) ? error.reason : "release";
      const n = (attempts.get(id) || 0)+1;
      attempts.set(id,n);
      log(short,reason,...(error?.detail ? [error.detail] : []));
      // A push that lost a race or a release that did not verify is tried
      // again from a fresh main. A patch that no longer fits never is.
      if (reason==="release" && n<tries) {
        await work.release.back(id).catch(()=>{});
        await pause(retryMs);
      } else {
        attempts.delete(id);
        await work.release.failed(id,reason).catch(()=>{});
      }
    }
    return true;
  }
  const pause = ms => new Promise(done=>{
    const timer = setTimeout(done,ms);
    wake = ()=>{ clearTimeout(timer); done(); };
  });
  return {
    once,
    async start() {
      let failures = 0;
      while (!stopped) {
        try {
          if (await once()) { failures = 0; continue; }
          failures = 0;
          await pause(pollMs);
        } catch (error) {
          // The coordinator is away or the session lapsed: wait, then ask again.
          log("waiting",error?.status || error?.message || "");
          await pause(Math.min(120000,pollMs*2**Math.min(failures++,4)));
        }
      }
    },
    close() { stopped = true; wake?.(); },
  };
}

// comswizzle builds the commit from this clone's files, restamps import
// hashes and rebuilds the disk worker. The lander pushes and releases itself,
// in the foreground, so its verdict is the release's.
async function comswizzle({root,message,files}) {
  const env = {...process.env,AC_NO_AUTO_DEPLOY:"1"};
  const made = await exec(process.execPath,[join(root,"slab/bin/comswizzle"),"-m",message,...files],{cwd:root,env,timeout:300000});
  if (made.code!==0) fail("release","commit");
  const pushed = await exec("git",["-C",root,"push","-q","origin","main"],{timeout:90000});
  if (pushed.code!==0) fail("release","push");
  return (await exec("git",["-C",root,"rev-parse","refs/heads/main"])).stdout.trim();
}
async function acDeploy({root,files}) {
  const game = files.every(file=>file.startsWith("rax/"));
  const run = await exec(process.execPath,[join(root,"slab/bin/ac-deploy"),...(game ? ["rax"] : [])],
    {cwd:root,timeout:game ? 300000 : 1200000});
  if (run.code!==0) fail("release",game ? "rax" : "lith");
}

if (import.meta.main) {
  const args = process.argv.slice(2), flag = name=>args.includes(name);
  const listed = args[args.indexOf("--projects")+1];
  const projects = flag("--projects") ? String(listed).split(",") : ["ac","rax"];
  const root = resolve(import.meta.dirname,"../..");
  const git = async (...a)=>(await exec("git",["-C",root,...a])).stdout.trim();
  if (!flag("--live") || !projects.length || !projects.every(p=>p in prefixes) ||
      await git("config","--local","--get","aesel.lander")!=="true" || await git("branch","--show-current")!=="main" ||
      !existsSync(join(root,"slab/bin/comswizzle"))) {
    console.error("Run fleet-land.mjs --live from the clone made for it. See aesel/FLEET.md.");
    process.exitCode = 2;
  } else {
    const {freshSession} = await import("../../shared/ac-token.mjs");
    const {engineering} = await import("../src/fleet.mjs");
    const {allowed,tests} = await import("./fleet-project.mjs");
    const session = {async token() {
      const current = await freshSession();
      if (current?.user?.handle?.replace(/^@/,"").toLowerCase()!=="jeffrey") throw Error("Keeper login required");
      return current.access_token;
    }};
    const rules = {ac:{allowed:allowed.ac,isTest:tests.ac},rax:{allowed:allowed.rax,isTest:tests.rax}};
    const worker = lander({work:engineering({session}),root,projects,rules,commit:comswizzle,deploy:acDeploy,log:console.log});
    process.once("SIGINT",worker.close);
    process.once("SIGTERM",worker.close);
    console.log("landing",projects.join(","));
    if (flag("--once")) await worker.once();
    else await worker.start();
  }
}
