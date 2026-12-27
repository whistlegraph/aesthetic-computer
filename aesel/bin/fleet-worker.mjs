#!/usr/bin/env node
// Operator entry point. Credentials are read from a private file, never a
// command argument, environment variable, release bundle or Git checkout.
import {createHash,randomBytes} from "node:crypto";
import {privateJson} from "./fleet-config.mjs";
import {readFile,rename,rm,writeFile} from "node:fs/promises";
import {fileURLToPath,pathToFileURL} from "node:url";
import vm from "node:vm";
import {codexAccount,codexTurn} from "../../rax/bin/ask-codex.mjs";
import {fleetWorker} from "../src/fleet.mjs";
import {isolatedCheck,loadSnapshot,projectWorker,publicSnapshot} from "./fleet-project.mjs";

const root = fileURLToPath(new URL("../../",import.meta.url));
const valid = ({token,model,slots,name}={}) =>
  typeof token==="string" && /^[0-9a-f]{64}$/.test(token) &&
  typeof model==="string" && /^[a-z0-9][a-z0-9.-]{1,63}$/.test(model) &&
  Number.isSafeInteger(slots) && slots>=1 && slots<=16 &&
  typeof name==="string" && /^[a-z0-9_-]{1,32}$/.test(name);

export async function enroll(file,name,slots,model) {
  const token = randomBytes(32).toString("hex");
  const config = {name,slots,model,token};
  if (!valid(config)) throw Error("Invalid worker");
  await writeFile(file,JSON.stringify(config)+"\n",{mode:0o600,flag:"wx"});
  return {name,slots,sha256:createHash("sha256").update(token).digest("hex")};
}

export async function pack(file,revision,repository=root) {
  const snapshot = publicSnapshot(repository,revision);
  const partial = file+"."+randomBytes(8).toString("hex");
  try {
    await writeFile(partial,JSON.stringify(snapshot),{mode:0o600,flag:"wx"});
    await loadSnapshot(partial);
    await rename(partial,file);
  } finally { await rm(partial,{force:true}); }
  console.log(JSON.stringify({base:snapshot.base,ac:snapshot.ac.length,rax:snapshot.rax.length}));
}

const entries = {
  ac:[["public/aesthetic.computer/disks/prompt.mjs","halt"]],
  rax:[["sfx.mjs","Sfx"],["view.mjs","createView"],["hud-strips.mjs","askRows"]],
};

// Release-time preflight. Parse static imports without executing candidate
// modules. Use the same browser aliases and entry points as the Linux test.
export async function verifyImports(pack) {
  const base = pathToFileURL(root).href;
  for (const project of Object.keys(entries)) {
    if (project==="rax") await import("../../rax/bin/ask-node.mjs");
    const prefix = project==="ac"?"system/":"rax/";
    const files = new Map(pack.fixtures[project]);
    for (const [file,text] of pack[project]) files.set(prefix+file,text);
    const paths = new Set(entries[project].map(([file])=>prefix+file));
    for (const file of paths) {
      if (!files.has(file)) throw Error("Missing "+project+" sandbox import: "+file);
      const module = new vm.SourceTextModule(files.get(file),{identifier:file});
      const imports = module.moduleRequests?.map(r=>r.specifier) ?? module.dependencySpecifiers;
      for (const specifier of imports) {
        if (specifier.startsWith("node:")) continue;
        const url = import.meta.resolve(specifier,base+file);
        if (!url.startsWith(base)) throw Error("External sandbox import in "+file);
        paths.add(url.slice(base.length).split(/[?#]/)[0]);
      }
    }
  }
}

export async function probeSandbox(check=isolatedCheck,pack) {
  for (const project of Object.keys(entries)) {
    const tests = project==="ac" ? "tests/" : "test/";
    const test = tests+"worker-probe.test.mjs";
    const sources = [...pack[project]].filter(([file])=>!file.startsWith(tests));
    const imports = entries[project].map(([file,name])=>'import {'+name+'} from "../'+file+'";').join("\n");
    const checks = entries[project].map(([,name])=>'assert.equal(typeof '+name+',"function");').join("\n");
    sources.push([test,'import test from "node:test"; import assert from "node:assert/strict";\n'+imports+
      '\ntest("probe",()=>{'+checks+'});']);
    const request = {project,sources,fixtures:pack.fixtures[project],test,changed:[test]};
    if (await check(request,AbortSignal.timeout(55000))!=="passed")
      throw Error("Test isolation unavailable");
  }
}

// A valid account and even a successfully created thread need not have
// inference access. Prove it once before advertising any slots. Recheck
// the catalog without spending turns while this profile stays healthy.
export function providerGate(model,{account=codexAccount,turn=codexTurn,now=Date.now}={}) {
  let verified=false, until=0, retryAt=0, failures=0, pending, generation=0;
  function reset() { verified=false; until=0; generation++; }
  async function check(version) {
    try {
      if (!await account({model}) || version!==generation) return false;
      if (!verified) {
        const reply = await turn({model,signal:AbortSignal.timeout(45000),tools:[],
          instructions:"Reply with ready set to true. Use no tools.",
          content:{ready:true},limit:128,
          schema:{type:"object",additionalProperties:false,required:["ready"],properties:{ready:{type:"boolean"}}}});
        if (JSON.parse(reply.text)?.ready!==true || version!==generation) return false;
      }
      verified=true;
      failures=0;
      until=now()+300000;
      return true;
    } catch { return false; }
  }
  function ready() {
    if (now()<retryAt) return false;
    if (verified && now()<until) return true;
    pending ??= check(generation).then(ok=>{
      if (!ok) {
        reset();
        retryAt=now()+Math.min(300000,60000*2**Math.min(failures++,3));
      }
      return ok;
    }).finally(()=>{ pending=undefined; });
    return pending;
  }
  return {ready,reset};
}

async function start(file,path,probeOnly) {
  if (process.platform!=="linux" || process.getuid()===0 || Number(process.versions.node.split(".")[0])<24)
    throw Error("Use a non-root Linux worker with Node 24 or later");
  const config = await privateJson(file,{worker:true});
  if (!valid(config)) throw Error("Invalid worker");
  const {token,slots,model,name} = config;
  const pack = await loadSnapshot(path);
  await probeSandbox(isolatedCheck,pack);
  const provider = providerGate(model);
  const logReady = () => console.log(JSON.stringify({name,slots,model,base:pack.base}));
  if (probeOnly) {
    if (!await provider.ready()) throw Error("Check the Codex login and model access");
    return logReady();
  }
  let refresh, retest = false, online;
  async function admit() {
    const mem = await readFile("/proc/meminfo","utf8");
    if (!(Number(/^MemAvailable:\s+(\d+)/m.exec(mem)?.[1])>=1024*1024)) return false;
    refresh ??= (async()=>{
      if (retest) {
        await probeSandbox(isolatedCheck,pack);
        retest = false;
      }
      const ok = await provider.ready();
      if (ok!==online) {
        online=ok;
        if (ok) logReady();
        else console.warn("Slots paused. Check the Codex login and model access.");
      }
      return ok;
    })().finally(()=>{ refresh = null; });
    return refresh;
  }
  const service = fleetWorker({
    token,slots,admit,work:projectWorker({model,pack}),
    unavailable:reason=>{ if (reason==="login") provider.reset(); else retest=true; },
    reserveBytes:2*1024**3+slots*256*1024**2,
    log:(slot,prox,status)=>console.log(JSON.stringify({slot,prox,status})),
  });
  for (const signal of ["SIGTERM","SIGINT"]) process.once(signal,service.close);
  await service.start();
}

if (import.meta.main) {
  process.umask(0o077);
  const [command,file,...args] = process.argv.slice(2);
  try {
    if (command==="enroll" && args.length===3)
      console.log(JSON.stringify(await enroll(file,args[0],Number(args[1]),args[2])));
    else if (command==="pack" && file && args.length<=1) await pack(file,args[0]);
    else if ((command==="run" || command==="probe") && args.length===1) await start(file,args[0],command==="probe");
    else {
      console.error("fleet-worker.mjs enroll FILE NAME SLOTS MODEL | pack FILE [REVISION] | probe|run FILE PACK");
      process.exitCode = 2;
    }
  } catch (err) {
    const safe = ["Use a non-root Linux worker with Node 24 or later","Expected a private file",
      "Invalid worker","Check the Codex login and model access","Test isolation unavailable","Check worker key and slot count"];
    console.error(safe.includes(err.message) ? err.message : "Worker setup failed. Check files, permissions, login and the isolated test runner.");
    process.exitCode = 1;
  }
}
