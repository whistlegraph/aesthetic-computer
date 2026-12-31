// A pinned, public source pack is shared in memory. Each slot writes only
// its own diff. Workers do not need a checkout, a vault or Git credentials.
import {execFile,execFileSync} from "node:child_process";
import {mkdir,readFile,writeFile,rm,stat} from "node:fs/promises";
import {dirname,join} from "node:path";
import {createConnection} from "node:net";
import {promisify} from "node:util";
import {engineeringCoder} from "../src/rax-coding.mjs";
import {readBlobs,applyEdits} from "../../rax/bin/ask-code.mjs";
import {gameplay,regression} from "../../rax/ask-code.mjs";
import {codexTurn} from "../../rax/bin/ask-codex.mjs";

const run = promisify(execFile);
const fail = reason => { throw Object.assign(Error(reason),{reason}); };
const publicAC = "public/aesthetic.computer/";
const modules = new Set((
  "prompt-layout prompt-commands prompt-kidlisp prompt-glaze-gpu rax-address " +
  "sky-paper sky-fx snowflakes hud-pack release-badge chunky-font text " +
  "type ui graph num painting-playback painting-state painting-png kidlisp " +
  "autocomplete agent-mark aesel-guide aesel-guide-sprite"
).split(" ").map(name=>publicAC+"lib/"+name+".mjs"));
const piece = /^public\/aesthetic\.computer\/disks\/(?:common\/)?[a-z0-9][a-z0-9-]{0,64}\.mjs$/;
const acTest = file => typeof file==="string" && /^tests\/[a-z][a-z0-9-]{1,55}\.test\.mjs$/.test(file);
const acFile = file => modules.has(file) || piece.test(file);
// The lander checks a reviewed patch against these same lists before a release.
export const allowed = {
  ac:file=>acFile(file) || (acTest(file) && /^tests\/(?:prompt|painting|kidlisp|piece|sky|graph|type|ui|text|hud|draw|color|pen|input)/.test(file)),
  rax:file=>gameplay.has(file) || regression(file),
};
export const tests = {ac:acTest,rax:regression};

// Test fixtures are separate from the model-visible and writable files.
// Preserve real relative imports for Prompt and Rax's view, HUD and audio.
const paths = (dir,names) => names.trim().split(/\s+/).map(name=>dir+name+".mjs");
const shared = "system/"+publicAC;
const qr = shared+"dep/@akamfoad/qr/qr.mjs";
const fixtures = {
  ac:new Set([qr,shared+"systems/nopaint.mjs",
    ...paths(shared+"disks/common/emoji-atlas/","atlas data"),
    ...paths(shared+"lib/",`
      aesel-work bag-address bird-choir chat-highlighting city-score color-codes color-highlighting
      december-baby duet-score fade-state ferry-score frame-capture gpu-frame ground-glass help hotlink
      iphone-display iphone-screen kidlisp-compile kidlisp-console kidlisp-execution kidlisp-kernel
      kidlisp-mesh kidlisp-url logs melody-highlighter melody-parser mention-roster merry-order
      note-colors notepat-convert notepat-programs pack-mode pads params parse pixel-sample platform
      quartet-score rich-text shop site-metadata sound/wave-timbre synth-slices synth-tape-format voice-moods
    `)]),
  rax:new Set([qr,"rax/bin/ask-node.mjs","rax/pieces/rail-rules.mjs",
    ...paths("xbox/live/","object-lisp scene3d scene3d-webgpu block-font"),
    ...paths(shared+"lib/",`
      aesel-guide-sprite chunky-font cursor-shape frame-chart gamepad graph hud-pack iphone-display
      iphone-screen num pixel-density pixel-font-data pixel-frame pmove rax-avatar rax-hair release-badge vox
    `),
    ...paths("rax/",`
      ask-word audio-health ball bell-grip bowl-stream caller chat-label comment-voice departure episode-hud
      episode-speech facecam-puppet ff80-mesh gib-gear gib-handle gib-kind gib-mirror gib-models gib-place
      gib-print gib-replay gib-showroom gib-t-product gib-tee gore-body gore-goo guest-title handle-alert handle-font immersive
      live-channels mime-sky net no-paint no-paint-model noodle object-compiler object-language objects
      pair-card pair-desk partition-chat partitions phones portrait profile prompt prompt-layer qr reel-format
      resident texture-loaders tiktok-ui trick-calls unifont wrist-share ywft-bold
    `)]),
};

function testFiles(root,base,project) {
  const set = fixtures[project], result = [];
  for (const dir of ["system","rax","xbox"]) {
    const paths = [...set].filter(name=>name.startsWith(dir+"/"));
    if (!paths.length) continue;
    for (const [file,text] of readBlobs(root,base,dir,paths,file=>set.has(dir+"/"+file)))
      if (!(dir==="rax" && gameplay.has(file)) && !(dir==="system" && project==="ac" && acFile(file)))
        result.push([dir+"/"+file,text]);
  }
  return result;
}

export function publicSnapshot(root,revision="HEAD") {
  if (revision!=="HEAD" && !/^[a-f0-9]{40}$/.test(revision)) fail("scope");
  const base = execFileSync("git",["rev-parse","--verify",revision+"^{commit}"],{cwd:root,encoding:"utf8"}).trim();
  return {base,
    fixtures:{ac:testFiles(root,base,"ac"),rax:testFiles(root,base,"rax")},
    ac:[...readBlobs(root,base,"system",["system/public/aesthetic.computer","system/tests"],allowed.ac)],
    rax:[...readBlobs(root,base,"rax",["rax"],allowed.rax)]};
}

export async function loadSnapshot(path) {
  if ((await stat(path)).size>64*1024*1024) fail("scope");
  const pack = JSON.parse(await readFile(path,"utf8"));
  if (typeof pack?.base!=="string" || !/^[a-f0-9]{40}$/.test(pack.base)) fail("scope");
  const validate = (rows,allow,limit)=>{
    if (!Array.isArray(rows) || rows.length>limit) fail("scope");
    const seen = new Set();
    for (const entry of rows) {
      if (!Array.isArray(entry) || entry.length!==2) fail("scope");
      const [file,text] = entry;
      if (typeof file!=="string" || !allow(file) || seen.has(file) || typeof text!=="string" ||
          text.includes("\0") || text.length>4*1024*1024) fail("scope");
      seen.add(file);
    }
  };
  for (const project of ["ac","rax"]) {
    const rows = pack[project];
    validate(rows,allowed[project],3000);
    if (!rows.length) fail("scope");
    pack[project] = new Map(rows);
    const prefix = project==="rax"?"rax/":"system/";
    validate(pack.fixtures?.[project],file=>fixtures[project].has(file) &&
      !(file.startsWith(prefix) && pack[project].has(file.slice(prefix.length))),fixtures[project].size);
  }
  return pack;
}

// One connection starts one sandbox under a fresh, unprivileged uid. The
// worker cannot choose the executable or pass a filename to a privileged user.
export async function isolatedCheck(input,signal,{socketPath="/run/aesel-check.sock"}={}) {
  let socket;
  try {
    const deadline=AbortSignal.timeout(55000);
    const stop=signal ? AbortSignal.any([signal,deadline]) : deadline;
    stop.throwIfAborted();
    const body=JSON.stringify(input);
    if (Buffer.byteLength(body)>48*1024*1024) fail("capacity");
    socket=createConnection({path:socketPath,signal:stop});
    socket.end(body);
    let stdout="";
    for await (const chunk of socket) {
      if (stdout.length+chunk.length>32) fail("capacity");
      stdout+=chunk;
    }
    stop.throwIfAborted();
    const result=stdout.trim();
    if (!["syntax","passed","reproduced","inconclusive"].includes(result)) fail("capacity");
    return result;
  } catch { fail("capacity"); }
  finally { socket?.destroy(); }
}

async function diff(workspace,tree,sources,changes,signal) {
  const root = join(workspace,"diff");
  await rm(root,{recursive:true,force:true});
  for (const [file,text] of changes) {
    for (const [side,source] of [["a",sources.get(file)],["b",text]]) {
      if (source===undefined) continue;
      const path = join(root,side,tree,file);
      await mkdir(dirname(path),{recursive:true,mode:0o700});
      await writeFile(path,source,{flag:"wx",mode:0o600});
    }
  }
  const result = await run("git",["diff","--no-index","--no-prefix","--no-renames","--no-color",
    "--no-ext-diff","--no-textconv","--","a","b"],{
    signal,cwd:root,timeout:10000,maxBuffer:98304,
    env:{PATH:process.env.PATH,GIT_CONFIG_NOSYSTEM:"1",GIT_CONFIG_GLOBAL:"/dev/null"},
  }).catch(e=>e);
  if (result.code!==1 || !result.stdout?.startsWith("diff --git ")) fail("scope");
  return result.stdout;
}

export function projectWorker({pack,model,turn=codexTurn,check=isolatedCheck}) {
  return async ({task,reference,previous,project,workspace,signal,phase}) => {
    const game = project==="rax", sources = pack[project];
    const isTest = game ? regression : acTest;
    const writable = new Set([...sources.keys()].filter(file=>game ? gameplay.has(file) : acFile(file)));
    const policy = game ? undefined : {isTest,writable,valid:files=>files.length>=2 && files.length<=9 &&
      files.filter(isTest).length===1 && files.every(file=>isTest(file) || writable.has(file))};
    const apply = edits=>applyEdits(edits,sources,policy);
    const validate = edits=>{
      try { apply(edits); }
      catch (error) { if (error.repair) return error.repair; throw error; }
    };
    let result;
    const verify = async edits=>{
      const changes = apply(edits);
      const changed = [...changes.keys()], test = changed.find(file=>isTest(file) && !sources.has(file));
      if (changed.some(file=>sources.get(file)===changes.get(file))) fail("scope");
      const code = [...sources].filter(([file])=>!isTest(file));
      const before = new Map(code).set(test,changes.get(test));
      const after = new Map([...code,...changes]);
      const context = {project,fixtures:pack.fixtures[project],test};
      const candidate = await check({...context,sources:[...after],changed},signal);
      if (candidate==="syntax") return "A changed file has invalid syntax. Review all edited lines.";
      if (candidate!=="passed") return "The new regression did not pass on the proposed tree. Use only the listed modules and Node test and assert.";
      if (await check({...context,sources:[...before],changed:[test]},signal)!=="reproduced")
        return "The test must demonstrate an assertion failure on the original source, then pass with the fix.";
      const patch = await diff(workspace,game?"rax":"system",sources,changes,signal);
      result = {patch,base:pack.base,checks:changed.length+2};
    };
    try {
      await engineeringCoder({project,model,turn})({task,reference,
        previousPatch:previous?.base===pack.base ? previous.patch : undefined,signal,sources,writable:[...writable],
        phase,validate,verify,onDecline:detail=>fail(detail==="review" || detail==="regression" ? detail : "scope")});
    } catch (error) {
      if (["scope","capacity","review","regression","login"].includes(error.reason)) throw error;
      fail(signal.aborted || error.name==="TimeoutError" ? "timeout" : "model");
    }
    if (!result) fail("regression");
    return result;
  };
}
