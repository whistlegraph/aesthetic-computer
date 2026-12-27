// Both entry points use the same verified AC subject. Fleet workers have
// separate, slot-limited keys. The keeper's release socket is never involved.
import {createHash,randomBytes} from "node:crypto";
import {join} from "node:path";
import {Worker} from "node:worker_threads";
import {jsonBody} from "./pairing.mjs";

const digest = s => createHash("sha256").update(s).digest("hex");
const validDigest = s => typeof s === "string" && /^[a-f0-9]{64}$/.test(s);
const error = (code,message) => ({code,error:message});
const unavailable = () => error(503,"Aesel workers unavailable");
const forbidden = () => error(403,"Remote work is not enabled for this handle");
const ownerOf = account => account?.sub && account.handle && digest(account.sub);
const controls = /^(?:pause|resume|stop|retry|login|codex login|deploy|skip)(?:\s|$)/i;

function command(line,project) {
  if (typeof line !== "string" || !line.trim() || line.length>280) return;
  const text = line.trim();
  const action = /^(status|cancel|patch)(?:\s+([a-f0-9]{6}|[a-f0-9]{16}))?$/i.exec(text);
  if (action && (action[1].toLowerCase()==="status" || action[2]))
    return {action:action[1].toLowerCase(),id:action[2]?.toLowerCase()};
  const follow = /^follow\s+([a-f0-9]{6}|[a-f0-9]{16})\s+(.+)$/i.exec(text);
  if (follow) return {project,follow:follow[1].toLowerCase(),task:follow[2]};
  if (/^(?:status|cancel|patch|follow)(?:\s|$)/i.test(text) || controls.test(text)) return;
  const target = /^(ac|rax)(?:\s+(.+))?$/i.exec(text);
  if (target) return target[2] && {project:target[1].toLowerCase(),task:target[2]};
  return {project,task:text};
}

// Keep a failing store out of the game loop. In-flight writes are never
// replayed here. A client may retry with the original request or lease.
function store(config,onBoard,wake) {
  const pending = new Map();
  let thread,sequence = 0,closed = false,retryAt = 0;
  function settle(id,value) {
    const item = pending.get(id);
    if (!item) return;
    pending.delete(id);
    clearTimeout(item.timer);
    item.resolve(value);
  }
  function stop(current) {
    if (thread!==current) return;
    thread = undefined;
    if (!closed) {
      retryAt = Date.now()+30000;
      console.warn("[rax] Aesel store unavailable. Check the queue directory, permissions and limits.");
    }
    for (const id of pending.keys()) settle(id,unavailable());
    wake();
  }
  function open() {
    const current = thread = new Worker(new URL("../aesel/src/fleet-store.mjs",import.meta.url),
      {workerData:config,env:{},execArgv:[]});
    current.on("error",()=>stop(current));
    current.on("exit",()=>stop(current));
    current.on("message",({boards,wake:notify,id,result,failed})=>{
      if (current!==thread) return;
      if (boards) {
        for (const [owner,board] of boards) onBoard(owner,board);
        if (notify) wake();
        return;
      }
      settle(id,failed ? unavailable() : result);
    });
  }
  return (op,args) => {
    if (closed || Date.now()<retryAt || (pending.size>=256 && op!=="close")) return Promise.resolve(unavailable());
    if (op==="close") closed = true;
    if (!thread) {
      if (closed) return Promise.resolve();
      try { open(); } catch { stop(thread); return Promise.resolve(unavailable()); }
    }
    const current = thread, id = ++sequence;
    const {promise,resolve} = Promise.withResolvers();
    const timer = setTimeout(()=>{
      stop(current);
      void current.terminate();
    },8000);
    timer.unref();
    pending.set(id,{resolve,timer});
    try { current.postMessage({op,id,args}); }
    catch { stop(current); void current.terminate(); }
    return promise;
  };
}

export function askFleet({config,stateDir,keeper,verify,handleOf,connections,sync}) {
  if (typeof config === "string") config = JSON.parse(config);
  const {workers,handles=[keeper],daily=48,perAccount=Math.min(4,daily),parallel=2,observer} = config;
  const keys = new Map(), names = new Set();
  if (!stateDir || !Array.isArray(workers) || !workers.length || workers.length>32 ||
      ![daily,perAccount,parallel].every(Number.isSafeInteger) || daily<1 || daily>1000 ||
      perAccount<1 || perAccount>daily || parallel<1 || parallel>16 ||
      !Array.isArray(handles) || !handles.length || !handles.every(h=>typeof h==="string" && /^(?:\*|[a-z0-9._]{1,16})$/.test(h)) ||
      (observer!==undefined && !validDigest(observer))) throw Error("Invalid Aesel fleet configuration");
  for (const {name,sha256,slots} of workers) {
    if (typeof name!=="string" || !/^[a-z0-9_-]{1,32}$/.test(name) || names.has(name) || !validDigest(sha256) ||
        observer===sha256 || keys.has(sha256) || !Number.isSafeInteger(slots) || slots<1 || slots>16)
      throw Error("Invalid Aesel worker");
    names.add(name);
    keys.set(sha256,{name,slots});
  }
  const allowed = account => !!ownerOf(account) && (handles.includes("*") || handles.includes(account.handle.toLowerCase()));
  const waits = new Map(), seen = new Map();
  // One long poll per idle slot. Install it before querying the database
  // so a submission between the read and the wait cannot be missed.
  const online = () => [...seen.values()].filter(t=>Date.now()-t<45000).length;
  const wake = () => { for (const wait of waits.values()) wait.resolve(); };
  const matches = (m,owner) => m.signedIn && m.accountId && m.handle && m.ws?.readyState===1 &&
    digest(m.accountId)===owner && allowed({sub:m.accountId,handle:m.handle});
  function show(member,owner,board) {
    if (!matches(member,owner)) return;
    member.fleetBoard = {sub:member.accountId,board};
    sync(member);
  }
  const call = store({directory:join(stateDir,"aesel-work"),daily,perAccount,parallel}, (owner,board) => {
    for (const m of connections) if (m.accountId) show(m,owner,board);
  },wake);
  const timer = setInterval(()=>void call("sweep"),5000);
  timer.unref();
  void call("sweep");
  let closed = false;

  async function work(account,line,request,project) {
    if (!allowed(account)) return forbidden();
    const args = command(line,project);
    if (!args) return error(400,"Use status, cancel ID, patch ID or follow ID request");
    const owner = ownerOf(account);
    const result = args.action ? await call("inspect",{owner,...args}) : await call("submit",{owner,...args,request});
    if (result.error) return result;
    result.board ??= await call("board",owner);
    if (result.board.error) return unavailable();
    result.board.online = online();
    return result;
  }
  async function worker(req,res,key) {
    if (req.headers.origin || req.method!=="POST" || !key) return error(403,"Worker key required");
    const id = digest(key);
    if (id===observer) {
      if ((await jsonBody(req,256))?.op!=="demand") return error(403,"Read only");
      return {code:200,online:online(),...await call("demand")};
    }
    const agent = keys.get(id);
    if (!agent) return error(403,"Worker key required");
    const msg = await jsonBody(req,160*1024);
    if (!Number.isSafeInteger(msg?.slot) || msg.slot<0 || msg.slot>=agent.slots) return error(400,"Invalid slot");
    const slot = agent.name+"."+msg.slot;
    if (msg.op==="report") {
      const {id,lease,status,reason,base,patch,checks} = msg;
      const result = await call("report",{slot,id,lease,status,reason,base,patch,checks});
      if (result.code===200) {
        if (status==="interrupted") {
          seen.delete(slot);
          if (reason==="login" || reason==="capacity")
            for (let i=0;i<agent.slots;i++) seen.delete(agent.name+"."+i);
        } else seen.set(slot,Date.now());
      }
      return result;
    }
    if (msg.op!=="take") return error(400,"Unknown action");
    if (waits.has(slot)) return error(409,"Slot busy");
    const wait = Promise.withResolvers();
    waits.set(slot,wait);
    const timeout = setTimeout(wait.resolve,20000);
    res.once("close",wait.resolve);
    try {
      const result = await call("take",{slot});
      if (result.code===200 || result.code===204) seen.set(slot,Date.now());
      if (result.code!==204) return result;
      await wait.promise;
      return closed || res.destroyed ? {code:204} : call("take",{slot});
    } finally {
      clearTimeout(timeout);
      res.off("close",wait.resolve);
      waits.delete(slot);
    }
  }
  async function http(path,req,res) {
    const token = /^Bearer (\S{1,4096})$/.exec(req.headers.authorization || "")?.[1];
    if (path==="/aesel/worker") return worker(req,res,token);
    if (!["POST","GET"].includes(req.method)) return error(405,"GET or POST required");
    if (req.headers.origin && !["https://"+req.headers.host,"http://"+req.headers.host].includes(req.headers.origin))
      return error(403,"Same origin required");
    const account = token && await verify(token).catch(()=>null);
    if (!account?.sub) return error(401,"Sign in to Aesthetic Computer");
    const identity = {sub:account.sub,handle:handleOf(account)};
    if (req.method==="GET") return work(identity,"status");
    const body = await jsonBody(req,2048);
    // Publishing is the keeper's alone. Another sponsored handle keeps a
    // private proposal, and no worker key reaches this branch.
    if (body?.release) {
      if (!allowed(identity) || identity.handle.toLowerCase()!==keeper) return forbidden();
      const {id,phase,reason,projects} = body.release;
      return call("release",{owner:ownerOf(identity),id,phase,reason,projects});
    }
    return work(identity,body?.line,body?.request,"ac");
  }
  return {
    async http(path,req,res) {
      const {code,...body} = await http(path,req,res).catch(unavailable);
      if (!res.destroyed) res.writeHead(code,{"Content-Type":"application/json","Cache-Control":"private, no-store",
        "X-Content-Type-Options":"nosniff"}).end(code===204 ? undefined : JSON.stringify(body));
    },
    async joined(m) {
      const account = {sub:m.accountId,handle:m.handle};
      if (!allowed(account)) return;
      const owner = ownerOf(account);
      const board = await call("board",owner);
      if (board.asks?.length) show(m,owner,board);
    },
    async chat(m,line,note) {
      const account = {sub:m.accountId,handle:m.handle};
      if (/^patch\b/i.test(line)) return note("Use aesel patch ID at the AC prompt");
      const result = await work(account,line,randomBytes(16).toString("hex"),"rax");
      if (!matches(m,ownerOf(account))) {
        if (m.accountId===account.sub && result.error) note(result.error);
        return;
      }
      if (result.error) return note(result.error);
      const {ask,board} = result;
      if (board.asks.length) show(m,ownerOf(account),board);
      note(ask ? ask.project.toUpperCase()+" "+ask.id.slice(0,6)+" "+ask.prox+" "+ask.status :
        board.active+" active · "+board.waiting+" queued · "+board.online+" slots online");
    },
    async close() {
      closed = true;
      clearInterval(timer);
      wake();
      await call("close");
    },
  };
}

export function fleetCommand(text,isKeeper) {
  const line = /^aesel\s+(.+)$/i.exec(text)?.[1].trim();
  if (!line || controls.test(line)) return;
  // Keep the original keeper's release workflow, including voice and login.
  if (isKeeper && !/^(?:(?:ac|rax|cancel|follow|patch)(?:\s|$)|status\s+\S)/i.test(line)) return;
  return line;
}
