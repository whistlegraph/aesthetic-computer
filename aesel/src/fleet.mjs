// Independent of the keeper's live Rax listener. A fleet key can only
// claim work and report progress for its configured slots.
import {randomBytes} from "node:crypto";
import {lstat,mkdir,mkdtemp,readdir,rm,statfs} from "node:fs/promises";
import {join} from "node:path";
import {setTimeout as delay} from "node:timers/promises";
import {ACSession,SITE,USER_AGENT} from "./ac-session.mjs";
import {cacheDir} from "./paths.mjs";
import {proxEggName} from "./names.mjs";
import {validThreadId} from "./thread-code.mjs";
import {SlabSession} from "./slab-session.mjs";
import {Transcript} from "./transcript.mjs";

async function post(fetchImpl,endpoint,token,body,signal) {
  const res = await fetchImpl(SITE+"/rax/aesel/"+endpoint,{
    method:"POST",redirect:"error",cache:"no-store",signal,
    headers:{"User-Agent":USER_AGENT,"Content-Type":"application/json",Authorization:"Bearer "+token},
    body:JSON.stringify(body),
  });
  if (!res.ok) throw Object.assign(Error("Aesel request failed (HTTP "+res.status+")"),{status:res.status});
  return res.status===204 ? {} : res.json();
}

export function engineering({session=new ACSession(),fetchImpl=fetch}={}) {
  async function send(line,request=randomBytes(16).toString("hex")) {
    const token = await session.token();
    if (!token) throw Error("Sign in to Aesthetic Computer");
    return post(fetchImpl,"work",token,{line,request},AbortSignal.timeout(12000));
  }
  // The keeper's lander alone: claim a reviewed patch, then settle it.
  async function release(body) {
    const token = await session.token();
    if (!token) throw Error("Sign in to Aesthetic Computer");
    return post(fetchImpl,"work",token,{release:body},AbortSignal.timeout(12000));
  }
  const id = value => {
    if (typeof value!=="string" || !/^(?:[a-f0-9]{6}|[a-f0-9]{16})$/.test(value)) throw Error("Invalid ask ID");
    return value;
  };
  return {
    submit(task,{project="ac",request}={}) {
      if (!["ac","rax"].includes(project) || typeof task!=="string" || !task.trim()) throw Error("Invalid ask");
      return send(project+" "+task,request);
    },
    status:value=>send(value===undefined ? "status" : "status "+id(value)),
    cancel:value=>send("cancel "+id(value)),
    patch:value=>send("patch "+id(value)),
    follow:(value,task,request)=>send("follow "+id(value)+" "+task,request),
    release:{
      next:projects=>release({phase:"next",...(projects && {projects})}),
      live:value=>release({id:id(value),phase:"live"}),
      back:value=>release({id:id(value),phase:"ready"}),
      failed:(value,reason)=>release({id:id(value),phase:"failed",reason}),
    },
  };
}

const allowedReasons = new Set(["capacity","login","model","scope","review","regression","syntax","stale","timeout","interrupted"]);
const phases = ["working","reviewing","testing"];
function validJob(job) {
  return job && typeof job.id==="string" && /^[0-9a-f]{16}$/.test(job.id) && validThreadId(job.thread) &&
    job.prox===proxEggName(job.thread) && ["ac","rax"].includes(job.project) &&
    typeof job.lease==="string" && /^[a-f0-9]{48}$/.test(job.lease) && job.leaseMs===45000 &&
    typeof job.task==="string" && job.task.length<=256 && job.task.trim() &&
    (job.reference===undefined || (typeof job.reference==="string" && job.reference.length<=256)) &&
    (job.previous===undefined || (job.reference && /^[0-9a-f]{40}$/.test(job.previous?.base) &&
      typeof job.previous.patch==="string" && job.previous.patch.startsWith("diff --git ") &&
      Buffer.byteLength(job.previous.patch)<=98304));
}

// Reserve a real private directory before advertising a free slot. The
// operator dedicates this root to Aesel. Leave unrelated files untouched.
async function prepare(root) {
  await mkdir(root,{recursive:true,mode:0o700});
  const dir = await lstat(root);
  if (!dir.isDirectory() || dir.mode & 0o077 || dir.uid!==process.getuid()) throw Error("Private workspace root required");
  for (const name of await readdir(root)) {
    if (!/^slot-[0-9]+-[A-Za-z0-9]{6}$/.test(name)) continue;
    const path = join(root,name), info = await lstat(path).catch(()=>null);
    if (info?.isDirectory() && Date.now()-info.mtimeMs>3600000) await rm(path,{recursive:true,force:true});
  }
}

export function fleetWorker({token,slots=1,work,root=join(cacheDir(),"workers"),slabHome,transcripts,
    reserveBytes=2*1024**3,fetchImpl=fetch,log=()=>{},admit=async()=>true,unavailable=()=>{}}={}) {
  if (!Number.isSafeInteger(slots) || slots<1 || slots>16 || typeof work!=="function" ||
      typeof token!=="string" || !/^[a-f0-9]{64}$/.test(token) || !Number.isSafeInteger(reserveBytes) || reserveBytes<0)
    throw Error("Invalid worker configuration");
  const quit = new AbortController();
  let resumeAt = 0;
  const send = (body,ms=9000) => post(fetchImpl,"worker",token,body,
    AbortSignal.any([quit.signal,AbortSignal.timeout(ms)]));
  async function available(slot) {
    const disk = await statfs(root);
    return disk.bavail*disk.bsize>=reserveBytes && await admit(slot);
  }
  async function execute(slot,workspace,job) {
    if (!validJob(job)) throw Error("Invalid lease");
    const {id,thread,project,prox,task,reference,previous,lease} = job;
    const lost = new AbortController();
    const signal = AbortSignal.any([quit.signal,lost.signal,AbortSignal.timeout(14*60000)]);
    const proxSession = new SlabSession({cwd:workspace,sessionId:thread,tty:"",pro:true,private:true,slabHome});
    let transcript, heartbeat, outage, pending = Promise.resolve(), status = "working";
    function record(phase) {
      transcript?.event("turn",{status:phase});
      transcript?.flush();
      log(slot,prox,phase);
    }
    function report(data) {
      const request = () => send({op:"report",slot,id,lease,...data});
      pending = pending.then(async () => {
        try { return await request(); }
        catch (error) {
          // One transient failure fits inside the lease. A fence or a
          // cancelled job stops the provider immediately.
          if (error.status && error.status<500) throw error;
          return request();
        }
      }).catch(()=>lost.abort());
      return pending;
    }
    async function phase(next) {
      signal.throwIfAborted();
      if (phases.indexOf(next)<=phases.indexOf(status)) return;
      status = next;
      record(status);
      await report({status});
      signal.throwIfAborted();
    }
    try {
      // An idle take can wait twenty seconds. Capacity may have changed
      // while it was outstanding. Hand the lease back before any model call.
      if (!await available(slot).catch(()=>false)) throw Object.assign(Error(),{reason:"capacity"});
      signal.throwIfAborted();
      proxSession.start();
      if (!proxSession.enabled) throw Object.assign(Error(),{reason:"capacity"});
      proxSession.working();
      transcript = new Transcript({sessionId:thread,private:true,root:transcripts});
      transcript.meta({pro:true,project,prox});
      record(status);
      // Keep just one heartbeat in flight when the coordinator is slow.
      let pinging = false;
      heartbeat = setInterval(()=>{
        if (pinging) return;
        pinging = true;
        void report({status}).finally(()=>{ pinging = false; });
      },5000);
      const result = await work({workspace,thread,project,task,reference,previous,prox,signal,phase});
      signal.throwIfAborted();
      if (status!=="testing") throw Object.assign(Error(),{reason:"regression"});
      clearInterval(heartbeat);
      const {patch,base,checks} = result;
      await report({status:"ready",patch,base,checks});
      signal.throwIfAborted();
      record("ready");
      proxSession.complete();
    } catch (error) {
      clearInterval(heartbeat);
      const reason = signal.aborted ? "timeout" : allowedReasons.has(error?.reason) ? error.reason : "interrupted";
      if (!lost.signal.aborted && !quit.signal.aborted) {
        if (reason==="capacity" || reason==="login") {
          outage = reason;
          resumeAt = Date.now()+60000;
          unavailable(reason);
        } else await report({status:"failed",reason});
      }
      record(lost.signal.aborted || quit.signal.aborted ? "interrupted" : reason);
      proxSession.interrupted();
    } finally {
      clearInterval(heartbeat);
      proxSession.close();
      transcript?.close();
      if (quit.signal.aborted || outage) {
        // Stop local work and close the prox before a second slot starts.
        // A late shutdown cannot disturb a completed or reassigned lease.
        await post(fetchImpl,"worker",token,{op:"report",slot,id,lease,status:"interrupted",reason:outage},
          AbortSignal.timeout(3000)).catch(()=>{});
      }
    }
  }
  async function run(slot) {
    let failures = 0;
    while (!quit.signal.aborted) {
      let workspace;
      try {
        if (Date.now()<resumeAt) await delay(resumeAt-Date.now(),null,{signal:quit.signal});
        if (!await available(slot)) throw Error("Worker at capacity");
        workspace = await mkdtemp(join(root,"slot-"+slot+"-"));
        const {job} = await send({op:"take",slot},30000);
        if (job) await execute(slot,workspace,job);
        failures = 0;
      } catch (error) {
        if (quit.signal.aborted) return;
        if ([400,401,403].includes(error?.status)) {
          quit.abort();
          throw Error("Check worker key and slot count");
        }
        log(slot,"waiting");
        const wait = Math.min(30000,500*2**Math.min(failures++,6));
        await delay(wait+Math.random()*500,null,{signal:quit.signal}).catch(()=>{});
      } finally {
        if (workspace) await rm(workspace,{recursive:true,force:true});
      }
    }
  }
  let started = false;
  return {
    async start() {
      if (started) throw Error("Worker already started");
      started = true;
      await prepare(root);
      const running = Array.from({length:slots},(_,slot)=>run(slot));
      try { await Promise.all(running); }
      finally { quit.abort(); await Promise.allSettled(running); }
    },
    close:()=>quit.abort(),
  };
}
