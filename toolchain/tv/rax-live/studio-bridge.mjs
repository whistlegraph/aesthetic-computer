// A single operator-initiated SSH pipe. No listener, stored request queue,
// arbitrary commands or general proxy to an authenticated API.
import { createInterface } from "node:readline";

const unavailable=()=>Error("Operator connection unavailable");
const valid=n=>Number.isSafeInteger(n) && n>0;
const encode=message=>JSON.stringify(message)+"\n";

export function requests(input,output) {
  const pending=new Map(), stop=new AbortController();
  const lines=createInterface({input,crlfDelay:Infinity});
  let counter=0;
  function close() {
    if (stop.signal.aborted) return;
    stop.abort();
    for (const {reject} of pending.values()) reject(unavailable());
    pending.clear();
    lines.close();
  }
  lines.once("close",close);
  input.on("error",close);
  output.on("error",close);
  lines.on("line",line=>{
    try {
      if (line.length>2**21) return close();
      const {n,ok,value}=JSON.parse(line);
      if (!pending.has(n)) return close();
      const {resolve,reject}=pending.get(n);
      pending.delete(n);
      if (ok===true) resolve(value);
      else reject(unavailable());
    } catch { close(); }
  });
  function ask(op,arg) {
    return new Promise((resolve,reject)=>{
      if (stop.signal.aborted || pending.size>=16) return reject(unavailable());
      const n=++counter;
      pending.set(n,{resolve,reject});
      output.write(encode({n,op,arg}));
    });
  }
  return {
    ask,close,signal:stop.signal,
    read:(resource,params)=>ask("read",{resource,params}),
    camera:session=>({
      acquire:()=>ask("acquire",session), waitReady:()=>ask("ready"),
      activate:()=>ask("activate"), release:()=>ask("release")
    })
  };
}

export async function respond(input,output,handle,lost) {
  const lines=createInterface({input,crlfDelay:Infinity});
  const jobs=new Set();
  let last=0;
  const fail=()=>{lines.close();lost();};
  input.on("error",fail);
  output.on("error",fail);
  try {
    for await (const line of lines) {
      if (line.length>65536 || jobs.size>=16) throw unavailable();
      const {n,op,arg}=JSON.parse(line);
      if (!valid(n) || n!==++last || typeof op!=="string") throw unavailable();
      const answer=async()=>{
        let reply;
        try { reply=encode({n,ok:true,value:await handle(op,arg)}); }
        catch { reply=encode({n,ok:false}); }
        if (!output.destroyed && !output.writableEnded) output.write(reply);
      };
      const work=answer().finally(()=>jobs.delete(work));
      jobs.add(work);
    }
  } finally {
    fail();
    await Promise.allSettled(jobs);
  }
}
