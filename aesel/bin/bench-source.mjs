#!/usr/bin/env node
// Local, read-only benchmark. No account, provider, shell, or telemetry.
import {spawn} from "node:child_process";
import {once} from "node:events";
import {createInterface} from "node:readline";
import {fileURLToPath} from "node:url";
import {readFileSync} from "node:fs";
import {readSource} from "../src/tools.mjs";

const cwd=process.cwd();
const [file="rax/view.mjs",text="paintClock",symbol="paintClock"]=process.argv.slice(2);
const args={file,text,context:2};
const range={file,start:20,end:60};
const output={};
const samples=100;
// Spread requests across the file and beyond the eight-page answer cache.
// Use real single-line literals and fail if the tool missed the requested line.
const source=readFileSync(file,"utf8"), lines=source.split(/\r?\n/);
const rows=lines.flatMap((line,i)=>line.trim().length>=8 ? [i+1] : []);
if (rows.length<=samples) throw Error("Choose a file with more than 100 nontrivial lines.");
const requests=Array.from({length:samples+1},(_,i)=>{
  const n=rows[Math.floor(i*rows.length/(samples+1))];
  const literal=lines[n-1].trim().slice(0,60).replace(/[\uD800-\uDBFF]$/,"");
  const first=lines.findIndex(line=>line.includes(literal))+1;
  return {first,args:{file,text:literal,context:0,limit:1}};
});
async function bench(name,read) {
  const times=[];
  for(let i=0;i<=samples;i++){
    const start=performance.now();
    const row=await read(i);
    times.push(performance.now()-start);
    if(!row || /No (matches|top-level symbol)/.test(row)) throw Error(name+" did not find a matching sample");
  }
  const cold=times.shift();
  times.sort((a,b)=>a-b);
  const ms=n=>+n.toFixed(3);
  output[name]={first:ms(cold),p50:ms(times[49]),p95:ms(times[94])};
}
await bench("in-process lookup",()=>readSource(cwd,args).text);
await bench("in-process range",()=>readSource(cwd,range).text);
const server=fileURLToPath(new URL("../src/tools.mjs",import.meta.url));
const child=spawn(process.execPath,[server,"--cwd",cwd],{stdio:["pipe","pipe","inherit"]});
const replies=createInterface({input:child.stdout})[Symbol.asyncIterator]();
let id=0;
async function rpc(method,params){
  child.stdin.write(JSON.stringify({jsonrpc:"2.0",method,params,id:++id})+"\n");
  const {value,done}=await replies.next();
  if(done) throw Error("Source server exited early");
  const response=JSON.parse(value);
  if(response.id!==id || response.error || response.result.isError) throw Error("Failed source request");
  return response.result;
}
const call=async(name,input)=>(await rpc("tools/call",{name,arguments:input})).content[0].text;
try{
  await rpc("initialize",{});
  await bench("MCP lookup",()=>call("ac_source",args));
  await bench("MCP range",()=>call("ac_source",range));
  await bench("MCP varied lookups",async i=>{
    const {first,args}=requests[i];
    const result=await call("ac_source",args);
    if (!result.includes("\n"+first+"\t")) throw Error("Missing target line");
    return result;
  });
  const batch={file,start:1,end:4,width:100,also:[{start:26,end:29},{start:61,end:64},{start:94,end:97}]};
  await bench("MCP four ranges",async()=>{
    const result=await call("ac_source",batch);
    for (const n of [1,26,61,94]) if (!result.includes("\n"+n+"\t")) throw Error("Missing source range");
    return result;
  });
  await bench("MCP symbol",()=>call("ac_symbol",{file,name:symbol}));
  await bench("MCP references",()=>call("ac_references",{file,name:symbol}));
  await bench("MCP outline",()=>call("ac_outline",{file,filter:symbol}));
} finally {
  const closed=once(child,"close");
  child.stdin.end();
  await closed;
}
console.log("Milliseconds per read, first request and "+samples+" warm samples. MCP excludes startup.");
console.table(output);
