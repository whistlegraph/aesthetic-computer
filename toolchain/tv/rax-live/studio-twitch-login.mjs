// OAuth device flow for a public broadcaster app. The seat sees an activation
// link once. The access and rotating refresh tokens only exist on the relay.
import { execFile, spawn } from "node:child_process";
import { randomBytes } from "node:crypto";
import { once } from "node:events";
import { mkdir, readFile, rename, rm, lstat, writeFile } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { setTimeout as sleep } from "node:timers/promises";
import { promisify } from "node:util";

const exec=promisify(execFile);
const scope="channel:manage:broadcast";
const folder=join(homedir(),".local/state/rax-tv/twitch");
const path=join(folder,"grant.json");
const minimum=130*60000;
const validClient=id=>typeof id==="string" && /^[a-z0-9]{20,64}$/.test(id);
const secret=value=>typeof value==="string" && /^[a-zA-Z0-9._~+/=-]{20,2048}$/.test(value);
const check=ok=>{if(!ok)throw Error("Twitch authorization unavailable");};

export function activation(link,code) {
  const url=new URL(link);
  const actual=url.searchParams.get("device-code");
  check(url.origin==="https://www.twitch.tv" && url.pathname==="/activate" &&
    !url.username && !url.password && !url.hash && /^[A-Z0-9]{6,12}$/.test(actual) &&
    (!code || actual===code) && url.searchParams.getAll("device-code").length===1 &&
    (!url.searchParams.has("public") || (url.searchParams.getAll("public").length===1 &&
      url.searchParams.get("public")==="true")) &&
    [...url.searchParams.keys()].every(key=>key==="public" || key==="device-code"));
  return url.href;
}

async function post(endpoint,params,request) {
  const response=await request("https://id.twitch.tv/oauth2/"+endpoint,{
    method:"POST",redirect:"error",body:new URLSearchParams(params),signal:AbortSignal.timeout(12000)
  });
  const data=await response.json();
  if(response.ok)return data;
  if(response.status===400 && endpoint==="token" && params.device_code &&
    ["authorization_pending","slow_down"].includes(data.message))return {pending:data.message};
  throw Error("Twitch authorization failed");
}

export async function verifyPair(data,clientId,request=fetch,now=Date.now) {
  check(validClient(clientId) && secret(data.access_token) && secret(data.refresh_token) &&
    data.token_type?.toLowerCase()==="bearer" && Number.isInteger(data.expires_in) &&
    data.expires_in*1000>minimum && data.expires_in<86400);
  const res=await request("https://id.twitch.tv/oauth2/validate",{
    headers:{Authorization:"OAuth "+data.access_token},redirect:"error",signal:AbortSignal.timeout(9000)
  });
  check(res.ok);
  const user=await res.json();
  check(user.client_id===clientId && user.login==="whistlegraph" &&
    typeof user.user_id==="string" && /^[1-9][0-9]{0,13}$/.test(user.user_id) &&
    Number.isInteger(user.expires_in) && user.expires_in*1000>minimum &&
    Array.isArray(user.scopes) && user.scopes.length===1 && user.scopes[0]===scope);
  return {clientId,id:user.user_id,token:data.access_token,refresh:data.refresh_token,
    expires:now()+Math.min(data.expires_in,user.expires_in)*1000};
}

export async function authorize(clientId,display,{request=fetch,wait=sleep,now=Date.now}={}) {
  check(validClient(clientId));
  const params={client_id:clientId,scopes:scope};
  const device=await post("device",params,request);
  check(secret(device.device_code) && Number.isInteger(device.interval) && device.interval>0 &&
    device.interval<=60 && Number.isInteger(device.expires_in) && device.expires_in>0);
  let ms=device.interval*1000;
  const until=now()+Math.min(device.expires_in,900)*1000;
  await display(activation(device.verification_uri,device.user_code));
  while(now()+ms<until){
    await wait(ms);
    check(now()<until);
    const response=await post("token",{...params,device_code:device.device_code,
      grant_type:"urn:ietf:params:oauth:grant-type:device_code"},request);
    if(response.pending==="slow_down")ms+=5000;
    if(!response.pending)return verifyPair(response,clientId,request,now);
  }
  throw Error("Twitch request expired");
}

export async function refresh(saved,request=fetch,now=Date.now) {
  check(validClient(saved.clientId) && secret(saved.refresh));
  const data=await post("token",{grant_type:"refresh_token",client_id:saved.clientId,
    refresh_token:saved.refresh},request);
  const result=await verifyPair(data,saved.clientId,request,now);
  check(result.id===saved.id);
  return result;
}

async function current() {
  const stat=await lstat(path).catch(e=>{if(e.code!=="ENOENT")throw e;});
  if(!stat)return;
  check(stat.isFile() && stat.uid===process.getuid() && !(stat.mode&0o077) && stat.size<16384);
  const saved=JSON.parse(await readFile(path,"utf8"));
  check(validClient(saved.clientId) && secret(saved.token) && secret(saved.refresh) &&
    Number.isSafeInteger(saved.expires) && typeof saved.id==="string" && /^[1-9][0-9]{0,13}$/.test(saved.id));
  return saved;
}

async function save(pair) {
  const input=JSON.parse(await readFile(join(homedir(),".config/rax-live/twitch-whistlegraph-rax.json"),"utf8"));
  check(Array.isArray(input) && input.length===2 && typeof input[1]==="string" &&
    input[1].startsWith("live_"+pair.id+"_"));
  await mkdir(folder,{mode:0o700,recursive:true});
  const temp=path+"."+randomBytes(10).toString("hex");
  try {
    await writeFile(temp,JSON.stringify(pair),{flag:"wx",mode:0o600,flush:true});
    await rename(temp,path);
  } finally {await rm(temp,{force:true});}
}

// Re-read under the same lock as sign-in. Twitch rotates refresh tokens
// after one use, so concurrent checks must never exchange the same one.
export async function relayGrant() {
  let pair=await current();
  if(!pair)return;
  if(pair.expires<Date.now()+minimum) {
    await exec("flock",["-w","35","-F",join(folder,"auth.lock"),process.execPath,
      import.meta.filename,"renew"],{timeout:68000});
    pair=await current();
    check(pair && pair.expires>Date.now()+minimum);
  }
  return {clientId:pair.clientId,token:pair.token};
}

async function connect() {
  const id=(await readFile(join(homedir(),".config/rax-tv/twitch-client-id"),"utf8")).trim();
  check(validClient(id));
  const proc=spawn("ssh",["-T","-oBatchMode=yes","-oForwardAgent=no","-oClearAllForwardings=yes",
    "-oConnectTimeout=8","jasellite","~/.local/bin/rax-tv-server twitch-connect"],
    {stdio:["pipe","pipe","ignore"],timeout:940000});
  const result=once(proc,"close");
  proc.stdin.on("error",()=>{});
  proc.stdin.end(id+"\n");
  const lines=createInterface({input:proc.stdout,crlfDelay:Infinity});
  let shown=false;
  try {
    for await(const line of lines){
      check(!shown);
      const url=activation(line);
      await exec("gio",["open",url],{timeout:10000});
      shown=true;
      console.error("Review Whistlegraph's broadcast listing permission in Twitch.");
    }
    check((await result)[0]===0 && shown);
    console.log("Whistlegraph Twitch Helix login verified on the relay.");
  } finally {
    if(proc.exitCode===null)proc.kill();
  }
}

if(import.meta.main){
  process.umask(0o077);
  try {
    const [command,...extra]=process.argv.slice(2);
    check(!extra.length);
    if(command==="seat")await connect();
    else if(command==="authorize"){
      check(!process.stdout.isTTY && !process.stdin.isTTY);
      let body="";
      for await(const chunk of process.stdin){body+=chunk;check(body.length<=80);}
      const id=body.trim(),existing=await current();
      check(!existing || existing.clientId===id);
      await save(await authorize(id,url=>process.stdout.write(url+"\n")));
    } else if(command==="renew"){
      const pair=await current();
      check(pair);
      if(pair.expires<Date.now()+minimum)await save(await refresh(pair));
    } else throw Error();
  } catch {
    console.error("Check Twitch authorization and the saved channel.");
    process.exitCode=1;
  }
}
