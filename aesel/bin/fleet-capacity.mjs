#!/usr/bin/env node
// Run on a single operator host with doctl. There are no cloud credentials
// on the game server or its workers. A queue read can never order a machine.
import {execFile} from "node:child_process";
import {createHash} from "node:crypto";
import {mkdir,writeFile} from "node:fs/promises";
import {homedir} from "node:os";
import {join} from "node:path";
import {promisify} from "node:util";
import {privateJson} from "./fleet-config.mjs";

const run = promisify(execFile);
const tag = "aesel-worker";
const image = "ubuntu-24-04-x64";
const sizes = new Map([["s-2vcpu-4gb",1],["s-4vcpu-8gb",2],["s-8vcpu-16gb",4],["c-4",2]]);
const hash = value=>createHash("sha256").update(value).digest("hex");
const hex = value=>typeof value==="string" && /^[a-f0-9]{64}$/.test(value);
const count = n=>Number.isSafeInteger(n) && n>=0;
const first = value=>Array.isArray(value) && value.length===1?value[0]:value;
const requireValue = (test,message)=>{if (!test) throw Object.assign(Error(message),{safe:true});};

async function doctl(...args) {
  const {stdout} = await run("doctl",[...args,"--http-retry-max","0","--output","json"],
    {timeout:20000,maxBuffer:8*1024*1024});
  return JSON.parse(stdout);
}
async function observe(key) {
  requireValue(hex(key),"Expected a private demand key");
  const res = await fetch("https://aesthetic.computer/rax/aesel/worker",{
    method:"POST",cache:"no-store",redirect:"error",signal:AbortSignal.timeout(8000),
    headers:{Authorization:"Bearer "+key,"Content-Type":"application/json"},body:'{"op":"demand"}'});
  requireValue(res.ok,"Cannot read Aesel demand");
  return res.json();
}

// Ignore queued work held by a per-account limit. A larger machine cannot
// make it runnable. One spare slot keeps the next interactive request warm.
export async function capacity(config={}, {api=doctl,readDemand=observe}={}) {
  const {region="sfo3",size="s-4vcpu-8gb",warm=2,observer} = config;
  requireValue(typeof region==="string" && /^[a-z]{3}\d$/.test(region) && sizes.has(size) &&
    count(warm) && warm<=32,"Invalid region, size or warm slot count");
  const [account,catalog,droplets,load] = await Promise.all([
    api("account","get").then(first),api("compute","size","list"),api("compute","droplet","list"),
    observer===undefined?null:readDemand(observer),
  ]);
  const uuid = account?.team?.uuid || account?.uuid;
  requireValue(typeof uuid==="string" && uuid && account.status==="active" && count(account.droplet_limit) &&
    Array.isArray(catalog) && Array.isArray(droplets),"Cannot verify the selected DigitalOcean team");
  const team = hash(uuid);
  requireValue(config.team===undefined || team===config.team,"Different DigitalOcean team");
  const prices = catalog.filter(s=>sizes.has(s.slug) && s.available && s.regions?.includes(region) &&
    Number.isFinite(s.price_hourly) && s.price_hourly>0 && Number.isFinite(s.price_monthly) && s.price_monthly>0 &&
    s.vcpus>=sizes.get(s.slug)*2 && s.memory>=sizes.get(s.slug)*4096 && s.disk>=32)
    .map(s=>({size:s.slug,slots:sizes.get(s.slug),hourly:s.price_hourly,monthly:s.price_monthly,diskGB:s.disk}));
  const box = prices.find(p=>p.size===size);
  requireValue(box,"Requested size unavailable");
  const owned = droplets.filter(d=>Array.isArray(d.tags) && d.tags.includes(tag));
  let monthly = 0,provisioned = 0;
  for (const d of owned) {
    const p = prices.find(p=>p.size===d.size_slug);
    requireValue(p && d.region?.slug===region && count(d.id) && d.id>0,"Review existing tagged droplets first");
    monthly+=p.monthly;
    provisioned+=p.slots;
  }
  if (observer!==undefined) requireValue(load && [load.active,load.waiting,load.online,load.runnable].every(count) &&
    load.runnable<=load.waiting,"Invalid Aesel demand");
  const demand = load && {active:load.active,waiting:load.waiting,online:load.online,runnable:load.runnable};
  const target = Math.max(warm,demand?demand.active+demand.runnable+1:0);
  const slotsNeeded = Math.max(0,target-(demand?.online ?? provisioned));
  const name = "aesel-"+team.slice(0,10)+"-"+(owned.length+1);
  const next = {name,size,slots:box.slots,hourly:box.hourly,monthly:box.monthly,totalMonthly:monthly+box.monthly};
  const blocked = !slotsNeeded?"covered":
    owned.some(d=>d.status!=="active") || (demand && provisioned>demand.online)?"check existing workers":
    droplets.some(d=>d.name===name)?"name already in use":
    droplets.length>=account.droplet_limit?"team limit":
    !config.team || !count(config.maxDroplets) || config.maxDroplets>8 || owned.length>=config.maxDroplets?"droplet cap":
    !count(config.maxMonthlyUSD) || next.totalMonthly>config.maxMonthlyUSD?"monthly cap":null;
  return {team,region,prices,tagged:owned.length,monthly,provisioned,demand,target,slotsNeeded,next,blocked};
}

// One explicitly approved warm droplet per invocation. A durable receipt is
// written before POST. A lost reply cannot be turned into a second order.
export async function addWorker(config,approvedName,{api=doctl,readDemand=observe,
    directory=join(homedir(),".local/state/aesel/orders")}={}) {
  requireValue(config.allowCreate===true && hex(config.team) && count(config.sshKey) && config.sshKey>0,
    "Set the team, SSH key ID and allowCreate in a private operator file");
  const plan = await capacity(config,{api,readDemand});
  const {next,team,region} = plan;
  requireValue(!plan.blocked && approvedName===next.name,"Order no longer matches the plan or is blocked");
  const [key,os] = await Promise.all([api("compute","ssh-key","get",String(config.sshKey)).then(first),
    api("compute","image","get",image).then(first)]);
  requireValue(key?.id===config.sshKey && key.public_key?.startsWith("ssh-ed25519 ") &&
    os?.slug===image && os.public===true && os.status==="available" && os.regions?.includes(region),
    "Check the registered Ed25519 SSH key and Ubuntu image");
  await mkdir(directory,{recursive:true,mode:0o700});
  const receipt = join(directory,next.name+".json");
  const order = {team,region,tag,image,...next};
  try {await writeFile(receipt,JSON.stringify(order)+"\n",{flag:"wx",mode:0o600,flush:true});}
  catch {requireValue(false,"An order may exist. Reconcile the receipt against doctl before continuing");}
  try {
    const d = first(await api("compute","droplet","create",next.name,"--image",image,"--region",region,
      "--size",next.size,"--ssh-keys",String(config.sshKey),"--tag-names",tag));
    if (!count(d?.id) || d.id<1 || d.name!==next.name || d.region?.slug!==region || d.size_slug!==next.size ||
        !d.tags?.includes(tag)) throw Error();
    await writeFile(receipt+".id",String(d.id)+"\n",{flag:"wx",mode:0o600,flush:true});
    return {name:next.name,id:d.id,stage:"install and enroll",monthly:next.monthly};
  } catch {requireValue(false,"Unconfirmed order. Check the named droplet and local receipt. Do not retry");}
}

if (import.meta.main) {
  const [op="plan",file,name,...extra] = process.argv.slice(2);
  try {
    requireValue(!extra.length && ((op==="plan" && !name) || (op==="add" && file && name)),
      "fleet-capacity.mjs plan [FILE] | add FILE NAME");
    const config=file?await privateJson(file):{};
    console.log(JSON.stringify(op==="plan"?await capacity(config):await addWorker(config,name),null,2));
  } catch (e) {
    console.error(e.safe?e.message:"Could not verify worker capacity. Check doctl and the private config file.");
    process.exitCode=1;
  }
}
