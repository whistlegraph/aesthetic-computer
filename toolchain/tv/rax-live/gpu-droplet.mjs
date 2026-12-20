// The coordinator is the only machine with doctl. One order, one journal,
// one exact Droplet. A lost response must never become a second order.
import { execFile } from "node:child_process";
import { createHash, randomBytes } from "node:crypto";
import { mkdir, readFile, rename, unlink, writeFile } from "node:fs/promises";
import { isIPv4 } from "node:net";
import { homedir } from "node:os";
import { dirname, join } from "node:path";
import { setTimeout as delay } from "node:timers/promises";
import { promisify } from "node:util";

// The RTX 4000 is the plan. DigitalOcean sometimes has none to rent in any
// region (2026-12-19: the order was refused for an hour-long show), so
// RAX_TV_GPU=l40s or rtx6000 names an approved fallback at about twice the
// rate. The operator chooses it for one show; nothing falls back by itself.
const plans = Object.freeze({
  rtx4000:{slug:"gpu-4000adax1-20gb", maxHourly:0.76, bootMs:300000},
  // (Its first order was granted and then not up in five minutes.)
  l40s:{slug:"gpu-l40sx1-48gb", maxHourly:1.57, bootMs:600000},
  // (2026-12-20: no region had either of those; this one was offered in tor1.)
  rtx6000:{slug:"gpu-6000adax1-48gb", maxHourly:1.57, bootMs:600000},
});
const chosen = plans[process.env.RAX_TV_GPU || "rtx4000"];
if (!chosen) throw Error("Use RAX_TV_GPU=rtx4000, l40s or rtx6000");
export const plan = Object.freeze({
  ...chosen, region:"tor1",
  image:"gpu-h100x1-base", tag:"rax-live-rtx",
});
// A lease is found and released whichever plan ordered it: cleanup run
// without RAX_TV_GPU must still recognise and delete an L40S.
const rentable = new Set(Object.values(plans).map(row => row.slug));
const defaultPath = join(homedir(), ".local/state/rax-tv/order.json");
const unavailable = () => Object.assign(Error("GPU unavailable at the approved rate"), { code:"GPU_UNAVAILABLE" });
const uncertain = () => Object.assign(Error("GPU cleanup requires operator attention"), { code:"GPU_CLEANUP" });
const idOK = id => Number.isSafeInteger(id) && id > 0;
const first = result => Array.isArray(result) && result.length === 1 ? result[0] : result;

// With JSON output doctl 2.x writes failures to stdout. Older releases write
// a diagnostic to stderr. Never echo either, including the request body.
export function providerFailure(args,error) {
  let detail = error.stderr || "";
  try {
    const report = JSON.parse(error.stdout);
    if (report.errors?.length === 1) detail = report.errors[0].detail;
  } catch {}
  const match = /^(?:Error: )?(GET|POST|DELETE) https:\/\/api\.digitalocean\.com\/v2\/droplets(?:\/(\d+))?: (\d{3})\b/.exec(detail);
  if (args[0] === "compute" && args[1] === "droplet" && match) {
    const [,method,id,status] = match;
    if (method === "GET" && id && id === args[3] && args[2] === "get" && status === "404") return null;
    if (method === "POST" && !id && args[2] === "create" && /^(400|401|402|403|404|409|422|429)$/.test(status)) throw unavailable();
  }
  throw Error("DigitalOcean request did not complete");
}

// Disable even doctl's own retries. Reconcile an uncertain POST by its unique
// name. Only a provider 404 on the specific ID can confirm a deletion.
export async function doctl(...args) {
  try {
    const {stdout} = await promisify(execFile)("doctl", [
      ...args, "--http-retry-max","0","--output","json",
    ], {timeout:18000, maxBuffer:8*1024*1024});
    if (args[2] === "delete") return;
    const result = JSON.parse(stdout);
    if (!result || typeof result !== "object") throw Error("Invalid DigitalOcean response");
    return result;
  } catch (error) {
    return providerFailure(args,error);
  }
}

export async function checkPlan(api = doctl) {
  const [sizes,images] = await Promise.all([api("compute","size","list"),api("compute","image","get",plan.image)]);
  const size = sizes.find(row => row.slug === plan.slug);
  if (!size?.available || !(size.price_hourly > 0) || size.price_hourly > plan.maxHourly ||
      (size.regions && !size.regions.includes(plan.region))) throw unavailable();
  const image = first(images);
  if (image?.slug !== plan.image || image.public !== true || image.status !== "available" ||
      !image.regions?.includes(plan.region)) throw unavailable();
  return size.price_hourly;
}

export async function account(api) {
  const info = first(await api("account","get"));
  const uuid = info?.team?.uuid || info?.uuid;
  if (!uuid || info.status !== "active") throw Error("No active DigitalOcean team");
  return createHash("sha256").update(uuid).digest("hex");
}

function validate(machine, order) {
  if (!machine || !idOK(machine.id) || (order.id && machine.id !== order.id) ||
      machine.name !== order.name || !rentable.has(machine.size_slug) ||
      machine.region?.slug !== plan.region || !Array.isArray(machine.tags) ||
      !machine.tags.includes(plan.tag)) throw uncertain();
  return machine;
}

export function dropletLease({api = doctl, path = defaultPath, wait = delay, now = Date.now} = {}) {
  let owned;
  const list = () => api("compute","droplet","list","--tag-name",plan.tag,"--region",plan.region);
  async function read() {
    const data = JSON.parse(await readFile(path,"utf8"));
    if (!/^rax-rtx-[a-f0-9]{24}$/.test(data?.name) || !/^[a-f0-9]{64}$/.test(data.team) ||
        (data.id !== undefined && !idOK(data.id))) throw uncertain();
    return data;
  }
  async function saveID(id) {
    const next = { ...owned, id };
    const temp = path + "." + randomBytes(8).toString("hex");
    await writeFile(temp,JSON.stringify(next),{mode:0o600,flag:"wx",flush:true});
    await rename(temp,path);
    owned = next;
  }
  async function clear() {
    const current = await read();
    if (current.name !== owned.name || current.team !== owned.team || current.id !== owned.id) throw uncertain();
    await unlink(path);
    owned = null;
  }
  async function lookup() {
    if (owned.id) {
      const raw = await api("compute","droplet","get",String(owned.id));
      // doctl errors are thrown. Null here is reserved for a definite 404.
      if (raw === null) return null;
      return validate(first(raw),owned);
    }
    const matches = (await list()).filter(row => row.name === owned.name);
    if (!matches.length) return;
    if (matches.length !== 1) throw uncertain();
    const match = validate(matches[0],owned);
    await saveID(match.id);
    return match;
  }

  async function create({key,signal,stage,expectedTeam,orderName}) {
    if (owned || !/^[1-9]\d{0,15}$/.test(String(key))) throw Error("Expected a registered SSH key ID");
    if (orderName !== undefined && !/^rax-rtx-[0-9a-f]{24}$/.test(orderName)) throw uncertain();
    signal.throwIfAborted();
    const [team,existing] = await Promise.all([account(api),list(),checkPlan(api)]);
    if (expectedTeam !== undefined && team !== expectedTeam) throw uncertain();
    if (!Array.isArray(existing) || existing.length !== 0) throw uncertain();
    signal.throwIfAborted();
    const order = { team, name:orderName ?? "rax-rtx-" + randomBytes(12).toString("hex") };
    await mkdir(dirname(path),{recursive:true,mode:0o700});
    try { await writeFile(path,JSON.stringify(order),{mode:0o600,flag:"wx",flush:true}); }
    catch { throw uncertain(); }
    owned = order;
    if (signal.aborted) { await clear(); signal.throwIfAborted(); }
    stage("ordering");
    let result;
    try {
      // Finish the POST even after Cancel. The caller waits for the ID before
      // deleting, and a timeout falls back to a name search during cleanup.
      result = await api("compute","droplet","create",order.name,
        "--region",plan.region,"--size",plan.slug,"--image",plan.image,
        "--ssh-keys",String(key),"--tag-names",plan.tag);
    } catch (error) {
      if (error.code === "GPU_UNAVAILABLE") await clear();
      throw error;
    }
    const machine = validate(first(result), order);
    await saveID(machine.id);
    signal.throwIfAborted();
    stage("booting");
    const deadline = now() + plan.bootMs;
    while (now() < deadline) {
      await wait(1500,null,{signal});
      const current = await lookup();
      const address = current?.networks?.v4?.find(net => net.type === "public")?.ip_address;
      if (current?.status === "active" && isIPv4(address)) {
        signal.throwIfAborted();
        return {address,id:machine.id};
      }
    }
    throw Error("GPU boot timed out");
  }

  async function release() {
    if (!owned) return;
    const deadline = now() + 105000;
    let requested = -Infinity;
    while (now() < deadline) {
      try {
        // A known ID needs no journal update on lookup, so verify it in
        // parallel with the team. Never delete or clear before both checks.
        const [team,machine] = await Promise.all([account(api),owned.id ? lookup() : undefined]);
        if (team !== owned.team) throw uncertain();
        const found = owned.id ? machine : await lookup();
        if (found === null && owned.id) return await clear();
        if (found && now() - requested >= 12000) {
          requested = now();
          await api("compute","droplet","delete",String(found.id),"--force");
        }
      } catch (error) {
        // A retiring Droplet can lose its tags before GET starts returning
        // 404. Keep polling the exact ID after a verified deletion request.
        // A changed identity can never authorize a new DELETE or a clear.
        if (error.code === "GPU_CLEANUP" && !Number.isFinite(requested)) throw error;
        // A VM may still be locked for provisioning. Re-verify before retry.
      }
      await wait(now()-requested < 10000 ? 1000 : 3000);
    }
    throw uncertain();
  }
  async function recover(expectedName) {
    if (owned) throw uncertain();
    try { owned = await read(); }
    catch (error) { if (error.code === "ENOENT") return; throw error; }
    if (expectedName !== undefined && owned.name !== expectedName) {
      owned = null;
      throw uncertain();
    }
    return release();
  }
  return { create, release, recover };
}
