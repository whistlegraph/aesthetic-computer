// The coordinator owns the queue. A worker gets the words for one lease,
// never the author's bearer, the other threads or a publishing credential.
import {createHash, randomBytes, randomUUID} from "node:crypto";
import {lstatSync,mkdirSync} from "node:fs";
import {join} from "node:path";
import {DatabaseSync} from "node:sqlite";
import {proxEggName} from "./names.mjs";

export const leaseMs = 45000;
const attemptMs = 15 * 60000, day = 86400000;
const active = "('working','reviewing','testing')";
const waiting = "('queued','working','reviewing','testing')";
// A release is the keeper's own lander publishing a reviewed patch. It holds
// no worker slot or lease, so it stays out of the two sets above.
const shown = "('working','reviewing','testing','deploying')";
const landing = ["stale","scope","regression","release"];
const hex = n => randomBytes(n).toString("hex");
const hash = s => createHash("sha256").update(s).digest("hex");
const validId = s => typeof s === "string" && /^(?:[a-f0-9]{6}|[a-f0-9]{16})$/.test(s);
const error = (code, message) => ({code, error:message});
const missing = () => error(404, "No unique ask with that ID");
const expired = () => error(409, "Lease expired");
const phases = ["working", "reviewing", "testing"];
const reasons = ["offline","capacity","login","model","scope","review","regression","syntax","stale","timeout","interrupted"];

// Keep a worker's output out of both HUDs. Only the owner can request a
// patch, separately, as data. Nothing in this queue can authorize a push.
function view(row) {
  const {id, project, thread, prox, status, attempt, created, started, updated, reason, base, checks} = row;
  return {id, project, thread, prox, status, attempt, created, started, updated,
    ...(reason && {reason}), ...(base && {base, checks})};
}

export function fleetQueue({directory, daily = 48, perAccount = Math.min(4,daily), parallel = 2, now = Date.now} = {}) {
  if (![daily,perAccount,parallel].every(Number.isSafeInteger) || daily < 1 || daily > 1000 ||
      perAccount < 1 || perAccount > daily || parallel < 1 || parallel > 16) throw Error("Invalid fleet limits");
  if (directory) {
    mkdirSync(directory,{recursive:true,mode:0o700});
    const dir = lstatSync(directory);
    if (!dir.isDirectory() || dir.mode & 0o077 || dir.uid!==process.getuid()) throw Error("Private queue directory required");
  }
  const db = new DatabaseSync(directory ? join(directory,"asks.sqlite") : ":memory:");
  db.exec(`
    PRAGMA journal_mode=WAL;
    PRAGMA busy_timeout=2000;
    PRAGMA synchronous=FULL;
    PRAGMA secure_delete=ON;
    CREATE TABLE IF NOT EXISTS asks (
      id TEXT PRIMARY KEY, owner TEXT NOT NULL, request TEXT NOT NULL, project TEXT NOT NULL,
      task TEXT NOT NULL, thread TEXT NOT NULL, prox TEXT NOT NULL, prior TEXT,
      status TEXT NOT NULL, created INTEGER NOT NULL, updated INTEGER NOT NULL,
      started INTEGER, attempt INTEGER DEFAULT 0, slot TEXT, lease TEXT, until INTEGER, deadline INTEGER,
      reason TEXT, base TEXT, checks INTEGER, patch TEXT,
      UNIQUE(owner,request)
    );
    CREATE INDEX IF NOT EXISTS by_owner ON asks(owner,created);
    CREATE INDEX IF NOT EXISTS by_status ON asks(status,created);
    CREATE UNIQUE INDEX IF NOT EXISTS by_slot ON asks(slot) WHERE slot IS NOT NULL;`);
  const get = (sql,...args) => db.prepare(sql).get(...args);
  const all = (sql,...args) => db.prepare(sql).all(...args);
  const run = (sql,...args) => db.prepare(sql).run(...args);
  const clear = "slot=NULL, lease=NULL, until=NULL, deadline=NULL";
  // Slots on one machine share its provider login and test launcher.
  // A released job mustn't immediately land on a sibling slot there.
  const suspended = new Map();
  const machine = slot => slot.replace(/\.\d+$/,"");
  let cleaned = -Infinity;
  function transact(fn) {
    db.exec("BEGIN IMMEDIATE");
    try {
      const result = fn();
      db.exec("COMMIT");
      return result;
    } catch (cause) { db.exec("ROLLBACK"); throw cause; }
  }
  const find = (owner,id) => {
    if (!validId(id)) return;
    const rows = all("SELECT id FROM asks WHERE owner=? AND id LIKE ? LIMIT 2",owner,id+"%");
    if (rows.length === 1) return get("SELECT * FROM asks WHERE id=?",rows[0].id);
  };
  function board(owner) {
    const rows = all(`SELECT id,project,thread,prox,status,attempt,created,started,updated,reason,base,checks
       FROM asks WHERE owner=? AND (status IN ${waiting} OR status='deploying' OR updated>=?)
       ORDER BY status IN ${shown} DESC, status='queued' DESC, updated DESC, rowid DESC LIMIT 5`,
      owner,now()-45*60000);
    const counts = get(`SELECT count(*) FILTER (WHERE status='queued') AS waiting,
      count(*) FILTER (WHERE status IN ${shown}) AS active FROM asks WHERE owner=?`,owner);
    return {...counts,asks:rows.map(view)};
  }
  function submit({owner,request,project,task,follow}) {
    if (typeof request !== "string" || !/^[a-f0-9]{32}$/.test(request) ||
        typeof task !== "string" || !task.trim() || task.length > 256 || /[\p{Cc}\p{Cf}]/u.test(task) ||
        !["ac","rax"].includes(project)) return error(400,"Give Aesel a short request");
    return transact(() => {
      const prior = follow && find(owner,follow);
      if (follow && !prior) return missing();
      if (prior) project = prior.project;
      const existing = get("SELECT * FROM asks WHERE owner=? AND request=?",owner,request);
      if (existing) return existing.project === project && existing.task === task && existing.prior === (prior?.id ?? null)
        ? {code:200,ask:view(existing)} : error(409,"Request ID already used");
      if (prior && get(`SELECT 1 FROM asks WHERE thread=? AND status IN ${waiting}`,prior.thread))
        return error(409,"Wait for this thread to finish");
      const at = now(), today = Math.floor(at/day)*day;
      const count = get(`SELECT count(*) AS total, count(*) FILTER (WHERE owner=?) AS mine
        FROM asks WHERE created>=?`,owner,today);
      if (count.total >= daily || count.mine >= perAccount) return error(429,"Daily ask limit reached");
      if (get(`SELECT count(*) AS n FROM asks WHERE status IN ${waiting}`).n >= 200)
        return error(429,"The queue is full");
      const thread = prior?.thread ?? randomUUID();
      // Every ID painted in the HUD must resolve to exactly one ask
      // for its owner, even at the highest sponsored daily allowance.
      let id;
      do { id = hex(8); }
      while (get("SELECT 1 FROM asks WHERE owner=? AND id LIKE ? LIMIT 1",owner,id.slice(0,6)+"%"));
      run(`INSERT INTO asks(id,owner,request,project,task,thread,prox,prior,status,created,updated)
        VALUES(?,?,?,?,?,?,?,?,'queued',?,?)`,id,owner,request,project,task,thread,proxEggName(thread),prior?.id ?? null,at,at);
      return {code:201,ask:view(get("SELECT * FROM asks WHERE id=?",id)),changed:[owner],wake:true};
    });
  }
  function inspect({owner,id,action}) {
    if (!id && action === "status") return {code:200,board:board(owner)};
    return transact(() => {
      const row = find(owner,id);
      if (!row) return missing();
      if (action === "status") return {code:200,ask:view(row)};
      if (action === "patch") return ["ready","deploying","live"].includes(row.status) ? {code:200,ask:view(row),patch:row.patch}
        : error(409,"No patch ready");
      if (action !== "cancel") return error(400,"Unknown action");
      if (row.status === "cancelled") return {code:200,ask:view(row)};
      if (!run(`UPDATE asks SET status='cancelled', updated=?, ${clear} WHERE id=? AND status IN ${waiting}`,
        now(),row.id).changes) return error(409,"Ask already finished");
      return {code:200,ask:view(find(owner,row.id)),changed:[owner],wake:true};
    });
  }
  // The caller has already checked that this owner is the keeper. One lander
  // claims the oldest reviewed patch, publishes it from its own host and
  // reports the verdict. A claim that was never settled is handed out again,
  // so a lander that restarts mid-release finishes the same ask.
  function release({owner,id,phase,reason,projects}) {
    return transact(() => {
      const at = now();
      if (phase === "next") {
        const wanted = ["ac","rax"].filter(p => !Array.isArray(projects) || projects.includes(p));
        if (!wanted.length) return error(400,"Invalid release");
        const row = get(`SELECT * FROM asks WHERE owner=? AND status IN ('deploying','ready') AND updated>=?
          AND project IN (${wanted.map(()=>"?").join(",")})
          ORDER BY status='deploying' DESC, updated, rowid LIMIT 1`,owner,at-day,...wanted);
        if (!row) return {code:204};
        const claimed = row.status === "ready";
        if (claimed) run("UPDATE asks SET status='deploying',updated=? WHERE id=?",at,row.id);
        return {code:200,ask:view({...row,status:"deploying"}),task:row.task,patch:row.patch,changed:claimed?[owner]:[]};
      }
      const row = find(owner,id);
      if (!row) return missing();
      if (row.status !== "deploying") return error(409,"Not deploying");
      if (phase === "live" || phase === "ready") run("UPDATE asks SET status=?,updated=? WHERE id=?",phase,at,row.id);
      else if (phase === "failed" && landing.includes(reason))
        run("UPDATE asks SET status='failed',reason=?,updated=? WHERE id=?",reason,at,row.id);
      else return error(400,"Invalid release");
      return {code:200,ask:view(find(owner,row.id)),changed:[owner]};
    });
  }
  function sweep() {
    const at = now();
    if (at-cleaned >= 3600000) {
      run(`DELETE FROM asks WHERE updated<? AND status NOT IN ${waiting}`,at-7*day);
      cleaned = at;
    }
    const changed = all(`UPDATE asks SET updated=?, ${clear},
      status=CASE WHEN attempt>=2 OR deadline<=? THEN 'failed' ELSE 'queued' END,
      reason=CASE WHEN deadline<=? THEN 'timeout' WHEN attempt>=2 THEN 'offline' END
      WHERE status IN ${active} AND until<=? RETURNING owner`,at,at,at,at);
    const old = all("UPDATE asks SET updated=?, status='failed', reason='offline' WHERE status='queued' AND created<=? RETURNING owner",at,at-day);
    return {changed:[...new Set([...changed,...old].map(r=>r.owner))],wake:!!changed.length};
  }
  function take({slot}) {
    const host = machine(slot);
    if (suspended.get(host)>now()) return error(503,"Worker unavailable");
    suspended.delete(host);
    return transact(() => {
      if (get("SELECT 1 FROM asks WHERE slot=?",slot)) return error(409,"Slot busy");
      // Also rotate through handles on a single-slot machine. Keep FIFO
      // order within each handle, including across service restarts.
      const row = get(`WITH busy AS (SELECT owner,count(*) FILTER (WHERE status IN ${active}) AS n,
          max(started) AS served FROM asks GROUP BY owner)
        SELECT a.* FROM asks a LEFT JOIN busy b ON a.owner=b.owner
        WHERE a.status='queued' AND coalesce(b.n,0)<? AND a.created>?
        ORDER BY coalesce(b.n,0),b.served,a.created,a.rowid LIMIT 1`,parallel,now()-day);
      if (!row) return {code:204};
      const lease = hex(24), at = now();
      run(`UPDATE asks SET status='working',slot=?,lease=?,until=?,deadline=?,attempt=attempt+1,
        started=coalesce(started,?),updated=?,reason=NULL WHERE id=?`,
        slot,hash(lease),at+leaseMs,at+attemptMs,at,at,row.id);
      const {id,task,thread,project,prox} = row;
      const prior = row.prior && get("SELECT task,patch,base FROM asks WHERE id=? AND owner=? AND thread=?",row.prior,row.owner,thread);
      return {code:200,job:{id,task,thread,project,prox,lease,leaseMs,
        ...(prior && {reference:prior.task}),...(prior?.patch && {previous:{base:prior.base,patch:prior.patch}})},changed:[row.owner]};
    });
  }
  function report({slot,id,lease,status,reason,base,patch,checks}) {
    if (!validId(id) || typeof lease !== "string" || !/^[a-f0-9]{48}$/.test(lease)) return expired();
    return transact(() => {
      const at = now();
      const row = get("SELECT * FROM asks WHERE id=? AND slot=? AND lease=? AND until>?",id,slot,hash(lease),at);
      if (!row) return expired();
      if (phases.includes(status)) {
        const step = phases.indexOf(status)-phases.indexOf(row.status);
        if (step<0 || step>1) return error(409,"Invalid phase transition");
        const changed = status !== row.status;
        run("UPDATE asks SET status=?,until=min(deadline,?),updated=? WHERE id=?",status,at+leaseMs,changed?at:row.updated,id);
        return {code:200,changed:changed?[row.owner]:[]};
      }
      // A draining service can return an unfinished lease without waiting
      // for expiry. The same attempt limit applies across all workers.
      if (status === "interrupted") {
        const outage = reason==="login" || reason==="capacity";
        if (outage) suspended.set(machine(slot),at+60000);
        run(`UPDATE asks SET status=?,reason=?,updated=?,${clear} WHERE id=?`,
          row.attempt<2 ? "queued" : "failed",row.attempt<2 ? null : outage ? reason : "interrupted",at,id);
      } else if (status === "ready" && row.status === "testing" && typeof base === "string" && /^[0-9a-f]{40}$/.test(base) &&
          typeof patch === "string" && patch.startsWith("diff --git ") && Buffer.byteLength(patch) <= 98304 &&
          !patch.includes("\0") && Number.isSafeInteger(checks) && checks>0 && checks<100000)
        run(`UPDATE asks SET status='ready',base=?,patch=?,checks=?,updated=?,${clear} WHERE id=?`,base,patch,checks,at,id);
      else if (status === "failed" && reasons.includes(reason))
        run(`UPDATE asks SET status='failed',reason=?,updated=?,${clear} WHERE id=?`,reason,at,id);
      else return error(400,"Invalid report");
      return {code:200,changed:[row.owner],wake:true};
    });
  }
  function demand() {
    return get(`WITH owners AS (SELECT count(*) FILTER (WHERE status='queued') AS queued,
        count(*) FILTER (WHERE status IN ${active}) AS busy,
        min(created) FILTER (WHERE status='queued') AS first FROM asks WHERE status IN ${waiting} GROUP BY owner)
      SELECT coalesce(sum(queued),0) AS waiting, coalesce(sum(busy),0) AS active, min(first) AS oldest,
        coalesce(sum(min(queued,max(0,?-busy))),0) AS runnable FROM owners`,parallel);
  }
  return {submit,inspect,release,take,report,sweep,board,demand,close:()=>db.close()};
}
