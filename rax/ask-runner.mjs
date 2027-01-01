// Serialize the keeper's asks on the existing /agent connection. A passing
// report for the exact candidate triggers a single release after its checkpoint
// is saved. If the connection drops during deployment, only verify on return.
import { createHash } from 'node:crypto';
import { existsSync } from 'node:fs';
import { mkdir, rm, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { describeChange } from './ask-settings.mjs';
import { askDetail } from './ask-code.mjs';

const revision = s => typeof s === 'string' && /^[a-f0-9]{40}$/.test(s);
const reasons = new Set(['prepare','model','scope','tests','stale','release','verify','interrupted']);
const ownerOf = sub => createHash('sha256').update(sub).digest('hex');

// A disconnected worker may have finished a test or begun publishing.
// Keep the last checkpoint visible until the connection returns.
export function offlineBoard(queue,sub,title) {
  if (!queue) return null;
  const owner = ownerOf(sub);
  const claims = queue.list('claimed');
  const held = claims.find(a => a.run?.owner === owner);
  const open = queue.list('open').filter(a => !a.run || a.run.owner === owner);
  const rows = [held,...claims.filter(a=>!a.run),...open].filter(Boolean).slice(0,5);
  if (!rows.length) return null;
  return {agent:'aesel',machine:'offline',waiting:open.length,asks:rows.map(a => ({
    id:a.id.slice(0,6),summary:title(a.task),status:a === held ? 'paused' : a.status==='claimed' ? 'claimed' : a.run?.phase || 'queued',
  }))};
}

const SETTLED_SHOWN_MS = 45*60000; // how long the last settled ask stays on the board

export class AskRunner {
  constructor({ queue, sub, machine, title, send, board, connected, fault, codeHandle, signedIn = false, timers = { setTimeout, clearTimeout } }) {
    Object.assign(this, { queue, machine, title, send, board, connected, fault, codeHandle, signedIn, timers });
    this.owner = ownerOf(sub);
    this.pauseFile = queue.stateDir && join(queue.stateDir,'aesel-'+this.owner+'.paused');
    this.paused = !!this.pauseFile && existsSync(this.pauseFile);
    this.pending = Promise.resolve();
  }

  // A new listener resumes from disk. Never authorize a release on its
  // predecessor's socket.
  receive(message = {}) {
    this.pending = this.pending.then(async () => {
      if (this.connected()) await this.step(message);
    }).catch(() => { if (this.connected()) this.fault(); });
    return this.pending;
  }

  current() {
    return this.queue.list('claimed').find(a => a.by === this.machine && a.run?.owner === this.owner);
  }

  async write(ask, run, status = 'claimed') {
    const prior = { ...ask };
    Object.assign(ask, { status, run, by:this.machine, claimedAt:ask.claimedAt ?? this.queue.now() });
    if (status === 'open') {
      delete ask.by;
      delete ask.claimedAt;
    } else if (status !== 'claimed') {
      ask.settledAt = this.queue.now();
      ask.note = run.phase + (run.reason ? ' ' + run.reason : run.rev ? ' ' + run.rev.slice(0,10) : '');
    }
    if (!await this.queue.save()) {
      if (this.queue.get(ask.id) === ask) this.queue.asks.set(ask.id, prior);
      throw Error('Queue write failed');
    }
    return this.connected() && this.queue.get(ask.id) === ask;
  }

  show() {
    const active = this.current(), open = this.queue.list('open');
    // A manual handoff is still outstanding. Keep it on the keeper's
    // board, separate from this listener's one automatic release slot.
    const assigned = this.queue.list('claimed').filter(a=>!a.run);
    const waiting = open.filter(a => !a.run);
    const manual = open.filter(a => ['manual','login'].includes(a.run?.phase) && a.run.owner === this.owner);
    // Keep a failed run in the audit trail, but stop reporting it as a
    // current failure once someone has finished the ask by hand.
    const last = this.queue.list('all').findLast(a => a.run?.owner === this.owner &&
      !(a.status === 'done' && a.run.phase === 'failed') &&
      a.settledAt && this.queue.now()-a.settledAt < SETTLED_SHOWN_MS);
    // The board is only sent on an event, so on a quiet queue a settled ask
    // outstayed its time (2026-12-31: a release read "live" four hours on).
    // Send the board again when that row's time is up.
    this.timers.clearTimeout(this.lapse);
    this.lapse = last && this.timers.setTimeout(() => { if (this.connected()) this.show(); },
      last.settledAt + SETTLED_SHOWN_MS - this.queue.now() + 1000);
    this.lapse?.unref?.();
    const history = [...manual,last].filter(Boolean).sort((a,b) => (b.settledAt ?? b.at)-(a.settledAt ?? a.at));
    const rows = [active,...assigned,...waiting.slice(0,5),...history].filter(Boolean).slice(0,5);
    this.board({ machine:this.paused?'paused':this.machine, agent:'aesel', waiting:waiting.length, asks:rows.map(ask => {
      const work = ask.run;
      const held = this.paused && ask === active && work.phase !== 'deploying';
      return { id:ask.id.slice(0,6), summary:this.title(ask.task), status:held ? 'paused' : work?.phase || (ask.status==='claimed'?'claimed':'queued'),
        ...((work?.detail || work?.reason) && { reason:work.detail || work.reason }),
        ...(work?.rev && { revision:work.rev.slice(0,10) }),
        ...(work?.checks && { checks:work.checks }),
        ...(work?.change && { change:describeChange(work.change,work.files) }),
      };
    }) });
  }

  canCode(ask) {
    return !!this.codeHandle && ask.from?.toLowerCase() === this.codeHandle.toLowerCase();
  }

  // A keeper can retry an ask that stopped before publishing. Never replay a
  // release, even when verification failed or the connection was interrupted.
  retry(prefix) {
    if (!this.connected() || !/^(?:[a-f0-9]{6}|[a-f0-9]{16})$/.test(prefix)) return false;
    const hits = this.queue.list('all').filter(a => a.id.startsWith(prefix) && a.run?.owner === this.owner);
    if (hits.length !== 1) return false;
    const [ask] = hits, run = ask.run;
    if (run.checks || (run.change?.key === 'code' && !this.canCode(ask))) return false;
    if (!(ask.status === 'open' && run.phase === 'manual') &&
        !(ask.status === 'failed' && run.phase === 'failed' && ['prepare','model','tests'].includes(run.reason))) return false;
    if (!this.queue.settle(ask.id,'open').ask) return false;
    void this.receive();
    return true;
  }

  // Only an explicit, unambiguous ID from this handle can add context.
  reference(ask) {
    const ids = ask.task.toLowerCase().match(/(?<![#\w])(?:[a-f0-9]{16}|[a-f0-9]{6})\b/g);
    if (ids?.length !== 1) return;
    const [id] = ids;
    const hits = this.queue.list('all').filter(a => a !== ask && a.at <= ask.at &&
      this.canCode(a) && a.id.startsWith(id));
    if (hits.length === 1) return hits[0].task;
  }

  async offer() {
    let ask = this.current();
    if (this.paused && ask?.run.phase !== 'deploying') return this.show();
    if (!ask) {
      ask = this.queue.list('open').find(a => !a.run ||
        (this.signedIn && a.run.phase === 'login' && a.run.owner === this.owner));
      if (ask && !await this.write(ask, { owner:this.owner, phase:'working' })) return;
    }
    this.show();
    if (!ask || this.sent === ask.id) return;
    this.sent = ask.id;
    const {phase, rev, base} = ask.run;
    this.send({ type:'lane:job', id:ask.id, phase, task:ask.task, rev, base,
      ...(this.canCode(ask) && {code:true,reference:this.reference(ask)}) });
  }

  async step(m) {
    if (m.type === 'signed-in') {
      this.signedIn = true;
      return this.offer();
    }
    // These two messages originate only in the keeper's authenticated chat.
    // Keep the socket open so a resume never needs a separate terminal.
    if (m.type === 'pause' || m.type === 'resume') {
      const pause = m.type === 'pause';
      if (this.pauseFile && pause !== this.paused) {
        if (pause) {
          await mkdir(this.queue.stateDir,{recursive:true});
          await writeFile(this.pauseFile,'',{mode:0o600});
        } else await rm(this.pauseFile,{force:true});
      }
      this.paused = pause;
      if (this.connected()) return this.offer();
      return;
    }
    if (!m.type) return this.offer();
    const ask = this.current();
    if (!ask || m.id !== ask.id || ask.id !== this.sent) return;
    const work = ask.run;
    if (m.type !== 'lane:report') return;
    if (m.phase === 'testing' && work.phase === 'working' && revision(m.base) && revision(m.rev) &&
        (m.change?.key !== 'code' || this.canCode(ask)) && m.base !== m.rev && Array.isArray(m.files) && describeChange(m.change,m.files)) {
      const {key,from,to} = m.change;
      if (await this.write(ask, { ...work, phase:'testing', base:m.base, rev:m.rev,
        files:m.files, change:{key,from,to} })) this.show();
      return;
    }
    if (m.phase === 'tested' && work.phase === 'testing' && work.rev === m.rev &&
        Number.isSafeInteger(m.checks) && m.checks > 0 && m.checks < 100000) {
      // A completed test held across a pause must run again on resume.
      if (work.change?.key === 'code' && !this.canCode(ask)) return;
      if (this.paused) { this.sent = null; return; }
      if (!await this.write(ask, { ...work, phase:'deploying', checks:m.checks })) return;
      this.show();
      this.send({ type:'lane:deploy', id:ask.id, rev:work.rev, base:work.base });
      return;
    }
    const detail = askDetail(m.reason,m.detail);
    if (m.phase === 'live' && work.phase === 'deploying' && work.rev === m.rev) {
      if (!await this.write(ask, { ...work, phase:'live' }, 'done')) return;
    } else if (m.phase === 'failed' && m.reason === 'stale' && work.phase === 'testing' &&
        work.rev === m.rev && (work.retries || 0) < 2) {
      // Only a test can restart. Once a release has begun it may already
      // have pushed, and must never be replayed.
      if (!await this.write(ask,{owner:this.owner,phase:'working',retries:(work.retries || 0)+1})) return;
      this.sent = null;
      return this.offer();
    } else if (m.phase === 'failed' && m.reason === 'login' && work.phase === 'working') {
      this.signedIn = false;
      if (!await this.write(ask, {owner:this.owner,phase:'login'},'open')) return;
    } else if (m.phase === 'failed' && m.reason === 'scope' && work.phase === 'working') {
      // A different Aesel can still take this one via the normal queue.
      if (!await this.write(ask, {owner:this.owner,phase:'manual',...(detail && {detail})},'open')) return;
    } else if (m.phase === 'failed' && reasons.has(m.reason) && (!work.rev || m.rev === work.rev)) {
      if (!await this.write(ask, { ...work, phase:'failed', reason:m.reason, ...(detail && {detail}) }, 'failed')) return;
    } else return;
    this.sent = null;
    this.send({ type:'lane:settled', id:ask.id, status:ask.status });
    await this.offer();
  }
}
