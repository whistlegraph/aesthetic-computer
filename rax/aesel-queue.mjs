// 🎫 The keeper's Aesel queue, kept on the server (2026-12-14, @jeffrey: "can we make sure the aesel
// rax queue is permanent so we can filter out chat messages in rax prefixed with aesel and auto tag
// them with an endpoint aesel can hit on the rax product that pulls and manages the queue", and of the
// settled ones: "yes only @jeffrey unlimited finished tickets - and keep audio too").
// Every "aesel …" line the keeper says in Rax, typed or spoken, is an ask here first (ask-word.mjs). A
// listening Aesel (agent-lane.mjs) is handed it at once, or later when it listens again; any Aesel can
// read and settle the queue over /aesel/queue with the keeper's AC token (server.mjs).
// Kept, for good: the ask's words, who said them, how and when, what became of it, and for a spoken
// one where its recording is (ask-audio.mjs). One file, written whole (a temp file renamed over it), so
// a crash leaves the last good queue. (About 300 bytes an ask: ten thousand is some 3 MB, rewritten
// on each change.)
import { createHash, randomBytes } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { mkdir, rename, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';

export const STATUSES = Object.freeze(['open', 'claimed', 'done', 'failed', 'dropped']);
const SETTLED = new Set(['done', 'failed', 'dropped']);
const SOURCES = new Set(['chat', 'voice', 'api', 'tiktok']);
const MAX_OPEN = 200; // (open and claimed together: a flood is refused, not stored)
const ID = /^[a-f0-9]{16}$/;
const label = (s, n = 40) => typeof s === 'string' && s.trim() ? s.replace(/[^\x20-\x7e]/g, ' ').replace(/\s+/g, ' ').trim().slice(0, n) : null;

export class AeselQueue {
  constructor({ stateDir = null, now = Date.now } = {}) {
    this.now = now;
    this.asks = new Map(); // id → ask, oldest first
    this.saved = Promise.resolve();
    this.file = stateDir && resolve(stateDir, 'aesel-queue.json');
    this.stateDir = stateDir;
    if (!this.file) return;
    try {
      const rows = JSON.parse(readFileSync(this.file, 'utf8'));
      for (const a of Array.isArray(rows) ? rows : []) {
        if (ID.test(a?.id) && typeof a.task === 'string' && STATUSES.includes(a.status)) this.asks.set(a.id, a);
      }
    } catch {} // (none yet, or damaged: the room starts all the same)
  }

  // A new ask, or null when the words are empty or too many are waiting.
  add({ task, from, source = 'chat', room = null, commentId }) {
    task = label(task, 140);
    if (!task) return null;
    // The same live event can return after a camera or room restart.
    // Derive the ask ID without keeping the external comment ID on disk.
    if (source === 'tiktok' && (typeof commentId !== 'string' || !/^\d{12,22}$/.test(commentId))) return null;
    const id = source === 'tiktok'
      ? createHash('sha256').update('tiktok:' + commentId).digest('hex').slice(0,16)
      : randomBytes(8).toString('hex');
    if (this.asks.has(id) || this.list('waiting').length >= MAX_OPEN) return null;
    const ask = {
      id, task, from: label(from, 16), source: SOURCES.has(source) ? source : 'chat',
      ...(label(room, 32) && { room: label(room, 32) }), at: this.now(), status: 'open',
    };
    this.asks.set(ask.id, ask);
    this.save();
    return ask;
  }

  get(id) { return this.asks.get(id) || null; }

  // 'waiting' is open and claimed; 'all' is everything kept.
  list(status = 'waiting') {
    const all = [...this.asks.values()];
    if (status === 'all') return all;
    if (status === 'waiting') return all.filter(a => !SETTLED.has(a.status));
    return all.filter(a => a.status === status);
  }

  // claim, done, failed, drop, or open (back in the queue). → { ask } or { error, code }.
  settle(id, action, { by = null, note = null, recover = false } = {}) {
    const ask = this.asks.get(id);
    if (!ask) return { error: 'Not in the queue', code: 404 };
    const status = { claim: 'claimed', done: 'done', failed: 'failed', drop: 'dropped', open: 'open' }[action];
    if (typeof action !== 'string' || !STATUSES.includes(status)) return { error: 'action is claim, done, failed, drop or open', code: 400 };
    if (ask.run && ask.status === 'claimed' &&
        !(recover && ask.run.phase !== 'deploying' && ['open','drop'].includes(action)))
      return { error: 'The worker is handling this ask', code: 409 };
    by = label(by, 40);
    if (action === 'claim' && ask.status === 'claimed' && ask.by && by && ask.by !== by)
      return { error: `Claimed by ${ask.by}`, code: 409 };
    if (action === 'claim' && SETTLED.has(ask.status)) return { error: `Already ${ask.status}`, code: 409 };
    const at = this.now();
    if (['manual','login'].includes(ask.run?.phase) || action === 'drop') delete ask.run;
    ask.status = status;
    if (status === 'claimed') Object.assign(ask, { by: by || ask.by || 'aesel', claimedAt: at });
    else if (status === 'open') { delete ask.by; delete ask.claimedAt; delete ask.settledAt; delete ask.note; delete ask.run; }
    else ask.settledAt = at;
    if (label(note, 200)) ask.note = label(note, 200);
    this.save();
    return { ask };
  }

  // Where a spoken ask's recording is kept: { key, type, bytes, seconds }.
  hear(id, audio) {
    const ask = this.asks.get(id);
    if (!ask) return null;
    ask.audio = audio;
    this.save();
    return ask;
  }

  // Gone for good (its recording is the caller's to delete).
  remove(id) {
    const ask = this.asks.get(id);
    if (ask) { this.asks.delete(id); this.save(); }
    return ask || null;
  }

  save() {
    if (!this.file) return Promise.resolve(true);
    const rows = JSON.stringify([...this.asks.values()]);
    return this.saved = this.saved.then(async () => {
      await mkdir(this.stateDir, { recursive: true });
      const temp = this.file + '.tmp';
      await writeFile(temp, rows, { mode: 0o600 });
      await rename(temp, this.file);
      return true;
    }).catch(() => { console.warn('🎫 Rax could not save the Aesel queue'); return false; });
  }
}
