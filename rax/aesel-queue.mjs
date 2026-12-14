// 🎫 The keeper's Aesel queue, kept on the server (2026-12-14, @jeffrey: "can we make sure the aesel
// rax queue is permanent so we can filter out chat messages in rax prefixed with aesel and auto tag
// them with an endpoint aesel can hit on the rax product that pulls and manages the queue").
// Every "aesel …" line the keeper says in Rax, typed or spoken, is a ticket here first. A listening
// Aesel (agent-lane.mjs) is handed it at once, or later when it listens again; any Aesel can read
// and settle the queue over GET/POST /aesel/queue with the keeper's AC token.
// Kept: the ticket's words, who said them, how and when, and what became of it. One file, written
// whole (a temp file renamed over it), so a crash leaves the last good queue.
import { randomBytes } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { mkdir, rename, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';

export const STATUSES = Object.freeze(['open', 'claimed', 'done', 'failed', 'dropped']);
const SETTLED = new Set(['done', 'failed', 'dropped']);
const SOURCES = new Set(['chat', 'voice', 'api']);
const KEEP_SETTLED = 300; // (settled tickets kept for the record; the oldest go first)
const MAX_OPEN = 200; // (open and claimed together: a flood is refused, not stored)
const ID = /^[a-f0-9]{16}$/;
const label = (s, n = 40) => typeof s === 'string' && s.trim() ? s.replace(/[^\x20-\x7e]/g, ' ').replace(/\s+/g, ' ').trim().slice(0, n) : null;

export class AeselQueue {
  constructor({ stateDir = null, now = Date.now } = {}) {
    this.now = now;
    this.tickets = new Map(); // id → ticket, oldest first
    this.saved = Promise.resolve();
    this.file = stateDir && resolve(stateDir, 'aesel-queue.json');
    this.stateDir = stateDir;
    if (!this.file) return;
    try {
      const rows = JSON.parse(readFileSync(this.file, 'utf8'));
      for (const t of Array.isArray(rows) ? rows : []) {
        if (ID.test(t?.id) && typeof t.task === 'string' && STATUSES.includes(t.status)) this.tickets.set(t.id, t);
      }
    } catch {} // (none yet, or damaged: the room starts all the same)
  }

  // A new ticket, or null when the words are empty or too many are waiting.
  add({ task, from, source = 'chat', room = null }) {
    task = label(task, 140);
    if (!task) return null;
    if (this.list('waiting').length >= MAX_OPEN) return null;
    const ticket = {
      id: randomBytes(8).toString('hex'), task, from: label(from, 16), source: SOURCES.has(source) ? source : 'chat',
      ...(label(room, 32) && { room: label(room, 32) }), at: this.now(), status: 'open',
    };
    this.tickets.set(ticket.id, ticket);
    this.save();
    return ticket;
  }

  get(id) { return this.tickets.get(id) || null; }

  // 'waiting' is open and claimed; 'all' is everything kept.
  list(status = 'waiting') {
    const all = [...this.tickets.values()];
    if (status === 'all') return all;
    if (status === 'waiting') return all.filter(t => !SETTLED.has(t.status));
    return all.filter(t => t.status === status);
  }

  // claim, done, failed, drop, or open (back in the queue). → { ticket } or { error, code }.
  settle(id, action, { by = null, note = null } = {}) {
    const ticket = this.tickets.get(id);
    if (!ticket) return { error: 'No such ticket', code: 404 };
    const status = { claim: 'claimed', done: 'done', failed: 'failed', drop: 'dropped', open: 'open' }[action];
    if (!status) return { error: 'action is claim, done, failed, drop or open', code: 400 };
    by = label(by, 40);
    if (action === 'claim' && ticket.status === 'claimed' && ticket.by && by && ticket.by !== by)
      return { error: `Claimed by ${ticket.by}`, code: 409 };
    if (action === 'claim' && SETTLED.has(ticket.status)) return { error: `Already ${ticket.status}`, code: 409 };
    const at = this.now();
    ticket.status = status;
    if (status === 'claimed') Object.assign(ticket, { by: by || ticket.by || 'aesel', claimedAt: at });
    else if (status === 'open') { delete ticket.by; delete ticket.claimedAt; delete ticket.settledAt; delete ticket.note; }
    else ticket.settledAt = at;
    if (label(note, 200)) ticket.note = label(note, 200);
    this.prune();
    this.save();
    return { ticket };
  }

  prune() {
    const settled = [...this.tickets.values()].filter(t => SETTLED.has(t.status)).sort((a, b) => a.settledAt - b.settledAt);
    for (const t of settled.slice(0, Math.max(0, settled.length - KEEP_SETTLED))) this.tickets.delete(t.id);
  }

  save() {
    if (!this.file) return;
    const rows = JSON.stringify([...this.tickets.values()]);
    this.saved = this.saved.then(async () => {
      await mkdir(this.stateDir, { recursive: true });
      const temp = this.file + '.tmp';
      await writeFile(temp, rows, { mode: 0o600 });
      await rename(temp, this.file);
    }).catch(() => console.warn('🎫 Rax could not save the Aesel queue'));
  }
}
