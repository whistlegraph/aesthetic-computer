// Seats can change on every restart. One short-lived position per verified
// account (or server-issued guest identity), with no login or client pose.
import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { mkdir, rename, writeFile } from 'node:fs/promises';
import { resolve } from 'node:path';

const lifetime = 10 * 60000;
const limit = 1024;
export function rejoinKey(member) {
  const identity = member.handle && member.accountId ? 'account/' + member.accountId
    : !member.handle && member.room.guests && member.owner ? 'guest/' + member.owner : null;
  return identity && createHash('sha256').update(identity).digest('hex');
}

export class RejoinPositions {
  constructor(directory, now = Date.now) {
    this.now = now;
    this.pending = new Map();
    this.queue = Promise.resolve();
    if (!directory) return;
    this.directory = directory;
    this.path = resolve(directory, 'rejoin-positions.json');
    try {
      const rows = JSON.parse(readFileSync(this.path, 'utf8'));
      for (const [id, row] of rows.slice(-limit))
        if (/^[a-f0-9]{64}$/.test(id) && this.fresh(row)) this.pending.set(id, row);
    } catch {} // First start or unreadable checkpoint.
  }
  fresh(row) {
    const age = this.now() - row?.at;
    return age >= 0 && age < lifetime;
  }
  record(member, seat, room, leaving, rows, at) {
    if (room.match.competitive) return;
    const id = rejoinKey(member);
    if (!id || seat < 0) return;
    const pose = !leaving && room.match.returnPose(room.match.seats[seat]?.player);
    rows.delete(id);
    if (!pose) return;
    rows.set(id, {room:room.key, at, pose});
    if (rows.size > limit) rows.delete(rows.keys().next().value);
  }
  remember(member, leaving, seat = member.seat, room = member.room) {
    this.record(member, seat, room, leaving, this.pending, this.now());
  }
  forget(member) {
    this.pending.delete(rejoinKey(member));
  }
  restore(member, seat = member.seat) {
    const id = rejoinKey(member), row = this.pending.get(id);
    if (!row || seat < 0) return false;
    this.pending.delete(id);
    return this.fresh(row) && row.room === member.room.key &&
      member.room.match.restorePose(member.room.match.seats[seat], row.pose);
  }
  save(members, closing = false) {
    for (const [id, row] of this.pending) if (!this.fresh(row)) this.pending.delete(id);
    if (!this.path) return this.queue;
    // A live checkpoint is only for recovery by the next process. Another
    // screen taking over a seat in this process always gets its live body.
    const rows = new Map(this.pending), now = this.now();
    // Refresh the timestamp of stationary bodies twice a minute and on exit.
    if (closing || this.at == null || now - this.at >= 30000) this.at = now;
    for (const member of members) {
      const {room} = member;
      const seat = member.seat >= 0 ? member.seat :
        member.drone && member.handle ? room.parked.get(room.person(member))?.seat : null;
      if (seat != null) this.record(member, seat, room, false, rows, this.at);
    }
    const text = JSON.stringify([...rows]);
    if (text === this.previous) return this.queue;
    this.previous = text;
    return this.queue = this.queue.then(async () => {
      await mkdir(this.directory, {recursive:true});
      await writeFile(this.path + '.tmp', text, {mode:0o600});
      await rename(this.path + '.tmp', this.path);
    }).catch(error => {
      this.previous = null;
      console.warn('[rax] position checkpoint:', error.code);
    });
  }
}
