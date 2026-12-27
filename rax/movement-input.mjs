import { INPUT_BATCH } from './match.mjs';
import { command, bowlMovement } from './net.mjs';
import { ICE_BOWL } from './world.mjs';

// A peer can open with earlier commands still in flight over WebSocket.
// Hold a bounded window until either path supplies the missing sequence.
export class MovementInput {
  waiting = new Map();
  epoch = 0;
  lastReceipt = { udp: -Infinity, backup: -Infinity };

  // A receipt describes only the prefix accepted into the authoritative
  // queue. A gap requests repair earlier than the periodic health check.
  receipt(match, seat, commands, now, source = 'udp') {
    const body = match.seats[seat];
    if (!body || !Array.isArray(commands) || !commands.length || commands.length > INPUT_BATCH) return;
    const movementAck = body.queue.at(-1)?.seq ?? body.ack;
    const missing = this.waiting.size > 0 || commands.at(-1)?.seq > movementAck;
    if (!missing && source === 'backup') return;
    if (now - this.lastReceipt[source] < (missing ? 75 : 750)) return;
    this.lastReceipt[source] = now;
    return { movementAck, missing };
  }

  receive(match, seat, epoch, commands, fast) {
    const body = match.seats[seat];
    if (!body || !Array.isArray(commands) || commands.length > INPUT_BATCH) return false;
    if (epoch !== this.epoch) {
      this.waiting.clear();
      this.epoch = epoch;
      this.lastReceipt.udp = this.lastReceipt.backup = -Infinity;
    }
    // A change can land between a packet and the gap it is waiting on.
    if (this.turn !== match.bowlTurn) {
      for (const [seq, c] of this.waiting)
        this.waiting.set(seq, c.rcDrive === true ? {...c, bowlTurn:-1} : bowlMovement(c, match.focusedBowl === ICE_BOWL));
      this.turn = match.bowlTurn;
    }
    let active = false;
    if (!fast) active = match.input(seat, commands);
    let next = (body.queue.at(-1)?.seq ?? body.ack) + 1;
    for (const seq of this.waiting.keys()) if (seq < next) this.waiting.delete(seq);
    if (fast) {
      for (const raw of commands) {
        if (!(raw?.seq >= next && raw.seq < next + 32) || this.waiting.has(raw.seq) || !command(raw)) continue;
        // The match checks the driver's turn. Preserve it in focus too.
        let queued = raw;
        if (match.focusedBowl && raw.rcDrive !== true) queued = bowlMovement(raw, match.focusedBowl === ICE_BOWL);
        else if (match.competitive && raw.bowlTurn !== match.bowlTurn) queued = {...raw, bowlTurn:-1};
        this.waiting.set(raw.seq, queued);
      }
    }
    while (this.waiting.has(next)) {
      const batch = [];
      while (batch.length < INPUT_BATCH && this.waiting.has(next)) {
        batch.push(this.waiting.get(next));
        this.waiting.delete(next++);
      }
      active = match.input(seat, batch) || active;
      if (body.queue.at(-1)?.seq !== next - 1) break;
    }
    return active;
  }
}
