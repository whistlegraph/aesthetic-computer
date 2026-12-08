import { INPUT_BATCH } from './match.mjs';
import { command } from './net.mjs';

// A peer can open with earlier commands still in flight over WebSocket.
// Hold a bounded window until either path supplies the missing sequence.
export class MovementInput {
  waiting = new Map();
  epoch = 0;

  receive(match, seat, epoch, commands, fast) {
    const body = match.seats[seat];
    if (!body || !Array.isArray(commands) || commands.length > INPUT_BATCH) return false;
    if (epoch !== this.epoch) {
      this.waiting.clear();
      this.epoch = epoch;
    }
    let active = false;
    if (!fast) active = match.input(seat, commands);
    let next = (body.queue.at(-1)?.seq ?? body.ack) + 1;
    for (const seq of this.waiting.keys()) if (seq < next) this.waiting.delete(seq);
    if (fast) {
      for (const raw of commands) {
        if (raw?.seq >= next && raw.seq < next + 32 && !this.waiting.has(raw.seq) && command(raw))
          this.waiting.set(raw.seq, raw);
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
