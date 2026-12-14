// The document and /health carry the same build id. Keep one reload receipt per pane
// so a stale page cannot keep reloading itself or ring the arrival cue on an ordinary launch.
const key = 'rax:page-reload';

// /health carries the public subject of the served commit. Only read Rax
// subjects, without the ticket number, and prefer a complete short clause.
export function releaseLine(message) {
  const note = typeof message === 'string' && message.match(/^rax(?:\s+[a-f0-9]{6})?:\s*(.+)/i)?.[1];
  if (!note) return '';
  let text = note.split(/[.!?;](?:\s|$)|\s+[—–]\s+/)[0].trim().replace(/\s+/g, ' ');
  const brief = s => s.length <= 90 && s.split(' ').length <= 16;
  if (!brief(text)) text = text.split(/, | and /)[0];
  if (!text || !brief(text) || /https?:\/\//i.test(text)) return '';
  return 'New in Rax. ' + text + '.';
}

export class ReleaseFollower {
  constructor(build, storage, now = Date.now) {
    this.build = build;
    this.storage = storage;
    this.now = now;
    this.target = null;
    try { this.receipt = JSON.parse(storage.getItem(key)); } catch {}
    this.updated = !!build && this.receipt?.to === build && this.receipt.from !== build
      && now() - this.receipt.at >= 0 && now() - this.receipt.at < 120000;
    if (this.receipt && this.receipt.from !== build) {
      try { storage.removeItem(key); } catch {}
      this.receipt = null;
    }
  }

  observe(build) {
    if (!build || !this.build) return;
    const target = build === this.build || this.receipt?.to === build ? null : build;
    if (this.target === target) return;
    this.target = target;
    this.pendingSince = this.now();
    this.baseline = this.quietSince = null;
  }

  canReload(play, playing) {
    if (!this.target || !Number.isFinite(play?.reset)) return false;
    this.baseline ??= play.reset;
    const now = this.now();
    this.quietSince = play.active === false ? this.quietSince ?? now : null;
    return !playing && play.active === false && now - this.pendingSince >= 1000 &&
      (play.reset > this.baseline || (play.reset > 0 && now - play.reset < 5000) ||
       (this.quietSince !== null && now - this.quietSince > 10000));
  }

  take() {
    if (!this.target) return false;
    this.receipt = { from: this.build, to: this.target, at: this.now() };
    try { this.storage.setItem(key, JSON.stringify(this.receipt)); } catch {}
    this.target = null;
    return true;
  }
}

// UTC deadlines survive delivery jitter. Audio can be queued ahead on its own
// clock. A late join renders the current phase and skips expired one-shots.
export class WorldCues {
  constructor() {
    this.startAt = this.stopAt = this.updateAt = 0;
    this.phaseAt = this.phase = this.previousPhase = 0;
    this.played = new Map();
  }

  observe(state) {
    if (!Number.isSafeInteger(state?.startAt) || state.startAt <= 0) return;
    if (state.startAt < this.startAt) return;
    if (state.startAt > this.startAt) {
      this.startAt = state.startAt;
      this.stopAt = this.updateAt = this.phaseAt = this.phase = this.previousPhase = 0;
    }
    if (Number.isSafeInteger(state.phaseAt) && state.phaseAt >= this.phaseAt) {
      this.phaseAt = state.phaseAt;
      this.phase = state.phase;
      this.previousPhase = state.previousPhase;
    }
    for (const key of ['stopAt', 'updateAt'])
      if (Number.isSafeInteger(state[key])) this[key] = Math.max(this[key], state[key]);
  }

  schedule(now, play) {
    for (const key of ['startAt', 'updateAt', 'stopAt']) {
      const at = this[key], remaining = at - now;
      if (!at || remaining < -40 || remaining > 1000 || this.played.get(key) === at) continue;
      this.played.set(key, at);
      play(key === 'startAt', Math.max(0, remaining) / 1000);
    }
  }
}
