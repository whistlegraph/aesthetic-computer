import { liveModules } from './browser-modules.mjs';
import { releaseLines, releaseSpeech } from './release-catalog.mjs';
export { liveModules };
export { releaseLine, releaseLines, releaseSpeech, releaseSubject } from './release-catalog.mjs';

// The document and /health carry the same build id. Keep one reload receipt per pane
// so a stale page cannot keep reloading itself or ring the arrival cue on an ordinary launch.
const key = 'rax:page-reload';
const spokenKey = 'rax:spoken-release';
const recentMs = 120000;

export class ReleaseFollower {
  constructor(build, storage, now = Date.now) {
    this.build = build;
    this.storage = storage;
    this.now = now;
    this.target = null;
    try { this.receipt = JSON.parse(storage.getItem(key)); } catch {}
    this.updated = !!build && this.receipt?.to === build && this.receipt.from !== build
      && now() - this.receipt.at >= 0 && now() - this.receipt.at < recentMs;
    if (this.receipt && this.receipt.from !== build) {
      try { storage.removeItem(key); } catch {}
      this.receipt = null;
    }
  }

  observe(build) {
    if (!build || !this.build || this.leaving) return;
    const target = build === this.build || this.receipt?.to === build ? null : build;
    if (this.target === target) return;
    this.attempted = null;
    this.target = target;
    this.reloadAt = this.waitingUntil = this.checkedUntil = 0;
    this.waiting = this.pushed = this.serverPlaying = false;
    this.pendingSince = this.now();
    this.baseline = this.quietSince = null;
  }

  // A quiet interval can end while a poll is in flight. Never navigate on
  // an old countdown after a sleeping tab, connection loss or another run.
  window(play, now, playing) {
    if (!this.target) return;
    this.reloadAt = this.checkedUntil = 0;
    this.pushed = play?.push === true;
    this.serverPlaying = play?.active === true;
    if (typeof play?.active !== 'boolean') return;
    if (play.active || playing) {
      if (!this.waiting) this.waitingUntil = now + 5500;
      this.waiting = true;
      return;
    }
    this.waiting = false;
    this.waitingUntil = 0;
    this.checkedUntil = now + 2000;
    if (Number.isFinite(play.reloadAt)) this.reloadAt = play.reloadAt;
    else if (this.canReload(play, false)) this.reloadAt = now;
  }

  due(now, playing) {
    return !!this.reloadAt && now >= this.reloadAt && now <= this.checkedUntil && !playing;
  }

  // A live replacement is an arrival, with no navigation or reload receipt.
  async replace(health, install, load = url => import(url)) {
    const { pageBuild: build, pageLive: next } = health;
    if (!this.target || this.target !== build || this.attempted === build ||
        !this.live?.base || next?.base !== this.live.base || !next.modules) return false;
    this.attempted = build;
    const valid = map => map && Object.keys(map).length === liveModules.length &&
      liveModules.every(name => /^[a-f0-9]{20}$/.test(map[name]));
    if (!valid(next.modules) || !valid(this.live.modules)) return false;
    const changed = liveModules.filter(name => next.modules[name] !== this.live.modules[name]);
    if (!changed.length) return false;
    let timer;
    try {
      const imports = changed.map(async name => [name, await load('./' + name + '?v=' + next.modules[name])]);
      const entries = await Promise.race([
        Promise.all(imports),
        new Promise(resolve => { timer = setTimeout(resolve, 4000); }),
      ]);
      if (!entries || this.target !== build || this.leaving || !install(Object.fromEntries(entries))) return false;
    } catch {
      return false; // Unsupported exports or a failed import use the normal quiet reload.
    } finally { clearTimeout(timer); }
    this.build = build;
    this.live = next;
    this.updated = true;
    this.notes = this.lastVisible = this.speech = this.lines = null;
    this.readMs = 0;
    this.observe(build);
    return true;
  }

  // The new document may precede /health. Never announce a different
  // document's notes, or restart the sequence with every health poll.
  arrive(health) {
    if (!this.updated || this.notes || health?.pageBuild !== this.build) return;
    const lines = releaseLines(health.commit);
    if (lines.length) {
      this.speech = releaseSpeech(health.commit);
      let heard;
      try { heard = JSON.parse(this.storage.getItem(spokenKey)); } catch {}
      const age = this.now() - heard?.at;
      const recent = age >= 0 && age < recentMs;
      const fresh = recent && Array.isArray(heard.lines) ? lines.filter(text => !heard.lines.includes(text)) : lines;
      this.notes = fresh.map(text => ({ text, color: 0x8fffd4 }));
      if (recent && heard.speech === this.speech) return;
      this.lines = lines;
      return this.speech;
    }
  }

  // A TV can sit muted through a restart. Preparing the clip isn't playback.
  spoken() {
    if (!this.speech || !this.lines) return;
    try {
      this.storage.setItem(spokenKey, JSON.stringify({ speech: this.speech, lines: this.lines, at: this.now() }));
    } catch {}
  }

  note(now, visible) {
    if (!this.notes?.length) return null;
    if (!visible) { this.lastVisible = null; return null; }
    this.readMs = (this.readMs ?? 0) + Math.max(0, now - (this.lastVisible ?? now));
    this.lastVisible = now;
    if (this.readMs >= 7000) {
      this.notes.shift();
      this.readMs = 0;
    }
    return this.notes[0] ?? null;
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

  take(build = this.target) {
    if (!build || build !== this.target || this.leaving) return false;
    this.leaving = true;
    this.receipt = { from: this.build, to: this.target, at: this.now() };
    try { this.storage.setItem(key, JSON.stringify(this.receipt)); } catch {}
    this.target = null;
    return true;
  }
}

// 🔁 A page comes back to a restarted server and a new page is waiting for it. Take it now, while the room is down anyway?
// A page that has only looked on (no body here, none it stepped out of) has nothing a rejoin would keep: yes, whatever is
// in play (2026-12-19: watch screens and the FF1 rejoined a game that was not theirs, then were reloaded ten seconds on).
// A body's page takes it only when nobody is mid-game, by its own picture and by the server's word; otherwise it rejoins to
// take its game up again, and the release waits for a break.
export function reloadInOutage({ looking, playing, window }) {
  if (looking) return true;
  return !playing && window?.active === false;
}

// A new socket can be healthy before the room knows who came back. Only a
// verified seat confirmation can say the game resumed.
export class RejoinStatus {
  restart(keeping) {
    this.expected = true;
    this.keeping = !!keeping;
    this.resumedUntil = 0;
  }
  welcome(data, now) {
    this.joining = !!data.resuming;
    this.joinUntil = this.joining && Number.isFinite(data.resumeUntil) ? data.resumeUntil : 0;
    if (!this.joining) this.finish(false, now);
  }
  finish(resumed, now) {
    if (resumed || this.expected) {
      this.outcome = resumed ? 'resumed' : this.keeping ? 'unavailable' : 'connected';
      this.resumedUntil = now + 4000;
    }
    this.joining = this.keeping = this.expected = false;
    this.joinUntil = 0;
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
