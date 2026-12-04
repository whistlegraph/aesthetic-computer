// The document and /health carry the same build id. Keep one reload receipt per pane
// so a stale page cannot keep reloading itself or ring the arrival cue on an ordinary launch.
const key = 'rax:page-reload';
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
