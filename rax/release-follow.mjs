// The document and /health carry the same build id. Keep one reload receipt per pane
// so a stale page cannot keep reloading itself or ring the arrival cue on an ordinary launch.
const key = 'rax:page-reload';
const spokenKey = 'rax:spoken-release';
const recentMs = 120000;

// /health carries the public subjects of the served release. Only read Rax
// subjects, without the ticket number, and prefer a complete short clause.
export function releaseSubject(message) {
  const note = typeof message === 'string' && message.match(/^(?:rax(?:ball)?|obby)(?:\s+[a-f0-9]{6})?:\s*(.+)/i)?.[1];
  if (!note) return '';
  // Both HUD fonts share printable ASCII. Fold punctuation before measuring
  // the notice, including old commit subjects read directly from /health.
  const clause = note.split(/[.!?;](?:\s|$)|\s+[—–]\s+/)[0];
  let text = clause.normalize('NFKD').replace(/\p{M}/gu, '')
    .replace(/[“”„«»]/g, '"').replace(/[‘’‚]/g, "'").replace(/[‐‑‒–—−]/g, '-')
    .replace(/[^\x20-\x7e\p{C}]/gu, ' ').trim().replace(/\s+/g, ' ');
  const brief = s => s.length <= 90 && s.split(' ').length <= 16;
  if (!brief(text)) text = text.split(/, | and /)[0];
  if (!text || !brief(text) || /https?:\/\/|[^\x20-\x7e]|[<>]/i.test(text)) return '';
  return text;
}

function notice(text) {
  return text ? 'New in Rax. ' + text + '.' : '';
}

export function releaseLine(message) {
  return notice(releaseSubject(message));
}

// Older deployers only wrote the final commit. A batch can carry several
// changes. Keep the newest four distinct, short, player-facing Rax lines.
function subjectsFor(commit) {
  const subjects = Array.isArray(commit?.changes) && commit.changes.length ? commit.changes : [commit?.message];
  return [...new Set(subjects.map(releaseSubject).filter(Boolean))].slice(0, 4);
}

export function releaseLines(commit) {
  return subjectsFor(commit).map(notice);
}

// Say what a player can do or see, never a ticket, a delivery direction,
// or a list of instructions to the developer.
function spokenChange(subject) {
  // Speak the standalone product name. Keep links, paths and other hosts out.
  subject = subject.replace(/(^|\s)rax\.ac(?=\s|$)/gi, '$1Rax');
  if (/\b(?:regression coverage|Codex|unit tests?|test suite)\b/i.test(subject)) return '';
  if (!/[a-z]/i.test(subject) || /[\[\]{}<>\\]|www\.|\w+\.\w{2,}/i.test(subject)) return '';
  let text = subject.replace(/^now /i, '').replace(/\s+now\b/i, '')
    .replace(/^(fix|repair|align|allow)ed /i, '$1 ')
    .replace(/^(improve|update|change|remove|enable)d /i, '$1 ')
    .replace(/^(?:let|allow|enable) (?:the )?(?:players?|you|users?) (?:to )?/i, '')
    .replace(/^(?:you can|players can) /i, '')
    .split(/, (?!plus\b)| and (?=(?:test|verify|deploy|refactor|document)\b)/i)[0];
  if (/^(?:test|verify|deploy|refactor|document|bump|revert|merge|debug|log)\b/i.test(text)) return '';

  // A change to the world itself, as opposed to a new player action.
  const world = text.match(/^(align|line up|center|keep|enlarge|smooth|mirror|remove|hide|fix|repair|make|allow|let|require|improve|update|change) (.+)/i);
  if (world) {
    const verb = world[1].toLowerCase();
    const present = { 'line up':'lines up', fix:'fixes' }[verb] || verb + 's';
    return 'Rax ' + present + ' ' + world[2].split(/ and (?=(?:keep|allow|let|show|add|hide|smooth|remove|make|fix|give|align|center|draw)\b)/i)[0];
  }
  if (/^(?:the |a |an |your |our |it |rax |there |\S+ (?:can|is|are|has|have|works?|stays?|moves?|lean|rise|gets?|runs?|jumps?|open|close|feel|look|sound)\b)/i.test(text)) return text;
  text = text.replace(/^(?:add|added|adds|introduce|enable) (?:support for )?/i, 'use ')
    .replace(/^(?:show|display|draw|offer) /i, 'see ')
    .replace(/^new /i, 'try new ');
  return 'you can ' + text.replace(/^[A-Z](?=[a-z])/, c => c.toLowerCase());
}

// Two short clauses or one longer one. Don't chop a phrase to fit.
export function releaseSpeech(commit) {
  let line = '';
  for (const subject of subjectsFor(commit)) {
    let phrase = spokenChange(subject);
    if (!phrase) continue;
    if (line.startsWith('you can ')) phrase = phrase.replace(/^you can /, '');
    const next = line ? line + ' and ' + phrase : phrase;
    if (next.length > 110 || next.split(' ').length > 18 || (next.match(/\band\b/gi) || []).length > 2) continue;
    if (line) return 'Now ' + next + '.';
    line = next;
  }
  return line ? 'Now ' + line + '.' : '';
}

export const liveModules = ['lens-water.mjs', 'laklok-marquee.mjs', 'hud-strips.mjs'];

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
    this.reloadAt = 0;
    this.pendingSince = this.now();
    this.baseline = this.quietSince = null;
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
