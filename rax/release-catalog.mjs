// This is the shared part of a release. Browser timers and the application
// of a live batch stay outside the server import graph.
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

// Say the change as it was written, never a ticket, a delivery direction,
// or a list of instructions to the developer. (2026-12-19, @jeffrey: "i dont
// like all the 'now u can give' prefix stuff": no "Now", no "you can", no
// "Rax fixes"; the subject is the sentence.)
function spokenChange(subject) {
  // Speak the standalone product name. Keep links, paths and other hosts out.
  subject = subject.replace(/(^|\s)rax\.ac(?=\s|$)/gi, '$1Rax');
  if (/\b(?:regression coverage|Codex|unit tests?|test suite)\b/i.test(subject)) return '';
  if (!/[a-z]/i.test(subject) || /[\[\]{}<>\\]|www\.|\w+\.\w{2,}/i.test(subject)) return '';
  const text = subject.replace(/^now /i, '').replace(/^(?:you can|players can) /i, '')
    .split(/, (?!plus\b)| and (?=(?:test|verify|deploy|refactor|document)\b)/i)[0];
  if (/^(?:test|verify|deploy|refactor|document|bump|revert|merge|debug|log)\b/i.test(text)) return '';
  return text;
}

// Two short clauses or one longer one. Don't chop a phrase to fit.
export function releaseSpeech(commit) {
  const said = line => line ? line.replace(/^[a-z]/, c => c.toUpperCase()) + '.' : '';
  let line = '';
  for (const subject of subjectsFor(commit)) {
    const phrase = spokenChange(subject);
    if (!phrase) continue;
    const next = line ? line + ' and ' + phrase : phrase;
    if (next.length > 110 || next.split(' ').length > 18 || (next.match(/\band\b/gi) || []).length > 2) continue;
    if (line) return said(next);
    line = next;
  }
  return said(line);
}
