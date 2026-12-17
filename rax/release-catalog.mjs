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
