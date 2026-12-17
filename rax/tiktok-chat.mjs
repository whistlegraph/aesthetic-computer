// External display names are labels, never handles. Preserve joined emoji
// while excluding controls, bidi overrides and invisible-only labels.
const segments = new Intl.Segmenter(undefined, { granularity: 'grapheme' });
export function viewerName(value) {
  const safe = value.slice(0, 256).normalize('NFKC')
    .replace(/[^\p{L}\p{M}\p{N}._ \p{Extended_Pictographic}\p{Regional_Indicator}\p{Emoji_Modifier}\u200d]/gu, '')
    .replace(/ +/g, ' ').trim();
  let name = '', count = 0;
  for (const { segment } of segments.segment(safe)) {
    if (segment === ' ' && name) { name += segment; continue; }
    if (!/[\p{L}\p{N}._\p{Extended_Pictographic}\p{Regional_Indicator}]/u.test(segment)) continue;
    if (segment.length > 32) continue;
    if (++count > 24) break;
    name += segment;
  }
  return name.trim();
}

// Only the authenticated camera supplies these public TikTok account IDs.
// Never accept a display name, a user-supplied handle or a seat as proof.
const hosts = new Map([
  ['6747493538319287301', 'whistlegraph'],
  ['7493858866959434757', 'rax.ac'],
]);
export function hostComment({ user, hostId, commentId }) {
  return typeof user === 'string' && hosts.get(hostId) === user &&
    typeof commentId === 'string' && /^\d{12,22}$/.test(commentId);
}

// Host events use their message ID. Guest rows still use label + text.
// The signed camera's 700 ms rate limit bounds this to 172 entries.
export function freshComments() {
  const recent = new Map();
  return (user, text, now) => {
    for (const [key, until] of recent) {
      if (until > now) break;
      recent.delete(key);
    }
    const key = user.toLowerCase() + '\n' + text.normalize('NFKC').toLowerCase();
    if (recent.has(key)) return false;
    recent.set(key, now + 120000);
    if (recent.size > 256) recent.delete(recent.keys().next().value);
    return true;
  };
}
