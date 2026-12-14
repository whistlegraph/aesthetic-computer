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
