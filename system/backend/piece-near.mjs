// Which piece or command a mistyped entry meant. Pure: an entry and a list of
// names in, `{ name, sure, typo }` or null out.
// `sure`: go there without asking. Not sure: a guess, for an agent or a
// "did you mean" to settle. `typo`: within the old "did you mean" measure
// (five letters or more, one edit away, two at eight letters).
// Four months of prompt misses were mostly these: laer-klokke, notepad,
// otepat, aklok, laerklokken, "lær klokken", laklok.com, notepta.

// Names asked for so often that a bare beginning of one (laer, melo) or a
// short slip (meldy, camer) is taken as meant. Any other name needs more
// letters, because plain words begin names too: sun → sundo, blue → bluesky,
// square → squaresong, robot → robo.
export const OFTEN = ["laer-klokken", "laklok", "notepat", "melody", "camera"];

const fold = (text) => String(text || "").trim().toLowerCase()
  .replace(/æ/g, "ae").replace(/ø/g, "oe").replace(/å/g, "aa").replace(/\.com$/, "").replace(/\s+/g, " ");
// A hyphen, a space or nothing between the parts of a name all read the same.
const squash = (text) => text.replace(/[-_ ]/g, "");

// Edits between two words; two neighbours swapped count as one.
export function edits(a, b) {
  const d = Array.from({ length: a.length + 1 }, (_, i) => [i, ...Array(b.length).fill(0)]);
  for (let j = 1; j <= b.length; j++) d[0][j] = j;
  for (let i = 1; i <= a.length; i++)
    for (let j = 1; j <= b.length; j++) {
      d[i][j] = Math.min(d[i - 1][j] + 1, d[i][j - 1] + 1, d[i - 1][j - 1] + (a[i - 1] === b[j - 1] ? 0 : 1));
      if (i > 1 && j > 1 && a[i - 1] === b[j - 2] && a[i - 2] === b[j - 1]) d[i][j] = Math.min(d[i][j], d[i - 2][j - 2] + 1);
    }
  return d[a.length][b.length];
}

const shortest = (names) => names.reduce((a, b) => (b.length < a.length ? b : a));
// The one piece a set of names belongs to (notepat, notepat-tv → notepat), or null.
function family(names) {
  const root = shortest(names);
  return names.every((n) => squash(n).startsWith(squash(root))) ? root : null;
}

export function near(entry, names, { often = OFTEN } = {}) {
  const text = fold(entry);
  if (!/^[a-z0-9][a-z0-9' -]*$/.test(text)) return null;
  const spaced = text.includes(" ");
  const e = squash(text), L = e.length;
  if (L < 3 || text.split(" ").length > 3 || (spaced && L < 5)) return null;

  let same = null, best = 3, close = [], starts = [];
  for (const name of new Set(names)) {
    const s = squash(name);
    if (s === e) { same ??= name; continue; }
    if (s.startsWith(e)) starts.push(name);
    if (Math.abs(s.length - L) > 2) continue;
    const d = edits(e, s);
    if (d < best) (best = d), (close = [name]);
    else if (d === best && d < 3) close.push(name);
  }
  if (same) return { name: same, sure: true, typo: true };

  // A beginning counts only for a name asked for often: cat begins catch, and
  // is a cat. It is settled before the edits: laer-klok begins laer-klokken,
  // and is two edits from laklok.
  const liked = starts.filter((n) => often.includes(n));
  if (liked.length && !spaced) {
    const name = family(starts);
    if (often.includes(name)) return { name, sure: true, typo: false };
  }

  let guess = null;
  if (close.length) {
    const name = family(close), s = squash(name || close[0]);
    const dropped = best === 1 && s.slice(1) === e; // otepat, aklok
    const first = s[0] === e[0]; // a rhyme is another word: light, fight
    const typo = L >= 5 && best <= (L >= 8 ? 2 : 1);
    let sure = !!name && e !== s + "s";
    if (dropped) sure &&= L >= 5;
    else if (best === 1) sure &&= first && L >= (often.includes(name) ? 5 : 7);
    else sure &&= first && L >= 8 && often.includes(name); // alphabet is two from alphapoet
    if (spaced) sure &&= L >= 8;
    if (sure) return { name, sure, typo };
    // A guess worth asking about: one edit, two in a long word, or two letters
    // left out after the first three (nopan, nopaint). Shorter words are mostly just words.
    const kin = best === 1 ? close : close.filter((n) => {
      const k = squash(n);
      return k[0] === e[0] && (L >= 8 || (k.length === L + 2 && k.slice(0, 3) === e.slice(0, 3)));
    });
    if (dropped || (L >= 5 && kin.length)) guess = { name: name || kin[0] || close[0], sure: false, typo };
  }
  return spaced ? null : guess || (liked.length ? { name: liked[0], sure: false, typo: false } : null);
}
