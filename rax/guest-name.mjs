// Home reserves each name across all Rax rooms. Try every two-syllable
// spelling before extending the name by another syllable.
const consonants = 'bcdfghjklmnprstvwxyz';
const vowels = 'aeiou';
const syllables = consonants.length * vowels.length;
const spelling = new RegExp('^(?:[' + consonants + '][' + vowels + ']){2,3}$');
export const isGuestName = name => typeof name === 'string' && spelling.test(name);

export function guestName(owner, used = new Set()) {
  if (typeof owner !== 'string' || !owner) return null;
  let hash = 2166136261;
  for (const ch of owner) hash = Math.imul(hash ^ ch.charCodeAt(0), 16777619) >>> 0;
  for (let length = 2; ; length++) {
    const size = syllables ** length;
    for (let attempt = 0; attempt < size; attempt++) {
      let value = (hash + attempt) % size, name = '';
      for (let i = 0; i < length; i++) {
        const part = value % syllables;
        name += consonants[Math.floor(part / vowels.length)] + vowels[part % vowels.length];
        value = Math.floor(value / syllables);
      }
      if (!used.has(name)) return name;
    }
  }
}
