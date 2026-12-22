// Broad US English. Keep the spelling and its sound together so the same
// bit lights up on both lines, including qu, the two sounds in fox, and
// vowels with two different readings. The bars separate the coloured part.
const pairs = [
  ['a|nt','æ|nt', 'a|pe','eɪ|p'],
  ['b|at','b|æt', 'b|ee','b|i'],
  ['c|at','k|æt', 'c|ent','s|ɛnt'],
  ['d|uck','d|ʌk', 'd|ig','d|ɪɡ'],
  ['ee|l','i|l', 'e|gg','ɛ|ɡ'],
  ['f|ish','f|ɪʃ', 'f|in','f|ɪn'],
  ['g|oat','ɡ|oʊt', 'g|em','dʒ|ɛm'],
  ['h|en','h|ɛn', 'h|at','h|æt'],
  ['i|bis','aɪ|bɪs', 'i|nk','ɪ|ŋk'],
  ['j|ay','dʒ|eɪ', 'j|am','dʒ|æm'],
  ['k|iwi','k|iwi', 'k|ite','k|aɪt'],
  ['l|ion','l|aɪən', 'l|eaf','l|if'],
  ['m|ouse','m|aʊs', 'm|oon','m|un'],
  ['n|ewt','n|ut', 'n|et','n|ɛt'],
  ['o|x','ɑ|ks', 'oa|k','oʊ|k'],
  ['p|ig','p|ɪɡ', 'p|en','p|ɛn'],
  ['qu|iz','kw|ɪz', 'qu|ail','kw|eɪl', 1],
  ['r|at','r|æt', 'r|ain','r|eɪn'],
  ['s|eal','s|il', 's|un','s|ʌn'],
  ['t|iger','t|aɪɡɚ', 't|en','t|ɛn'],
  ['ur|chin','ɝ|tʃɪn', 'u|p','ʌ|p'],
  ['v|iper','v|aɪpɚ', 'v|et','v|ɛt'],
  ['w|olf','w|ʊlf', 'w|eb','w|ɛb'],
  ['x|-ray','ɛks|reɪ', 'fo|x','fɑ|ks', 1],
  ['y|ak','j|æk', 'y|am','j|æm'],
  ['z|ebra','z|ibrə', 'z|oo','z|u'],
];
export const ALPHABET = pairs.map(([a, ap, b, bp, animal = 0], i) => {
  const letter = String.fromCharCode(65+i), key = 'abc-'+letter;
  const examples = [[a,ap],[b,bp]].map(([spelling,sounds], side) => {
    const last = letter==='X' && side===1;
    const word = spelling.replace('|',''), phones = sounds.replace('|','');
    return {word, phones, last, letters:spelling.indexOf('|'), sound:sounds.indexOf('|'), key:key+'-'+word};
  });
  return {letter, key, examples, animal:examples[animal].word};
});

export const letterFor = n => Number.isInteger(n) && n>0 ? ALPHABET[(n-1)%ALPHABET.length] : null;

// One local sound bank, in reading order. A letter can play on its own
// when the bounce isn't long enough for both words.
export const LETTER_SLOT = .75;
export const alphabetLines = new Map();
for (const {key,letter,examples} of ALPHABET) {
  alphabetLines.set(key, {kind:'count', text:letter, slot:alphabetLines.size, heat:1});
  for (const example of examples)
    alphabetLines.set(example.key, {kind:'word', text:example.word, slot:alphabetLines.size, heat:0});
}

let bank;
const clips = new Map();
async function decode() {
  const response = await fetch(new URL('./sounds/tramp-alphabet.mp3',import.meta.url));
  if (!response.ok) throw Error('Trampoline alphabet unavailable');
  const context = new OfflineAudioContext(1,1,24000);
  const audio = await context.decodeAudioData(await response.arrayBuffer());
  return {context, audio};
}
export function loadLetter(key) {
  const line = alphabetLines.get(key);
  if (!line) return null;
  if (clips.has(key)) return clips.get(key);
  const clip = {};
  clips.set(key, clip);
  bank ??= decode().catch(error => { bank=null; throw error; });
  clip.ready = bank.then(({context,audio})=>{
    const stride = Math.round(audio.sampleRate*LETTER_SLOT), start = line.slot*stride;
    const samples = audio.getChannelData(0).subarray(start,start+stride);
    const length = Math.min(stride, samples.findLastIndex(x=>Math.abs(x)>.006) + Math.round(audio.sampleRate*.055));
    clip.buffer = context.createBuffer(1,length,audio.sampleRate);
    clip.buffer.copyToChannel(samples.subarray(0,length),0);
  }).catch(()=>{clip.failed=true; clips.delete(key);});
  return clip;
}
