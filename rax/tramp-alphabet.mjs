// Broad US English. Keep the spelling and its sound together so the same
// bit lights up on both lines, including qu, the two sounds in fox, and
// vowels with two different readings. The bars separate the coloured part.
const pairs = [
  ['a|nt','æ|nt', 'a|pe','eɪ|p'],
  ['b|at','b|æt', 'b|ee','b|i'],
  ['c|at','k|æt', 'c|ent','s|ɛnt'],
  ['d|ig','d|ɪɡ', 'd|uck','d|ʌk'],
  ['e|gg','ɛ|ɡ', 'ee|l','i|l'],
  ['f|an','f|æn', 'f|in','f|ɪn'],
  ['g|oat','ɡ|oʊt', 'g|em','dʒ|ɛm'],
  ['h|en','h|ɛn', 'h|at','h|æt'],
  ['i|nk','ɪ|ŋk', 'i|ce','aɪ|s'],
  ['j|am','dʒ|æm', 'j|et','dʒ|ɛt'],
  ['k|id','k|ɪd', 'k|ite','k|aɪt'],
  ['l|ip','l|ɪp', 'l|eaf','l|if'],
  ['m|ap','m|æp', 'm|oon','m|un'],
  ['n|et','n|ɛt', 'n|ose','n|oʊz'],
  ['o|x','ɑ|ks', 'oa|k','oʊ|k'],
  ['p|ig','p|ɪɡ', 'p|en','p|ɛn'],
  ['qu|iz','kw|ɪz', 'qu|een','kw|in'],
  ['r|ed','r|ɛd', 'r|ain','r|eɪn'],
  ['s|un','s|ʌn', 's|eal','s|il'],
  ['t|en','t|ɛn', 't|op','t|ɑp'],
  ['u|p','ʌ|p', 'u|nit','ju|nɪt'],
  ['v|an','v|æn', 'v|et','v|ɛt'],
  ['w|et','w|ɛt', 'w|eb','w|ɛb'],
  ['x|-ray','ɛks|reɪ', 'fo|x','fɑ|ks'],
  ['y|es','j|ɛs', 'y|am','j|æm'],
  ['z|ip','z|ɪp', 'z|oo','z|u'],
];
export const ALPHABET = pairs.map(([a, ap, b, bp], i) => {
  const letter = String.fromCharCode(65+i), key = 'abc-'+letter;
  const examples = [[a,ap],[b,bp]].map(([spelling,sounds], side) => {
    const last = letter==='X' && side===1;
    const word = spelling.replace('|',''), phones = sounds.replace('|','');
    return {word, phones, last, letters:spelling.indexOf('|'), sound:sounds.indexOf('|'), key:key+'-'+word};
  });
  return {letter, key, examples};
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
