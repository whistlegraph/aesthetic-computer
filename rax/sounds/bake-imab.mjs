// Rebuild the landing bank offline from @jeffrey's sung Whistlegraph.
// node rax/sounds/bake-imab.mjs [whistlegraph-7335667959647456555.wav]
import { join } from 'node:path';
import { bakeObby } from './bake-obby.mjs';

// The performance includes a pickup ("it's") outside the twenty marks.
// Keep each consonant with its vowel. Times are ms in the source recording,
// followed by a stable vowel or hum in the AesthetiVox rendition.
const parts=[
  ["I'm",541,1740,805], ['a',1756,2733,414], ['but',2850,3474,188],
  ['ter',3474,3678,155], ['fly',3678,4876,288], ['flap',5060,6227,389],
  ['ping',6305,7294,233],
  // Keep the r on "for" so "you" starts on the glide.
  ['for',7410,7998,257], ['you',7998,8341,209],
  // The t releases after the gap. Leave it on "just", before the second "a".
  ['guys',8341,9536,352], ['just',9808,10851,272], ['a',10851,11626,406],
  ['cos',11908,12968,420], ['tume',12968,13915,286], ['I',14346,14967,104],
  ['put',14967,15598,146], ['on',15598,16653,410], ['in',16653,17226,149],
  ['my',17226,18010,207], ['room',18010,18970,318],
];
// Lift both f's and the p above the plate. On "flap" ease back over
// the whole breath so the burst before the l doesn't sound like "clap".
// All times are in ms from the start of each source syllable.
const attacks={
  flap:{breath:139,gain:9,fade:72},
  // (Sung, the p needs no lift: 2.8 made a burst the vowel fell away from.)
  ping:{breath:73,gain:1.3},
  for:{breath:129,gain:4,fade:24},
};
// 🦋 What the take doesn't give a sung pad (2026-12-19, @jeffrey).
// "the 'ter' in but ter loses the 't' part": he says "budder", a flap with no t in it, so "ter" borrows
// the t of "tume" (ms in the source), at its own speed, ahead of the sung vowel.
// "'ping' is a bit unstretched": seven tenths of the take's "ping" is the ng, which is thin on a high
// note. Sing only its first `to` ms, so the vowel fills half the pad's time and the ng closes it.
const borrowed={ter:{from:12928,to:12996,level:.8,lap:14}};
const shortened={ping:{to:450}};
const source=process.argv[2] || join(import.meta.dirname,
  '../../toolchain/whistlegraph/downloads/whistlegraph-7335667959647456555.wav');
bakeObby('imab',source,{parts,attacks,borrowed,shortened});
