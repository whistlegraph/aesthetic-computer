// What Whistlegraph takes from rax: every song's marks (the word, how long it is
// sung, its note and its line), and the butterfly's inks and wings.
import { obbyScore } from '../../../rax/stone-glyphs.mjs';
import { baked as butterfly } from '../imab-tramp/export.mjs';

const round = n => Math.round(n * 1e4) / 1e4;
function song(name, code, sides = []) {
  const score = obbyScore(code);
  return { name, strokes: score.marks.map(([text], i) => ({
    text, midi: score.melody[i], seconds: round(score.durations[i] / 1000), points: score.paths[i].map(p => p.map(round)), side: sides[i] ?? 0,
  })) };
}

export const baked = () => {
  const fly = butterfly();
  return { songs: [song("I'm a Butterfly", undefined, fly.strokes.map(s => s.side)), song('Sad Campfire', 'fire')], inks: fly.inks };
};
