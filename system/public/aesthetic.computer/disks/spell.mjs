// Spell, 26.12.28
// Word games, tapped. A letter hops out of a word and has to be put back;
// a word's blocks are in the wrong order; a letter too many has to go; one
// spelling in three is right; a word is picked out of a rain of letters.
// One after another on one tune, as the sets of `1buts` go, and a tally
// closes each lap. The words are new every time.

const games = "8-gap 8-jumble 8-extra 8-spelt 8-drizzle";

export function boot({ jump }) {
  jump(`prompt~merryo:wins:tune-spell ${games} 10-tally~!autorun`);
}

export const nohud = true;

export function meta() {
  return { title: "Spell", desc: "Word games, tapped: one after another, on one tune.", genre: "game" };
}
