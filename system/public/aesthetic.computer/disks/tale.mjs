// Tale, 26.12.29
// A run of one-button games that tells a story: a line of one verse to a
// game, sung as the game opens, and a last line at the tally that turns
// the picture (lib/onebut-tale.mjs). `tale` keeps one picture through the
// run; `tale scenes` gives each game the sky of its own hour.

const games = "8-rise 8-heap 8-trot 8-brace 8-sunset";

export function boot({ jump, params }) {
  const scenes = params.includes("scenes");
  jump(`prompt~merryo:wins:tune-tale ${scenes ? games.replace(/\S+/g, "$&:scenes") : games} 10-tally~!autorun`);
}

export const nohud = true;

export function meta() {
  return { title: "Tale", desc: "One-button games that tell a story, a line of a verse to a game." };
}
