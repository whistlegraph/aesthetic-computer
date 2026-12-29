// 1buts, 26.12.28
// Sets of one-button games, one game after another on one tune. Each game
// ends when it is won or lost and the next starts on the beat; a tally
// closes every set. `1buts` tours the four sets round and round;
// `1buts sea` (or meadow, space, spooky) stays in one set and laps it.
// A second voice ad-libs what to do, @jeffrey's on one set and Pruttivox on
// the next; `1buts sea prutti` (or `jeffrey`) keeps to one of them.

const sets = {
  meadow: "8-ringer 8-brim 8-puff 6-dont 8-peek 8-leap 8-hoop",
  sea: "8-pearl 8-float 8-squirt 8-catch 8-shy",
  space: "8-hover 8-count 8-dodge 8-comet 8-moonwalk",
  spooky: "8-creak 8-knock 8-potion 8-web 8-duck",
};

export function boot({ jump, params }) {
  const names = Object.keys(sets), one = names.includes(params[0]) && params[1] !== "on";
  const set = names.includes(params[0]) ? params[0] : "meadow";
  const tune = set === "meadow" ? "tune" : "tune-" + set;
  // On the tour the tally hands on to the set after: `1buts sea on`.
  const next = names[(names.indexOf(set) + 1) % names.length];
  const voice = params.find((word) => word === "jeffrey" || word === "prutti");
  const games = voice ? sets[set].replace(/\S+/g, `$&:${voice}`) : sets[set];
  const also = voice ? ":" + voice : "";
  // Ten seconds for the tally: the question, a heart a half beat, the count
  // read, then the players' board and time to scan the code.
  jump(one ? `prompt~merryo:wins:${tune} ${games} 10-tally${also}~!autorun`
    : `prompt~merry:wins:${tune} ${games} 10-tally:${next}${also}~!autorun`);
}

export const nohud = true;

export function meta() {
  return { title: "1buts", desc: "Sets of one-button games, one after another, each set on its own tune.", genre: "game" };
}
