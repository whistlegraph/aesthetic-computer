// games, 26.12.28
// The roll of AC games, and what a game calls when a playing of it ends.
// A game is a genre of piece; `GAMES.md` at the repo root is its decree.
//
// One line a game. `name` is its key in every table. `at` is the prompt line
// that starts it (the name, when left out). `in` names the game that holds
// it. `ends` says how a playing of it closes:
//   "win"    won or lost; the player reports it (`result`, below)
//   "score"  a run with a number; `ladder` names where the best runs rank
//   "match"  players against each other, or a server that judges
// A game with no `ends` holds other games: a set, a world, a console.
// A game played somewhere else names its address there with `out`, and has
// no piece here. Its runs are kept where it is played (`judge`).

const one = (set, names) => names.split(" ").map((name) => ({ name, in: set, ends: "win", buttons: 1 }));
const tapped = (set, names) => names.split(" ").map((name) => ({ name, in: set, ends: "win" }));
const nom = (names) => names.split(" ").map((name) => ({ name, in: "nom", ends: "score", ladder: "nom-scores" }));
const roblox = (rows) => rows.map(([name, place, ends, says]) =>
  ({ name, out: `https://www.roblox.com/games/${place}`, in: "roblox", ends, judge: "roblox", says }));
const rax = (names) => names.split(" ").map((name) => ({ name, at: `rax ${name}`, in: "rax", ends: "match", judge: "rax" }));

export const games = [
  { name: "1buts", says: "Sets of one-button games, one after another on one tune." },
  { name: "meadow", at: "1buts meadow", in: "1buts", says: "The bun's meadow." },
  ...one("meadow", "ringer brim puff dont peek leap hoop"),
  { name: "sea", at: "1buts sea", in: "1buts", says: "Ink the octopus, under the sea." },
  ...one("sea", "pearl float squirt catch shy"),
  { name: "space", at: "1buts space", in: "1buts", says: "Bolt the robot, on the moon." },
  ...one("space", "hover count dodge comet moonwalk"),
  { name: "spooky", at: "1buts spooky", in: "1buts", says: "Wisp the ghost, at home." },
  ...one("spooky", "creak knock potion web duck"),

  { name: "taprax", says: "One-button games in depth: rax's renderer, a film camera and its lens." },
  ...one("taprax", "focus stack tunnel aim align"),
  { name: "railrax", says: "A ride on a rail through a shooting gallery: one button, and a toy gun in each room." },
  ...one("railrax", "cans zap bloom wheel blast"),
  { name: "spell", says: "Word games, tapped: fill the gap, put the letters in order, find the one spelled right." },
  ...tapped("spell", "gap jumble extra spelt drizzle"),
  { name: "tale", says: "One-button games that tell a story: a line of a verse to a game, and the picture it leaves." },
  ...one("tale", "rise heap trot brace sunset"),

  { name: "patriarchassassin", ends: "win", says: "Creep up the hall while the patriarch looks away." },
  { name: "flower-eater", ends: "score", buttons: 1, says: "One button, one minute. Eat flowers and paint the sky." },
  { name: "purrfait", ends: "score", ladder: "nom-scores", buttons: 1, says: "Stack flying ice cream kittens on a sundae." },
  { name: "1but", ends: "score", buttons: 1, says: "Tap to jump. Dodge the walls." },
  { name: "kokazo", ends: "score", ladder: "nom-scores", says: "Run under falling food and catch it." },
  { name: "numrank", ends: "score", ladder: "nom-scores", says: "A 60-second mental math sprint." },
  { name: "scawy-snake", ends: "score", says: "A snake that eats colors and grows accordingly." },
  { name: "brick-breaker", ends: "score", says: "A brick breakup game." },
  { name: "staka", ends: "score", says: "Stack colors with your hand." },
  { name: "tremory", ends: "score", says: "A memory trainer in time." },
  { name: "run&gun", ends: "score", says: "Run and shoot things." },
  { name: "words", ends: "score", says: "A word muncher." },

  { name: "nom", at: "numbnom", says: "Eat the squares that fit the rule." },
  ...nom("numbnom engnom mexinom dannom rusnom catnom notenom artnom"),

  { name: "squash", ends: "match", says: "A round-based platformer for two. Stomp your opponent." },
  { name: "1v1", ends: "match", says: "A first-person duel." },
  { name: "fight", ends: "match", says: "Six attacks, throws, dashes and blocks." },
  { name: "dumduel", ends: "match", says: "A top-down stick figure shootout." },
  { name: "sno", ends: "match", says: "A snowball game." },

  { name: "oskie", says: "Published .oskie games, each at its own address." },
  { name: "oskiewar", in: "oskie", ends: "match", judge: "oskiewar", says: "war.oskie: named matches with replays." },

  { name: "rax", says: "The world under the prompt. Its schemes are games." },
  ...rax("raxball rocket-fight raxette obby sad-campfire flower flying-heads"),

  { name: "roblox", out: "https://www.roblox.com/users/1366409382/profile", says: "Trampoline games on Roblox, by whistlegraph." },
  ...roblox([
    ["math-trampoline", "119018667427905", "score", "Solve the sum in the air and land on its answer."],
    ["math-jump", "118233766891684", "win", "Two platforms, one right answer, up a tower."],
    ["times-tower", "139514635112858", "score", "Twelve floors of trampolines, one times table each."],
    ["butterfly-song", "105238290663362", "win", "Bounce up a spiral that sings and draws a butterfly."],
  ]),
];

const roll = new Map(games.map((game) => [game.name, game]));
export const named = (name) => roll.get(name);
export const at = (game) => game.at || game.name;
export const title = (game) => game.title || game.name.replace(/-/g, " ");
// How deep a game sits: 0 on the roll's own floor, 1 inside a set or world…
export const depth = (game) => (game.in && roll.has(game.in) ? 1 + depth(roll.get(game.in)) : 0);
// The games whose results the player reports, and `/api/game-results` keeps.
export const reported = (name) => roll.get(name)?.ends === "win" && !roll.get(name).out;
// Those of them a game holds, however deep: a set's five, or all of `1buts`.
const under = (game, name) => !!game && (game.in === name || under(roll.get(game.in), name));
export const held = (name) => games.filter((game) => reported(game.name) && under(game, name)).map((game) => game.name);
// 🏆 The board of a game that holds games: how many players it has, and who
// has won the most in it. Null when it cannot be read.
export const board = (of) => fetch(`/api/game-results?of=${encodeURIComponent(of)}`)
  .then((got) => (got.ok ? got.json() : {})).then((data) => data.board || null).catch(() => null);

// 🟢🔴 A result has one look in every game: a win flashes green, a loss red.
// `result` marks the moment; a game with no record to keep calls `mark`
// itself. `glow` paints it over the scene: a wash that fades, inside a rim.
export const green = [70, 220, 120], red = [236, 68, 82];
// The mark is kept on the worker itself, so every copy of this module a
// piece and its libraries may have loaded reads the same one.
const kept = (globalThis.acGame ||= { last: null }); // last: { won, at } in wall clock ms.
const flash = (won) => (kept.last = { won: !!won, at: Date.now() });
export const mark = (won) => {
  flash(won);
  const game = roll.get(kept.playing?.name); // A run with no record to keep still closes its play.
  if (game?.ends && !reported(game.name) && !game.judge) tell({ game: game.name, kind: "result", won: !!won, ...close(game.name) });
};
export function glow({ ink, screen }) {
  const { last } = kept, age = last ? (Date.now() - last.at) / 1000 : 9;
  if (age > 1.4) return;
  const { width: W, height: H } = screen, c = last.won ? green : red;
  const wash = Math.max(0, 1 - age / 0.5), rim = Math.max(0, 1 - age / 1.4), t = Math.max(3, Math.round(Math.min(W, H) / 28));
  if (wash) ink(...c, 170 * wash).box(0, 0, W, H);
  ink(...c, 255 * rim).box(0, 0, W, t).box(0, H - t, W, t).box(0, t, t, H - 2 * t).box(W - t, t, t, H - 2 * t);
}

// 📡 Telemetry. Every play and every result of a game on the roll is one row
// in `game-events` (`/api/game-events`), so one week reads against another.
// A game does nothing for it: the system calls `play` when a game's piece
// loads, a set calls it for each game it holds, and `result` and `mark` close
// the play they follow. `LIST` is the piece that lists the roll; it is
// counted with the games, so the way in to them is too.
export const LIST = "games";
export const counted = (name) => roll.has(name) || name === LIST;
async function tell(row) {
  if (typeof fetch !== "function") return;
  try {
    const { who } = kept, token = who?.handle?.() ? await who.authorize?.().catch(() => null) : null;
    const headers = { "Content-Type": "application/json", ...(token ? { Authorization: `Bearer ${token}` } : {}) };
    await fetch("/api/game-events", { method: "POST", headers, body: JSON.stringify(row), keepalive: true });
  } catch { /* A row that does not reach the table is not worth a player's frame. */ }
}
// 🚪 A door to a game was taken: the prompt's button, a row of `games`. The
// play that follows within the minute says which.
export const door = (name, from) => (kept.door = { name, from, at: Date.now() });
// ▶️ One start of `name`. `$` lends its `authorize` and `handle`, so a row
// joins the player's account when they have one. Twice within three seconds
// is once: a set's game loaded at its own address is started by both callers.
export function play($, name) {
  const now = Date.now(), { door: came, playing } = kept;
  if ($?.authorize) kept.who = { authorize: $.authorize, handle: $.handle };
  if (!counted(name) || (playing?.name === name && !playing.over && now - playing.at < 3000)) return;
  kept.playing = { name, at: now };
  kept.door = null;
  const from = came?.name === name && now - came.at < 60000 ? came.from : null;
  tell({ game: name, kind: "play", ...(from ? { from } : {}) });
}
// A result closes its play, and says how long the run took. A second result
// with no play between is a run started again inside the piece: its play is
// counted here, with no length known.
function close(name) {
  const { playing } = kept;
  if (playing?.name !== name || playing.over) {
    kept.playing = { name, at: Date.now(), over: true };
    tell({ game: name, kind: "play", again: true });
    return {};
  }
  playing.over = true;
  return { ms: Date.now() - playing.at };
}

const KEY = "games:record"; // On the device: { name: { won, lost } }.

// The player's own record on this device. Resolves to {} when there is none.
export async function record(store) {
  if (!store) return {};
  if (!store[KEY]) store[KEY] = (await store.retrieve?.(KEY)?.catch?.(() => null)) || {};
  return store[KEY];
}

// 🏁 A playing of `name` has ended, won or lost. It is counted on the device,
// and sent to the table everyone shares: under the player's @handle when
// they have one, and in the game's totals either way.
export async function result({ store, authorize, handle } = {}, name, won) {
  flash(won);
  if (!reported(name)) return;
  if (authorize) kept.who = { authorize, handle };
  const run = close(name);
  const mine = await record(store), row = (mine[name] ||= { won: 0, lost: 0 });
  row[won ? "won" : "lost"] += 1;
  store?.persist?.(KEY);
  console.log(`🏁 ${name} ${won ? "won" : "lost"}: ${row.won}-${row.lost} on this device`);
  if (typeof fetch !== "function") return;
  try {
    const token = handle?.() ? await authorize?.().catch(() => null) : null;
    const headers = { "Content-Type": "application/json", ...(token ? { Authorization: `Bearer ${token}` } : {}) };
    await fetch("/api/game-results", { method: "POST", headers, body: JSON.stringify({ game: name, won: !!won, ...run }) });
  } catch { /* A result that does not reach the table stays on the device. */ }
}
