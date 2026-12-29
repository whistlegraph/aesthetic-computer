// 📡 Telemetry of rax's schemes, for the games genre (GAMES.md). Every run a
// judge starts and every way one ends is one row in AC's `game-events` table
// (the site's /api/game-events), beside the plays and results of every other
// game on the roll. Only this server writes a scheme's rows, signed with the
// secret it shares with lith (RAX_BUILDER_TOKEN); without that secret (a
// satellite, a test, a laptop) nothing is written. Nothing waits on it.
import { HZ } from './world.mjs';

const API = 'https://aesthetic.computer/api/game-events';
// A judge's name for a game → its name on the roll (lib/games.mjs).
export const ROLL = Object.freeze({ rocket:'rocket-fight', soccer:'raxball', saber:'raxette', obby:'obby', flower:'flower', 'flying-heads':'flying-heads' });

export function gameLedger({ url = API, token = process.env.RAX_BUILDER_TOKEN, fetch = globalThis.fetch } = {}) {
  const post = (row) => (!token || !row.game ? Promise.resolve(false) : fetch(url, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', authorization: `Bearer ${token}` },
    body: JSON.stringify(row), signal: AbortSignal.timeout(6000),
  }).then(r => r.ok, () => false));
  const who = roster => ({ players: roster.length, handles: roster.map(p => p.handle).filter(Boolean) });
  return {
    // A run began: `live` is the judge's own record of it (fair-play.mjs).
    play: live => post({ game: ROLL[live.game], kind: 'play', ...who(live.roster) }),
    // It ended: `result.status` is verified, practice, ended or interrupted.
    result: (live, result) => post({ game: ROLL[live.game], kind: 'result', how: result.status,
      ms: Math.round((result.end - result.start) / HZ * 1000), ...who(live.roster) }),
  };
}
