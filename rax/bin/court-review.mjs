// Local operator only. Read the original files under RAX_STATE_DIR.
// No replay service, export directory, player lookup or sanction command.
import { constants } from 'node:fs';
import { open, unlink } from 'node:fs/promises';
import { join } from 'node:path';
import { stateHome } from '../env.mjs';
import { trimClips } from '../court-review.mjs';
import { games } from '../fair-play.mjs';

const [command = 'list', id, extra] = process.argv.slice(2);
if (extra || !(command === 'list' && !id || ['show','resolve'].includes(command) && id)) {
  console.error('Use list, show <clip-id> or resolve <clip-id>.');
  process.exitCode = 1;
} else {
  const rows = await trimClips(join(stateHome(),'court-review'));
  const found = rows.find(row => row.id === id);
  if (command === 'list') {
    if (!rows.length) console.log('No reviews pending.');
    for (const row of rows) console.log(new Date(row.at).toISOString(),row.id);
  } else if (!found) {
    console.error('Clip unavailable or expired.');
    process.exitCode = 1;
  } else if (command === 'resolve') {
    await unlink(found.path);
    console.log('Removed review',id);
  } else {
    const file = await open(found.path, constants.O_RDONLY | constants.O_NOFOLLOW);
    try {
      const clip = JSON.parse(await file.readFile('utf8'));
      if (clip.id !== id || !Object.hasOwn(games,clip.game)) throw Error('Invalid court review');
      console.log(games[clip.game], '· rules', clip.rules, '·', clip.result?.status || 'during play');
      console.log('Round',clip.round || id);
      console.log('Seconds   Seat   XYZ (m)   Aim (°)   HP   Steps   RTT ± jitter (ms)');
      for (const frame of clip.frames) {
        const seconds = ((frame.tick-clip.start)/clip.hz).toFixed(2);
        for (const p of frame.players) console.log(seconds,p.seat,p.at.join(','),p.aim.join(','),
          p.hp,p.step,p.rtt,'±',p.jitter);
        if (frame.ball) console.log('  ball',frame.ball.join(','));
        for (const [seat,...at] of frame.rockets || []) console.log('  rocket',seat,at.join(','));
        for (const [tick,type,seat,attacker] of frame.events)
          console.log('  tick',tick,type,'seat',seat,'attacker',attacker);
      }
    } finally { await file.close(); }
  }
}
