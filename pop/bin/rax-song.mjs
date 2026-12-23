// Rax awareness. Sing the subject and the action as two bars of one tune.
// Record the fixed vocabulary once. New public handles need just one short take.
// rax-voice --bank [--takes-only]   rax-voice --name cheese   rax-voice --guest-names
import { createHash } from 'node:crypto';
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const root = join(process.env.SLAB_HOME || join(homedir(), '.local/share/slab'), 'sounds/rax');
const cache = join(root, 'takes');
const out = join(root, 'song-v1');
const syllables = text => text.split(/[ /]+/);
const line = (key, lyric, tune) => ({ key, lyric, tune });
const slug = text => text.toLowerCase().replaceAll(' ', '-');
const phrase = (words, tune, lyric = words) => line(slug(words.replaceAll('/', '')), lyric.toLowerCase(), tune);
// Rax reserves names made of two or three open syllables (rax/guest-name.mjs).
// Use two notes per spelling so any name can be sung without a paid take.
const vowels = {a:'ah', e:'eh', i:'ee', o:'oh', u:'oo'};
export const guestNotes = [...'bcdfghjklmnprstvwxyz'].flatMap(c =>
  Object.entries(vowels).flatMap(([v, sound]) => ['first','last'].map(position => ({
    key: 'guest-' + position + '-' + c + v,
    sample: ({c:'ch', x:'sh'}[c] || c) + sound,
    tune: position === 'first' ? 'pickup' : 'name',
  }))));
const schemes = [
  ['Raxball', 'racks/ball'], ['the Whistlegraph obby', 'the whis/tle/graph ob/by'],
  ['Freaky Flowers', 'frea/ky flow/ers'], ['Rocket Fight', 'rock/et fight'],
  ['Flying Heads', 'fly/ing heads'], ['drone training', 'drone train/ing'],
  ['Tower Trampoline', 'tow/er tram/po/line'],
];
const items = ['a pair of wings', 'but/ter/fly wings', 'head/phones', 'a wrist drone',
  'a pool noo/dle', 'a spray can', 'chalk', 'a bell', 'a rock/et launch/er',
  'a pis/tol', 'a sub/ma/chine gun', 'a shot/gun', 'a rail/gun', 'a smoke gre/nade',
  'a gre/nade', 'a flash gre/nade', 'an ob/ject'];

export const score = [
  [
    line('player', 'a play/er', 'name'), line('enter', 'en/tered racks', 'rise'),
    line('walk', 'is walk/ing a/round', 'walk'), line('exit', 'left racks', 'fall'),
    phrase('died', 'fall'), phrase('drowned', 'fall'), phrase('fell to their death', 'fall'),
    phrase('was killed by', 'link'), phrase('bopped', 'link'), phrase('bopped a drone', 'bounce'),
  ],
  [phrase('returned to Raxbowl', 'bounce', 're/turned to racks/bowl'),
    ...['the jun/gle', 'fun/gus/head', 'the gib shop', 'foun/dry', 'silt', 'black/out',
      'foun/dry zom/bies', 'silt zom/bies'].map(room => phrase('tel/e/port/ed to ' + room, 'rise'))],
  ...['started','joined'].map(verb => schemes.map(([game, lyric]) =>
    phrase(verb + ' ' + game, verb === 'started' ? 'rise' : 'bounce',
      (verb === 'started' ? 'start/ed ' : 'joined ') + lyric))),
  [phrase('drew a saber for Raxette', 'rise', 'drew a sa/ber for racks/ette'),
    phrase('joined the Raxette duel', 'bounce', 'joined the racks/ette du/el'),
    phrase('scored a goal in Raxball', 'win', 'scored a goal in racks/ball'),
    phrase('reached the top of the ob/by', 'win'), phrase('de/feat/ed the flow/er', 'win'),
    phrase('beat the boss', 'win')],
  [phrase('put on roll/er skates', 'walk'), phrase('got on a skate/board', 'walk'),
    phrase('got on a skim/board', 'walk'), phrase('got on a mon/o/wheel', 'walk'),
    phrase('got on a bike', 'walk'), phrase('start/ed draw/ing with chalk', 'rise'),
    phrase('start/ed spray paint/ing', 'rise'), phrase('came back from the jun/gle', 'bounce'),
    phrase('o/pened the jun/gle door', 'rise')],
  ...[['picked up','lift'], ['dropped','drop'], ['threw','throw']].flatMap(([verb,tune]) =>
    [items.slice(0,9), items.slice(9)].map(group => group.map(item => phrase(verb + ' ' + item, tune)))),
];
// 🆕 Lines another singer calls for, recorded with the bank. `score` alone is
// the menu bar's vocabulary (slab/menubar-swift/tests/rax-presence.sh holds
// the two equal). An AC handle was made: the fishery feeder sings it after
// the name (toolchain/analytics/ac-fishery-wallpaper.mjs).
export const beside = [[phrase('made a new han/dle', 'win')]];

export function handle(name) {
  if (!/^[a-z0-9]+(?:-[a-z0-9]+)*$/.test(name) || name.length > 64) throw Error('Invalid Rax handle');
  return line('name-' + name, name.replaceAll('-', ' '), 'name');
}

export function plan(group) {
  const text = group.map(l => l.lyric.replaceAll('/', '') + '.').join(' ');
  const parts = group.flatMap(l => syllables(l.lyric));
  const take = createHash('sha256').update(JSON.stringify(['jeffrey-pvc', 'eleven_v4', text, parts])).digest('hex');
  return { take, text, parts, lines: group };
}

function render(args, input) {
  execFileSync(join(here, '../.venv/bin/python'), ['-W','ignore',join(here,'rax-sing.py'),out,...args],
    { input, stdio:['pipe','inherit','inherit'], timeout:120000, env:{...process.env, OPENBLAS_NUM_THREADS:'1'} });
}

function guestNames() {
  const missing = guestNotes.filter(note => !existsSync(join(out, note.key + '.wav')));
  if (!missing.length) return;
  const vault = process.env.AC_VAULT || join(here, '../../aesthetic-computer-vault');
  render(['--guest-names', join(vault,'voice/jeffrey-phonemes/syllables')], JSON.stringify(missing));
}

function sing(group, prepare) {
  if (!prepare && group.every(l => existsSync(join(out, l.key + '.wav')))) return;
  const { take, text, parts, lines } = plan(group);
  const path = join(cache, take);
  if (!existsSync(path + '.json') || !existsSync(path + '.mp3')) {
    const temp = mkdtempSync(join(cache, '.take-'));
    try {
      const stem = join(temp, 'voice');
      execFileSync(process.execPath, [join(here, 'whistlegraph-take.mjs'), stem, text, ...parts],
        { stdio:['ignore','ignore','inherit'], timeout:90000, env:{...process.env, ELEVENLABS_ACCOUNT:'ac'} });
      for (const ext of ['mp3','json']) renameSync(stem + '.' + ext, path + '.' + ext);
    } finally { rmSync(temp, {recursive:true, force:true}); }
  }
  writeFileSync(path + '.score', JSON.stringify(lines));
  if (!prepare) render([path]);
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [mode, ...args] = process.argv.slice(2);
  if (!['--bank','--guest-names','--name'].includes(mode)) throw Error('Expected --bank, --guest-names or --name handle');
  for (const dir of [cache,out]) mkdirSync(dir, {recursive:true, mode:0o700});
  const prepare = args.includes('--takes-only');
  if (mode === '--guest-names' || (mode === '--bank' && !prepare)) guestNames();
  if (mode === '--name') sing([handle(args[0] || '')], prepare);
  if (mode === '--bank') for (const group of [...score, ...beside]) sing(group, prepare);
}
