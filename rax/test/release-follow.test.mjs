import assert from 'node:assert/strict';
import test from 'node:test';
import { ReleaseFollower, RejoinStatus, releaseLine, releaseLines, releaseSpeech, liveModules, reloadInOutage } from '../release-follow.mjs';
import { releaseNotice } from '../release-notice.mjs';
import { installedRelease, releaseRecord } from '../release-record.mjs';
import { vowelSpan } from '../release-voice.mjs';

test('sing only a sustained vowel, preserving consonants and later syllables', () => {
  const word = new Float32Array(24000);
  const tone = (from, to, hz, level) => {
    for (let i = from; i < to; i++) word[i] = level * Math.sin(i * 2 * Math.PI * hz / 24000);
  };
  assert.equal(vowelSpan(word), null);
  tone(0, 2400, 4500, .4);
  assert.equal(vowelSpan(word), null);
  tone(2400, 6000, 200, .2);
  tone(12000, 18000, 200, .1);
  assert.deepEqual(vowelSpan(word), [2400, 6000]);
  assert.equal(vowelSpan(word.subarray(2400, 4500)), null);
  assert.deepEqual(vowelSpan(word.subarray(2400, 6000)), [240, 2400]);
});

test('the notice gives a short Rax change without ticket IDs or extra sentences', () => {
  assert.equal(releaseLine('Rax 8ded25: a voice now announces updates. Deploy details.'), 'New in Rax. a voice now announces updates.');
  assert.equal(releaseLine('Rax: the water is clearer and ' + 'other details '.repeat(9)), 'New in Rax. the water is clearer.');
  assert.equal(releaseLine('Rax: lift the banks, coping and outer rail into three crests during the return'),
    'New in Rax. lift the banks, coping and outer rail into three crests during the return.');
  for (const message of [null, '', 'Aesel: new version', 'Rax: https://example.com', 'Rax: ' + 'word '.repeat(25)])
    assert.equal(releaseLine(message), '');
});

test('release notes use characters shared by both HUD fonts', () => {
  assert.equal(releaseLine('Rax: say “add a pad to splitscreen”'), 'New in Rax. say "add a pad to splitscreen".');
  assert.equal(releaseLine('Rax: 🎮 player’s café‑blue pad'), "New in Rax. player's cafe-blue pad.");
  assert.equal(releaseLine('Rax: 🎮'), '');
  assert.equal(releaseLine('Rax: hidden\u200btext'), '');
  assert.deepEqual(releaseLines({ changes: ['Rax: “pad”', 'Rax: "pad"'] }), ['New in Rax. "pad".']);
});

test('one spoken sentence says the changes as they were written, with no "Now you can"', () => {
  const say = (...changes) => releaseSpeech({ changes });
  assert.equal(say('Rax 123abc: let players jump off boards', 'Rax: add gold paint', 'Rax: fly'),
    'Let players jump off boards and add gold paint.');
  assert.equal(say('Rax: the banks now rise', 'Rax: skaters lean on the rail'),
    'The banks now rise and skaters lean on the rail.');
  assert.equal(say('Rax: align both names on TV'), 'Align both names on TV.');
  assert.equal(say('Rax: improved TV pairing'), 'Improved TV pairing.');
  assert.equal(say('Rax: Now you can hear what’s new when Rax updates.'), "Hear what's new when Rax updates.");
  assert.equal(say('Rax: show Play here on phones, hide mic hints'), 'Show Play here on phones.');
  assert.equal(say('Rax: ride the rail and hop the bank', 'Rax: flip and skate and jump'),
    'Ride the rail and hop the bank.');
  assert.equal(say('Aesel: unrelated', 'Rax: [shouts] hello', 'Rax: test the jump', 'Rax: https://example.com'), '');
});

test('the announcer recognizes Rax games and the site name while still rejecting links', () => {
  const say = message => releaseSpeech({ message });
  assert.equal(say('Raxball: keep forward motion when the measured room clock shifts'),
    'Keep forward motion when the measured room clock shifts.');
  assert.equal(say('Obby: sing Butterfly Cosplayer from moving speakers at the strength of each landing'),
    'Sing Butterfly Cosplayer from moving speakers at the strength of each landing.');
  assert.equal(say('Rax: prepare Prompt before Escape and use the rax.ac login'),
    'Prepare Prompt before Escape and use the Rax login.');
  for (const message of ['XObby: jump', 'Raxball: visit https://rax.ac', 'Obby: see rax.ac/secret',
    'Rax: try x.rax.ac', 'Rax: use other.com', 'Rax: use rax.ac?from=home']) assert.equal(say(message), '');
});

test('a full deploy of the same revision keeps both spoken changes in either finish order', () => {
  const sha = 'b'.repeat(40), other = 'a'.repeat(40);
  const changes = ['Rax: play Butterfly Cosplayer on twenty stones', "Rax: follow Jeffrey's words as he sings updates"];
  const record = [sha,'2026-12-17','AC',changes[0],...changes].join('\n');
  for (const newer of [true, false]) {
    const release = installedRelease(sha,record,newer);
    assert.deepEqual(release.changes,changes);
    assert.equal(releaseSpeech(release),"Play Butterfly Cosplayer on twenty stones and follow Jeffrey's words as he sings updates.");
  }
  assert.equal(installedRelease(other,record,true).sha,sha);
  assert.deepEqual(installedRelease(other,record,false),{sha:other});
  assert.deepEqual(installedRelease(other,'',true),{sha:other});
});

test('the deployment record adds only public Rax changes since the installed release', () => {
  const a = 'a'.repeat(40), b = 'b'.repeat(40);
  const tip = b + '\n2026-12-16\nAC\nRax 854210: show changes after a reset';
  const git = (command, ...args) => {
    if (command === 'show') return tip;
    if (command === 'merge-base') { assert.deepEqual(args, ['--is-ancestor', a, b]); return ''; }
    assert.equal(command, 'log');
    assert.deepEqual(args.slice(-3), [a + '..' + b, '--', 'rax/']);
    return [
      'Rax 854210: show changes after a reset',
      'Aesel: package an update',
      'Rax da17ff: add nine can colors and metallic spray with sparkling flakes. Deploy details.',
      'Rax: https://example.com',
      'Rax: show changes after a reset',
    ].join('\n');
  };
  const record = releaseRecord(git, a, b);
  assert.equal(record, tip + '\nRax: show changes after a reset\nRax: add nine can colors and metallic spray with sparkling flakes');
  assert.equal(releaseRecord(git, 'local', b), tip);
  assert.equal(releaseRecord((cmd) => { if (cmd === 'show') return tip; throw Error(); }, a, b), tip);
  assert.deepEqual(releaseLines({message: tip.split('\n')[3], changes: record.split('\n').slice(4)}), [
    'New in Rax. show changes after a reset.',
    'New in Rax. add nine can colors and metallic spray with sparkling flakes.',
  ]);
});

const storage = () => {
  const records = new Map();
  return { getItem: k => records.get(k) ?? null, setItem: (k, v) => records.set(k, v), removeItem: k => records.delete(k) };
};

test('only a changed loaded page rings on arrival, once per pane, even with a stale cache', () => {
  const tab = storage(), at = () => 1700000000000;
  const a = new ReleaseFollower('a', tab, at);
  assert.equal(a.updated, false);
  for (const observed of [null, 'a', 'a']) a.observe(observed);
  assert.equal(a.target, null);
  a.observe('b');
  assert.equal(a.take(), true);
  assert.equal(a.take(), false);
  const stale = new ReleaseFollower('a', tab, at);
  assert.equal(stale.updated, false);
  stale.observe('b');
  assert.equal(stale.target, null);
  const fresh = new ReleaseFollower('b', tab, at);
  assert.equal(fresh.updated, true);
  assert.equal(new ReleaseFollower('b', tab, at).updated, false);
});

test('notes wait for the correct build and advance only while visible, once per update', () => {
  const tab = storage(), old = new ReleaseFollower('a', tab);
  old.observe('b');
  old.take();
  const fresh = new ReleaseFollower('b', tab);
  const health = { pageBuild:'b', commit:{ changes:['Rax: new paint','Rax: new rail poses'] } };
  assert.equal(fresh.arrive({ ...health, pageBuild:'c' }), undefined);
  assert.equal(fresh.note(0, true), null);
  assert.equal(fresh.arrive(health), 'New paint and new rail poses.');
  assert.equal(fresh.arrive(health), undefined);
  assert.equal(fresh.note(1, false), null);
  assert.equal(fresh.note(10000, true).text, 'New in Rax. new paint.');
  assert.equal(fresh.note(13000, true).text, 'New in Rax. new paint.');
  assert.equal(fresh.note(13010, false), null);
  assert.equal(fresh.note(30000, true).text, 'New in Rax. new paint.');
  assert.equal(fresh.note(34000, true).text, 'New in Rax. new rail poses.');
  fresh.arrive(health);
  assert.equal(fresh.note(41000, true), null);
  fresh.arrive(health);
  assert.equal(fresh.note(42000, true), null);
  const ordinary = new ReleaseFollower('b', tab);
  assert.equal(ordinary.arrive(health), undefined);
  assert.equal(ordinary.note(0, true), null);
});

test('reload waits for a quiet reset or ten quiet seconds; active play and rollbacks cancel it', () => {
  let now = 100000;
  const r = new ReleaseFollower('a', storage(), () => now);
  r.observe('b');
  const quiet = { active: false, reset: 0 };
  assert.equal(r.canReload(quiet, false), false);
  now += 9999;
  assert.equal(r.canReload(quiet, false), false);
  assert.equal(r.canReload({ active: true, reset: now }, false), false);
  now += 100;
  const reset = { active: false, reset: now };
  assert.equal(r.canReload(reset, true), false);
  assert.equal(r.canReload(reset, false), true);
  r.observe('a');
  assert.equal(r.take(), false);
  r.observe('c');
  assert.equal(r.canReload(quiet, false), false);
  now += 10001;
  assert.equal(r.canReload(quiet, false), true);
});

test('unequal packet delays and monotonic clock origins produce the same UTC audio deadline', async () => {
  const { WorldCues } = await import('../release-follow.mjs');
  const { Connection } = await import('../connection.mjs');
  const epoch = 1800000000000;
  const message = { startAt: epoch - 4000, updateAt: epoch + 1000, stopAt: epoch + 4700 };
  for (const [origin, trip] of [[10000, 16], [120000, 180]]) {
    const clock = new Connection(), cues = new WorldCues();
    const sent = clock.probe(origin);
    clock.reply(sent.at, origin + trip, epoch + trip / 2);
    cues.observe(message);
    cues.observe({ ...message, stopAt: 0 });
    const played = [];
    for (const elapsed of [trip, trip + 5, 4140, 4700, 9000]) {
      const now = origin + elapsed + clock.utcOffset;
      cues.schedule(now, (_, delay) => played.push(now + delay * 1000));
    }
    assert.deepEqual(played, [message.updateAt, message.stopAt]);
    const late = new WorldCues();
    late.observe(message);
    late.schedule(epoch + 10000, () => assert.fail('expired cue replayed'));
  }
});

test('only the observed build can spend a reload deadline, once per document', () => {
  const r = new ReleaseFollower('a', storage());
  r.observe('b');
  r.reloadAt = 12500;
  r.observe('c');
  assert.equal(r.reloadAt, 0);
  assert.equal(r.take('b'), false);
  assert.equal(r.take('c'), true);
  r.observe('d'); // A socket message while navigation is in flight.
  assert.equal(r.take('d'), false);
});

test('repeat releases stay quiet after playback but not if interrupted before playback', () => {
  const tab = storage();
  let time = 10000;
  let page = new ReleaseFollower('a', tab, () => time);
  function update(build, message = 'Rax: the banks now rise') {
    page.observe(build);
    assert.ok(page.take());
    page = new ReleaseFollower(build, tab, () => time);
    return page.arrive({ pageBuild: build, commit: { message } });
  }
  assert.equal(update('b'), 'The banks now rise.');
  assert.equal(update('c'), 'The banks now rise.');
  page.spoken();
  time += 5000;
  assert.equal(update('d'), undefined);
  assert.equal(page.note(0, true), null);
  assert.equal(update('e', 'Rax: skaters lean on the rail'), 'Skaters lean on the rail.');
  time += 130000;
  assert.equal(update('f'), 'The banks now rise.');
});

function livePage(build, water = '1', base = 'base') {
  const modules = Object.fromEntries(liveModules.map(name=>[name,'2'.repeat(20)]));
  modules['lens-water.mjs'] = water.repeat(20);
  return { pageBuild: build, pageLive: { base, modules }, commit: { message:'Rax: the water glows' } };
}

test('a live replacement changes only the edited module and queues the new notes once', async () => {
  const tab = storage(), r = new ReleaseFollower('a', tab);
  r.live = livePage('a').pageLive;
  const next = livePage('b', '4');
  r.observe('b');
  const sets = [];
  assert.ok(await r.replace(next, modules => sets.push(modules), url => url));
  assert.deepEqual(sets, [{ 'lens-water.mjs':'./lens-water.mjs?v=' + '4'.repeat(20) }]);
  assert.equal(r.target, null);
  assert.equal(r.take(), false);
  assert.equal(r.arrive(next), 'The water glows.');
  assert.equal(r.arrive(next), undefined);
  assert.equal(new ReleaseFollower('b', tab).updated, false);
  r.observe('c');
  const again = livePage('c', '5');
  assert.ok(await r.replace(again, () => true, url => url));
  assert.ok(r.arrive(again));
});

test('mixed builds, failed imports and incompatible exports leave a quiet reload available', async () => {
  for (const kind of ['mixed', 'missing', 'invalid', 'failed']) {
    const r = new ReleaseFollower('a', storage());
    r.live = livePage('a').pageLive;
    const next = livePage('b', '4', kind === 'mixed' ? 'other' : 'base');
    if (kind === 'missing') delete next.pageLive.modules['hud-strips.mjs'];
    r.observe('b');
    let imported = 0;
    assert.equal(await r.replace(next, () => false, () => {
      imported++;
      if (kind === 'failed') throw Error('network');
    }), false);
    assert.equal(imported, ['mixed', 'missing'].includes(kind) ? 0 : 1);
    assert.equal(r.build, 'a');
    assert.ok(r.take('b'));
  }
});

test('a later socket build supersedes an in-flight replacement', async () => {
  const r = new ReleaseFollower('a', storage());
  r.live = livePage('a').pageLive;
  r.observe('b');
  let installed = false;
  const pending = r.replace(livePage('b', '4'), () => installed = true, () => ({}));
  r.observe('c');
  assert.equal(await pending, false);
  assert.equal(installed, false);
  assert.equal(r.build, 'a');
  assert.equal(r.target, 'c');
});

test('a pause explains what happens next and a return is announced only after server confirmation',()=>{
  assert.equal(releaseNotice({now:1000}),null);
  const first=releaseNotice({now:1000,stopAt:4400,keeping:true});
  assert.equal(first.text,'Game pauses in 4s · Rejoining automatically');
  assert.equal(releaseNotice({now:3100,stopAt:4400,keeping:true}).spoken,first.spoken);
  assert.match(releaseNotice({now:1100,stopAt:4400}).text,/Rax restarts in 4s/);
  assert.equal(releaseNotice({now:4400,stopAt:4400}).text,'Reconnecting after update');
  assert.equal(releaseNotice({now:5400,joining:true}).text,'Rejoining game');
  assert.equal(releaseNotice({now:5500,resumedUntil:9500}).text,'Game resumed');
  assert.equal(releaseNotice({now:9650,resumedUntil:9500}),null);
});

test('a socket reconnect is distinct from waiting for a roster or recovering a run',()=>{
  const status = new RejoinStatus();
  const text = now => releaseNotice({...status, now})?.text;
  status.welcome({},100);
  assert.equal(text(150),undefined);
  status.restart(false);
  status.welcome({},300);
  assert.equal(text(400),'Reconnected');
  status.restart(true);
  status.welcome({resuming:true,resumeUntil:7300},2000);
  assert.equal(text(2100),'Rejoining game · Up to 6s');
  assert.equal(releaseNotice({...status,now:2200}).spoken,'Rejoining game');
  status.finish(true,2700);
  assert.equal(text(2800),'Game resumed');
  assert.equal(text(6800),undefined);
  status.restart(true);
  status.welcome({},9000);
  assert.equal(text(9200),'Reconnected · Game could not resume');
});

test('an active game cancels a countdown, and stale release windows cannot reload a sleeping screen',()=>{
  const r = new ReleaseFollower('a',storage());
  r.observe('b');
  r.window({active:false,reloadAt:6000},4400,false);
  assert.equal(releaseNotice({...r,now:4450}).text,'Page refresh in 2s');
  assert.equal(r.due(6000,true),false);
  assert.equal(r.due(6000,false),true);
  assert.equal(r.due(7400,false),false);
  r.window({active:true,reloadAt:0},5500,false);
  assert.equal(r.due(6000,false),false);
  assert.match(releaseNotice({...r,now:6000}).text,/Refresh waits/);
  r.window({active:true,reloadAt:0},12000,false);
  assert.equal(releaseNotice({...r,now:12000}),null,'a whole round needs one notice');
  r.window({active:false,reloadAt:13000},12500,true);
  assert.equal(r.due(13500,false),false);
  r.window({active:false,reloadAt:14500},14000,false);
  r.observe('c');
  assert.equal(r.due(14500,false),false);
  assert.equal(releaseNotice({...r,now:14500}),null);
});

test('a page that only looked on takes a release in the outage; a body’s page only when nobody is mid-game', () => {
  // Watch screens and the FF1: nothing a rejoin would keep, whatever is in play and whatever the server says.
  assert.equal(reloadInOutage({ looking: true, playing: true, window: null }), true);
  assert.equal(reloadInOutage({ looking: true, playing: false, window: { active: true } }), true);
  // A body: at once when the room is at a break, by its own picture and the server's word.
  assert.equal(reloadInOutage({ looking: false, playing: false, window: { active: false } }), true);
  // Mid-game it rejoins to take the game up again, and so does a page the server did not answer.
  assert.equal(reloadInOutage({ looking: false, playing: true, window: { active: false } }), false);
  assert.equal(reloadInOutage({ looking: false, playing: false, window: { active: true } }), false);
  assert.equal(reloadInOutage({ looking: false, playing: false, window: null }), false);
});
