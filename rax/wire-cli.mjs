#!/usr/bin/env node
// 📡 Read how the pages' lanes brought the room lately (wire.mjs, GET /wire).
//   node rax/wire-cli.mjs [minutes=15]        a line a page, and the server's late clocks
//   node rax/wire-cli.mjs --rows [minutes]    every five-second row as well
//   node rax/wire-cli.mjs --json [minutes]    what the server said, as JSON
// RAX_WIRE_URL points it elsewhere (default https://aesthetic.computer/rax/wire).
import { stallCause, stallCauses } from './wire.mjs';
const args = process.argv.slice(2);
const minutes = Number(args.find((a) => /^\d+$/.test(a))) || 15;
const base = process.env.RAX_WIRE_URL || 'https://aesthetic.computer/rax/wire';
const res = await fetch(`${base}?minutes=${minutes}${args.includes('--rows') || args.includes('--json') ? '' : '&rows=0'}`, { headers: { 'cache-control': 'no-store' } });
if (!res.ok) { console.error(`rax wire: ${res.status} from ${base}`); process.exit(1); }
const data = await res.json();
if (args.includes('--json')) { console.log(JSON.stringify(data, null, 2)); process.exit(0); }

const time = (at) => new Date(at).toLocaleTimeString([], { hour: '2-digit', minute: '2-digit', second: '2-digit' });
const pad = (v, n) => String(v ?? '–').padStart(n);
function showRelays(label, relays) {
  for (const [host, r] of Object.entries(relays || {})) {
    const pct = r.beatPct == null ? '–' : r.beatPct + '%';
    console.log(`${label.padEnd(7)} ${host.padEnd(11)} ${pad(r.received, 8)} ${pad(r.sampled, 7)} ${pad(r.first, 6)} ${pad(r.beats + '/' + r.paired, 14)} ${pad(pct, 8)} ${pad(r.meanLeadMs, 8)} ${pad(r.maxLeadMs, 8)}`);
  }
}
console.log(`📡 rax wire, the last ${data.minutes} min · ${data.pages.length} page(s) · ${data.lanes} datagram lane(s) open now`);
if (Object.keys(data.relays || {}).length) {
  console.log('\npage    relay       received sampled  first     wins/pairs        %  mean ms   max ms');
  showRelays('all', data.relays);
  for (const page of data.pages) showRelays(page.session, page.relays);
  console.log('first = fastest overall · wins = faster than the ordered socket · lead on wins only');
}
console.log('');
console.log('page    kind   route  after     agent  seen   snap/s  late95  lateMax  wire  here   srv   all  long/s  lane       udp1st  lead  stale  fix/min  fixMax  bodyBuf  dropped   held  rtt   udp   net   own   verdict');
for (const p of data.pages)
  console.log(`${p.session.padEnd(7)} ${(p.kind || '?').padEnd(6)} ${(p.route || '–').padEnd(6)} ${(p.after || '–').padEnd(9)} ${(p.agent || '?').padEnd(6)} ${pad(p.seconds + 's', 5)}  ${pad(p.snapshotsPerSecond, 6)}  ${pad(p.late95 + 'ms', 6)}  ${pad(p.lateMax + 'ms', 7)}  ${pad(p.lateWire, 4)}  ${pad(p.lateOwn, 4)}  ${pad(p.lateServer, 4)}  ${pad(p.lateShared, 4)}  ${pad(p.longFramesPerSecond, 6)}  ${p.lane.padEnd(9)}  ${pad(p.udpFirst === null ? null : p.udpFirst + '%', 6)}  ${pad(p.udpLead === null ? null : p.udpLead + 'ms', 4)}  ${pad(p.udpStale, 5)}  ${pad(p.fixesPerMinute, 7)}  ${pad(p.fixMaxCm + 'cm', 6)}  ${pad(p.bodyDelayMax + 'ms', 7)}  ${pad(p.srvDropped, 7)}  ${pad(p.srvHeld, 5)}  ${pad(p.rtt + 'ms', 5)} ${pad(p.rttUdp == null ? null : p.rttUdp + 'ms', 5)} ${pad(p.srvRtt == null ? null : p.srvRtt + 'ms', 5)} ${pad(p.rttOwn == null ? null : p.rttOwn + 'ms', 5)} ${p.verdict}${p.engine ? ` (${p.engine})` : ''}`);
const ballPages = data.pages.filter(p => p.ballFrames);
if (ballPages.length) {
  console.log('\nRaxball  frames   skips  holds  jumpMax  gapMax  ageMax  udp/new   old   previews  confirms  rejects  echoMax');
  for (const p of ballPages)
    console.log(`${p.session.padEnd(7)} ${pad(p.ballFrames, 7)} ${pad(p.ballSkips, 6)} ${pad(p.ballHolds, 6)} ${pad(p.ballJumpCm+'cm', 8)} ${pad(p.ballGapMs+'ms', 7)} ${pad(p.ballAgeMs+'ms', 7)} ${pad(p.ballFast+'/'+p.ballPackets, 8)} ${pad(p.ballOld, 5)} ${pad(p.ballPreviews, 10)} ${pad(p.ballConfirms, 9)} ${pad(p.ballRejects, 8)} ${pad(p.ballEchoMs+'ms', 8)}`);
}
console.log('');
console.log(data.loop.length ? `🧊 the server's own clock came late ${data.loop.length}× (worst ${Math.max(...data.loop.map((r) => r.gap))} ms): ${data.loop.slice(-6).map((r) => `${time(r.at)} ${r.gap}ms ${stallCause(r)}`).join(', ')}`
  : '🧊 the server\'s own clock kept time (no tick over 100 ms late).');
if (data.loop.length) console.log(`   made of: ${Object.entries(stallCauses(data.loop)).map(([cause, n]) => `${cause} ×${n}`).join(', ')}`);
console.log(`
late95/lateMax  how far behind the server's 60 Hz grid snapshots landed (95th, worst)
wire / here     late snapshots the wire held up / that came with a long frame on the page
route           primary game socket (direct or edge)
after           how the previous connection ended (restart, release, reload, dropped, closed, timed-out, rerouted)
srv / all       of the wire's, those the server's own late clock explains / those every other page had too
udp1st / lead   others' ticks the datagram lane brought before the socket, and by how much
fix/min fixMax  how often and how far the server's word moved the page's own body
bodyBuf         how far behind their newest word others were drawn (the most)
dropped         datagrams the server held back for the lane's budget
held            snapshots the server kept off a backed-up socket, sending the newest once it cleared
rtt / udp       the round trip on the socket, and on the datagram lane when it is open (the room clock is set by the quicker)
net / own       the server's own ping to the page, which the browser answers off its drawing thread, and what is left of
                rtt: the time the page's own frames add. A high rtt with a low net is a slow device, not a far one`);
if (args.includes('--rows'))
  for (const r of data.rows) {
    const ball = r.ballFrames ? ` · ball ${r.ballJumpCm}cm gap ${r.ballGapMs}ms age ${r.ballAgeMs}ms skips ${r.ballSkips} holds ${r.ballHolds} echo ${r.ballEchoMs}ms` : '';
    console.log(`${time(r.at)} ${r.session} ws ${pad(r.ws, 3)} late ${pad(r.late50, 3)}/${pad(r.late95, 3)}/${pad(r.lateMax, 4)}ms wire ${pad(r.wire, 2)} here ${pad(r.own, 2)} long ${pad(r.long, 3)} · udp ${r.udp ? 'on ' : 'off'} up ${pad(r.up, 4)} bodies ${pad(r.bodiesIn, 4)} 1st ${pad(r.first, 3)}/${pad((r.first || 0) + (r.wsFirst || 0), 3)} fix ${pad(r.fixes, 3)} max ${pad(r.fixMaxCm, 3)}cm · packed ${pad(r.packedIn, 4)} repairs ${pad(r.repairs, 3)} backup ↑${pad(r.backupSent, 3)} ↓${pad(r.backupReceived, 3)} · srv sent ${pad(r.srvSent, 4)} dropped ${pad(r.srvDropped, 3)}${ball}`);
    for (const [host, t] of Object.entries(r.relays || {}))
      console.log(`  ${host} received ${t.received} sampled ${t.sampled} first ${t.first} beat direct ${t.beats}/${t.paired} mean ${t.beats ? (t.leadMs / t.beats).toFixed(2) + 'ms' : '–'}`);
  }
