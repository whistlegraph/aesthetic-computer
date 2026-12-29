// Server only. A round belongs to the visits that started it. A seat
// number, a display name and even a signed-in socket can all be reused.
import { randomUUID } from 'node:crypto';
import { rejoinKey } from './rejoin.mjs';
import { HZ } from './world.mjs';

export const RULES = 1;
export const games = Object.freeze({
  rocket: 'Rocket Fight', soccer: 'Raxball', saber: 'Raxette',
  obby: 'Obby', flower: 'Flower', 'flying-heads': 'Flying Heads',
});

export function signedPlayer(room, seat) {
  if (seat < 0 || !room.match.seats[seat]) return;
  for (const m of room.sessions.values())
    if (m.seat === seat && m.ready && m.signedIn && !m.trial && m.accountId && m.handle &&
        room.clients.get(m.ws) === seat) return m;
}

// These are all simulation results. A win message or a client tally has
// no route here. Raxball settles at the mouth of the net, before the call.
function outcome(m, game) {
  switch (game) {
    case 'rocket':
    case 'saber':
      if (m.duel.kind === game && m.duel.result) return [m.duel.result.winner];
      break;
    case 'soccer': {
      const p = m.bowlBall.panels;
      if (p.endedAt != null) return p.winner == null ? [] : [p.winner];
      break;
    }
    case 'obby':
      if (m.obby?.summitAt != null) return [m.seats.indexOf(m.obby.winner)];
      break;
    case 'flower':
      if (m.flower?.clearedBy) return m.flower.clearedBy;
      break;
    case 'flying-heads':
      if (m.headsResult) return m.headsResult.result === 'won'
        ? m.seats.flatMap((s, i) => s ? [i] : []) : [];
      break;
  }
  if (m.bowlScheme !== game) return [];
}

export class FairPlay {
  constructor(room, scores, { official = false, review, protect, ledger } = {}) {
    this.room = room;
    this.live = this.last = null;
    this.scores = scores;
    this.official = official;
    this.review = review;
    this.protect = protect;
    this.ledger = ledger; // 📡 game-events.mjs gameLedger: every run's start and end. None given, none kept.
    room.match.onStone = game => this.start(game);
    // A flying lap is a time trial. The route and clock belong to the
    // server. A handover drops the controller and invalidates the lap.
    room.match.onLap=(seat,ticks)=>{
      if (!this.official || this.room.guests || this.room.production || !room.match.rc ||
          room.match.bowlScheme || !room.match.seats[seat]?.player.rcDrive) return;
      const member=signedPlayer(room,seat);
      if (member) this.scores.recordLap(rejoinKey(member),member.handle,ticks);
    };
  }
  pause() {
    if (!this.paused) console.warn('[rax] Court visibility unavailable. Verification paused for this room.');
    this.paused = true;
    this.official = false;
    if (this.live) {
      this.live.eligible = false;
      if (this.review) this.review.clip = null;
    }
  }
  start(game) {
    const m = this.room.match;
    // A lone draw only reserves the stone. The second draw resets both
    // players' health and starts the shared countdown.
    if (this.live || !Object.hasOwn(games, game) ||
        ((game === 'saber' || game === 'rocket') && m.duel.startedAt == null)) return;
    const roster = m.seats.flatMap((visit, seat) => {
      if (!visit || (game === 'soccer' && !m.bowlBall.playing(visit))) return [];
      const member = signedPlayer(this.room, seat);
      return [{ seat, visit, account: member?.accountId, handle: member?.handle }];
    });
    const eligible = this.official && !this.room.guests && roster.length === 2 &&
      roster.every(r => r.account) && roster[0].account !== roster[1].account;
    this.last = null;
    // In the shared bowl a crowd can still play together. Never rank a
    // partial roster or upgrade an ongoing friendly game when someone joins.
    if (this.protect && (!eligible || m.count !== roster.length || this.room.production)) return;
    this.live = { roster, id: randomUUID(), game, eligible, start: m.tick };
    void this.ledger?.play(this.live);
    this.protect?.(true);
    // Commands still on any lane from the approach may steer, but may
    // never fire, strike or kick in the new game.
    m.bowlTurn++;
    for (const {visit} of roster) {
      visit.budget = 0;
      delete visit.autoFire;
      delete visit.player.kickTick;
    }
    if (eligible) this.review?.start(this.live);
  }
  checkRoster() {
    const r = this.live, m = this.room.match;
    if (!r) return;
    if (r.roster.some(({seat, visit, account}) => m.seats[seat] !== visit ||
        (r.game === 'soccer' && m.bowlBall.active && !m.bowlBall.playing(visit)) ||
        signedPlayer(this.room, seat)?.accountId !== account)) {
      this.finish([], 'interrupted');
      m.duel.reset();
      m.bowlBall?.reset();
      m.obby = null;
      m.clearFlower();
      if (m.stageScheme === 'flying-heads') m.resetWaves();
      m.syncBowl();
    }
  }
  step() {
    this.checkRoster();
    const m = this.room.match, r = this.live;
    if (!r) return;
    const winners = outcome(m, r.game);
    if (r.eligible) this.review?.sample(r, m, !!winners);
    if (winners) this.finish(winners);
  }
  finish(winners, reason) {
    const r = this.live, m = this.room.match;
    if (!r) return;
    this.live = null;
    const won = r.roster.filter(p => winners.includes(p.seat));
    const result = { id:r.id, game:r.game, rules:RULES, start:r.start, end:m.tick,
      winners:won.map(p => p.seat), status:reason || (won.length ? 'practice' : 'ended') };
    if (won.length && !reason && r.eligible && won.length === winners.length) {
      const players = won.map(({seat}) => signedPlayer(this.room, seat));
      if (players.every(Boolean) && this.scores.recordWins(result, players.map(member =>
        ({ id:rejoinKey(member), handle:member.handle })))) {
        result.status = 'verified';
        result.verification = 'server-verified';
      }
    }
    if (r.eligible) this.review?.end(r, result);
    void this.ledger?.result(r, result);
    this.last = result;
    this.protect?.(false);
  }
  get status() {
    const r = this.live;
    if (r) return { id:r.id, game:r.game, rules:RULES, start:r.start,
      status:r.eligible ? 'live' : 'practice', review:r.eligible && !!this.review };
    if (this.last && this.room.match.tick - this.last.end < HZ*15)
      return {...this.last, review:this.review?.clip?.id === this.last.id};
    if (this.protect && Object.hasOwn(games, this.room.match.bowlScheme))
      return {rules:RULES, game:this.room.match.bowlScheme, status:'practice'};
    return { rules:RULES, status:'waiting', official:this.official && !this.room.guests,
      review:this.official && !!this.review };
  }
}
