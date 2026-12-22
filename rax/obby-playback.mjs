import { HZ } from './world.mjs';
import { returnLift } from './obby-lift.mjs';
import { addLoad, gripLoad, landingKick, loadSpring, padLoad } from './obby-spring.mjs';
import { stonesFor, obbyButton, heldPads, padStrength, padImpact, padVolume,
  stoneAt, settledStones, riseTick, RISE_MS } from './obby.mjs';

// Inputs predict only our own foot. The room still owns everyone else's
// pressure, the walls, the winner and the end of the climb.
function withFoot(run,seat,{row,n,spring,departed}) {
  const steps=run.steps.filter(([i])=>i!==seat);
  if (row) steps.push(row);
  let springs=spring ? {...run.springs,[n]:spring} : run.springs;
  let lifts=run.lifts;
  // A transfer has no airborne tick. Release the old pad on the same
  // frame as the next attack, unless another rider is still there.
  if (departed && !steps.some(([,k,t])=>k===departed.n && t!=null)) {
    const old=departed.n;
    lifts={...lifts,[old]:departed};
    if (springs?.[old]) springs={...springs,[old]:loadSpring(springs[old],departed.back,HZ)};
  }
  return {...run,steps,springs,lifts,predicted:seat};
}

export class PadPlayback {
  constructor(sfx,rumble) {
    this.sfx=sfx;
    this.rumble=rumble;
    this.clear();
  }
  clear() {
    if (this.run) this.sfx.obbySpeakers.clear();
    this.run=this.pending=null;
    this.tick=-1;
    this.pressed=-Infinity;
    this.next=0;
    this.timed=false;
  }
  press(now,song) {
    this.sfx.obbySpeakers.prepare(song);
    if (!this.sfx.ready || now-this.pressed<300) return;
    this.sfx.obby('press',obbyButton(song));
    this.pressed=now;
  }
  // Called where move() actually puts a foot down or takes it off. Never
  // rerun attacks inside reconcile(), which can replay the same input.
  predict(before,p,seq,tick) {
    const run=this.run;
    if (!run || this.seat<0 || !p.alive || p.life!==this.life) return;
    const n=p.onGround && !p.swimming && !p.skyEntry && p.obbyRide?.[0];
    const prior=run.steps.find(([i])=>i===this.seat);
    if (n && prior?.[1]===n && prior[2]!=null) return;
    if (!n && (!prior || prior[2]==null && !p.onGround)) return;
    let row=null, spring;
    const key=n || prior[1], anchor=run.springs?.[key];
    if (n) {
      const stone=stonesFor(run)[n-1], place=stoneAt(stone,run,tick);
      const strength=padStrength(stone,place,p), impact=padImpact(before);
      const foot=padLoad(stone,place,p);
      // Pulling up moves one rider's weight from their hands to their feet.
      let load=anchor?.slice(1,4);
      if (before.obbyGrip?.n===n && load?.[0]) load=addLoad(load,gripLoad(stone,before.obbyGrip,place.yaw),-1);
      spring=loadSpring(anchor,tick,HZ,addLoad(load,foot),landingKick(foot,impact));
      row=[this.seat,n,tick,strength];
      this.hit(padVolume(run,n)>0,n,place,strength,impact,false);
      this.rumble?.(strength,impact);
    } else {
      if (!p.onGround) {
        row=[this.seat,key,null];
      }
      if (anchor && prior[2]!=null) {
        const stone=stonesFor(run)[key-1];
        let load=anchor[1]>1 ? addLoad(anchor.slice(1,4),padLoad(stone,stoneAt(stone,run,tick),before),-1) : undefined;
        if (p.obbyGrip?.n===key) load=addLoad(load,gripLoad(stone,p.obbyGrip,stoneAt(stone,run,tick).yaw));
        spring=loadSpring(anchor,tick,HZ,load);
      }
    }
    const lift=before.fireLift;
    const departed=lift && lift.n!==n && lift.n===prior?.[1] ? returnLift(lift,tick) : null;
    this.pending={seq,row,n:key,spring,departed};
    this.run=withFoot(run,this.seat,this.pending);
    this.sfx.obbySpeakers.sync(this.run,tick);
  }
  hit(shared,n,place,strength,impact,finish) {
    // Each foot strikes the plate, but two feet share one sung vowel.
    this.sfx.obby(shared ? 'foot' : finish ? 'summit' : 'land',place,n,strength,impact);
  }
  // A small copy on the movement channel may beat the full room snapshot.
  // Accept the newest once, even if the two transports arrive out of order.
  receive(run,{tick,seat,ack,life,rate=1,now=performance.now(),roomTick=tick}) {
    if (!run) { if (this.run) this.clear(); return; }
    if (tick<=this.tick) return;
    this.sfx.obbySpeakers.prepare(run.song);
    const same=this.run?.startedAt===run.startedAt;
    if (!same) {
      const press=now-this.pressed>4000 && tick-run.startedAt<HZ/2;
      this.clear();
      if (press) this.sfx.obby('press',obbyButton(run.song));
    }
    if (seat!==this.seat || this.life!==life) this.pending=null;
    this.seat=seat;
    this.life=life;
    const last=this.run, predicted=this.pending;
    // A stale copy may still show a released foot down, or an unconfirmed
    // landing in midair. Preserve the latest local edge until its input ran.
    if (predicted) {
      if (ack<predicted.seq) run=withFoot(run,seat,predicted);
      else {
        this.pending=null;
        if (predicted.row?.[2]!=null && !padVolume(run,predicted.row[1]) &&
            !run.hits?.some(([who,n])=>who===seat && n===predicted.row[1]))
          this.sfx.obbySpeakers.release(predicted.row[1]);
      }
    }
    this.rise(run,tick,last,rate,roomTick);
    if (last && roomTick-tick<HZ/2) {
      const struck=new Set();
      const play=(who,n,at,strength,impact)=>{
        const finish=who===seat && seat>=0 && run.winner===seat && run.summitAt===at && n===stonesFor(run).length;
        const place=stoneAt(stonesFor(run)[n-1],run,at);
        if (who===seat && predicted && (this.pending || predicted.row?.[1]===n)) {
          struck.add(n);
          if (finish) this.sfx.obby('crown',place,n,strength);
          return;
        }
        const shared=struck.has(n) || last.steps.some(([i,key,t])=>key===n && i!==who && t!=null);
        this.hit(shared,n,place,strength,impact,finish);
        struck.add(n);
      };
      for (const [i,n,level,impact] of run.hits || []) play(i,n,tick,level,impact);
      // Recover a missed edge from a later held state, but never play a
      // late consonant on joining the room or catching up after a stall.
      for (const [n,at] of heldPads(run)) {
        if (struck.has(n) || roomTick-at>=HZ/2) continue;
        const who=run.steps.find(([,key,t])=>key===n && t===at)[0];
        // An unacknowledged foot on another key may have hidden this
        // contact when its own tick arrived. Restore its attack once.
        if (at<=this.tick && !(who===seat && predicted && !this.pending &&
            predicted.n!==n && !padVolume(last,n))) continue;
        if (who===seat && (this.pending || last.steps.some(([i,key,t])=>i===seat && key===n && t===at))) continue;
        play(who,n,at,padVolume(run,n,at),.5);
      }
    }
    this.tick=tick;
    this.run=run;
    this.schedule(now);
    this.sfx.obbySpeakers.sync(run,tick);
  }
  rise(run,tick,last,rate,roomTick) {
    const sfx=this.sfx;
    if (this.next>=stonesFor(run).length) return;
    // Film can set a different date or stop its simulation entirely.
    this.timed=rate===1 && run.riseAt!=null &&
      Math.abs(run.riseAt-sfx.musicClock()-(riseTick(run,0)-roomTick)*1000/HZ)<2000;
    if (!this.timed) {
      const n=settledStones(run,tick);
      if (last && sfx.ready && roomTick-tick<HZ/2 && n>this.next && n>settledStones(last,this.tick))
        sfx.obby('rise',stoneAt(stonesFor(run)[n-1],run,tick),n);
      this.next=Math.max(this.next,n);
    }
  }
  // Keep scheduling between packets. Compensate for the device's output
  // latency and skip missed beats without quantizing a player's attack.
  schedule(now) {
    if (!this.timed || this.next>=stonesFor(this.run).length || !this.sfx.ready) return;
    const {run,sfx}=this, clock=sfx.musicClock();
    const lead=sfx.audio.currentTime-sfx.speakerTime(now);
    while (this.next<stonesFor(run).length) {
      const i=this.next, delay=(run.riseAt+i*RISE_MS-clock)/1000-lead;
      if (delay>.18) break;
      if (delay>=-.025) sfx.obby('rise',stoneAt(stonesFor(run)[i],run,riseTick(run,i)),i+1,1,0,Math.max(0,delay));
      this.next++;
    }
  }
}
