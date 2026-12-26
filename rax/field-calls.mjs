// A single recording is fetched on entering a field. Fixed slots let the
// result interrupt an unfinished call without ever queuing another wave.
export const FIELD_SECONDS=2.25;
export const FIELD_CALLS=Object.freeze({
  foundry:'Foundry! First to ten.',
  silt:'Silt! First to ten.',
  foundryTeam:'Foundry. Survive five waves.',
  siltTeam:'Silt. Survive five waves.',
  blackoutTeam:'Blackout. Keep your light on.',
  wave1:'Wave one!',
  wave2:'Wave two. Spitters!',
  wave3:'Wave three. Watch for brutes!',
  wave4:'Wave four!',
  wave5:'Final wave!',
  clear:'Wave clear!',
  won:'All clear. Back to the bowl.',
  lost:'Team down. Back to the bowl.',
  first:'First blood!',
  halfway:'Five to go!',
  point:'Match point!',
  win:'Victory! Back to the bowl.',
  loss:'Defeat. Back to the bowl.',
  over:'Game over. Back to the bowl.',
  left10:'Ten left.',
  left5:'Five left.',
  left4:'Four left.',
  left3:'Three left.',
  left2:'Two left.',
  left1:'Last one!',
});

// Read the current phase on the first audible snapshot (a visit by address
// can be silent until a gesture). Never replay old waves or missed frags.
export class FieldCalls {
  read(name,frame,seat) {
    const run=frame.survival;
    if (run) {
      if (run.phase==='ready' && !run.until) return;
      const key=run.wave+'-'+run.phase;
      const left=run.foes?.length ?? 0, before=this.left;
      this.left=left;
      // Say how many are left as the wave thins out. Two that fall together
      // are one call.
      if (key===this.last) return run.phase==='fight' && left<before && FIELD_CALLS['left'+left] ? 'left'+left : undefined;
      this.last=key;
      if (run.phase==='ready') return name+'Team';
      if (run.phase==='fight') return 'wave'+run.wave;
      return run.phase==='break' ? 'clear' : run.phase;
    }
    if (frame.phase==='finished') {
      if (this.last==='finished') return;
      this.last='finished';
      return seat<0 ? 'over' : seat===frame.winner ? 'win' : 'loss';
    }
    const before=this.high;
    this.high=Math.max(before ?? 0,...frame.players.map(p=>p?.score || 0));
    if (before==null) return name;
    if (this.high===before) return;
    if (before<9 && this.high>=9) return 'point';
    if (before<5 && this.high>=5) return 'halfway';
    if (before===0) return 'first';
  }
}
