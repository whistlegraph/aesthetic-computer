import { oskiePiece } from './pieces/oskie-panel.mjs';
import { paintScreen, paintPads, canReachPad, paintFrame, between, exhibition } from './no-paint.mjs';

// This is a display, not a seat. It never appears in the screen focus list,
// accepts file drops or forwards a player's personal input to the cartridge.
export function noPaintDisplay({panels,sound,renderer}) {
  const wall=oskiePiece({
    title:'No Paint', face:paintScreen, sound, renderer, sharedDisplay:true,
    url:new URL('./oskie/examples/nopaint.oskie',import.meta.url),
  });
  const panel=panels.mount({...paintScreen,piece:{paint:wall.paint,leave:wall.leave}});
  let current, started, sentFrame, submitted=-Infinity, checked, checksum, arrived;
  function receive(data) {
    const now=performance.now();
    const fresh=current && (data.round!==current.round || data.turn!==current.turn);
    const pad=paintPads.find(p=>p.action===data.action);
    if (fresh && pad && data.age<between && sound().ready) {
      sound().voice(pad.action==='paint' ? 659.25:246.94,.12,{volume:.08,place:pad,type:'sine'});
    }
    started=now-data.age*1000/60;
    current={round:data.round,turn:data.turn,marks:data.marks,limit:data.limit,
      complete:data.marks.length===data.limit,action:data.action};
    sentFrame=undefined;
  }
  function tick(now,eye,dir) {
    if (!current) return;
    panel.closed=current.complete && now-started<exhibition*1000/60;
    const dx=paintScreen.x-eye.x, dz=paintScreen.z-eye.z;
    // Skip the sandbox altogether while the screen is behind the camera.
    // Coming back seeks directly to this turn's time, even during Spin.
    const hz=panel.previewHz;
    if (hz===0 || (dir && dx*dir.x+dz*dir.z < -1.6)) return;
    if (sentFrame!==undefined && hz>0 && hz<60 && now-submitted<1000/hz) return;
    const frame=current.complete ? 0 : paintFrame(Math.max(0,Math.floor((now-started)*.06)),current.turn);
    if (frame===sentFrame && (wall.settled || (wall.inFlight && now-submitted<6000))) return;
    if (wall.tick(now,true,false,panel.pen,null,true,{...current,frame})) {
      sentFrame=frame;
      submitted=now;
    }
  }
  function leave() {
    current=null;
    sentFrame=undefined;
    wall.leave();
  }
  return {
    panel,receive,tick,leave,
    offer(player,dir,stone) {
      if (!current || !dir || !paintPads.some(p=>canReachPad(player,p)) ||
          (paintScreen.x-player.x)*dir.x+(paintScreen.z-player.z)*dir.z<1) {
        arrived=undefined;
        return;
      }
      const now=performance.now();
      arrived??=now;
      if (current.complete) return now-started<exhibition*1000/60 ? 'done' : 'new';
      if (stone?.startsWith('paint-')) return stone.slice(6);
      if (now-arrived<6500) return 'help';
    },
    input() {
      if (!current || !wall.hasPicture || performance.now()-started<(current.complete ? exhibition:between+5)*1000/60) return;
      return {round:current.round,turn:current.turn};
    },
    pulse(now) {
      if (current?.action && now-started<400) return {action:current.action,age:now-started};
    },
    stats() {
      if (checked!==panel.frame) {
        checked=panel.frame;
        checksum=0;
        for (const v of panel.pixels) checksum=(Math.imul(31,checksum)+v)>>>0;
      }
      return current && {checksum,settled:wall.settled,retries:wall.failures,aim:panel.aim,round:current.round,turn:current.turn,kept:current.marks.length,
        action:current.action,frame:sentFrame,draws:panel.frame};
    },
  };
}
