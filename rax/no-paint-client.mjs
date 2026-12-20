import { oskiePiece } from './pieces/oskie-panel.mjs';
import { painter } from './panel.mjs';
import { paintButtons } from './no-paint-model.mjs';
import { paintScreen, paintPads, canReachPad, paintFrame, between, exhibition } from './no-paint.mjs';

// The cartridge only receives the room's score. Local input belongs to the
// two choices under its square picture, even when the screen has focus.
export function noPaintDisplay({panels,sound,renderer,act}) {
  const size=paintScreen.cols;
  const wall=oskiePiece({
    title:paintScreen.label, face:{...paintScreen,rows:size}, sound, renderer, sharedDisplay:true,
    url:new URL('./oskie/examples/nopaint.oskie',import.meta.url),
  });
  const panel=panels.mount({...paintScreen,piece:{keys:true,act,paint,leave:wall.leave}});
  const picture=painter(size,size,panel.pixels.subarray(0,size*size*4));
  let current, started, sentFrame, submitted=-Infinity, checksum, arrived;
  let aim, pressed, closed, flash, pendingNote;
  function paint(api) {
    const changed=wall.paint(picture);
    if (changed!==false) checksum=undefined;
    const disabled=!current || panel.closed;
    if (aim===panel.aim && pressed===flash && closed===disabled) return changed;
    aim=panel.aim;
    pressed=flash;
    closed=disabled;
    paintButtons(api,aim,pressed,closed);
  }
  function receive(data) {
    const now=performance.now();
    const fresh=current && (data.round!==current.round || data.turn!==current.turn);
    // Only the winning choice sounds. Joining a painting never replays it.
    if (fresh) {
      panel.wake?.(now);
      pendingNote=paintPads.find(p=>p.action===data.action);
    }
    started=now-data.age*1000/60;
    current={round:data.round,turn:data.turn,marks:data.marks,limit:data.limit,
      complete:data.marks.length===data.limit,action:data.action};
    sentFrame=undefined;
  }
  function tick(now,eye,dir,focused=false,disabled=false) {
    if (!current) return;
    // The first key can wake audio and choose on the same frame. Allow the
    // mixer to start during the release, then discard any unheard note.
    if (pendingNote) {
      const mix=sound();
      if (now-started>=between*1000/60) pendingNote=undefined;
      else if (mix.ready && (!mix.protected || mix.limiter)) {
        const keep=pendingNote.action==='paint';
        mix.voice(keep ? 659.25:246.94,keep ? .095:.065,
          {type:'sine',volume:.08,hold:.018,place:focused ? null:pendingNote});
        pendingNote=undefined;
      }
    }
    panel.closed=disabled || (current.complete && now-started<exhibition*1000/60);
    if (panel.cover) return;
    flash=now-started<400 ? current.action : undefined;
    const dx=paintScreen.x-eye.x, dz=paintScreen.z-eye.z;
    // Skip the sandbox altogether while the screen is behind the camera.
    // Coming back seeks directly to this turn's time, even during Spin.
    const hz=focused ? 60 : panel.previewHz;
    if (hz===0 || (!focused && dir && dx*dir.x+dz*dir.z < -1.6)) return;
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
    pendingNote=undefined;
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
      if (stone===paintScreen.id) return 'focus';
      if (panel.cover) return;
      if (current.complete) return now-started<exhibition*1000/60 ? 'done' : 'new';
      if (stone?.startsWith('paint-')) return stone.slice(6);
      if (now-arrived<6500) return 'help';
    },
    input() {
      if (panel.cover || !current || !wall.hasPicture || performance.now()-started<(current.complete ? exhibition:between+5)*1000/60) return;
      return {round:current.round,turn:current.turn};
    },
    stats() {
      if (checksum===undefined) {
        checksum=0;
        for (const v of picture.screen.pixels) checksum=(Math.imul(31,checksum)+v)>>>0;
      }
      return current && {checksum,sleeping:!!panel.cover,settled:wall.settled,retries:wall.failures,aim:panel.aim,round:current.round,turn:current.turn,kept:current.marks.length,
        action:current.action,frame:sentFrame,draws:panel.frame};
    },
  };
}
