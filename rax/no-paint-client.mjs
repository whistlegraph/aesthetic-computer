import { oskiePiece } from './pieces/oskie-panel.mjs';
import { painter } from './panel.mjs';
import { paintButtons } from './no-paint-model.mjs';
import { paintSounds } from './no-paint-sound.mjs';
import { paintScreen, paintPads, paintPadAt, canReachPad, paintFrame, paintOrder, between, exhibition } from './no-paint.mjs';

// Each kept mark adds a grace note a step higher: two octaves of a pentatonic scale over 37 marks.
const CLIMB=[0,2,4,7,9,12,14,16,19,21,24];
export const climbNote=kept=>659.25*2**(CLIMB[Math.min(CLIMB.length-1,Math.floor(kept*CLIMB.length/37))]/12);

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
  const sounds=paintSounds();
  let current, started, sentFrame, submitted=-Infinity, checksum, arrived;
  let flash, pendingNote, pendingBrush, shown, lively=-Infinity, heard;
  // The hand follows the pointer over a choice. Keys, a stick and a jumper's feet rest it beside the word.
  function handAt(action) {
    const pad=paintPads.find(p=>p.action===action), at=panel.hand;
    if (!pad) return;
    return at && paintPadAt(at.x,at.y)===pad ? at : {x:pad.box.x+pad.box.w-13,y:pad.box.y+13};
  }
  function paint(api) {
    const changed=wall.paint(picture);
    if (changed!==false) checksum=undefined;
    const now=performance.now(), disabled=!current || panel.closed, aim=panel.aim;
    const since=current ? now-started : Infinity, total=exhibition*1000/60;
    const celebrate=!!current?.complete && since<total;
    const at=!disabled && handAt(aim);
    // Redraw the strip twelve times a second, and only while something on it moves.
    const moving=now<lively && !panel.cover && (at || since<700 || celebrate);
    const key=[aim,flash,disabled,celebrate,current?.marks.length,current?.complete,
      moving ? Math.floor(now/83) : -1, at && Math.round(at.x)+','+Math.round(at.y)].join();
    if (key===shown) return changed;
    shown=key;
    paintButtons(api,aim,flash,disabled,current && now<lively ? {now,since,total,celebrate,hand:at,
      action:current.action,kept:current.marks.length,complete:current.complete,number:current.round+1} : undefined);
  }
  function receive(data) {
    const now=performance.now();
    const fresh=current && (data.round!==current.round || data.turn!==current.turn);
    // Only the winning choice sounds. Joining a painting never replays it.
    if (fresh) {
      sounds.stop();
      panel.wake?.(now);
      const pad=paintPads.find(p=>p.action===data.action);
      pendingNote=pad && {pad,kept:data.marks.length,
        kind:data.round!==current.round ? 'new' : data.marks.length===data.limit ? 'done' : data.action};
      pendingBrush=pad && data.marks.length<data.limit && paintOrder[data.turn%paintOrder.length];
    }
    started=now-data.age*1000/60;
    current={round:data.round,turn:data.turn,marks:data.marks,base:data.base,limit:data.limit,
      complete:data.marks.length===data.limit,action:data.action};
    sentFrame=undefined;
  }
  function tick(now,eye,dir,focused=false,disabled=false) {
    if (!current) return;
    const age=now-started, release=between*1000/60;
    const mix=sound(), ready=mix.ready && (!mix.protected || mix.limiter);
    const dx=paintScreen.x-eye.x, dz=paintScreen.z-eye.z;
    const reading=focused && !disabled && !panel.cover;
    if (reading || (!panel.cover && dx*dx+dz*dz<49))
      sounds.warm(mix,now,reading && pendingBrush);
    if (!reading) {
      sounds.stop();
      pendingBrush=undefined;
    }
    // The first key can wake audio and choose on the same frame. Allow the
    // mixer to start during the release, then discard any unheard note.
    if (pendingNote) {
      if (age>=release || disabled) pendingNote=undefined;
      else if (ready && (age>=80 || !sounds.loading(pendingNote.pad.action))) {
        const {pad,kind,kept}=pendingNote, keep=pad.action==='paint', place=focused ? null:pad;
        const recorded=sounds.choice(mix,pad.action,place);
        if (!recorded) {
          // Keep the two-note answer for missing media or unsupported WebM.
          mix.voice(keep ? 659.25:246.94,keep ? .095:.065,{type:'sine',volume:.08,hold:.018,place});
          if (kind==='no') mix.voice(196,.11,{type:'sine',volume:.07,hold:.03,at:.09,place});
        }
        if (kind==='paint') mix.voice(climbNote(kept),.16,{type:'triangle',volume:recorded ? .018:.045,at:recorded ? .15:.07,place});
        else if (kind==='done') {
          // The last mark rings the whole scale up and holds a chord.
          const wall=focused ? null:paintScreen;
          [523.25,659.25,783.99,1046.5,1318.51].forEach((hz,i)=>
            mix.voice(hz,.34,{type:'triangle',volume:.05,at:.08+i*.085,place:wall}));
          for (const hz of [523.25,783.99,1046.5,1567.98])
            mix.voice(hz,1.1,{type:'sine',volume:.03,at:.52,place:wall});
        } else if (kind==='new') mix.voice(1174.66,.5,{type:'sine',volume:.04,slide:.25,at:.05,place:focused ? null:paintScreen});
        pendingNote=undefined;
      }
    }
    // A new mark speaks only to people already looking at the glass.
    if (pendingBrush && age>=release) {
      if (age>=release+150 || (ready && sounds.brush(mix,pendingBrush))) pendingBrush=undefined;
    }
    // A tick as the local pointer, stick or keys settle on a choice. Nobody else hears it.
    if (panel.aim!==heard) {
      heard=panel.aim;
      if (heard && !panel.closed && ready && !sounds.hover(mix))
        mix.voice(heard==='paint' ? 1318.51:987.77,.03,{type:'triangle',volume:.018});
    }
    panel.closed=disabled || (current.complete && now-started<exhibition*1000/60);
    if (panel.cover) return;
    flash=now-started<400 ? current.action : undefined;
    // Skip the sandbox altogether while the screen is behind the camera.
    // Coming back seeks directly to this turn's time, even during Spin.
    const hz=focused ? 60 : panel.previewHz;
    if (hz===0 || (!focused && dir && dx*dir.x+dz*dir.z < -1.6)) return;
    lively=now+400;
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
    pendingNote=pendingBrush=heard=undefined;
    sounds.stop();
    sentFrame=undefined;
    lively=-Infinity;
    wall.leave();
  }
  return {
    panel,receive,tick,leave,quiet:sounds.stop,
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
