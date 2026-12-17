import assert from 'node:assert/strict';
import { setImmediate as flush } from 'node:timers/promises';
import test from 'node:test';
import { createKidLispScreen } from '../../system/public/aesthetic.computer/lib/kidlisp-screen.mjs';
import { createPanel } from '../panel.mjs';
import { POOL_PANEL } from '../bowl-walk.mjs';
import { poolPiece } from '../pieces/pool-panel.mjs';
import { radioAnalyzer, radioScores } from '../radio-visualizer.mjs';

const meter = () => ({
  context:{sampleRate:48000}, fftSize:2048, frequencyBinCount:1024,
  getByteFrequencyData(bins) { bins.fill(0); bins.fill(255,0,11); },
});
const scope = (l,r=l) => ({samples:[Float32Array.of(l,-l),Float32Array.of(r,-r)],
  channels:[new Int8Array(96),new Int8Array(96)]});

test('the Lab globals use raw stereo samples, band energy and a short kick with a cooldown', () => {
  const read = radioAnalyzer(meter());
  for (let i=0; i<10; i++) assert.equal(read(null,i*50).amp,0);
  const hit = read(scope(.125,.5),500);
  assert.deepEqual(hit,{amp:.46875,leftAmp:.1875,rightAmp:.75,beat:1,kick:1,
    bass:1,mid:1/76,treble:0,highMid:0,presence:0});
  assert.equal(read(scope(.3),550).beat,0);
  assert.equal(read(scope(.3),600).beat,1);
  assert.equal(read(scope(2),700).amp,1);
  assert.ok(Object.values(read(null,800)).every(n=>n===0), 'silence clears every input');
});

test('the published $2rv draws amp at the receiver level, isolated from a second screen', async () => {
  // @jeffrey, 2026-02-28. https://aesthetic.computer/api/store-kidlisp?code=2rv
  const source = 'c0, ink c3, box 0 0 4 (* amp h)\nscroll 1';
  const make = () => createKidLispScreen(source, {width:64,height:64,logical:64});
  const a = await make(), b = await make(), read = radioAnalyzer(meter());
  function height(screen) {
    const pixels = screen.step();
    let green = 0;
    for (let y=0; y<64; y++) if (pixels[(64*y+2)*4+1]) green++;
    return green;
  }
  a.sim(read(scope(.125),0));
  b.sim(read(scope(.5),50));
  assert.equal(height(a),12);
  assert.equal(height(b),48);
  a.sim(read(null,100));
  assert.equal(height(a),0);
});

test('each station score produces different pixels at the same frame for a different signal', async () => {
  for (const [station,source] of Object.entries(radioScores)) {
    const render = async amp => {
      const screen = await createKidLispScreen(source,{width:96,height:96,logical:96});
      const read = radioAnalyzer(meter());
      for (let i=0; i<3; i++) {
        screen.sim(read(scope(amp,amp*.75),i*50));
        screen.step();
      }
      return new Uint32Array(screen.pixels.buffer);
    };
    const a = await render(.035), b = await render(.28);
    assert(a.every(c=>(c>>>24)===255),station);
    assert(a.filter((c,i)=>c!==b[i]).length > 45,station);
    assert(new Set(b).size >= 3,station);
  }
});

test('KPBJ fills the width with stereo history during the fade', async () => {
  const screen = await createKidLispScreen(radioScores.kpbj,{width:96,height:96,logical:96});
  const read = radioAnalyzer(meter());
  for (let i=0;i<15;i++) {
    screen.sim(read(scope(.08,.28),i*50));
    screen.step();
  }
  for (let x=0;x<96;x++) {
    const sample = (y,color)=>screen.pixels[(96*y+x)*4+color];
    assert(sample(32,0)>sample(32,1),'right channel above the center');
    assert(sample(54,1)>sample(54,0),'left channel below the center');
  }
  screen.sim(read(scope(.08,0),750));
  screen.step();
  const row=screen.pixels.subarray(96*32*4,96*33*4);
  assert.equal(row.filter((v,i)=>i%4===0 && v<128).length,2,'new samples settle to two pixels each');
});

const buttons = {station:[86,68],clock:[150,194],radio:[74,194],viz:[166,164],minus:[46,164],plus:[127,164]};
function listener(load) {
  const signals = [], tunes = [];
  const stations = Object.keys(radioScores).map(id=>({id,label:id}));
  let now=0;
  const room={station:stations[0], meter:meter(), wave:scope(.125,.25), lastInput:undefined};
  const piece=poolPiece({
    clock:()=>0, now:()=>now, current:()=>room.station, stations:()=>stations,
    lastInput:()=>room.lastInput,
    status:()=>'on', tune:id=>tunes.push(id),
    signal:()=>({radioWave:room.wave,radioMeter:room.meter}),
    loadVisualizer:load || (async source=>{
      signals.push(source);
      return {width:1,height:1,pixels:Uint8ClampedArray.of(212,68,142,255),sim(){},step(){}};
    }),
  });
  const panel = createPanel({...POOL_PANEL,piece});
  function step(time=now) { now=time; panel.step(); }
  function tap(key, end=key) {
    panel.act('touch',...buttons[key]);
    panel.act('lift',...buttons[end]);
    step();
  }
  step();
  return {panel,piece,room,step,tap,signals,tunes,stations};
}

test('a stationary pointer permits a gradual fade, moving or tapping wakes without tuning', async () => {
  const {panel,piece,step,tap,signals,tunes}=listener();
  const [x,y] = buttons.station;
  const point = (drift=0)=>panel.act('move',x+drift,y-drift);
  point();
  step(7900);
  point(1);
  assert.equal(signals.length,0);
  step(8000);
  await flush();
  step(8100);
  const start=panel.pixels.slice(0,4);
  const target=[212,68,142,255];
  assert.equal(piece.surface,'visualizer');
  point();
  step(8600);
  const halfway=Uint8ClampedArray.from(target,(v,i)=>(v+start[i])/2);
  assert.deepEqual(panel.pixels.slice(0,4),halfway);
  step(9100);
  assert.deepEqual([...panel.pixels.slice(0,4)],target);
  tap('station');
  assert.equal(piece.surface,'radio');
  assert.deepEqual(tunes,[]);
  tap('station');
  assert.deepEqual(tunes,[null]);
  step(18000);
  await flush();
  step(18100);
  assert.equal(piece.surface,'visualizer');
  point(1);
  step(18200);
  assert.equal(piece.surface,'visualizer');
  point(2);
  step();
  assert.equal(piece.surface,'radio');
});

test('passive camera drift across the dial does not keep it awake', async () => {
  const {room,panel,piece,step}=listener();
  room.lastInput=0;
  panel.act('move',...buttons.station);
  step(7700);
  panel.act('move',...buttons.plus);
  step(8000);
  await flush();
  step(8100);
  panel.act('move',...buttons.viz);
  step(8300);
  assert.equal(piece.surface,'visualizer');
  room.lastInput=8300;
  panel.act('move',...buttons.station);
  step(8350);
  panel.act('move',...buttons.minus);
  step(8400);
  assert.equal(piece.surface,'radio');
});

test('the score survives a gap between MP3 chunks and retires on sustained silence', async () => {
  const {room,piece,signals,step}=listener();
  step(8000);
  await flush();
  step(8100);
  room.wave=null;
  step(8650);
  assert.equal(piece.surface,'visualizer');
  room.wave=scope(.15);
  step(9000);
  assert.equal(signals.length,1);
  room.wave=null;
  step(12000);
  assert.equal(piece.surface,'radio');
  room.wave=scope(.3);
  step(12100);
  await flush();
  step(12200);
  assert.equal(piece.surface,'visualizer');
  room.station=null;
  step(12300);
  assert.equal(piece.surface,'radio');
});

test('a late program cannot replace a newer station or cover a different tab', async () => {
  const pending=[];
  const {room,piece,step,stations,tap}=listener(()=>new Promise(resolve=>pending.push(resolve)));
  const painted=[];
  const program=id=>({width:1,height:1,pixels:Uint8ClampedArray.of(1,2,3,255),sim(){},step(){painted.push(id);}});
  step(8000);
  room.station=stations[1];
  step(8100);
  step(16100);
  pending[1](program('kpbj'));
  pending[0](program('ac'));
  await flush();
  step(16200);
  assert.deepEqual(painted,['kpbj']);
  tap('clock'); // wake
  tap('clock');
  assert.equal(piece.surface,'clock');
  tap('radio');
  step(25000);
  tap('clock');
  pending[2](program('stale'));
  await flush();
  step(35000);
  assert.equal(piece.surface,'clock');
  assert.deepEqual(painted,['kpbj']);
});

test('the toggle is local, respects cancelled presses, and previews when re-enabled', async () => {
  const a=listener(), b=listener();
  a.tap('viz','plus');
  a.tap('viz');
  a.step(10000);
  b.step(10000);
  assert.equal(a.signals.length,0);
  assert.equal(b.signals.length,1);
  assert.equal(a.piece.volume,1);
  assert.deepEqual(a.tunes,[]);
  a.tap('viz');
  await flush();
  a.step(10100);
  assert.equal(a.piece.surface,'visualizer');
  a.tap('minus');
  assert.equal(a.piece.volume,1,'first press only wakes');
  a.tap('minus');
  assert.equal(a.piece.volume,.9);
  a.tap('plus');
  assert.equal(a.piece.volume,1);
});

test('a load or frame error leaves tuning usable without retrying every frame', async t => {
  t.mock.method(console,'warn',()=>{});
  for (const stage of ['load','frame']) {
    let attempts=0;
    const {piece,tunes,step,tap}=listener(async()=>{
      attempts++;
      if (stage === 'load') throw Error('offline');
      return {sim(){},step(){throw Error('bad frame');}};
    });
    step(8000);
    await flush();
    step(8200);
    step(12000);
    assert.equal(piece.surface,'radio');
    assert.equal(attempts,1);
    tap('station');
    assert.deepEqual(tunes,[null]);
  }
});

test('mute, tuning, stopped receivers, other tabs and held presses keep the controls available', async () => {
  const {room,signals,piece,tap,panel,step,stations} = listener();
  room.meter=null;
  step(10000);
  room.meter=meter();
  room.wave=null;
  step(20000);
  step(30000);
  assert.equal(signals.length,0);
  room.wave=scope(.2);
  tap('clock');
  step(40000);
  assert.equal(piece.surface,'clock');
  tap('radio');
  for (let i=0;i<10;i++) tap('minus');
  assert.equal(piece.volume,0);
  step(50000);
  tap('plus');
  panel.act('touch',...buttons.station);
  step(60000);
  panel.act('lift',-1,-1);
  step(60100);
  assert.equal(signals.length,0);
  for (const station of stations) {
    room.station=station;
    room.meter=meter();
    const start=70000+signals.length*10000;
    step(start);
    step(start+8000);
    await flush();
    step(start+8100);
    assert.equal(piece.surface,'visualizer');
    assert.equal(signals.at(-1),radioScores[station.id]);
    room.meter=null;
    step(start+8200);
    assert.equal(piece.surface,'radio');
  }
});
