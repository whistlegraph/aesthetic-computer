import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { perform, readWhistlegraph, resample } from '../../aesel/media/whistlegraph/format.mjs';

// Use the public Origin bowl, as in bowl-ball.test.mjs.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { STAGE, STAGE_HALF, CFG, HZ, MAX_PLAYERS, seatColor, SCHEME_CELEBRATION, roofBoxes, move, eyeHeightOf, overLedge } = await import('../world.mjs');
const { Match } = await import('../match.mjs');
const { FIRE_BUTTON, OBBY_BUTTON, STONES, stonesFor, MELODY, POOL_SPIKES, spikeHit, Obby, buttonDepth, stoneRise, stoneFoldAt, settledStones,
  WING_POP_TICKS, speakerDepth, obbyWater, spikeRise,
  obbyWalls, atObby, obbyStep, stoneAt, stoneBox, fireRiderAt, fireRole, nextFirePad, heldPads, visitedPads, padHz, padStrength, padVolume, obbyResetSeconds } = await import('../obby.mjs');
const { SERVE } = await import('../bowl-soccer.mjs');
const { bowlLevel, FIRE_NORTH, seaPoint, voyage } = await import('../bowl-ship.mjs');
const { WINGS } = await import('../wings.mjs');
const { IMAB, L8LY, obbyScore, padGlyph, butterfly, butterflyFrame, engrave, penStroke, strokeDuration } = await import('../stone-glyphs.mjs');
const { smallGlyphs, smallWidth } = await import('../paint.mjs');
const { Sfx, obbyTones, fallDepth } = await import('../sfx.mjs');
const { GRIP, gripPose, carryGrip } = await import('../obby-grip.mjs');
const { edgePoint, insideOutline, padContact, padPoint, padRide, padTop } = await import('../obby-shapes.mjs');
const { obbyStones, padStrokes } = await import('../obby-stones.mjs');
const { stonePlane } = await import('../stone-plug.mjs');
const { flagstones } = await import('../flagstones.mjs');
const { bankGlass } = await import('../glass.mjs');
const { bowlHeight, BOWL_COURT } = await import('../skate-bowl.mjs');
const { heldControlHints, obbyHint } = await import('../hud.mjs');
const { obbyObjective, schemeDisplay } = await import('../scheme-line.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const dry = Date.UTC(2026,11,13);
const start = {x:10*Math.sin(OBBY_BUTTON.bearing),z:10*Math.cos(OBBY_BUTTON.bearing),y:CFG.eyeHeight,onGround:true};
function origin() {
  const match = new Match();
  match.half = STAGE_HALF;
  match.now = () => dry;
  match.setWalls(roofBoxes(STAGE_HALF,STAGE));
  match.setStageScheme('practice');
  const seat = match.join(), visitor = match.seats[seat];
  Object.assign(visitor.player,start);
  return {match,seat,visitor};
}

test('the serve, butterfly and campfire stones fit their own holes in the same bank', () => {
  const sockets = [SERVE,OBBY_BUTTON,FIRE_BUTTON];
  const edges = [], before = bankGlass(), after = bankGlass();
  flagstones(STAGE_HALF, (x,z)=>bowlHeight(x,z,STAGE_HALF), {court:BOWL_COURT,
    socket:SERVE,bankFace:before.face});
  flagstones(STAGE_HALF, (x,z)=>bowlHeight(x,z,STAGE_HALF), {court:BOWL_COURT,
    bankFace:after.face,
    socket:sockets.map((p,i)=>({...p,capture:(_,edge)=>{ edges[i]=edge; }}))});
  for (const [i,p] of sockets.entries()) {
    assert.deepEqual(edges[i],p.edge);
    assert.ok(p.edge.length>=6);
  }
  assert.deepEqual(after.mesh(),before.mesh());
  assert.ok(OBBY_BUTTON.x<0);
  assert.ok(OBBY_BUTTON.z>BOWL_COURT);
});

test('only a visitor at the north wall can start a shared climb', () => {
  const {match,seat,visitor} = origin();
  assert.ok(!match.snapshot().obby);
  assert.equal(match.pressObby(-1),false);
  for (const change of [{z:4},{y:9},{alive:false},{skyEntry:true},{frozen:true},{seaTicks:30}]) {
    const player = visitor.player;
    visitor.player = {...player,...change};
    assert.equal(match.pressObby(seat),false);
    visitor.player = player;
  }
  assert.ok(atObby(visitor.player));
  assert.equal(match.pressObby(seat),true);
  const run = match.obby;
  const second = match.join();
  Object.assign(match.seats[second].player,start);
  assert.equal(match.pressObby(second),false);
  assert.equal(match.obby,run);
  assert.deepEqual(match.snapshot().obby.steps,[]);
  match.setStageScheme('flying-heads');
  assert.ok(!match.obby);
  assert.equal(match.pressObby(seat),false);
  match.setStageScheme('practice');
  match.setWalls([]);
  assert.equal(match.pressObby(seat),false);
});

test('visible landings and predicted platforms agree throughout ascent and retreat', () => {
  const start = 71, run = new Obby(start), base = [{slab:true}];
  assert.equal(buttonDepth(run,start),0);
  assert.equal(buttonDepth(run,start+10),1);
  assert.equal(buttonDepth(run,run.until),0);
  let max = 0;
  for (let t=start-1; t<=run.until+1; t++) {
    const n = settledStones(run,t);
    const visible = STONES.filter((_,i)=>stoneRise(run,t,i)===1).length;
    assert.equal(n,visible);
    const walls = obbyWalls(base,run,t);
    assert.equal(walls.length,n+1);
    assert.equal(walls,obbyWalls(base,run,t));
    if (n) {
      const box = walls.at(-1), {x,y,z} = stoneAt(STONES[n-1],run,t);
      assert.equal(box.obby,n);
      assert.ok(Math.abs(x-(box.xMin+box.xMax)/2)<1e-8);
      assert.ok(Math.abs(z-(box.zMin+box.zMax)/2)<1e-8);
      assert.equal(y,box.yMax);
    } else assert.equal(walls,base);
    max = Math.max(max,n);
  }
  assert.equal(max,STONES.length);
  assert.equal(base.length,1);
});

test('the switch sinks into the bank, each stone rises, and the crystal clears the summit', () => {
  const render = obbyStones(), wire = new Obby(0).snapshot([]);
  const frame = (tick,still=false) => {
    const draws = [];
    render((mesh,...pose)=>draws.push({mesh,pose}),wire,tick,still);
    return draws;
  };
  assert.equal(frame(0).length,1);
  const rising = frame(20);
  assert.equal(rising.length,3);
  const [x,y,z] = rising[0].pose;
  assert.ok(x*OBBY_BUTTON.x+z*OBBY_BUTTON.z>0 && y<0);
  assert.ok(rising[1].pose[1]<0,'teeth rise from the pool');
  assert.ok(rising[2].pose[1] < STONES[0].y);
  assert.equal(frame(20,true).length,1);
  const settled = frame(400,true);
  assert.equal(settled.length,STONES.length+3);
  for (const [i,stone] of STONES.entries()) {
    const {x,y,z} = stoneAt(stone,wire,400);
    assert.deepEqual(settled[i+2].pose,[x,y,z]);
    assert.ok(settled[i+2].mesh.every(Number.isFinite));
  }
  wire.summitAt=401;
  wire.steps=[[0,STONES.length,401]];
  assert.ok(frame(402).length>settled.length);
  const lit = frame(402,true);
  assert.equal(lit.length,STONES.length+5);
  assert.ok(frame(413).find(d=>d.mesh===settled[1].mesh).pose[1]<0,'spikes sink immediately on a win');
  assert.equal(frame(425).some(d=>d.mesh===settled[1].mesh),false);
  assert.deepEqual(lit.at(-1).pose.slice(0,3),lit.at(-2).pose);
  assert.notEqual(lit.at(-1).mesh,settled.at(-1).mesh);
  assert.equal(frame(401+2*HZ,true).at(-1).mesh,lit.at(-1).mesh);
  wire.steps=[];
  assert.equal(frame(401+2*HZ,true).at(-1).mesh,settled.at(-2).mesh,'no second crystal');
});

test('the wall remembers actual landings across a fall, seat change and restart, until a fresh climb',()=>{
  const run=new Obby(0), a={}, b={};
  const land=(s,n,tick)=>{
    const {x,y,z}=stoneAt(STONES[n-1],run,tick);
    assert.ok(run.contact(s,{x,y:y+CFG.eyeHeight,z,alive:true,onGround:true},tick));
  };
  land(a,1,400);
  const first=run.snapshot([a,b]);
  land(b,4,401);
  run.contact(b,{alive:true,onGround:false,obbyGrip:{n:5}},401);
  const jump=run.snapshot([a,b]);
  assert.equal(first.visited,1,'earlier frames never acquire later strokes');
  assert.deepEqual(first.scores,[[0,1]]);
  assert.deepEqual(jump.scores,[[0,1],[1,8]],'a grip does not award the next pad');
  assert.equal(jump.visited,9,'skipped steps and handholds stay empty');
  assert.deepEqual([...heldPads(jump).keys()],[1]);
  land(b,2,420);
  run.contact(a,{alive:false},421);
  run.contact(b,{alive:true,swimming:true},421);
  const fallen=run.snapshot([a,b]);
  assert.deepEqual(fallen.steps,[]);
  assert.deepEqual(fallen.scores,[[0,1],[1,10]]);
  land(b,4,430);
  assert.deepEqual(run.snapshot([a,b]).scores,fallen.scores,'repeating a landing scores once');
  const visitors=[{},{}];
  assert.deepEqual(Obby.restore(fallen,visitors).snapshot(visitors).scores,fallen.scores);
  assert.deepEqual(Obby.restore({...jump,scores:undefined},visitors).snapshot(visitors).scores,jump.scores);
  const empty=run.snapshot([{},{}]);
  assert.equal(empty.scores,undefined,'a new occupant does not inherit a score');
  assert.deepEqual(empty.steps,[]);
  assert.equal(empty.visited,11);
  assert.equal(Obby.restore(empty,[]).snapshot([]).visited,11);
  assert.equal(Obby.restore({...jump,visited:undefined},[]).visited,9,'older checkpoints keep known steps');
  assert.equal(visitedPads(new Obby(500).snapshot([a,b])),0);
  assert.equal(new Obby(500).snapshot([a,b]).scores,undefined);
});

test('only held strokes and pads light on the wall, with a face for every foot',()=>{
  const render=obbyStones(), run=new Obby(0).snapshot([]);
  let strokes;
  function wall(tick,still=false) {
    const layers=[];
    const frames=render(mesh=>layers.push(mesh),run,tick,still);
    strokes=layers.slice(1,1+[...frames.values()].filter(f=>f.phase).length);
    return layers[0];
  }
  const empty=wall(0);
  assert.equal(wall(400,true),empty,'no clock-driven demonstration');
  assert.ok(!inkCounts(empty).has(0x8e7a87),'no future marks');
  const last=MAX_PLAYERS-1;
  for (const [i,stone] of STONES.entries()) {
    run.steps=[[last,stone.n,399],[0,stone.n,400],[2,stone.n,null]];
    const lit=wall(400), ink=inkCounts(lit);
    assert.equal(strokes.length,0,'a landing starts with an empty stroke');
    assert.equal(ink.get(0xcffff6),2*stone.outline.length,'only one lit platform');
    assert.equal(ink.get(seatColor(last)),6);
    assert.equal(ink.get(seatColor(0)),6);
    assert.ok(!ink.has(seatColor(2)));
    run.steps=[[0,stone.n,410],[last,stone.n,403]];
    assert.equal(wall(420,true),lit,'a different packet or motion setting needs no rebuild');
    assert.equal(strokes.length,1);
    assert.equal(inkCounts(strokes[0]).get(0xf4ffec),6*(IMAB[i].length-1),'only the matching stroke');
    run.steps=[[0,stone.n,null]];
    const released=wall(430), past=inkCounts(released);
    assert.equal(strokes.length,0,'the moving pen leaves with the face');
    assert.ok(!past.has(0xf4ffec) && !past.has(0xcffff6) && !past.has(seatColor(0)));
    assert.equal(past.get(0xd89a63),6*(IMAB[i].length-1));
    run.visited=1<<i;
    run.steps=[];
    assert.equal(wall(520),released,'a later viewer sees the same copper inlay');
    assert.equal(strokes.length,0);
    delete run.visited;
  }
});

test('even a whole room on one step fits inside the butterfly stone',()=>{
  const {rim,local}=stonePlane(OBBY_BUTTON);
  const border=rim(.88,0).map(local).reverse();
  const render=obbyStones(), run=new Obby(0).snapshot([]);
  for (const {n} of STONES) {
    run.steps=Array.from({length:MAX_PLAYERS},(_,seat)=>[seat,n,400]);
    let wall;
    render(mesh=>{wall ??= mesh;},run,400,true);
    let corners=0;
    for (let k=0;k<wall.length;k+=6) {
      if (vertexInk(wall,k)!==0x19152a) continue;
      const [u,v]=local(wall.subarray(k,k+3));
      assert.ok(insideOutline(border,u,v),'step '+n);
      corners++;
    }
    assert.equal(corners,MAX_PLAYERS*18,'one square and two eyes per player');
  }
});

function vertexInk(mesh,k) {
  return Math.round(mesh[k+3]*255)<<16 | Math.round(mesh[k+4]*255)<<8 | Math.round(mesh[k+5]*255);
}

function inkCounts(mesh,above=false) {
  const counts=new Map();
  for (let k=0;k<mesh.length;k+=6) {
    if (above && mesh[k+1]<=0) continue;
    const rgb=vertexInk(mesh,k);
    counts.set(rgb,(counts.get(rgb) || 0)+1);
  }
  return counts;
}

test('every unplayed pad shows only earlier ink and one empty groove, even after waiting',()=>{
  const wire=new Obby(0).snapshot([]), faces=new Map();
  const render=obbyStones();
  render((mesh,x,y)=>faces.set(y,mesh),wire,400,false);
  for (const tick of [427,501,627]) {
    const layers=[];
    const strokes=render((mesh,x,y)=>layers.push([y,mesh]),wire,tick,false);
    assert.equal(strokes.size,0);
    for (const {y} of STONES) assert.deepEqual(layers.filter(([h])=>h===y),[[y,faces.get(y)]]);
  }
  const segments=paths=>paths.reduce((count,path)=>count+path.length-1,0);
  for (const [i,stone] of STONES.entries()) {
    const counts=inkCounts(faces.get(stone.y),true);
    assert.equal(counts.get(0xfff1b2) || 0,6*segments(IMAB.slice(0,i)),'ink');
    assert.equal(counts.get(0x060618),6*(IMAB[i].length-1),'groove');
    assert.equal(counts.has(0x494369),false,'no ghost');
    assert.equal(counts.has(0xff80c7),false,'no automatic fill');
  }
});

test('each pad spells its recorded syllable below the drawing and lights it with the pen',()=>{
  const render=obbyStones(), run=new Obby(0).snapshot([]);
  for (const [i,stone] of STONES.entries()) {
    const word=butterfly[i][0], width=smallWidth(word);
    const to=STONES[i+1] ?? stone, from=stone.summit ? STONES[i-1] : stone;
    const angle=Math.atan2(to.x-from.x,to.z-from.z), dx=Math.sin(angle), dz=Math.cos(angle);
    const size=Math.min(...stone.outline.map(([x,z])=>Math.hypot(x,z)))*1.63;
    const expected=[];
    let pen=0;
    for (const ch of word) {
      const {advance,rects}=smallGlyphs[ch];
      for (const r of rects) expected.push([pen+r.left,pen+r.right,r.y,r.y+r.h]);
      pen+=advance;
    }
    const read=(steps,still,layer,ink)=>{
      run.steps=steps;
      const layers=[];
      render((m,x,y)=>{if (y===stone.y) layers.push(m);},run,500,still);
      const mesh=layers[layer], xs=[], ys=[], rects=[];
      for (let k=0;k<mesh.length;k+=6) {
        if (vertexInk(mesh,k)!==ink) continue;
        const x=mesh[k], z=mesh[k+2];
        const u=(dx*z-dz*x)/size, v=(dx*x+dz*z)/size;
        if (v>-.28) continue; // Exclude the moving pen tip.
        assert.ok(insideOutline(stone.outline,x,z),word);
        xs.push(Math.floor(u/.03+width/2+.5));
        ys.push(Math.floor((v+.325)/.03+.5));
        if (xs.length===6) {
          rects.push([Math.min(...xs),Math.max(...xs),Math.min(...ys),Math.max(...ys)]);
          xs.length=ys.length=0;
        }
      }
      return rects;
    };
    const down=[[0,stone.n,500]], jump=[[0,stone.n,null]];
    assert.deepEqual(read([],true,0,0x9589b4),expected,word+' unplayed');
    assert.deepEqual(read(down,false,1,0xfffbbe),expected.filter(([x])=>x===0),word+' onset');
    assert.deepEqual(read(jump,false,0,0x9589b4),expected,word+' after release');
    assert.deepEqual(read(down,true,2,0xff9bd3),expected,word+' reduced motion');
  }
});

test('each pen disappears on lift and retraces its groove on the next press',()=>{
  const wire=new Obby(0).snapshot([]);
  for (const [i,stone] of STONES.entries()) {
    const render=obbyStones();
    function drawing(landed,tick) {
      wire.steps=[[0,stone.n,landed]];
      const layers=[];
      const strokes=render((mesh,x,y)=>{ if (y===stone.y) layers.push(mesh); },wire,tick,false);
      const score=obbyObjective(wire,0,{alive:true},tick,false,[],strokes);
      assert.deepEqual(score.butterfly,strokes.get(stone.n) ?? butterflyFrame(stone.n));
      return layers[1];
    }
    const mark=drawing(500,504);
    const score=obbyObjective(wire,0,{alive:true},504);
    const [px,py]=penStroke(score.butterfly).at(-1);
    const u=px*.78, v=(py-(i>=17 ? .02 : 0))*.78+.14;
    const to=STONES[i+1] ?? stone, from=stone.summit ? STONES[i-1] : stone;
    const dx=to.x-from.x, dz=to.z-from.z;
    // Centre of the tip's diamond, in the pad's local coordinates.
    const x=(mark.at(-36)+mark.at(-24))/2, z=(mark.at(-34)+mark.at(-22))/2;
    const scale=Math.hypot(x,z)/Math.hypot(u,v)/Math.hypot(dx,dz);
    assert.ok(Math.hypot(x-scale*(dx*v-dz*u),z-scale*(dz*v+dx*u))<1e-5,score.syllable);
    const later=drawing(500,510);
    assert.equal(drawing(null,510),undefined);
    assert.equal(drawing(null,516),undefined);
    assert.notEqual(drawing(516,516),mark);
    assert.equal(drawing(516,520),mark);
    assert.equal(drawing(516,526),later);
    const full=drawing(516,590);
    assert.equal(full.length,(IMAB[i].length-1)*36);
    assert.equal(drawing(null,590),undefined);
    assert.equal(drawing(null,650),undefined);
    for (const ink of [mark,full]) for (let j=0;j<ink.length;j+=6)
      assert.ok(insideOutline(stone.outline,ink[j],ink[j+2]),score.syllable);
  }
});

test('the moving pen uncovers the original ribbon without shifting its bends',()=>{
  for (const path of IMAB) {
    const ribbon=through=>{
      const edges=[];
      engrave((a,b,c,d)=>edges.push([a,b,c,d]),(x,y)=>[x,y],[path],0xff80c7,null,false,1,through);
      return edges;
    };
    const full=ribbon();
    const mid=(a,b)=>a.map((v,j)=>(v+b[j])/2);
    assert.deepEqual(ribbon(0),[]);
    for (const [i,[a,b,c,d]] of full.entries()) {
      assert.deepEqual(ribbon(i+.5),[...full.slice(0,i),[a,b,mid(b,c),mid(a,d)]]);
    }
  }
});

test('the full pink inlay covers the carved edges exactly, including the tiny face',()=>{
  const render=obbyStones(), wire=new Obby(0).snapshot([]);
  const edges=(mesh,ink)=>{
    const points=[];
    for (let k=0;k<mesh.length;k+=6)
      if (vertexInk(mesh,k)===ink) points.push([mesh[k],mesh[k+2]]);
    return points;
  };
  for (const [i,stone] of STONES.entries()) {
    wire.steps=[[0,stone.n,400]];
    for (const still of [false,true]) {
      const layers=[];
      render((mesh,x,y)=>{ if (y===stone.y) layers.push(mesh); },wire,504,still);
      const groove=edges(layers[0],0x060618);
      assert.equal(groove.length,6*(IMAB[i].length-1));
      assert.deepEqual(edges(layers[1],0xff80c7),groove,butterfly[i][0]);
    }
  }
});

test('a quiet pad follows the last rider across missed frames, seeks, reduced motion and resets',()=>{
  const read=padStrokes(), run=new Obby(0).snapshot([]), n=1;
  const frame=(tick,steps,still=false)=>{
    run.steps=steps;
    return read(run,tick,heldPads(run),still).get(n)?.phase ?? 0;
  };
  const down=[[0,n,400]], off=[[0,n,null]];
  const partial=frame(414,down);
  assert.ok(partial>0 && partial<1);
  const duet=frame(418,[...down,[1,n,418]]);
  assert.ok(duet>partial);
  assert.ok(frame(420,[[1,n,418]])>duet);
  assert.equal(frame(426,off),0);
  assert.equal(frame(438,[[1,n,436]]),butterflyFrame(n,2/HZ).phase);
  assert.equal(frame(454,[[1,n,453]]),butterflyFrame(n,1/HZ).phase,
    'a missed lift must not leave the previous tip on the pad');
  assert.equal(frame(456,off),0);
  assert.equal(frame(457,[[1,n,457]],true),1);
  assert.equal(frame(458,off,true),0);
  assert.equal(frame(414,down),partial);
  read(null,415);
  assert.equal(frame(416,off),0);
});

test('a shared stroke stays pink on the wall and only on the remaining rider’s card',()=>{
  const run={...new Obby(0).snapshot([]),steps:[[0,1,null],[1,1,405]],scores:[[0,1],[1,1]]};
  const drawing=padStrokes()(run,423,heldPads(run),false);
  const card=seat=>obbyObjective(run,seat,{alive:true},423,false,[],drawing);
  assert.ok(drawing.get(1).phase>0);
  assert.equal(card(1).butterfly,drawing.get(1));
  assert.equal(card(0).butterfly.phase,0);
  assert.equal(card(0).settled,1);
});

test('a ringing syllable cannot draw a ghost on the summit after lift',()=>{
  const n=STONES.length, run={...new Obby(0).snapshot([]),winner:0,summitAt:600,steps:[[0,n,null]]};
  const read=padStrokes();
  const voices=new Map([[n,{position:.12,level:.5}]]);
  const drawing=read(run,639,heldPads(run),false,voices);
  assert.equal(drawing.size,0);
  assert.equal(obbyObjective(run,0,{alive:true},639,false,[],drawing).butterfly.phase,0);
  const empty=read(run,670,heldPads(run),false);
  assert.equal(obbyObjective(run,0,{alive:true},670,false,[],empty).butterfly.phase,0);
});

test('the butterfly leads a replayable breakup at the exact loss of each foothold',()=>{
  const render=obbyStones(), run=new Obby(0), last=STONES.at(-1);
  const seats=[{player:{alive:true,x:last.x,y:last.y+CFG.eyeHeight,z:last.z,onGround:true}}];
  run.step({seats,tick:600});
  const wire=run.snapshot(seats), first=stoneFoldAt(wire,STONES.length-1);
  assert.equal(first,600+SCHEME_CELEBRATION);
  wire.steps=[]; // Everyone can see the finish, even if the winner leaves.
  const checked=new Set();
  function frame(tick,still=false) {
    const poses=[];
    render((mesh,...pose)=>{
      if (!checked.has(mesh)) {
        assert.ok(mesh.length && mesh.every(Number.isFinite));
        checked.add(mesh);
      }
      assert.ok(pose.every(Number.isFinite));
      poses.push(pose);
    },wire,tick,still);
    return poses;
  }
  const leader=frame(first-3).at(-1);
  assert.ok(leader[1]>last.y+2 && leader[5]>4);
  const opening=frame(first+8);
  assert.equal(opening.filter(p=>p[6]!=null && p[5]===1 && Math.abs(p[1]-last.y)<.6).length,7);
  for (const [i,stone] of STONES.entries()) {
    const fold=stoneFoldAt(wire,i);
    assert.equal(settledStones(wire,fold),i+1);
    assert.equal(settledStones(wire,fold+1),i);
    const top=stoneAt(stone,wire,fold).y;
    assert.ok(frame(fold).some(p=>p.length===3 && p[1]===top));
    assert.ok(!frame(fold+1).some(p=>p.length===3 && p[1]===top));
    assert.equal(frame(fold+1,true).length,i+1,'only the button and solid pads');
  }
  assert.equal(frame(wire.until).length,1);
  assert.deepEqual(frame(first+8),opening);
});

test('the whole mesh clears the bank throughout the rise, full sway and retreat',()=>{
  const render=obbyStones(), wire=new Obby(0).snapshot([]);
  const bounds=new Map();
  function check(tick) {
    render((mesh,x,y,z,yaw,pitch,scale=1)=>{
      if (!bounds.has(mesh)) return;
      const {width,low,stone}=bounds.get(mesh);
      // The most distant corner and the lowest vertex do not even need
      // to be the same one. This bound also covers every rotation.
      const distance = (scale===1 ? stone.track+stone.sway : Math.hypot(x,z))+scale*width;
      const height=bowlHeight(Math.min(distance,STAGE_HALF),0,STAGE_HALF);
      assert.ok(y+scale*low>height+.15,'stone '+stone.n+' at tick '+tick);
    },wire,tick,false);
  }
  let i=-2;
  render(mesh=>{
    const stone=STONES[i++];
    if (!stone) return;
    let width=0,low=0;
    for(let j=0;j<mesh.length;j+=6) {
      width=Math.max(width,Math.hypot(mesh[j],mesh[j+2]));
      low=Math.min(low,mesh[j+1]);
    }
    bounds.set(mesh,{width,low,stone});
  },wire,400,true);
  assert.equal(bounds.size,STONES.length);
  for(let t=0;t<=320;t++) { check(t); check(wire.until-t); }
});

test('each shape is distinct and the bright underside and beams follow pressed notes only',()=>{
  const render=obbyStones(), wire=new Obby(0).snapshot([]);
  const signatures=STONES.map(s=>s.outline.map(([x,z])=>Math.round(100*Math.hypot(x,z)/s.radius)).join());
  assert.equal(new Set(signatures).size,STONES.length);
  const frame = tick => {
    const meshes=[], lights=[];
    render((mesh,...pose)=>meshes.push({mesh,pose}),wire,tick,true,lights);
    return {meshes,lights};
  };
  const before=frame(400);
  assert.equal(before.lights.length,0);
  wire.steps=[[0,4,401],[1,4,402],[2,5,null]];
  const {meshes,lights}=frame(403);
  assert.equal(lights.length,2);
  assert.equal(meshes.length,before.meshes.length+4,'wall ink, pen, lyric and lamp');
  const lamp=meshes[9], pos=stoneAt(STONES[3],wire,403);
  assert.deepEqual(lamp.pose,[pos.x,pos.y,pos.z]);
  assert.ok(lamp.mesh.some((v,j)=>j%6===1 && v<-.5));
  assert.deepEqual(lights[0].slice(1),[pos.x,0,pos.z]);
  assert.deepEqual(lights[1].slice(1),[pos.x,pos.y,pos.z,0]);
  wire.steps=[[0,4,null]];
  assert.equal(frame(404).lights.length,0);
});

function loadPad(points,vy=-14) {
  const run=new Obby(0), tick=400, stone=STONES[5];
  const at=stoneAt(stone,run,tick);
  const seats=points.map(([u,v])=>({player:{
    alive:true,onGround:true,x:at.x+u*stone.radius,y:at.y+CFG.eyeHeight,z:at.z+v*stone.radius,
    vx:0,vy:0,vz:0,yaw:0,pitch:0,
  }}));
  for (const s of seats) assert.ok(run.contact(s,s.player,tick,{vy}));
  run.step({seats,tick});
  return {run,seats,tick,stone,pose:t=>stoneAt(stone,run,tick+t)};
}

test('heavier landings give more, and opposite riders balance both axes without cancelling their weight',()=>{
  const hard=loadPad([[.5,.25]]), soft=loadPad([[.5,.25]],0);
  const pair=loadPad([[.5,.25],[-.5,-.25]]), together=loadPad([[.5,.25],[.5,.25]]);
  assert.equal(hard.pose(0).dip,0);
  assert.ok(hard.pose(6).dip>soft.pose(6).dip+.05);
  assert.ok(hard.pose(6).dip>hard.pose(16).dip && hard.pose(16).dip<hard.pose(100).dip);
  const solo=hard.pose(100), both=pair.pose(100);
  assert.ok(solo.dip>.09 && solo.dip<.11 && both.dip>solo.dip*1.6);
  assert.ok(solo.sx<0 && solo.sz<0 && solo.roll<0 && solo.pitch>0);
  assert.ok(Math.hypot(both.sx,both.sz)<1e-8);
  assert.ok(together.pose(100).sx<solo.sx);
  assert.equal(heldPads(pair.run.snapshot(pair.seats)).size,1,'only one sustained note');
  const crowd=loadPad(Array.from({length:24},()=>[.5,.25]));
  for(let t=0;t<=HZ;t++) {
    const {dip,sx,sz}=crowd.pose(t);
    assert.ok(Math.abs(dip)+crowd.stone.radius*Math.hypot(sx,sz)<=.48+1e-8);
  }
});

test('a second player can land on the dipping side while the first keeps standing',()=>{
  const {run,seats,tick,stone}=loadPad([[.45,.2]]);
  const at=tick+4, walls=obbyWalls([],run,at), pad=walls.find(b=>b.obby===stone.n);
  const x=pad.x+.24*stone.radius, z=pad.z+.43*stone.radius;
  const top=padTop(pad,{x,z});
  const before={...seats[0].player,x,z,y:top+CFG.eyeHeight+.11,onGround:false,vy:-10,obbyRide:undefined};
  const player=move(before,idle,[],0,walls,false,null,STAGE_HALF);
  assert.equal(player.obbyRide?.[0],stone.n);
  assert.ok(Math.abs(player.y-top-CFG.eyeHeight)<1e-6);
  const second={player};
  seats.push(second);
  assert.ok(run.contact(second,player,at,before));
  run.step({seats,tick:at});
  assert.equal(run.springs[stone.n][1],2);
  assert.deepEqual(run.snapshot(seats).hits.map(h=>h[0]),[1],'only the new foot strikes');
  run.step({seats,tick:at+6});
  const loaded=stoneBox(stone,run,at+6);
  assert.ok(loaded.yMax<pad.yMax);
  for (const {player:p} of seats) assert.ok(Math.abs(p.y-CFG.eyeHeight-padTop(loaded,p))<1e-6);
});

test('quiet riders stay on the projected face, and lifting one foot lets the other tip it',()=>{
  const {run,seats,tick,stone,pose}=loadPad([[.5,.25],[-.5,-.25]]);
  const original=run.snapshot(seats), wire=JSON.parse(JSON.stringify(original));
  for (let j=1;j<=100;j++) {
    if (j===12) seats.pop();
    run.step({seats,tick:tick+j});
    const pad=stoneBox(stone,run,tick+j);
    for (const {player:p} of seats) {
      assert.ok(p.onGround && p.vy===0);
      assert.ok(Math.abs(p.y-CFG.eyeHeight-padTop(pad,p))<1e-6);
    }
    assert.equal(run.snapshot(seats).hits,undefined,'movement never strikes the pad again');
  }
  assert.ok(pose(100).sx<0 && pose(100).sz<0);
  assert.deepEqual(original.springs,wire.springs,'history stays immutable');
  const rest=pose(100);
  run.step({seats:[],tick:tick+100});
  assert.ok(Math.abs(pose(100).y-rest.y)<1e-6,'no snap on release');
  assert.ok(pose(111).y>stone.y,'rebounds through level');
  run.step({seats:[],tick:tick+200});
  assert.equal(run.snapshot([]).springs,undefined,'finished oscillations leave the wire');
});

test('rebound helps a timed jump without launching a standing rider',()=>{
  const {run,seats,tick,stone}=loadPad([[0,0]]);
  const hop=(j,buttons)=>{
    const walls=obbyWalls([],run,tick+j);
    return move(seats[0].player,{yaw:0,pitch:0,fwd:0,right:0,buttons},[],0,walls,false,null,STAGE_HALF);
  };
  assert.ok(hop(12,0).onGround);
  const still=hop(100,1), bounce=hop(12,1), flat=hop(0,1);
  assert.ok(!bounce.onGround && !bounce.obbyRide);
  assert.ok(still.vy>flat.vy && bounce.vy>still.vy);
  assert.ok(bounce.vy-flat.vy<1.5);
  assert.equal(flat.y-CFG.eyeHeight>stone.y,true);
});

test('the slab, pen, lyric, lamp and speaker tip with the exact collision outline',()=>{
  const {run,seats,tick,stone}=loadPad([[.5,.25]]);
  const at=tick+5, pad=stoneBox(stone,run,at);
  const {pitch,roll}=pad;
  for (const [j,[u,v]] of stone.outline.entries()) {
    const [x,z]=pad.outline[j];
    const y=u*Math.sin(roll)*Math.cos(pitch)-v*Math.sin(pitch);
    assert.ok(Math.abs(padTop(pad,{x:pad.x+x,z:pad.z+z})-pad.yMax-y)<1e-8);
  }
  const poses=[],lights=[];
  obbyStones()((mesh,...pose)=>{
    if (pose[0]===pad.x && pose[2]===pad.z) poses.push(pose);
  },run.snapshot(seats),at,false,lights);
  assert.equal(poses.length,5);
  for (const p of poses) assert.deepEqual(p,[pad.x,pad.yMax,pad.z,0,pitch,1,roll]);
  assert.deepEqual(lights[1].slice(1),[pad.x,pad.yMax,pad.z,0,pitch,roll]);
  const win={...run.snapshot(seats),summitAt:tick,steps:[]}, later=tick+2*HZ;
  const gold=stoneBox(stone,win,later), finished=[];
  obbyStones()((mesh,...pose)=>{
    if (pose[0]===gold.x && pose[2]===gold.z) finished.push(pose);
  },win,later,false);
  assert.equal(finished.length,2,'the gold stone and its resting butterfly');
  for (const p of finished) assert.deepEqual(p,[gold.x,gold.yMax,gold.z,0,gold.pitch,1,gold.roll]);
});

for (const delay of [0,73,207]) test('movement and prediction agree on all jumps after '+delay+' extra ticks', () => {
  const {match,seat,visitor} = origin();
  match.pressObby(seat);
  const run = match.obby;
  let seq = 0;
  const wire = match.snapshot().obby;
  const advance = cmd => {
    const walls = obbyWalls(match.wallsWhole,run.snapshot(match.seats),match.tick+1);
    const predicted = move(visitor.player,cmd,[],match.tick/HZ,walls,false,null,STAGE_HALF,null,null,dry/1000);
    match.input(seat,[{...cmd,seq:++seq}]);
    match.step();
    assert.equal(visitor.ack,seq);
    const p=visitor.player;
    assert.ok(Math.hypot(p.x-predicted.x,p.y-predicted.y,p.z-predicted.z)<.001);
  };
  for (let t=0;t<HZ+delay;t++) advance({yaw:0,pitch:0,fwd:0,right:0,buttons:0});
  for (const [i,stone] of STONES.entries()) {
    // Lead the moving stone by the flight time and a few steps of run-up.
    const target = stoneAt(stone,wire,match.tick+34);
    const p = visitor.player;
    const yaw = Math.atan2(target.x-p.x,target.z-p.z)*180/Math.PI;
    const d = Math.hypot(target.x-p.x,target.z-p.z);
    const takeoff = d<3.7 ? 1 : d<4.7 ? 2 : d<5.56 ? 3 : 4;
    for (let t=0;t<HZ;t++) {
      advance({yaw,pitch:0,fwd:1,right:0,buttons:t===takeoff?1:0});
      if (t>takeoff && visitor.player.onGround) break;
    }
    for (let t=0;t<21;t++) advance({yaw,pitch:0,fwd:0,right:0,buttons:0});
    assert.ok(visitor.player.alive,'alive on '+(i+1));
    assert.ok(visitor.player.onGround,'landed on '+(i+1));
    const landed=stoneBox(stone,run,match.tick);
    assert.ok(Math.abs(visitor.player.y-eyeHeightOf(visitor.player)-padTop(landed,visitor.player))<.001);
    assert.equal(obbyStep(match.snapshot().obby,seat),i+1);
  }
  assert.equal(STONES.at(-1).summit,true);
  const won = run.summitAt;
  assert.ok(won > run.startedAt);
  advance({yaw:0,pitch:0,fwd:0,right:0,buttons:0});
  assert.equal(run.summitAt,won);
});

test('the underside stops a jump and a second jump without awarding a landing', () => {
  const {match,seat,visitor} = origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const {x,z,yMin} = match.walls.find(b=>b.obby===2);
  const step = (p,buttons=0) => move(p,{yaw:0,pitch:0,fwd:0,right:0,buttons},
    [],0,match.walls,false,null,STAGE_HALF,null,null,dry/1000);
  const floor = bowlHeight(x,z,STAGE_HALF);
  let p={...visitor.player,x,y:floor+CFG.eyeHeight,z};
  for (let jump=0;jump<2;jump++) {
    p=step(p,1);
    if(jump===0) assert.ok(p.vy>0);
    for (let t=0;t<HZ && p.vy>0;t++) p=step(p);
    assert.equal(p.vy,0);
    assert.ok(Math.abs(p.y+.2-yMin)<1e-6);
    assert.ok(!p.onGround && !p.obbyRide && !p.obbyGrip);
    assert.equal(p.airJump,jump===0);
    p=step(p);
    assert.ok(p.vy<0);
  }
  for (let t=0;t<HZ && !p.onGround;t++) p=step(p);
  assert.ok(p.onGround && Math.abs(p.y-eyeHeightOf(p)-floor)<.01);
});

const idle = {yaw:0,pitch:0,fwd:0,right:0,buttons:0};

test('the spiral floats above the fill line through the wash and drain, keeping the summit fixed',()=>{
  const run=new Obby(0,dry);
  run.until=90*HZ;
  for (let t=8*HZ;t<=59*HZ;t+=6) {
    const water=bowlLevel(t/HZ);
    if (water>=.55) assert.equal(spikeRise(run,t),0);
    if (!water) assert.equal(spikeRise(run,t),1);
    let last;
    for (const stone of STONES) {
      const at=stoneAt(stone,run,t), box=stoneBox(stone,run,t);
      assert.ok(at.y-.55>water,'speaker clears the surface at '+t);
      assert.ok(overLedge(box,at));
      assert.equal(padTop(box,at),at.y);
      if (last) assert.ok(at.y>last.y && at.y-last.y<1.361);
      if (stone.n>5 || !water) assert.equal(at.y,stone.y);
      assert.equal(speakerDepth(at),0);
      last=at;
    }
  }
});

test('a held note rides the fill, goes under on the first pad and clears again on the drain',()=>{
  const {match,visitor,seat}=origin();
  match.pressObby(seat);
  match.tick=8*HZ;
  const {x,y,z}=stoneAt(STONES[0],match.obby,match.tick);
  Object.assign(visitor.player,{x,y:y+CFG.eyeHeight,z,vy:0,onGround:true});
  let seq=0, landed;
  match.now=()=>dry+1000*match.tick/HZ;
  while (match.tick<59*HZ) {
    match.input(seat,[{...idle,seq:++seq}]);
    match.step();
    const t=match.tick, p=visitor.player, run=match.snapshot().obby;
    assert.ok(p.alive && p.onGround && !p.swimming && p.obbyRide?.[0]===1,'lost footing at '+t);
    landed ??= t;
    assert.equal(run.steps[0][2],landed,'the vowel is never retriggered');
    const at=stoneAt(STONES[0],run,t);
    assert.ok(Math.abs(at.y+CFG.eyeHeight-p.y)<.002);
    assert.ok(Math.abs(obbyWater(run,t)-bowlLevel(t/HZ))<.001);
    if (t===20*HZ) {
      assert.ok(at.y+.025<at.water);
      assert.ok(speakerDepth(at)>.85);
    }
    if (t===59*HZ) assert.equal(speakerDepth(at),0);
  }
});

test('a swimmer can leap onto the first flower and jump back off its submerged edge',()=>{
  const {match,visitor,seat}=origin();
  match.now=()=>dry+20000;
  match.pressObby(seat);
  match.tick=6*HZ;
  const at=stoneAt(STONES[0],match.obby,match.tick);
  assert.equal(at.water,2.55);
  // Approach from the open court, clear of the second speaker overhead.
  const [dx,dz]=STONES[0].outline.reduce((a,b)=>a[0]>b[0] ? a : b);
  const yaw=Math.atan2(-dx,-dz)*180/Math.PI;
  Object.assign(visitor.player,{x:at.x+1.42*dx,z:at.z+1.42*dz,y:at.water+.48,
    vy:0,onGround:false,swimming:true});
  let seq=0;
  function step(buttons=0,fwd=0) {
    match.input(seat,[{...idle,seq:++seq,buttons,yaw,fwd}]);
    match.step();
    return visitor.player;
  }
  assert.ok(step().swimming);
  assert.ok(step(1).vy>0);
  for (let i=0;i<2*HZ;i++) step(0,i>=14 && i<28 ? 1 : 0);
  const p=visitor.player;
  assert.equal(p.obbyRide?.[0],1,JSON.stringify(p));
  assert.ok(!p.swimming && p.y-CFG.eyeHeight<at.water-.1);
  const jump=step(1);
  assert.ok(!jump.swimming && !jump.onGround && jump.vy>0);
  let peak=jump.y;
  for (let i=0;i<HZ/2;i++) {
    const q=step();
    assert.ok(!q.swimming);
    peak=Math.max(peak,q.y);
  }
  assert.ok(peak-CFG.eyeHeight>stoneAt(STONES[1],match.obby,match.tick).y);
});

function finishWithPartner(equipped=false) {
  const {match,visitor,seat}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const other=match.join(), partner=match.seats[other], top=STONES.at(-1);
  if (equipped) {
    match.setObjects([{id:'old-wings',item:'wings',x:0,z:0}]);
    Object.assign(match.items.get('old-wings'),{wearer:seat,hp:1});
    visitor.player.wings=1;
  }
  for (const s of [visitor,partner]) Object.assign(s.player,{x:top.x,z:top.z,
    y:top.y+CFG.eyeHeight,vy:0,onGround:true,skyEntry:false});
  match.step();
  assert.equal(match.obby.winner,visitor);
  const until=match.obby.until;
  for (let t=match.tick;t<until;t++) {
    assert.equal(match.loot.length,0,'no drop during the climb, win or fold');
    match.step();
  }
  assert.ok(!match.obby);
  assert.equal(match.loot.length,1);
  const [bag]=match.snapshot().items.filter(it=>it.loot);
  assert.equal(bag.wearer,-1);
  assert.equal(bag.popAt,until);
  assert.equal(bag.x,OBBY_BUTTON.x);
  assert.equal(bag.y,OBBY_BUTTON.y);
  assert.equal(bag.z,OBBY_BUTTON.z);
  return {match,seat,other,visitor,partner,id:bag.id};
}

test('Sad Campfire has a separate socket, 32 marks, and an independent retry',()=>{
  const {match,seat,visitor}=finishWithPartner();
  match.now=()=>dry+match.tick*1000/HZ;
  for (let i=0;i<WING_POP_TICKS;i++) match.step();
  const press=()=>{
    Object.assign(visitor.player,start,{x:10*Math.sin(FIRE_BUTTON.bearing),z:10*Math.cos(FIRE_BUTTON.bearing),obbyRide:undefined,vy:0,alive:true,skyEntry:false});
    assert.ok(match.pressObby(seat));
    assert.equal(match.obby.song,'fire');
  };
  press();
  match.tick=match.obby.until-1;
  match.step();
  assert.equal(match.obby,null);
  press();
  const render=obbyStones(undefined,'fire'), score=obbyScore('fire');
  const stones=stonesFor(match.obby);
  assert.equal(stones.length,32);
  assert.equal(score.marks.length,stones.length);
  match.tick+=7*HZ;
  assert.equal(match.walls.filter(w=>w.obby).length,32);
  for (const [i,stone] of stones.entries()) {
    const {n}=stone;
    const at=stoneAt(stone,match.obby,match.tick+1);
    Object.assign(visitor.player,{x:at.x,y:at.y+CFG.eyeHeight,z:at.z,onGround:true,obbyRide:undefined});
    match.step();
    const run=match.snapshot().obby;
    assert.equal(run.song,'fire');
    assert.equal(run.winner,stone.summit ? seat : undefined);
    assert.equal(visitedPads(run)>>>0,2**n-1);
    assert.equal(obbyTones(run,match.tick)[0].frequency(),padHz(n,'fire'));
    const frames=render(()=>{},run,match.tick,true);
    const card=obbyObjective(run,seat,visitor.player,match.tick,true,[],frames);
    assert.equal(card.progress,n+'/32');
    assert.equal(card.syllable,score.marks[i][0]);
    assert.equal(card.leaders[0].pads,n);
    assert.deepEqual(penStroke(card.butterfly),score.paths[i]);
    assert.ok(!stone.summit || n===32);
  }
  const final=JSON.parse(JSON.stringify(match.snapshot().obby));
  const restored=Obby.restore(final,match.seats).snapshot(match.seats);
  assert.equal(restored.song,'fire');
  assert.equal(restored.visited>>>0,0xffffffff);
  assert.equal(restored.winner,seat);
  assert.equal(obbyObjective(restored,seat,visitor.player,match.tick).syllable,'ry');
  const meshes=[];
  render(mesh=>meshes.push(mesh),restored,match.tick+HZ,false);
  assert.ok(meshes.length>32 && meshes.every(m=>m.every(Number.isFinite)));
  match.tick=match.obby.until-1;
  match.step();
  for (let i=0;i<WING_POP_TICKS;i++) match.step();
  Object.assign(visitor.player,start,{obbyRide:undefined,vy:0,alive:true,skyEntry:false});
  visitor.player.seaTicks=0;
  visitor.player.swimming=false;
  assert.ok(match.pressObby(seat));
  assert.equal(stonesFor(match.obby),STONES);
  assert.equal(match.snapshot().obby.song,undefined);
});

test('each Campfire scheme marks only the next actual pad, including a moving one',()=>{
  const game=new Obby(0,dry,'fire'), tick=8*HZ;
  const run={...game.snapshot([]),steps:[[0,7,tick-40],[1,8,tick-20]],
    lifts:{8:{n:8,at:tick-20,along:.22,side:-1,pilot:1,speed:3,drift:0}}};
  const stones=stonesFor(run), draw=obbyStones(undefined,'fire');
  const marks=(n,still)=>{
    const calls=[];
    draw((mesh,x,y,z)=>calls.push({mesh,x,y,z}),run,tick,still,null,null,null,null,null,true,n);
    return calls;
  };
  for (const still of [false,true]) {
    const normal=new Set(marks(null,still).map(c=>c.mesh));
    for (const seat of [0,1]) {
      const body={alive:true,onGround:true,obbyRide:[seat+7]};
      const goal=nextFirePad(run,seat,body), at=stoneAt(goal,run,tick);
      assert.equal(goal,stones[seat+7]);
      const card=obbyObjective(run,seat,body,tick,still);
      assert.deepEqual(card.pointers,{scheme:'campfire',targets:[{n:goal.n,x:at.x,y:at.y,z:at.z,r:goal.radius}]});
      const extra=marks(goal.n,still).filter(c=>!normal.has(c.mesh));
      assert.equal(extra.length,1);
      assert.deepEqual([extra[0].x,extra[0].y,extra[0].z],[at.x,at.y,at.z]);
    }
  }
  const atBank={...start,x:10*Math.sin(FIRE_BUTTON.bearing),z:10*Math.cos(FIRE_BUTTON.bearing),alive:true};
  assert.equal(obbyObjective(run,2,atBank,tick).pointers.targets[0].n,1);
  assert.equal(obbyObjective(run,2,atBank,0).pointers,undefined);
  assert.equal(nextFirePad(run,2,{...atBank,x:30}),undefined);
  assert.equal(nextFirePad(run,-1,atBank),undefined);
  assert.equal(nextFirePad({...run,song:'imab'},0,atBank),undefined);
  assert.equal(nextFirePad({...run,summitAt:tick},0,atBank),undefined);
});

test('the lit Campfire rim and collision polygon turn together on a loaded pad',async()=>{
  const {lightTransform}=await import('../light-volume.mjs');
  const run=new Obby(0,dry,'fire');
  run.springs={};
  for (const stone of stonesFor(run).slice(5)) {
    run.springs[stone.n]=[520,1,.53,-.41,0,0,0,18,0,0];
    const pad=stoneBox(stone,run,537);
    const project=lightTransform(pad.x,pad.yMax,pad.z,pad.yaw,pad.pitch,1,pad.roll);
    for (const [i,[u,v]] of stone.outline.entries()) {
      const [x,y,z]=project([u,0,v]), [a,b]=pad.outline[i];
      assert.ok(Math.hypot(x-pad.x-a,z-pad.z-b,y-padTop(pad,{x,z}))<1e-6);
      assert.ok(Math.hypot(a,b)<=stone.radius+1e-6);
      assert.ok(insideOutline(pad.outline,a*.995,b*.995));
      assert.ok(!insideOutline(pad.outline,a*1.005,b*1.005));
    }
  }
});

test('a foot on the offshore pad stays planted across presentation lag and the return flight',()=>{
  const run=new Obby(0,dry,'fire');
  const {n}=stonesFor(run).at(-1);
  for (const stone of stonesFor(run).slice(-2)) {
    if (stone.n===n) run.summitAt=600;
    for (let tick=600;tick<1200;tick+=3) {
      const at=stoneBox(stone,run,tick);
      const [u,v]=padPoint(at,.2,-.3);
      const p={alive:true,onGround:true,x:at.x+u,y:at.yMax+CFG.eyeHeight,z:at.z+v};
      p.obbyRide=padRide(at,p);
      const t=tick-6.5;
      const target=stoneAt(stone,run,t), shown=fireRiderAt(p,run,t);
      assert.ok(Math.abs(shown.y-CFG.eyeHeight-target.y)<1e-6);
      const [x,z]=padPoint(target,.2,-.3);
      assert.ok(Math.hypot(shown.x-target.x-x,shown.z-target.z-z)<1e-6);
    }
  }
});

function campfire(seconds=0) {
  const {match,seat,visitor}=origin();
  match.now=()=>dry+seconds*1000+match.tick*1000/HZ;
  Object.assign(visitor.player,{x:10*Math.sin(FIRE_BUTTON.bearing),z:10*Math.cos(FIRE_BUTTON.bearing)});
  assert.ok(match.pressObby(seat));
  const run=match.obby, stones=stonesFor(run);
  let seq=0;
  const advance=(fwd=0,right=0,buttons=0,yaw)=>{
    const p=visitor.player;
    const goal=stones[p.obbyRide?.[0] || 0];
    const to=goal && stoneAt(goal,run,match.tick+1);
    yaw??=to ? Math.atan2(to.x-p.x,to.z-p.z)*180/Math.PI : 0;
    match.input(seat,[{...idle,fwd,right,buttons,yaw,seq:++seq}]);
    match.step();
    assert.ok(visitor.player.alive);
    return visitor.player;
  };
  const driveTo=n=>{
    for (let i=0;i<180 && visitor.player.obbyRide?.[0]!==n;i++) {
      const p=advance(1);
      if (n===1 && !p.obbyRide) continue;
      assert.ok(p.onGround && !p.obbyGrip && !p.vy);
      assert.equal(fallDepth(p,100,true),null);
      const box=stoneBox(stones[p.obbyRide[0]-1],run,match.tick);
      assert.ok(overLedge(box,p));
      assert.ok(Math.abs(padTop(box,p)+eyeHeightOf(p)-p.y)<1e-6);
    }
    assert.equal(visitor.player.obbyRide?.[0],n,'arrive on pad '+n);
  };
  return {match,seat,visitor,run,stones,advance,driveTo};
}

test('the Campfire switch stays within reach when the pool raises a swimmer above the bank',()=>{
  const {match,seat,visitor}=origin();
  match.now=()=>dry+15000;
  const p=visitor.player;
  Object.assign(p,{x:10*Math.sin(FIRE_BUTTON.bearing),z:10*Math.cos(FIRE_BUTTON.bearing),
    y:3.9,onGround:false,swimming:true});
  assert.equal(atObby({...p,swimming:false},'fire'),false);
  for (const change of [{x:0,z:0},{y:9},{alive:false},{skyEntry:true},{frozen:true},{seaTicks:1}])
    assert.equal(atObby({...p,...change},'fire'),false);
  assert.ok(atObby(p,'fire'));
  assert.ok(match.pressObby(seat));
  assert.equal(match.obby.song,'fire');
});

test('wading onto the first lift works as a wave rises and drains underfoot',()=>{
  for (const age of [9,9.5,49,51,53]) {
    const {visitor,advance,driveTo}=campfire(age);
    for (let i=0;i<HZ;i++) advance();
    driveTo(1);
    assert.equal(visitor.player.fireLift.n,1);
  }
});

test('walk aboard, steer all 32 Campfire pads without jumping, then ride the torch home',()=>{
  const {match,seat,visitor,run,stones,advance,driveTo}=campfire();
  assert.equal(spikeRise(run,7*HZ),0);
  for (let i=0;i<HZ;i++) advance();
  for (const stone of stones) {
    driveTo(stone.n);
    const snap=match.snapshot().obby;
    assert.equal(nextFirePad(snap,seat,visitor.player),stones[stone.n]);
    assert.equal(fireRole(snap,visitor.player),stone.summit ? 'ferry' : 'pilot');
    assert.equal(heldPads(snap).size,1);
    assert.equal(run.winner,stone.summit ? visitor : undefined);
    assert.equal(visitedPads(snap)>>>0,2**stone.n-1);
  }
  const fire=seaPoint(voyage(match.now()/1000),0,FIRE_NORTH);
  assert.ok(Math.hypot(visitor.player.x-fire.x,visitor.player.z-fire.z)<8);
  const torch=match.held(seat);
  assert.equal(torch.kind,'torch');
  assert.equal(run.visited>>>0,0xffffffff);
  for (let i=0;i<10*HZ;i++) {
    advance(1,1,1);
    assert.equal(visitor.player.obbyRide?.[0],32);
  }
  assert.ok(Math.hypot(visitor.player.x,visitor.player.z)<7);
  while (match.obby) advance();
  assert.equal(match.held(seat),torch);
  assert.equal(match.loot.length,1);
  match.useItem(visitor,{drop:true});
  assert.equal(torch.holder,-1);
  for (let i=0;i<HZ;i++) advance();
  Object.assign(visitor.player,{x:torch.x,z:torch.z,y:torch.y+CFG.eyeHeight});
  assert.ok(match.takeTorch(seat));
  assert.equal(match.held(seat),torch);
});

test('swim aboard and lift in place even with Jump held, then steer, brake and reverse',()=>{
  const {match,visitor,run,advance,driveTo}=campfire(12);
  for (let i=0;i<HZ;i++) advance();
  assert.ok(visitor.player.swimming);
  driveTo(1);
  const start=visitor.player.y, landed=run.steps.get(visitor).landed;
  for (let i=0;i<HZ;i++) advance(0,0,1);
  assert.ok(visitor.player.y>start+1);
  assert.equal(visitor.player.fireLift.along,0);
  assert.equal(visitor.player.fireLift.side,0);
  assert.equal(run.steps.get(visitor).landed,landed);
  assert.equal(run.steps.get(visitor).air,undefined);
  for (let i=0;i<18;i++) advance(1);
  const mid=visitor.player.fireLift;
  assert.ok(mid.along>.1 && mid.along<.6);
  const parked=JSON.stringify(match.snapshot().obby);
  for (let i=0;i<45;i++) advance();
  const stopped=visitor.player.fireLift.along;
  assert.ok(stopped>mid.along && stopped<.7);
  assert.equal(advance().fireLift.along,stopped);
  for (let i=0;i<15;i++) advance(-1);
  assert.ok(visitor.player.fireLift.along<stopped);
  assert.equal(run.steps.get(visitor).landed,landed);
  assert.equal(JSON.parse(parked).lifts[1].along,mid.along);
  driveTo(2);
  assert.equal(run.lifts[1].back,match.tick);
  for (let i=0;i<HZ;i++) advance();
  assert.equal(run.lifts[1],undefined);
});

test('a shared lift carries the passenger and hands over steering without resetting',()=>{
  const {match,seat,visitor,run,stones,advance}=campfire();
  const other=match.join(), passenger=match.seats[other];
  match.tick=7*HZ;
  const stone=stones[10], at=stoneAt(stone,run,match.tick+1);
  for (const s of [visitor,passenger])
    Object.assign(s.player,{x:at.x+(s===visitor ? 0 : .5),z:at.z,y:at.y+CFG.eyeHeight,
      vy:0,onGround:true,skyEntry:false});
  match.step();
  for (let seq=1;seq<=36;seq++) {
    match.input(other,[{...idle,seq,fwd:-1,right:1}]);
    advance(1);
    assert.equal(run.lifts[11].pilot,seat);
    assert.equal(passenger.player.fireLift,undefined);
    assert.equal(fireRole(run,passenger.player),'passenger');
    const box=stoneBox(stone,run,match.tick), p=passenger.player;
    assert.ok(Math.abs(Math.hypot(p.x-box.x,p.z-box.z)-.5)<.02);
    assert.ok(Math.abs(padTop(box,p)+eyeHeightOf(p)-p.y)<1e-6);
  }
  const snapshot=match.snapshot().obby, kept=snapshot.lifts[11];
  assert.equal(obbyObjective(snapshot,other,passenger.player,match.tick).action,'Passenger on pad 11');
  assert.equal(obbyObjective(snapshot,seat,visitor.player,match.tick).action,'Steer to pad 12');
  assert.ok(kept.along>.2 && kept.along<.7);
  assert.equal(heldPads(snapshot).size,1);
  const resumed=Obby.restore(JSON.parse(JSON.stringify(snapshot)),match.seats);
  assert.deepEqual(resumed.lifts,run.lifts);
  assert.deepEqual(stoneAt(stone,resumed,match.tick),stoneAt(stone,run,match.tick));
  match.leave(seat);
  match.step();
  assert.equal(passenger.player.fireLift.pilot,other);
  assert.equal(fireRole(run,passenger.player),'pilot');
  assert.equal(run.lifts[11].along,kept.along);
  assert.equal(kept.pilot,seat);
  const {dx,dz}=stoneBox(stone,run,match.tick+1).span;
  for (let seq=37;seq<=60;seq++) {
    match.input(other,[{...idle,seq,fwd:1,yaw:Math.atan2(dx,dz)*180/Math.PI}]);
    match.step();
  }
  assert.ok(run.lifts[11].along>kept.along);
});

test('hold Duck to walk off a lift, even while braking',()=>{
  const {match,run,visitor,advance,driveTo}=campfire();
  match.tick=7*HZ;
  driveTo(1);
  for (let i=0;i<8;i++) advance(0,0,2);
  assert.ok(visitor.player.crouchT>.5);
  for (let i=0;i<12;i++) advance();
  assert.equal(visitor.player.crouchT,0);
  assert.equal(visitor.player.obbyRide[0],1);
  for (let i=0;i<120 && visitor.player.obbyRide;i++) advance(-1,0,3);
  assert.ok(!visitor.player.obbyRide && !visitor.player.fireLift);
  assert.ok(visitor.player.vy<=0 && !visitor.player.obbyGrip);
  assert.equal(run.lifts[1].back,match.tick);
  assert.equal(fireRole(run,visitor.player),undefined);
});

test('an occupied pad stays offshore when the torch departs',()=>{
  const {match,run,stones}=campfire();
  match.tick=7*HZ;
  const last=stones.at(-2), t=match.tick+4*HZ;
  run.lifts={31:{n:31,at:match.tick,along:1,side:0,pilot:1}};
  const offshore=stoneAt(last,run,t);
  run.summitAt=match.tick;
  assert.deepEqual(stoneAt(last,run,t),offshore);
});

test('brake stops the pad immediately and a stopped foot never triggers a transfer',()=>{
  const {match,visitor,run,advance,driveTo}=campfire();
  match.tick=7*HZ;
  driveTo(1);
  for (let i=0;i<18;i++) advance(1);
  const {along,side}=visitor.player.fireLift;
  for (let i=0;i<HZ;i++) advance(1,1,1);
  assert.deepEqual([run.lifts[1].along,run.lifts[1].side],[along,side]);
  assert.equal(run.lifts[1].speed,0);
  assert.equal(run.lifts[1].drift,0);
  for (let i=0;i<90 && run.lifts[1].along<1;i++) advance(1);
  assert.equal(run.lifts[1].along,1);
  for (let i=0;i<HZ;i++) advance();
  assert.equal(visitor.player.obbyRide[0],1);
  driveTo(2);
});

test('a missed dock needs a course correction before the torch is awarded',()=>{
  const {match,visitor,run,stones,advance,driveTo}=campfire();
  match.tick=7*HZ;
  const at=stoneAt(stones.at(-2),run,match.tick+1);
  Object.assign(visitor.player,{x:at.x,z:at.z,y:at.y+CFG.eyeHeight});
  match.step();
  for (let i=0;i<160;i++) {
    const {dx,dz}=stoneBox(stones.at(-2),run,match.tick+1).span;
    advance(1,.32,0,Math.atan2(dx,dz)*180/Math.PI);
  }
  assert.equal(visitor.player.obbyRide[0],31);
  assert.ok(visitor.player.fireLift.side>3);
  assert.equal(visitor.player.fireLift.along,1);
  assert.equal(run.winner,undefined);
  assert.equal(match.loot.length,0);
  driveTo(32);
  assert.equal(run.winner,visitor);
  assert.equal(match.loot.length,1);
});

test('the engraved butterfly retracts into the socket, leaves a hole and comes back',()=>{
  const render=obbyStones();
  const frame=(age,still=false)=>{
    const calls=[];
    render((mesh,...pose)=>calls.push({mesh,pose}),null,100+age,still,null,null,null,100);
    return calls;
  };
  const ready=frame(0)[0].mesh;
  const through=frame(.45*HZ);
  assert.equal(through.length,1);
  assert.notEqual(through[0].mesh,ready);
  const partway=frame(.2*HZ);
  assert.equal(partway[0].mesh,through[0].mesh);
  assert.equal(partway[1].mesh,ready);
  assert.equal(partway[1].pose[5],.5);
  assert.equal(frame(.8*HZ,true)[0].mesh,through[0].mesh);
  assert.equal(frame(WING_POP_TICKS).length,1);
  assert.equal(frame(WING_POP_TICKS)[0].mesh,ready);
});

test('the wall opens after the win, spits one loose pair and closes before the next climb',()=>{
  const {match,seat,visitor,id}=finishWithPartner();
  const bag=match.items.get(id);
  Object.assign(visitor.player,start,{vy:0,skyEntry:false});
  let height=0;
  for(let t=0;t<WING_POP_TICKS;t++) {
    assert.equal(match.pressObby(seat),false);
    assert.equal(match.takeWings(seat),false);
    assert.equal(bag.wearer,-1);
    height=Math.max(height,bag.y);
    match.step();
  }
  assert.ok(height>3.9);
  assert.ok(Math.abs(Math.hypot(bag.x-OBBY_BUTTON.x,bag.z-OBBY_BUTTON.z)-5.2)<.001);
  assert.equal(bag.y,0);
  assert.equal(bag.popAt,undefined);
  assert.equal(match.takeWings(seat),false,'cannot collect from the wall');
  assert.ok(match.pressObby(seat),'the panel works again');
  assert.equal(match.loot.length,1);
});

test('standing on the prize never equips it, and a deliberate pickup is exclusive',()=>{
  const {match,seat,other,visitor,partner,id}=finishWithPartner();
  const bag=match.items.get(id);
  const r=Math.hypot(OBBY_BUTTON.x,OBBY_BUTTON.z)-5.2;
  for(const s of [visitor,partner])
    Object.assign(s.player,start,{x:r*Math.sin(OBBY_BUTTON.bearing),z:r*Math.cos(OBBY_BUTTON.bearing),vy:0});
  for(let i=0;i<WING_POP_TICKS+HZ;i++) match.step();
  assert.equal(bag.wearer,-1);
  assert.equal(visitor.player.wings,undefined);
  assert.equal(partner.player.wings,undefined);
  assert.equal(match.takeWings(other),true);
  assert.equal(match.takeWings(seat),false);
  assert.equal(match.worn(other,'wings'),bag);
  assert.equal(match.events.filter(e=>e.type==='pickup' && e.item===id).length,1);
  match.setObjects([]);
  match.tick+=31*HZ;
  match.stepItems();
  assert.equal(match.worn(other,'wings'),bag);
  match.unwear(bag,partner.player);
  match.stepItems();
  assert.equal(bag.wearer,-1);
  assert.equal(match.takeWings(seat),true);
  assert.equal(visitor.player.wings,WINGS.hp);
  match.unwear(bag,visitor.player);
  match.stepItems();
  match.tick+=31*HZ;
  match.stepItems();
  assert.ok(!match.items.has(id) && !match.loot.length);
});

test('an equipped winner keeps their pair and another player can claim the drop',()=>{
  const {match,seat,other,visitor,partner,id}=finishWithPartner(true);
  for(let i=0;i<=WING_POP_TICKS;i++) match.step();
  const bag=match.items.get(id);
  for (const s of [visitor,partner]) Object.assign(s.player,{x:bag.x,z:bag.z,y:CFG.eyeHeight});
  assert.equal(match.takeWings(seat),false);
  assert.equal(match.worn(seat,'wings').id,'old-wings');
  assert.equal(visitor.player.wings,1);
  assert.equal(match.takeWings(other),true);
  assert.equal(partner.player.wings,WINGS.hp);
});

test('a swimmer can collect the floating drop, even if the winner has left',async()=>{
  const {match,seat,other,partner,id}=finishWithPartner();
  match.leave(seat);
  match.now=()=>dry+20000;
  for(let i=0;i<WING_POP_TICKS+HZ;i++) match.step();
  const bag=match.items.get(id);
  const {voyage,bowlSurface}=await import('../bowl-ship.mjs');
  assert.ok(Math.abs(bag.y-(bowlSurface(voyage(match.now()/1000).wash,bag.x,bag.z)-.04))<.01);
  Object.assign(partner.player,{x:bag.x,z:bag.z,y:bag.y+.5,swimming:true,onGround:false});
  match.stepItems();
  assert.equal(bag.wearer,-1);
  assert.equal(match.takeWings(other),true);
  assert.equal(match.worn(other,'wings'),bag);
  match.setStageScheme('tower-trampoline');
  match.stepItems();
  assert.ok(!match.loot.length && !match.items.has(id));
  assert.equal(partner.player.wings,undefined);
});

test('an idle reset leaves the wall closed with no reward',()=>{
  const {match,seat}=origin();
  match.pressObby(seat);
  match.tick=match.obby.until-1;
  match.step();
  assert.ok(!match.obby && !match.loot.length);
});

test('a landing and lift in a single command batch still strike and can win',()=>{
  for (const stone of [STONES[1],STONES.at(-1)]) {
    const {match,visitor,seat}=origin();
    match.pressObby(seat);
    match.tick+=6*HZ;
    const at=match.tick+1, {x,y,z}=stoneAt(stone,match.obby,at);
    Object.assign(visitor.player,{x,z,y:y+CFG.eyeHeight+.04,vy:-8,onGround:false});
    visitor.budget=1;
    match.input(seat,[{...idle,seq:1},{...idle,seq:2,buttons:1}]);
    match.step();
    const {obby,acks}=match.snapshot();
    assert.equal(acks[seat],2);
    assert.equal(match.obby.changedAt,at);
    assert.deepEqual(obby.steps,[[seat,stone.n,null]]);
    assert.deepEqual(obby.hits,[[seat,stone.n,1,.57]]);
    assert.equal(obby.winner,stone.summit ? seat : undefined);
    assert.equal(visitor.player.onGround,false);
    match.step();
    assert.equal(match.snapshot().obby.hits,undefined);
  }
});

test('the first summit finishes the shared climb, drops everyone safely and rearms the switch',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  const run=match.obby, other=match.join(), partner=match.seats[other];
  match.tick=6*HZ;
  function land(s,stone) {
    const {x,y,z}=stoneAt(stone,run,match.tick);
    Object.assign(s.player,{x,z,y:y+CFG.eyeHeight,vy:0,onGround:true,skyEntry:false,
      obbyRide:undefined,obbyGrip:undefined});
  }
  land(visitor,STONES.at(-1));
  land(partner,STONES[0]);
  match.step();
  const {summitAt,until}=run, end=summitAt+2.4*HZ;
  assert.equal(summitAt,match.tick);
  assert.equal(settledStones(run,end),STONES.length);
  assert.equal(settledStones(run,end+1),STONES.length-1);
  const won=match.snapshot().obby;
  assert.equal(won.winner,seat);
  assert.equal(run.snapshot([partner]).winner,-1,'a vacated seat cannot pass on the win');
  const card=(s,t)=>obbyObjective(won,s,match.seats[s].player,t);
  assert.equal(card(seat,end-1).won,true);
  assert.equal(obbyObjective({...won,steps:[]},seat,visitor.player,end-1).won,true,'jumping keeps the result');
  assert.equal(card(other,end-1).action,'Complete');
  assert.equal(card(seat,end),null);
  const watched=obbyObjective(won,10,{...start,alive:true},summitAt);
  assert.equal(watched.leaders[0].seat,seat,'the wall also shows who won');
  assert.equal(watched.won,false);
  assert.equal(obbyObjective(won,10,{...start,alive:true,x:40},summitAt),null);
  assert.equal(obbyResetSeconds({...won,steps:[]},end),null);
  const tooth=POOL_SPIKES[0], falling={...tooth,alive:true,y:CFG.eyeHeight};
  assert.equal(spikeHit({...falling,y:3},falling,run,summitAt,visitor),null);
  Object.assign(partner.player,{onGround:false,obbyGrip:{n:1,u:0,age:3,pull:0,vault:0}});
  match.step();
  assert.ok(partner.player.obbyGrip);
  assert.equal(run.until,until);
  land(partner,STONES.at(-1));
  match.step();
  assert.equal(match.snapshot().obby.winner,seat);
  assert.equal(run.summitAt,summitAt);
  assert.equal(run.until,until);
  match.leave(other);
  let seq=0;
  while (match.tick<until) {
    assert.equal(match.obby,run);
    assert.equal(run.until,until);
    match.input(seat,[{...idle,seq:++seq}]);
    match.step();
    assert.ok(visitor.player.alive);
  }
  assert.ok(!match.snapshot().obby);
  assert.equal(visitor.deaths ?? 0,0);
  assert.ok(visitor.player.onGround && !visitor.player.obbyRide && !visitor.player.obbyGrip);
  Object.assign(visitor.player,start);
  assert.equal(match.pressObby(seat),false,'the panel is busy spitting out the wings');
  for (let t=0;t<WING_POP_TICKS;t++) match.step();
  assert.ok(match.pressObby(seat));
  const fresh=match.snapshot().obby;
  assert.equal(fresh.startedAt,until+WING_POP_TICKS);
  assert.equal(fresh.summitAt,undefined);
  assert.equal(fresh.winner,undefined);
  assert.deepEqual(fresh.steps,[]);
  assert.equal(obbyResetSeconds(fresh,fresh.startedAt),30);
});

test('a low flower blocks walking through, even when it settles around a bystander',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const first=match.walls.find(b=>b.obby===1);
  const step=(p,cmd=idle)=>move(p,cmd,[],0,match.walls,false,null,STAGE_HALF);
  const start={...visitor.player,x:first.x,y:CFG.eyeHeight,z:first.z};
  let p=step(start);
  assert.ok(!overLedge(first,p) && p.onGround && !p.obbyRide && !p.obbyGrip);
  assert.ok(Math.hypot(p.x-first.x,p.z-first.z)<STONES[0].radius+CFG.playerRadius);
  for(let i=0;i<HZ;i++) {
    const yaw=Math.atan2(first.x-p.x,first.z-p.z)*180/Math.PI;
    p=step(p,{...idle,yaw,fwd:1,buttons:2});
    assert.ok(!overLedge(first,p) && p.onGround && !p.obbyGrip);
  }
  const arriving=step({...start,y:first.yMax+CFG.eyeHeight+.04,skyEntry:true,vy:-7,onGround:false});
  assert.ok(arriving.y-eyeHeightOf(arriving)<first.yMax && !arriving.onGround);
});

test('a prone player fits below the first flower and can stand once clear',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const walls=match.walls, b=walls.find(b=>b.obby===1);
  const step=(p,cmd)=>move(p,{...idle,...cmd},[],0,walls,false,null,STAGE_HALF);
  let p={...visitor.player,x:b.x,z:b.z,prone:true,proneT:1};
  p.y=eyeHeightOf(p);
  p=step(p,{posturePress:true});
  p=step(p,{buttons:1});
  assert.ok(p.prone && p.onGround && p.y+.2<b.yMin);
  assert.equal(p.x,b.x);
  assert.equal(p.z,b.z);
  p=step({...p,x:b.xMax+1},{});
  p=step(p,{buttons:1});
  assert.ok(!p.prone && p.vy>0);
});

test('the Origin bowl drops a stale ride when the rider enters an obby',()=>{
  const {match,seat,visitor}=origin();
  assert.ok(match.pressObby(seat));
  const ids = match.bikes.map(b=>b.id);
  Object.assign(visitor.player,{bike:true,monowheel:{type:'skateboard',speed:0,roll:0}});
  match.step();
  assert.ok(!visitor.player.bike && !visitor.player.monowheel);
  assert.deepEqual(match.snapshot().bikes?.map(row=>row[0]) || [], ids);
});

test('an airborne approach catches every rim at body height, Duck and passive contact skip the grip',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  for(const b of match.walls.filter(b=>b.obby)) {
    const [x,z]=b.outline.reduce((a,b)=>Math.hypot(...a)>Math.hypot(...b)?a:b);
    const d=Math.hypot(x,z), nx=x/d, nz=z/d, reach=d+CFG.playerRadius;
    // Keep the crown below the next pad and the feet above the previous one.
    const p={...visitor.player,x:b.x+nx*(reach+.02),z:b.z+nz*(reach+.02),
      y:b.yMax+CFG.eyeHeight-1.1,vx:-nx*9-nz*2,vz:-nz*9+nx*2,onGround:false};
    const caught=move(p,idle,[],0,match.walls,false,null,STAGE_HALF);
    assert.equal(caught.obbyGrip?.n,b.obby,'catch '+b.obby);
    assert.ok(!caught.onGround && !caught.obbyRide && Math.abs(caught.y-p.y)<.01);
    assert.equal(caught.vy,0);
    assert.ok(Math.hypot(caught.x-p.x,caught.z-p.z)<.12);
    const q=move(p,{...idle,buttons:2},[],0,match.walls,false,null,STAGE_HALF);
    assert.ok(Math.hypot(q.x-b.x-x,q.z-b.z-z)>=CFG.playerRadius-1e-6,'rim '+b.obby);
    assert.ok((q.z-p.z)*nx-(q.x-p.x)*nz>.01,'slide '+b.obby);
    assert.ok(!q.onGround && !q.obbyGrip && !q.obbyRide && q.vy<0);
    // A swaying rim brushing a falling shoulder cannot pull the player up.
    const still={...p,x:p.x-.04*nx,z:p.z-.04*nz,vx:0,vz:0};
    const brushed=move(still,idle,[],0,match.walls,false,null,STAGE_HALF);
    assert.ok(!brushed.obbyGrip && brushed.vy<0,'brush '+b.obby);
    assert.ok(Math.hypot(brushed.x-b.x-x,brushed.z-b.z-z)>=CFG.playerRadius-1e-6);
  }
});

test('a missed landing can catch every stone from above without steering into its side',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  for(const b of match.walls.filter(b=>b.obby)) {
    const [x,z]=b.outline.reduce((a,b)=>Math.hypot(...a)>Math.hypot(...b)?a:b);
    const fall=(gap,buttons=0,vy=-10)=>{
      const scale=1+gap/Math.hypot(x,z);
      const p={...visitor.player,x:b.x+x*scale,z:b.z+z*scale,y:b.yMax+CFG.eyeHeight+.04,
        onGround:false,vx:0,vz:0,vy};
      // Isolate the outline so a neighbouring stone can't push us closer.
      return move(p,{...idle,buttons},[],0,[b],false,null,STAGE_HALF);
    };
    for(const gap of [.06,.52]) {
      const caught=fall(gap);
      assert.equal(caught.obbyGrip?.n,b.obby,'miss by '+gap+' at stone '+b.obby);
      assert.ok(!caught.onGround && !caught.obbyRide && caught.y<b.yMax+CFG.eyeHeight);
      assert.equal(caught.vy,0);
      assert.ok(caught.obbyGrip.start);
    }
    assert.equal(fall(-.10).obbyRide?.[0],b.obby);
    assert.ok(!fall(.62).obbyGrip);
    assert.ok(!fall(.52,2).obbyGrip);
    assert.ok(!fall(.52,0,5).obbyGrip);
  }
});

test('a fast fall catches the moving rim in prediction and in the room, then Duck lets go',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const walls=obbyWalls(match.wallsWhole,match.obby,match.tick+1);
  const b=walls.find(b=>b.obby===17);
  const [x,z]=b.outline.reduce((a,b)=>Math.hypot(...a)>Math.hypot(...b)?a:b);
  const scale=1+.47/Math.hypot(x,z);
  Object.assign(visitor.player,{x:b.x+x*scale,z:b.z+z*scale,y:b.yMax+CFG.eyeHeight+.21,
    onGround:false,vx:0,vz:0,vy:-24});
  const guess=move(visitor.player,idle,[],match.tick/HZ,walls,false,null,STAGE_HALF,null,null,dry/1000);
  const step=(seq,buttons=0)=>{
    match.input(seat,[{...idle,seq,buttons}]);
    match.step();
    return visitor.player;
  };
  const caught=step(1);
  assert.equal(caught.obbyGrip?.n,b.obby);
  assert.deepEqual(caught.obbyGrip,guess.obbyGrip);
  assert.deepEqual(match.snapshot().players[seat].obbyGrip,caught.obbyGrip);
  assert.deepEqual(match.snapshot().obby.steps,[]);
  assert.ok(!step(2,2).obbyGrip);
  for(let i=3;i<=HZ/2;i++) {
    const p=step(i);
    assert.notEqual(p.obbyGrip?.n,b.obby);
    assert.ok(p.vy<0);
  }
});

function approachFlower(match,visitor) {
  const first=STONES[0], at=stoneAt(first,match.obby,match.tick);
  const radial=([x,z])=>x*first.nx+z*first.nz;
  const [x,z]=first.outline.reduce((a,b)=>radial(a)<radial(b)?a:b);
  const scale=1+.65/Math.hypot(x,z);
  Object.assign(visitor.player,{x:at.x+x*scale,z:at.z+z*scale,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true});
  return Math.atan2(-x,-z)*180/Math.PI;
}

test('any running direction catches the side, with no score, tone or reset clock until the pull-up',()=>{
  for (const [fwd,right,turn] of [[1,0,0],[0,1,90],[0,-1,-90],[-1,0,180]]) {
    const {match,seat,visitor}=origin();
    match.pressObby(seat);
    match.tick=6*HZ;
    const cmd={...idle,yaw:approachFlower(match,visitor)+turn,fwd,right};
    let seq=0;
    const advance=(buttons=0)=>{
      const input={...cmd,buttons,seq:++seq};
      const walls=obbyWalls(match.wallsWhole,match.obby,match.tick+1);
      const guess=move(visitor.player,input,[],match.tick/HZ,walls,false,null,STAGE_HALF,null,null,dry/1000);
      match.input(seat,[input]);
      match.step();
      const p=visitor.player;
      assert.ok(Math.hypot(guess.x-p.x,guess.y-p.y,guess.z-p.z)<.001);
      for(const k of ['n','age','pull','vault']) assert.equal(p.obbyGrip?.[k],guess.obbyGrip?.[k]);
      if(p.obbyGrip) assert.ok(Math.abs(p.obbyGrip.u-guess.obbyGrip.u)<1e-9);
      return p;
    };
    let p=visitor.player;
    for(let i=0;i<20 && !p.obbyGrip;i++) p=advance();
    assert.equal(p.obbyGrip?.n,1);
    assert.ok(Math.abs(p.y-CFG.eyeHeight)<.01 && !p.onGround);
    const snap=match.snapshot();
    assert.deepEqual(snap.players[seat].obbyGrip,p.obbyGrip);
    assert.deepEqual(snap.obby.steps,[]);
    assert.equal(obbyResetSeconds(snap.obby,match.tick),null);
    for(let i=0;i<GRIP.catch;i++) p=advance();
    assert.equal(p.obbyGrip.age,GRIP.catch);
    assert.equal(p.obbyGrip.start,undefined);
    assert.equal(p.obbyGrip.pull,0);
    const pad=stoneBox(STONES[0],match.obby,match.tick);
    assert.ok(pad.yMax<STONES[0].y && padTop(pad,p)<pad.yMax,'the hands pull their edge down');
    assert.equal(match.obby.springs[1][1],1);
    assert.equal(heldPads(match.snapshot().obby).size,0);
    for(let i=0;i<GRIP.pull+GRIP.vault;i++) p=advance(1);
    assert.ok(p.onGround && p.obbyRide?.[0]===1 && !p.obbyGrip);
    assert.equal(match.obby.springs[1][1],1,'one rider throughout the vault');
    assert.equal(obbyStep(match.snapshot().obby,seat),1);
  }
});

test('running between close flowers braces the feet on the lower petal until the pull-up',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  for (const n of [1,2]) {
    const a=stoneAt(STONES[n-1],match.obby,match.tick), b=stoneAt(STONES[n],match.obby,match.tick);
    const run={...idle,fwd:1,yaw:Math.atan2(b.x-a.x,b.z-a.z)*180/Math.PI};
    const step=(p,cmd,i)=>move(p,cmd,[],0,obbyWalls(match.wallsWhole,match.obby,match.tick+i),false,null,STAGE_HALF);
    let held={...visitor.player,x:a.x,z:a.z,y:a.y+CFG.eyeHeight,onGround:true}, tick=0;
    while(!held.obbyGrip && tick<24) held=step(held,run,tick++);
    assert.equal(held.obbyGrip?.n,n+1);
    for(let i=0;i<GRIP.catch;i++) {
      held=step(held,idle,tick++);
      assert.ok(held.y-CFG.eyeHeight>=a.y-1e-8);
    }
    for(const duck of [true,false]) {
      let p=held;
      const ticks=duck ? 1 : GRIP.hold-GRIP.catch;
      for(let i=0;i<ticks;i++) p=step(p,{...run,buttons:duck ? 2 : 0},tick+i);
      assert.ok(!p.obbyGrip && p.onGround && p.obbyRide?.[0]===n);
    }
    for(let i=0;i<GRIP.pull+GRIP.vault;i++) held=step(held,{...idle,buttons:1},tick++);
    assert.ok(held.onGround && held.obbyRide?.[0]===n+1);
  }
});

test('drop and timeout release the side while pushing inward, backing away rearms it',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const yaw=approachFlower(match,visitor), walls=match.walls;
  const step=(p,fwd=1,buttons=0)=>move(p,{...idle,yaw,fwd,buttons},[],0,walls,false,null,STAGE_HALF);
  let held=visitor.player;
  for(let i=0;i<20 && !held.obbyGrip;i++) held=step(held);
  assert.equal(held.obbyGrip?.n,1);
  for (const drop of [true,false]) {
    let p=held;
    const ticks=drop ? GRIP.catch : GRIP.hold;
    for(let i=0;i<ticks;i++) p=step(p,1,drop && i===ticks-1 ? 2 : 0);
    for(let i=0;i<HZ;i++) {
      assert.ok(!p.obbyGrip && !p.obbyRide);
      p=step(p);
    }
    assert.ok(p.onGround);
    for(let i=0;i<15;i++) p=step(p,-1);
    for(let i=0;i<HZ && !p.obbyGrip;i++) p=step(p);
    assert.equal(p.obbyGrip?.n,1);
  }
});

test('a deliberate jump from just outside the first petal still clears the side',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const yaw=approachFlower(match,visitor);
  let p=visitor.player;
  for(let i=0;i<HZ;i++) {
    const walls=obbyWalls(match.wallsWhole,match.obby,match.tick+i);
    p=move(p,{...idle,yaw,fwd:1,buttons:i===0 ? 1 : 0},[],0,walls,false,null,STAGE_HALF);
    assert.ok(!p.obbyGrip);
    if(p.onGround) break;
  }
  assert.equal(p.obbyRide?.[0],1);
});

test('a star tip blocks a rising head but the empty corner of its box stays open',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const b=match.walls.find(b=>b.obby===19);
  const rise=(x,z)=>move({...visitor.player,x,z,y:b.yMin-.24,vy:8,onGround:false},idle,[],0,match.walls,false,null,STAGE_HALF);
  const [x,z]=b.outline[0];
  const hit=rise(b.x+.98*x,b.z+.98*z);
  assert.equal(hit.vy,0);
  assert.equal(hit.y,b.yMin-.2);
  const free=rise(b.xMax-.04,b.zMax-.04);
  assert.ok(free.vy>0 && free.y+.2>b.yMin);
  assert.equal(free.x,b.xMax-.04);
  assert.equal(free.z,b.zMax-.04);
});

test('letting go in a closing gap clears both stones without throwing the body across the course',()=>{
  const {match,visitor,seat}=origin();
  match.pressObby(seat);
  let pinched=0;
  for(const tick of [360,401,442,483,508,748,811]) {
    match.tick=tick;
    const walls=match.walls;
    for(const b of walls.filter(b=>b.obby>1 && b.obby<=6)) {
      const lower=walls.find(c=>c.obby===b.obby-1);
      for(let i=0;i<b.outline.length;i++) {
        const obbyGrip={n:b.obby,age:GRIP.catch,pull:0,vault:0,u:i/b.outline.length};
        const p=carryGrip({...visitor.player,obbyGrip},b,CFG.eyeHeight);
        if(!padContact(lower,p,CFG.playerRadius)) continue;
        pinched++;
        const q=move(p,{...idle,buttons:2},[],tick/HZ,walls,false,null,STAGE_HALF);
        assert.ok(!q.obbyGrip && q.vy<0);
        assert.ok(Math.hypot(p.x-q.x,p.z-q.z)<1);
        assert.equal(padContact(b,q,CFG.playerRadius),null);
        assert.equal(padContact(lower,q,CFG.playerRadius),null);
      }
    }
  }
  assert.ok(pinched>0);
});

test('a double jump at the apex from the first flower to the floor stays below the yelp threshold',()=>{
  const {match,visitor}=origin();
  const run=new Obby(0), tick=6*HZ, at=stoneAt(STONES[0],run,tick);
  const first={...visitor.player,...at,y:at.y+CFG.eyeHeight,onGround:true};
  const jump={...idle,buttons:1,jumpPressed:true};
  let p=move(first,jump,[],0,obbyWalls(match.walls,run,tick),false,null,STAGE_HALF);
  assert.ok(p.airJump && p.vy>0);
  let second=false;
  for(let i=0;i<2*HZ && !p.onGround;i++){
    const press=!second && p.vy<=0;
    p=move(p,press ? jump : idle,[],i/HZ,match.walls,false,null,STAGE_HALF);
    if(press) {
      assert.ok(p.airJump===false && p.vy>0);
      second=true;
    }
    assert.equal(fallDepth(p,100,true),null);
  }
  assert.ok(second && p.onGround && Math.abs(p.y-CFG.eyeHeight)<.01);
});

test('a long fall inside the bowl yelps once, grows into a scream and stops on landing',()=>{
  const {match,visitor}=origin();
  const sfx=new Sfx(), calls=[];
  sfx.fallScream=(depth,seat,where)=>calls.push({depth,seat,where});
  sfx.stopScream=seat=>calls.push({seat,stop:true});
  let p={...visitor.player,x:6,z:2,y:STONES.at(-1).y+CFG.eyeHeight,vy:0,onGround:false};
  for(const flag of ['skyEntry','wings','obbyGrip','balloon','bike','trampolineBeat','swimming','onGround']) {
    assert.equal(fallDepth({...p,vy:-24,[flag]:true},100,true),null,flag);
  }
  let last=null,starts=0;
  for(let tick=0;tick<2*HZ && !p.onGround;tick++) {
    p=move(p,idle,[],tick/HZ,match.walls,false,null,STAGE_HALF);
    const depth=fallDepth(p,100,true);
    if(p.vy>-17) assert.equal(depth,null);
    if(depth!==null) {
      if(last===null) starts++;
      assert.ok(depth>=(last ?? 0));
      sfx.otherFalls([p,p],0,100,true);
      assert.equal(calls.at(-1).where,p);
      assert.equal(calls.at(-1).seat,1);
    }
    last=depth;
  }
  assert.ok(p.onGround && last===null && starts===1 && calls.at(-1).depth>.9);
  sfx.otherFalls([p,p],0,100,true);
  assert.deepEqual(calls.at(-1),{seat:1,stop:true});
});

test('a moving pad carries a rider on a star point once per tick, even with missing or batched inputs', () => {
  const {match,seat,visitor} = origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const stone=STONES.at(-2);
  const point = tick => {
    const pad=stoneBox(stone,match.obby,tick), [dx,dz]=pad.outline[0];
    const at={x:pad.x+dx*.94,z:pad.z+dz*.94};
    return {...at,y:padTop(pad,at)+CFG.eyeHeight};
  };
  Object.assign(visitor.player,point(match.tick+1),{y:stone.y+CFG.eyeHeight});
  let seq=0;
  for (let j=0;j<4*HZ;j++) {
    // Three silent ticks, followed by four commands on the same clock.
    if (j%4===0) match.input(seat,Array.from({length:j ? 4 : 1},()=>({...idle,seq:++seq})));
    match.step();
    const p=visitor.player, at=point(match.tick);
    assert.ok(p.alive && p.onGround);
    assert.ok(Math.hypot(p.x-at.x,p.y-at.y,p.z-at.z)<1e-6,'follows the tilted point on tick '+j);
    assert.equal(Math.hypot(p.vx,p.vz),0);
    assert.equal(p.obbyRide[0],stone.n);
    assert.equal(match.obby.steps.get(visitor).landed,6*HZ+1);
  }
  match.input(seat,[{...idle,seq:++seq,buttons:1}]);
  match.step();
  assert.ok(!visitor.player.obbyRide && !visitor.player.onGround);
  assert.deepEqual(match.snapshot().obby.steps,[[seat,stone.n,null]]);
  const {x,z}=visitor.player;
  for (let j=0;j<10;j++) {
    match.input(seat,[{...idle,seq:++seq}]);
    match.step();
  }
  assert.deepEqual([visitor.player.x,visitor.player.z],[x,z]);
});

test('releasing the controls on moss stops a slide sooner than on a bare platform', () => {
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const stone=STONES[0], {x,y,z}=stoneAt(stone,match.obby,match.tick);
  const slide = walls=>{
    let player={...visitor.player,x,y:y+CFG.eyeHeight,z,vx:9};
    for (let i=0;i<30;i++) player=move(player,idle,[],0,walls,false,null,STAGE_HALF);
    assert.ok(player.onGround);
    return player.x-x;
  };
  const moss=slide(match.walls), bare=slide(match.walls.map(b=>b.obby ? {...b,obby:0} : b));
  assert.ok(moss>.6*bare && moss<.85*bare);
});

test('a foot can catch a petal or a point but passes through the cutout beside it',()=>{
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  for(const stone of STONES) {
    const b=match.walls.find(b=>b.obby===stone.n);
    for(const [x,z] of stone.outline) {
      assert.ok(overLedge(b,{x:b.x+x*.98,z:b.z+z*.98}));
      assert.ok(!overLedge(b,{x:b.x+x*1.02,z:b.z+z*1.02}));
    }
    const [x,z]=stone.outline.reduce((a,b)=>Math.hypot(...a)<Math.hypot(...b)?a:b);
    const fall = scale=>move({...visitor.player,x:b.x+scale*x,z:b.z+scale*z,
      y:stone.y+CFG.eyeHeight+.04,onGround:false,vy:-6},idle,[],0,match.walls,false,null,STAGE_HALF);
    assert.equal(fall(.92).obbyRide[0],stone.n);
    assert.equal(fall(1.08).onGround,false);
  }
});

test('pool spikes stay on the bottom, spare bystanders and spawns and catch a falling climber', () => {
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const run=match.obby, tick=match.tick+1;
  assert.ok(POOL_SPIKES.length>300);
  assert.ok(STONES.every(s=>!s.spikes));
  for (const {x,z,h,r} of POOL_SPIKES) {
    const d=Math.hypot(x,z);
    assert.ok(d-r>1.8 && d+r<BOWL_COURT);
    assert.ok(h<STONES[0].y-.56);
    const before={...visitor.player,x,z,y:CFG.eyeHeight+1,onGround:false};
    const after={...before,y:CFG.eyeHeight+.2};
    assert.equal(spikeHit(before,after,run,tick,visitor),null);
    before.obbyRide=[1,0];
    assert.ok(spikeHit(before,after,run,tick,visitor));
    assert.equal(spikeHit(before,after,run,20*HZ,visitor),null,'submerged spikes are retracted');
    assert.equal(spikeHit(before,after,run,2,visitor),null);
    assert.equal(spikeHit({...before,skyEntry:true},after,run,tick,visitor),null);
    assert.equal(spikeHit(before,{...after,swimming:true},run,tick,visitor),null);
  }
});

test('a lower pad saves a fall, then letting go over the spike bed gibs once and respawns', () => {
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const run=match.obby;
  const top=stoneAt(STONES.at(-2),run,match.tick);
  Object.assign(visitor.player,{x:top.x,z:top.z,y:top.y+CFG.eyeHeight});
  match.step();
  assert.equal(obbyStep(match.snapshot().obby,seat),STONES.length-1);
  const first=stoneAt(STONES[0],run,match.tick);
  Object.assign(visitor.player,{x:first.x,z:first.z,y:4+CFG.eyeHeight,onGround:false,vy:-4});
  for(let j=0;j<HZ && !visitor.player.onGround;j++) match.step();
  assert.equal(obbyStep(match.snapshot().obby,seat),1);
  assert.ok(visitor.player.alive);
  const yaw=Math.atan2(-first.x,-first.z)*180/Math.PI;
  let caught = false;
  for(let seq=1;seq<=HZ && visitor.player.alive;seq++) {
    const grip = visitor.player.obbyGrip;
    if (grip) caught = true;
    match.input(seat,[{...idle,seq,yaw,fwd:1,buttons:grip?.age>=16 ? 2 : 0}]);
    match.step();
  }
  assert.ok(caught);
  assert.ok(!visitor.player.alive && visitor.player.gibbed);
  assert.equal(visitor.deaths,1);
  assert.ok(match.events.some(e=>e.type==='hit' && e.item==='spike' && e.seat===seat));
  const gibs=match.events.filter(e=>e.type==='gib' && e.seat===seat);
  assert.equal(gibs.length,1);
  assert.equal(gibs[0].kind,'blast');
  assert.equal(gibs[0].item,'spike');
  assert.ok(gibs[0].hit.y<.8 && gibs[0].dir.y>0);
  assert.deepEqual(match.snapshot().obby.steps,[]);
  for (let j=0;j<6*HZ && !visitor.player.alive;j++) match.step();
  assert.ok(visitor.player.alive);
  assert.equal(visitor.deaths,1);
  assert.equal(match.obby,run);
});

test('palms sit on both sides of every flower, notch and star tip, with a safe landing inside',()=>{
  for(const stone of STONES) {
    const {outline,radius}=stone;
    const pad={outline,x:0,z:0,xMin:-radius,xMax:radius,zMin:-radius,zMax:radius};
    for(let i=0;i<2*outline.length;i++) {
      const g={n:stone.n,u:i/(2*outline.length),age:GRIP.catch,pull:0,vault:0};
      const pose=gripPose(g,stone);
      const [x,z]=edgePoint(outline,g.u);
      for(const [px,pz] of [pose.left,pose.right]) {
        assert.ok(overLedge(pad,{x:px,z:pz}));
        assert.ok(!overLedge(pad,{x:px*1.001,z:pz*1.001}));
        assert.ok(Math.hypot(x-px,z-pz)<=.265001);
      }
      assert.ok(pose.nx*x+pose.nz*z<0);
      assert.ok(Math.hypot(pose.left[0]-pose.right[0],pose.left[1]-pose.right[1])>.22);
      const up=gripPose({...g,pull:GRIP.pull,vault:GRIP.vault},stone);
      assert.ok(overLedge(pad,up) && up.drop===0);
    }
  }
});

test('every Whistlegraph rim catches a step, follows the moving stone and lets both hands pull up', () => {
  const {match,seat,visitor}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  let seq=0;
  const step = (cmd={}) => {
    match.input(seat,[{...idle,...cmd,seq:++seq}]);
    match.step();
    return visitor.player;
  };
  for (const stone of STONES) {
    const at=stoneAt(stone,match.obby,match.tick+1);
    const [x,z]=stone.outline[0];
    visitor.player={...visitor.player,x:at.x+x*.94,y:at.y+CFG.eyeHeight,z:at.z+z*.94,
      vx:0,vy:0,vz:0,onGround:true,obbyRide:undefined};
    let p=step();
    const yaw=Math.atan2(x,z)*180/Math.PI;
    assert.equal(p.obbyRide?.[0],stone.n);
    for(let i=0;i<30 && !p.obbyGrip;i++) p=step({yaw,fwd:1});
    assert.equal(p.obbyGrip?.n,stone.n,'step off '+stone.n);
    assert.ok(!p.obbyRide && !p.onGround && p.alive);
    const caught=match.snapshot().players[seat].obbyGrip;
    assert.deepEqual(caught,p.obbyGrip);
    for(let i=0;i<20;i++) p=step();
    assert.equal(caught.age,0,'new steps preserve earlier snapshots');
    const hold={...p.obbyGrip};
    for(let j=0;j<4;j++) {
      match.step();
      const pad=stoneBox(stone,match.obby,match.tick), pose=gripPose(hold,pad);
      const {x,y,z,obbyGrip}=visitor.player;
      assert.deepEqual(obbyGrip,hold);
      assert.ok(Math.hypot(x-pad.x-pose.x,y-pad.yMax-pose.lift-CFG.eyeHeight+pose.drop,z-pad.z-pose.z)<1e-6);
    }
    assert.deepEqual(match.snapshot().obby.steps,[[seat,stone.n,null]]);
    assert.equal(obbyResetSeconds(match.snapshot().obby,match.tick),null);
    for(let i=0;i<10;i++) p=step({buttons:1});
    const raised=p.obbyGrip.pull;
    assert.ok(raised>0 && !p.onGround);
    for(let i=0;i<5;i++) p=step();
    assert.ok(p.obbyGrip.pull<raised);
    for(let i=0;i<HZ && !p.onGround;i++) p=step({buttons:1});
    assert.ok(p.onGround && !p.obbyGrip && p.alive);
    assert.equal(p.obbyRide[0],stone.n);
    assert.equal(obbyStep(match.snapshot().obby,seat),stone.n);
    assert.ok(step({buttons:1}).onGround,'holding through the recovery does not jump');
    step();
  }
});

test('a grip expires once, drops on Duck, and never steals an intentional jump',()=>{
  const {match,visitor,seat}=origin();
  match.pressObby(seat);
  match.tick=6*HZ;
  const stone=STONES.at(-1), at=stoneAt(stone,match.obby,match.tick);
  const [x,z]=stone.outline[0], yaw=Math.atan2(x,z)*180/Math.PI;
  const start={...visitor.player,x:at.x+.99*x,y:at.y+CFG.eyeHeight,z:at.z+.99*z,
    vx:7*Math.sin(yaw*Math.PI/180),vz:7*Math.cos(yaw*Math.PI/180),vy:0,onGround:true};
  const step=(p,buttons=0,extra={})=>move(p,{...idle,yaw,fwd:1,buttons,...extra},[],0,match.walls,false,null,STAGE_HALF);
  const held=step(start);
  assert.ok(held.obbyGrip);
  const jumped=step(start,1);
  assert.ok(!jumped.obbyGrip && jumped.airJump && jumped.vy>0);
  assert.ok(!step(start,0,{dashPressed:true}).obbyGrip);
  assert.ok(!step(start,2).obbyGrip);
  assert.ok(!step(held,2).obbyGrip);
  assert.ok(!step(held,0,{rag:true}).obbyGrip);
  const gone=move(held,idle,[],0,[],false,null,STAGE_HALF);
  assert.ok(!gone.obbyGrip && gone.vy<0);
  let p=held, ticks=0;
  while(p.obbyGrip && ticks<4*HZ) {p=step(p); ticks++;}
  assert.equal(ticks,GRIP.hold);
  assert.ok(p.vy<0 && !p.obbyGrip);
  for(let j=0;j<10;j++) {
    p=step(p);
    assert.ok(!p.obbyGrip);
  }
  // A full pull on the last tick wins. Starting one tick later misses.
  let last=held;
  for(let i=0;i<GRIP.hold-GRIP.pull;i++) last=step(last);
  let late=step(last);
  for(let i=0;i<GRIP.pull;i++) {
    last=step(last,1);
    late=step(late,1);
  }
  assert.equal(last.obbyGrip.pull,GRIP.pull);
  assert.ok(!late.obbyGrip && late.vy<0);
  for(let i=0;i<GRIP.vault;i++) last=step(last);
  assert.ok(last.onGround && last.obbyRide[0]===stone.n && !last.obbyGrip);
});

test('one landing per Whistlegraph mark in order, with the original Pop melody and only marked syllables',async()=>{
  const file=new URL('../../aesel/media/whistlegraph/examples/imab.whistlegraph',import.meta.url);
  const {strokes,syllables}=perform(readWhistlegraph(await readFile(file)));
  const {sylls}=JSON.parse(await readFile(new URL('../../pop/imab/melody.json',import.meta.url)));
  assert.equal(strokes.length,20);
  assert.equal(STONES.length,strokes.length);
  assert.equal(sylls.length,strokes.length);
  const notes={C4:60,D4:62,E4:64,F4:65,G4:67,C5:72};
  for (const [i,{points,mark,name,from,to}] of strokes.entries()) {
    const path=resample(points,.25), stage=padGlyph(i);
    assert.equal(stage.length,i+1);
    assert.deepEqual(stage.slice(0,-1),padGlyph(i-1));
    // Compare the chiselled line with the original trace in paper pixels.
    const cut=resample(stage.at(-1).map(([x,y])=>[120+340*x,170-340*y]),.25);
    for (const [j,[x,y]] of cut.entries()) {
      const u=j/(cut.length-1);
      const [a,b]=path[Math.round(u*(path.length-1))];
      assert.ok(Math.hypot(a-x,b-y)<4,name+' at '+u);
    }
    const syllable=syllables.findIndex(s=>s.mark===mark);
    const text=syllables[syllable].text.replaceAll('’',"'");
    assert.equal(syllables[syllable].text.toLowerCase().replaceAll('’',"'"),sylls[i].label);
    assert.equal(MELODY[i],notes[sylls[i].note]);
    const seconds=strokeDuration(i+1);
    assert.ok(Math.abs(seconds-.008-Math.max(.44,to-from))<.002);
    const cue=butterflyFrame(i+1,seconds/2);
    assert.deepEqual(cue,{i,phase:.5,syllable:text});
    let last=-1;
    for (let j=0;j<seconds*144;j++) {
      const t=j/144, {phase}=butterflyFrame(i+1,t);
      assert.ok(phase>last && Math.abs(phase*seconds-t)<=1/288,name+' at '+t);
      last=phase;
    }
    assert.deepEqual(penStroke(butterflyFrame(i+1,0)),[stage.at(-1)[0]]);
    assert.deepEqual(penStroke(butterflyFrame(i+1,seconds)),stage.at(-1));
  }
  assert.equal(butterflyFrame(11,.1).syllable,'just');
  assert.ok(butterflyFrame(11,.1).phase>0);
  assert.deepEqual(padGlyph(strokes.length-1),IMAB);
});

test('a held step draws in time for its own climber and an airborne row cannot fill it',()=>{
  const run={startedAt:0,steps:[[0,3,600],[1,10,570]]};
  const me={alive:true};
  const stamp=(tick,seat=0,still=false)=>obbyObjective(run,seat,me,tick,still).butterfly;
  assert.equal(stamp(600).phase,0);
  assert.equal(stamp(600).i,2);
  assert.equal(stamp(600,1).i,9);
  assert.ok(stamp(600,1).phase>0);
  assert.ok(stamp(600+HZ/4).phase>0 && stamp(600+HZ/4).phase<1);
  assert.equal(stamp(601,0,true).phase,1);
  const before=stamp(630,1);
  run.steps[0][2]=null;
  assert.equal(stamp(630).phase,0);
  assert.deepEqual(stamp(630,1),before);
  run.steps[0]=[0,1,650];
  assert.equal(stamp(650).i,0);
  assert.equal(stamp(650).phase,0);
});

test('a snapshot from the old, longer course never sounds or draws a missing stone',()=>{
  const old={startedAt:0,steps:[[0,25,2],[1,3,3]]};
  assert.equal(obbyObjective(old,0,{alive:true}),null);
  assert.deepEqual(obbyTones(old,10).map(v=>v.key),['pad:3']);
});

test('each engraving is distinct, and two players sharing one pad hold one voice', () => {
  assert.notDeepEqual(IMAB,L8LY);
  const marks=STONES.map((s,i)=>JSON.stringify(padGlyph(i)));
  assert.equal(new Set(marks).size,STONES.length);
  const wire = new Obby(0).snapshot([]);
  const notes=[];
  const synth = {noise(){}, voice(hz){notes.push(hz);}};
  for (const stone of STONES) {
    wire.steps=[[0,stone.n,402],[1,stone.n,401]];
    const held=obbyTones(wire,420);
    assert.equal(held.length,1);
    assert.equal(held[0].frequency(),padHz(stone.n));
    assert.equal(held[0].x,stoneAt(stone,wire,420).x);
    notes.length=0;
    Sfx.prototype.obby.call(synth,'land',stone,stone.n);
    assert.equal(notes[0],held[0].frequency());
  }
  wire.steps=[[0,1,420],[1,2,430],[2,3,null]];
  assert.deepEqual(obbyTones(wire,445).map(v=>v.key),['pad:1','pad:2']);
  wire.steps=[[1,2,null]];
  assert.deepEqual(obbyTones(wire,446),[]);
});

test('the volume falls from the moving centre to every edge, including leaf and star notches',()=>{
  for (const stone of STONES) {
    const c=stoneAt(stone,{startedAt:30},512);
    assert.equal(padStrength(stone,c,c),1);
    let [a,b]=stone.outline.at(-1);
    for (const [x,z] of stone.outline) {
      for (const [u,v] of [[x,z],[(x+a)/2,(z+b)/2]]) {
        const hit=r=>padStrength(stone,c,{x:c.x+u*r,z:c.z+v*r});
        assert.equal(hit(.5),.64);
        assert.equal(hit(1),.28);
        assert.equal(hit(1.05),.28);
        assert.ok(hit(.2)>hit(.4) && hit(.6)>hit(.8));
      }
      a=x; b=z;
    }
  }
});

test('a moving stone remembers first contact until lift-off and shares the loudest held note',()=>{
  const run=new Obby(0), stone=STONES[17], seats=[{},{}];
  const snap=()=>run.snapshot(seats);
  const [dx,dz]=stone.outline[1];
  const put=(s,t,r)=>{
    const {x,y,z}=stoneAt(stone,run,t);
    s.player={alive:true,x:x+dx*r,y:y+CFG.eyeHeight,z:z+dz*r,onGround:true};
  };
  const step=tick=>run.step({seats,tick});
  put(seats[0],400,.5); step(400);
  assert.deepEqual(snap().steps,[[0,18,400,.64]]);
  const soft=obbyTones(snap(),400)[0].gain();
  put(seats[0],401,0); put(seats[1],401,0); step(401);
  assert.deepEqual(snap().steps,[[0,18,400,.64],[1,18,401]]);
  assert.equal(padVolume(snap(),18,400),.64);
  assert.equal(padVolume(snap(),18),1);
  assert.equal(soft,obbyTones(snap(),401)[0].gain()*.64);
  seats[1].player.onGround=false; step(402);
  assert.equal(padVolume(snap(),18),.64);
  assert.equal(padVolume(snap(),18,401),0);
  put(seats[1],412,.9); step(412);
  assert.equal(padVolume(snap(),18,412),.30);
  assert.equal(padVolume(snap(),18),.64);
});

test('the cone follows a moving pad only underfoot and stays still under reduced motion',()=>{
  const render=obbyStones(), run=new Obby(0).snapshot([]);
  const speakers=new Map([[18,{age:.33,level:.71}]]);
  run.steps=[[0,18,null]];
  const pressure=[];
  const draw=(t,still)=>render(()=>{},run,t,still,[],speakers,(...args)=>pressure.push(args));
  draw(420,true);
  draw(420,false);
  run.steps=[[0,18,420]];
  draw(420,true);
  assert.deepEqual(pressure,[]);
  draw(420,false);
  draw(438,false);
  assert.deepEqual(pressure,[420,438].map(t=>{
    const stone=STONES[17], {x,y,z}=stoneAt(stone,run,t);
    return [x,y,z,stone.radius,.71];
  }));
});

test('climbers keep their own step in air, extend the course and leave it to reset', () => {
  const {match,seat,visitor} = origin();
  const other = match.join();
  match.pressObby(seat);
  const run = match.obby, expiry = run.until;
  match.tick = expiry-5*HZ;
  for (const [i,s] of [visitor,match.seats[other]].entries()) {
    const {x,y,z} = stoneAt(STONES[i+2],run,match.tick);
    Object.assign(s.player,{x,y:y+CFG.eyeHeight,z,onGround:true});
  }
  run.step(match);
  assert.ok(run.until>expiry);
  assert.deepEqual(match.snapshot().obby.steps,[[seat,3,match.tick],[other,4,match.tick]]);
  visitor.player.onGround=false;
  run.step(match);
  assert.equal(obbyStep(match.snapshot().obby,seat),3);
  assert.deepEqual([...heldPads(match.snapshot().obby).keys()],[4]);
  Object.assign(visitor.player,start);
  run.step(match);
  assert.deepEqual(match.snapshot().obby.steps,[[other,4,match.tick]]);
  match.leave(other);
  assert.equal(match.join(),other);
  assert.equal(obbyStep(match.snapshot().obby,other),0);
  match.tick=run.until-1;
  match.step();
  assert.ok(!match.snapshot().obby);
  assert.ok(!match.walls.some(b=>b.obby));
  assert.equal(match.pressObby(seat),true);
});

test('a shared 30 second idle clock restarts on the last foot off, then folds from the top',()=>{
  const {match,seat,visitor}=origin();
  const other=match.join(), partner=match.seats[other];
  assert.equal(obbyResetSeconds(null,match.tick),null);
  assert.ok(match.pressObby(seat));
  const run=match.obby, opened=run.startedAt;
  const wire=()=>run.snapshot(match.seats);
  const step=t=>{match.tick=t;run.step(match);return obbyResetSeconds(wire(),t);};
  const stand=(s,i,t)=> {
    const {x,y,z}=stoneAt(STONES[i],run,t);
    Object.assign(s.player,{x,y:y+CFG.eyeHeight,z,onGround:true,skyEntry:false,obbyRide:undefined});
  };
  const off=s=>Object.assign(s.player,{x:0,y:CFG.eyeHeight,z:0,onGround:true,obbyRide:undefined});
  assert.equal(step(opened),30);
  assert.equal(step(opened+25*HZ),5);
  const near=opened+30*HZ-1;
  assert.equal(step(near),1);
  assert.equal(settledStones(wire(),near),STONES.length);
  stand(visitor,0,near);
  assert.equal(step(near),null);
  // A jump keeps the climber's progress but never holds a note or flashes the timer.
  visitor.player.onGround=false;
  assert.equal(step(near+1),null);
  assert.equal(heldPads(wire()).size,0);
  stand(visitor,1,near+32);
  stand(partner,2,near+32);
  assert.equal(step(near+32),null);
  off(visitor);
  for(let i=33;i<=40*HZ;i++) {
    stand(partner,2,near+i);
    assert.equal(step(near+i),null);
    assert.equal(settledStones(wire(),match.tick),STONES.length);
  }
  const last=match.tick;
  match.leave(other);
  assert.equal(step(last+1),30);
  const late=JSON.parse(JSON.stringify(wire()));
  for(let i=1;i<=30;i++) {
    const t=last+i*HZ;
    assert.equal(step(t),30-i);
    assert.equal(obbyResetSeconds(late,t),30-i);
    assert.equal(settledStones(late,t),STONES.length);
  }
  assert.equal(settledStones(wire(),match.tick+1),STONES.length-1);
  assert.equal(obbyResetSeconds(wire(),run.until-1),0);
  match.tick=run.until-1;
  match.step();
  assert.equal(match.obby,null);
  assert.ok(!match.walls.some(w=>w.obby));
  Object.assign(visitor.player,{...start,skyEntry:false});
  assert.ok(match.pressObby(seat));
  assert.equal(obbyResetSeconds(match.snapshot().obby,match.tick),30);
});

test('a held button changes meaning on boarding, handing over and riding the ferry',()=>{
  for (const [input,keys] of [['pad',['A','B']],['keys',['Space','ShiftLeft']]]) {
    const memory={};
    const actions=campfire=>heldControlHints(memory,1,input,keys,{campfire}).map(r=>r.action);
    assert.deepEqual(actions(),['jump','duck']);
    assert.deepEqual(actions('pilot'),['brake','step off']);
    assert.deepEqual(actions('passenger'),['step off']);
    assert.deepEqual(actions('ferry'),[]);
    assert.deepEqual(actions(),['jump','duck']);
  }
});

test('the wall action switches between raise and serve, the obby needs no launch countdown', () => {
  assert.match(obbyHint('keys'),/\{F\}/);
  assert.match(obbyHint('touch'),/Tap/);
  assert.match(obbyHint('pad'),/RT/);
  for (const input of ['keys','touch','pad']) assert.match(obbyHint(input,'wings'),/take wings/);
  const state = {};
  const hints = context => heldControlHints(state,1,'pad',['RT'],context).map(r=>r.action);
  assert.deepEqual(hints({obby:true}),['raise']);
  assert.deepEqual(hints({obby:'wings'}),['take']);
  assert.deepEqual(hints({soccer:true}),['serve']);
  const wire = {steps:[[0,STONES.length],[1,1]]}, p = {alive:true,x:0,z:0,y:CFG.eyeHeight};
  assert.equal(obbyObjective(wire,2,p),null);
  assert.equal(obbyObjective(wire,2,{...p,...start}).progress,'0/'+STONES.length);
  assert.equal(obbyObjective(wire,1,p).progress,'1/'+STONES.length);
  const objective = obbyObjective(wire,0,p);
  assert.ok(objective.won && objective.action==='Summit');
  const display = schemeDisplay({...objective,width:400,height:100,unit:1});
  assert.ok(!display.digit);
  assert.equal(display.theme.icon,'butterfly');
});
