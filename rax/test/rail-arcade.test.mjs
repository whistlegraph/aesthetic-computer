import {test} from 'node:test';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {readFile} from 'node:fs/promises';
import {validateGame} from '../../system/public/oskie/format.mjs';
import {createRaxServer} from '../server.mjs';
import {cabinets,cabinetAt,cabinetFor,railGlass,railCases} from '../rail-bank.mjs';
import {bowlLevel,DRAIN_AT} from '../bowl-ship.mjs';
import {createPanels,panelAxes,panelHit} from '../panel.mjs';
import {railArcade} from '../rail-arcade.mjs';
import {guestLenses} from '../flyover.mjs';
import {dockPose} from '../dock.mjs';
import {rides,fresh,start,tick,targets,controls,duration,resultTicks,cooldown} from '../pieces/rail-rules.mjs';
import {boot,paint,sim} from '../pieces/rail-game.mjs';

test('the jukebox retries a lost ride subscription and stops on exit',()=>{
  const requests=[];
  const arcade=railArcade({panels:createPanels(),send:data=>requests.push(data)});
  arcade.tick(0);
  arcade.tick(500);
  assert.deepEqual(requests,[{type:'rail-watch',on:true}]);
  arcade.tick(1000);
  assert.equal(requests.length,2);
  arcade.receive({type:'rail-boards',rows:{}});
  arcade.tick(2500);
  assert.equal(requests.length,2);
  arcade.pause();
  arcade.pause();
  assert.deepEqual(requests.slice(2),[{type:'rail-watch',on:false}]);
  arcade.tick(3000);
  assert.deepEqual(requests[3],{type:'rail-watch',on:true});
});

function enter(slug) {
  const g=fresh(slug);
  start(g);
  return g;
}
function aim(g,when,select=list=>list[0]) {
  while (g.frame<when-1) tick(g,false);
  const d=select(targets(g,when));
  assert.ok(d);
  g.x=Math.round(d.x);
  g.y=Math.round(d.y);
  tick(g,true);
}

test('each ride can be cleared with a stick, including 600 ms to notice each wave',()=>{
  for (const ride of rides) {
    const g=fresh(ride.slug), pad={down:['RightTrigger']};
    const step=()=>controls(g,{keys:[],pad,pointer:{active:false}});
    step();
    for (let i=1;i<=duration;i++) {
      const list=targets(g,i);
      const d=list.find(d=>d.age>=36 && !d.skull && !d.selected &&
        (ride.slug!=='sock-hop' || list.filter(x=>x.pattern===d.pattern).length===2));
      const steer=n=>Math.abs(n)>2 ? Math.sign(n) : 0;
      pad.leftX=d ? steer(d.x-g.x) : 0;
      pad.leftY=d ? steer(g.y-d.y) : 0;
      pad.down=d && d.open!==false && Math.hypot(d.x-g.x,d.y-g.y)<.9*d.r ? ['RightTrigger'] : [];
      step();
      if (i<duration) assert.equal(g.mode,'ride');
    }
    assert.equal(g.mode,'win',ride.title);
    assert.equal(g.hits,ride.waves,ride.title);
    assert.equal(g.hits+g.misses,ride.waves);
    assert.ok(g.score>5000);
    assert.equal(g.best,g.score);
  }
});

test('each cartridge draws the rail, loses, shows the board, then waits for a new press',()=>{
  const pen={x:0,y:0,active:true,down:false};
  let draws=0;
  function draw(...args) {assert.ok(args.every(Number.isFinite)); draws++;}
  for (const {slug,waves} of rides) {
    const api={manifest:{slug},view:()=>({width:1920,height:1080}),keys:()=>[],pad:()=>null,pointer:()=>pen,
      wipe:draw,box:draw,circle:draw,line:draw,triangle:draw,tone:draw};
    const g=boot(api);
    const check=alpha=>{draws=0;paint(api,alpha);assert.ok(draws>100,slug);};
    Object.assign(pen,{x:0,y:0,down:false});
    sim(api); check();
    assert.equal(g.mode,'ready');
    pen.down=true;
    sim(api);
    for (let i=0;i<duration;i++) {
      sim(api);
      if (!(i%31)) check(.25);
    }
    assert.equal(g.mode,'lose',slug);
    assert.equal(g.hits,0);
    assert.equal(g.misses,waves);
    check();
    for (let i=0;i<resultTicks+100;i++) sim(api);
    assert.equal(g.mode,'board');
    check();
    pen.down=false; sim(api);
    Object.assign(pen,{down:true,x:960,y:540}); sim(api);
    assert.deepEqual([g.mode,g.frame,g.x,g.y],['ride',0,128,128]);
  }
});

test('the hold must stay on one bug and releasing it too long loses the drill charge',()=>{
  const g=enter('floss-boss');
  aim(g,15);
  aim(g,15+cooldown);
  assert.equal(g.charge,2);
  aim(g,42);
  assert.equal(g.charge,1);
  aim(g,51);
  aim(g,60);
  assert.equal(g.hits,1);
  assert.equal(targets(g).length,0);
});

test('two eggs can be open at once and a yolk needs a second, displaced shot',()=>{
  const g=enter('egg-moon');
  let t=15;
  while (targets(g,t).length<2) t++;
  aim(g,t);
  aim(g,t+cooldown,list=>list[1]);
  assert.ok(targets(g).every(d=>d.yolk));
  aim(g,t+cooldown*2);
  aim(g,t+cooldown*3);
  assert.equal(g.hits,2);
});

test('picking the odd sock clears the pair, selecting the same one twice never scores',()=>{
  const g=enter('sock-hop');
  aim(g,15);
  aim(g,24);
  assert.equal(g.hits,0);
  assert.equal(g.pick,0);
  aim(g,33,list=>list[2]);
  assert.equal(g.mark,-1);
  assert.equal(g.flash.word,'ODD');
  aim(g,42);
  aim(g,51,list=>list[1]);
  assert.equal(g.hits,1);
});

test('frogs reward the beat and refuse a closed mouth',()=>{
  const g=enter('croak'), late=enter('croak');
  aim(g,10);
  assert.equal(g.flash.word,'WAIT');
  aim(g,37);
  aim(late,51);
  assert.equal(g.score-late.score,50);
});

test('the red skull can only charge a penalty once and never awards a letter',()=>{
  const g=enter('ghost-post');
  aim(g,15);
  const points=g.score;
  const skull=list=>list.find(d=>d.skull);
  aim(g,156,skull);
  aim(g,165,skull);
  assert.equal(points-g.score,150);
  assert.equal(g.hits,1);
  assert.equal(g.combo,0);
});

test('a beam can be cut anywhere along its length, with a bonus for the centre',()=>{
  const g=enter('cow-tow'), centre=enter('cow-tow');
  aim(g,15,([d])=>({...d,y:d.y+d.beam-2}));
  aim(centre,15);
  assert.equal(g.hits,1);
  assert.equal(centre.score-g.score,25);
});

test('only glazed screens compensate for glow, keeping snow below clipping',()=>{
  for (const {face,ride} of cabinets) {
    for (const glaze of [false,true]) {
      railGlass((a,b,c,white)=>{
        const level=white&255;
        assert.equal(white,level*0x010101);
        if (!glaze) assert.equal(level,255);
        else if (ride.slug==='sock-hop') assert.ok(level*1.30<255 && level*1.30>230);
        else assert.ok(level>200 && level<255);
      },face,13,glaze);
    }
  }
});

test('cabinet glass, hit plane, dock and gold spectator lens agree above the waterline',()=>{
  assert.equal(new Set(cabinets.map(c=>c.face.id)).size,6);
  let previous;
  const high=bowlLevel(DRAIN_AT);
  railCases({quad:(a,b,c,d)=>assert.ok([a,b,c,d].every(p=>p[1]>high))});
  for (const {face,ride} of cabinets) {
    const id='panel:'+face.id;
    assert.equal(cabinetAt(id),cabinetFor(ride.slug));
    if (previous) assert.equal(Math.hypot(previous.x-face.x,previous.z-face.z),0);
    previous=face;
    const {through:[x,y,z]}=panelAxes(face);
    const eye={x:face.x-x,y:face.y-y,z:face.z-z};
    const hit=panelHit(face,eye,{x,y,z});
    assert.ok(Math.hypot(hit.x-128,hit.y-128)<1e-7);
    assert.equal(face.contains(1,1),false);
    let triangles=0;
    railGlass((a,b,c,col,{uv})=>{
      assert.ok([a,b,c].every(p=>p[1]>high));
      const halfway=b.map((n,i)=>(n+a[i])/2);
      const point=panelHit(face,{x:halfway[0]-x,y:halfway[1]-y,z:halfway[2]-z},{x,y,z});
      const expected=uv[1].map(t=>64+(t*256-.5)*128/255);
      assert.ok(Math.hypot(point.x-expected[0],point.y-expected[1])<1e-7);
      triangles++;
    },face,13);
    assert.equal(triangles,8);
    const member={seat:1,screenFocus:{id,zoom:1,peekX:0,peekY:0}};
    const [lens]=guestLenses([member,{seat:-1,guestView:{subject:1,mode:'orbit'}}],()=>({alive:true}),2,16);
    const dock=dockPose(face,{sx:1,sy:1});
    for (const k of ['x','y','z','yaw','pitch']) assert.equal(lens[k],dock[k]);
  }
});

test('the server packages all six games from their tested source in a stable order',async t=>{
  const app=createRaxServer({guests:true});
  t.after(()=>app.close());
  await app.ready;
  app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  for (const {slug,title} of rides) {
    const url='http://127.0.0.1:'+app.server.address().port+'/oskie/examples/'+slug+'.oskie';
    const response=await fetch(url);
    assert.match(response.headers.get('content-type'),/application\/vnd.aesthetic.oskie\+json/);
    const file=await response.text();
    assert.equal(await (await fetch(url)).text(),file);
    const {manifest,files}=validateGame(JSON.parse(file));
    assert.deepEqual([manifest.slug,manifest.title,manifest.runtime],[slug,title,'ac-game-1']);
    assert.equal(Object.keys(files).length,8);
    assert.equal(files['radio.mp3'].type,'audio/mpeg');
    assert.deepEqual(Buffer.from(files['radio.mp3'].base64,'base64'),
      await readFile(new URL('../sounds/rail/'+slug+'.mp3',import.meta.url)));
    for (const [name,source] of Object.entries(files)) {
      if (name==='radio.mp3') continue;
      const local=name===manifest.entry ? 'rail-game.mjs' : name;
      assert.equal(source.text,await readFile(new URL('../pieces/'+local,import.meta.url),'utf8'));
    }
  }
});
