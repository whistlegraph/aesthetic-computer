import {test} from 'node:test';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {readFile} from 'node:fs/promises';
import {validateGame} from '../../system/public/oskie/format.mjs';
import {createRaxServer} from '../server.mjs';
import {OSKIE_PANEL} from '../bowl-walk.mjs';
import {wideScreen} from '../pieces/oskie-panel.mjs';
import {boot,sim,paint,targets,duration} from '../pieces/cop.mjs';

function player(){
  const pen={active:false,down:false,x:0,y:0}, keys=[], sounds=[];
  const pad={down:[],leftX:0,leftY:0,rightX:0,rightY:0};
  const view={width:1080,height:1080};
  let draws=0;
  const draw=(...args)=>{assert.ok(args.every(Number.isFinite));draws++;};
  const api={view:()=>view,pointer:()=>pen,keys:()=>keys,pad:()=>pad,
    wipe:draw,box:draw,circle:draw,line:draw,triangle:draw,tone:(...args)=>sounds.push(args)};
  return {game:boot(),pen,keys,sounds,pad,view,step:()=>sim(api),
    tap:()=>{pen.active=pen.down=true;sim(api);pen.down=false;sim(api);},
    aim:({x,y})=>Object.assign(pen,{active:true,x:(view.width-1080)/2+x*1080/256,y:y*1080/256}),
    draw:(alpha=1)=>{draws=0;paint(api,alpha);assert.ok(draws>100);}};
}

test('all 24 drones, including the nearest hit area of each, stay inside the beveled stone',()=>{
  const seen=new Set();
  for(let t=0;t<duration;t++) for(const {x,y,r,id} of targets(t,0)) {
    seen.add(id);
    for(const dy of [-r,0,r]) for(const dx of [-r,r]) assert.ok(OSKIE_PANEL.contains(x+dx,y+dy));
  }
  assert.equal(seen.size,24);
  assert.equal(duration,60*33);
});

test('the wide cartridge and the COP sight stay inside the angled edges on every row',()=>{
  const v=wideScreen;
  assert.equal(v.width/v.height,16/9);
  for (let y=v.y-1;y<=v.y+v.height;y++)
    for (const x of [v.x-1,v.x+v.width]) assert.ok(OSKIE_PANEL.contains(x,y));
  const {game,aim,step}=player();
  for(let y=0;y<256;y++) for (const x of [0,255]) {
    aim({x,y});
    step();
    for (const d of [-9,9]) {
      assert.ok(OSKIE_PANEL.contains(game.x+d,game.y));
      assert.ok(OSKIE_PANEL.contains(game.x,game.y+d));
    }
  }
});

test('a precise run scores each drone once, ends after 33 seconds and keeps the best on replay',()=>{
  const {game,view,step,tap,aim,draw,sounds,pen}=player();
  assert.equal(game.mode,'ready');
  draw();
  for(let i=0;i<17;i++) step();
  assert.equal(game.frame,0);
  view.width=1920;
  tap();
  assert.equal(game.mode,'ride');
  for(let i=game.frame;i<duration;i++){
    const [d]=targets(i+1,game.broken);
    pen.down=!!d;
    if (d) aim(d);
    step();
    if (i%55===0) draw(.5);
  }
  draw();
  assert.equal(game.mode,'finish');
  assert.equal(game.hits,24);
  assert.equal(game.fired,24);
  assert.equal(game.score,11000);
  assert.equal(game.best,game.score);
  assert.equal(game.combo,5);
  assert.equal(game.bursts.length,0);
  assert.ok(sounds.every(([hz,seconds])=>hz>20 && hz<20000 && seconds>0 && seconds<1));
  tap();
  assert.equal(game.mode,'ride');
  assert.equal(game.hits,0);
  assert.equal(game.score,0);
  assert.equal(game.best,11000);
});

test('an escaped drone breaks a streak, holding the trigger cannot restart and releasing lets the pad play again',()=>{
  const {game,step,keys,aim,pad,pen,draw}=player();
  keys.push('Space','ArrowLeft');
  step();
  keys.length=0;
  assert.ok(game.x<128);
  for(let i=0;i<12;i++) step();
  aim(targets(13,0)[0]);
  pen.down=true;
  step();
  assert.equal(game.combo,1);
  aim({x:80,y:155});
  for(let i=0;i<duration;i++) step();
  assert.equal(game.mode,'finish');
  assert.equal(game.combo,0);
  assert.equal(game.score,100);
  assert.ok(game.missed>0);
  assert.ok(game.fired<=Math.ceil(duration/8));
  pen.down=false;
  step();
  pad.down=['RightTrigger'];
  pad.leftX=1;
  pad.rightY=.75;
  step();
  assert.equal(game.mode,'ride');
  assert.ok(game.x>80 && game.y<155);
  draw();
});

test('the room serves the tested source for its portable games',async t=>{
  const app=createRaxServer({guests:true});
  t.after(async()=>app.close());
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  for (const slug of ['cop','bell-garden','island-crisis','flower-eater']) {
    const page=await fetch(base+'/~'+slug,{method:'HEAD'});
    assert.equal(page.status,200);
    const response=await fetch(base+'/oskie/examples/'+slug+'.oskie');
    assert.equal(response.status,200);
    assert.match(response.headers.get('content-type'),/oskie/);
    const bundle=validateGame(await response.json());
    assert.equal(bundle.manifest.slug,slug);
    if (slug==='flower-eater') {
      assert.equal(bundle.manifest.runtime,'ac-game-1');
      assert.equal(bundle.files['radio.mp3'].type,'audio/mpeg');
      const sim=new URL('../../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs',import.meta.url);
      assert.equal(bundle.files['meadow.mjs'].text,await readFile(sim,'utf8'));
    }
    if(slug==='cop') {
      assert.equal(bundle.manifest.runtime,'ac-game-1');
      assert.equal(bundle.files['radio.mp3'].type,'audio/mpeg');
      assert.ok(bundle.files['rail-radio.mjs'].text);
      assert.equal(bundle.files[bundle.manifest.entry].text,await readFile(new URL('../pieces/cop.mjs',import.meta.url),'utf8'));
    }
  }
});
