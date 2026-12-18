import {test} from 'node:test';
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {scripts,chapter,caption,radio,slotSeconds,sounds,effectSeconds} from '../pieces/rail-radio.mjs';
import {rides,controls,targets,fresh,start,tick,duration} from '../pieces/rail-rules.mjs';
import * as cop from '../pieces/cop.mjs';
import * as rail from '../pieces/rail-game.mjs';

test('the seven original shooters have distinct reels, readable branches and three endings',async()=>{
  const sizes=new Set(), spoken=new Set();
  for (const [slug,lines] of Object.entries(scripts)) {
    assert.equal(lines.length,8);
    assert.equal(new Set(lines).size,8);
    for(const line of lines) {
      assert.ok(line.length<=17 && /^[a-z !]+$/i.test(line),line);
      assert.ok(!spoken.has(line)); spoken.add(line);
    }
    const mp3=await readFile(new URL('../sounds/rail/'+slug+'.mp3',import.meta.url));
    assert.ok(mp3.length>90000 && mp3.length<160000);
    sizes.add(mp3.subarray(5000,5100).toString('base64'));
    const g={slug,frame:960,mode:'ride'};
    assert.equal(caption(g),lines[3]);
    g.ahead=true;
    assert.equal(caption(g),lines[2]);
    g.frame+=120;
    assert.equal(chapter(g),-1);
    g.mode=slug==='cop'?'finish':'lose'; g.hits=0;
    assert.equal(caption(g),lines[6]);
    g.mode=slug==='cop'?'finish':'win'; g.hits=18; g.misses=1;
    assert.equal(caption(g),lines[5]);
    g.hits=24; g.misses=0;
    assert.equal(caption(g),lines[7]);
  }
  assert.equal(sizes.size,7);
});
test('one cue per beat and no repeat on the results or title screen',()=>{
  for(const slug of Object.keys(scripts)) {
    const player=slug==='cop' ? cop : rail;
    const lines=[], effects=[], keys=[];
    const api={manifest:{slug},tone(){},keys:()=>keys,pointer:()=>({active:false}),
      view:()=>({width:1080,height:1080}),pad:()=>({down:[]}),
      sample(path,offset,seconds,level) {
        assert.equal(path,'radio.mp3');
        assert.ok(level>0 && level<=.7);
        if(seconds===slotSeconds) lines.push(offset/seconds);
        else {
          assert.equal(seconds,effectSeconds);
          const effect=sounds[(offset-8*slotSeconds)/effectSeconds];
          assert.ok(effect);
          effects.push(effect);
        }
      },
    };
    const g=player.boot(api);
    player.sim(api);
    assert.deepEqual(lines,[]);
    keys.push('Space'); player.sim(api); player.sim(api);
    keys.length=0;
    for(let i=0;i<2100;i++) player.sim(api);
    assert.deepEqual(lines,[0,1,3,4,6],slug);
    assert.ok(effects.includes('fire'));
    assert.ok(effects.includes('miss') || effects.includes('danger'));
    assert.doesNotThrow(()=>radio({},g));
    keys.push('Space'); player.sim(api);
    assert.equal(lines.at(-1),0);
  }
});
test('foley keeps exactly the same outcomes through a full run with scored and missed shots',()=>{
  for(const {slug} of rides) {
    const local=fresh(slug), server=fresh(slug), sounds=[];
    start(local); start(server);
    const input={keys:[],pad:{down:[]},pointer:{active:false}};
    for(let frame=1;frame<=duration;frame++) {
      const list=targets(local,frame);
      const d=list.find(d=>!d.skull && !d.selected && d.open!==false &&
        (slug!=='sock-hop'||list.filter(x=>x.pattern===d.pattern).length===2));
      if(d) {
        local.x=server.x=Math.round(d.x); local.y=server.y=Math.round(d.y);
      }
      const down=!!d && frame<duration*.8;
      input.keys=down?['Space']:[];
      controls(local,input,()=>{},cue=>sounds.push(cue));
      tick(server,down);
    }
    for(const key of ['mode','frame','score','hits','misses','fired','ahead','done','combo','best'])
      assert.equal(local[key],server[key],slug+' '+key);
    assert.ok(sounds.includes('hit'),slug);
    if (['egg-moon','floss-boss','sock-hop'].includes(slug)) assert.ok(sounds.includes('contact'),slug);
  }
});
