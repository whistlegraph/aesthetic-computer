import test from 'node:test';
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {waveformClip} from '../bowl-groove.mjs';
import {Builders} from '../builders.mjs';
import {wingsFor,phonesFor} from '../armory.mjs';
import {STAGE} from '../world.mjs';

test('the groove scope tracks the signed PCM under the playhead', async () => {
  const file=await readFile(new URL('../sounds/bowl-groove.wav',import.meta.url));
  const rate=file.readUInt32LE(24), samples=new Int16Array(file.buffer,file.byteOffset+44,(file.length-44)/2);
  assert.equal(samples.length/rate,8);
  const clip=waveformClip(samples,rate), pixels=new Uint8Array(clip.width*clip.height*4);
  for(const time of [.25,2.5,7.75]) {
    clip.decode(clip.indexAt(time),pixels);
    for(const x of [24,97,150,200]) {
      const start=time*rate+(x-128)*16;
      const top=51-Math.round(Math.max(0,...samples.subarray(start,start+16))*53/32768);
      const at=4*(top*clip.width+x);
      assert.equal(pixels[at],x<128?255:69);
      assert.equal(pixels[at-4*clip.width],x%16===0?38:19);
    }
  }
});

test('restoring a published wearable preserves both its source and its equip slot', async t => {
  for(const item of [wingsFor(STAGE)[0],phonesFor(STAGE)[0]]) {
    const {code,geometry}=item;
    assert.equal(item.first,'$'+code);
    let added, stored;
    const store={historyEntry:()=>null,stored:()=>[],commit:async(job,shape)=>{
      added={kind:job.item,source:shape.source};return {id:job.objectId,version:1};
    },setCode:async(_room,_id,_version,saved)=>{stored=saved;}};
    const request=t.mock.method(globalThis,'fetch',async()=>Response.json({source:geometry.source}));
    const builds=new Builders({rooms:new Map(),store,send(){}});
    await builds.restore({},'studio','performer',0,code,undefined,{x:0,z:0,yaw:0});
    request.mock.restore();
    assert.deepEqual(added,{kind:item.item,source:geometry.source});
    assert.equal(stored,code);
  }
});
