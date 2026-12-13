// Four bars of the Night Relay bag scores, cut in two-beat cells at 120 BPM.
import {writeFile} from 'node:fs/promises';
import {sliceScore, renderSlice} from '../../system/public/aesthetic.computer/lib/synth-slices.mjs';

const drums = ['thud','rim','dust','tick','thud','drag','rim','roll'];
const bass = ['silt','silt','loam','mote','silt','rill','mote','rill'];
const rate = 32000, bytes = drums.length * rate * 2;
const wave = Buffer.alloc(44 + bytes);
wave.write('RIFF'); wave.writeUInt32LE(bytes + 36,4); wave.write('WAVEfmt ',8);
wave.writeUInt32LE(16,16); wave.writeUInt16LE(1,20); wave.writeUInt16LE(1,22);
wave.writeUInt32LE(rate,24); wave.writeUInt32LE(rate * 2,28);
wave.writeUInt16LE(2,32); wave.writeUInt16LE(16,34); wave.write('data',36); wave.writeUInt32LE(bytes,40);
for (let cell = 0; cell < drums.length; cell++) {
  const beat = new Int16Array(rate), low = new Int16Array(rate);
  renderSlice(sliceScore[drums[cell]],beat,rate);
  renderSlice(sliceScore[bass[cell]],low,rate);
  for (let i=0; i<rate; i++) wave.writeInt16LE(Math.round(.63*beat[i]+.36*low[i]),44+2*(cell*rate+i));
}
await writeFile(new URL('./bowl-groove.wav',import.meta.url),wave);
