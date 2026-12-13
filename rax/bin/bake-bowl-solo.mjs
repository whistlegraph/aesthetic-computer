// Regenerate the mono soundtrack from the same samples used to bake each singer's film.
import {writeFile} from 'node:fs/promises';
import {renderSlice,sliceScore} from '../../system/public/aesthetic.computer/lib/synth-slices.mjs';
import {singers} from '../bowl-tablet.mjs';
const rate=48000, frames=8*rate, wav=Buffer.alloc(44+frames*2);
wav.write('RIFF'); wav.writeUInt32LE(wav.length-8,4); wav.write('WAVEfmt ',8);
wav.writeUInt32LE(16,16); wav.writeUInt16LE(1,20); wav.writeUInt16LE(1,22);
wav.writeUInt32LE(rate,24); wav.writeUInt32LE(rate*2,28); wav.writeUInt16LE(2,32);
wav.writeUInt16LE(16,34); wav.write('data',36); wav.writeUInt32LE(frames*2,40);
const pcm = new Int16Array(frames);
for (const singer of singers) {
  renderSlice(sliceScore[singer],pcm,rate);
  for(let i=0;i<frames;i++)wav.writeInt16LE(pcm[i],44+i*2);
  await writeFile(new URL('../sounds/silver-room-'+singer+'.wav',import.meta.url),wav);
}
