// A viewer's words stay inside Rax. eSpeak NG writes mono PCM to a pipe.
// No account lookup, recorded player voice, public archive or paid API.
import { execFile } from 'node:child_process';
import { existsSync } from 'node:fs';

const variants = ['f2', 'm3', 'm1', 'f3', 'm4', 'f4', 'm2', 'f1'];
const rate = 22050;
function synthesize(bin, text, spec, signal) {
  return new Promise((resolve, reject) => {
    const child = execFile(bin, ['--stdout', '--stdin', '-b', '1', '-v', 'en-us+' + variants[spec.voice],
      '-p', String(spec.pitch), '-s', String(spec.speed), '-z'],
    { encoding: 'buffer', signal, timeout: 2000, maxBuffer: 900000 }, (error, wav) => {
      if (error) return reject(error);
      if (wav.length <= 44 || wav.length % 2 || wav.toString('ascii', 0, 4) !== 'RIFF' ||
          wav.toString('ascii', 8, 16) !== 'WAVEfmt ' || wav.toString('ascii', 36, 40) !== 'data' ||
          wav.readUInt32LE(20) !== 0x00010001 || wav.readUInt32LE(24) !== rate || wav.readUInt16LE(34) !== 16)
        return reject(Error('Unexpected comment audio'));
      resolve(wav);
    });
    child.stdin?.on('error', () => {});
    child.stdin?.end(text);
  });
}

const privateBin = '/opt/rax-voice/bin/espeak-ng';
export function localComments(bin = process.env.RAX_ESPEAK || (existsSync(privateBin) ? privateBin : '/usr/bin/espeak-ng')) {
  if (!existsSync(bin)) return null;
  return async (spec, audio, signal) => {
    const [tag, body] = await Promise.all([
      synthesize(bin, (spec.tag || 'Viewer') + ' says,', spec, signal),
      synthesize(bin, spec.text, spec, signal),
    ]);
    const bytes = Buffer.concat([tag, Buffer.alloc(2 * Math.floor(rate * .1)), body.subarray(44)]);
    // stdout uses an unbounded WAV header. Set the actual sizes for WebKit.
    bytes.writeUInt32LE(bytes.length - 8, 4);
    bytes.writeUInt32LE(bytes.length - 44, 40);
    const duration = (bytes.length - 44) / (2 * rate);
    const start = (bytes.length - body.length) / (2 * rate);
    // Keep the name out of the word indices used to highlight chat. eSpeak's
    // CLI has no word clock, so apportion just the body by word length.
    const tokens = spec.text.split(' ');
    const weights = tokens.map(w => 2 + Math.min(16, Array.from(w).length));
    const step = (duration - start) / weights.reduce((a, b) => a + b);
    let end = start;
    const words = tokens.map((w, i) => {
      const s = end;
      end += weights[i] * step;
      return { w, s, e: end };
    });
    return { bytes, voice: { audio, duration, words } };
  };
}
