// Each singer has its own transport head. Moving pitch leaves that head on the score.
import { TapeStretch } from './tape-stretch.mjs';
import { TIME_DAMPING, TIME_STIFFNESS } from './scratch-physics.mjs';

class TabletVoice extends AudioWorkletProcessor {
  constructor() {
    super();
    this.pitch = this.target = this.velocity = 0;
    this.smooth = 1 - Math.exp(-1 / (.003 * sampleRate));
    this.fadeLength = Math.ceil(.006 * sampleRate);
    this.fade = 0;
    this.last = this.before = 0;
    this.port.onmessage = ({data}) => {
      if (data.type === 'stop') { this.closed = true; return; }
      if (data.pcm) {
        this.pcm = data.pcm;
        this.hz = data.hz;
        this.stretch = new TapeStretch(sampleRate,this.hz);
      }
      if (data.type === 'seek' && this.pcm) {
        this.head = (data.offset + Math.max(0,currentTime-data.at))*this.hz;
        this.head %= this.pcm.length;
        this.stretch.reset();
        this.before = this.last;
        this.fade = this.fadeLength;
      }
      this.releasing = data.type === 'release';
      this.target = this.releasing ? 0 : data.octaves;
      this.velocity = 0;
    };
  }
  process(_inputs, outputs) {
    if (this.closed) return false;
    if (!this.pcm) return true;
    const out = outputs[0][0], step = this.hz/sampleRate;
    for (let i=0;i<out.length;i++) {
      if (this.releasing) {
        this.velocity += (-TIME_STIFFNESS*this.pitch - TIME_DAMPING*this.velocity)/sampleRate;
        this.pitch += this.velocity/sampleRate;
        if (Math.abs(this.pitch)<.0001 && Math.abs(this.velocity)<.005) {
          this.pitch = this.velocity = 0; this.releasing = false;
        }
      } else this.pitch += (this.target-this.pitch)*this.smooth;
      let value=this.stretch.read(this.pcm,this.head,step,2**this.pitch);
      if (this.fade) value += (this.before-value)*this.fade--/this.fadeLength;
      out[i] = this.last = value;
      this.head += step;
      if(this.head>=this.pcm.length)this.head-=this.pcm.length;
    }
    return true;
  }
}
registerProcessor('rax-tablet-voice',TabletVoice);
