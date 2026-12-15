// Send mono blocks off the audio thread. No output feeds back to the speakers.
class MicInput extends AudioWorkletProcessor {
  block = new Float32Array(2048);
  offset = 0;

  process([channels]) {
    const mono = channels[0];
    if (!mono) return true;
    for (let i = 0; i < mono.length; i++) {
      this.block[this.offset++] = mono[i];
      if (this.offset === this.block.length) {
        this.port.postMessage(this.block, [this.block.buffer]);
        this.block = new Float32Array(2048);
        this.offset = 0;
      }
    }
    return true;
  }
}
registerProcessor('rax-mic', MicInput);
