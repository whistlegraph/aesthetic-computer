// The two sheets are sampled at 30 Hz. Ask for the next sample while this
// one is being drawn. A missed deadline always uses the ordinary renderer.
export class BowlSampler {
  constructor(start = () => new Worker(new URL('./bowl-worker.mjs', import.meta.url), { type: 'module' })) {
    this.start = start;
  }

  sample(tick, ocean, second, wake, poseTime) {
    if (this.failed) return;
    if (tick === this.tick) return this.current;
    this.tick = tick;
    try {
      if (!this.worker) {
        const worker = this.worker = this.start();
        worker.onmessage = ({data}) => {
          if (worker !== this.worker) return;
          this.ready = data;
          this.busy = false;
        };
        worker.onerror = worker.onmessageerror = () => this.destroy();
      }
      // Two sets of buffers trade places. Only give back the one whose
      // last draw has already been submitted. Never queue behind a slow job.
      const spare = this.current?.buffers;
      this.current = undefined;
      if (this.busy) return;
      const result = this.ready;
      this.ready = null;
      if (result?.tick === tick && result.second === second) this.current = result;
      const buffers = spare ?? (this.current ? undefined : result?.buffers);
      this.busy = true;
      this.worker.postMessage({tick:tick+1, ocean, second, height:wake?.height, poseTime, buffers},
        buffers ? Object.values(buffers).map(a => a.buffer) : []);
      return this.current;
    } catch {
      this.destroy();
    }
  }

  destroy() {
    this.failed = true;
    this.worker?.terminate();
    this.worker = this.ready = this.current = null;
  }
}
