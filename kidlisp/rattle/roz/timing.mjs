// Same device, texture, recorded drawing commands and presentation for both.
// Each interval starts at the first compute pass and ends after the paste.
export async function timeFrames(device, texture, sequence, original, fused) {
  const count = sequence.length * 2, size = count * 8;
  const querySet = device.createQuerySet({ type: "timestamp", count });
  const { COPY_SRC, COPY_DST, MAP_READ, QUERY_RESOLVE } = GPUBufferUsage;
  const resolve = device.createBuffer({ size, usage: QUERY_RESOLVE | COPY_SRC });
  const times = device.createBuffer({ size, usage: COPY_DST | MAP_READ });
  async function measure(graph) {
    graph.reset();
    for (const [i, nodes] of sequence.entries()) {
      if (graph.pending >= 2) await graph.drain();
      await graph.render(nodes, {
        texture, layer: 10, waitForCompletion: false, timestamps: { querySet, index: 2 * i },
      });
    }
    await graph.drain();
    const encoder = device.createCommandEncoder();
    encoder.resolveQuerySet(querySet, 0, count, resolve, 0);
    encoder.copyBufferToBuffer(resolve, 0, times, 0, size);
    device.queue.submit([encoder.finish()]);
    await times.mapAsync(GPUMapMode.READ);
    // Browsers can quantize short updates to zero. Include them in the sum.
    const stamps = new BigUint64Array(times.getMappedRange());
    let ns = 0n;
    for (let i = 0; i < count; i += 2) {
      if (stamps[i + 1] < stamps[i]) throw new Error("Invalid GPU timestamp order");
      ns += stamps[i + 1] - stamps[i];
    }
    times.unmap();
    return Number(ns) / 1000 / sequence.length;
  }
  try {
    const before = [], after = [];
    for (let i = 0; i < 10; i++) {
      if (i % 2) { after.push(await measure(fused)); before.push(await measure(original)); }
      else { before.push(await measure(original)); after.push(await measure(fused)); }
    }
    const median = xs => {
      const sorted = xs.slice(2).sort((a, b) => a - b);
      return (sorted[3] + sorted[4]) / 2 || null;
    };
    return {
      framesPerBatch: sequence.length, batches: before.length - 2,
      before: median(before), after: median(after),
    };
  } finally {
    querySet.destroy();
    resolve.destroy();
    times.destroy();
  }
}
