// The live singer runs off the UI and audio threads. Keep the most recent
// utterance analyzed so changing notes only runs WORLD synthesis again.
let moduleInstance;
let sourceKey, singer, input;
async function load() {
  const response = await fetch(new URL("./aesthetivox.wasm", import.meta.url));
  if (!response.ok) throw Error("Couldn't load AesthetiVox");
  // The WASI reactor has no files or console. Its libc requests entropy at startup.
  const wasi = {
    fd_close: () => 8, fd_seek: () => 8, fd_write: () => 8, // WASI EBADF
    random_get(offset, length) {
      crypto.getRandomValues(new Uint8Array(instance.exports.memory.buffer, offset, length));
      return 0;
    },
  };
  const { instance } = await WebAssembly.instantiate(await response.arrayBuffer(), { wasi_snapshot_preview1: wasi });
  instance.exports._initialize();
  return instance.exports;
}

async function render({ key, pcm, midi, milliseconds }) {
  const api = await (moduleInstance ??= load().catch(error => { moduleInstance = null; throw error; }));
  if (key !== sourceKey) {
    if (singer) api.singer_destroy(singer);
    api.free(input || 0);
    singer = input = 0;
    sourceKey = undefined;
    // Remove the take's surrounding room tone before measuring articulation.
    let peak = 0;
    for (const value of pcm) peak = Math.max(peak, Math.abs(value));
    const threshold = Math.max(0.001, peak * 0.012);
    let start = 0, end = pcm.length;
    while (start < end && Math.abs(pcm[start]) < threshold) start++;
    while (end > start && Math.abs(pcm[end - 1]) < threshold) end--;
    if (end - start < 512) throw Error("Utterance has no audible syllable");
    const region = pcm.subarray(Math.max(0, start - 240), end + 480);
    input = api.malloc(region.length * 8);
    new Float64Array(api.memory.buffer, input, region.length).set(region);
    singer = api.singer_create(input, region.length, 24000);
    api.singer_analyze_chunk(singer, 0, api.singer_total_frames(singer));
    sourceKey = key;
  }
  const length = api.malloc(4);
  let output = 0;
  try {
    output = api.singer_render_glyph(singer, midi, milliseconds, length);
    const count = new Int32Array(api.memory.buffer, length, 1)[0];
    if (!output || !count) throw Error("Couldn't sing this note");
    return Float32Array.from(new Float64Array(api.memory.buffer, output, count));
  } finally {
    api.free(output);
    api.free(length);
  }
}

self.onmessage = async ({ data }) => {
  try {
    const samples = await render(data);
    self.postMessage({ id: data.id, samples }, [samples.buffer]);
  } catch (error) {
    self.postMessage({ id: data.id, error: error.message });
  }
};
