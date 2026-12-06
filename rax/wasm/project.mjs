// Keep pointers inside this instance. Refresh views after memory growth.
export async function wasmProjector(bytes) {
  const { instance } = await WebAssembly.instantiate(bytes);
  const { memory, project, __heap_base } = instance.exports;
  const base = Number(__heap_base);
  let revision = 0;
  return function prepare(world) {
    const count = world.length / 12;
    if (
      !(world instanceof Float32Array) ||
      !Number.isInteger(count) ||
      count > 1000000
    )
      throw Error("invalid world mesh");
    const output = base + world.byteLength,
      camera = output + world.byteLength * 2;
    const pages = Math.ceil((camera + 44 - memory.buffer.byteLength) / 65536);
    if (pages > 0) memory.grow(pages);
    const buffer = memory.buffer;
    new Float32Array(buffer, base, world.length).set(world);
    const current = ++revision;
    const result = new Float32Array(buffer, output, world.length * 2);
    return (params) => {
      if (
        params.length !== 11 ||
        current !== revision ||
        buffer !== memory.buffer
      )
        throw Error("invalid camera or expired scene");
      new Float32Array(buffer, camera, 11).set(params);
      const length = project(base, count, output, count * 2, camera);
      if (length < 0) throw Error("invalid projection");
      return result.subarray(0, length * 12);
    };
  };
}
