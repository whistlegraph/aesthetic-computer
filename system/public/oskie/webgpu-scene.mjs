// Embedded with the engine bootstrap so the game keeps its opaque origin.
// The existing triangle sink writes the same interleaved projected face data for both APIs.
export async function createOskieWebGPU(canvas, scene, faceSink, profile, effect, makeScreenFx) {
  let adapter = await navigator.gpu?.requestAdapter();
  if (!adapter || adapter.info?.isFallbackAdapter) {
    // The GL backend can drive the hardware even when core WebGPU falls
    // back to software. The scene needs only the compatibility feature set.
    const compat = await navigator.gpu?.requestAdapter({featureLevel: "compatibility"});
    if (compat && !compat.info?.isFallbackAdapter) adapter = compat;
  }
  if (!adapter) return null;
  const timed = profile && adapter.features.has("timestamp-query");
  const device = await adapter.requestDevice({requiredFeatures: timed ? ["timestamp-query"] : []});
  let context, buffer, color, depth, queries, resolved, readback, audioBuffer, post, closed = false;
  function destroy() {
    if (closed) return;
    closed = true;
    for (const resource of [color, depth, buffer, queries, resolved, readback, audioBuffer]) resource?.destroy();
    post?.destroy();
    context?.unconfigure();
    device.destroy();
  }
  try {
    const format = navigator.gpu.getPreferredCanvasFormat();
    const shader = device.createShaderModule({code: `
      @group(0) @binding(0) var<uniform> audio: vec4f;
      struct Vertex { @builtin(position) position: vec4f, @location(0) ink: vec3f }
      @vertex fn vs(@location(0) pos: vec3f, @location(1) ink: vec3f) -> Vertex {
        let bend = sin(pos.y * 7.0 + pos.z * 9.0 + audio.w * 3.0) * audio.x * 0.07;
        let xy = pos.xy * (1.0 + audio.x * 0.14) + vec2f(bend, sin(pos.x * 11.0 + audio.w * 5.0) * audio.y * 0.032);
        return Vertex(vec4f(xy, pos.z * 0.5 + 0.5, 1.0), ink);
      }
      @fragment fn fs(v: Vertex) -> @location(0) vec4f {
        let luma = dot(v.ink, vec3f(0.24,0.62,0.14));
        let shade = mix(vec3f(0.09,0.028,0.19),vec3f(0.64,0.045,0.20), luma);
        let ridge = smoothstep(0.57,0.94,sin(v.position.y * 0.18 + audio.w * 11.0));
        let lit = shade + vec3f(0.05,0.67,0.57) * ridge * audio.y + vec3f(0.32,0.025,0.09)*audio.z;
        return vec4f(${effect ? "v.ink" : "mix(v.ink,lit,select(0.0,0.88,audio.w > 0.0))"},1.0);
      }
    `});
    const pipeline = await device.createRenderPipelineAsync({layout: "auto",
      vertex: {module: shader, entryPoint: "vs", buffers: [{arrayStride: 24, attributes: [
        {shaderLocation: 0, offset: 0, format: "float32x3"}, {shaderLocation: 1, offset: 12, format: "float32x3"}]}]},
      fragment: {module: shader, entryPoint: "fs", targets: [{format}]},
      primitive: {topology: "triangle-list"}, multisample: {count: 4},
      depthStencil: {format: "depth24plus", depthWriteEnabled: true, depthCompare: "less-equal"}});
    const audioValues = new Float32Array(4);
    audioBuffer = device.createBuffer({size:16,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
    const audioGroup = device.createBindGroup({layout:pipeline.getBindGroupLayout(0),
      entries:[{binding:0,resource:{buffer:audioBuffer}}]});
    if(effect) post=await makeScreenFx(device,format,effect,audioBuffer);
    context = canvas.getContext("webgpu");
    context.configure({device, format, alphaMode: "premultiplied",usage:GPUTextureUsage.RENDER_ATTACHMENT | (post ? GPUTextureUsage.COPY_SRC : 0)});
    if (timed) {
      queries = device.createQuerySet({type: "timestamp", count: 2});
      resolved = device.createBuffer({size: 16, usage: GPUBufferUsage.QUERY_RESOLVE | GPUBufferUsage.COPY_SRC});
      readback = device.createBuffer({size: 16, usage: GPUBufferUsage.COPY_DST | GPUBufferUsage.MAP_READ});
    }
    let pending = false, lastQuery = -Infinity;
    return {
      backend: "WebGPU", screenEffect:effect, scene, lost: device.lost, destroy,
      setLogicalSize: faceSink.setLogicalSize, triangle3d: faceSink.triangle3d,
      grow() {
        const vertices = new Float32Array(scene.vertices.length * 2);
        vertices.set(scene.vertices);
        scene.vertices = vertices;
        scene.maxTriangles *= 2;
      },
      beginFrame() { scene.beginFrame(); },
      present(audio) {
        if(audio){
          audioValues[0]=audio.low;audioValues[1]=audio.high;audioValues[2]=audio.peak;
          audioValues[3]=Number.isFinite(audio.musicBeat) ? Math.max(.00001,audio.musicBeat/3) : audio.sampleTime;
          device.queue.writeBuffer(audioBuffer,0,audioValues);
        }
        const width = canvas.width, height = canvas.height;
        if (!color || color.width !== width || color.height !== height) {
          color?.destroy(); depth?.destroy();
          const target = {size: [width, height], sampleCount: 4, usage: GPUTextureUsage.RENDER_ATTACHMENT};
          color = device.createTexture({...target, format});
          depth = device.createTexture({...target, format: "depth24plus"});
        }
        const data = scene.frameVertices();
        if (data.byteLength) {
          if (!buffer || buffer.size < data.byteLength) {
            buffer?.destroy();
            buffer = device.createBuffer({size: Math.max(4096, 2 ** Math.ceil(Math.log2(data.byteLength))),
              usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST});
          }
          device.queue.writeBuffer(buffer, 0, data);
        }
        const encoder = device.createCommandEncoder();
        const now = timed && !pending ? performance.now() : 0;
        const measure = timed && !pending && now - lastQuery >= 250;
        const output=context.getCurrentTexture();
        const pass = encoder.beginRenderPass({
          colorAttachments: [{view: color.createView(), resolveTarget: post ? post.view(width,height) : output.createView(),
            clearValue: [0, 0, 0, 0], loadOp: "clear", storeOp: "discard"}],
          depthStencilAttachment: {view: depth.createView(), depthClearValue: 1, depthLoadOp: "clear", depthStoreOp: "discard"},
          ...(measure ? {timestampWrites: {querySet: queries, beginningOfPassWriteIndex: 0, ...(post ? {} : {endOfPassWriteIndex:1})}} : {})});
        if (data.byteLength) {
          pass.setPipeline(pipeline); pass.setBindGroup(0,audioGroup); pass.setVertexBuffer(0, buffer); pass.draw(scene.triangleCount * 3);
        }
        pass.end();
        post?.draw(encoder,output,measure ? {querySet:queries,endOfPassWriteIndex:1} : null);
        if (measure) { encoder.resolveQuerySet(queries, 0, 2, resolved, 0); encoder.copyBufferToBuffer(resolved, 0, readback, 0, 16); }
        device.queue.submit([encoder.finish()]);
        if (measure) {
          pending = true; lastQuery = now;
          readback.mapAsync(GPUMapMode.READ).then(() => {
            if (closed) return;
            const [start, end] = new BigUint64Array(readback.getMappedRange());
            readback.unmap();
            if (end >= start) this.gpuMs = Number(end - start) / 1e6;
          }).catch(() => {}).finally(() => { pending = false; });
        }
      },
    };
  } catch (error) { destroy(); throw error; }
}
