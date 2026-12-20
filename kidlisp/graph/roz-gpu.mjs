import {resolveRozFrame, validateRozFrameMaps, validateRozNodes} from "./roz-nodes.mjs";

export const MAX_ROZ_BATCH = 4;

// Ordered feedback stays in two persistent buffers. The live path submits
// without awaiting completion; the host bounds queued submissions to two.
export async function createRozGPU(assets, canvas, computeSource, displaySource) {
  if (!navigator.gpu) throw new Error("WebGPU is unavailable");
  const adapter = await navigator.gpu.requestAdapter();
  if (!adapter) throw new Error("No WebGPU adapter");
  const device = await adapter.requestDevice();
  return createFeedback(assets, device, computeSource, displaySource, { canvas, adapter });
}

// The caller supplies an existing WebGPU device and a texture layer on each
// render. Disposing the graph must leave the caller's device and texture alive.
// Supplying the verified spin-zoom maps opts into the single-pass profile.
export function createRozTextureGPU(assets, device, computeSource, displaySource, combined) {
  return createFeedback(assets, device, computeSource, displaySource, { combined });
}

async function createFeedback(assets, device, computeSource, displaySource, {canvas, adapter, combined}) {
  const shared = !adapter;
  const owned = [];
  let disposed = false, busy = false, failed;
  const pending = new Set();
  if (!shared) {
    device.addEventListener("uncapturederror", e => { failed = e.error.message; });
    device.lost.then(info => { if (!disposed) failed = `WebGPU device lost: ${info.message}`; });
  }
  const make = (data, usage) => {
    const buffer = device.createBuffer({size:data.byteLength, usage:usage | GPUBufferUsage.COPY_DST});
    device.queue.writeBuffer(buffer, 0, data); owned.push(buffer); return buffer;
  };
  const context = canvas?.getContext("webgpu");
  function dispose() {
    disposed = true;
    owned.forEach(b => b.destroy());
    context?.unconfigure();
    if (!shared) device.destroy();
  }
  try {
    if (!shared && !context) throw new Error("No WebGPU canvas");
    const maps = combined ? validateRozFrameMaps(assets, combined) : assets.maps;
    const compute = device.createShaderModule({code:computeSource});
    const display = device.createShaderModule({code:displaySource});
    for (const module of [compute, display]) {
      const errors = (await module.getCompilationInfo()).messages.filter(m => m.type === "error");
      if (errors.length) throw new Error(errors.map(m => `${m.lineNum}: ${m.message}`).join("\n"));
    }
    const pipeline = await device.createComputePipelineAsync({layout:"auto", compute:{module:compute, entryPoint:combined ? "feedback" : "main"}});
    const format = shared ? "rgba8unorm" : navigator.gpu.getPreferredCanvasFormat();
    context?.configure({device, format, alphaMode:"opaque"});
    const present = await device.createRenderPipelineAsync({layout:"auto", vertex:{module:display, entryPoint:"vertex"}, fragment:{module:display, entryPoint:shared ? "paste" : "fragment", targets:[{format}]}});
    const storage = GPUBufferUsage.STORAGE;
    const images = [make(assets.initial,storage | GPUBufferUsage.COPY_SRC),make(assets.initial,storage | GPUBufferUsage.COPY_SRC)];
    const background = make(assets.initial,storage), lut = make(assets.circleLUT,storage);
    const tables = new Map(), masks = new Map();
    const contrast = make(assets.contrast,storage);
    for (const [r,data] of Object.entries(assets.masks)) masks.set(r, make(data,storage));
    for (const [key,data] of Object.entries(maps)) {
      const lookup = make(data, storage);
      if (combined) {
        for (const [r,mask] of masks) tables.set(key + "/" + r, [lookup, lut, contrast, mask]);
      } else tables.set(key, [lookup, lut]);
    }
    if (!combined) {
      for (const [r,mask] of masks) tables.set("circle:" + r, [mask, lut]);
      tables.set("contrast", [contrast, lut]);
      tables.set("none", [make(new Uint32Array([0]),storage), lut]);
    }
    const slots = MAX_ROZ_BATCH * (combined ? 1 : 6);
    const controlBytes = new ArrayBuffer(slots * 256);
    const u = new Uint32Array(controlBytes), signed = new Int32Array(controlBytes);
    const controls = make(u, GPUBufferUsage.UNIFORM);
    const view = make(new Uint32Array([assets.width,assets.height,0,0]), GPUBufferUsage.UNIFORM);
    const groups = new Map();
    for (let slot=0;slot<slots;slot++) for (let direction=0;direction<2;direction++) for (const [name,buffers] of tables) {
      groups.set(`${slot}:${direction}:${name}`, device.createBindGroup({layout:pipeline.getBindGroupLayout(0),entries:[
        {binding:0,resource:{buffer:controls,offset:slot*256,size:48}},
        {binding:1,resource:{buffer:images[direction]}}, {binding:2,resource:{buffer:images[1-direction]}},
        ...buffers.map((buffer,i) => ({binding:i+3,resource:{buffer}})),
      ]}));
    }
    const presentGroups = images.map(image => device.createBindGroup({layout:present.getBindGroupLayout(0),entries:[
      {binding:0,resource:{buffer:view}}, {binding:1,resource:{buffer:image}}, {binding:2,resource:{buffer:background}},
    ]}));
    let active = 0;
    const ready = () => {
      if (disposed || failed) throw new Error(failed || "Graph disposed");
      if (busy) throw new Error("Graph already in flight");
    };
    const reset = () => {
      ready();
      device.queue.writeBuffer(images[0],0,assets.initial);device.queue.writeBuffer(images[1],0,assets.initial);active=0;
    };
    async function renderFrames(frames, {readback=false, waitForCompletion=true, texture, layer, timestamps}={}) {
      ready();
      if (!Array.isArray(frames) || frames.length<1 || frames.length>MAX_ROZ_BATCH) throw new TypeError("Invalid graph frame batch");
      if (combined) frames = frames.map(nodes => [resolveRozFrame(nodes)]);
      else frames.forEach(validateRozNodes);
      if (timestamps && !frames.some(nodes => nodes.length)) throw new Error("No compute pass to time");
      if (pending.size>=2) throw new Error("GPU submission budget exceeded");
      if (shared) {
        if (texture?.format !== "rgba8unorm" || texture.dimension !== "2d" || texture.sampleCount !== 1 ||
            !(texture.usage & GPUTextureUsage.RENDER_ATTACHMENT) ||
            texture.width < assets.width || texture.height < assets.height ||
            !Number.isInteger(layer) || layer < 0 || layer >= texture.depthOrArrayLayers) {
          throw new RangeError("Invalid $roz texture layer");
        }
      } else if (canvas.width<1 || canvas.height<1 || canvas.width>1024 || canvas.height>1024) throw new RangeError("Invalid display size");
      busy=true;let read;
      try {
        const start=performance.now(),encoder=device.createCommandEncoder();
        let nextActive=active,slot=0;
        for (const nodes of frames) for (const n of nodes) {
          const offset=slot*64;let table="none",kind;
          u[offset]=assets.width;u[offset+1]=assets.height;
          if (combined) {
            kind=0;table=n.table;
            u.set(n.line,offset+4);
            signed[offset+8]=n.x;signed[offset+9]=n.y;
            const [r,g,b,a]=n.circle;
            u[offset+10]=r|(g<<8)|(b<<16)|(a<<24);
            u[offset+11]=Number(n.contrast);
          }
          else if(n.op==="spin"||n.op==="zoom"){kind=0;table=n.op==="spin"?`spin:${n.value}`:"zoom";}
          else if(n.op==="line"){kind=1;u.set(n.color,offset+4);}
          else if(n.op==="circle"){kind=2;table=`circle:${n.radius}`;u.set(n.color,offset+4);}
          else if(n.op==="contrast"){kind=3;table="contrast";}
          else if(n.op==="scroll"){kind=4;signed[offset+8]=n.x;signed[offset+9]=n.y;}
          const group=groups.get(`${slot}:${nextActive}:${table}`);
          u[offset+2]=kind;
          const pass=encoder.beginComputePass(!slot && timestamps ? {timestampWrites:{
            querySet:timestamps.querySet, beginningOfPassWriteIndex:timestamps.index,
          }} : undefined);
          pass.setPipeline(pipeline);pass.setBindGroup(0,group);
          pass.dispatchWorkgroups(Math.ceil(assets.width*assets.height/256));pass.end();
          nextActive=1-nextActive;slot++;
        }
        const controlSize=slot ? (slot-1)*256+48 : 0;
        if(controlSize)device.queue.writeBuffer(controls,0,controlBytes,0,controlSize);
        const destination = shared
          ? texture.createView({dimension:"2d", baseArrayLayer:layer, arrayLayerCount:1, mipLevelCount:1})
          : context.getCurrentTexture().createView();
        const pass=encoder.beginRenderPass({
          timestampWrites:timestamps ? {querySet:timestamps.querySet,endOfPassWriteIndex:timestamps.index+1} : undefined,
          colorAttachments:[{view:destination,loadOp:shared?"load":"clear",storeOp:"store",clearValue:{r:0,g:0,b:0,a:1}}],
        });
        if (shared) pass.setViewport(0,0,assets.width,assets.height,0,1);
        pass.setPipeline(present);pass.setBindGroup(0,presentGroups[nextActive]);pass.draw(3);pass.end();
        if(readback){read=device.createBuffer({size:assets.initial.byteLength,usage:GPUBufferUsage.MAP_READ|GPUBufferUsage.COPY_DST});encoder.copyBufferToBuffer(images[nextActive],0,read,0,assets.initial.byteLength);}
        device.queue.submit([encoder.finish()]);active=nextActive;
        const submitMs=performance.now()-start;
        const completion=device.queue.onSubmittedWorkDone().then(()=>performance.now()-start).catch(error=>{failed=`WebGPU device lost: ${error.message}`;return null;}).finally(()=>pending.delete(completion));
        pending.add(completion);
        const completedMs=(waitForCompletion||readback)?await completion:null;
        if(failed)throw new Error(failed);
        let rgba;
        if(read){await read.mapAsync(GPUMapMode.READ);rgba=new Uint8ClampedArray(read.getMappedRange().slice(0));read.unmap();}
        return {submitMs,completedMs,completion,rgba,passes:slot,controlBytes:controlSize};
      } finally {read?.destroy();busy=false;}
    }
    return {
      info:{vendor:adapter?.info?.vendor,architecture:adapter?.info?.architecture},
      get pending(){return pending.size;}, get failure(){return failed;},
      reset, renderFrames, render:(nodes,options)=>renderFrames([nodes],options),
      // A new queue fence may settle before the preceding promises finish
      // releasing their two submission slots. A drained graph must be usable.
      async drain(){await Promise.all([...pending, device.queue.onSubmittedWorkDone()]);},
      dispose,
    };
  } catch(error) {dispose();throw error;}
}
