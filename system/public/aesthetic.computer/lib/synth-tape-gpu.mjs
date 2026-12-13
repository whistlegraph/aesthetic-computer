// One texel per waveform column. The reading head follows continuous playback
// time; the stored frame table is only needed for scrubbing and export.
export async function makeSynthGpu(base, {waveMin,waveMax,waveZc,duration,cueColor}) {
  let adapter = await navigator.gpu?.requestAdapter();
  if (!adapter || adapter.info?.isFallbackAdapter) {
    adapter = await navigator.gpu?.requestAdapter({featureLevel:"compatibility"});
  }
  if (!adapter || adapter.info?.isFallbackAdapter) return null;
  const device = await adapter.requestDevice();
  const canvas = document.createElement("canvas");
  canvas.width = base.width; canvas.height = base.height;
  canvas.style.cssText = "pointer-events:none;image-rendering:pixelated";
  const ctx = canvas.getContext("webgpu"), format = navigator.gpu.getPreferredCanvasFormat();
  let texture, clock, closed = false;
  function destroy() {
    if (closed) return;
    closed = true; canvas.remove(); ctx?.unconfigure(); texture?.destroy(); clock?.destroy(); device.destroy();
  }
  try {
    ctx.configure({device,format,alphaMode:"opaque"});
    const count=waveMin.length, pixels=new Uint8Array(count*4);
    for(let i=0;i<count;i++){
      pixels[4*i]=Math.round((waveMin[i]+1)*127.5);
      pixels[4*i+1]=Math.round((waveMax[i]+1)*127.5);
      pixels[4*i+2]=Math.round(waveZc[i]*255);
    }
    texture=device.createTexture({size:[count,1],format:"rgba8unorm",usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST});
    device.queue.writeTexture({texture},pixels,{bytesPerRow:count*4},[count,1]);
    clock=device.createBuffer({size:16,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
    const shader=device.createShaderModule({code:`
      @group(0) @binding(0) var wave:texture_2d<f32>;
      @group(0) @binding(1) var<uniform> view:vec4f;
      @vertex fn vs(@builtin(vertex_index) i:u32)->@builtin(position) vec4f {
        let p=array<vec2f,3>(vec2f(-1,-1),vec2f(3,-1),vec2f(-1,3));return vec4f(p[i],0,1);
      }
      fn hsl(h:f32,s:f32,l:f32)->vec3f {
        let k=clamp(abs(fract(h+vec3f(0.,2./3.,1./3.))*6.-3.)-1.,vec3f(0),vec3f(1));
        return vec3f(l)+(k-.5)*((1.-abs(2.*l-1.))*s);
      }
      @fragment fn fs(@builtin(position) p:vec4f)->@location(0) vec4f {
        let t=view.x; let duration=view.y; let w=view.z; let h=view.w;
        var color=hsl(fract(t/duration),.60,.16);
        if(p.y>=8 && p.y<h-4){
          let x=fract((t+(p.x-w*.5)/(w*.5))/duration)*duration;
          let band=floor(x); color=hsl(band/duration*300./360.,.55,.18+.08*(band-2.*floor(band*.5)));
          if(fract(x)*w*.5<1.){color=mix(color,vec3f(1),.25);}
          let i=min(u32(x*w*.5),textureDimensions(wave).x-1u);
          let v=textureLoad(wave,vec2i(i32(i),0),0).rgb;
          let half=(h-12.)*.5;let mid=8.+half;
          let bounds=mid+(v.xy*2.-1.)*(half-2.);
          if(p.y>=floor(bounds.x) && p.y<max(floor(bounds.x)+1.,ceil(bounds.y))){
            color=hsl((30.+170.*v.z)/360.,.90,.48+.30*min(1.,(v.y-v.x)*2.4));
          }
          if(floor(p.x)==floor(w*.5)){color=mix(color,vec3f(1),.35);}
        }
        ${cueColor ? `if (p.y < 8.) { color = vec3f(${cueColor.join(",")}) / 255.; }` : ""}
        return vec4f(color,1.);
      }`});
    const pipeline=await device.createRenderPipelineAsync({layout:"auto",vertex:{module:shader,entryPoint:"vs"},fragment:{module:shader,entryPoint:"fs",targets:[{format}]},primitive:{topology:"triangle-list"}});
    const group=device.createBindGroup({layout:pipeline.getBindGroupLayout(0),entries:[{binding:0,resource:texture.createView()},{binding:1,resource:{buffer:clock}}]});
    const params=new Float32Array([0,duration,canvas.width,canvas.height]);
    const draw=time=>{
      if(closed) return;
      params[0]=time;device.queue.writeBuffer(clock,0,params);
      const encoder=device.createCommandEncoder(), pass=encoder.beginRenderPass({colorAttachments:[{view:ctx.getCurrentTexture().createView(),clearValue:[0,0,0,1],loadOp:"clear",storeOp:"store"}]});
      pass.setPipeline(pipeline);pass.setBindGroup(0,group);pass.draw(3);pass.end();device.queue.submit([encoder.finish()]);
    };
    canvas.dataset.renderer="synth-webgpu";
    device.lost.then(destroy);
    return {canvas,draw,destroy,get active(){return !closed;}};
  }catch(error){destroy();throw error;}
}
