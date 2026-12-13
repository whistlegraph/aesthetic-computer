import {visibleBins,trailStorage,cyclePoints,waveDetail} from "./wave-trail.mjs";
import {waveColors,waveSlope, discGeometry, discPose, discSize, stridePose, headRadius, pitchTint, pitchTints, sceneryShot} from "./instrument-disc.mjs";
// One texel per waveform column. The reading head follows continuous playback
// time; the stored frame table is only needed for scrubbing and export.
export async function makeSynthGpu(base, tape) {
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
    ctx.configure({device,format,alphaMode:"opaque",usage:GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.COPY_DST});
    clock=device.createBuffer({size:112,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
    const shader=device.createShaderModule({code:`
      @group(0) @binding(0) var wave:texture_2d<f32>;
      @group(0) @binding(1) var<uniform> view:array<vec4f,7>;
      @vertex fn vs(@builtin(vertex_index) i:u32)->@builtin(position) vec4f {
        let p=array<vec2f,3>(vec2f(-1,-1),vec2f(3,-1),vec2f(-1,3));return vec4f(p[i],0,1);
      }
      fn hsl(h:f32,s:f32,l:f32)->vec3f {
        let k=clamp(abs(fract(h+vec3f(0.,2./3.,1./3.))*6.-3.)-1.,vec3f(0),vec3f(1));
        return vec3f(l)+(k-.5)*((1.-abs(2.*l-1.))*s);
      }
      fn waveHead(color:vec3f, pixel:vec2f, head:vec2f)->vec3f {
        let d=abs(floor(pixel)-floor(head));
        if(d.x==0. && d.y<=6.) {return vec3f(1,0,0);}
        if(d.x<=1. && d.y<=7.) {return vec3f(36,30,39)/255.;}
        return color;
      }
      @fragment fn fs(@builtin(position) p:vec4f)->@location(0) vec4f {
        let t=view[0].x; let duration=view[0].y; let w=view[0].z; let h=view[0].w;
        if(view[1].a == -5.) {
          let pixel=vec2i(p.xy*vec2f(textureDimensions(wave))/vec2f(w,h));
          return textureLoad(wave,pixel,0);
        }
        var color=hsl(fract(t/duration),.60,.16);
        var top=8.;
        if(view[1].a == -4.) {
          let scenery=vec2i(view[4].xy+p.xy/vec2f(w,h)*view[4].zw);
          let tileX=scenery.x%640;
          let sceneX=min(tileX,639-tileX)+i32(view[3].w)*320;
          color=textureLoad(wave,vec2i(sceneX,scenery.y+i32(view[5].y)),0).rgb;
          let uv=(p.xy-view[2].xy)/view[2].zw;
          if(all(uv>=vec2f(0)) && all(uv<vec2f(1))) {
            if (view[5].x>=0.) {
              let foot=vec2i(uv*${discSize}.)+vec2i(i32(view[5].x)*${discSize},${discSize+1});
              let legs=textureLoad(wave,foot,0);
              color=mix(color,legs.rgb,legs.a);
            }
            let pose=i32(view[3].z);
            let pixel=vec2i(uv*${discSize}.)+vec2i(pose*${discSize},1);
            let disc=textureLoad(wave,pixel,0);
            color=mix(color,disc.rgb,disc.a);
          }
          let tint=view[5].w;
          let ink=select(vec3f(${pitchTints[0].join(",")}),vec3f(${pitchTints[1].join(",")}),tint>0.)/255.;
          color=mix(color,ink,abs(tint));
          let contact=view[3].xy;
          color=waveHead(color,p.xy,contact);
          let dx=floor(p.x)-floor(contact.x);
          let inlet=max(1.,floor(w*.22));
          if(dx < -inlet){return vec4f(color,1.);}
          let span=max(1.,w-floor(contact.x)-1.);
          let dist=abs(dx);
          let fineSpan=select(0.,max(4.,floor(select(span,inlet,dx<0.)*.42)),view[1].r>0.);
          let offset=select(dx,sign(dx)*(2.+.5*(dist-fineSpan)),fineSpan>0. && dist>fineSpan);
          let col=i32(fract(t/duration-offset*view[6].w/view[5].z)*view[5].z);
          var bounds=textureLoad(wave,vec2i(col,0),0).rg*2.-1.;
          if(dist>${headRadius}. && dist<=fineSpan) {
            let y=i32(textureDimensions(wave).y)-2;
            let a=textureLoad(wave,vec2i(i32((dist-1.)*${cyclePoints-1}./fineSpan),y),0).rg;
            let b=textureLoad(wave,vec2i(i32(dist*${cyclePoints-1}./fineSpan),y),0).rg;
            let pair=select(vec2f(a.y,b.y),vec2f(a.x,b.x),dx<0.)*2.-1.;
            bounds=vec2f(min(pair.x,pair.y),max(pair.x,pair.y));
          } else if(view[6].y>=0. && dx>${headRadius}.) {
            let stretch=clamp(.75+.25*abs(view[6].w),.75,1.5);
            let age=max(0,i32(floor((dx-fineSpan-${headRadius+1}.)*${visibleBins}./(max(1.,span-fineSpan)*stretch)))+select(0,1,fineSpan>0.));
            let slot=(i32(view[6].x)-age+${trailStorage})%${trailStorage};
            let past=textureLoad(wave,vec2i(slot,i32(textureDimensions(wave).y)-1),0).rg;
            bounds=select(vec2f(0),vec2f(-past.x,past.y),age<i32(view[6].y));
          }
          let near=max(0.,1.-abs(dx)/(w*.24));
          let center=contact.y+h*(dx/w)*(view[6].z+.15*dx/w);
          let ys=center+bounds*h*select(.17+.21*near,.15,dx<0.)*min(1.,.12+abs(dx)/12.);
          if(p.y>=floor(ys.x) && p.y<max(floor(ys.x)+1.,ceil(ys.y))) {
            let alpha=select(.97-.22*dx/span,.78+.16*(1.+dx/inlet),dx<0.);
            let ink=select(vec3f(${waveColors.played.join(",")}),vec3f(${waveColors.incoming.join(",")}),dx<0.)/255.;
            color=select(mix(color,ink,alpha),vec3f(1,0,0),dx>=0. && dx<=${headRadius}.);
          }
          return vec4f(color,1.);
        }
        if(p.y>=top && p.y<h-4){
          let x=fract((t+(p.x-w*.5)/(w*.5))/duration)*duration;
          let band=floor(x); color=hsl(band/duration*300./360.,.55,.18+.08*(band-2.*floor(band*.5)));
          if(fract(x)*w*.5<1.){color=mix(color,vec3f(1),.25);}
          let dx=floor(p.x)-floor(w*.5);
          let i=i32(fract(t/duration+dx/view[5].z)*view[5].z);
          let v=textureLoad(wave,vec2i(i32(i),0),0).rgb;
          let half=(h-top-4.)*.5;let mid=top+half;
          let bounds=mid+(v.xy*2.-1.)*(half-2.);
          color=waveHead(color,p.xy,vec2f(w*.5,mid));
          if(p.y>=floor(bounds.x) && p.y<max(floor(bounds.x)+1.,ceil(bounds.y))){
            var hue=30.+170.*v.z;
            if (view[1].a == -1. || view[1].a == -4.) { hue=8.+37.*v.z; }
            if (view[1].a == -2.) { hue=170.+65.*v.z; }
            if (view[1].a == -3.) { hue=274.+44.*v.z; }
            color=select(hsl(hue/360.,.90,.48+.30*min(1.,(v.y-v.x)*2.4)),vec3f(1,0,0),abs(floor(p.x)-floor(w*.5))<=${headRadius}.);
          }
        }
        if (p.y < 8. && view[1].a > 0.) { color = view[1].rgb; }
        return vec4f(color,1.);
      }`});
    const pipeline=await device.createRenderPipelineAsync({layout:"auto",vertex:{module:shader,entryPoint:"vs"},fragment:{module:shader,entryPoint:"fs",targets:[{format}]},primitive:{topology:"triangle-list"}});
    let group, scoreStyle, figure, scene;
    const geometry = new Float32Array(11);
    let uploadedDisc, uploadedScenery;
    const crop = geometry.subarray(7,11);
    let lastTrail, lastVersion, visual, frameBytes, lastFrame, direct;
    const params = new Float32Array(28);
    function setTape(score, width, height) {
      visual=score;
      const {waveMin,waveMax,waveZc,duration,cueColor,part,style,figure:nextFigure,discImage:disc,scenery}=score;
      scoreStyle = style; figure = nextFigure; scene=sceneryShot(style);
      const count = waveMin.length;
      if (canvas.width !== width) canvas.width = width;
      if (canvas.height !== height) canvas.height = height;
      const texWidth = score.baked?.width ?? Math.max(trailStorage, count, disc?.width || 0, scenery?.width || 0), texHeight = score.baked?.height ?? (3 + (disc?.height || 0) + (scenery?.height || 0));
      canvas.dataset.frameSource=score.baked ? "baked" : "generated";
      direct=score.baked && texWidth===width && texHeight===height;
      if(score.baked) {
        params.set([0,duration,width,height,0,0,0,-5]);
        if(frameBytes?.length!==texWidth*texHeight*4) frameBytes=new Uint8Array(texWidth*texHeight*4);
        lastFrame=-1;
        if(direct)return;
      }
      if (texture?.width !== texWidth || texture.height !== texHeight) {
        texture?.destroy(); lastTrail=undefined; uploadedDisc=uploadedScenery=undefined;
        texture = device.createTexture({size: [texWidth, texHeight], format: "rgba8unorm",
          usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST | (disc ? GPUTextureUsage.RENDER_ATTACHMENT : 0)});
        group = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
          {binding: 0, resource: texture.createView()}, {binding: 1, resource: {buffer: clock}},
        ]});
      }
      if(score.baked)return;
      if (disc && disc !== uploadedDisc) {
        device.queue.copyExternalImageToTexture({source:disc}, {texture, origin:[0,1]}, [disc.width,disc.height]);
        uploadedDisc=disc;
      }
      if (scenery && scenery !== uploadedScenery) {
        device.queue.copyExternalImageToTexture({source:scenery}, {texture, origin:[0,1+disc.height]}, [scenery.width,scenery.height]);
        uploadedScenery=scenery;
      }
      const pixels = new Uint8Array(count * 4);
      for (let i = 0; i < count; i++) {
        pixels[i*4] = Math.round((waveMin[i] + 1) * 127.5);
        pixels[i*4+1] = Math.round((waveMax[i] + 1) * 127.5);
        pixels[i*4+2] = Math.round(waveZc[i] * 255);
      }
      device.queue.writeTexture({texture}, pixels, {bytesPerRow: count * 4}, [count, 1]);
      params.set([0, duration, width, height, 0, 0, 0, 0]);
      params[21]=1+(disc?.height || 0); params[22]=count;
      params[7] = disc ? -4 : part === "kit" ? -1 : part === "keys" || part === "top" ? -2 : part === "bass" ? -3 : 0;
      if (disc) params[4]=score.waveSamples?.length ? 1 : 0;
      if (cueColor) {
        params.set(cueColor.map(value => value / 255), 4);
        params[7] = 1;
      }
    }
    setTape(tape, base.width, base.height);
    const draw=(time,pitch=1,trail=null,rate=1)=>{
      if(closed) return;
      if(visual.baked) {
        const frame=visual.baked.indexAt(time);
        if(frame===lastFrame)return false;
        const target=direct ? ctx.getCurrentTexture() : texture;
        visual.baked.decode(frame,frameBytes,direct && format==="bgra8unorm");
        device.queue.writeTexture({texture:target},frameBytes,{bytesPerRow:target.width*4},[target.width,target.height]);
        lastFrame=frame;
        // The baked image already has the exact swap-chain dimensions.
        if(direct)return true;
      } else if (params[7] === -4) {
        const detail=waveDetail(visual,time,rate,trail);
        if (detail) device.queue.writeTexture({texture,origin:[0,texture.height-2]},detail,{},[cyclePoints,1]);
        if (trail?.length && (trail!==lastTrail || trail.version!==lastVersion)) {
          device.queue.writeTexture({texture,origin:[0,texture.height-1]},trail.pixels,{},[trailStorage,1]);
          lastTrail=trail; lastVersion=trail.version;
        }
        params[24]=trail?.head || 0; params[25]=trail?.length ?? -1;
        params[26]=waveSlope(figure,pitch); params[27]=rate;
        const pose=discPose(time,scoreStyle);
        discGeometry(params[2],params[3],innerWidth/Math.max(1,innerHeight),figure,geometry,time,uploadedDisc.height===2*discSize,pose,scene);
        params.set(geometry,8);
        params[20]=uploadedDisc.height===2*discSize ? stridePose(time) : -1;
        params[14]=pose; params[23]=pitchTint(pitch);
        params[15]=geometry[6]; params.set(crop,16);
      }
      params[0]=time;device.queue.writeBuffer(clock,0,params);
      const encoder=device.createCommandEncoder(), pass=encoder.beginRenderPass({colorAttachments:[{view:ctx.getCurrentTexture().createView(),clearValue:[0,0,0,1],loadOp:"clear",storeOp:"store"}]});
      pass.setPipeline(pipeline);pass.setBindGroup(0,group);pass.draw(3);pass.end();device.queue.submit([encoder.finish()]);
      return true;
    };
    canvas.dataset.renderer="synth-webgpu";
    device.lost.then(destroy);
    return {canvas,draw,setTape,destroy,get active(){return !closed;},get illustrated(){return params[7]===-4;}};
  }catch(error){destroy();throw error;}
}
