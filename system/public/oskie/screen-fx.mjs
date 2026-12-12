// Integer texture reads keep this final pass on the game's pixel grid. History belongs
// to the current game and is initialized anew on resize or at each cut.
export async function createScreenFx(device,format,effect,audioBuffer) {
  const modes=["sonar","refraction","phosphor","satin"];
  const mode=modes.indexOf(effect);
  if(mode<0)throw Error("Unknown Oskie screen effect");
  const shader=device.createShaderModule({code:`
    @group(0) @binding(0) var scene:texture_2d<f32>;
    @group(0) @binding(1) var history:texture_2d<f32>;
    @group(0) @binding(2) var<uniform> sound:vec4f;
    @vertex fn vs(@builtin(vertex_index) i:u32)->@builtin(position) vec4f {
      let v=array<vec2f,3>(vec2f(-1,-1),vec2f(3,-1),vec2f(-1,3));
      return vec4f(v[i],0,1);
    }
    fn readScene(p:vec2i,size:vec2i)->vec4f {
      return textureLoad(scene,clamp(p,vec2i(0),size-1),0);
    }
    @fragment fn fs(@builtin(position) pix:vec4f)->@location(0) vec4f {
      let mode=${mode};
      let p=vec2i(pix.xy); let size=vec2i(textureDimensions(scene));
      let uv=(pix.xy-vec2f(size)*0.5)/f32(size.y);
      let t=sound.w; let radial=length(uv-vec2f(-0.08,0.04));
      var q=p;
      if(mode==1){
        let strip=floor(pix.y/7.0);
        q.x+=i32(round((2.0+sound.x*10.0)*sin(strip*.28+t*2.2)+2.0*sin(strip*.09-t)));
      }
      let surface=readScene(q,size);
      let depth=clamp(pix.y/f32(size.y),0.0,1.0);
      var base=mix(vec3f(.010,.072,.095),vec3f(.004,.012,.042),depth);
      let water=sin(uv.x*19.0+sin(uv.y*12.0+t)*2.5+t*.8);
      base+=vec3f(.006,.022,.025)*smoothstep(.64,.98,water)*(1.0-depth);
      var ink=surface.rgb+base*(1.0-surface.a);
      if(mode==0){
        let crest=smoothstep(.83,1.0,cos(radial*27.0-t*4.0));
        let edge=abs(surface.a-readScene(q+vec2i(2,0),size).a);
        ink+=vec3f(.12,.54,.43)*crest*(.09+surface.a*.38+edge*.38+sound.x*.09);
      }else if(mode==1){
        let dx=vec2i(2+i32(sound.y*7.0),0);
        ink.r=mix(ink.r,readScene(q+dx,size).r,.59);
        ink.b=mix(ink.b,readScene(q-dx,size).b,.60);
      }else if(mode==3){
        // The clock belongs to the score, so the sky continues through each cut.
        let phase=t*0.22+uv.y*1.3+0.39*sin(uv.x*2.4+t*0.17);
        let sky=vec3f(.55,.49,.60)+vec3f(.28,.20,.20)*cos(phase+vec3f(0.1,2.8,4.3));
        let gleam=0.06*smoothstep(.62,1.0,sin(uv.y*6.0+1.7*sin(uv.x*2.0+t*.14)+t*.20));
        ink=surface.rgb+(sky+gleam)*(1.0-surface.a);
      }else{
        let drift=vec2i(1+i32(sound.x*2.0),-1);
        let old=textureLoad(history,clamp(p-drift,vec2i(0),size-1),0).rgb;
        ink=max(ink,old*vec3f(.79,.89,.92));
      }
      return vec4f(ink,1.0);
    }`});
  const pipeline=await device.createRenderPipelineAsync({layout:"auto",vertex:{module:shader,entryPoint:"vs"},
    fragment:{module:shader,entryPoint:"fs",targets:[{format}]},primitive:{topology:"triangle-list"}});
  let scene,history,group;
  function destroy(){scene?.destroy();history?.destroy();}
  return {destroy,
    view(width,height){
      if(scene?.width!==width||scene?.height!==height){
        destroy();
        scene=device.createTexture({size:[width,height],format,usage:GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.TEXTURE_BINDING});
        history=device.createTexture({size:[width,height],format,usage:GPUTextureUsage.COPY_DST|GPUTextureUsage.TEXTURE_BINDING});
        group=device.createBindGroup({layout:pipeline.getBindGroupLayout(0),entries:[
          {binding:0,resource:scene.createView()},{binding:1,resource:history.createView()},{binding:2,resource:{buffer:audioBuffer}}]});
      }
      return scene.createView();
    },
    draw(encoder,output,finish){
      const pass=encoder.beginRenderPass({colorAttachments:[{view:output.createView(),loadOp:"clear",storeOp:"store",clearValue:[0,0,0,1]}],
        ...(finish?{timestampWrites:finish}:{})});
      pass.setPipeline(pipeline);pass.setBindGroup(0,group);pass.draw(3);pass.end();
      if(mode===2)encoder.copyTextureToTexture({texture:output},{texture:history},[scene.width,scene.height]);
    }
  };
}
