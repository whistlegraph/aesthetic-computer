// Each independently addressable frame stores its RGB palette followed by runs
// of (length, palette index). Common frames use one byte per index.
export function openBakedTape(buffer) {
  const view=new DataView(buffer);
  if(view.byteLength<16 || view.getUint32(0)!==0x41434632) throw Error("Invalid baked tape");
  const width=view.getUint16(4,true),height=view.getUint16(6,true);
  const frames=view.getUint16(8,true),fps=view.getUint16(10,true);
  const payload=12+(frames+1)*4;
  if(!width || !height || width*height>1920*1080 || !frames || !fps ||
    payload>buffer.byteLength || view.getUint32(payload-4,true)!==buffer.byteLength-payload)
    throw Error("Incomplete baked tape");
  const offsets=new Uint32Array(frames+1);
  for(let i=0;i<offsets.length;i++){
    offsets[i]=view.getUint32(12+i*4,true);
    if(i && offsets[i]<=offsets[i-1]) throw Error("Invalid frame offset");
  }
  if(offsets[0]!==0) throw Error("Invalid first frame");
  const bytes=new Uint8Array(buffer,payload);
  function indexAt(seconds) {return ((Math.floor(seconds*fps)%frames)+frames)%frames;}
  let palette=new Uint32Array(256);
  function decode(index,rgba,bgra=false) {
    const pixels=new Uint32Array(rgba.buffer,rgba.byteOffset,width*height);
    let cursor=offsets[index], end=0;
    const stop=offsets[index+1];
    const count=bytes[cursor++] | (bytes[cursor++]<<8);
    const wide=count>256, stride=wide ? 3 : 2;
    if(!count || cursor+3*count>=stop || (stop-cursor-3*count)%stride) throw Error("Invalid frame palette");
    if(count>palette.length)palette=new Uint32Array(count);
    for(let i=0;i<count;i++){
      const r=bytes[cursor++],g=bytes[cursor++],b=bytes[cursor++];
      palette[i]=bgra ? 0xff000000|(r<<16)|(g<<8)|b : 0xff000000|(b<<16)|(g<<8)|r;
    }
    while(cursor<stop) {
      const length=bytes[cursor++];
      let ink=bytes[cursor++];
      if(wide)ink|=bytes[cursor++]<<8;
      if(!length || end+length>pixels.length || ink>=count) throw Error("Invalid baked pixel run");
      pixels.fill(palette[ink],end,end+length);end+=length;
    }
    if(end!==pixels.length) throw Error("Incomplete baked frame");
  }
  return {width,height,frames,fps,indexAt,decode,byteLength:buffer.byteLength};
}

export async function loadBakedTape(style) {
  const response=await fetch(new URL("../media/silver-room/"+style+".frames.gz?bake=2",import.meta.url));
  if(!response.ok) throw Error("Could not load baked tape "+style);
  const blob=await response.blob();
  const signature=new Uint8Array(await blob.slice(0,2).arrayBuffer());
  const unpacked=signature[0]===31 && signature[1]===139
    ? await new Response(blob.stream().pipeThrough(new DecompressionStream("gzip"))).arrayBuffer()
    : await blob.arrayBuffer();
  return openBakedTape(unpacked);
}

export function bakedCanvasPlayer() {
  let canvas,ctx,image,previous,frame;
  return (target,clip,seconds,width,height)=>{
    if(!canvas || canvas.width!==clip.width || canvas.height!==clip.height){
      canvas=document.createElement("canvas");canvas.width=clip.width;canvas.height=clip.height;
      ctx=canvas.getContext("2d");image=ctx.createImageData(clip.width,clip.height);
    }
    const index=clip.indexAt(seconds);
    if(previous!==clip || frame!==index){
      clip.decode(index,image.data);
      ctx.putImageData(image,0,0);previous=clip;frame=index;
    }
    target.imageSmoothingEnabled=false;
    target.drawImage(canvas,0,0,width,height);
  };
}
