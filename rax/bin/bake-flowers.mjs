// node rax/bin/bake-flowers.mjs [directory containing 0.glb … 128.glb]
// Rebuild the RAX cast from the original Wand exports. No GLTF parser,
// network requests or mesh simplifier are needed in the game.
import { createHash } from 'node:crypto';
import { readFile, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { strict as assert } from 'node:assert';
import { MeshoptSimplifier } from 'meshoptimizer';
import { flowers, sources, facing } from './flower-strokes.mjs';

async function sculpture(number) {
  const [,file,sha] = sources[number];
  const data = process.argv[2] ? await readFile(join(process.argv[2],number+'.glb')) :
    Buffer.from(await (await fetch('https://wand.aesthetic.computer/'+file)).arrayBuffer());
  assert.equal(createHash('sha256').update(data).digest('hex'),sha,file);
  const length = data.readUInt32LE(12);
  const tree = JSON.parse(data.toString('utf8',20,20+length));
  const read = (index,size) => {
    const a=tree.accessors[index], v=tree.bufferViews[a.bufferView];
    const ArrayType = {5126:Float32Array, 5123:Uint16Array, 5125:Uint32Array}[a.componentType];
    const offset=data.byteOffset+28+length+(v.byteOffset||0)+(a.byteOffset||0);
    return new ArrayType(data.buffer,offset,a.count*size);
  };
  const primitive=tree.meshes[0].primitives[0];
  const xyz=read(primitive.attributes.POSITION,3), colors=read(primitive.attributes.COLOR_0,4);
  const indices=read(primitive.indices,1);
  const parent=Array.from({length:xyz.length/3},(_,i)=>i);
  // FF 64 has a long unbroken tube. Compress paths without recursing
  // once for each ring of the sculpture.
  const find=i=>{
    while (parent[i]!==i) i=parent[i]=parent[parent[i]];
    return i;
  };
  for (let i=0;i<indices.length;i+=3) {
    parent[find(indices[i+2])]=parent[find(indices[i+1])]=find(indices[i]);
  }
  const strokes=new Map();
  for (const index of indices) {
    const root=find(index);
    if (!strokes.has(root)) strokes.set(root,[]);
    strokes.get(root).push(index);
  }
  const lines=[...strokes.values()];
  // The fine wire drawings can be under one pixel wide from the stone.
  // Open up the actual rings of the tube, keeping each centre and bend.
  if (number===39) {
    for (let i=79;i<=94;i++) widen(xyz,lines[i],5,i===79 ? 1 : 0, i===94 ? 1 : 0);
    widen(xyz,lines[99],5,1);
    widen(xyz,lines[100],3);
  }
  if (number===64) widen(xyz,lines[14],3);
  if (number===73) widen(xyz,lines[0],8,1);
  if (number===74) for (let i=0;i<=6;i++) widen(xyz,lines[i],4);
  if (number===75) for (const line of lines) widen(xyz,line,3);
  if (number===83) for (let i=0;i<112;i++) widen(xyz,lines[i],8,i===0 ? 1 : 0);
  if (number===93) widen(xyz,lines[0],10,1);
  if (number===101) {
    for (let i=0;i<=197;i++) widen(xyz,lines[i],3);
    for (let i=539;i<=720;i++) widen(xyz,lines[i],2);
  }
  if (number===108) for (let i=5;i<=12;i++) widen(xyz,lines[i],i===12 ? 4 : 6,1);
  return {xyz,colors,strokes:lines};
}

function widen(xyz,line,sides,startCap=0,endCap=startCap) {
  const lo=line.reduce((a,b)=>Math.min(a,b))+startCap, hi=line.reduce((a,b)=>Math.max(a,b))-endCap;
  for (let i=lo;i+sides-1<=hi;i+=sides) {
    const center=[0,0,0];
    for (let j=i;j<i+sides;j++) for (let k=0;k<3;k++) center[k]+=xyz[3*j+k]/sides;
    for (let j=i;j<i+sides;j++) {
      const v=center.map((x,k)=>xyz[3*j+k]-x), r=Math.hypot(...v);
      if (r>.0001 && r<.007) for (let k=0;k<3;k++) xyz[3*j+k]=center[k]+v[k]*.007/r;
    }
  }
}

// One unbroken line draws each of these figures. Split between triangles
// in drawing order at the base of each loop, before simplifying the tube.
const wire = {
  '73/0': {B:[0,.47],H:[.47,.617],L:[.617,.775],T:[.775,.88],R:[.88,1]},
  '74/0': {B:[0,.46],H:[.46,1]},
  '76/0': {B:[0,.30],H:[.30,.45,.8,1],L:[.45,.545],T:[.545,.636],R:[.636,.8]},
  '110/2': {R:[0,.56],T:[.56,.85],L:[.85,1]},
};

function split(indices,xyz,axis,accept) {
  const clipped=[];
  for (let i=0;i<indices.length;i+=3) {
    const [a,b,c]=indices.slice(i,i+3);
    if (accept((xyz[3*a+axis]+xyz[3*b+axis]+xyz[3*c+axis])/3)) clipped.push(a,b,c);
  }
  return clipped;
}

const srgb = v => Math.round(255*(v<=.0031308 ? v*12.92 : 1.055*v**(1/2.4)-.055));
function pack({xyz,colors,strokes}, number, name, selection) {
  const blocks=[];
  const turn=facing(number);
  for (const entry of selection.split(',')) {
    const [,start,end=start,section]=entry.match(/^(\d+)(?:-(\d+))?([LRTBH]?)$/);
    for (let id=Number(start);id<=Number(end);id++) {
      let src=strokes[id];
      const ranges=wire[number+'/'+id]?.[section];
      if (ranges) {
        const cuts=ranges.map(t=>3*Math.round(src.length/3*t));
        src=src.slice(cuts[0],cuts[1]).concat(cuts.length>2 ? src.slice(cuts[2],cuts[3]) : []);
      } else if (number===108 && id===6) {
        // Broken Off trails a wire from its left eye down to the ground.
        src=split(src,xyz,1,y=>section==='B' ? y<.1 : y>=.1);
      } else if (number===53 && id===26) {
        // Borderline Pathetic draws every petal with the same stroke.
        src=split(src,xyz,1,y=>section==='T' ? y>.2 : y<=.2);
        if (section!=='T') src=split(src,xyz,0,x=>section==='L' ? x<.06 : x>=.06);
      } else if (number===64 && id===14) {
        // Halftime winds the stem and the white spiral in one pass.
        src=split(src,xyz,1,y=>section==='B' ? y<-.18 : y>=-.18);
      } else if (section) src=split(src,xyz,0,x => section==='L' ? x<0 : x>=0);
      if (number===10 && id===37) src=split(src,xyz,1,y => y>-.297);
      const count=src.length/3;
      // Simplify each color separately so tiny teeth and iris dots survive.
      const radius = k => {
        let lo=Infinity, hi=-Infinity;
        for (const v of src) {
          lo=Math.min(lo,xyz[3*v+k]);
          hi=Math.max(hi,xyz[3*v+k]);
        }
        return hi-lo;
      };
      const thin=Math.min(radius(0),radius(1),radius(2))<.035;
      const fraction=number===15 || number===4 ? .07 : .16;
      const detailed=name.startsWith('eye') || name==='face' || name==='jaw';
      // Nose Growth has hundreds of short colour changes. A 36-face
      // minimum on every stripe made it cost several whole flowers.
      const stripe=number===15 && !detailed || number===13 && name==='stem' ||
        number>16 && (Number(end)-Number(start)>15 || !detailed && thin);
      const budget=ranges && id===0 ? 360 : number===64 && id===14 ? (name==='stem' ? 300 : 980) :
        stripe ? Math.max(thin ? 6 : 12,Math.min(72,Math.round(count*.038))) :
        Math.max(!detailed && thin ? 10 : 36,Math.min(152,Math.round(count*fraction)));
      const [reduced]=count>budget ?
        MeshoptSimplifier.simplify(new Uint32Array(src),xyz,3,3*budget,1,['Sparse']) : [src];
      // A small closed dab can collapse to zero faces. Keep its paint.
      const idx=reduced.length ? reduced : src;
      assert.ok(idx.length,'empty stroke '+number+'/'+id);
      const verts=[...new Set(idx)], local=new Map(verts.map((v,i)=>[v,i]));
      const stride=verts.length>255 ? 2 : 1;
      const block=Buffer.alloc(7+verts.length*6+idx.length*stride);
      for (let j=0;j<3;j++) block[j]=srgb(colors[4*verts[0]+j]);
      block.writeUInt16LE(verts.length,3);
      block.writeUInt16LE(idx.length/3,5);
      let offset=7;
      for (const v of verts) {
        const point=turn(xyz[3*v],xyz[3*v+1],xyz[3*v+2]);
        for (const value of point) offset=block.writeInt16LE(Math.round(value*32768),offset);
      }
      for (const i of idx) offset=block.writeUIntLE(local.get(i),offset,stride);
      blocks.push(block);
    }
  }
  return Buffer.concat(blocks).toString('base64');
}

await MeshoptSimplifier.ready;
const output=['// Generated by rax/bin/bake-flowers.mjs. Edit flower-strokes.mjs to change the cast.',
  'export const flowerMeshes = ['];
for (const [number,recipe] of flowers.entries()) {
  const original=await sculpture(number);
  output.push('  { title: '+JSON.stringify(sources[number][0])+',');
  for (const [name,selection] of Object.entries(recipe)) {
    output.push('    '+name+': "'+pack(original,number,name,selection)+'",');
  }
  output.push('  },');
}
output.push('];','');
await writeFile(new URL('../flower-meshes.mjs',import.meta.url),output.join('\n'));
