// Rebuild Alex Freundlich's landing bank from the Sad Campfire gallery.
// node rax/sounds/bake-fire.mjs [path/to/6942774602644868357.mp4]
import { readFileSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { bakeObby } from './bake-obby.mjs';

const archive=new URL('../../system/public/whistlegraph.org/posts.json',import.meta.url);
const {posts}=JSON.parse(readFileSync(archive,'utf8'));
const take=posts.find(p=>p.works.includes('fire') && p.id==='6942774602644868357');
if (!take) throw Error('Missing lower-register Sad Campfire take');

let source=process.argv[2], dir;
try {
  if (!source) {
    const res=await fetch(take.src);
    if (!res.ok) throw Error('Sad Campfire download failed '+res.status);
    dir=mkdtempSync(join(tmpdir(),'rax-fire-'));
    source=join(dir,take.id+'.mp4');
    writeFileSync(source,new Uint8Array(await res.arrayBuffer()));
  }
  bakeObby('fire',source,{attacks:{
    keep:{breath:165,gain:1.85,fade:42,highpass:115},
    stomp:{highpass:115},
  }});
} finally {
  if (dir) rmSync(dir,{recursive:true,force:true});
}
