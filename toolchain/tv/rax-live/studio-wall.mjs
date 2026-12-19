// Open regular, signed-in Chrome app windows. No remote debugging, copied
// profiles, ingest credentials, private sessions or injected chat input.
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { homedir } from "node:os";
import { join } from "node:path";
import { readFile, writeFile, mkdir, rename } from "node:fs/promises";
import { destinations, videoId, placements } from "./wall/layout.mjs";

const exec = promisify(execFile);
const state = join(homedir(), ".local/state/rax-tv");
const lastFile = join(state,"last-video");
export async function rememberVideo(id) {
  if (!videoId(id)) throw Error("Expected a public YouTube video ID");
  await mkdir(state,{recursive:true,mode:0o700});
  await writeFile(lastFile+".tmp",id+"\n",{mode:0o600});
  await rename(lastFile+".tmp",lastFile);
}

export function monitors(text) {
  const displays=[];
  for(const line of text.split("\n")) {
    const m=line.match(/^\s*\d+:\s+(\S+)\s+(\d+)(?:\/\d+)?x(\d+)(?:\/\d+)?([+-]\d+)([+-]\d+)\s/);
    if(!m) continue;
    const [,name,width,height,left,top]=m;
    displays.push({isPrimary:name.includes("*"),workArea:{
      width:Number(width),height:Number(height)-64,left:Number(left),top:Number(top)+34,
    }});
  }
  return displays;
}

export async function openWall(id,run=exec) {
  const urls=destinations(id);
  const raw=await run("xrandr",["--listmonitors"],{timeout:3000}).catch(()=>({stdout:""}));
  const layout=placements(monitors(raw.stdout));
  for (const [i,url] of urls.entries()) {
    const {width,height,left,top}=layout[i];
    await run(join(import.meta.dirname,"studio-chrome"),[
      ...(width ? ["--window-position="+left+","+top,"--window-size="+width+","+height] : []),
      "--app="+url
    ],{timeout:6500});
  }
}

export async function wallVideo(folder=state) {
  const load=async path=>readFile(join(folder,path),"utf8").catch(error=>{
    if(error.code!=="ENOENT")throw error;
  });
  const show=await load("studio.json");
  const id=show ? JSON.parse(show).event?.id : (await load("last-video"))?.trim();
  if(show && !id) throw Error("Studio is still preparing the current event");
  if(id!==undefined && !videoId(id)) throw Error("Invalid video");
  return id;
}

if (import.meta.main) {
  if (process.argv.length>3 || (process.argv[2] && !videoId(process.argv[2]))) {
    console.error("Use rax-tv studio-wall [YouTube video ID]");
    process.exitCode=2;
  } else {
    try {await openWall(process.argv[2] || await wallVideo());}
    catch {console.error("Check the studio event and Chrome windows.");process.exitCode=1;}
  }
}
