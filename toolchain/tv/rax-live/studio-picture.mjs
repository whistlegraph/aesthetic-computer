// Profile changes persist across shows. Only an explicit --set or
// --set-channel-picture can reach a creator's file selector.
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { isAbsolute } from "node:path";
import { youtubeApi, myChannel } from "./studio-youtube.mjs";

const run=promisify(execFile);
const platforms=["youtube","twitch","tiktok"];
export async function picture(args,{invoke=run,channel=()=>myChannel(youtubeApi()),signal}={}) {
  const check=args.length===2 && args[0]==="--check";
  const set=args.length===3 && args[0]==="--set" && [...platforms,"all"].includes(args[1]);
  const path=args.at(-1);
  if ((!check && !set) || !path || !isAbsolute(path)) throw Error("Expected a local image");
  const submit=async words=>{
    const {stdout}=await invoke("python3",["-B","studio_profile.py",...words],
      {timeout:70000,signal,maxBuffer:4096});
    return stdout.trim();
  };
  const verified=await submit(["check",path]);
  if (check) return [verified];
  const list=args[1]==="all"?platforms:[args[1]];
  const id=list.includes("youtube") ? await channel() : "-";
  if (list.includes("youtube") && !/^UC[\w-]{22}$/.test(id)) throw Error("Check the signed-in YouTube account");
  const results=[];
  for (const service of list) {
    if (signal?.aborted) throw Error("Show ended");
    console.log("Updating "+service+" profile");
    results.push(await submit(["set",path,service,service==="youtube"?id:"-"]));
    console.log(service+" submitted");
  }
  return results;
}

if (import.meta.main) {
  const args=process.argv.slice(2);
  try {
    const result=await picture(args);
    if (args[0]==="--check") console.log(result[0]);
  } catch {
    console.error("Check the image and the active profile editor. Earlier submissions may already be visible.");
    process.exitCode=1;
  }
}
