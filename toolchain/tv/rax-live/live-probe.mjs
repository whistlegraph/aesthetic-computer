// A read-only TikTok viewer check. No account session, rental, player
// profile, saved video or chat. All measurements use decoded media.
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { publicVideo } from "./live-status.mjs";

async function decode(tool,bytes,args) {
  const job=promisify(execFile)(tool,["-v","error","-protocol_whitelist","pipe","-threads","1",
    "-f","flv","-i","pipe:0",...args],{timeout:45000,maxBuffer:16*1024*1024,encoding:"buffer"});
  job.child.stdin.on("error",()=>{});
  job.child.stdin.end(bytes);
  return (await job).stdout;
}

function timeline(packets,stream) {
  const times=packets.filter(p=>p.stream_index===stream.index)
    .map(p=>Number(p.pts_time)).filter(Number.isFinite).sort((a,b)=>a-b);
  const seconds=times.at(-1)-times[0];
  if (!(seconds>1)) throw Error("Short sample");
  return {
    seconds:+seconds.toFixed(3),rate:+((times.length-1)/seconds).toFixed(3),
    maxGapMs:Math.round(1000*Math.max(...times.slice(1).map((t,i)=>t-times[i]))),
  };
}

export function soundLevel(pcm) {
  // 10 ms blocks at 48 kHz, two channels, signed 16-bit PCM.
  const block=1920, n=Math.floor(pcm.length/block);
  if (!n) throw Error("No decoded audio");
  let sum=0,peak=0,quiet=0,longest=0;
  for(let i=0;i<n;i++) {
    let power=0;
    for(let j=i*block;j<(i+1)*block;j+=2) {
      const v=pcm.readInt16LE(j)/32768;
      peak=Math.max(peak,Math.abs(v));
      power+=v*v;
    }
    sum+=power;
    quiet=power/960<1e-7 ? quiet+10 : 0;
    longest=Math.max(longest,quiet);
  }
  return {rmsDbfs:+(10*Math.log10(Math.max(1e-12,sum/(960*n)))).toFixed(1),
    peak:+peak.toFixed(4),quietMs:longest};
}

export async function inspect(bytes) {
  if (bytes.toString("ascii",0,3)!=="FLV") throw Error("No FLV");
  const {packets,streams}=JSON.parse(await decode("ffprobe",bytes,["-show_entries",
    "stream=index,codec_type,width,height,channels,sample_rate,codec_name:packet=stream_index,pts_time","-of","json"]));
  const v=streams.find(s=>s.codec_type==="video"),a=streams.find(s=>s.codec_type==="audio");
  const video=timeline(packets,v),audio=timeline(packets,a);
  const hashes=(await decode("ffmpeg",bytes,["-an","-vf","scale=128:228:flags=fast_bilinear,format=gray",
    "-fps_mode","passthrough","-threads","1","-f","framemd5","pipe:1"])).toString()
    .trim().split("\n").filter(line=>line.startsWith("0,")).map(line=>line.split(",").at(-1).trim());
  const repeated=hashes.slice(1).filter((hash,i)=>hashes[i]===hash).length;
  const sound=soundLevel(await decode("ffmpeg",bytes,["-vn","-ac","2","-ar","48000","-f","s16le","pipe:1"]));
  const warnings=[];
  if (v.width<720 || v.height<1280) warnings.push("resolution");
  if (video.rate<29.5 || video.maxGapMs>67 || hashes.length<video.seconds*29.5) warnings.push("cadence");
  if (repeated>hashes.length*.02) warnings.push("repeats");
  if (a.channels!==2 || Number(a.sample_rate)!==48000) warnings.push("audio format");
  if (audio.maxGapMs>24 || Math.abs(video.seconds-audio.seconds)>.25) warnings.push("audio timing");
  if (sound.quietMs>=250) warnings.push("quiet");
  if (sound.peak>=.9999) warnings.push("peak");
  return {ok:warnings.length===0,warnings,seconds:video.seconds,
    video:{codec:v.codec_name,width:v.width,height:v.height,fps:video.rate,frames:hashes.length,
      repeatedThumbnails:repeated,maxGapMs:video.maxGapMs},
    audio:{codec:a.codec_name,hz:Number(a.sample_rate),channels:a.channels,maxGapMs:audio.maxGapMs,...sound}};
}

if (import.meta.main) {
  const seconds=Number(process.argv[2]??12);
  if (process.argv.length>3 || !Number.isInteger(seconds) || seconds<5 || seconds>30) {
    console.error("Use rax-tv remote-probe [5 to 30 seconds]");
    process.exitCode=2;
  } else {
    try {
      const report=await inspect(await publicVideo(seconds*1000));
      console.log(JSON.stringify(report));
      if (!report.ok) process.exitCode=1;
    } catch {
      console.log(JSON.stringify({ok:false,warnings:["public playback unavailable"]}));
      process.exitCode=1;
    }
  }
}
