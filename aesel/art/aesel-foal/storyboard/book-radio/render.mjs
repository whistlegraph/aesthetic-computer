// Run with node render.mjs. The numbered voice takes correspond to story.json.
// The live $roz frames are from Lorita's capture of @jeffrey's KidLisp piece.
import { createCanvas, loadImage } from "canvas";
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { renderBed } from "../../../../../marketing/podcast/bin/jingle.mjs";

const home = path.dirname(fileURLToPath(import.meta.url));
const file = (...parts) => path.join(home, ...parts);
const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "foal-render-"));
const scratch = (name) => path.join(tmp, name);
const run = (command, args) => execFileSync(command, args, { encoding: "utf8" });
function render(inputs, output, seconds, args) {
  const files = Object.entries(inputs).flatMap(([key, name]) => ["--input", key+"="+name]);
  execFileSync("ac-render", ["--remote-only", ...files, "--output", output,
    "--duration", String(seconds), "--", ...args], {stdio:"inherit"});
}
const fps = 15, width = 720, height = 816, panel = 450;
const story = JSON.parse(fs.readFileSync(file("story.json"), "utf8"));
const source = fs.readFileSync(file("..", "media", "roz.lisp"), "utf8").trim().split("\n");
const sheet = await loadImage(file("story-art.png"));
const movie = await Promise.all(fs.readdirSync(file("media")).filter(n => /^f\d+\.png$/.test(n)).sort().map(n => loadImage(file("media",n))));
const surface = createCanvas(width, height);
const g = surface.getContext("2d");
const paper = "#fcf1df", graphite = "#392c38";

// The first shape follows the printed sheet. The second masks foreground
// ears, hooves and ribbon so the camera footage stays behind the drawing.
const screens = {
  0: [[[293,120],[424,104],[396,297],[251,301]],[[293,120],[424,104],[396,297],[251,301],[266,246],[280,242],[294,232],[303,214],[305,205],[293,202],[276,206]]],
  1: [[[269,109],[419,93],[381,290],[225,294]]],
  2: [[[151,113],[258,101],[229,259],[119,261]],[[151,113],[258,101],[237,207],[216,206],[196,210],[175,225],[158,237],[158,219],[149,208],[149,195],[140,184]]],
  3: [[[307,114],[428,101],[405,255],[276,257]],[[307,114],[428,101],[405,255],[295,256],[299,240],[309,216],[317,189],[315,174],[309,168],[296,170]]],
  6: [[[199,58],[329,48],[295,216],[164,213]],[[199,58],[329,48],[295,216],[219,211],[219,202],[233,184],[242,180],[247,159],[229,164],[222,181],[207,193],[202,191],[208,178],[205,163],[198,156],[192,156],[190,140],[184,124]]]
};
function polygon(ctx, points) {
  ctx.beginPath();
  points.forEach(([x,y],i) => i ? ctx.lineTo(x,y) : ctx.moveTo(x,y));
  ctx.closePath();
}
function screen(i,t) {
  const data = screens[i];
  if (!data) return;
  const [[tl,tr,br,bl],mask] = data;
  const frame = movie[Math.floor(t*9+i*3)%movie.length];
  g.save();
  polygon(g, mask || data[0]); g.clip();
  g.imageSmoothingEnabled = false;
  // Thin affine strips approximate the original four-corner perspective.
  const lerp = (a,b,n) => a.map((v,j) => v+(b[j]-v)*n);
  for(let j=0;j<40;j++) {
    const a=lerp(tl,bl,j/40), b=lerp(tr,br,j/40), c=lerp(tl,bl,(j+1)/40);
    g.save();
    g.transform(b[0]-a[0],b[1]-a[1],c[0]-a[0],c[1]-a[1],a[0],a[1]);
    g.drawImage(frame,0,frame.height*j/40,frame.width,frame.height/40,0,0,1,1.17);
    g.restore();
  }
  g.restore();
}
function code(t) {
  g.fillStyle="#19191f"; g.fillRect(0,0,panel,panel);
  g.fillStyle="#f1e8d6"; g.font="bold 33px Menlo"; g.fillText("$roz",26,59);
  g.font="15px Menlo"; g.fillStyle="#b4c5cb"; g.fillText("KidLisp · @jeffrey",26,88);
  const lines=[source[2],source[3].split(" (zoom")[0],"(zoom 1.1)"];
  g.font="bold 19px Menlo"; g.fillStyle="#eacc8e";
  lines.forEach((s,i)=>g.fillText(s,26,156+32*i));
  g.imageSmoothingEnabled=false;
  const im=movie[Math.floor(t*9)%movie.length];
  g.drawImage(im,0,Math.floor(im.height/3),im.width,Math.floor(im.height*0.46),0,258,panel,192);
}
function draw(i,t,seconds,board=false) {
  g.resetTransform(); g.fillStyle=paper; g.fillRect(0,0,width,height); g.save();
  g.scale(width/panel,width/panel); g.beginPath();g.rect(0,0,panel,panel);g.clip();
  const liveInsert=i===1 && !board && t>seconds*.43;
  if(i===0 && !board && t<seconds*.47) code(t);
  else if(liveInsert) {
    g.imageSmoothingEnabled=false;
    g.drawImage(movie[Math.floor(t*9)%movie.length],0,0,panel,panel);
  } else {
    const zoom=1.012+(board?0:.022*t/seconds);
    g.translate(panel/2,panel/2);g.scale(zoom,zoom);g.translate(-panel/2,-panel/2);
    g.imageSmoothingEnabled=true;
    const sw=sheet.width/4,sh=sheet.height/2;
    g.drawImage(sheet,Math.round((i%4)*sw)+1,Math.round(Math.floor(i/4)*sh)+1,sw-3,sh-3,0,0,panel,panel);
    screen(i,t);
  }
  g.restore();
  g.fillStyle=graphite;g.textAlign="center";g.textBaseline="middle";
  g.font=([2,6].includes(i)?"bold 37px Menlo":"39px Georgia");
  g.fillText(story[i][0],width/2,768,width-44);
  g.textAlign="left";g.textBaseline="alphabetic";
}
try {
  const inputs={pictures:scratch("pictures.mjpg"),bed:scratch("bed.wav")};
  const track=fs.openSync(inputs.pictures,"w");
  const board=createCanvas(width*4,height*2);
  const bg=board.getContext("2d"), filters=[], voices=[];
  let totalFrames=0;
  for(const [i] of story.entries()) {
    const voice=file("narration",(i+1)+".mp3");
    inputs["line"+i]=voice;
    const duration=Number(run("ffprobe",["-v","error","-show_entries","format=duration","-of","csv=p=0",voice]).trim());
    const frames=Math.ceil((duration+.85)*fps), seconds=frames/fps;
    for(let j=0;j<frames;j++) {
      draw(i,j/fps,seconds);
      fs.writeSync(track,surface.toBuffer("image/jpeg",{quality:.90}));
    }
    draw(i,.63,seconds,true);bg.drawImage(surface,(i%4)*width,Math.floor(i/4)*height);
    const delay=Math.round(totalFrames*1000/fps+250);
    filters.push("["+(i+2)+":a]highpass=f=70,volume=0.9,adelay="+delay+":all=1[v"+i+"]");
    voices.push("[v"+i+"]");totalFrames+=frames;
  }
  fs.closeSync(track);
  fs.writeFileSync(file("board.jpg"),board.toBuffer("image/jpeg",{quality:.9}));
  const seconds=totalFrames/fps;
  renderBed(seconds+.1,inputs.bed,{kit:"felt"});
  filters.push("[1:a]volume=0.15,afade=t=in:d=0.5,afade=t=out:st="+(seconds-1)+":d=1[m]",
    voices.join("")+"[m]amix=inputs=9:normalize=0,alimiter=limit=0.92[a]");
  const args=["-f","mjpeg","-framerate",String(fps),"-i","@input:pictures","-i","@input:bed",
    ...story.flatMap((_,i)=>["-i","@input:line"+i]),"-filter_complex",filters.join(";"),
    "-map","0:v","-map","[a]","-c:v","libx264","-preset","veryfast","-crf","18","-pix_fmt","yuv420p",
    "-c:a","aac","-b:a","160k","-t",String(seconds),"-movflags","+faststart","@output"];
  render(inputs,file("foal-animatic.mp4"),seconds,args);
  render({movie:file("foal-animatic.mp4")},file("foal-animatic.gif"),seconds,["-i","@input:movie",
    "-vf","fps=6,scale=360:-1:flags=lanczos,split[x][y];[x]palettegen=stats_mode=diff[p];[y][p]paletteuse=dither=bayer:bayer_scale=4",
    "-an","-loop","0","@output"]);
  console.log(seconds.toFixed(2)+" seconds · "+totalFrames+" frames");
} finally {fs.rmSync(tmp,{recursive:true,force:true});}
