// The standalone page: one canvas, no prompt. AC runs disks/uni.mjs, which
// opens the room under itself; here the ship lands by going to /rax/ and comes
// back with the browser's Back.
import { createFrameRenderer } from "../lib/gpu-frame-renderer.mjs";
import { makeAtlas } from "./atlas.mjs";
import { Cockpit, flightKey } from "./cockpit.mjs";
import { readRelease } from "./strips.mjs";
import { readGamepads } from "../lib/gamepad.mjs";
import { projectPixelFrame, stepPixelDensity } from "../lib/pixel-frame.mjs";

const canvas = document.querySelector("canvas");
function stored(key) {
  try { return JSON.parse(sessionStorage.getItem(key)); } catch { return null; }
}
const meterKey="ac:fps-hud";
let changeDensity = () => {};
const cockpit = new Cockpit(stored(flightKey), {
  save(ship) { try { sessionStorage.setItem(flightKey,JSON.stringify(ship)); } catch {} },
  visit(room) { location.assign(room ? "/rax/?room="+encodeURIComponent(room) : "/rax/"); },
  open(address) { location.assign(/^https?:/.test(address) ? address : "/"+address); }, // 🌌 a MIME (uni/mimes.mjs)
  density: step => changeDensity(step), // View + D-pad, as in rax
  debug: () => setProfiler(!cockpit.profiler), // L3 + R3 held
  fullscreen() { // View held, as in rax: the app's window, else the page
    if (window.acElectron?.toggleRaxFullscreen) return window.acElectron.toggleRaxFullscreen();
    if (document.fullscreenElement) document.exitFullscreen?.(); else document.documentElement.requestFullscreen?.()?.catch?.(() => {});
  },
});
function setProfiler(on) {
  cockpit.setProfiler(on);
  try { localStorage.setItem(meterKey,on?"1":"0"); } catch {}
}
cockpit.setTheme(location.pathname.match(/\/uni~(light|dark|ambient)\/?$/)?.[1]);
function resume() { cockpit.resume(stored("rax-eye")); }
readRelease().then(release => { cockpit.release = release; }); // (rax's build, for the top right)
resume();
window.addEventListener("pageshow",resume);
window.addEventListener("pagehide",() => cockpit.save());
window.addEventListener("blur",() => cockpit.clearInput());
document.addEventListener("visibilitychange",() => { cockpit.clearInput(); cockpit.save(); });

async function start() {
  const atlas=makeAtlas();
  const renderer=await createFrameRenderer(canvas);
  if (!renderer) throw new Error("GPU renderer unavailable");
  const backend = renderer.backend === "webgpu" ? "WebGPU" : "WebGL2";
  cockpit.backend=renderer.backend;
  cockpit.software=renderer.software;
  const defaultDensity=matchMedia("(pointer:coarse)").matches ? 2 : 1;
  let density;
  try { density=parseFloat(sessionStorage.getItem("ac-density")); } catch {}
  const effectiveDensity=()=>Number.isFinite(density) && density>0 ? density :
    renderer.software ? Math.max(defaultDensity,Math.ceil(Math.max(innerWidth,innerHeight)/448)) : defaultDensity;
  function resize() {
    const grid=projectPixelFrame(innerWidth,innerHeight,devicePixelRatio,effectiveDensity(),0);
    if(canvas.width!==grid.width) canvas.width=grid.width;
    if(canvas.height!==grid.height) canvas.height=grid.height;
    canvas.style.width=grid.projectedWidth+"px"; canvas.style.height=grid.projectedHeight+"px";
  }
  resize();
  window.addEventListener("resize",resize);
  // AC's density steps: 0 returns to the default, a sharper picture is a smaller density.
  changeDensity = step => {
    density=step===0?defaultDensity:stepPixelDensity(effectiveDensity(),step,devicePixelRatio);
    try { sessionStorage.setItem("ac-density",String(density)); } catch {}
    resize();
  };
  window.addEventListener("keydown",e=>{
    if (!(e.ctrlKey || e.metaKey) || e.altKey || !["+","=","-","0"].includes(e.key)) return;
    e.preventDefault(); e.stopPropagation();
    changeDensity(e.key==="0"?0:e.key==="-"?-1:1);
  },{capture:true});
  try { cockpit.setProfiler(localStorage.getItem(meterKey)==="1"); } catch {}
  window.addEventListener("storage",e=>{ if(e.key===meterKey) cockpit.setProfiler(e.newValue==="1"); });
  function key(e,down) {
    if (e.altKey || e.ctrlKey || e.metaKey) return;
    if (e.code==="Backquote" || e.key==="`") {
      e.preventDefault();
      if (down && !e.repeat) setProfiler(!cockpit.profiler);
      return;
    }
    const name = e.code==="Space"?"space":e.key.toLowerCase();
    if (cockpit.key(name,down)) e.preventDefault();
  }
  window.addEventListener("keydown",e => key(e,true));
  window.addEventListener("keyup",e => key(e,false));
  function point(kind,e) {
    const rect = canvas.getBoundingClientRect();
    cockpit.pixel = rect.width/canvas.width;
    cockpit.point(kind,e.pointerId,(e.clientX-rect.left)*canvas.width/rect.width,(e.clientY-rect.top)*canvas.height/rect.height,
      {right:e.button===2 || (e.buttons&2)===2,touch:e.pointerType==="touch"});
  }
  canvas.onpointerdown = e => { canvas.focus(); canvas.setPointerCapture(e.pointerId); point("down",e); };
  canvas.onpointermove = e => point("move",e);
  canvas.onlostpointercapture = e => point("up",e);
  canvas.oncontextmenu = e => e.preventDefault();
  canvas.addEventListener("wheel",e => { e.preventDefault(); cockpit.zoom(e.deltaY); },{passive:false});
  let before = 0, lastStatus = "";
  function draw(now) {
    const w=canvas.width, h=canvas.height;
    cockpit.focused=document.hasFocus();
    cockpit.pads=cockpit.focused?readGamepads():[];
    cockpit.step(before ? (now-before)/1000 : 0,now);
    const frame = cockpit.draw(w,h,now);
    renderer.render(frame.buffer.subarray(0,frame.length),null,null,atlas,cockpit.bigImage||null,cockpit.profiler?cockpit.reportTime:null);
    const status = cockpit.status+" · "+cockpit.ship.camera;
    if (status!==lastStatus) { document.title="uni · "+backend+" · "+status; lastStatus=status; }
    before=now; requestAnimationFrame(draw);
  }
  canvas.focus(); requestAnimationFrame(draw);
}
start().catch(error => { document.title="uni · "+error.message; console.error(error); });
