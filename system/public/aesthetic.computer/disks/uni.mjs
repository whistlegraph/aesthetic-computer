// uni, 2026.12.11
// Fly a ship through the space outside Rax, and land on the cube to go in.
//
// Leaving the room moors the ship where the drone was left.
//
//   uni          ambient colours (the sky drifts as the ship moves)
//   uni dark     uni light     uni ambient
//
// The hand is rax's drone (rax/INPUT.md): WASD or the left stick fly, the
// arrows or the right stick look, E or RT is fast, Y or V changes the view,
// B heads home. Space or A lifts off and lands; F or X goes in. C or View
// opens the chart. Outside the ship the mouse is EVE's: left-drag orbits,
// right-drag looks around, the wheel zooms. A finger on the sky flies and steers.
import { makeAtlas } from "../uni/atlas.mjs";
import { Cockpit, flightKey, keys } from "../uni/cockpit.mjs";
import { readRelease } from "../uni/strips.mjs";

let cockpit, atlas, sendAtlas, error, bootId = 0, previous = 0, warmed = false, bootedAt = 0;
// The pads as rax's Controller wants them, kept up from AC's pad events.
const pads = new Map();
const padOf = (index,id) => {
  if (!pads.has(index)) pads.set(index,{id:id||"pad",index,connected:true,mapping:"standard",axes:[0,0,0,0],
    buttons:Array.from({length:17},()=>({pressed:false,value:0}))});
  return pads.get(index);
};
const sheet = (send,action,value) => send({type:"rax:sheet",content:{action,value}});

export async function boot({ gpuFrame, store, send, jump, params=[] }) {
  const id = ++bootId;
  cockpit = null; atlas = null; sendAtlas = true; previous = 0; error = ""; warmed = false;
  pads.clear();
  gpuFrame.probe();
  try {
    // This tab's flight, and where rax last had its drone ("rax-eye", written by rax).
    const [saved, eye] = await Promise.all([store.retrieve(flightKey,"session"),store.retrieve("rax-eye","session")]);
    if (id!==bootId) return;
    atlas = makeAtlas();
    cockpit = new Cockpit(saved,{
      drawsMeter: true, // AC draws the panel. The standalone cockpit draws its own.
      save(ship) { store[flightKey] = ship; store.persist(flightKey,"session"); },
      // The room opens under this page, as it does under the prompt (lib/rax-sheet.mjs).
      visit: room => sheet(send,"visit",room || undefined),
      open: address => jump(address), // 🌌 a MIME, opened from beside its star (uni/mimes.mjs)
      fullscreen: () => send({type:"fullscreen-enable"}),
    });
    cockpit.label = "uni";
    cockpit.setTheme(params[0]);
    cockpit.resume(eye);
    const shown = cockpit;
    readRelease().then(release => { if (shown===cockpit) shown.release = release; }); // (rax's build, for the top right)
    bootedAt = performance.now();
  } catch (e) { if (id===bootId) error = e.message; }
}

export function frameMeterRows() {
  return cockpit?.meterRows() ?? [];
}

export function paint({ screen, gpuFrame, wipe, hud, send, handle }) {
  if (!cockpit || !gpuFrame.available) {
    wipe(8,14,32).ink(166,214,198).write(error || (cockpit?"Waiting for GPU":"Loading uni"),{center:"xy"});
    return;
  }
  const now = performance.now();
  // Rax loads once the ship is beside it, so the way in does not wait.
  if (!warmed && now-bootedAt>1200 && (cockpit.ship.docked || cockpit.inReach)) { warmed = true; sheet(send,"ready"); }
  cockpit.label = hud?.hidden?.() ? null : "uni";
  cockpit.handle = handle?.() || null; // (the name in the bottom left, as rax has it)
  cockpit.setProfiler(Boolean(hud?.frameChartBounds?.()));
  cockpit.backend=gpuFrame.backend;
  cockpit.software=gpuFrame.software;
  cockpit.pads=[...pads.values()];
  cockpit.step(previous ? (now-previous)/1000 : 0,now); previous = now;
  const frame = cockpit.draw(screen.width,screen.height,now);
  gpuFrame.send(frame.take(),false,null,sendAtlas?atlas:null,cockpit.takeBig(),true); // (a MIME's picture when it changes: uni/mime-look.mjs)
  sendAtlas = false;
}

export function act({ event:e, pen, store, send, display, screen }) {
  if (!cockpit) return;
  if (display?.width && screen?.width) cockpit.pixel = display.width/screen.width;
  // The paper lifts off the room at once (there is no caret to wait for), its
  // reticle starting on the cube; and when it is home the ship is moored again.
  if (e.is("rax:caret:lift")) { sheet(send,"caret-lifted",{trip:e.trip,rect:cockpit.reticle}); return; }
  if (e.is("rax:caret:home")) {
    const active = cockpit;
    previous = 0;
    store.retrieve("rax-eye","session").then(eye => { if (active===cockpit) active.resume(eye); });
    return;
  }
  if (e.is("gamepad")) {
    const pad = padOf(e.gamepad,e.gamepadId);
    if (e.is("gamepad:"+e.gamepad+":axis") && e.axis<4) pad.axes[e.axis]=e.value;
    if (e.is("gamepad:"+e.gamepad+":button") && e.button<17) {
      const value = e.action==="release"?0:(e.value??1);
      pad.buttons[e.button]={pressed:value>.5,value};
    }
  }
  if (e.is("scroll")) cockpit.zoom(e.y);
  if (e.is("defocus")) { cockpit.focused=false; cockpit.clearInput(); pads.clear(); cockpit.save(); return; }
  if (e.is("focus")) cockpit.focused=true;
  for (const key of keys) {
    if (e.is("keyboard:down:"+key)) cockpit.key(key,true);
    if (e.is("keyboard:up:"+key)) cockpit.key(key,false);
  }
  if (pen) {
    const at = [e.pointer ?? 0,e.x ?? pen.x,e.y ?? pen.y,{touch:e.device==="touch",right:e.button===2}];
    if (e.is("touch")) cockpit.point("down",...at);
    if (e.is("draw")) cockpit.point("move",...at);
    if (e.is("lift")) cockpit.point("up",...at);
  }
}

export function leave() { ++bootId; cockpit?.save(); cockpit=null; pads.clear(); }
export function meta() { return {title:"uni",desc:"Fly a ship through the space outside Rax, and land on the cube to go in."}; }
