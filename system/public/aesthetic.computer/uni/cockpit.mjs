// The ship's controls and HUD, shared by the AC piece (disks/uni.mjs) and the
// standalone page (uni.mjs). The hand is rax's: its Controller reads the pad
// (rax/INPUT.md, the drone), its drone axes fly, and a place is written in the
// colours of its axes.
import { GpuFrame } from "../lib/gpu-frame.mjs";
import { bearing, berth, capturePad, clamp, difference, land, RAD, reading, restored, rax, padPosition, speed, steer, themes, tick, vector, wrap } from "./flight.mjs";
import { label, rgb, shadowed } from "./atlas.mjs";
import { drawSky } from "./sky.mjs";
import { nearest, REACH } from "./mimes.mjs";
import { lookAt, fields } from "./mime-look.mjs";
import { drawDash } from "./dash.mjs";
import { droneAxes } from "../lib/drone-controls.mjs";
import { createFrameChart } from "../lib/frame-chart.mjs";
import { Controller, LOOK, TURN_RIM, TURN_BOOST, TURN_RAMP } from "../../../../rax/controller.mjs";
import { AXIS } from "../../../../rax/symbols.mjs";
import { ROW, placeSpans, topLeft } from "../../../../rax/hud-strips.mjs";
import { drawSpans, smallSpanWidth } from "../../../../rax/highlight.mjs";
import { smallWidth } from "../../../../rax/paint.mjs";
import { INK, actionRow, drawCard, drawFoot, drawTopRight, legendRows, painter, readHandleColors } from "./strips.mjs";
import { dashLayout } from "./dash.mjs";

export const flightKey = "uni:flight";
export const ZOOM_NEAR = .65, ZOOM_FAR = 240;
const LOOK_RANGE = 9; // 🔭 how near a MIME before the ship looks at it closely (chart units)
export const keys = ["space","x","f","g","b","c","y","v","t","escape","w","s","a","d","e","arrowleft","arrowright","arrowup","arrowdown","-","="];
const mint = [166,214,198], dim = [148,170,187], peach = [255,191,153], panel = [13,22,39];
// Type on the sky: paper with a dark shadow, or ink with a pale one on Light.
const paper = { ink:[236,242,238], shade:[12,14,20], soft:dim, key:mint, axis:[AXIS.x,AXIS.y,AXIS.z].map(rgb) };
const print = { ink:[32,40,52], shade:[244,246,240], soft:[82,96,110], key:[14,112,104],
  axis:[AXIS.x,AXIS.y,AXIS.z].map(c=>rgb(c).map(v=>Math.round(v*.58))) };
// The stick, arrow, drag and finger rates are rax's: LOOK in rax/controller.mjs (INPUT.md 8.2).

export class Cockpit {
  // host: save(ship), visit(room), and optionally density(step) and debug().
  constructor(saved, host) {
    this.ship = restored(saved);
    this.host = host;
    this.save = () => host.save(this.ship);
    this.frame = new GpuFrame();
    this.controller = new Controller();
    this.pads = [];       // standard pads, set by the host before each step
    this.focused = true;
    this.input = "keys";  // keys | pad | touch: whichever hand moved last names the hints
    this.label = null;    // the AC corner label's word, drawn in this frame's list
    this.held = new Set();
    this.codes = new Set();
    // The mouse outside is EVE's: the left button orbits the eye about the
    // ship, the right one looks around from where the eye is (leaving heading
    // and course alone), and the wheel moves the eye in and out.
    this.orbit = {yaw:17,pitch:-13,distance:1.45};
    // 🎥 How far out of the seat the eye is, 0 in it and 1 outside: it swings between them rather than cutting.
    this.orbit.swing = Number(this.ship?.camera==="exterior");
    this.gaze = {yaw:0,pitch:0};
    this.pixel = 1; // CSS pixels in one of the canvas's, kept up by the page: a drag is measured in the hand's pixels
    this.centring = false;
    this.hits = [];
    this.chart = false;
    this.drag = null;
    this.throttle = null;
    this.rim = 0;
    this.entering = 0;
    this.saved = 0;
    this.scene = null;
    this.profiler=false;
    this.frameChart=createFrameChart();
    this.backend="";
    this.software=false;
    this.lastBuild=0;
    this.timing=null;
    this.reportTime=(kind,ms)=>{ if(this.profiler) this.timing={kind,ms}; };
    // Rax's corners (strips.mjs), from the host: the build served ({ version, commit }, rax's /health) and the
    // signed-in handle ("@name"), each null when not known.
    this.release = null;
    this.handle = null;
    this.legendAt = 0; this.legendInput = ""; this.legendDocked = null; // (the controls are shown a while after the hand or the mooring changes, as rax's are)
  }

  setProfiler(on) {
    if (on===this.profiler) return;
    this.profiler=on; this.timing=null; this.lastBuild=0; this.frameChart.reset();
  }

  meterRows() {
    if (!this.profiler || !this.scene) return [];
    const rows = ["Build " + this.lastBuild.toFixed(1) + "ms"];
    if (this.software) rows.unshift("CPU");
    if (this.timing) rows.push(this.timing.kind + " " + this.timing.ms.toFixed(1) + "ms");
    const { count, batches } = this.scene;
    rows.push(count + (count === 1 ? " face" : " faces"), batches + (batches === 1 ? " draw" : " draws"));
    return rows;
  }

  // Back from the room: the ship is moored where the drone was last flown.
  resume(eye) {
    const {ship} = this;
    const since = ship.groundVisit;
    if (since && eye?.at >= since && (!ship.pad.room || ship.pad.room === eye.room)) {
      capturePad(ship, {connected:true, you:eye, room:eye.room});
    }
    if (since) { delete ship.groundVisit; this.save(); }
    this.entering = 0;
    this.clearInput();
  }

  clearInput() {
    this.held.clear(); this.codes.clear(); this.pads = [];
    this.drag = null; this.throttle = null; this.rim = 0;
  }

  get inReach() { return !this.ship.docked && reading(this.ship).range <= berth; }

  // 🌌 The MIME the ship is beside, if any (mimes.mjs): F or X opens it.
  get mimeInReach() {
    if (this.ship.docked || this.inReach) return null;
    const near = nearest(this.ship.position);
    return near && near.range <= REACH + near.place.radius ? near.place : null;
  }

  // Out of uni into the MIME: the host takes its address (a $code, painting~#code, !code, or a piece's path).
  openMime(place) {
    if (!place?.address || !this.host.open) return;
    this.chart=false; this.clearInput(); this.ship.course=false; this.save();
    this.host.open(place.address);
  }

  get status() {
    const s = this.ship;
    if (s.docked) return "Moored at Rax";
    if (this.inReach) return "In reach of Rax";
    const mime = this.mimeInReach;
    if (mime) return "Beside " + mime.name;
    return s.course ? "Returning to Rax" : "Free flight";
  }

  setTheme(theme) {
    if (themes.includes(theme) && theme!==this.ship.theme) { this.ship.theme=theme; this.save(); }
  }

  // Into the room the ship is moored at. The host opens rax; `resume` follows.
  enterRax() {
    this.chart=false; this.clearInput(); this.ship.course=false;
    this.ship.groundVisit=Date.now(); this.save();
    this.entering=performance.now();
    const room=this.ship.pad.room;
    this.host.visit(/^[a-z0-9-]{1,32}$/.test(room || "") ? room : null);
  }

  action(id) {
    const s=this.ship;
    if (this.entering) return;
    if (themes.includes(id)) { this.setTheme(id); return; }
    if (id==="camera") {
      s.camera=s.camera==="exterior"?"cockpit":"exterior";
      // Out of the seat in flight, the eye swings back to sit behind the ship and a little above it.
      if (s.camera==="exterior" && !s.docked) { this.orbit.yaw=0; this.orbit.pitch=-13; }
      this.drag=null; this.gaze.yaw=this.gaze.pitch=0; this.save(); return;
    }
    if (id==="chart") { this.chart=!this.chart; return; }
    this.chart=false;
    if (id==="enter") { const mime=this.mimeInReach; if (mime) return this.openMime(mime); if (s.docked || land(s)) this.enterRax(); return; }
    if (id==="home") { if (!s.docked && !this.inReach) { s.course=!s.course; this.save(); } return; }
    if (id!=="main") return;
    if (s.docked) s.docked=false;
    else if (land(s)) return this.enterRax();
    else s.course=!s.course;
    this.save();
  }

  key(key, down) {
    if (!keys.includes(key)) return false;
    const code = "Key"+key.toUpperCase();
    if (!down) { this.held.delete(key); this.codes.delete(code); return true; }
    if (this.held.has(key)) return true;
    this.held.add(key);
    this.input="keys";
    if (key.length===1) this.codes.add(code);
    if (key==="y" || key==="v") this.action("camera");
    if (key==="escape") this.chart = false;
    if (key==="c") this.action("chart");
    if (key==="f" || key==="g") this.action("enter");
    if (key==="b") this.action("home");
    if ((key==="space" || key==="x") && !this.chart) this.action("main");
    if (key==="t") this.setTheme(themes[(themes.indexOf(this.ship.theme)+1)%themes.length]);
    return true;
  }

  // A look this frame. Moored, or outside the ship, it turns the eye about the ship (a third-person game's camera);
  // from the seat in flight it steers.
  look(yaw,pitch,eye=this.ship.docked || this.ship.camera==="exterior") {
    if (eye) {
      this.orbit.yaw = wrap(this.orbit.yaw+yaw);
      this.orbit.pitch = clamp(this.orbit.pitch+pitch,-75,75);
    } else steer(this.ship,yaw,pitch);
  }

  // 🔭 Outside, the eye goes from just behind the ship out to where Rax is a speck (the wheel, - and =, the d-pad).
  zoom(delta) {
    if (this.ship.camera==="exterior") this.orbit.distance = clamp(this.orbit.distance*Math.exp(delta*.001),ZOOM_NEAR,ZOOM_FAR);
  }

  // A pointer in frame pixels; `right` is the mouse's right button. A finger
  // on the sky is the throttle too, as on rax's glass: it flies forward while
  // it is down and steers as it drags.
  point(kind,id,x,y,{right=false,touch=false}={}) {
    if (kind==="down") {
      this.input=touch?"touch":"keys";
      const hit = this.hits.find(b => x>=b.x && x<b.x+b.w && y>=b.y && y<b.y+b.h);
      if (hit) this.action(hit.id);
      else if (!this.chart) {
        const fly = touch && !this.ship.docked, outside = this.ship.camera==="exterior";
        if (fly) this.throttle=id;
        // From the seat a drag steers; a moored ship cannot turn, so it looks.
        const mode = fly ? (outside ? "orbit" : "steer") : right || (!outside && this.ship.docked) ? "gaze" : outside ? "orbit" : "steer";
        this.drag = {id,x,y,mode,touch};
        this.centring = mode!=="gaze";
      } else this.chart=false;
    } else if (kind==="move" && this.drag?.id===id) {
      // Rax's rates (LOOK, rax/controller.mjs): a mouse drag and a finger, a CSS pixel each.
      const gain=(this.drag.touch?LOOK.finger:LOOK.drag)*this.pixel;
      const dx=(x-this.drag.x)*gain, dy=(y-this.drag.y)*gain, {mode}=this.drag;
      // (As the look from the seat and the gaze go: a drag the way to look, as a third-person game's mouse.)
      if (mode==="orbit") this.look(-dx,-dy,true);
      else if (mode==="gaze") {
        this.gaze.yaw = clamp(this.gaze.yaw-dx,-170,170);
        this.gaze.pitch = clamp(this.gaze.pitch-dy,-85,85);
      } else this.look(-dx,-dy,false);
      this.drag.x=x; this.drag.y=y;
    } else if (kind==="up") {
      if (this.drag?.id===id) this.drag = null;
      if (this.throttle===id) this.throttle = null;
    }
  }

  step(seconds, now=performance.now()) {
    const held = this.held, dt = clamp(seconds,0,.08);
    const g = this.controller.sample(this.pads,this.focused,now);
    if (g.jump || g.prompt || g.cancel || g.cameraRelease || g.swap || g.fwd || g.right || g.lookX || g.lookY) this.input="pad";
    if (g.cameraRelease) this.action("camera");
    if (g.swap) this.action("chart");
    if (g.fullscreen) this.host.fullscreen?.(); // View held, or A+B+X+Y, as in rax
    if (g.density) this.host.density?.(g.density);
    if (g.debug) this.host.debug?.();
    this.orbit.swing += (Number(this.ship.camera==="exterior")-this.orbit.swing)*(1-Math.exp(-5*dt));
    if (Math.abs(this.orbit.swing-Number(this.ship.camera==="exterior"))<.002) this.orbit.swing=Number(this.ship.camera==="exterior");
    if (this.chart) { if (g.cancel) this.chart=false; return; }
    const zoomKeys=Number(held.has("-"))-Number(held.has("="));
    if (zoomKeys) this.zoom(zoomKeys*1600*dt);
    if (g.ddown || g.dup) this.zoom(g.ddown?470:-470);
    if (g.jump) this.action("main");
    if (g.prompt) this.action("enter");
    if (g.cancel) this.action("home");
    if (this.entering && now-this.entering>20000) this.entering=0;
    // An orbit or a steer brings a look-around back onto the ship.
    if (this.centring) {
      const k=Math.exp(-9*dt);
      this.gaze.yaw*=k; this.gaze.pitch*=k;
      if (Math.abs(this.gaze.yaw)+Math.abs(this.gaze.pitch)<.05) { this.gaze.yaw=this.gaze.pitch=0; this.centring=false; }
    }
    // Past the rim the turn grows, as rax's does; it falls back at once.
    this.rim = g.lookRim>TURN_RIM ? this.rim+dt : 0;
    const arrowTurn=(Number(held.has("arrowright"))-Number(held.has("arrowleft")))*LOOK.arrowYaw;
    const arrowTilt=(Number(held.has("arrowup"))-Number(held.has("arrowdown")))*LOOK.arrowPitch;
    // 🎥 Outside in flight the arrows steer the ship and the camera follows it round, as a third-person game's keys
    // turn the body (below, after the camera has held its bearing); the stick and a drag still swing the camera.
    const arrowsSteer=this.ship.camera==="exterior" && !this.ship.docked;
    const turn = g.lookX*LOOK.stickYaw*(1+TURN_BOOST*Math.min(1,this.rim/TURN_RAMP))+(arrowsSteer?0:arrowTurn);
    const tilt = -g.lookY*LOOK.stickPitch+(arrowsSteer?0:arrowTilt);
    if (turn || tilt) { this.look(-turn*dt,tilt*dt); if (this.gaze.yaw || this.gaze.pitch) this.centring=true; }
    const {forward,right} = droneAxes(this.codes,g.fwd,g.right);
    let thrust=clamp(forward+Number(this.throttle!==null),-1,1), strafe=clamp(right,-1,1);
    const s=this.ship, outside=s.camera==="exterior";
    // Moored, a push on WASD or the left stick is the lift-off: no key comes first. (Outside, the eye stays where it
    // was looking: moored it frames the ship against Rax, in flight it rides the ship's heading.)
    if (s.docked && !this.entering && (thrust || strafe)) {
      if (outside) {
        const home=bearing(difference(rax.position,s.position));
        this.orbit.yaw=wrap(home.yaw+this.orbit.yaw-s.yaw);
        this.orbit.pitch=clamp(home.pitch+12+this.orbit.pitch-s.pitch,-75,75);
      }
      s.docked=false; this.save();
    }
    const was={yaw:s.yaw,pitch:s.pitch};
    // 🎮 Outside the ship it flies as a third-person game's body walks: the stick or WASD point where to go on the
    // screen, from the camera (forward is where it looks, back is toward it), and the ship turns to face that way.
    if (outside && !s.docked && (thrust || strafe)) {
      const camYaw=s.yaw+this.orbit.yaw, aim=clamp(s.pitch+this.orbit.pitch+13,-85,85); // (13: the eye's own look down at the ship)
      const ahead=vector(camYaw,aim), side=vector(camYaw-90,0);
      const want=bearing([0,1,2].map(i=>ahead[i]*thrust+side[i]*strafe)), follow=1-Math.exp(-6*dt);
      s.yaw=wrap(s.yaw+wrap(want.yaw-s.yaw)*follow);
      s.pitch=clamp(s.pitch+(want.pitch-s.pitch)*follow,-85,85);
      s.course=false;
      thrust=Math.min(1,Math.hypot(thrust,strafe)); strafe=0;
    }
    tick(s,seconds,{
      thrust, strafe,
      boost:Math.max(Number(held.has("e")),g.rt||0),
    });
    // Outside, the eye keeps its own bearing however the ship turns under it (by the hand, or homing).
    if (outside && !s.docked) {
      this.orbit.yaw=wrap(this.orbit.yaw-wrap(s.yaw-was.yaw));
      this.orbit.pitch=clamp(this.orbit.pitch-(s.pitch-was.pitch),-75,75);
      // (The arrows' turn comes after that, so the camera turns with the ship.)
      if (arrowTurn || arrowTilt) steer(s,-arrowTurn*dt,arrowTilt*dt);
    }
    // A reload in flight comes back near where the ship was.
    if (!this.ship.docked && now-this.saved>1000) { this.saved=now; this.save(); }
  }

  // Where the paper's reticle starts when rax opens: on the cube.
  get reticle() {
    const at=this.scene?.rax, f=this.frame;
    const inside=at && at[0]>8 && at[1]>8 && at[0]<this.width-8 && at[1]<this.height-8;
    return {x:Math.round((inside?at[0]:this.width/2)-3),y:Math.round((inside?at[1]:this.height/2)-4),w:6,h:9};
  }

  button(id,text,x,y,w,h,active=false) {
    const f = this.frame;
    f.ink(...(active?mint:[28,44,59])); f.box(x,y,w,h);
    if (!active) { f.ink(77,104,114); f.box(x,y,w,h,0); }
    label(f,text,x+(w-text.length*6)/2,y+(h-10)/2,active?panel:paper.ink);
    this.hits.push({id,x,y,w,h});
  }

  draw(w,h,now) {
    const s=this.ship, f=this.frame, type=s.theme==="light"?print:paper;
    const start=this.profiler?performance.now():0;
    this.width=w; this.height=h;
    this.hits.length=0;
    f.reset();
    const scene=this.scene=drawSky(f,s,this.orbit,this.gaze,w,h,now,{pilot:this.handleColors?.[1] ? [this.handleColors[1].r,this.handleColors[1].g,this.handleColors[1].b] : null});
    // From the seat the console stands under the sky (dash.mjs); its screen is the chart's door too.
    const dash=s.camera==="cockpit" ? drawDash(f,s,w,h,{inReach:this.inReach,entering:this.entering}) : null;
    if (dash) this.hits.push({id:"chart",...dash.screen});
    this.drawMimeLook(scene,w,h,type);
    this.drawMimeNames(scene,w,h,type);
    // The corner is the system's: AC's label keeps its place and its tap (back
    // to the prompt); where the ship is reads on the row under it.
    const m=6, top=this.label?20:m;
    if (this.label) shadowed(f,this.label,m,m,type.ink,type.shade);
    // The top right is rax's line: the build, the frame meter and the time (strips.mjs).
    this.frameChart.sample(now);
    const clock=w>=120 ? drawTopRight(f,{width:w,safeX:m,safeY:m,release:this.release,frameChart:this.profiler ? null : this.frameChart,now}) : null;
    // The top left is laid out as rax's is (rax/hud-strips.mjs): the place as x,y,z
    // in the axes' colours, then a dim hint, here the chart's; all of it takes the tap.
    const [px,py,pz]=s.position, [ix,iy,iz]=type.axis;
    const spans=placeSpans({x:px,y:py,z:pz},{x:ix,y:iy,z:iz},type.soft,h>w);
    const wide=spans.reduce((n,span)=>n+span.text.length,0)*6;
    // (The hint is in rax's small type with its key cap, as rax's "esc to prompt" is.)
    const hint=actionRow(this.input==="keys"?"{c} chart":this.input==="pad"?"[BACK] chart":"chart",this.chart?0xffffff:0x8a8f9e), hintW=smallSpanWidth(hint,1);
    const strip=topLeft({width:w,height:h,safeX:m,safeY:top,label:{wide,small:wide},hint:hintW,clock,
      press:this.input==="touch"?44/this.pixel+top-m:0}); // (a finger's 44 CSS pixels, from the block's own top under the label)
    let x=strip.label.x;
    for (const span of spans) { shadowed(f,span.text,x,strip.label.y,span.color,type.shade); x+=span.text.length*6; }
    const p=painter(f); drawSpans(p,hint,strip.hint.x+hintW/2,-strip.hint.y-2,1,{shadow:INK,tiny:true}); p.paint();
    this.hits.push({id:"chart",...strip.rect});
    // The bottom left is rax's card: a portrait and the name under it (strips.mjs).
    // (Its letters in the colours the handle has saved, as the prompt and rax draw it; fetched once a handle.)
    if (this.handle!==this.coloursFor) {
      const handle=this.coloursFor=this.handle; this.handleColors=null;
      if (handle) readHandleColors(handle).then(colors=>{ if (this.coloursFor===handle) this.handleColors=colors; });
    }
    if (w>=200 && h>=120) drawCard(f,{height:h,safeX:m,safeY:m,handle:this.handle,colors:this.handleColors,shade:type.shade});
    this.drawHints(w,h,type,m,now);
    if (this.chart) this.drawChart(w,h,top+strip.rows*ROW,m);
    if (this.profiler) {
      const build=performance.now()-start;
      this.lastBuild=this.lastBuild?this.lastBuild*.9+build*.1:build;
      if (this.host.drawsMeter) return f;
      const rows = this.meterRows();
      const fit=this.frameChart.layout(rows,{backend:this.backend,screenW:w,screenH:h,top:clock?clock.y+clock.h+2:w<220?top+14:m,margin:m}); // (under the top right's line)
      this.frameChart.draw({
        box:(x,y,bw,bh,c,layer,alpha=1)=>{ f.ink(...rgb(c),255*alpha); f.box(fit.left+x,fit.top+y,bw,bh); },
        measure:smallWidth,
        band:(top,end)=>{ f.ink(17,26,40,200); f.box(fit.left,fit.top+top,fit.width,end-top); },
        text(str,x,y,c) {
          const cx = fit.left + x + smallWidth(str) / 2, top = -fit.top - y - 1;
          p.small(str,cx+1,top-1,2,1,INK);
          p.small(str,cx,top,0,1,c);
        }
      },fit);
      p.paint();
    }
    return f;
  }

  // The foot, as rax's stands (rax/hud-strips.mjs, drawn by strips.mjs): what the hand can do here, in rax's key
  // caps and pad badges, a row with an action taking a tap; over them, while moored and for a while after the hand
  // or the mooring changes, the controls (rax's drone legend, as uni flies). From the seat the console says the
  // range and the speed; outside, or where it is hidden, the foot does.
  drawHints(w,h,type,m,now) {
    const s=this.ship, input=this.input;
    if (input!==this.legendInput || s.docked!==this.legendDocked) { this.legendInput=input; this.legendDocked=s.docked; this.legendAt=now; }
    const pad=input==="pad", say=(keys,button,words)=>input==="keys"?"{"+keys+"} "+words:pad?"["+button+"] "+words:words;
    const rows=[];
    if (input!=="touch" && (s.docked || now-this.legendAt<14000)) rows.push(...legendRows(input,this.heldControls()));
    const act=(id,line)=>rows.push(Object.assign(actionRow(line),{id}));
    if (this.entering) rows.push(actionRow("entering rax",0x8a8f9e));
    else if (s.docked) { act("main",say("space","A","lift off")); act("enter",say("f","X","enter rax")); }
    else if (this.inReach) act("main",say("space","A","land on rax"));
    else {
      const mime=this.mimeInReach;
      if (mime) act("enter",say("f","X","open "+mime.name+(mime.by?" by "+mime.by:"")));
      act("home",say("b","B",s.course?"cancel":"home"));
      if (!(s.camera==="cockpit" && dashLayout(w,h)))
        rows.push([{text:reading(s).range.toFixed(1)+"u  "+speed(s).toFixed(1)+"u/s",color:0x8a8f9e}]);
    }
    for (const hit of drawFoot(this.frame,{width:w,height:h,safeX:m,safeY:m,rows})) this.hits.push(hit);
  }

  // 🔭 Near a MIME, a close look at it (mime-look.mjs): its picture standing at the star, as big as a thing
  // 1.6u across would be there, and beside it its record and the start of its source. Only the nearest is
  // looked at; its picture is the frame's BIG texture, which the host sends the GPU only when it changes.
  drawMimeLook(scene,w,h,type) {
    const near=scene.mimes?.[0];
    if (!near || near.range>LOOK_RANGE) return;
    const {place,range,at:[x,y,depth]}=near, look=lookAt(place), f=this.frame;
    const fade=clamp((LOOK_RANGE-range)/(LOOK_RANGE*.35),0,1), dot=place.radius*scene.focal/depth;
    let right=x+dot+4, top=y;
    const img=look.image;
    if (img) {
      this.bigImage=img;
      const across=Math.min(1.6*scene.focal/depth,Math.min(w,h)*.55), k=across/Math.max(img.width,img.height);
      const pw=Math.round(img.width*k), ph=Math.round(img.height*k), px=Math.round(x-pw/2), py=Math.round(y-ph/2);
      f.ink(255,255,255,Math.round(255*fade)); f.big(px,py,pw,ph,0,0,img.width,img.height);
      if (fade>.5) { f.ink(...type.soft,Math.round(200*fade)); f.box(px-1,py-1,pw+2,ph+2,0); }
      right=px+pw+8; top=py;
    }
    if (fade<.35) return;
    // The record, then the start of the source, in a panel kept on the screen.
    const rows=fields(place,look).map(([k,v])=>[k.padEnd(8)+v,type.ink]);
    if (look.lines) { rows.push(["",type.soft]); for (const line of look.lines) rows.push([line,type.soft]); }
    else if (look.state==="loading") rows.push(["...",type.soft]);
    const wide=Math.max(...rows.map(([t])=>t.length))*6+10, tall=rows.length*11+8;
    const left=right+wide>w-6 ? Math.max(6,Math.round(x-wide-dot-8)) : Math.round(right);
    const up=Math.round(clamp(top,24,h-tall-40));
    f.ink(...panel,Math.round(210*fade)); f.box(left,up,wide,tall);
    rows.forEach(([text,ink],i)=>label(f,text,left+5,up+5+i*11,ink));
  }

  // For the host: the BIG texture to send this frame, once each time it changes, as its own copy (the piece's
  // send hands the buffer over to bios), or null.
  takeBig() {
    if (!this.bigImage || this.bigImage===this.bigSent) return null;
    this.bigSent=this.bigImage;
    const {pixels,width,height}=this.bigImage;
    return {pixels:pixels.slice(),width,height};
  }

  // 🌌 The names of the MIMEs near the ship, beside their stars: the nearest few, the closest with whose it is.
  drawMimeNames(scene,w,h,type) {
    const f=this.frame;
    let shown=0;
    for (const {place,range,at:[x,y,depth]} of scene.mimes || []) {
      if (shown>=6) break;
      if (!shown && range<=LOOK_RANGE*.8) { shown++; continue; } // (the close look names it)
      if (x<0 || y<0 || x>w-8 || y>h-12) continue;
      const r=place.radius*scene.focal/depth, lx=Math.round(x+r+4), ly=Math.round(y-5);
      shadowed(f,place.name,lx,ly,range<=REACH+place.radius?type.key:type.ink,type.shade);
      if (!shown && place.by && range<8) shadowed(f,place.by,lx,ly+11,type.soft,type.shade);
      shown++;
    }
  }

  // What the hand holds down, for the legend to light: key names, and the pad's buttons as rax's badges name them.
  heldControls() {
    const names=["A","B","X","Y","LB","RB","LT","RT","BACK","START","L3","R3"], pad=this.pads?.[0], pressed=[];
    if (pad) {
      pad.buttons?.forEach((b,i)=>{ if (names[i] && (b?.pressed || b?.value>.5)) pressed.push(names[i]); });
      const a=pad.axes||[];
      if (Math.hypot(a[0]||0,a[1]||0)>.3) pressed.push("LS");
      if (Math.hypot(a[2]||0,a[3]||0)>.3) pressed.push("RS");
    }
    return {keys:[...this.held], pad:pressed};
  }

  drawChart(w,h,top,m) {
    const f = this.frame, s = this.ship;
    const cw = Math.min(w-2*m,254), x=m, y=top+2, bottom=Math.min(h-22,y+190);
    if (bottom-y<60) return;
    f.ink(...panel,244); f.box(x,y,cw,bottom-y);
    label(f,this.status,x+6,y+5,mint);
    const row=Math.min(18,Math.max(12,Math.floor((bottom-y-24)/5)));
    const controls=bottom-2*row-3;
    let mapTop=y+19;
    if(controls-mapTop>42) {
      const nav=reading(s);
      const detail=s.docked && s.pad.room
        ? "Drone XYZ "+[s.pad.x,s.pad.y,s.pad.z].map(n=>Number(n.toFixed(1))).join("/")
        : (Math.round(s.yaw)%360+360)%360+"° HDG   "+nav.range.toFixed(1)+"u to Rax";
      label(f,detail,x+6,mapTop,dim);
      mapTop+=13;
    }
    const mapBottom=controls-14;
    const points = [[0,0,0],rax.position,s.position,padPosition(s.pad)];
    const xs = points.map(v=>v[0]), zs = points.map(v=>v[2]);
    const left = Math.min(...xs), high = Math.max(...zs);
    const scale = Math.max(0,Math.min((cw-64)/Math.max(1,Math.max(...xs)-left),(mapBottom-mapTop-10)/Math.max(1,high-Math.min(...zs))));
    const project = v => [x+18+(v[0]-left)*scale,mapTop+4+(high-v[2])*scale];
    const [ox,oy] = project(points[0]), [px,py] = project(s.position), [tx,ty] = project(padPosition(s.pad));
    if (mapBottom>mapTop+10) {
      f.ink(43,61,78); f.line(ox,mapTop,ox,mapBottom); f.line(x+5,oy,x+cw-5,oy);
      f.ink(...peach); f.line(px,py,tx,ty);
      const [sx,sy]=project(rax.position);
      f.ink(...mint); f.box(sx-2,sy-2,5,5,0); label(f,rax.name,sx+5,sy-5,paper.ink);
      const yaw = s.yaw*RAD, dx = Math.sin(yaw), dy = -Math.cos(yaw);
      f.ink(...peach); f.tri(px+dx*5,py+dy*5,px-dx*3-dy*3,py-dy*3+dx*3,px-dx*3+dy*3,py-dy*3-dx*3);
    }
    const legend = cw>=164?["East","Up","North"]:["E","Up","N"]; // (x, y and z, as the corner colours them)
    if (controls-12>=y+15) {
      let lx=x+6;
      for (const [i,word] of legend.entries()) {
        if (i) { label(f,",",lx,controls-12,dim); lx+=6; }
        label(f,word,lx,controls-12,paper.axis[i]); lx+=word.length*6;
      }
    }
    const themeWidth=Math.floor((cw-8)/themes.length);
    themes.forEach((theme,i)=>this.button(theme,theme[0].toUpperCase()+theme.slice(1),x+4+i*themeWidth,controls,themeWidth-1,row-1,s.theme===theme));
    this.button("camera",s.camera==="exterior"?"Cockpit view [Y]":"Exterior view [Y]",x+4,controls+row,cw-8,row-1);
  }
}
