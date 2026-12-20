import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import test from "node:test";
import {shopDirector, patchShopClient, patchShopView, publicSamples} from "./live-shop.mjs";
import {preferCloseCamera} from "./live-shot.mjs";
import {shopTour, shopRoute} from "./av-shop.mjs";
import {Match} from "../../../rax/match.mjs";
import {HZ, STAGE_HALF, slabOf} from "../../../rax/world.mjs";
import {walkBoxes} from "../../../rax/bowl-walk.mjs";
import {shipBoxes} from "../../../rax/bowl-ship.mjs";
import {drawMidlife, samples, exhibits} from "../../../rax/gib-showroom.mjs";
import {printScene} from "../../../rax/midlife-view.mjs";
import {createTextures, keyOf} from "../../../rax/textures.mjs";
import {skinOf, SKIN_FLOATS} from "../../../rax/skin.mjs";
import {Projector} from "../../../rax/project.mjs";
import {OskiewarScene3D} from "../../../xbox/live/scene3d.mjs";

const seated = seat => ({seat, handle:"visitor"+seat, role:"player"});
const body = (phase, props={}) => ({life:2,alive:!phase,midlife:phase && {phase,x:0,y:0,z:12,...props}});

test("both routes work in the Bowl using real inputs, snapshots and projected geometry", () => {
  const match = new Match();
  // Keep the wave away from the landing between visits.
  match.now = () => Date.UTC(2026, 11, 13);
  match.half = STAGE_HALF;
  match.setWalls([{...slabOf(STAGE_HALF), round:STAGE_HALF, ship:true}, ...shipBoxes, ...walkBoxes()]);
  match.setStageScheme("practice");
  const seat = match.join(), member = seated(seat);
  const play = shopTour(match), visit = shopDirector();
  const scene = new OskiewarScene3D({maxTriangles:65536});
  const projector = new Projector(scene);
  const route = [];
  let seq = 0;
  for (let i = 0; i < 30 * HZ; i++) {
    const now = i * 1000 / HZ;
    if (i % 3 === 0) {
      const command = {seq: ++seq};
      play(command, now);
      match.input(seat, [command]);
    }
    match.step();
    if (i % 3) continue;
    const shot = visit(now, [member], match.snapshot().players, seat, seat);
    const phase = shot?.pose.phase || "bowl";
    if (phase === route.at(-1)) continue;
    route.push(phase);
    if (!shot) continue;
    scene.beginFrame();
    projector.frame();
    drawMidlife(projector, shot.pose, 9/16, now/1000, false);
    assert.ok(scene.triangleCount > 0 && scene.triangleCount < scene.maxTriangles, phase);
  }
  assert.deepEqual(route, shopRoute);
  assert.ok(match.seats[seat].player.alive);
});

test("a public player crosses either entrance and returns with no stale shop frame",()=>{
  for(const [enter,leave] of [["fall","exit"],["sink","pull"]]) {
    const visit=shopDirector(), members=[seated(0),seated(1)];
    const shot=(t,phase)=>visit(t,members,[body(phase),body()], t ? 1 : 0, 0);
    assert.equal(shot(0),undefined);
    for (const [i,phase] of [enter,"hall",leave].entries()) {
      const frame=shot((i+1)*100,phase);
      assert.equal(frame.member.seat,0);
      assert.equal(frame.pose.phase,phase);
    }
    assert.equal(shot(400,"return"),undefined);
    assert.equal(shot(500),undefined);
  }
});

test("a new visitor can take the eye off a living player, but inactive seats cannot",()=>{
  const visit=shopDirector(), members=[seated(0),seated(1)];
  const players=[body(),body("hall")];
  assert.equal(visit(0,members,players,0,0).member.seat,1);
  for (const guest of [{...members[1],idle:true},{...members[1],role:"watcher"}])
    assert.equal(visit(50,[members[0],guest],players,0,0),undefined);
  assert.equal(visit(60,[],players,1,0),undefined);
  assert.equal(visit(70,members,[body(),body("hall",{x:NaN})],0,0),undefined);
  assert.equal(visit(80,members,[body(),body("sink",{elapsed:-1})],1,0),undefined);
});

test("ease yaw across north, cut at the gate and discard any non-pose fields",()=>{
  const visit=shopDirector(), members=[seated(0)];
  function take(t,phase,props) { return visit(t,members,[body(phase,props)],0,0).pose; }
  take(0,"fall",{yaw:359});
  const turn=take(30,"fall",{yaw:1});
  assert.ok(turn.yaw>359 && turn.yaw<361);
  assert.deepEqual(take(60,"hall",{x:1,kind:"air",yaw:8,private:"exclude"}),
    {phase:"hall",x:1,y:0,z:12,yaw:8,pitch:0,kind:"air"});
  assert.equal(take(90,"hall",{x:4}).x,4);
});

test("the seatless lens renders its own sample without a local shopping session",()=>{
  const get=name=>readFileSync(new URL("../../../rax/"+name+".mjs",import.meta.url),"utf8");
  const client=patchShopClient(preferCloseCamera(get("client")));
  assert.match(client,/liveShop: visit\?\.pose/);
  const view=patchShopView(get("view"));
  const branch=view.slice(view.indexOf("const visit = seat === -1"),view.search(/(?:const )?depth = seat >= 0 && !xr/));
  assert.match(branch,/drawMidlife\(projector, visit, .*visit, display\)/);
  assert.match(branch,/renderImpact\(host, target,/);
  assert.match(client,/liveSeat: visit\?\.member\.seat/);
  assert.doesNotMatch(branch,/gibShop|\bgib\b|\.hall\(|\.ticket\(|\.proof\(|\.handle\b|host\.canvas/);
  assert.throws(()=>patchShopClient(""),/camera/);
  assert.throws(()=>patchShopView(""),/renderer/);
  // No name is shared between the rewritten lines: they can be in different parts of the frame.
  assert.doesNotMatch(view,/\bliveStage\b/);
  assert.match(view,/liveWorld = \(seat === -1 && !xr && !replaying && !blueprint\) \? \{ parts:roomRec/);
  // A frame drawn in parts: the visit's return has to end the frame, not the part.
  const flat=get("view").replace(/\n    const drawSetup\d+ = \(\) => \{\n/g,"\n").replace(/\n    \};\n    drawSetup\d+\(\);\n/g,"\n")
    .replace(/\n    depth = seat >= 0 && !xr/,"\n    const depth = seat >= 0 && !xr");
  const inParts=/\n    depth = seat >= 0 && !xr/.test(get("view"));
  assert.equal(/if \(drawSetup\d+\(\) === 'live'\) return;/.test(view),inParts);
  assert.equal(/return 'live';\n    \}\n    depth = seat/.test(view),inParts);
  if (inParts) assert.match(patchShopView(flat),/onSubmit\?\.\(\);\n      return;\n    \}\n    const depth = seat/);
  if (inParts) assert.throws(()=>patchShopView(get("view").replace(/\n    drawSetup\d+\(\);\n/g,"\n")),/renderer/);
});

test("the tabletop uses the new world render for each visit and falls back before upload or if empty", t => {
  let pixels, texture, shots = 0;
  const textures = createTextures({now:() => 0, host:{texture(_, img) { texture = img; }},
    loaders:{image:async() => ({width:1,height:1,pixels:new Uint8ClampedArray([1,2,3,255])})}});
  const butterfly = keyOf("url:https://rax.ac/whistlegraph-butterfly.png");
  const table = publicSamples({textures, butterfly, samples, exhibits, printScene});
  const shirt = display => {
    const skin = skinOf(display.meshes[0]);
    const keys = new Set();
    for (let i = 0; i < skin.length; i += SKIN_FLOATS) if (skin[i] >= 0) keys.add(skin[i]);
    assert.equal(keys.size, 1);
    return [...keys][0];
  };
  const target = {width:256, height:256};
  const host = {renderPrint(frame, w, h) {
    assert.deepEqual([frame.worldOnly,frame.hudRuns,w,h],[true,[],256,256]);
    return target;
  }};
  const context = { drawImage(source) { assert.equal(source, target); },
    getImageData() { return {data:pixels}; } };
  const saved = globalThis.document;
  t.after(() => { if (saved) globalThis.document=saved; else delete globalThis.document; });
  globalThis.document = {createElement(tag) {
    assert.equal(tag, "canvas");
    return {getContext:()=>context};
  }};
  function visit(seat,life,ink) {
    return shirt(table.show(seat,life,"bowl","air", camera => {
      shots++;
      pixels = new Uint8ClampedArray(256*256*4);
      pixels[0] = ink;
      camera.capture(host, {lens:{sx:1,sy:1}, clear:[0,0,0,1]});
    }));
  }
  table.reset();
  assert.equal(visit(0,1,72), butterfly);
  textures.tick(1000);
  const print = keyOf("fn:live-gib:256");
  assert.equal(visit(0,1,30), print);
  assert.equal(texture.pixels[0], 72);
  assert.equal(shots,1);
  assert.equal(visit(1,1,82), butterfly, "do not show the previous visitor");
  textures.tick(2000);
  assert.equal(visit(1,1,0), print);
  assert.equal(texture.pixels[0],82);
  assert.equal(visit(1,2,0), butterfly, "a solid colour is not a picture");
  textures.tick(3000);
  assert.equal(visit(1,2,0), butterfly);
  assert.equal(shots,3);
  table.reset();
  assert.equal(visit(1,2,95), butterfly);
  textures.tick(4000);
  assert.equal(visit(1,2,0), print);
  assert.equal(shots,4);
  assert.equal(shirt(table.show(-1,1,"bowl","air",()=>assert.fail())),butterfly);
});
