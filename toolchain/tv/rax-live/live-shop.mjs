// The Gib Room is another coordinate system inside Origin. The public
// snapshot carries the visitor's walk even while their Bowl body is dead.
// This factory runs inside the camera tab and has no access to shop controls.
export function shopDirector() {
  let previous;
  const interior = new Set(["hall", "exit", "pull"]);
  const phases = new Set(["fall", "sink", ...interior]);
  return (now, members, players, pick, host) => {
    let visitor, high = -1;
    for (const member of members) {
      const { seat, handle } = member;
      if (member.idle || member.role !== "player" || !(seat >= 0)) continue;
      const p = players?.[seat], state = p?.midlife;
      if (!phases.has(state?.phase) || (state.phase === "sink" && state.elapsed < 0)) continue;
      const { phase, x, y, z, yaw = 0, pitch = 0 } = state;
      if (![x, y, z, yaw, pitch].every(Number.isFinite)) continue;
      const same = previous?.seat === seat && previous.handle === handle && previous.life === p.life;
      // Follow the current subject to the gate. A second player actually
      // entering the shop takes precedence over a missed approach.
      const inside = interior.has(phase);
      if (!inside && !same && seat !== pick && pick >= 0) continue;
      const score = (inside ? 8 : 0) + (same ? 4 : 0) + (seat === pick ? 2 : 0) + (seat === host ? 1 : 0);
      if (score <= high) continue;
      high = score;
      const pose = { phase, kind: state.kind === "air" ? "air" : "water", x, y, z, yaw, pitch };
      // Smooth snapshots only within one space. Never pan from the sea or
      // through a wall to get to a shop, a new visitor, or a respawn.
      const old = same && previous.pose, dt = old && now - previous.at;
      if (old && old.kind === pose.kind && old.phase === phase && dt > 0 && dt < 250 &&
          Math.hypot(x-old.x, y-old.y, z-old.z) < 2) {
        const k = 1 - Math.exp(-dt / 45);
        for (const key of ["x", "y", "z", "pitch"]) pose[key] = old[key] + (pose[key] - old[key]) * k;
        pose.yaw = old.yaw + (((yaw - old.yaw) % 360 + 540) % 360 - 180) * k;
      }
      visitor = { member, pose };
    }
    const seat = visitor?.member.seat ?? pick;
    const member = visitor?.member ?? members.find(m => m.seat === seat && seat >= 0 && !m.idle);
    previous = member && { seat, handle: member.handle, life: players?.[seat]?.life, pose: visitor?.pose, at: now };
    return visitor;
  };
}

// Keep the game's follow lock through a visit and its usual landing shot.
// The public eye and sound stay attached to that seat's actual Bowl position.
export function patchShopClient(source) {
  const hooks = [
    ["const liveFollow = liveFollowDirector();", "$&\nconst liveVisit = (" + shopDirector + ")();"],
    ["const pick = zoomShot?.seat", `const visit = liveVisit(now, onAir ? members : [], snapshot?.players, ghostOf, host);
    const pick = visit?.member.seat ?? zoomShot?.seat`],
    ["liveFollow(now, onAir ? pick : -1, bowlGuest ? members : []",
      "liveFollow(now, onAir ? pick : -1, visit ? [visit.member] : bowlGuest ? members : []"],
    [source.includes("if (onAir && follow?.locked) {") ? "if (onAir && follow?.locked) {" : "if (follow?.locked) {",
      "if (onAir && follow && (follow.locked || visit)) {"],
    [source.includes("groupShot = { ...follow.shot, focalLength: 42 };") ? "groupShot = { ...follow.shot, focalLength: 42 };" : "groupShot = follow.shot;",
      "groupShot = { ...follow.shot, focalLength: 42, liveShop: visit?.pose, liveSeat: visit?.member.seat };"],
  ];
  if (!hooks.every(([from]) => source.includes(from))) throw Error("Rax LIVE shop camera changed");
  for (const [from, to] of hooks) source = source.replace(from, to);
  return source;
}

// A separate 256 px, world-only render. The eye can join in mid-visit or
// miss the last Bowl frame, so have the game's butterfly art ready as well.
// Keep one texture slot for the lifetime of the camera, even on a long show.
export function publicSamples({ textures, butterfly, samples, exhibits, printScene }) {
  const size = 256, name = "live-gib", key = textures.keyOf("fn:" + name + ":" + size);
  const table = ink => ({ hits: [], meshes: samples(exhibits.map(() => ink)) });
  const stock = table(butterfly), printed = table(key);
  let image, uploaded, subject;
  textures.register(name, (pixels, width, height) => {
    if (!image || image === uploaded || width !== size || height !== size) return false;
    pixels.set(image);
    uploaded = image;
  });
  const camera = {
    capture(host, scene) {
      const source = host.renderPrint(printScene(scene, size), size, size);
      if (source?.width !== size || source.height !== size) return;
      // Read the offscreen target before the WebGPU swap chain releases it.
      const canvas = document.createElement("canvas");
      canvas.width = canvas.height = size;
      const ctx = canvas.getContext("2d");
      ctx.drawImage(source, 0, 0);
      const pixels = ctx.getImageData(0, 0, size, size).data;
      const words = new Uint32Array(pixels.buffer, pixels.byteOffset, pixels.byteLength / 4);
      if (!words.some(color => color !== words[0])) return;
      image = pixels;
      textures.resolve(key);
    }
  };
  return {
    reset() {
      subject = image = uploaded = undefined;
      textures.resolve(butterfly);
    },
    show(seat, life, room, kind, draw) {
      if (!subject || subject.seat !== seat || subject.life !== life ||
          subject.room !== room || subject.kind !== kind) {
        subject = { seat, life, room, kind };
        image = uploaded = undefined;
        if (Number.isInteger(seat) && seat >= 0 && Number.isFinite(life)) draw(camera);
      }
      if (image && textures.resolve(key) >= 0 && image === uploaded) return printed;
      textures.resolve(butterfly);
      return stock;
    }
  };
}

export function patchShopView(source) {
  // The frame is one function, or one function drawn in parts (drawSetup1 …).
  // In a part the line is an assignment, and a return there ends only the part.
  const at = /(const )?depth = seat >= 0 && !xr && !replaying && !camera && me\?\.midlife;/.exec(source);
  const hook = at?.[0] ?? "";
  let part = null;
  if (at && !at[1]) {
    for (const [, name] of source.slice(0, at.index).matchAll(/\n    const (drawSetup\d+) = \(\) => \{\n/g)) part = name;
    if (!part || source.indexOf("\n    " + part + "();\n") < at.index) throw Error("Rax Gib Room renderer changed");
  }
  const init = "const butterflyKey = keyOf('url:' + new URL('./whistlegraph-butterfly.png', import.meta.url));";
  const record = "roomRec = deathScenery?.parts || (keepWorld ||";
  const keep = "gibWorld=keepWorld ?";
  const mat = /if \(gibWorld\) \{ gibWorld\.mat=mat; (?:gibWorld\.video=video; )?gibWorld\.cover=cover; (?:gibWorld\.trampRing=ring; )?\}/.exec(source)?.[0] ?? "";
  const decks = "if (gibWorld) gibWorld.decks=decks;";
  if (![hook, init, record, keep, mat, decks, "drawMidlife(projector, depth,", "renderImpact(host,"].every(s => s && source.includes(s)))
    throw Error("Rax Gib Room renderer changed");
  source = `import { samples as liveSamples, exhibits as liveExhibits } from './gib-showroom.mjs';
import { printScene as liveScene } from './midlife-view.mjs';
` + source;
  // Only the spectator build records public scenery for the display. Skip
  // the player's proof, signature, ticket, checkout and all screen pixels.
  source = source.replace(init, init + `
  const liveTable = (` + publicSamples + `)({ textures, butterfly: butterflyKey,
    samples: liveSamples, exhibits: liveExhibits, printScene: liveScene });
  let liveWorld;`);
  // (Written out at each use: the two lines can sit in different parts of the frame.)
  const liveStage = "(seat === -1 && !xr && !replaying && !blueprint)";
  source = source.replace(record, `roomRec = deathScenery?.parts || (` + liveStage + ` || keepWorld ||`);
  source = source.replace(keep, `liveWorld = ` + liveStage + ` ? { parts:roomRec, sky, dome:roomSky, course,
      time:windSeconds, half, slab:scheme ? null : slabOf(half), room:roomKey } : null;
    ` + keep);
  source = source.replace(mat, mat + " if (liveWorld) Object.assign(liveWorld, {mat, cover});");
  source = source.replace(decks, decks + " if (liveWorld) liveWorld.decks=decks;");
  if (part) source = source.replace("\n    " + part + "();\n", "\n    if (" + part + "() === 'live') return;\n");
  return source.replace(hook, `const visit = seat === -1 && !xr && !replaying && camera?.liveShop;
    if (!visit && seat === -1) liveTable.reset();
    if (visit) {
      if (canvas.style.filter) canvas.style.filter = '';
      const index = camera.liveSeat, player = players[index];
      const display = liveTable.show(index, player?.life, roomKey, visit.kind, target => {
        if (!liveWorld?.parts?.length || liveWorld.room !== roomKey) return;
        const {x, y, z, yaw, pitch, vx, vy, vz, life} = player;
        if (![x, y, z].every(Number.isFinite)) return;
        const tick = player.midlife?.tick ?? Math.round(worldTime * HZ);
        const event = visit.kind === 'water' && liveWorld.course
          ? seaImpact({x,z}, liveWorld.course, index, tick)
          : {kind:'impact', seat:index, tick, at:{x, y:y-.8, z}, dir:{x:vx, y:vy, z:vz}};
        const parts = liveWorld.parts.slice();
        for (const surface of [liveWorld.mat, liveWorld.cover, liveWorld.decks]) if (surface) parts.push([surface]);
        const world = {...liveWorld, parts, seat:index, life, solids:goreSolids(solidObjects)};
        try {
          renderImpact(host, target, {event, body:{yaw,pitch,vx,vy,vz}, world, seat:index, life, room:roomKey},
            fighterFor(index), goreModels, textures, backend!=='canvas2d');
        } catch (error) {
          console.warn('Rax LIVE sample unavailable', error?.name);
        } finally {
          host.beginFrame();
          hudRuns.length = 0;
        }
      });
      projector.frame();
      host.resident?.begin();
      if (backend === 'canvas2d') projector.lens = 0;
      drawMidlife(projector, visit, aspect, now/1000, reducedMotion?.matches, visit, display);
      if (lensNow) Object.assign(lensNow, {
        sx:projector.sx, sy:projector.sy, water:0, dof:0, blur:null,
        flow:0, spray:null, crossing:0, saveSea:false,
      });
      const clear = visit.kind === 'air' ? (visit.y < 0 ? [1,.61,.27,1] : [.12,.025,.15,1]) : [.012,.082,.16,1];
      if (host.present({clear,lens:lensNow,hudRuns:projector.hudRuns}) !== false) onSubmit?.();
      return` + (part ? " 'live'" : "") + `;
    }
    ` + hook);
}
