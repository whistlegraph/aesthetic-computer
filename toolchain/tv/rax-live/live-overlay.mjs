export function installOverlay({ modules, size }) {
  globalThis.liveQR = { modules, size };
}

// This factory runs inside Rax's view module in the broadcast browser.
// The patch uses the same spine deformation and local frame as the torso.
export function backPatch({ modules, size }, textures, keyOf, model, screen) {
  const paint = (pixels, w, h) => {
    for (let y = 0; y < h; y++) {
      const row = Math.floor(((y + 0.5) * (size + 8)) / h) - 4;
      for (let x = 0; x < w; x++) {
        const col = Math.floor(((x + 0.5) * (size + 8)) / w) - 4;
        const dark =
          col >= 0 &&
          col < size &&
          row >= 0 &&
          row < size &&
          modules[row * size + col];
        const i = 4 * (w * y + x);
        pixels[i] = pixels[i + 1] = pixels[i + 2] = dark ? 0 : 255;
        pixels[i + 3] = 255;
      }
    }
  };
  paint.still = true;
  textures.register("liveqr", paint);
  const texture = keyOf("fn:liveqr:232");
  const point = (u, v) => [
    (0.5 - u) * 0.46,
    1.27 - v * 0.46,
    -0.163 + (u === 0 || u === 1 ? 0.045 : 0),
  ];
  const mesh = screen(
    model(({ quad }) => {
      for (let x = 0; x < 6; x++)
        for (let y = 0; y < 4; y++) {
          const a = x / 6,
            b = (x + 1) / 6,
            c = y / 4,
            d = (y + 1) / 4;
          quad(point(a, d), point(b, d), point(b, c), point(a, c), 0xffffff, {
            texture,
            uv: [
              [a, d],
              [b, d],
              [b, c],
              [a, c],
            ],
          });
        }
    }),
  );
  mesh.posed = true;
  const rest = mesh.slice();
  // Keep the printed area planar. Stretch only the seam around the ribs.
  const frame = new Float64Array(9);
  return (flesh, bend, draw) => {
    bend(flesh, 0, 1.04, -0.163, 0, 0, -1, frame, 0, null, 0);
    bend(flesh, 0.15, 1.04, -0.163, 0, 0, -1, frame, 3, null, 0);
    bend(flesh, 0, 1.19, -0.163, 0, 0, -1, frame, 6, null, 0);
    for (let i = 0; i < rest.length; i += 6) {
      const u = rest[i] / 0.15,
        v = (rest[i + 1] - 1.04) / 0.15;
      for (let j = 0; j < 3; j++)
        mesh[i + j] =
          frame[j] +
          u * (frame[j + 3] - frame[j]) +
          v * (frame[j + 6] - frame[j]);
      mesh[i + 2] += rest[i + 2] + 0.163;
    }
    draw(
      mesh,
      flesh.ox,
      flesh.oy,
      flesh.oz,
      flesh.yaw,
      Math.atan2(flesh.sp, flesh.cp),
      1,
      Math.atan2(flesh.sr, flesh.cr),
    );
  };
}

// The subject comes from the camera director, never an arbitrary chat name.
// No country, position, extra labels or messages are put on the feed.
export function visitingPlayer(tag, station, members, speaking, standby, pov) {
  if (!tag.at || tag.pop || tag.departure || tag.label || tag.spans || standby || pov ||
      !Number.isInteger(tag.seat) || tag.seat < 0 || tag.seat !== station?.subject ||
      (speaking && tag.seat === station.host)) return false;
  return members.some(m => m.seat === tag.seat && !m.idle && m.role === "player");
}

export function patchHandles(source) {
  // Use Rax's own occlusion, mobile margins, collision checks, coloured
  // handle font and head positions. Never re-enable the normal chat HUD.
  const hooks = [
    ["else if (i !== seat) tags.push({ seat: i, x: p.x, y: tagY, z: p.z, at: p });",
     `else if (liveCamera && headed && i === globalThis.station?.subject) {
          const [dx,dy,dz] = turnedPoint([0,1.62*headSize,0],headYaw,headLean,headTilt);
          tags.push({seat:i, x:hx+dx, y:hb+dy, z:hz+dz, at:p,
            liveRadius:.335*headSize + (style?.lift || 0)});
        } else if (!liveCamera && i !== seat) tags.push({seat:i,x:p.x,y:tagY,z:p.z,at:p});`],
    ["return { x, y: y + 10 * unit };",
     `if (liveCamera && t.liveRadius) {
          const radius = Math.ceil(t.liveRadius * projector.sy * H / (2*s.depth));
          return {x, y:y+radius+14*Math.max(2,Math.round(W/190))};
        }
        return { x, y: y + 10 * unit };`],
    ["projector.overlay(names, W, H);",
     `const worldOnly = projector.worldOnly;
        if (liveCamera) projector.worldOnly = false;
        try { projector.overlay(names, W, H); }
        finally { projector.worldOnly = worldOnly; }`],
    ["if (!episodeCamera && !xr && (tags.length || ownTag || chatting || ride))",
     "if ((!episodeCamera || liveCamera) && !xr && (tags.length || ownTag || chatting || ride))"],
    ["if (globalThis.raxBareTags) tags.length", "if (!liveCamera && globalThis.raxBareTags) tags.length"],
    ["if (tags.length && orbit <= 0.5) drawWorldNames",
     "if (tags.length && (liveCamera || orbit <= 0.5)) drawWorldNames"],
    ["const unit = hud.unit * (globalThis.raxTagScale || 1);",
     "const unit = liveCamera ? Math.max(2, Math.round(W / 190)) : hud.unit * (globalThis.raxTagScale || 1);"],
    ["if (t.pop) continue;", `if (t.pop || (liveCamera && !(${visitingPlayer})(t, globalThis.station, tagMembers, !!speech, globalThis.liveStandby, globalThis.livePOV))) continue;`],
    ["const country = t.spans || paperHandle", "const country = liveCamera || t.spans || paperHandle"],
    ["let parts = t.at && !plainTags", "let parts = !liveCamera && t.at && !plainTags"],
    ["member?.name || `guest ${t.seat + 1}`", "(!liveCamera && member?.name) || `guest ${t.seat + 1}`"],
    ["if (t.departure && label === t.departure.label)",
     `if (liveCamera && playerName) {
              const band = 0x100f1d;
              rect(-x-reach+unit, y-10*unit, .000006, 2*reach-2*unit, 13*unit, band);
              rect(-x-reach, y-9*unit, .000006, 2*reach, 11*unit, band);
            }
            if (t.departure && label === t.departure.label)`],
  ];
  // If a newly deployed game changes a hook, keep the camera online and
  // leave the film's hidden tags untouched until all hooks match again.
  if (!hooks.every(([from]) => source.includes(from))) return source;
  for (const [from,to] of hooks) source = source.replace(from, () => to);
  return source;
}

export function patchView(source, speechUnit = 2) {
  const setup = "const MATERIAL = Object.fromEntries(";
  const pose = /fleshBreathe\(flesh, rig, base, now, [^;]+;/;
  if (!source.includes(setup) || !pose.test(source))
    throw Error("Rax torso hooks changed");
  const speech =
    /const u = hud.unit, x = Math.round\(point.x \* W \/ 2\);[\s\S]{1,510}const h = \(rows.length \* 11 \+ 4\) \* u;/;
  // Speech is optional. A new HUD layout should keep its native bubbles
  // until we can adapt it, without taking down the encoder on reload.
  const compact =
    /const u = hud.unit, x = Math.round\(point.x \* W \/ 2\);[^{}]{1,320}const columns = [^;]+;\s+const rows = speechRows\(speech.text, columns\);[\s\S]{1,360}const h = \(rows.length \* 9 \+ 2\) \* u;/;
  return patchHandles(source)
    // Timed captions use the game's glyph wrapping and marker placement.
    .replace("liveCamera ? unit : Math.max(hud.unit", "liveCamera ? " + speechUnit + " : Math.max(hud.unit")
    .replace(
      compact,
      `
      const u = ${speechUnit}, rawX = Math.round(point.x * W / 2);
      const rawY = Math.round((point.y + .32 * headSize * projector.sy / point.depth) * H / 2) + 4 * u;
      const columns = Math.max(3, Math.floor(((W - 2 * hud.safeX) / u - 6) / 6));
      const rows = speechRows(speech.text, columns);
      const w = (Math.max(...rows.map(smallWidth)) + 4) * u;
      const h = (rows.length * 9 + 2) * u;
      const bound = Math.max(0, Math.floor((W-w)/2-hud.safeX-u));
      const x = Math.max(-bound, Math.min(bound, rawX));
      const y = Math.min(rawY, Math.floor(H/2-hud.safeY-h));
    `,
    )
    .replace(
      speech,
      `
      const u = ${speechUnit}, rawX = Math.round(point.x * W / 2);
      const rawY = Math.round((point.y + .32 * headSize * projector.sy / point.depth) * H / 2) + 4 * u;
      const rows = speechRows(speech, Math.min(34, ((W - 2 * hud.safeX) / u - 8) / 6));
      const w = (Math.max(...rows.map(row => row.length)) * 6 + 7) * u;
      const h = (rows.length * 11 + 4) * u;
      const bound = Math.floor((W-w)/2-hud.safeX);
      const x = Math.max(-bound, Math.min(bound, rawX));
      const y = Math.min(rawY, Math.floor(H/2-hud.safeY-h));
    `,
    )
    .replace(
      setup,
      () =>
        `const livePatch = (${backPatch})(globalThis.liveQR, textures, keyOf, model, screen);\n  ${setup}`,
    )
    .replace(
      pose,
      "$&\n        if (!far && whole && i === globalThis.station?.host) livePatch(flesh, fleshBend, draw);",
    );
}
