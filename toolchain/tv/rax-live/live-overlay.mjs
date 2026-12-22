// Runs in the broadcast browser before the page's own scripts. The QR is
// always kept for the patch on the host's back. With `badge`, a sign also
// shows on the page, which the screencast films, while the camera tours an
// empty bowl: nobody is playing, so the viewer is told how to come in. It
// goes away when the camera has someone to follow.
// With `call` ({ every, show, first } in ms) the camera also calls the people
// watching in every so often, whoever is in the bowl (2026-12-19, @jeffrey:
// "so they have a c2a who are lurking"): the sign comes up for `show` over a
// player too, saying "come and play", and `liveCall` (live-call.mjs) sings
// the line each time.
// The sign is type set across the frame with no ground behind it, in the
// manner of the game's guest title (rax/guest-title.mjs): every letter inked
// round and dropped a hard shadow, "scan to enter" a letter to a lamp colour
// and stepping, the raX mark with its glint, the code shaded cell by cell in
// a pink and gold frame with its ring of chasing lamps. A phone cannot scan
// its own screen, so the address is spelt as well.
// `art` is { glyphs, mark, tiny }; left out, each comes from the game's
// modules at `from`. Whatever cannot load is left off, down to the code alone.
export function installOverlay({ modules, size, badge, art, from = "", call }) {
  globalThis.liveQR = { modules, size };
  if (!badge || globalThis.liveBadge) return;
  globalThis.liveBadge = true;
  const INK = "#210c22", SKY = "#bde9ff", PINK = "#ff4679";
  const LAMPS = [PINK, "#ffad37", "#ffeb61", "#45ffde", "#5dadff", "#f579ff"];
  const LIGHT = ["#fffdf2", "#fffaa8", "#ffecfa", "#d6fffa"];
  const DARK = ["#09051a", "#280d37", "#151329", "#2d0738"];
  const TINT = ["#eadcff", "#ffdcf5", "#ffedaa", "#ccfaff"];
  // Two clear cells round the code: one tinted, one cream.
  const margin = 2, pitch = 3, rim = 6, edge = 4;
  const cells = size + 2 * margin, code = cells * pitch, frame = code + 2 * rim;
  const toward = (color, white) => "#" + [1, 3, 5].map((i) => {
    const v = parseInt(color.slice(i, i + 2), 16);
    return Math.round(v + (255 - v) * white).toString(16).padStart(2, "0");
  }).join("");

  const compose = ({ glyphs, mark, tiny }) => {
    // A glyph is [width, height, xoff, yoff, advance, rows] in an 8-row cell
    // (lib/chunky-font.mjs), a row's leftmost dot 0x80.
    const glyph = (ch) => glyphs[ch] || glyphs["?"];
    const wide = (text) => [...text].reduce((w, ch) => w + glyph(ch)[4], -1);
    const letters = (pen, text, x, y, s, color) => {
      [...text].forEach((ch, i) => {
        const [w, h, xoff, yoff, advance, rows] = glyph(ch);
        pen.fillStyle = typeof color === "string" ? color : color(i);
        for (let r = 0; r < h; r++)
          for (let c = 0; c < w; c++)
            if (rows[r] & (0x80 >> c)) pen.fillRect(x + (xoff + c) * s, y + (8 - yoff - h + r) * s, s, s);
        x += advance * s;
      });
    };
    // Ink on four sides and a shadow twice as far down and right, then the face.
    const inked = (s, face) => {
      const e = Math.max(1, Math.round(s * 0.45));
      for (const [dx, dy] of [[-e, 0], [e, 0], [0, e], [0, -e], [e, 2 * e]]) face(dx, dy, INK);
      face(0, 0);
    };
    const write = (pen, text, x, y, s, color) =>
      inked(s, (dx, dy, ink) => letters(pen, text, x + dx, y + dy, s, ink ?? color));
    const stamp = (pen, art, x, y, s, color) => inked(s, (dx, dy, ink) => {
      for (const p of art.pixels) {
        pen.fillStyle = ink ?? color(p);
        pen.fillRect(x + dx + p.x * s, y + dy + p.y * s, s, s);
      }
    });
    const star = (pen, cx, cy, r) => {
      for (let i = -r; i <= r; i++) {
        const d = Math.round(r * 0.56 * (1 - Math.sqrt(Math.abs(i / r))) ** 2);
        pen.fillStyle = Math.abs(i) < r * 0.32 ? "#ffffff" : "#ffda59";
        pen.fillRect(cx - d, cy + i, 2 * d + 1, 1);
      }
    };
    const codeAt = (pen, x, y, tick) => {
      pen.fillStyle = INK; pen.fillRect(x + 3, y + 3, frame, frame);
      pen.fillStyle = "#e62268"; pen.fillRect(x, y, frame, frame);
      pen.fillStyle = "#5c092d"; pen.fillRect(x + 1, y + 1, frame - 2, frame - 2);
      pen.fillStyle = "#ffc459"; pen.fillRect(x + rim - 1, y + rim - 1, code + 2, code + 2);
      for (let cy = 0; cy < cells; cy++)
        for (let cx = 0; cx < cells; cx++) {
          const ring = Math.min(cx, cy, cells - 1 - cx, cells - 1 - cy);
          const shade = ((cx * 73 ^ cy * 151 ^ cx * cy * 37) >>> 2) & 3;
          pen.fillStyle = ring < 1 ? TINT[shade] : ring < margin ? "#fffdf5"
            : (modules[(cy - margin) * size + cx - margin] ? DARK : LIGHT)[shade];
          pen.fillRect(x + rim + cx * pitch, y + rim + cy * pitch, pitch, pitch);
        }
      // Lamps round the rim, every fourth one lit, the lit ones stepping on.
      const run = frame - rim, step = Math.max(1, Math.round(run / (1.25 * rim)));
      const bulb = Math.max(1, Math.floor(rim * 0.54)), inset = Math.floor((rim - bulb) / 2);
      for (let side = 0; side < 4; side++)
        for (let i = 0; i < step; i++) {
          const t = Math.round((i * run) / step), lamp = i + side * step;
          const bx = x + [t, run, run - t, 0][side] + inset, by = y + [0, t, run, run - t][side] + inset;
          const hot = (((lamp - tick) % 4) + 4) % 4 === 0;
          if (hot) {
            pen.fillStyle = "#ffffff";
            pen.fillRect(bx - 1, by + 1, bulb + 2, bulb - 2);
            pen.fillRect(bx + 1, by - 1, bulb - 2, bulb + 2);
          }
          pen.fillStyle = hot ? "#fffaca" : LAMPS[Math.floor((lamp * 6) / (4 * step))];
          pen.fillRect(bx, by, bulb, bulb);
        }
    };
    // The rows, top down: each its height, width, the gap under it and its pen.
    const rows = [];
    if (glyphs) {
      // The dots of "empty..." come one at a time. Over a player the row asks the watcher in.
      const said = ["bowl is empty", "come and play"], span = (text) => wide(text + "...") * 2;
      rows.push({ h: 16, w: Math.max(...said.map(span)), lead: 6,
        draw(pen, x, y, tick, busy) {
          const text = said[+!!busy];
          write(pen, text + ".".repeat(1 + (tick >> 2) % 3), x + Math.floor((this.w - span(text)) / 2), y, 2, SKY);
        } });
      rows.push({ h: 32, w: wide("scan to enter") * 4, lead: 10,
        draw: (pen, x, y, tick) => write(pen, "scan to enter", x, y, 4, (i) => LAMPS[(((i - (tick >> 1)) % 6) + 6) % 6]) });
      const bang = wide("!") * 5, name = mark ? mark.w * 5 : wide("raX") * 5, tall = mark ? mark.h * 5 : 40;
      rows.push({ h: Math.max(frame, tall), w: frame + 8 + name + 10 + bang + 3 + 7, lead: 10,
        draw(pen, x, y, tick) {
          codeAt(pen, x, y + Math.floor((this.h - frame) / 2), tick);
          const nx = x + frame + 8, ny = y + Math.floor((this.h - tall) / 2);
          // A glint crosses the mark on a slant, as on the title.
          const sweep = ((tick % 48) / 32) * 34 - 4;
          if (mark) stamp(pen, mark, nx, ny, 5, (p) =>
            toward(p.color, 0.9 * Math.max(0, 1 - Math.abs(p.x + p.y * 0.44 - sweep) / 3)));
          else write(pen, "raX", nx, ny, 5, PINK);
          write(pen, "!", nx + name + 10, ny + tall - 35, 5, PINK);
          star(pen, nx + name + 10 + bang + 6, ny + 8, 3 + Math.round(1.5 * (1 + Math.sin(tick / 2.5))));
        } });
      const type = wide("or type") * 2;
      if (tiny) rows.push({ h: Math.max(16, tiny.h * 4), w: type + 6 + tiny.w * 4, lead: 0,
        draw(pen, x, y) {
          write(pen, "or type", x, y + this.h - 14, 2, SKY);
          stamp(pen, tiny, x + type + 6, y + this.h - tiny.h * 4, 4, (p) => p.color);
        } });
      else rows.push({ h: 16, w: wide("or type rax.ac") * 2, lead: 0,
        draw: (pen, x, y) => write(pen, "or type rax.ac", x, y, 2, SKY) });
    } else rows.push({ h: frame, w: frame, lead: 0, draw: (pen, x, y, tick) => codeAt(pen, x, y, tick) });
    const inner = Math.max(...rows.map((row) => row.w));
    const W = edge + inner + edge, H = edge + rows.reduce((h, row) => h + row.h + row.lead, 0) + edge;
    const paint = (pen, tick, busy, live) => {
      pen.clearRect(0, 0, W, pen.canvas?.height ?? H);
      let y = edge;
      for (const row of rows) {
        row.draw(pen, edge + Math.floor((inner - row.w) / 2), y, tick, busy);
        y += row.h + row.lead;
      }
      if (live) {
        const left = Math.floor((W-live.w)/2), top = H + 2;
        const css = color => "#" + color.toString(16).padStart(6,"0");
        live.draw((x,y,w,h,color) => {
          pen.fillStyle = css(color);
          pen.fillRect(left+x,top+y,w,h);
        }, (name,x,y,color) => {
          letters(pen,name,left+x+1,top+y+1,1,INK);
          letters(pen,name,left+x,top+y,1,css(color));
        });
      }
    };
    return { W, H, paint, hasType: !!glyphs };
  };
  // Whole screen pixels to a dot, as the game's own HUD. A portrait frame is
  // filled side to side, 13% down, below the host row TikTok draws; a wide
  // one carries the sign smaller, in its top left corner.
  const place = (sign) => {
    const tall = innerHeight > innerWidth, style = sign.style;
    const u = Math.max(2, Math.floor(tall ? innerWidth / 240 : innerHeight / 360));
    style.position = "fixed"; style.zIndex = "2147483647"; style.pointerEvents = "none";
    style.imageRendering = "pixelated";
    style.width = sign.width * u + "px"; style.height = sign.height * u + "px";
    style.left = (tall ? Math.floor((innerWidth - sign.width * u) / 2) : 8 * u) + "px";
    style.top = (tall ? Math.round(innerHeight * 0.13) : 8 * u) + "px";
  };
  const show = async () => {
    const load = (file, pick) => import(from + file).then(pick, () => null);
    const { W, H, paint, hasType } = compose(art ?? {
      glyphs: await load("/chunky-font.mjs", (m) => m.glyphs),
      mark: await load("/rax-mark.mjs", (m) => m.raxMark({ glitch: 0, shadow: false })),
      tiny: await load("/rax-mark.mjs", (m) => m.raxMarkTiny({ suffix: ".ac" })),
    });
    const sign = document.createElement("canvas");
    sign.id = "live-badge"; sign.width = W; sign.height = H;
    const pen = sign.getContext("2d");
    // The signed camera's public destinations can change mid-call. Extend
    // the sign downwards so the QR and its scan margin never move.
    const draw = (tick, busy) => {
      const live = hasType && globalThis.raxLiveSign?.();
      const row = live && live.w <= W ? live : null;
      const height = H + (row ? row.h + edge : 0);
      if (sign.height !== height) {
        sign.height = height;
        place(sign);
      }
      paint(pen, tick, busy, row);
    };
    draw(0, false);
    place(sign);
    addEventListener("resize", () => place(sign));
    document.documentElement.append(sign);
    // The camera calls liveTour each frame it has nobody to film. Three
    // seconds of that is an empty bowl; a cut to a player takes the sign
    // down within half a second. Without a tour (a test page) it stays up.
    const tour = globalThis.liveTour;
    let toured = -Infinity, since = null, tick = 0;
    if (tour) globalThis.liveTour = (...shot) => { toured = performance.now(); return tour(...shot); };
    sign.style.display = tour ? "none" : "block";
    // The call: due every `every`, the first after `first`. It waits out the
    // three seconds in which the bowl may or may not be empty.
    let due = call ? performance.now() + (call.first ?? call.every) : Infinity, until = -Infinity;
    setInterval(() => {
      const now = performance.now(), empty = !tour || now - toured < 400;
      since = empty ? since ?? now : null;
      const vacant = !tour || (empty && now - since >= 3000);
      if (now >= due && (vacant || !empty)) {
        due = now + call.every;
        until = now + call.show;
        globalThis.liveCall?.();
      }
      const up = vacant || now < until;
      sign.style.display = up ? "block" : "none";
      if (up) draw(++tick, !vacant);
    }, 125);
  };
  if (document.readyState === "loading") addEventListener("DOMContentLoaded", show);
  else show();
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
    // Keep the ordinary tag's fields, including the TV title's featured flag.
    ["else if (i !== seat) tags.push({ seat: i, x: p.x, y: tagY, z: p.z, at: p",
     `else if (liveCamera && headed && i === globalThis.station?.subject) {
          const [dx,dy,dz] = turnedPoint([0,1.62*headSize,0],headYaw,headLean,headTilt);
          tags.push({seat:i, x:hx+dx, y:hb+dy, z:hz+dz, at:p,
            liveRadius:.335*headSize + (style?.lift || 0)});
        } else if (!liveCamera && i !== seat) tags.push({ seat: i, x: p.x, y: tagY, z: p.z, at: p`],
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
    // Keep the name clear of the QR sign and the small portrait invitation.
    ["const occupied = [...blocks, ...nameBounds];",
     `const occupied = [...blocks, ...nameBounds];
          if (liveCamera) for (const id of ["live-badge", "live-play-link"]) {
            const sign = document.getElementById(id);
            if (!sign || sign.style.display === "none") continue;
            const r = sign.getBoundingClientRect();
            occupied.push({x:r.left*W/innerWidth, y:r.top*H/innerHeight,
              w:r.width*W/innerWidth, h:r.height*H/innerHeight});
          }`],
    ["let parts = t.at && !plainTags", "let parts = !liveCamera && t.at && !plainTags"],
    ["member?.name || `guest ${t.seat + 1}`", "(!liveCamera && member?.name) || `guest ${t.seat + 1}`"],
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
