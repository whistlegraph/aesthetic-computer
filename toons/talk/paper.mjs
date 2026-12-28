import { cels } from "../../system/public/aesthetic.computer/disks/toons.mjs";
import { openAt, outside, frames, unit, ease, arc, mix } from "./score.mjs";
const { at, end, sit, pencil, twig, field, drawStick, chase, sniff, gulp, tussle, home, prize,
  heart, rays, spark, iris, cover, portrait, scarf, slash, box, paw, shadow, burst, page } = cels;
const { PI, cos, sin, floor, hypot, max, min } = Math;
const ink = "#191835", red = "#ff4054", milk = "#fffef4", gold = "#ffdc31";
const lerp = (f, a, b, x, y) => mix(x, y, unit(f, a, b));

export function speaking(lines, f) {
  const line = lines.find(l => l.start <= f && f < l.end);
  if (!line) return {};
  const idx = 2 * (f - line.start);
  const speech = { pose: line.poses[idx], level: Number(line.poses[idx + 1]) / 9 };
  return line.role === "pip" ? { pip: speech, line } : { pen: speech, line };
}

function dolly(k, x, y) { at(x * (1 - k), y * (1 - k), 0, k); }

// Listen to the last word before moving the eyes. A fast tilt on "fly"
// brings Pip's ears up, then the snout leads his body back down.
function talkBack(f, pip, ask) {
  field(f, ask ? 0 : 953);
  const t = ask ? f - 132 : f - 760;
  const up = ease(t, 9, 17) - ease(t, 25, 36);
  const accent = arc(unit(t, 28, 44));
  const look = ask ? up : accent;
  const dy = 4 * sin(t * 0.29) - 9 * (pip?.level || 0) - 19 * look;
  at(196, 684 + dy, -0.024, 1.92);
  sit(f, {
    tilt: ask ? -0.03 - 0.125 * look : -0.05 + 0.045 * sin(t * 0.29),
    mouth: "smile", blink: t === 1 || t === 2 || t === 33 || t === 34,
    up: ask ? 0.6 - 1.5 * up : -0.58, alert: 0.51 * look, speech: pip,
    crouch: 0.13 * (1 - ease(t, 4, 14)),
  });
  end();
  if (ask) {
    twig(501, 503, -0.26, 1.73);
    if (up > 0) rays(456, 229 - 40 * up, -1.05, up, red);
  } else {
    const spring = arc(unit(t, 0, 11));
    shadow(513, 523, 82 - 25 * spring, 10);
    pencil(471, 485 - 51 * spring + 11 * sin(f * 0.21), -1.28 - 0.13 * spring + 0.03 * sin(t * 0.27),
      1.37, t === 20 || t === 21 ? "blink" : t > 48 ? "eek" : "flat");
    if (t >= 48 && t < 58) rays(463, 212, -2.22, 1.16 * arc(unit(t, 47, 58)), red);
  }
}

function point(f, pen) {
  const t = f - 818;
  const blink = t < 3 || (t >= 22 && t <= 26);
  const shrug = arc(unit(t, 4, 22)), nod = arc(unit(t, 39, 52));
  const d = ease(t, 43, 60), a = -0.53 + 0.21 * shrug + 0.11 * nod;
  burst(180, 407, "#5b38db", "#8352fb", 0.004 * t);
  const x = 61 + 55 * d, y = 466 - 42 * shrug + 26 * nod + 9 * sin(t * 0.16) - 7 * (pen?.level || 0);
  for (const [u, v, n] of [[140, 140, 26], [94, 208, 13], [477, 483, 34], [531, 423, 14]]) {
    spark(u, v, n * (1 + 0.2 * sin(u + 0.15 * t)), u === 140 ? gold : milk, 0.16 * sin(0.1 * t));
  }
  pencil(x, y, a, 2.39, blink ? "blink" : t < 14 ? "eek" : "happy", pen);
  if (d > 0) spark(x - 2, y + 1, 47 * d, milk, -0.5 + d);
}

function endCard(ctx, f, guests) {
  const { left, top, width, height } = cels.bounds;
  const t = f - 882, lean = ease(t, 20, 33), n = unit(t, 0, 23);
  page();
  // The red lead draws a heart in a single stroke. Both the point and the
  // outline travel on the same curve and finish at the bottom.
  function trace(q) {
    const a = PI - 2 * PI * q;
    return [277 + 170 * sin(a) ** 3, 248 - 11 * (13 * cos(a) - 5 * cos(2 * a) - 2 * cos(3 * a) - cos(4 * a))];
  }
  const [x, y] = trace(n);
  ctx.beginPath();
  ctx.moveTo(...trace(0));
  for (let i = 1; i <= 128; i++) ctx.lineTo(...trace(n * i / 128));
  if (n >= 1) {
    ctx.fillStyle = "#ffbdc7";
    ctx.fill();
  }
  for (const [w, color] of [[20, ink], [12, red]]) {
    ctx.lineWidth = w;
    ctx.strokeStyle = color;
    ctx.stroke();
  }
  const rise = unit(t, 19, 32);
  const ledge = 462 + min(52, -top * 0.3);
  at(264, 715 - 402 * rise - 53 * arc(rise) + 3 * sin(t / 3) - top * (1 - rise), 0.055, 1.41);
  cels.shape("M-75 240 Q-74 100 -41 62 L38 65 Q80 108 72 240Z", milk, ink, 6);
  at(0, 83, 0, 1.57);
  scarf(f);
  end();
  portrait(f, { wink: t > 38 && t < 45, k: 0.43 * arc(rise) });
  end();
  const tipX = mix(x, 395 + 3 * sin(t * 0.29), lean);
  const tipY = mix(y, 421 + 4 * cos(t * 0.24), lean);
  pencil(tipX, tipY, mix(-1.05 + 0.22 * sin(n * PI * 2), -1.11, lean), 1.62,
    t === 33 || t === 34 ? "blink" : "happy");
  if (lean > 0) {
    spark(85, 308, 26 * lean, gold, 0.16);
    heart(565, 345, 25 * lean, 0.28);
    rays(491, 105, -1.3, lean, red);
  }
  box(left - 1, ledge, width + 2, height, "#fff6df");
  slash(left, ledge, left + width, ledge, ink, 6);
  for (let y = ledge + 47; y < top + height; y += 47) slash(left, y, left + width, y, "#cbdde8", 2.5);
  for (const sign of [-1, 1]) {
    const r = ease(t, 27 + sign, 34 + sign);
    if (r > 0) {
      at(264 + sign * 97, ledge + r * 21, 0, -sign * 2.11 * r, 2.11 * r);
      paw(0, 0);
      end();
    }
  }
  for (let i = 0; i < guests; i++) {
    const r = unit(t, 31 + 4 * i, 40 + 4 * i);
    if (r === 0) continue;
    at([132, 510, 319][i], ledge + 103 + 289 * (1 - r) - 43 * arc(r) - top * (1 - r), 0.06 - 0.07 * i, 0.66);
    at(0, 80, 0, 1.3);
    scarf(f);
    end();
    portrait(f - 4 * i, { bite: i === 0, stick: true, coat: ["#ff953d", "#ff90b0", "#339e9c"][i] });
    end();
  }
  if (t >= 51) {
    const radius = mix(hypot(width, height), 65, ease(t, 51, 64)) * (1 - ease(t, 68, 76));
    iris(511, 185, radius);
  }
}

// If a browser cannot make a WebGL context, carry the race across the
// printed sky for the same number of frames and keep all the dialogue.
function flipbook(f) {
  const q = f - openAt;
  burst(313, 323, "#31269d", "#604bee", 0.006 * q);
  for (let i = 0; i < 22; i++) {
    const r = 20 + ((97 * i + 5 * q) % 552), a = i * 13 + q * 0.007;
    spark(320 + cos(a) * r, 320 + sin(a) * r, 5 + r / 34, i % 2 ? gold : milk);
  }
  at(214, 438 + 49 * sin(q * 0.07), -0.19 + 0.07 * sin(q * 0.2), 1.14);
  cels.run(q);
  end();
  twig(510, 203 + 52 * sin(q * 0.15), 0.2 * q, 1.31);
}

export function paper(ctx, frame, lines, show = {}, fallback = false) {
  const f = floor(frame);
  const { pip, pen } = speaking(lines, f);
  const hover = sin(f * 0.28) * 6 - (pen?.level || 0) * 12;
  cels.onPaper(ctx, () => {
    if (show.poster || f < 36) return cover(show.poster ? 18 : f, !!show.poster);
    if (f < 132) {
      const k = f < 62 ? 39 + 12 * ease(f, 36, 45) + unit(f, 45, 62) : f < 96 ? lerp(f, 62, 96, 52, 81) : lerp(f, 96, 132, 81, 85);
      dolly(1 + 0.048 * ease(f, 43, 90), 517, 280);
      const lean = -0.46 * ease(f, 64, 79) - 0.19 * ease(f, 94, 108);
      drawStick(k, { clock: f, speech: pen, hover: f < 54 || f > 97 ? hover : 0, lean });
      end();
    } else if (f < 168) talkBack(f, pip, true);
    else if (f < 237) {
      const k = f < 206 ? lerp(f, 168, 206, 82, 87) : f < 220 ? lerp(f, 206, 220, 87, 99) : lerp(f, 220, 237, 99, 124);
      const zoom = ease(f, 170, 197) - ease(f, 208, 223);
      dolly(1 + 0.14 * zoom, 515, 273);
      drawStick(k, { clock: f, speech: pen, hover: hover - 25 * zoom, lean: -0.59 * (1 - ease(f, 202, 218)) });
      end();
    } else if (f < openAt || (!fallback && f < 272)) chase(124 + f - 237);
    else if (fallback && f < outside) flipbook(f);
    else if (f >= 439 && f < 484) chase(186 + f - 484);
    else if (f < 590) {
      const k = f < 512 ? 186 + f - 484 : f < 555 ? lerp(f, 512, 555, 214, 217)
        : f < 567 ? lerp(f, 555, 567, 217, 224) : f < 580 ? 224 : lerp(f, 580, 590, 224, 238);
      dolly(1 + 0.07 * ease(f, 517, 586), 333, 272);
      sniff(k, { pip, pen, hover });
      end();
    } else if (f < 606) gulp(f - 352, pen);
    else if (f < 632) tussle(f - 352);
    else if (f < 676) home(f - 352);
    else if (f < 760) {
      const k = f < 696 ? f - 352 : lerp(f, 696, 760, 344, 374);
      dolly(1 + 0.39 * ease(f, 698, 747), 508, 359);
      prize(k, 0, pen);
      end();
    } else if (f < 818) talkBack(f, pip, false);
    else if (f < 882) point(f, pen);
    else endCard(ctx, f, show.guests || 0);
  });
}

export function paintTap(ctx, f, tap) {
  if (!tap || f <= tap.frame || f >= tap.frame + 16 || f > frames - 16) return;
  cels.onPaper(ctx, () => {
    const { left, top, width, height } = cels.bounds;
    const t = (f - tap.frame) / 16;
    heart(left + tap.x * width, top + tap.y * height - 82 * t, 37 * arc(t), -0.25 + 0.55 * t);
  });
}

export function title(ctx, poster) {
  cels.onPaper(ctx, () => {
    const room = Math.min(115, -cels.bounds.top * 0.64);
    const { left, top, width } = cels.bounds;
    const wash = ctx.createLinearGradient(0, -room, 0, 262 - room);
    wash.addColorStop(0, "#1d135abf");
    wash.addColorStop(1, "#1d135a00");
    box(left, top, width, 262 - top, wash);
    at(16, -room, 0, .95);
    cels.letters(18, true);
    end();
    if (poster !== "cover") cels.playButton(577 + room * .83);
  });
}
