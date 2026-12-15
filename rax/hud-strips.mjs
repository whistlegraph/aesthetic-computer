// 🧭 The top and the foot of the screen, for every world that has them: rax's view and uni's cockpit outside.
// What stands where, in which order and how far apart is decided here; each world measures its own type and
// paints with its own renderer. Everything is in HUD pixels from the screen's top left, `unit` to a type pixel.
import { ASK_MARK } from './ask-word.mjs';
export const ROW = 10; // a row of type, in units

// Where you are, as the corner says it: x,y,z, each in its axis' colour, the commas dim and nothing between.
// `whole` rounds them (a tall screen has no room for the tenths).
export function placeSpans(at, inks, dim, whole = false) {
  const spans = [];
  for (const axis of ['x', 'y', 'z']) {
    if (spans.length) spans.push({ text: ',', color: dim, gap: 0 });
    spans.push({ text: whole ? String(Math.round(at[axis])) : at[axis].toFixed(1), color: inks[axis], gap: 0 });
  }
  return spans;
}

// The top left: the place, then a short hint after it on the same row when there is room, under it when there is
// not; the whole of it is one thing to press.
//   label   how wide the place is in the world's own type, { wide, small }: the small is taken when `compact` asks,
//           or on a wide screen when the full one does not fit
//   hint    how wide the hint is (0: none)
//   clock   a thing standing in the top right, { x, h }: the place goes under it when it cannot go beside it
//   press   the least a finger needs, measured from the screen's corner (0: a mouse)
export function topLeft({ unit = 1, width, height, safeX, safeY, label, hint = 0, clock = null, compact = false, press = 0 }) {
  const available = (clock?.x ?? width - safeX) - safeX - 2 * unit;
  compact = compact || (height <= width && label.wide > available);
  const labelW = compact ? label.small : label.wide;
  const belowClock = labelW > available && clock ? clock.h + 2 * unit : 0;
  const hintOffset = labelW ? labelW + 4 * unit : 0;
  const sameLine = hintOffset + hint <= (belowClock ? width - 2 * safeX : available);
  const wrapGap = hint && !sameLine ? 3 * unit : 0; // (the hint on a row of its own stands clear of the place's numbers)
  const h = (hint && !sameLine ? 2 : 1) * ROW * unit + wrapGap;
  const buttonW = sameLine && hint ? hintOffset + hint : Math.max(labelW, hint);
  const y = safeY + belowClock;
  return {
    compact, labelW, sameLine, rows: (h + belowClock) / (ROW * unit),
    rect: { x: safeX, y, w: press ? Math.max(buttonW, press - safeX) : buttonW, h: press ? Math.max(h, press - safeY) : h },
    label: { x: safeX, y },
    hint: hint ? { x: safeX + (sameLine ? hintOffset : 0), y: sameLine ? y : y + ROW * unit + wrapGap } : null,
  };
}

// The foot: rows of keys and what they do, in the bottom right, the last row lowest. `wide` is the widest row.
// The box is where the rows ask to stand (a world with other things down there may move it); a row's type is
// centred across it, `up(i)` over the last row, and hangs `lift` under the box's foot, so that the foot of the
// type stands the screen's own margin from the edge, as the top's head does from the top.
export function footRows({ unit = 1, width, height, safeX, safeY, wide, count }) {
  const step = (height < 240 * unit ? 11 : 14) * unit, h = step * count, lift = 6 * unit, w = wide + 2 * unit;
  return { step, lift, box: { x: width - safeX - w, y: height - safeY - h - lift, w, h }, up: (i) => (count - 1 - i) * step };
}

// 🕰️ The time of day as the top right says it: the hour bright, the minutes paler, the seconds dim, and am or pm
// in orange by day and violet by night. Parts are { t, c, gap }, gaps in type pixels.
export function clockSpans(date) {
  const text = date.toLocaleTimeString([], { hour: 'numeric', minute: '2-digit', second: '2-digit' }).toLowerCase().replace(/\s+/g, ' ');
  const digits = text.match(/^(\d+):(\d+):(\d+)\s*(.*)$/);
  if (!digits) return [{ t: text, c: 0xd0d4e0, gap: 0 }];
  const [, hour, minute, seconds, half] = digits, byDay = date.getHours() >= 6 && date.getHours() < 18;
  const spans = [
    { t: hour, c: 0xffffff, gap: 1 }, { t: ':', c: 0x8b90a0, gap: 1 },
    { t: minute, c: 0xd0d4e0, gap: 1 }, { t: ':', c: 0x8b90a0, gap: 1 },
    { t: seconds, c: 0x8b90a0, gap: half ? 3 : 0 },
  ];
  if (half) spans.push({ t: half, c: byDay ? 0xffb86b : 0xb46bff, gap: 0 });
  return spans;
}

// The top right's line, fitted: all of it when it fits in `available`, else the version and the time, else the
// version alone. `widthOf(parts)` measures in type pixels; `available` is in HUD pixels. Returns { line, wide }.
export function fitTopRight(line, clock, available, widthOf, unit = 1) {
  const wide = widthOf(line);
  if (line[0]?.badge && wide * unit > available) {
    const compact = [line[0], ...clock];
    if (widthOf(compact) * unit > available) return { line: [line[0]], wide: line[0].w };
    return { line: compact, wide: widthOf(compact) };
  }
  return { line, wide };
}

// Each action has its own colour, shared by its words and its key caps, so the eye finds a control by colour
// (2026-11-08). Separators stay dim. A world may lend words of its own (`extra`).
export const ACTION_COLORS = {
  move: 0x6bb6ff, turn: 0x8fd3ff, look: 0x8fd3ff, jump: 0x3fb950, jumps: 0x3fb950,
  camera: 0xb46bff, build: 0xffe066, builds: 0xffe066, use: 0xff9f43, drop: 0xff6b6b,
  cursor: 0x00ffff, paint: 0xff7ac8, chalk: 0xe8e8e8, rooms: 0x2ec4b6, 'lock on': 0x00ffff, lock: 0x00ffff, watch: 0x00ffff, hunt: 0x00ffff, release: 0x00ffff, remove: 0xff6b6b, cancel: 0xff6b6b, prompt: 0xb0b0ff, '$ list': 0xffd28a, list: 0xffd28a, chat: 0x9be7a0,
  change: 0xffe066, next: 0x00ffff, unlock: 0x00ffff,
  train: 0xd7a6ff, up: 0x3fb950, down: 0xff9f43, roll: 0xff7ac8, zoom: 0x8fd3ff, density: 0xb0b0ff, fast: 0xffe066, boost: 0xffe066, drone: 0xb46bff, warp: 0x5ef2c8, bike: 0x5ef2c8, 'full screen': 0xb0b0ff,
};
const actionWord = (text) => text.replace(/^[\s:]*(drag to )?/, '').trim();
export const actionColor = (text, extra = null) => extra?.[actionWord(text)] ?? ACTION_COLORS[actionWord(text)] ?? null;
// Split a text run on its separators: the verbs take their colours, the slashes and colons stay dim.
const colourWords = (s, extra) =>
  s.text.split(/(\s*\/\s*)/).filter(Boolean).map((t) => {
    const c = /^\s*\/\s*$/.test(t) ? null : actionColor(t, extra);
    return { ...s, text: t, color: c ?? s.color };
  });
// Verbs take their colours and each key cap the colour of the action it leads to (the next verb); separators stay dim.
export function colourRow(spans, extra = null) {
  const out = spans.flatMap((s) => (s.text && !s.badge ? colourWords(s, extra) : [s]));
  for (let i = out.length - 1, next = null; i >= 0; i--) {
    const s = out[i];
    if (s.cap) { if (next) out[i] = { ...s, color: next }; }
    else if (s.text && actionColor(s.text, extra) !== null) next = s.color;
    else if (s.text && /\//.test(s.text)) next = null;
  }
  return out;
}
// A legend's lines as rows of spans, lit while their keys are down. A line is a string in hintSpans' words
// ("[LS] move / [RS] look") or a list of words and [cap, code] keys. `spansOf(line, color, own)` is hintSpans
// (highlight.mjs), passed in so this file stays free of a renderer; `held` is { keys: [codes], pad: [badges] }.
export function legendSpanRows(input, held, lines, spansOf, dim, own = false, extra = null) {
  const down = new Set(held?.[input === 'keys' ? 'keys' : input] || []);
  const lit = (code) => (Array.isArray(code) ? code.some((c) => down.has(c)) : down.has(code));
  return lines.map((line) => {
    const spans =
      typeof line === 'string'
        ? spansOf(line, dim, own).map((s) => (s.badge && down.has(s.badge) ? { ...s, lit: true } : s))
        : line.map((part) => (typeof part === 'string' ? { text: part, color: dim } : { cap: part[0], lit: lit(part[1]) }));
    return Object.assign(colourRow(spans, extra), { legend: true }); // (marked, so a small screen can say it in its keys alone: briefRow)
  });
}

// 🪪 The bottom left, as rax stands it: the name on the bottom margin at the corner, and the portrait's frame over
// it. Top-left coordinates in HUD pixels: `portrait` is the picture (24 square), `frame` the picture and its rim,
// `name` the top left of the name's 10-row line. `rise` is how far the picture's foot stands over the margin.
export function cornerCard({ unit = 1, height, safeX, safeY, rise = 14 }) {
  const S = 24 * unit, x = safeX + unit, foot = height - safeY - rise * unit;
  return { portrait: { x, y: foot - S, w: S, h: S }, frame: { x: x - unit, y: foot - S - unit, w: S + 2 * unit, h: S + 2 * unit },
    name: { x: safeX, y: height - safeY - ROW * unit } };
}

// 🗣️ Aesel's asks (its board, agent-lane.mjs). Keep request titles beside their IDs. On a phone give the title its own
// line if needed, and cycle the worker details in groups that fit.
export function askRows(board, available, measure, second) {
  if (!board?.asks?.length) return [];
  const { asks, machine, waiting } = board;
  const ask = asks[0];
  const ink = { working: 0x60e7ff, testing: 0x60e7ff, deploying: 0x60e7ff, live: 0x69edac, done: 0x69edac, failed: 0xff6868, stopped: 0xff997a };
  const part = (t, c = 0xe1d5ff) => ({ t, c, w: measure(t) });
  const groups = parts => {
    const lines = [];
    for (const p of parts) {
      if (p.w > available) continue;
      let line = lines.at(-1);
      if (!line || line.wide + 5 + p.w > available) {
        line = { wide: 0, parts: [] };
        lines.push(line);
      }
      line.wide += (line.wide ? 5 : 0) + p.w;
      line.parts.push(p);
    }
    return lines;
  };
  const agent = part(ask.agent || board.agent, 0xffabed);
  const host = part(machine, 0xb5caff);
  const tag = part('aesel', 0xffabed);
  function addTitle(lines, title) {
    if (!title || !lines.length) return;
    let line = lines.at(-1);
    const room = available - line.wide - 5;
    if (measure(title) > room && room < measure(title.slice(0, 18))) {
      line = { wide: 0, parts: [] };
    }
    const gap = line.wide ? 5 : 0;
    const limit = available - line.wide - gap;
    if (measure(title) > limit) {
      let end = title.length - 1;
      while (end && measure(title.slice(0, end) + '...') > limit) end--;
      if (!end) return;
      const space = title.lastIndexOf(' ', end);
      title = title.slice(0, space >= end / 2 ? space : end) + '...';
    }
    const label = part(title, 0xe1d5ff);
    if (!line.wide) lines.push(line);
    line.parts.push(label);
    line.wide += gap + label.w;
  }
  const id = part(ask.id, 0xffffff);
  const state = part(ask.status, ink[ask.status] || 0xffd56b);
  // waiting includes queued rows beyond the five on the board. A full
  // five-row active batch can itself be longer than the board reports.
  const active = asks.filter(t => ['working', 'approval', 'retrying', 'paused', 'testing', 'deploying'].includes(t.status)).length;
  const open = waiting + active;
  const badge = part(ASK_MARK + ' ' + open + (active === 5 ? '+' : ''), 0xffd56b);
  const status = groups(open ? [badge, id, state] : [id, state]);
  if (!status.length) return [];
  if (status[0].wide + tag.w + 5 <= available) {
    status[0].parts.unshift(tag);
    status[0].wide += tag.w + 5;
  }
  addTitle(status, ask.summary);
  const details = [agent, host];
  if (ask.checks) details.unshift(part(ask.checks+' passed', 0x69edac));
  if (ask.reason || ask.revision) details.push(part(ask.reason || ask.revision, ink[ask.status]));
  if (ask.helpers) details.push(part('+' + ask.helpers + ' sub', 0x98e5ff));
  for (const name of ask.names || []) details.push(part(name, 0x98e5ff));
  if (ask.tokens != null) details.push(part(ask.tokens.toLocaleString('en-US') + ' tok', 0x67f1cd));
  if (ask.usd != null) details.push(part('$' + ask.usd.toFixed(ask.usd < .01 ? 4 : 2), 0x94efac));
  if (waiting > asks.filter(t => t.status === 'queued').length) details.push(part(waiting + ' queued', 0xffd56b));
  for (const p of details) {
    if (!status[0].parts.includes(state) || status[0].wide + 5 + p.w > available) break;
    status[0].parts.push(p);
    status[0].wide += 5 + p.w;
  }
  const more = groups(details.filter(p => !status[0].parts.includes(p)));
  const rows = [...status];
  if (more.length) rows.push(more[Math.floor(second / 3) % more.length]);
  const others = asks.slice(1).map(t => {
    const brief = t.id + ' ' + t.status;
    const spent = t.tokens == null ? '' : ' ' + t.tokens.toLocaleString('en-US') + ' tok';
    return part(measure(brief + spent) <= available ? brief + spent : brief, ink[t.status] || 0xffd56b);
  });
  if (asks.slice(1).some(t => t.summary)) {
    others.forEach((brief, i) => {
      const t = asks[i + 1];
      const lines = groups(brief.w <= available ? [brief] : [part(t.id), part(t.status, brief.c)]);
      addTitle(lines, t.summary);
      rows.push(...lines);
    });
  } else {
    const lines = groups(others);
    if (lines.length) rows.push(lines[Math.floor(second / 3) % lines.length]);
  }
  return rows;
}
