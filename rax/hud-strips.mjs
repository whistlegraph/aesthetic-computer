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
//   clock   Uni can supply an existing clock. Rax places the prompt first.
//   press   the least a finger needs, measured from the screen's corner (0: a mouse)
export function topLeft({ unit = 1, width, height, safeX, safeY, safeRight = safeX, label, hint = 0, clock = null, compact = false, press = 0 }) {
  const available = (clock?.x ?? width - safeRight) - safeX - 2 * unit;
  compact = compact || (height <= width && label.wide > available);
  const labelW = compact ? label.small : label.wide;
  const belowClock = labelW > available && clock ? clock.h + 2 * unit : 0;
  const hintOffset = labelW ? labelW + 4 * unit : 0;
  const sameLine = hintOffset + hint <= (belowClock ? width - safeX - safeRight : available);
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

export function connectionStrip(link) {
  if (!link?.label) return [];
  if (link.label === 'STALLED') return [{ link, w: 12, gap: 6, crossed: true }];
  const c = link.bars >= 3 ? 0x3fb950 : link.bars >= 2 ? 0xffe066 : 0xff6b6b;
  return [{ link, w: 12, gap: 2 }, { readout: true, t: link.label.toLowerCase(), c, gap: 6 }];
}

// Fit the remaining space beside the prompt. Keep the two graphs as a pair
// when dropping their numbers, then shorten them before dropping other fields.
export function fitTopRight(line, clock, available, widthOf, unit = 1) {
  const fit = parts => {
    const wide = widthOf(parts);
    return wide * unit <= available ? { line: parts, wide } : null;
  };
  const wide = widthOf(line);
  if (wide * unit <= available) return { line, wide };
  // Other cockpits have no optional readouts and keep their existing fallback.
  if (!line.some(part => part.readout)) {
    if (!line[0]?.badge) return { line, wide };
    return fit([line[0], ...clock]) || { line: [line[0]], wide: line[0].w };
  }
  const graph = part => part.miniChart || part.link;
  const withoutNumbers = line.filter(part => !part.readout).map(part => graph(part) ? { ...part, gap: 4 } : part);
  const icons = fit(withoutNumbers);
  if (icons) return icons;
  const short = withoutNumbers.map(part => graph(part) ? { ...part, w: part.miniChart ? 8 : 6, gap: 3 } : part);
  const small = fit(short);
  if (small) return small;
  const badge = short.filter(part => part.badge);
  const meters = short.filter(graph);
  return fit([...badge, ...meters, ...clock]) || fit([...badge, ...clock]) ||
    fit([...badge, ...meters]) || (badge.length && fit(badge)) || fit(meters) || { line: [], wide: 0 };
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

// One line per request. A phone can show two simultaneous proxes or the
// single release worker. Waiting already includes off-board requests.
export const ASK_ICON_W = 10;
export function askRows(board, available, measure) {
  if (!board?.asks?.length || available <= 0) return [];
  const { asks, waiting = 0 } = board;
  const ink = { working: 0xffa9d8, reviewing: 0xffdb82, testing: 0xffa9d8, deploying: 0xffa9d8, ready: 0x69edac, live: 0x69edac, done: 0x69edac, failed: 0xff6868, stopped: 0xff997a, cancelled: 0xff997a };
  const active = board.active ?? asks.filter(t => ['working', 'retrying', 'reviewing', 'testing', 'deploying'].includes(t.status)).length;
  const count = active === 5 && board.active == null ? '5+' : String(active);
  const compact = available < 200;
  const rows = [];
  const visible = compact ? asks.slice(0, asks.some(a=>a.prox) ? 2 : 1) : asks;
  // Pick one set of columns for both slots, including when a six-letter
  // prox is working beside a three-letter one on a phone.
  const choices = new Map();
  if (compact) for (const ask of visible) {
    if (!ask.prox) continue;
    const {prox,id,status} = ask;
    const label = ask.project.toUpperCase() + ' ' + prox;
    const short = {working:'work', reviewing:'review', testing:'test', cancelled:'stop', queued:'wait'}[status] || status;
    choices.set(ask,[[label,id,status],[label,id,short],[label,'',status],[label,'',short],
      [prox,id,status],[prox,id,short],[prox,'',status],[prox,'',short],[prox,'','']]);
  }
  const fits = row => row.filter(Boolean).reduce((w,t)=>w+measure(t)+5,-5)<=available;
  const options = [...choices.values()];
  const layout = options[0]?.findIndex((_,i)=>options.every(forms=>fits(forms[i])));
  for (const ask of visible) {
    const parts = [];
    let wide = 0;
    const room = () => available - wide - (parts.length ? 5 : 0);
    const add = (t, c = 0xe1d5ff, donkey = null) => {
      const w = (donkey ? ASK_ICON_W : 0) + (t ? measure(t) : 0);
      if (w > room()) return;
      wide += (parts.length ? 5 : 0) + w;
      parts.push({ t, c, w, donkey });
    };
    const first = !rows.length;
    const color = ink[ask.status] || 0xd6b6ff;
    if (compact && ask.prox) {
      const forms = choices.get(ask), choice = forms[layout] || forms.find(fits);
      if (!choice) continue;
      const [name,id,phase] = choice;
      add(name,phase ? 0x67f1cd : color);
      if (id) add(id,0xffffff);
      if (phase) add(phase,color);
      if (first && waiting>asks.filter(a=>a.status==='queued').length) add('+' + waiting,0xd6b6ff);
      rows.push({wide,parts});
      continue;
    }
    if (first && (waiting || active || ['paused', 'approval'].includes(ask.status))) {
      const queued = ASK_MARK + ' ' + waiting;
      const named = measure(queued + ' queued') + 5 + ASK_ICON_W + measure(count + ' active') <= available - (ask.prox ? 100 : 0);
      if (measure(queued) + 5 + ASK_ICON_W + measure(count) > available) {
        add(waiting + '/' + count, 0xd6b6ff);
        if (parts.length) rows.push({ wide, parts });
        break;
      }
      add(named ? queued + ' queued' : queued, 0xd6b6ff);
      add(named ? count + ' active' : count, active ? 0xffa9d8 : 0xc1aecf, active ? 'busy' : 'idle');
    }
    const working = ask.status === 'working';
    const status = working || (first && waiting && ask.status === 'queued') ? '' : ask.status;
    const showDonkey = working && !first ? 'busy' : null;
    const statusWidth = showDonkey ? ASK_ICON_W : status ? measure(status) : 0;
    const showId = !compact || !ask.summary || !parts.length ||
      measure(ask.id) + statusWidth + 10 + measure(ask.summary.slice(0, 12)) <= room();
    if ((showId ? measure(ask.id) : 0) + (statusWidth ? 5 + statusWidth : 0) > room()) {
      if (status || showDonkey) add(status, color, showDonkey);
      if (parts.length) rows.push({ wide, parts });
      break;
    }
    if (ask.prox) {
      const label = ask.project.toUpperCase() + ' ' + ask.prox;
      if (measure(label) + statusWidth + 5 <= room()) add(label,0x67f1cd);
      else if (measure(ask.prox) + statusWidth + 5 <= room()) add(ask.prox,0x67f1cd);
    }
    if (showId && measure(ask.id) + statusWidth + (statusWidth ? 5 : 0) <= room()) add(ask.id, 0xffffff);
    if (status || showDonkey) add(status, color, showDonkey);

    if (!compact) {
      if (ask.checks) add(ask.checks + ' passed', 0x69edac);
      if (ask.reason || ask.revision) add(ask.reason || ask.revision, color);
    }
    if (ask.summary) {
      const title = ask.summary;
      if (measure(title) <= room()) add(title);
      else {
        let end = title.length - 1;
        while (end > 0 && measure(title.slice(0, end) + '...') > room()) end--;
        const space = title.lastIndexOf(' ', end);
        if (end >= 3) add(title.slice(0, space >= end / 2 ? space : end) + '...');
      }
    }
    if (!compact) {
      if (ask.tokens != null) add(ask.tokens.toLocaleString('en-US') + ' tok', 0x67f1cd);
      if (ask.usd != null) add('$' + ask.usd.toFixed(ask.usd < .01 ? 4 : 2), 0x94efac);
    }
    rows.push({ wide, parts });
  }
  return rows;
}
