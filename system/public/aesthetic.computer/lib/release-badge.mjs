// Pixel positions for the same little release badge on the prompt and in Rax.
export const deploySteps = ["preparing", "copying", "installing", "restarting", "verifying"];

function ageOf(date, now) {
  const minutes = Math.floor((now - Date.parse(date)) / 60000);
  if (!Number.isFinite(minutes)) return "";
  if (minutes < 1) return "just now";
  if (minutes < 60) return minutes + "m ago";
  if (minutes < 1440) return Math.floor(minutes / 60) + "h ago";
  return Math.floor(minutes / 1440) + "d ago";
}

const colors = {
  age: [0x83dae0, 0x21606c],
  author: [0xffa6da, 0x843764],
  subject: [0xffeac2, 0x493b30],
};

export function createReleaseBadge() {
  const pause = 1800, msPerPixel = 75;
  let previousHash, scrolling = false, glyphs = [], length = 0, started = 0;
  return function paint(hash, commit, width, time, advance, draw, dark = true) {
    if (commit?.hash !== hash) commit = null;
    const changed = hash !== previousHash || Boolean(commit) !== scrolling;
    const lap = pause + length * msPerPixel;
    if (changed || (scrolling && time - started >= lap)) {
      // Refresh the age and message at the hash. Changing their widths while
      // scrolling moves all the following letters under the reader's eye.
      started = changed ? time : time - ((time - started) % lap);
      previousHash = hash;
      scrolling = Boolean(commit);
      glyphs = [];
      length = 0;
      const add = (run, role) => {
        for (const ch of run) {
          const w = advance(ch);
          glyphs.push({ ch, x: length, w, role });
          length += w;
        }
      };
      add(hash, "hash");
      if (commit) {
        const age = ageOf(commit.date, Date.now());
        const name = (commit.author || "").replace(/^https?:\/\//, "").replace(/^prompt\.ac\/(?=@)/, "");
        if (age) add("  " + age, "age");
        if (name) add(" " + (name === "Jeffrey Alan Scudder" ? "@jeffrey" : name), "author");
        if (commit.message) add(" " + commit.message.trim().slice(0, 180), "subject");
        length += 10;
      }
    }
    // Pause on the hash each lap. The next copy enters before the last leaves.
    const t = (time - started) % (pause + length * msPerPixel);
    const offset = commit ? Math.max(0, Math.floor((t - pause) / msPerPixel)) : 0;
    for (const start of offset ? [-offset, length - offset] : [0]) {
      for (const { ch, x, w, role } of glyphs) {
        const left = start + x;
        if (left >= width) break;
        if (left + w > 0 && ch !== " ") draw(ch, left, colors[role]?.[dark ? 0 : 1], x);
      }
    }
  };
}

// Draw in logical pixels so the prompt and the world HUD share the same badge.
// 🚀 Each stage has its own little mark at the left, a finished stage's segment
// flashes as the next begins, and the line says how long this deploy has run
// beside how long they usually take (`typical`, ms, from the deploy history).
export const stageColors = [0x9fe2e4, 0x83b7ff, 0xffc46b, 0xff6b6b, 0x75d3a9];
const clock = (ms) => { const s = Math.max(0, Math.round(ms / 1000)); return Math.floor(s / 60) + ":" + String(s % 60).padStart(2, "0"); };
function stageMark(phase, t, rect) {
  const color = stageColors[phase - 1] || 0xffdf9a;
  if (phase === 1) { // preparing: a breathing dot
    const r = 1 + Math.round(1.5 + 1.5 * Math.sin(t / 260));
    rect(6 - r, 6 - r, r * 2, r * 2, color);
  } else if (phase === 2) { // copying: packets streaming right
    for (let k = 0; k < 3; k++) rect(2 + ((Math.floor(t / 90) + k * 3) % 9), 4 + (k % 2) * 3, 2, 2, color);
  } else if (phase === 3) { // installing: blocks stacking up
    const n = Math.floor(t / 220) % 7;
    for (let k = 0; k < n; k++) rect(3 + (k % 2) * 4, 9 - Math.floor(k / 2) * 3 - 2, 3, 2, color);
  } else if (phase === 4) { // restarting: a ring that pulses red
    const on = Math.floor(t / 180) % 2 ? color : 0xffd0c0;
    rect(4, 2, 5, 1, on); rect(4, 10, 5, 1, on); rect(2, 4, 1, 5, on); rect(10, 4, 1, 5, on);
    rect(3, 3, 1, 1, on); rect(9, 3, 1, 1, on); rect(3, 9, 1, 1, on); rect(9, 9, 1, 1, on);
    rect(6, 1, 1, 4, 0xffffff);
  } else if (phase === 5) { // verifying: a check that draws itself
    const steps = [[2, 6], [3, 7], [4, 8], [5, 7], [6, 6], [7, 5], [8, 4], [9, 3], [10, 2]];
    const shown = 1 + (Math.floor(t / 70) % (steps.length + 6));
    for (const [x, y] of steps.slice(0, shown)) rect(x, y, 2, 2, color);
  }
}
export function createRolloutBadge() {
  let lastPhase = 0, start = 0, finished = -1, finishedAt = -Infinity;
  return function paint(state, width, time, advance, rect, glyph) {
    const phase = state?.phase || 0;
    if (phase !== lastPhase) {
      if (phase > lastPhase && lastPhase) { finished = lastPhase - 1; finishedAt = time; }
      start = time;
      lastPhase = phase;
    }
    if (!phase) return;
    const elapsed = Math.max(0, time - start);
    const current = state.label || deploySteps[phase - 1] || "updating";
    const running = state.startedAt ? clock(Date.now() - state.startedAt) : "";
    const typical = state.typical ? " / ~" + clock(state.typical) : "";
    const line = state.label ? [current, state.subject].filter(Boolean).join(" ")
      : current + "  " + running + typical + (state.subject ? "   " + state.subject.slice(0, 100) : "");
    const textLeft = 14, room = width - textLeft - 3;
    const length = [...line].reduce((sum, ch) => sum + advance(ch), 0);
    const offset = length <= room ? 0 : Math.floor(Math.max(0, elapsed % (1800 + (length + 8) * 75) - 1800) / 75);
    const rounded = (x, y, w, h, color) => {
      rect(x + 2, y, w - 4, h, color);
      rect(x + 1, y + 1, w - 2, h - 2, color);
      rect(x, y + 2, w, h - 4, color);
    };
    const accent = stageColors[phase - 1] || 0x53647f;
    rounded(0, 0, width, 15, phase === 4 && Math.floor(time / 180) % 2 ? 0x8a3b3b : 0x53647f);
    rounded(1, 1, width - 2, 13, 0x233046);
    rect(3, 1, width - 6, 1, 0x8292ad);
    const sheen = Math.floor(elapsed / 75) % (width - 8);
    rect(3 + sheen, 1, 3, 1, 0xc3e4eb);
    stageMark(phase, elapsed, rect);
    const segment = Math.floor((width - 7) / deploySteps.length);
    const flash = time - finishedAt < 450 && Math.floor((time - finishedAt) / 75) % 2 === 0;
    deploySteps.forEach((_, i) => {
      const x = 4 + i * segment;
      const done = i + 1 < phase, now = i + 1 === phase;
      rect(x, 12, segment - 1, 1, flash && i === finished ? 0xffffff : done ? stageColors[i] : now ? 0x46546f : 0x33405a);
      // The stage under way fills by how long it usually takes.
      if (now) {
        const usual = state.stageTypical?.[i];
        const fill = usual ? Math.min(segment - 1, Math.round((segment - 1) * elapsed / usual)) : (Math.floor(elapsed / 105) % (segment - 1)) + 1;
        rect(x, 12, fill, 1, accent);
      }
    });
    for (const repeat of length <= room ? [0] : [0, length + 8]) {
      let x = repeat - offset;
      for (const [i, ch] of [...line].entries()) {
        const w = advance(ch);
        if (x >= room) break;
        if (x >= 0 && x + w <= room && ch !== " ") glyph(ch, x + textLeft, 3,
          i < current.length ? accent : i < current.length + 2 + running.length ? 0xffffff : i < current.length + 2 + running.length + typical.length ? 0x9fe2e4 : 0xf3d6eb);
        x += w;
      }
    }
  };
}
