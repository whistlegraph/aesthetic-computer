// 🥁 Frame Clock
// One requestAnimationFrame chain for a whole page. A prompt is three programs
// on one thread: the AC loop, the Rax world under the paper and the mime
// reel. Each asked the browser for its own frames and they raced inside every
// refresh (2026-12-20). Here they are called in one fixed order inside one
// display frame, and each one's time is kept.
//
// A member asks for each frame it wants, as it would ask the browser, so a
// page where nobody asks still costs nothing.

// Who goes first in a display frame. Any other name follows, in joining order.
const ORDER = ["ac", "rax", "mime-reel"];
const rank = (name) => (ORDER.indexOf(name) + 1 || ORDER.length + 1);

export function frameClock(win = window) {
  const members = [];
  const rules = new Map(); // name → { held, fps }: kept through a guest's reload.
  let pending = 0; // The one frame asked of the browser (0: none).
  let beats = 0;

  const rule = (name) => rules.get(name) || rules.set(name, { held: false, fps: 0 }).get(name);
  const waiting = (m) => m.asked && !m.rule.held;

  function request() {
    if (!pending && members.some(waiting)) pending = win.requestAnimationFrame(beat);
  }

  // Carry the fraction of a frame and never replay a missed one (as
  // rax/idle-sleep.mjs livePaperPacer does).
  function due(m, now) {
    const fps = m.rule.fps;
    if (!fps) return true;
    const step = 1000 / fps;
    if (now - m.next >= step) m.next = now;
    if (now + 0.5 < m.next) return false;
    m.next += step;
    return true;
  }

  function beat(now) {
    pending = 0;
    beats += 1;
    for (let i = 0; i < members.length; i += 1) {
      const m = members[i];
      if (!waiting(m) || !due(m, now)) continue;
      m.asked = false; // Before the call: a member asks for its next frame from inside it.
      const began = win.performance.now();
      try {
        m.call(now + m.shift);
      } catch (error) {
        win.reportError?.(error); // One member's crash is told, and the others still draw.
      }
      m.frames += 1;
      m.ms += win.performance.now() - began;
    }
    request();
  }

  // `guest`: the window of a member in a frame of its own. Its frames are
  // told in its own time (each window counts from its own start), and it
  // leaves when its page does.
  function join(name, call, { guest } = {}) {
    const m = { name, call, rule: rule(name), asked: false, next: 0, frames: 0, ms: 0,
      shift: guest ? win.performance.timeOrigin - guest.performance.timeOrigin : 0 };
    const at = members.findIndex((other) => rank(other.name) > rank(name));
    members.splice(at < 0 ? members.length : at, 0, m);
    const seat = {
      ask() { m.asked = true; request(); },
      drop() { m.asked = false; },
      leave() {
        const i = members.indexOf(m);
        if (i >= 0) members.splice(i, 1);
      },
    };
    guest?.addEventListener("pagehide", seat.leave);
    return seat;
  }

  return {
    join,
    // A held member is not called and its ask waits: a guest out of the
    // render tree, which the browser would have given no frames either.
    hold(name, on = true) {
      rule(name).held = !!on;
      request();
    },
    // At most `fps` calls a second for a name; 0 for every display frame.
    cap(name, fps = 0) { rule(name).fps = fps > 0 ? fps : 0; },
    // Calls and ms spent, by member, since each joined. Read twice for a rate.
    report: () => ({ beats, members: members.map(({ name, frames, ms, rule }) => ({ name, frames, ms, ...rule })) }),
  };
}

// The page's one clock. The top page makes it; a guest on the same origin
// finds it through `parent`. A guest alone, or under a page from somewhere
// else, keeps a clock of its own.
export function pageClock() {
  try {
    const host = window.parent !== window && window.parent?.acFrameClock;
    if (host) return { clock: host, guest: true };
  } catch {} // (a parent on another origin)
  return { clock: (window.acFrameClock ||= frameClock(window)), guest: false };
}
