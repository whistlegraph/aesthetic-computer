// Keep ownership separate from the person currently in the shot. The camera
// can only observe active public bodies reported by the existing guest lens.
export function installDirector() {
  let current = -1,
    since = 0,
    next = 0;
  const lastShot = new Map();
  let activity = new Map();
  let challenger = -1,
    challengedAt = 0;
  globalThis.liveSubjectSeat = (members, snapshot, eligible, now) => {
    const station = globalThis.station;
    // Re-score at 5 Hz. Drop a missing or idle subject immediately.
    if (
      now < next &&
      current >= 0 &&
      members.some((m) => m.seat === current && eligible(m))
    )
      return current;
    next = now + 200;
    // A pause between adjacent strokes isn't a cue to cut away.
    const active = new Map();
    for (const m of members) {
      if (!eligible(m)) continue;
      const i = m.seat,
        p = snapshot.players[i];
      const state = activity.get(i) ?? { paintUntil: 0, moveUntil: 0 };
      const painting = snapshot.items?.some(
        (it) => it.holder === i && (it.sprayTip || it.chalkTip),
      );
      const speed = Math.hypot(p.vx || 0, p.vz || 0, p.vy || 0);
      if (painting) state.paintUntil = now + 700;
      if (speed > 0.65 || p.glide || p.leapt) state.moveUntil = now + 350;
      state.tier = now < state.paintUntil ? 2 : now < state.moveUntil ? 1 : 0;
      state.motion = Math.min(3, speed / 2.5) + (p.glide || p.leapt ? 1 : 0);
      active.set(i, state);
    }
    activity = active;
    // Rotation and host close-ups only break ties within the busiest tier.
    const tier = Math.max(0, ...Array.from(active.values(), (a) => a.tier));
    station.busy = tier > 0;
    station.activeSeats = [];
    const held = now - since;
    let best = -1,
      high = -Infinity,
      incumbent = -Infinity;
    for (const [i, state] of active) {
      if (state.tier !== tier) continue;
      station.activeSeats.push(i);
      const guest = i !== station.host;
      let score =
        state.motion + (guest ? 1.5 : now < station.speakingUntil ? 12 : 0);
      if (i === current) {
        score -= Math.max(0, held / 1000 - (guest ? 9 : 5)) * 0.8;
        incumbent = score;
      } else {
        score += Math.min(2.5, (now - (lastShot.get(i) ?? 0)) / 10000);
      }
      if (score > high) {
        best = i;
        high = score;
      }
    }
    if (challenger !== best) {
      challenger = best;
      challengedAt = now;
    }
    if (active.has(current) && current !== best) {
      if (incumbent === -Infinity) {
        // Let a sustained action interrupt the normal minimum shot length.
        if (held < 4500 && now - challengedAt < 300) return current;
      } else if (
        !(best === station.host && now < station.speakingUntil) &&
        (held < 4500 || high < incumbent + 1)
      )
        return current;
    }
    if (current !== best) {
      if (current >= 0) lastShot.set(current, now);
      current = best;
      since = now;
    }
    return current;
  };
}

// A TikTok-only LIVE follows its host and waits for them. A studio show,
// or a TikTok-only one started with RAX_TV_UNATTENDED=1, films whoever is
// skating and tours the empty bowl.
export const hostRequired = ({studio = false, unattended = false} = {}) => !studio && !unattended;

// A warm handoff or ongoing show can film a vacant, connected bowl.
// A fresh LIVE still requires the host, and every frame requires a watch seat.
export function stageReady(s, requireHost = false) {
  return (
    s.room === "origin" &&
    s.open &&
    s.seat === -1 &&
    s.watchOnly &&
    (!requireHost || s.host >= 0) &&
    Number.isInteger(s.subject) &&
    s.subject >= -1 &&
    s.ghostOf === s.subject &&
    s.age < 3000
  );
}

// Three output pixels per game pixel. Crop the last row of 1281 to 1280.
export const liveViewport = { width: 240, height: 427 };
export const liveScale = "scale=720:1281:flags=neighbor,crop=720:1280:0:0,setsar=1";
export const coarseScale = "scale=720:1280:flags=neighbor,setsar=1";

export function broadcastProfile(density) {
  switch (density) {
    case "auto":
    case "1080":
      return { viewport: { width: 1080, height: 1920 }, filter: "setsar=1", speechUnit: 9 };
    case "720":
      return { viewport: { width: 720, height: 1280 }, filter: "setsar=1", speechUnit: 6 };
    case "540":
      return {
        viewport: { width: 540, height: 960 },
        filter: "scale=720:1280:flags=lanczos,setsar=1",
        speechUnit: 4,
      };
    case "180":
      return { viewport: { width: 180, height: 320 }, filter: coarseScale, speechUnit: 2 };
    default:
      return { viewport: liveViewport, filter: liveScale, speechUnit: 2 };
  }
}

// Leave room for encoding, audio and the chat viewer. A 60 Hz display
// cannot give a 60 fps camera extra frames, even on an idle machine.
export function canUseFullHD({ rate, fps, canvas, picture, longestGapMs }) {
  return picture && canvas?.w === 1080 && canvas?.h === 1920 &&
    rate >= (fps === 60 ? 57 : 50) && longestGapMs <= 60;
}

// Rax normally chooses a larger pixel for a phone. Only this private camera
// tab should draw one game pixel per captured pixel, including after reloads.
export function nativeCameraPixels() {
  if (window !== window.top || location.origin !== "https://rax.ac") return;
  sessionStorage.setItem("ac-density", "1");
}
