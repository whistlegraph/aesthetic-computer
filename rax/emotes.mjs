// 🙋 Emotes: a body says something with its arms, for everyone in the room to see (2026-12-10, @jeffrey: "they need to wave and emote … so we need an emote system").
// The room keeps which one and from which tick to which on the body itself (match.mjs `emote`), so it goes out with the body in every snapshot; each page poses the arms from that
// (view.mjs), and no frame of the motion is ever sent. Asked for in chat as /wave, /cheer, /point or /clap (server.mjs), or by a film's actor (film/actor.mjs).

export const EMOTES = {
  wave: { seconds: 2.4, arms: 1 }, // (1: the right arm alone; 2: both)
  cheer: { seconds: 2.2, arms: 2 },
  point: { seconds: 2.0, arms: 1 }, // (along where its eyes look)
  clap: { seconds: 2.0, arms: 2 },
  tap: { seconds: 1.3, arms: 1 }, // (a tap on the shoulder of someone stood just ahead, a little to the left: twice)
};
export const EMOTE_MOST = 6; // (seconds: the longest an emote is held)

// The emote a chat line asks for, or null: "/wave", "/cheer", "/point", "/clap", "/tap".
export const emoteOf = (text) => { const m = /^\/([a-z]+)$/.exec(String(text || '').trim().toLowerCase()); return m && Object.hasOwn(EMOTES, m[1]) ? m[1] : null; };

const smooth = (t) => (t <= 0 ? 0 : t >= 1 ? 1 : t * t * (3 - 2 * t));

// How much an emote holds the arms `t` seconds in, of `seconds`: brought up over a fifth of a second, let go over a quarter.
export const emoteWeight = (t, seconds) => (t < 0 || t > seconds ? 0 : Math.min(smooth(t / 0.2), smooth((seconds - t) / 0.25)));

// Where an arm's hand goes and its elbow points, `t` seconds into `name`, from its shoulder, or null when this arm is not in it. In the body's own frame,
// as [ahead, out, up]: `out` away from the body on that arm's side (`side` 1 the right arm, -1 the left), metres for the hand, a direction for the elbow.
// `look` is where the eyes look, in the same frame (a unit vector). Every hand stays inside the arm's reach (0.58 m), so the elbow never locks straight.
export function emoteArm(name, side, t, look = [1, 0, 0]) {
  const e = Object.hasOwn(EMOTES, name) ? EMOTES[name] : null;
  if (!e || (e.arms === 1 && side !== 1)) return null;
  const T = Math.PI * 2 * t;
  if (name === 'wave') { const beat = Math.sin(T * 2); return { hand: [0.06, 0.22 + 0.1 * beat, 0.4], pole: [-0.2, 1, -0.8] }; } // (the hand high and out, swung from the elbow twice a second)
  if (name === 'cheer') { const pump = 0.5 + 0.5 * Math.sin(T * 2.4 - Math.PI / 2 + (side === 1 ? 0 : 0.6)); return { hand: [0.08, 0.14, 0.38 + 0.12 * pump], pole: [-0.3, 1, 0] }; } // (both up, pumping a little out of step)
  if (name === 'point') return { hand: [look[0] * 0.55, look[1] * 0.55 + 0.04, look[2] * 0.55], pole: [-0.5, 0.6, -0.4] }; // (straight out along the gaze, the elbow back and down)
  // (2026-12-11, @jeffrey: "tapping on shoulder"): the hand out at shoulder height to where the shoulder of someone stood about 0.35 m ahead and 0.15 m to the left is, and
  // twice in on it and down a little, at 0.5 and 0.8 s: the right reach from just behind them, as a body seen through its own eyes is set back from them (view.mjs).
  if (name === 'tap') { const k = Math.exp(-(((t - 0.5) / 0.055) ** 2)) + Math.exp(-(((t - 0.8) / 0.055) ** 2)); return { hand: [0.47 + 0.04 * k, -0.15, 0.08 - 0.03 * k], pole: [-0.1, 0.5, -0.85] }; }
  if (name === 'clap') { const open = Math.abs(Math.sin(Math.PI * 2.4 * t)); return { hand: [0.32, -0.25 + 0.12 * open, -0.12], pole: [-0.2, 1, -0.6] }; } // (the hands meet before the chest, a little over twice a second)
  return null;
}

// Face poses use the same room clock as the arms. The short hit and pickup
// reactions are timed from receipt, like the portrait's camera shake.
export function mouthPose(p, now, reaction, tick, speech) {
  if (p.episodeRole) return p.mouth || 0;
  if (p.alive === false) return 'flat';
  if (now - reaction?.hurtAt < 600) return 'wince';
  if (speech) return speech;
  const emote = p.emote;
  if (emote && tick >= emote.at && tick < emote.until) {
    if (emote.name === 'cheer') return 'cheer';
    if (emote.name === 'wave' || emote.name === 'clap') return 'grin';
  }
  if (now - reaction?.grinAt < 1200) return 'grin';
  if (p.onGround === false && !p.swimming && !p.bike && (p.vy > 3 || p.vy < -6)) return 'gasp';
  if (p.health < 35) return 'frown';
  return 'smile';
}

// One opening per short word, with another beat for longer words.
export function speechMouth(word, seconds) {
  if (!word || !(seconds >= word.s && seconds < word.e)) return null;
  const duration = word.e - word.s;
  const beats = Math.max(1, Math.round(duration / .21));
  const phase = ((seconds - word.s) / duration * beats) % 1;
  return phase < .16 || phase > .84 ? 'flat' : phase < .33 || phase > .67 ? 'talk' : 'gasp';
}
