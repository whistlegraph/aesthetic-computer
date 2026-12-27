// Shared movement checks whether the body can rebound. Only the room
// applies the damage to the player's health.
// 🧊 On the empty ice a long fall counts on the feet too (2026-12-26, @jeffrey:
// "if we fall onto the ice from really far up can we gib / take damage?").
// `ICE_FALL.free` is just over the speed of a flip off the top of the maypole.
// By `ICE_FALL.gib`, about 30 metres, it is the end, and the body bursts.
export const ICE_FALL = Object.freeze({ free: 65, gib: 90 });
export function landingDamage({ mph, up, ice }) {
  if (!Number.isFinite(mph) || !Number.isFinite(up)) return 0;
  const fall = ice ? Math.min(100, Math.max(0, Math.round((mph - ICE_FALL.free) / (ICE_FALL.gib - ICE_FALL.free) * 100))) : 0;
  if (up >= 0.5) return fall;
  const neck = Math.max(0, Math.min(1, -up));
  const threshold = 28 - 10 * neck + 15 * Math.max(0, up);
  return Math.max(fall, Math.min(100, Math.max(0, Math.round((mph - threshold) * (3.8 + 2.2 * neck)))));
}
