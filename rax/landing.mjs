// Landing speeds are Rax game units. The contact is produced by shared movement
// and consumed only by the room that owns the player's health.
export function landingDamage({ mph, up }) {
  if (!Number.isFinite(mph) || !Number.isFinite(up) || up >= 0.5) return 0;
  const neck = Math.max(0, Math.min(1, -up));
  const threshold = 28 - 10 * neck + 15 * Math.max(0, up);
  return Math.min(100, Math.max(0, Math.round((mph - threshold) * (3.8 + 2.2 * neck))));
}
