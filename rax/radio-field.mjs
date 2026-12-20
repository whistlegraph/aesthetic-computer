// Surface displacement in metres around the cabinet cone. Transforming both
// the source and the visible surface into eye coordinates preserves distance.
export const RADIO_RADIUS = 5.5;
// The bass advances 18 cycles for every 25 carrier cycles.
export const radioClock = seconds => seconds % (25 * 2 * Math.PI / 6);

// Keep steady long-distance play quiet. The meter still shows the raw link,
// and the speaker's bass drives its own field independently of interference.
function interference(value, floor) {
  const t = Math.max(0, Math.min(1, (value - floor) / (1 - floor)));
  return .45 * t * t * (3 - 2 * t);
}

export function radioFeedback(link) {
  if (!link) return null;
  // (A hitched frame stamps its snapshots late: up to 27 ms of that is not the link.)
  const delay = interference(link.delay, .3), uneven = interference(link.uneven, .3);
  return delay || uneven ? { delay, uneven } : null;
}

export function projectRadio(camera, radio) {
  const wide = camera.card ? camera.stretch || 1 : 1;
  const radioProject = [(camera.shiftX || 0) / (camera.sx * wide), (camera.shiftY || 0) / (camera.sy * wide),
    radio?.pressure || 0, radio?.clock || 0];
  const at = radio?.origin;
  if (!at || Math.max(radio.delay || 0, radio.uneven || 0, Math.abs(radio.pressure || 0)) < .01) return { radioSource: null, radioProject };
  const x = at.x - camera.eye.x, y = at.y - camera.eye.y, z = at.z - camera.eye.z;
  const along = axis => x*axis[0] + y*axis[1] + z*axis[2];
  return { radioSource:[along(camera.right), along(camera.up), along(camera.forward), RADIO_RADIUS], radioProject };
}

export function radioFalloff(distance, radius = RADIO_RADIUS) {
  const t = Math.min(1, Math.max(0, distance / radius));
  return (1-t)*(1-t)*(1+2*t);
}

// Signed radial travel of the visible surface. The clock and distance share
// the same units on every eye, including pictures recorded for the wrist.
export function radioTravel(distance, storm, pressure, clock, uneven, innerRadius = 0) {
  const phase = distance * 5.8 - clock * 6;
  const fade = innerRadius > 0 ? 1 - radioFalloff(distance - innerRadius, .5) : 1;
  return fade * radioFalloff(distance) * (.115 * storm * (.85 * Math.sin(phase) + .15 * uneven * Math.sin(phase * 2)) + .078 * pressure * Math.cos(phase * .72));
}
