// Cross-section of the round rooftop. The flat court and coping meet the same
// conical bands used by the renderer, wheel contact and ray intersection.
const profile = [[0, 0]];
for (let i = 0; i <= 8; i++) {
  const a = i / 8 * 1.25;
  profile.push([(10.3 + 3.3 * Math.sin(a) / Math.sin(1.25)) / 14,
    2.1 / 14 * (1 - Math.cos(a)) / (1 - Math.cos(1.25))]);
}
profile.push([1, 2.1 / 14]);
export const bowlRings = half => profile.map(([r]) => r * half);
export function bowlHeight(x, z, half) {
  const r = Math.hypot(x, z) / half;
  if (r <= profile[1][0] || r > 1 + 1e-9) return 0;
  for (let i = 2; i < profile.length; i++) {
    const [b, high] = profile[i];
    if (r > b && i + 1 < profile.length) continue;
    const [a, low] = profile[i-1];
    return half * (low + (high-low) * (r-a) / (b-a));
  }
}

// Intersect each finite cone using its radial cross-section. Reject the
// extraneous, opposite branch introduced by squaring the cone equation.
export function bowlRay(o, d, max, half) {
  if (o.y > half * profile.at(-1)[1] && d.y >= 0) return null;
  if (o.y < -.001 && d.y <= 0) return null;
  const radialSpeed = d.x*d.x + d.z*d.z, along = o.x*d.x + o.z*d.z;
  const radius2 = o.x*o.x + o.z*o.z;
  let best = null;
  for (let i = 1; i < profile.length; i++) {
    const [a, low] = profile[i-1], [b, high] = profile[i];
    const slope = (high-low) / (b-a), y = o.y - half * (low - slope*a);
    const test = t => {
      if (!(t >= 0 && t <= (best?.t ?? max))) return;
      const x = o.x + t*d.x, z = o.z + t*d.z, r = Math.hypot(x,z);
      if (r < half*a - 1e-7 || r > half*b + 1e-7 || Math.abs(y + d.y*t - slope*r) > 1e-6) return;
      const length = Math.hypot(1, slope), k = r ? -slope / (r*length) : 0;
      const normal = { x:k*x, y:1/length, z:k*z };
      if (normal.x*d.x + normal.y*d.y + normal.z*d.z < 0) best = { t, normal };
    };
    if (!slope) { if (d.y < 0) test(-y / d.y); continue; }
    const s = slope*slope, A = d.y*d.y - s*radialSpeed, B = 2*(y*d.y - s*along), C = y*y - s*radius2;
    if (Math.abs(A) < 1e-12) { if (Math.abs(B) > 1e-12) test(-C/B); continue; }
    const discr = B*B - 4*A*C;
    if (discr < 0) continue;
    const root = Math.sqrt(discr);
    test((-B-root)/(2*A)); test((-B+root)/(2*A));
  }
  if (radialSpeed > 0) {
    const disc = along*along - radialSpeed*(radius2-half*half);
    if (disc >= 0) {
      const t = (-along-Math.sqrt(disc))/radialSpeed, y = o.y+t*d.y;
      if (t >= 0 && t <= (best?.t ?? max) && y >= 0 && y <= half*profile.at(-1)[1])
        best = {t, normal:{x:(o.x+t*d.x)/half, y:0, z:(o.z+t*d.z)/half}};
    }
  }
  return best;
}
