// Store a free-pointer drag in world coordinates before the chase camera moves.
// Walking and drawing still go through the normal player input on each tick.
const spacing = 0.2;
const capacity = 384;

export class ChalkTrail {
  constructor() {
    this.clear();
  }
  clear() {
    this.points = [];
    this.last = null;
    this.progress = null;
  }
  add(point) {
    if (!point) {
      this.last = null;
      return;
    }
    if (!this.last) {
      if (this.points.length < capacity) {
        this.points.push({ ...point, start: true });
        this.last = point;
      }
      return;
    }
    const from = this.last;
    const dx = point.x - from.x,
      dz = point.z - from.z,
      length = Math.hypot(dx, dz);
    if (length < 0.09) return;
    const count = Math.ceil(length / spacing);
    for (let i = 1; i <= count && this.points.length < capacity; i++) {
      this.last = {
        x: from.x + (dx * i) / count,
        z: from.z + (dz * i) / count,
      };
      this.points.push(this.last);
    }
  }
  step(body, heading, now, contact) {
    const next = this.points[0];
    if (!next) return null;
    if (next.start) {
      delete next.start;
      return { fwd: 0, right: 0, mark: null };
    }
    const dx = next.x - body.x,
      dz = next.z - body.z,
      distance = Math.hypot(dx, dz);
    const mark = distance <= 1.35 ? contact(next) : null;
    if (mark) {
      this.points.shift();
      this.progress = null;
    } else if (
      !this.progress ||
      Math.hypot(body.x - this.progress.x, body.z - this.progress.z) > 0.12
    ) {
      this.progress = { x: body.x, z: body.z, at: now };
    } else if (now - this.progress.at > 950) {
      this.clear();
      return null;
    }
    const speed = Math.min(1, Math.max(0, (distance - 0.35) * 1.45));
    const angle = (heading * Math.PI) / 180,
      scale = distance ? speed / distance : 0;
    return {
      fwd: (dx * Math.sin(angle) + dz * Math.cos(angle)) * scale,
      right: (-dx * Math.cos(angle) + dz * Math.sin(angle)) * scale,
      mark,
    };
  }
}
