// One strand in the piece framebuffer. The two ends stay on the timeline
// while the point under the player's hand moves by up to one octave.
export function paintPitchString(ink, width, height, gripFraction, semitones) {
  if (width < 3 || height < 3) return;
  const right = width - 1, mid = Math.floor(height / 2);
  const pull = Math.round(Math.max(-1, Math.min(1, semitones / 12)) * mid * .88);
  if (!pull) {
    ink(255, 163, 207, 115).line(0, mid, right, mid);
    return;
  }
  const grip = Math.max(1, Math.min(right - 1, Math.round(gripFraction * right)));
  for (const edge of [0, right]) {
    let x = edge, y = mid;
    for (let i = 1; i <= 12; i++) {
      const t = i / 12;
      const nextX = Math.round(edge + (grip - edge) * t);
      const nextY = mid - Math.round(pull * t * (2 - t));
      ink(45, 19, 43, 155).line(x, y + 1, nextX, nextY + 1);
      ink(255, 163, 207, 240).line(x, y, nextX, nextY);
      x = nextX; y = nextY;
    }
  }
}
