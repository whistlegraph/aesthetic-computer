// p5-flow, 26.12.09
// p5.js on AC: sixteen hundred particles drift along a Perlin noise field and
// leave fading trails. The pointer stirs the field into a swirl around it;
// a click or a tap reseeds it in new colours. No text: the top-left corner
// is AC's label.

const COUNT = 1600;
const SCALE = 0.0025; // how wide the noise field's curls are
const STIR = 140; // the pointer's reach, in pixels
let particles = [];
let hueBase = 0;
let stirredAt = -1e9; // the frame the pointer last moved; it stirs for a second and a half after

function setup() {
  createCanvas(windowWidth, windowHeight);
  colorMode(HSB, 360, 100, 100, 1);
  reseed();
}

function reseed() {
  noiseSeed(floor(random(1e6)));
  hueBase = random(360);
  background(hueBase, 40, 8);
  particles = [];
  for (let i = 0; i < COUNT; i++) particles.push(spawn({}));
}

// A particle starts anywhere, lives a few seconds, and takes a hue near the
// field's own.
function spawn(p) {
  p.x = random(width);
  p.y = random(height);
  p.life = random(60, 240);
  p.h = (hueBase + random(-40, 40) + 360) % 360;
  return p;
}

function draw() {
  // A thin veil each frame instead of a clear, so the trails fade slowly.
  noStroke();
  fill(hueBase, 40, 8, 0.06);
  rect(0, 0, width, height);

  const t = frameCount * 0.002;
  const stirring = frameCount - stirredAt < 90;
  strokeWeight(1.4);
  for (const p of particles) {
    let a = noise(p.x * SCALE, p.y * SCALE, t) * TWO_PI * 2;
    if (stirring) {
      // Near the pointer, the way bends toward going round it.
      const dx = p.x - mouseX, dy = p.y - mouseY;
      const near = 1 - sqrt(dx * dx + dy * dy) / STIR;
      if (near > 0) a = lerpAngle(a, atan2(dy, dx) + HALF_PI, near);
    }
    const nx = p.x + cos(a) * 1.6, ny = p.y + sin(a) * 1.6;
    stroke(p.h, 70, 95, 0.55);
    line(p.x, p.y, nx, ny);
    p.x = nx;
    p.y = ny;
    if (--p.life <= 0 || nx < 0 || nx > width || ny < 0 || ny > height) spawn(p);
  }
}

// The shorter way from one angle to another, a fraction t of it.
function lerpAngle(a, b, t) {
  const d = ((b - a + PI) % TWO_PI + TWO_PI) % TWO_PI - PI;
  return a + d * t;
}

function mouseMoved() {
  stirredAt = frameCount;
}

function mouseDragged() {
  stirredAt = frameCount;
}

function mousePressed() {
  reseed();
}

function windowResized() {
  resizeCanvas(windowWidth, windowHeight);
  background(hueBase, 40, 8);
}
