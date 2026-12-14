// lp · lp-hello, 26.11.29
// A first libprocessing sketch: Processing's Rust core, drawn through WebGPU.

function setup() {
  // The aesel.app preview also runs this file in p5 without WebGPU.
  if (typeof createCanvas === "function") createCanvas(windowWidth, windowHeight);
  noStroke();
}

function draw() {
  background(16, 16, 40);

  const t = frameCount * 0.03;
  const r = min(width, height) * 0.3;
  for (let i = 0; i < 12; i++) {
    const a = t + (i / 12) * TWO_PI;
    fill(255, 120 + i * 10, 40 + i * 16, 220);
    circle(width / 2 + cos(a) * r, height / 2 + sin(a * 2) * r * 0.5, 24 + i * 3);
  }

  if (mouseIsPressed) {
    fill(80, 220, 120);
    circle(mouseX, mouseY, 40);
  }
}
