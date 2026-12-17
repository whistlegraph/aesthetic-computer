// The X from the Rax mark, drawn on the same 16-pixel grid in a tab or a bookmark.
// Red and blue cross behind the green axis. Each has a dark edge one pixel below.
export const frames = 12;
export function drawIcon(rect, frame = 0, square = false) {
  const ink = '#141720';
  if (square) rect(0, 0, 16, 16, ink);
  else {
    rect(2, 0, 12, 16, ink);
    rect(1, 1, 14, 14, ink);
    rect(0, 2, 16, 12, ink);
  }
  const turn = Math.PI * frame / frames;
  function axis(angle, face, side) {
    const dx = Math.cos(turn + angle), dy = Math.sin(turn + angle);
    for (const shadow of [1, 0]) {
      for (let i = -6; i <= 6; i++) {
        const x = Math.round(7 + i * dx), y = Math.round(6.5 + i * dy);
        rect(x, y + shadow, 2, 2, shadow ? side : face);
      }
    }
  }
  axis(Math.PI / 3, '#ff4641', '#a02542');
  axis(-Math.PI / 3, '#507aff', '#293bb9');
  axis(0, '#39ed60', '#138350');
}

// Chrome shows a still frame for animated image files. Keep the public PNG
// intact and offer a second icon only while the visible tab is spinning.
export function animateIcon() {
  const motion = matchMedia('(prefers-reduced-motion: reduce)');
  const icon = document.createElement('link');
  icon.rel = 'icon';
  icon.type = 'image/png';
  icon.sizes = '32x32';
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = 32;
  const ctx = canvas.getContext('2d');
  if (!ctx) return;
  ctx.scale(2, 2);
  const cache = [];
  function render(frame) {
    drawIcon((x, y, w, h, color) => {
      ctx.fillStyle = color;
      ctx.fillRect(x, y, w, h);
    }, frame);
    return canvas.toDataURL();
  }
  let timer;
  function step(frame) {
    icon.href = cache[frame] ??= render(frame);
    if (!icon.isConnected) document.head.append(icon);
    timer = setTimeout(() => step((frame + 1) % frames), frame ? 110 : 2700);
  }
  function stop() {
    clearTimeout(timer);
    icon.remove();
  }
  function sync() {
    stop();
    if (!motion.matches && !document.hidden) timer = setTimeout(() => step(1), 1200);
  }
  motion.addEventListener('change', sync);
  document.addEventListener('visibilitychange', sync);
  window.addEventListener('pagehide', stop);
  window.addEventListener('pageshow', sync);
  sync();
}
