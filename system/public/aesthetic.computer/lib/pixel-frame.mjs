// Density is expressed in CSS pixels. Choose the grid in device pixels first,
// then convert the finished rectangle back to CSS for the browser.
export function stepPixelDensity(current, direction, dpr) {
  const pixels = Math.max(1, Math.round(current * dpr));
  const step = Math.max(1, Math.round(0.5 * dpr));
  return Math.max(0.5, Math.min(32, (pixels + direction * step) / dpr));
}

export function projectPixelFrame(viewWidth, viewHeight, dpr, density, gap, fixedWidth, fixedHeight, extraRows = 0) {
  const margin = Math.round(gap * dpr * dpr);
  const availableWidth = Math.max(1, Math.round(viewWidth * dpr) - margin);
  const availableHeight = Math.max(1, Math.round(viewHeight * dpr) - margin);
  let width = fixedWidth, height = fixedHeight, step;
  if (width && height) {
    const fit = Math.min(availableWidth / width, availableHeight / height);
    // Oversized fixed artwork fits by sampling equal groups of source pixels.
    step = fit >= 1 ? Math.floor(fit) : 1 / Math.ceil(1 / fit);
  } else {
    const requested = Number.isFinite(density) && density > 0 ? density : 1;
    step = Math.max(1, Math.round(requested * dpr));
    width = Math.max(1, Math.floor(availableWidth / step));
    height = Math.max(1, Math.floor(availableHeight / step) - extraRows);
  }
  return {
    width, height, subdivisions: step / dpr,
    projectedWidth: width * step / dpr,
    projectedHeight: height * step / dpr,
  };
}
