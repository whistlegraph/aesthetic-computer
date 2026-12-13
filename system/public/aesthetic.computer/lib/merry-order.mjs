// Entries keep their own duration. The endpoints stay pinned, including at the loop seam.
export function shuffledMerry(entries, random = Math.random) {
  if (entries.length < 2 || entries[0].piece === entries.at(-1).piece) return null;
  const first = entries[0], last = entries.at(-1), pool = entries.slice(1, -1);
  const counts = new Map();
  for (const {piece} of pool) counts.set(piece, (counts.get(piece) || 0) + 1);
  const out = [first];
  while (pool.length) {
    const options = [];
    for (let i = 0; i < pool.length; i++) {
      const name = pool[i].piece;
      if (name === out.at(-1).piece || (pool.length === 1 && name === last.piece)) continue;
      // The rest must fit between the two fixed neighbours without touching an equal name.
      let fits = true;
      for (const [other, total] of counts) {
        const n = total - Number(other === name);
        if (2 * n > pool.length - Number(other === name) - Number(other === last.piece)) { fits = false; break; }
      }
      if (fits) options.push(i);
    }
    if (!options.length) return null;
    const different = options.filter(i => pool[i].piece !== entries[out.length].piece);
    const choices = different.length ? different : options;
    const [entry] = pool.splice(choices[Math.floor(random() * choices.length)], 1);
    counts.set(entry.piece, counts.get(entry.piece) - 1);
    out.push(entry);
  }
  return [...out, last];
}

export function merryPrefix(tour) {
  const seconds = tour.pipeline[0]?.duration;
  const uniform = tour.loop && (Number.isInteger(seconds) || seconds < 1)
    && tour.pipeline.every(p => p.duration === seconds);
  let prefix = uniform ? "mo" + String(seconds).replace(/^0/, "") : tour.loop ? "merryo" : "merry";
  if (tour.naturalTiming) prefix = "mo";
  if (tour.shuffle) prefix += "*";
  if (tour.bpm) prefix += ":bpm" + tour.bpm;
  if (tour.fadeDuration > 0) prefix += ":fade" + String(tour.fadeDuration).replace(/^0/, "");
  return {prefix, uniform};
}

// Move each interior word toward its new slot, left to right. Entries may share a name.
export function merryHudLine(tour, width, step, glyphWidth = 6) {
  const {prefix, uniform} = merryPrefix(tour);
  const order = tour.previousOrder && step < tour.pipeline.length ? tour.previousOrder.slice() : tour.pipeline;
  if (order !== tour.pipeline) {
    for (let i = 1; i <= step && i < order.length - 1; i++) {
      const from = order.indexOf(tour.pipeline[i], i);
      if (from > i) order.splice(i, 0, order.splice(from, 1)[0]);
    }
  }
  const active = tour.displayPiece ? tour.pipeline.find(e => e.piece === tour.displayPiece) : tour.pipeline[tour.currentIndex];
  const slash = "\\";
  const styled = prefix.replace(/:bpm[\d.]+/, word => slash + (tour.tempoHover ? "yellow" : "cyan") + slash + word + slash + "pink" + slash);
  let rich = slash+"pink"+slash+styled, plain = prefix, used = prefix.length;
  for (const entry of order) {
    const showDuration = tour.naturalTiming ? entry.explicitDuration : !uniform;
    const duration = showDuration ? entry.duration + "-" : "";
    const label = entry.label || entry.piece;
    const word = duration + label;
    const separator = used + word.length + 1 > Math.max(12, Math.floor((width - 8)/glyphWidth)) ? "\n" : " ";
    if (separator === "\n") used = 0;
    plain += separator + word;
    rich += separator + (duration ? slash+"cyan"+slash+duration : "")
      + slash+(entry === active ? "yellow" : "lightgray")+slash+label;
    used += word.length + 1;
  }
  return {rich, plain};
}
