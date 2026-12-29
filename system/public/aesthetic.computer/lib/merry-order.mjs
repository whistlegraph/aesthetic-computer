// A duration wraps a complete address, including any split or clock options.
export function merrySlot(token) {
  const prefix = /^(\d+(?:\.\d+)?|\.\d+)-(.+)$/.exec(token);
  const suffix = /^(.+):(\d+(?:\.\d+)?|\.\d+)$/.exec(token);
  if (prefix && Number(prefix[1]) > 0) return {piece:prefix[2], duration:Number(prefix[1])};
  if (suffix && Number(suffix[2]) > 0) return {piece:suffix[1], duration:Number(suffix[2])};
  return {piece:token};
}

// A judged slot may say where a win and a loss lead: `piece=win,lose`.
export function merryOutcome(token) {
  const at = token.lastIndexOf("=");
  if (at < 1) return {token};
  const [win, lose] = token.slice(at + 1).split(",");
  return {token: token.slice(0, at), win: win || undefined, lose: lose || undefined};
}

// A target is a slot counted from 1, a piece in the run, `again` or `end`.
// With none, or one the run does not hold, the next slot follows.
export function merryTarget(pipeline, index, target) {
  if (!target || target === "next") return index + 1;
  if (target === "again") return index;
  if (target === "end") return Infinity;
  if (/^\d+$/.test(target)) return Math.min(pipeline.length, Math.max(1, Number(target))) - 1;
  const at = pipeline.findIndex(entry => (entry.label || entry.piece).split(/[~:]/, 1)[0] === target);
  return at < 0 ? index + 1 : at;
}

// Presentation options belong to the lane's command and travel with its URL.
export const merryFrameParam = /^(?:border\d+|inset\d+|color(?:[a-z]+|[0-9a-f]{6}))$/i;

export function merryFrame(token) {
  const frame = {border:0, inset:0, color:"white", params:[]};
  for (const part of token.split(":").slice(1)) {
    if (!merryFrameParam.test(part)) continue;
    frame.params.push(part);
    if (/^color/i.test(part)) {
      const color = part.slice(5);
      frame.color = /^[0-9a-f]{6}$/i.test(color) ? "#" + color : color;
    } else if (/^border/i.test(part)) frame.border = Number(part.slice(6));
    else frame.inset = Number(part.slice(5));
  }
  return frame;
}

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
  if (tour.judged) prefix += ":wins";
  if (tour.tune) prefix += ":tune" + (tour.tune === true || tour.tune === "meadow" ? "" : "-" + tour.tune);
  if (tour.bpm) prefix += ":bpm" + (tour.displayBpm ?? tour.bpm) + (tour.splitChannel ? "  " : "");
  for (const param of tour.frameParams || []) prefix += ":" + param;
  if (tour.fadeDuration > 0) prefix += ":fade" + String(tour.fadeDuration).replace(/^0/, "");
  return {prefix, uniform};
}

// A name with a color to each letter, for the corner label. The colors march
// a letter along with every step of `beat`.
export function marching(name, colors, beat = 0) {
  const n = colors.length;
  return [...name].map((letter, i) => "\\" + colors[(((i - beat) % n) + n) % n] + "\\" + letter).join("");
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
  // 🏁 A judged run is a game: its label is the run's timeline. A slot won
  // is a green plus and one lost a red minus; what is to come is a dot, and
  // a tally a star. The piece now playing is spelled out, in the colors it
  // asks for (`tour.hud`: they march a letter a beat) until it is won or lost.
  if (tour.judged && active) {
    const hud = tour.hud?.index === tour.currentIndex ? tour.hud : {};
    const slots = tour.pipeline.map((entry, i) => {
      const name = (entry.label || entry.piece).split(":")[0], mark = tour.marks?.[i];
      const color = mark === "win" ? "lime" : mark === "lose" ? "red" : "gray";
      if (entry === active) return {plain: name, rich: mark === "win" || mark === "lose" ? slash+color+slash+name : marching(name, hud.colors || ["yellow"], hud.beat)};
      if (mark) return {plain: mark === "win" ? "+" : mark === "lose" ? "-" : ".", rich: slash+color+slash+(mark === "win" ? "+" : mark === "lose" ? "-" : ".")};
      return name === "tally" ? {plain: "*", rich: slash+"yellow"+slash+"*"} : {plain: ".", rich: slash+"white"+slash+"."};
    });
    // Spaced out where the screen has the room, and shoulder to shoulder where it does not.
    const roomy = slots.reduce((sum, slot) => sum + slot.plain.length + 1, 0) * glyphWidth <= width - 12, gap = roomy ? " " : "";
    return {rich: slots.map(slot => slot.rich).join(gap), plain: slots.map(slot => slot.plain).join(gap)};
  }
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


// A pane rejoins at its next piece boundary on the conductor's beat grid.
export function nextMerryJoin(pipeline, baseTempo, transport, after) {
  const beat = transport.beat + (after - transport.at) * transport.bpm / 60000;
  const lengths = pipeline.map(entry => entry.duration * baseTempo / 60);
  const cycle = lengths.reduce((sum, value) => sum + value, 0);
  let boundary = Math.max(0, Math.floor(beat / cycle)) * cycle;
  let index = 0;
  while (boundary < beat) {
    boundary += lengths[index];
    index = (index + 1) % lengths.length;
  }
  return {index, beat:boundary, bpm:transport.bpm, at:transport.at + (boundary - transport.beat) * 60000 / transport.bpm};
}
