// Derive per-run metrics from a runtime-profile.mjs capture. Each entry,
// browser, mode and revision stays separate when combining samples.
import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";

// V8's offsets are UTF-16 code units. A child range takes precedence over
// its parent, including a called closure inside an otherwise cold scope.
export function covered(functions) {
  const ranges = functions
    .flatMap((f) => f.ranges)
    .sort((a, b) => a.startOffset - b.startOffset || b.endOffset - a.endOffset);
  const stack = [];
  let cursor = 0,
    used = 0;
  function advance(to) {
    if (stack.at(-1)?.count) used += to - cursor;
    cursor = to;
  }
  for (const range of ranges) {
    while (stack.length && stack.at(-1).endOffset <= range.startOffset) {
      advance(stack.at(-1).endOffset);
      stack.pop();
    }
    advance(range.startOffset);
    stack.push(range);
  }
  while (stack.length) {
    advance(stack.at(-1).endOffset);
    stack.pop();
  }
  return { used, length: cursor };
}

export function median(values) {
  const v = values.filter(Number.isFinite).sort((a, b) => a - b);
  return v.length ? +((v[(v.length - 1) >> 1] + v[v.length >> 1]) / 2).toFixed(3) : null;
}

const sum = (values, pick) => values.reduce((s, v) => s + pick(v), 0);

export function timing(d) {
  const { rows, main, rax } = d,
    f = rax?.frames;
  const wire = (filter = () => true) => sum(rows.filter(filter), (r) => r.wire);
  const raxCode = (r) => r.url.startsWith("aesthetic.computer/rax/") && r.js;
  const early = (r) =>
    r.url.startsWith(d.local ? "127.0.0.1/" : "rax.ac/") && r.js && r.end <= d.boot?.module;
  const before = (r) => r.end <= d.ready;
  const worker = (r) => r.url.includes("/disk.worker.");
  const bowl = (r) => r.url.includes("/bowl-paint/");
  return {
    ready: d.ready,
    ttfb: d.ttfb,
    dcl: d.dcl,
    fcp: d.fcp,
    draw: d.draw,
    mod: d.boot?.module,
    view: d.boot?.view,
    connect: d.boot?.connect,
    wire: wire(),
    js: wire((r) => r.js),
    jsNet: rows.filter((r) => r.js && r.wire > 0).length,
    requests: rows.filter((r) => r.wire > 0).length,
    frame: wire((r) => r.thread === "frame"),
    worker: wire(worker),
    workerTransfers: rows.filter((r) => worker(r) && r.wire > 1024).length,
    guestRax: wire(raxCode),
    gm: wire((r) => r.from?.endsWith("/gm.mjs") && !r.js),
    paint: wire(bowl),
    gameEarly: wire(early),
    countEarly: rows.filter(early).length,
    before: wire(before),
    jsBefore: wire((r) => before(r) && r.js),
    beforeRax: wire((r) => before(r) && raxCode(r)),
    sockets: d.sockets.inBytes,
    task: main.TaskDuration,
    script: main.ScriptDuration,
    heap: main.JSHeapUsedSize,
    long: d.long.length,
    block: sum(d.long, (t) => Math.max(t[1] - 50, 0)),
    maxLong: Math.max(0, ...d.long.map((t) => t[1])),
    rafMax: d.rafMax,
    raf95: d.rafP95,
    fps: f?.fps,
    frame95: f?.gap.p95,
    frameMax: f?.gap.max,
    slow: f?.slow,
    work50: f?.work.p50,
    work95: f?.work.p95,
    render50: f?.render.p50,
    render95: f?.render.p95,
    level: f?.qualityLevel,
    failed: rows.filter((r) => r.failed).length,
    errors: d.errors.length,
    mime: d.guests?.find((g) => g.kind === "other")?.start,
    raxStart: d.guests?.find((g) => g.kind === "rax")?.start,
  };
}

function cpu(profiles) {
  const active = sum(profiles, (p) => p.samples - p.idle);
  const hits = Object.groupBy(
    profiles.flatMap((p) => p.hot),
    (h) => JSON.stringify([h.file, h.fn, h.line]),
  );
  return {
    active,
    total: sum(profiles, (p) => p.samples),
    hot: Object.values(hits)
      .map((group) => {
        const samples = sum(group, (h) => h.samples);
        return {
          ...group[0],
          samples,
          share: active ? +((samples * 100) / active).toFixed(2) : 0,
        };
      })
      .sort((a, b) => b.samples - a.samples)
      .slice(0, 20),
  };
}

export function summarize(all) {
  const groups = Object.groupBy(all, (d) =>
    JSON.stringify([
      d.mode,
      d.name,
      d.state,
      !!d.local,
      d.rax?.backend,
      d.build,
      d.revision?.slice(0, 10) ?? d.version,
      d.browser,
      d.viewport,
      d.seconds,
      d.args,
    ]),
  );
  return Object.values(groups).map((ds) => {
    const { name, state, mode, revision, version, browser, viewport, seconds, args } = ds[0];
    const result = {
      name,
      state,
      mode,
      local: !!ds[0].local,
      backend: ds[0].rax?.backend,
      build: ds[0].build,
      revision: revision ?? version,
      browser,
      viewport,
      seconds,
      args,
      n: ds.length,
    };
    const valid = ds.filter(
      (d) => d.visible && d.focus && Number.isFinite(d.ready) && !d.errors.length,
    );
    result.excluded = ds.length - valid.length;
    if (mode === "timing") {
      const samples = valid.map(timing);
      result.medians = Object.fromEntries(
        Object.keys(samples[0] || {}).map((k) => [k, median(samples.map((s) => s[k]))]),
      );
      result.samples = samples;
    } else {
      const targets = valid.flatMap((d) =>
        d.profiles.filter((p) => !p.closed).map((p, i) => ({ ...p, slot: i })),
      );
      result.profiles = Object.values(
        Object.groupBy(targets, (t) => JSON.stringify([t.name, t.slot])),
      ).map((ps) => {
        const { slot, name } = ps[0];
        if (mode === "cpu")
          return {
            name,
            slot,
            ...cpu(ps),
            startup: cpu(ps.flatMap((p) => (p.startup ? [p.startup] : []))),
          };
        const files = Object.groupBy(
          ps.flatMap((p) => p.files),
          (p) => p.file,
        );
        return {
          name,
          slot,
          coverage: Object.values(files)
            .map((group) => {
              const length = sum(group, (g) => g.length),
                used = sum(group, (g) => g.used);
              return {
                file: group[0].file,
                scripts: group.length,
                length,
                used,
                percent: +((100 * used) / length).toFixed(2),
              };
            })
            .sort((a, b) => b.length - a.length),
        };
      });
    }
    return result;
  });
}

if (import.meta.main) {
  const dirs = process.argv.slice(2);
  if (!dirs.length) throw Error("Expected one or more runtime profile directories");
  const all = dirs.flatMap((dir) =>
    readdirSync(dir)
      .sort()
      .filter((file) => /^(timing|cpu|coverage)-\d+-\w+-(cold|return)\.json$/.test(file))
      .map((file) => JSON.parse(readFileSync(join(dir, file), "utf8"))),
  );
  if (!all.length) throw Error("No runtime samples found");
  console.log(JSON.stringify(summarize(all), null, 2));
}
