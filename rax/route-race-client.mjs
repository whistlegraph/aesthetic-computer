// The primary remains open for reliable events and its normal ordered copy.
// Only these regional endpoints may receive sequenced gameplay commands.
const encoder = new TextEncoder();
export const RACE_HOSTS = ['kc.rax.ac', 'nj.rax.ac', 'ams.rax.ac', 'mia.rax.ac'];

export function routeRace(
  primary,
  deliver,
  {
    connect = (host) => new WebSocket(`wss://${host}/rax/race`),
    page = globalThis.document,
    limitStalledReplay = false,
  } = {},
) {
  let epoch,
    hosts = [],
    newest = -1;
  const routes = new Map(),
    ticks = new Map(),
    stats = new Map();
  // Each five-second wire report owns its totals. Leave pending copies in
  // ticks across reports so a comparison belongs to the second arrival.
  let relays;
  function resetReport() {
    relays = hosts.length && !page?.hidden ? Object.fromEntries(hosts.map(host => [host, {
      received: 0, sampled: 0, first: 0, paired: 0, beats: 0, leadMs: 0, maxLeadMs: 0,
    }])) : undefined;
  }
  function compare(host, lead) {
    const row = relays[host];
    row.paired++;
    if (lead <= 0) return;
    row.beats++;
    row.leadMs += lead;
    row.maxLeadMs = Math.max(row.maxLeadMs, lead);
  }
  function stop() {
    for (const r of routes.values()) {
      clearTimeout(r.retry);
      r.ws?.close();
    }
    routes.clear();
  }
  function open(host, failures = 0) {
    if (primary.readyState !== 1 || page?.hidden) return;
    const r = {
      slow: 0, sent: 0, ready: false, sampling: false,
      probing: false, resumeFrom: 0, catchUpThrough: 0, nextExtra: 0,
    };
    routes.set(host, r);
    const current = () => routes.get(host) === r && primary.readyState === 1;
    function retry() {
      if (!current()) return;
      r.ready = false;
      r.retry = setTimeout(() => open(host, failures + 1), Math.min(60000, 4000 * 2 ** failures));
    }
    try {
      r.ws = connect(host);
    } catch {
      retry();
      return;
    }
    r.ws.onclose = retry;
    r.ws.onmessage = ({ data }) => {
      if (!current() || typeof data !== 'string') return;
      const at = performance.now(); // Same point as the primary, before parsing.
      let m;
      try {
        m = JSON.parse(data);
      } catch {
        return;
      }
      if (!r.ready) {
        if (typeof m?.id === 'string' && m.id.length === 36 && !r.claimed) {
          r.claimed = true;
          primary.send(JSON.stringify({ type: 'race-bind', host, id: m.id, epoch }));
        } else if (m?.ready === true && r.claimed) {
          r.ready = true;
          failures = 0;
        }
        return;
      }
      if (
        m?.type === 'snapshot' &&
        Number.isSafeInteger(m.tick) &&
        Array.isArray(m.players) &&
        Array.isArray(m.acks)
      )
        deliver(m, host, epoch, at);
    };
  }
  function visibility() {
    stop();
    ticks.clear();
    resetReport();
    for (const host of hosts) open(host);
  }
  page?.addEventListener('visibilitychange', visibility);
  return {
    start(offered, nextEpoch) {
      hosts = RACE_HOSTS.filter((h) => Array.isArray(offered) && offered.includes(h));
      epoch = nextEpoch;
      newest = -1;
      stats.clear();
      visibility();
    },
    takeRelays() {
      const report = relays;
      if (report) resetReport();
      return report;
    },
    // Each path has its own cursor. A first send after sampling starts
    // with the oldest pending command, even if the primary already sent it.
    flush(currentEpoch, room, pending, compact, timing) {
      if (!routes.size || !pending.length || currentEpoch !== epoch || primary.readyState !== 1) return;
      const now = performance.now();
      const threshold = Math.max(6, Math.min(30, Math.ceil((timing?.rtt || 0) * 0.06) + 4));
      const stalled = timing?.lastSnapshot != null && now - timing.lastSnapshot >= 75;
      for (const r of routes.values()) {
        if (!r.ready || r.ws.readyState !== 1 || r.ws.bufferedAmount > 4096) continue;
        // Don't wait half a second for the next sample after a stall.
        if (r.sampling && stalled) {
          r.sampling = false;
          r.slow = 0;
          r.ws.send('race');
        }
        // A one-way stall may leave snapshots arriving with a frozen ack.
        if (r.sampling && pending.length < threshold) continue;
        const first = pending[0].seq;
        // If snapshots and acknowledgements both stop on an embedded FF1,
        // probe with the oldest input. Rewinding every 250 ms can keep the
        // relay sending the same prefix while new commands wait behind it.
        const advanced = first !== r.first;
        // A gap partway through recovery can fill the server's 32-command
        // reorder window. Shorten the wait only after an ack has advanced
        // since the restart and snapshots are still arriving.
        const repairing = r.catchUpThrough && first > r.resumeFrom && !stalled;
        const retry = !advanced && now - r.since > (repairing ? 125 : 250);
        const resume = r.probing && (advanced || !stalled);
        const probe = limitStalledReplay && retry && stalled && r.sent >= first;
        if (resume) {
          r.resumeFrom = first;
          r.catchUpThrough = Math.max(r.catchUpThrough, r.sent);
        }
        if (first > r.catchUpThrough) r.catchUpThrough = 0;
        if (advanced || retry || resume) {
          if (resume || (retry && !probe && r.sent >= r.catchUpThrough)) r.sent = first - 1;
          r.first = first;
          r.since = now;
          r.probing = probe;
        }
        // After feedback returns, refill any gaps from the oldest pending
        // command. Limit catch-up to one extra batch every 34 ms.
        for (let pass = 0; pass < 2; pass++) {
          if (pass && (r.sent >= r.catchUpThrough || now < r.nextExtra || r.ws.bufferedAmount > 4096)) break;
          const at = probe ? 0 : Math.max(0, r.sent + 1 - first);
          if (at >= pending.length) break;
          const commands = pending.slice(at, at + (probe ? 1 : 12)).map(compact);
          let text;
          while (commands.length) {
            text = JSON.stringify({ type: 'input', epoch, in: room, commands });
            if (text.length <= 1200 || encoder.encode(text).length <= 3500) break;
            commands.pop();
          }
          if (!commands.length) break;
          r.ws.send(text);
          if (probe) break;
          if (pass) r.nextExtra = now + 34;
          r.sent = commands.at(-1).seq;
        }
      }
    },
    // Pair copies by authoritative tick on this browser's monotonic clock.
    // Measure a winner's lead only when its ordered counterpart arrives.
    heard(source, tick, at) {
      if (!relays || page?.hidden) return;
      const relay = source !== 'ws' && source !== 'udp';
      if (relay && !hosts.includes(source)) return;
      let s = stats.get(source);
      if (!s) stats.set(source, (s = { received: 0, wins: 0, paired: 0, leadMs: 0, maxLeadMs: 0 }));
      s.received++;
      // A newer UDP tick can overtake both copies. Compare them even if
      // neither advanced the picture. Only the first copy per path counts.
      let first = ticks.get(tick);
      if (!first) {
        if (tick > newest) {
          newest = tick;
          s.wins++;
          first = { at, source };
          if (relay) relays[source].first++;
        } else {
          if (source === 'udp' || tick <= newest - 240) return;
          first = {};
        }
        ticks.set(tick, first);
        if (ticks.size > 240) ticks.delete(ticks.keys().next().value);
      }
      if (source === 'ws') {
        if (first.ws !== undefined) return;
        first.ws = at;
        for (const host of hosts) if (first[host] !== undefined) compare(host, at - first[host]);
      } else if (relay) {
        if (first[source] !== undefined) return;
        first[source] = at;
        relays[source].received++;
        if (routes.get(source)?.sampling) relays[source].sampled++;
        if (first.ws !== undefined) compare(source, first.ws - at);
      }
      if (first.at === undefined) return;
      const lag = at - first.at;
      if (source === 'ws' && first.source !== 'ws') {
        const winner = stats.get(first.source);
        winner.paired++;
        winner.leadMs += lag;
        winner.maxLeadMs = Math.max(winner.maxLeadMs, lag);
      }
      const r = routes.get(source);
      if (!r?.ready || r.ws.readyState !== 1) return;
      // A consistently distant path can cost megabits per second. Keep it
      // warm at 2 Hz. One competitive sample returns it to full rate.
      r.slow = lag > 30 ? r.slow + 1 : 0;
      const sample = r.sampling ? lag > 10 : r.slow >= 60;
      if (sample !== r.sampling) {
        r.sampling = sample;
        r.ws.send(sample ? 'sample' : 'race');
      }
    },
    status() {
      return Object.fromEntries(
        [...stats].map(([host, s]) => [
          host,
          {
            received: s.received,
            wins: s.wins,
            paired: s.paired,
            meanLeadMs: s.paired ? s.leadMs / s.paired : null,
            maxLeadMs: s.maxLeadMs,
            ...(routes.has(host) && { ready: routes.get(host).ready, sampling: routes.get(host).sampling }),
          },
        ]),
      );
    },
    close() {
      page?.removeEventListener('visibilitychange', visibility);
      relays = undefined;
      stop();
    },
  };
}
