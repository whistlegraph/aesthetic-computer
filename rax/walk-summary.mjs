// 👣 Walk summary
// The walk log folded by week: who came, who walked, who came back, and
// whether anyone was moving in a room while someone else was. Counts and
// public handles only. Only the reader imports this, never the game server.
const WEEK = 7 * 86400000;
const minutes = ms => Math.round(ms / 6000) / 10;
const day = t => new Date(t).toISOString().slice(0, 10);

// Milliseconds during which `ok(who is here)` held, over [from, to, who] spans.
function held(spans, ok) {
  const edges = [];
  for (const [from, to, who] of spans) edges.push([from, 1, who], [to, -1, who]);
  edges.sort((a, b) => a[0] - b[0] || b[1] - a[1]); // arrivals first, so an empty span never sticks
  const here = new Map();
  let ms = 0, last = 0;
  for (const [t, d, who] of edges) {
    if (ok(here)) ms += t - last;
    const n = (here.get(who) || 0) + d;
    if (n > 0) here.set(who, n); else here.delete(who);
    last = t;
  }
  return ms;
}

// `visits` are readWalks rows, each with `spans`: the [from, to] stretches its
// body moved. A person is a handle or a guest's browser profile. A walker went
// further than `far` units across the whole window. `house` handles are the
// people who run the place; they are counted apart and never as company.
export function walkSummary(visits, { since, until, house = [], far = 100 } = {}) {
  const home = new Set(house.map(h => '@' + h.replace(/^@/, '').toLowerCase()));
  const count = Math.max(1, Math.ceil((until - since) / WEEK));
  const week = t => Math.min(count - 1, Math.max(0, Math.floor((until - t) / WEEK)));
  const people = new Map();
  for (const v of visits) {
    if (!v.who) continue;
    const key = v.guest ? v.who : v.who.toLowerCase();
    let p = people.get(key);
    if (!p) people.set(key, (p = { key, who: v.who, guest: v.guest, house: home.has(key), distance: 0,
      days: new Set(), weeks: new Map() }));
    const k = week(v.start);
    const w = p.weeks.get(k) || p.weeks.set(k, { spans: [] }).get(k);
    p.days.add(day(v.start));
    p.distance += v.distance;
    if (v.surface === 'ff1') p.screen = true; // an art computer on a wall, not a visitor
    if ('country' in v) w.seen = true; // its page was visible and focused at least once
    if (v.seated) w.seated = true;
    if (v.distance > 0) w.moved = true;
    for (const [from, to] of v.spans || []) w.spans.push([from, to, key, v.room]);
  }
  const walker = p => !p.house && !p.screen && p.distance > far;
  const moving = spans => held(spans, here => here.size > 0);

  const weeks = [];
  for (let k = 0; k < count; k++) {
    const row = { from: new Date(Math.max(since, until - (k + 1) * WEEK)).toISOString(),
      to: new Date(until - k * WEEK).toISOString(),
      handles: { came: 0, walking: 0, minutes: 0 },
      guests: { profiles: 0, seen: 0, seated: 0, moved: 0, walking: 0, minutes: 0 },
      screens: 0, together: { minutes: 0, withHouse: 0 } };
    if (home.size) row.house = { minutes: 0 };
    const rooms = new Map();
    for (const p of people.values()) {
      const w = p.weeks.get(k);
      if (!w) continue;
      const ms = moving(w.spans);
      if (p.house) { row.house.minutes += ms; }
      else if (p.screen) { row.screens++; continue; }
      else {
        const side = p.guest ? row.guests : row.handles;
        if (p.guest) {
          side.profiles++;
          for (const step of ['seen', 'seated', 'moved']) if (w[step]) side[step]++;
        } else side.came++;
        if (walker(p)) { side.walking++; side.minutes += ms; }
      }
      if (p.house || walker(p)) for (const span of w.spans)
        (rooms.get(span[3]) || rooms.set(span[3], []).get(span[3])).push(span);
    }
    for (const spans of rooms.values()) {
      row.together.minutes += held(spans, here => [...here.keys()].filter(who => !home.has(who)).length > 1);
      row.together.withHouse += held(spans, here => {
        const guests = [...here.keys()].filter(who => !home.has(who)).length;
        return guests > 0 && guests < here.size;
      });
    }
    for (const part of [row.handles, row.guests, row.together, row.house]) if (part)
      for (const name of ['minutes', 'withHouse']) if (name in part) part[name] = minutes(part[name]);
    weeks.push(row);
  }

  const walkers = [...people.values()].filter(walker);
  const time = new Map(walkers.map(p => [p, [...p.weeks.values()].reduce((ms, w) => ms + moving(w.spans), 0)]));
  const ranked = walkers.filter(p => !p.guest).sort((a, b) => time.get(b) - time.get(a));
  const all = ranked.reduce((ms, p) => ms + time.get(p), 0);
  // Did the length of a first day say who came back? Leave out anyone too new to have had the chance.
  const firstDay = [['under 10', 0, 10], ['10 to 30', 10, 30], ['30 or more', 30, Infinity]]
    .map(([name, from, to]) => ({ minutes: name, walkers: 0, cameBack: 0, from, to }));
  for (const p of ranked) {
    const first = [...p.days].sort()[0];
    if (first > day(until - 3 * 86400000)) continue;
    let ms = 0;
    for (const w of p.weeks.values()) ms += moving(w.spans.filter(span => day(span[0]) === first));
    const bucket = firstDay.find(b => ms / 60000 >= b.from && ms / 60000 < b.to);
    bucket.walkers++;
    if (p.days.size > 1) bucket.cameBack++;
  }
  return {
    since: new Date(since).toISOString(), until: new Date(until).toISOString(), far, house: [...home],
    weeks,
    walkers: {
      handles: ranked.length,
      guests: walkers.length - ranked.length,
      handlesOnTwoDays: ranked.filter(p => p.days.size > 1).length,
      handlesOnFourDays: ranked.filter(p => p.days.size > 3).length,
      guestsOnTwoDays: walkers.filter(p => p.guest && p.days.size > 1).length,
      medianHandleMinutes: ranked.length ? minutes(time.get(ranked[ranked.length >> 1])) : null,
      topFiveShare: all ? Math.round(ranked.slice(0, 5).reduce((ms, p) => ms + time.get(p), 0) / all * 100) / 100 : null,
      top: ranked.slice(0, 10).map(p => ({ who: p.who, minutes: minutes(time.get(p)), days: p.days.size })),
    },
    firstDay: firstDay.map(({ minutes, walkers, cameBack }) => ({ minutes, walkers, cameBack })),
    note: 'Weeks count back from `until`, newest first; a visit belongs to the week it began. Minutes are time a body moved, so an open tab standing still adds none. together.minutes is time two or more walkers moved in one room at once; withHouse is time a walker moved in a room with a house handle. Guests are browser profiles: `seen` had a visible, focused page, and a profile never seen may be a crawler, a background tab or a browser that asked not to be tracked. Screens are FF1 art computers. Days are UTC. A walker whose first day is the oldest kept may have come before the log begins.',
  };
}
