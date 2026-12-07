// dates page, 2026.12.07
// aesthetic.computer/dates: pick a kind of meeting, then a time, then book.
// The address carries the kind: /dates~hi (or /dates/hi). Times show in the
// viewer's own zone; /api/dates speaks UTC.

const API = "/api/dates";
const FIRST_DAYS = 6; // days shown before "Later dates"
const CLOSED = "Booking is closed right now. Write to mail@aesthetic.computer.";

const $ = (id) => document.getElementById(id);
const el = (tag, props = {}, ...kids) => {
  const node = Object.assign(document.createElement(tag), props);
  node.append(...kids);
  return node;
};
const zone = Intl.DateTimeFormat().resolvedOptions().timeZone;
const dayFormat = new Intl.DateTimeFormat(undefined, { weekday: "long", month: "long", day: "numeric" });
const timeFormat = new Intl.DateTimeFormat(undefined, { hour: "numeric", minute: "2-digit" });
const keyFormat = new Intl.DateTimeFormat("en-CA", { year: "numeric", month: "2-digit", day: "2-digit" });

let types = [];
let type = null; // the kind of meeting being booked
let pick = null; // the chosen start (ISO)
let asked = 0; // counts requests for times, so a late reply for another type is dropped

const say = (text = "") => { $("status").textContent = text; };
const show = (id) => {
  for (const part of ["types", "times", "details", "done"]) $(part).hidden = part !== id;
};

async function api(path = "", init) {
  const res = await fetch(API + path, init);
  const body = await res.json().catch(() => ({}));
  if (!res.ok) throw Object.assign(new Error(body.error || CLOSED), { status: res.status });
  return body;
}

function when(start, minutes) {
  const a = new Date(start);
  const b = new Date(a.getTime() + minutes * 60000);
  return `${dayFormat.format(a)}, ${timeFormat.format(a)} – ${timeFormat.format(b)}`;
}

function listTypes() {
  type = null;
  asked++;
  history.replaceState(null, "", "/dates");
  $("types").replaceChildren(...types.map((t) => {
    const button = el("button", { type: "button", className: "type" },
      el("b", { textContent: t.title }),
      el("span", { textContent: `${t.minutes} minutes · Google Meet` }));
    button.onclick = () => openType(t.slug);
    return button;
  }));
  show("types");
}

async function openType(slug) {
  type = types.find((t) => t.slug === slug);
  if (!type) return listTypes();
  history.replaceState(null, "", `/dates~${type.slug}`);
  document.title = `${type.title} · aesthetic.computer`;
  $("type-title").textContent = `${type.title} · ${type.minutes} minutes`;
  $("days").replaceChildren();
  $("more").hidden = true;
  $("zone").textContent = `Times are in ${zone.replace(/_/g, " ")}.`;
  show("times");
  say("Finding open times…");
  const ask = ++asked;
  let slots;
  try {
    ({ slots } = await api(`/${type.slug}`));
  } catch (err) {
    if (ask === asked) say(err.message);
    return;
  }
  if (ask !== asked || $("times").hidden) return;
  say();
  if (!slots.length) return say("No open times right now. Write to mail@aesthetic.computer.");

  const days = new Map();
  for (const start of slots) {
    const key = keyFormat.format(new Date(start));
    if (!days.has(key)) days.set(key, []);
    days.get(key).push(start);
  }
  const blocks = [...days.values()].map((starts) => {
    const buttons = starts.map((start) => {
      const button = el("button", { type: "button", className: "slot", textContent: timeFormat.format(new Date(start)) });
      button.onclick = () => choose(start);
      return button;
    });
    return el("div", { className: "day" },
      el("h3", { textContent: dayFormat.format(new Date(starts[0])) }),
      el("div", { className: "slots" }, ...buttons));
  });
  blocks.forEach((block, i) => { block.hidden = i >= FIRST_DAYS; });
  $("days").replaceChildren(...blocks);
  $("more").hidden = blocks.length <= FIRST_DAYS;
}

function choose(start) {
  pick = start;
  $("pick-title").textContent = type.title;
  $("pick-when").textContent = `${when(start, type.minutes)} (${zone.replace(/_/g, " ")})`;
  say();
  show("details");
  $("name").focus();
}

async function book(event) {
  event.preventDefault();
  const name = $("name").value.trim();
  const email = $("email").value.trim();
  if (!name) return say("Enter your name.");
  if (!/^\S+@\S+\.\S+$/.test(email)) return say("Enter a valid email address.");
  $("book").disabled = true;
  say("Booking…");
  try {
    const done = await api(`/${type.slug}`, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ start: pick, name, email, note: $("note").value, website: $("website").value }),
    });
    $("done-when").textContent = `${type.title}: ${when(done.start, type.minutes)} (${zone.replace(/_/g, " ")})`;
    $("done-note").textContent = done.dry
      ? "Dry run: nothing was booked."
      : `A Google Calendar invite with the Meet link is on its way to ${email}.`;
    $("meet").hidden = !done.meet;
    if (done.meet) $("meet").href = done.meet;
    say();
    show("done");
  } catch (err) {
    say(err.message);
    if (err.status === 409) {
      await openType(type.slug);
      say(err.message);
    }
  } finally {
    $("book").disabled = false;
  }
}

$("details").addEventListener("submit", book);
$("back").onclick = () => { say(); show("times"); };
$("more").onclick = () => {
  for (const day of $("days").children) day.hidden = false;
  $("more").hidden = true;
};
$("other").onclick = () => { say(); listTypes(); };

try {
  ({ types } = await api());
  const slug = /^\/dates(?:~|%7E|\/)([a-z0-9-]+)/i.exec(location.pathname)?.[1]?.toLowerCase();
  $("other").hidden = types.length < 2;
  if (slug && types.some((t) => t.slug === slug)) await openType(slug);
  else listTypes();
} catch (err) {
  say(err.message);
}
