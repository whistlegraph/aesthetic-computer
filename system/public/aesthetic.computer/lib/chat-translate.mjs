// chat-translate, 2026.12.21
// Chat in the reader's language, one tap from the original.
//
// The messages on screen are sent by id to /api/chat-translate, which answers
// with each one's language and, when that is not the reader's, a translation
// (kept on the server, so a message is translated once per language). A
// foreign message gets a chip naming the language a tap will show. A room can
// pass `auto` source languages — laklok passes ["da"] — whose messages show
// translated from the start; the chip flips any message either way.

// Must match LANGS in system/backend/chat-translate.mjs.
const LANGS = ["en", "da", "sv", "nb", "de", "fr", "es", "it", "pt", "nl", "pl", "fi", "is", "uk", "ja", "ko", "zh"];
const BATCH = 24; // the server's MAX_IDS
const RETRY_MS = 60_000; // after a failed or unanswered ask
const LOOK_MS = 400; // how often the screen is looked over for new messages

export function readerLang(nav = globalThis.navigator) {
  const base = String(nav?.language || "en").toLowerCase().split("-")[0];
  const lang = base === "no" || base === "nn" ? "nb" : base;
  return LANGS.includes(lang) ? lang : "en";
}

const ID = /^[0-9a-f]{24}$/i;
const wordy = (text) => /\p{L}{2}/u.test(text || "");
const askable = (m) => ID.test(m?.id || "") && !m.deleted && m.from !== "log" && m.from !== "aa" && wordy(m.text);

export function createTranslator({ to = readerLang(), auto = [], fetch = globalThis.fetch, onChange, now = Date.now } = {}) {
  const known = new Map(); // id → { source, lang, text } — `text` "" when not foreign
  const flipped = new Set(); // ids the reader tapped away from the room's default
  const asked = new Map(); // `${id}\u0001${text}` → when; an edit is a new key
  let busy = false;
  let lookedAt = -Infinity;

  // What we know about the words this message has now (an edit forgets it).
  const entry = (m) => {
    const k = known.get(m.id);
    return k && k.source === m.text ? k : null;
  };
  const shows = (m) => {
    const k = entry(m);
    return !!k?.text && auto.includes(k.lang) !== flipped.has(m.id);
  };

  async function ask(batch) {
    busy = true;
    try {
      const ids = batch.map((m) => m.id).join(",");
      const res = await fetch(`/api/chat-translate?ids=${ids}&to=${to}`);
      if (!res.ok) throw new Error(`chat-translate ${res.status}`);
      const { messages = {} } = await res.json();
      let changed = false;
      for (const m of batch) {
        const r = messages[m.id];
        if (!r) continue; // asked again after RETRY_MS
        known.set(m.id, { source: m.text, lang: r.lang, text: r.text || "" });
        if (r.text) changed = true;
      }
      if (changed) onChange?.();
    } catch (err) {
      console.warn("🌐 Translate:", err.message);
    } finally {
      busy = false;
    }
  }

  return {
    to,
    // The words to draw for a message.
    text: (m) => (shows(m) ? entry(m).text : m.text),
    // `{ label, translated }`, or null when there is nothing to flip. The label
    // is the language a tap would show.
    chip(m) {
      const k = entry(m);
      if (!k?.text) return null;
      const translated = shows(m);
      return { label: (translated ? k.lang : to).toUpperCase(), translated };
    },
    flip(m) {
      if (flipped.has(m.id)) flipped.delete(m.id);
      else flipped.add(m.id);
      onChange?.();
    },
    // Called every frame with the room's messages and which are on screen;
    // asks about the ones it does not know yet, one batch at a time.
    want(messages, onScreen = () => true) {
      const t = now();
      if (busy || !messages?.length || t - lookedAt < LOOK_MS) return;
      lookedAt = t;
      const batch = [];
      for (let i = messages.length - 1; i >= 0 && batch.length < BATCH; i--) {
        const m = messages[i];
        if (!onScreen(m) || !askable(m) || entry(m)) continue;
        const key = `${m.id}\u0001${m.text}`;
        if (t - (asked.get(key) ?? -Infinity) < RETRY_MS) continue;
        asked.set(key, t);
        batch.push(m);
      }
      if (batch.length) ask(batch);
    },
  };
}
