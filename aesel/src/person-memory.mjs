// person-memory.mjs — what Aesel keeps about the person, across sessions.
//
// A transcript is one session. This is the layer over them: the turns a
// person typed (and what Aesel answered), plus short notes the model writes
// about them, kept on this machine and searchable from any later session.
//
// Three rules shape it.
//
// Raw turns, not extracted episodes. An extractor decides early what mattered
// and is wrong often; the words as typed are small and stay searchable.
//
// Redacted, then encrypted, before the first write. Each person has one
// 32-byte memory key, made on their first device and kept in ~/.config/aesel.
// The data key, the id key and a check value are all derived from it. Every
// record is one line of AES-256-GCM; the same line is what memory-sync.mjs
// sends to Aesthetic Computer, which stores it and cannot read it. Nothing a
// person said is on disk in the clear, including the index: it is rebuilt in
// memory when the store opens. The key travels to a second device as words.
//
// Relevance first. Ranking is lexical (BM25 over stemmed words, with a small
// character-gram fallback for near-misses); recency only reorders results
// whose scores are nearly tied.
//
// The store is one append-only file, so remembering is one small write.
// Forgetting rewrites it whole, atomically.
import {
  appendFileSync, chmodSync, existsSync, mkdirSync, readFileSync, readdirSync,
  renameSync, rmSync, statSync, writeFileSync,
} from "node:fs";
import { createCipheriv, createDecipheriv, createHash, createHmac, hkdfSync, randomBytes, timingSafeEqual } from "node:crypto";
import { homedir } from "node:os";
import { join } from "node:path";
import { configDir, dataDir, transcriptsDir } from "./paths.mjs";

export const TURN_TEXT_MAX = 2000;   // characters kept of one turn
export const NOTE_TEXT_MAX = 400;    // a note is a sentence, not a document
export const TURNS_MAX = 6000;       // oldest turns leave first; notes never do
const TIE = 0.03;                    // scores within 3% count as tied
const ASSISTANT_WEIGHT = 0.7;        // the person's own words matter most
const NOTE_WEIGHT = 1.15;
const CONTEXT_WEIGHT = 0.35;         // a turn's neighbour counts, at a third
const CONTEXT_MAX = 300;
const LENGTH_NORM = 0.4;             // turns are short; do not reward brevity much
export const BLOB_MAX = 8192;        // characters of one sealed record, here and in the cloud
const RECORD_BYTES = 6000;           // JSON bytes that seal to under BLOB_MAX

// ── redaction ───────────────────────────────────────────────────────────────
// Order matters: specific secrets first, then the generic shapes.
const REDACTIONS = [
  [/-----BEGIN [A-Z ]*PRIVATE KEY-----[\s\S]*?-----END [A-Z ]*PRIVATE KEY-----/g, "[private key]"],
  [/\b(password|passwd|pwd|passphrase|passcode|pin)\s*[:=]\s*([^\s,;]+)/gi, (_m, k) => `${k}=[redacted]`],
  [/\b((?:my\s+)?(?:password|passphrase|passcode|pin)\s+(?:is|was))\s+([^\s,;]+)/gi, (_m, p) => `${p} [redacted]`],
  [/\b(api[_-]?key|secret|token|auth|authorization|access[_-]?key|client[_-]?secret)\s*[:=]\s*["']?([^\s"',;]{6,})["']?/gi, (_m, k) => `${k}=[redacted]`],
  [/\bBearer\s+[A-Za-z0-9._~+/=-]{12,}/g, "Bearer [redacted]"],
  [/\bsk-ant-[A-Za-z0-9_-]{20,}/g, "[key]"],
  [/\bsk-[A-Za-z0-9_-]{20,}/g, "[key]"],
  [/\bgh[pousr]_[A-Za-z0-9]{20,}\b/g, "[key]"],
  [/\bgithub_pat_[A-Za-z0-9_]{20,}\b/g, "[key]"],
  [/\bxox[abprs]-[A-Za-z0-9-]{10,}\b/g, "[key]"],
  [/\bAKIA[0-9A-Z]{16}\b/g, "[key]"],
  [/\beyJ[A-Za-z0-9_-]{10,}\.[A-Za-z0-9_-]{10,}\.[A-Za-z0-9_-]{10,}/g, "[token]"],
  [/\b([a-z][a-z0-9+.-]*:\/\/[^:\s/@]+):([^@\s]+)@/gi, (_m, user) => `${user}:[redacted]@`],
  [/\b[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(?:\.[A-Za-z0-9-]+)*\.[A-Za-z]{2,}\b/g, "[email]"],
  // Home folders name the person and the machine's layout.
  [/\/(?:Users|home)\/[^\s/"'`:,;)\]]+/g, "~"],
  [/\b[A-Za-z]:\\Users\\[^\s\\"'`:,;)\]]+/g, "~"],
  [/\b(?:(?:25[0-5]|2[0-4]\d|1?\d?\d)\.){3}(?:25[0-5]|2[0-4]\d|1?\d?\d)\b(?!\.\d)/g, "[ip]"],
  // Long opaque runs (hex digests, base64 keys) that nothing above named.
  [/\b[A-Fa-f0-9]{40,}\b/g, "[hex]"],
  [/(?<![A-Za-z0-9_-])(?=[A-Za-z0-9_-]*\d)(?=[A-Za-z0-9_-]*[A-Z])(?=[A-Za-z0-9_-]*[a-z])[A-Za-z0-9_-]{40,}={0,2}(?![A-Za-z0-9_-])/g, "[key]"],
];

export function redact(input) {
  let text = String(input ?? "");
  for (const [pattern, replacement] of REDACTIONS) text = text.replace(pattern, replacement);
  return text;
}

// ── words ───────────────────────────────────────────────────────────────────
const STOP = new Set(("a an and are as at be been but by can could did do does for from had has have he her him his how i if in into is it its " +
  "just me my no not of on or our she so some than that the their them then there these they this to too us was we were what when where which " +
  "who whom why will with would you your about after again all also am any because before being both each few more most other over same should " +
  "such until up very s t don im ive id ill thats whats lets").split(" "));

// Small, general groups: a question rarely uses the word the person did.
const GROUPS = [
  "color colour hue shade palette tint", "like love prefer favorite favourite enjoy want",
  "dislike hate avoid never dont stop", "name call title label", "make create build draw write generate",
  "change edit modify alter update adjust", "remove delete drop erase clear", "fast quick speed rapid", "slow lag delay late",
  "big large huge giant", "small little tiny mini", "sound audio music tone note tune song", "picture image photo drawing sketch art",
  "move motion animate drift float slide", "start begin open launch boot", "stop end quit close finish", "show display render paint",
  "button key press tap click touch", "text word type font letter", "game play player score", "error bug crash fail broken wrong",
  "publish post share ship release deploy", "screen window terminal display", "dark night dusk black", "light bright day white",
  "piece program sketch app", "machine computer laptop device", "ask question prompt request",
].map((line) => line.split(" ").map(stem));
const SYNONYMS = new Map();
for (const group of GROUPS) for (const word of group) SYNONYMS.set(word, group);

// Light stemming: enough to fold plurals and tenses, not a linguistic model.
export function stem(word) {
  let w = word;
  if (w.length > 4 && w.endsWith("ies")) w = w.slice(0, -3) + "y";
  else if (w.length > 4 && w.endsWith("sses")) w = w.slice(0, -2);
  else if (w.length > 3 && w.endsWith("s") && !w.endsWith("ss") && !w.endsWith("us") && !w.endsWith("is")) w = w.slice(0, -1);
  if (w.length > 5 && w.endsWith("ing")) w = w.slice(0, -3);
  else if (w.length > 4 && w.endsWith("ed")) w = w.slice(0, -2);
  else if (w.length > 5 && w.endsWith("ly")) w = w.slice(0, -2);
  else if (w.length > 6 && w.endsWith("ment")) w = w.slice(0, -4);
  if (w.length > 3 && w.at(-1) === w.at(-2) && !"aeiouls".includes(w.at(-1))) w = w.slice(0, -1); // tapp → tap
  if (w.length > 4 && w.endsWith("e")) w = w.slice(0, -1);
  return w;
}

export function words(text) {
  const out = [];
  for (const raw of String(text).toLowerCase().normalize("NFKD").replace(/['’]/g, "").match(/[a-z0-9]+/g) || []) {
    if (raw.length < 2 && !/\d/.test(raw)) continue;
    if (STOP.has(raw)) continue;
    out.push(stem(raw));
  }
  return out;
}

function grams(word) {
  if (word.length < 5) return [];
  const out = [];
  for (let i = 0; i + 4 <= word.length; i++) out.push(word.slice(i, i + 4));
  return out;
}

// ── crypto ──────────────────────────────────────────────────────────────────
function seal(key, value) {
  const iv = randomBytes(12);
  const cipher = createCipheriv("aes-256-gcm", key, iv);
  const body = Buffer.concat([cipher.update(JSON.stringify(value), "utf8"), cipher.final()]);
  return Buffer.concat([iv, cipher.getAuthTag(), body]).toString("base64");
}

function unseal(key, line) {
  const raw = Buffer.from(line, "base64");
  const decipher = createDecipheriv("aes-256-gcm", key, raw.subarray(0, 12));
  decipher.setAuthTag(raw.subarray(12, 28));
  return JSON.parse(Buffer.concat([decipher.update(raw.subarray(28)), decipher.final()]).toString("utf8"));
}

// ── the person's key ────────────────────────────────────────────────────────
// One secret per person. Three keys come from it, so the secret itself is
// never used to encrypt and never leaves as anything but the word phrase.
function deriveKeys(secret) {
  const part = (info) => Buffer.from(hkdfSync("sha256", secret, "aesel-memory-v1", info, 32));
  const check = part("check");
  return {
    data: part("data"), id: part("id"),
    keyCheck: createHmac("sha256", check).update("aesel-memory").digest("hex").slice(0, 16),
    fingerprint: [...createHmac("sha256", check).update("fingerprint").digest().subarray(0, 3)].map((byte) => WORDS[byte]).join(" "),
  };
}

// 256 short words, one per byte: colours, animals, instruments, weather.
const WORDS = (
  "amber azure beige blue bronze coral cream gold green grey indigo ivory jade lilac lime mauve navy olive peach " +
  "pink plum rose ruby teal white yellow silver copper scarlet maroon ant bat bear bee bird bison camel cat clam " +
  "cow crab crane crow deer dog dove duck eagle eel elk finch fox frog goat goose hare hawk heron horse ibis " +
  "koala lamb lark lemur lion llama lynx mole moose moth mouse newt otter owl panda pig pony puffin quail rabbit " +
  "raven robin seal sheep shrimp sloth snail swan tiger toad trout turtle walrus wasp whale wolf wren yak zebra " +
  "donkey banjo bell bugle cello chime drum fiddle flute gong guitar harp horn kazoo lute lyre oboe organ piano " +
  "pipe reed sitar tuba violin whistle zither bongo cymbal tabla ukulele conga breeze cloud dawn dew dusk fog " +
  "frost gale hail haze mist moon rain snow star storm sun thaw tide wind comet ember flame glow night noon shade " +
  "sky spark wave acorn birch bloom brook cedar cliff clover creek daisy dune fern field grove hill iris ivy lake " +
  "leaf lotus maple marsh meadow moss oak pebble petal pine pond reef river root sand seed shell stone tulip vine " +
  "willow wood garden apple bagel basil berry bread candy cherry cocoa fig grape honey lemon mango melon mint " +
  "pear pepper toast walnut anchor basket boat book bottle brush button candle canvas easel kettle kite ladder " +
  "lantern marble mirror needle paper pencil pillow pocket ribbon rocket saddle sock spoon table thread ticket " +
  "tunnel velvet wagon window zipper igloo puzzle yarn "
).trim().split(" ");
const WORD_INDEX = new Map(WORDS.map((word, index) => [word, index]));
export const KEY_WORDS = WORDS;

// 32 words for the key and 2 more that catch a mistyped or missing word.
export function keyToPhrase(secret) {
  const sum = createHash("sha256").update(secret).digest().subarray(0, 2);
  return [...secret, ...sum].map((byte) => WORDS[byte]).join(" ");
}

export function phraseToKey(phrase) {
  const list = String(phrase || "").toLowerCase().match(/[a-z]+/g) || [];
  if (list.length !== 34) throw new Error(`a memory key is 34 words; this has ${list.length}`);
  const bytes = list.map((word) => {
    if (!WORD_INDEX.has(word)) throw new Error(`“${word}” is not a memory key word`);
    return WORD_INDEX.get(word);
  });
  const secret = Buffer.from(bytes.slice(0, 32));
  const sum = createHash("sha256").update(secret).digest().subarray(0, 2);
  if (!timingSafeEqual(sum, Buffer.from(bytes.slice(32)))) throw new Error("those words do not add up; check for a missing or swapped word");
  return secret;
}

const keyPathFor = (dir, who) => join(dir, "memory-keys", `${digest(who).slice(0, 16)}.key`);

function loadKey(dir, who) {
  const path = keyPathFor(dir, who);
  if (existsSync(path)) {
    const key = readFileSync(path);
    if (key.length !== 32) throw new Error(`memory key is not 32 bytes: ${path}`);
    return { secret: key, path };
  }
  mkdirSync(join(dir, "memory-keys"), { recursive: true, mode: 0o700 });
  const key = randomBytes(32);
  // "wx": if another Aesel wrote one in the meantime, use theirs.
  try { writeFileSync(path, key, { mode: 0o600, flag: "wx" }); } catch (error) {
    if (error.code === "EEXIST") return { secret: readFileSync(path), path };
    throw error;
  }
  try { chmodSync(path, 0o600); } catch {}
  return { secret: key, path };
}

const digest = (text) => createHash("sha256").update(text).digest("hex");
const squash = (text) => String(text).replace(/\s+/g, " ").trim();
const clip = (text, max) => (text.length > max ? `${text.slice(0, max - 1)}…` : text);

// An id is a keyed hash, so the server that stores a record cannot test a
// guess at its text. The same words under the same key give the same id on
// every device, which is how a turn is kept once.
const keyed = (key, text) => createHmac("sha256", key).update(text).digest("hex").slice(0, 14);
const turnId = (key, role, text) => `t${keyed(key, `${role}\n${text.toLowerCase()}`)}`;
const noteId = (key, text) => `n${keyed(key, `note\n${text.toLowerCase().replace(/[^a-z0-9]+/g, " ").trim()}`)}`;

// A sealed record has to fit the cloud's limit. Text heavy with emoji or
// quotes can run long in bytes, so it is shortened until the record fits.
const bytes = (item) => Buffer.byteLength(JSON.stringify(item), "utf8");
function fit(item) {
  while (bytes(item) > RECORD_BYTES - CONTEXT_MAX * 4 && item.text.length > 40) item.text = `${item.text.slice(0, Math.floor(item.text.length * 0.85))}…`;
  return item;
}

// ── the store ───────────────────────────────────────────────────────────────
class PersonMemory {
  #secret; #keys; #keyPath; #dir; #log; #statePath; #syncPath; #state; #items = new Map(); #postings = new Map(); #gramPostings = new Map();
  #lengths = new Map(); #totalLength = 0; #handles; #lastUser = new Map(); #listeners = new Set();

  constructor({ dir, secret, keyPath, handles }) {
    this.#dir = dir; this.#secret = secret; this.#keys = deriveKeys(secret); this.#keyPath = keyPath; this.#handles = handles;
    this.#log = join(dir, "memory.log");
    this.#statePath = join(dir, "state.json");
    this.#syncPath = join(dir, "sync.state");
    mkdirSync(dir, { recursive: true, mode: 0o700 });
    try { chmodSync(dir, 0o700); } catch {}
    let saved = {}; try { saved = JSON.parse(readFileSync(this.#statePath, "utf8")) || {}; } catch {}
    // Plain on disk, and nothing a person said: switches, and when sync last ran.
    this.#state = {
      enabled: saved.enabled !== false, backfilled: Array.isArray(saved.backfilled) ? saved.backfilled : [],
      cloud: saved.cloud !== false, lastSync: Number(saved.lastSync) || 0, mismatch: Boolean(saved.mismatch), full: Boolean(saved.full),
    };
    this.#load();
  }

  get enabled() { return this.#state.enabled; }
  get error() { return ""; }

  // ── the key ──
  get keyCheck() { return this.#keys.keyCheck; }
  get fingerprint() { return this.#keys.fingerprint; }
  keyPhrase() { return keyToPhrase(this.#secret); }

  // Take the key from another device. What this device kept under its own key
  // is sealed again under the new one, so nothing is lost.
  adoptKey(phrase) {
    const secret = phraseToKey(phrase);
    if (secret.equals(this.#secret)) return { changed: false, reencrypted: 0 };
    this.#refresh();
    const keys = deriveKeys(secret), items = new Map();
    for (const item of this.#items.values()) {
      const id = item.kind === "note" ? noteId(keys.id, item.text) : turnId(keys.id, item.role, item.text);
      if (!items.has(id)) items.set(id, { ...item, id });
    }
    const temporary = `${this.#keyPath}.${process.pid}.tmp`;
    try { writeFileSync(temporary, secret, { mode: 0o600 }); renameSync(temporary, this.#keyPath); }
    catch (error) { rmSync(temporary, { force: true }); throw error; }
    this.#secret = secret; this.#keys = keys; this.#items = items;
    this.#rewrite();
    rmSync(this.#syncPath, { force: true });
    Object.assign(this.#state, { lastSync: 0, mismatch: false, full: false });
    this.#saveState();
    this.#emit({ type: "rekeyed" });
    return { changed: true, reencrypted: items.size };
  }

  // ── for memory-sync.mjs ──
  get cloud() { return this.#state.cloud; }
  setCloud(value) { this.#state.cloud = Boolean(value); this.#saveState(); return this.#state.cloud; }
  cloudState() { const { lastSync, mismatch, full } = this.#state; return { lastSync, mismatch, full }; }
  setCloudState(next = {}) {
    for (const name of ["lastSync", "mismatch", "full"]) if (name in next) this.#state[name] = name === "lastSync" ? Number(next[name]) || 0 : Boolean(next[name]);
    this.#saveState();
  }
  // Which records the server holds and what is still owed to it. Sealed, since
  // it lists ids.
  loadSync() { try { return unseal(this.#keys.data, readFileSync(this.#syncPath, "utf8").trim()); } catch { return null; } }
  saveSync(value) {
    const temporary = `${this.#syncPath}.${process.pid}.tmp`;
    try { writeFileSync(temporary, `${seal(this.#keys.data, value)}\n`, { mode: 0o600 }); renameSync(temporary, this.#syncPath); }
    catch { rmSync(temporary, { force: true }); }
  }
  listen(listener) { this.#listeners.add(listener); return () => this.#listeners.delete(listener); }
  ids() { return [...this.#items.keys()]; }
  has(id) { return this.#items.has(id); }
  blob(id) { const item = this.#items.get(id); return item ? seal(this.#keys.data, item) : ""; }
  // Records from the server. One that does not open under this key, or whose
  // id is not the id this key gives its text, is left out.
  absorb(records = []) {
    let added = 0, bad = 0;
    for (const record of records) {
      let item; try { item = unseal(this.#keys.data, String(record?.blob || "")); } catch { bad++; continue; }
      if (!item || typeof item.text !== "string" || (item.kind !== "turn" && item.kind !== "note")) { bad++; continue; }
      const id = item.kind === "note" ? noteId(this.#keys.id, item.text) : turnId(this.#keys.id, item.role, item.text);
      if (id !== item.id || (record.id && record.id !== id)) { bad++; continue; }
      if (this.#items.has(id)) continue;
      this.#append(item); added++;
    }
    return { added, bad };
  }
  // Removed elsewhere: gone here too, without telling the server again.
  drop(ids = []) {
    const mine = ids.filter((id) => this.#items.has(id));
    if (!mine.length) return 0;
    for (const id of mine) this.#items.delete(id);
    this.#rewrite();
    return mine.length;
  }

  setEnabled(value) {
    this.#state.enabled = Boolean(value);
    this.#saveState();
    return this.#state.enabled;
  }

  remember({ sessionId = "", role = "user", text, at = Date.now(), cwd = "", piece = "" } = {}) {
    if (!this.#state.enabled) return null;
    if (role !== "user" && role !== "assistant") return null;
    const clean = clip(squash(redact(text)), TURN_TEXT_MAX);
    if (!clean) return null;
    const item = { id: "", kind: "turn", role, text: clean, at: Number(at) || Date.now(), sessionId: String(sessionId || "") };
    const folder = squash(redact(cwd)); if (folder) item.cwd = clip(folder, 200);
    const name = squash(redact(piece)); if (name) item.piece = clip(name, 120);
    fit(item);
    item.id = turnId(this.#keys.id, role, item.text);
    if (this.#items.has(item.id)) return null;
    const id = item.id;
    // People talk in fragments ("make it night time"). The turn before says
    // what "it" was, so it is indexed with this one, at a lower weight, and
    // never shown. An answer is indexed with the request it answered.
    const before = item.sessionId && this.#lastUser.get(item.sessionId);
    if (before) { item.ctx = clip(before, CONTEXT_MAX); if (bytes(item) > RECORD_BYTES) delete item.ctx; }
    this.#append(item);
    if (this.#count("turn") > TURNS_MAX) this.#evict();
    if (role === "user" && item.sessionId) this.#lastUser.set(item.sessionId, item.text);
    this.#emit({ type: "added", ids: [id] });
    return { id };
  }

  note(text, { sessionId = "", at = Date.now() } = {}) {
    if (!this.#state.enabled) return null;
    const clean = clip(squash(redact(text)), NOTE_TEXT_MAX);
    if (!clean) return null;
    const item = fit({ id: "", kind: "note", role: "note", text: clean, at: Number(at) || Date.now(), sessionId: String(sessionId || "") });
    const id = item.id = noteId(this.#keys.id, item.text);
    if (!this.#items.has(id)) { this.#append(item); this.#emit({ type: "added", ids: [id] }); }
    return { id };
  }

  recall(query, { limit = 5, now = Date.now(), excludeSession = "" } = {}) {
    if (!this.#state.enabled || !this.#items.size) return [];
    const terms = [...new Set(words(redact(query)))];
    if (!terms.length) return [];
    const N = this.#items.size, average = this.#totalLength / N || 1;
    const scores = new Map();
    const add = (word, weight) => {
      const postings = this.#postings.get(word);
      if (!postings) return false;
      const idf = Math.log(1 + (N - postings.size + 0.5) / (postings.size + 0.5));
      for (const [id, tf] of postings) {
        const length = this.#lengths.get(id);
        const part = idf * (tf * 2.2) / (tf + 1.2 * (1 - LENGTH_NORM + LENGTH_NORM * length / average));
        scores.set(id, (scores.get(id) || 0) + weight * part);
      }
      return true;
    };
    for (const term of terms) {
      const exact = add(term, 1);
      for (const other of SYNONYMS.get(term) || []) if (other !== term) add(other, 0.45);
      if (exact) continue;
      // A word the store has never seen whole: let near spellings vote, quietly.
      const votes = new Map(), parts = grams(term);
      for (const gram of parts) for (const word of this.#gramPostings.get(gram) || []) votes.set(word, (votes.get(word) || 0) + 1);
      for (const [word, shared] of votes) {
        const overlap = shared / (parts.length + Math.max(0, word.length - 3) - shared);
        if (overlap >= 0.5) add(word, 0.5 * overlap);
      }
    }
    const ranked = [];
    for (const [id, raw] of scores) {
      const item = this.#items.get(id);
      if (excludeSession && item.kind === "turn" && item.sessionId === excludeSession) continue;
      const weight = item.kind === "note" ? NOTE_WEIGHT : item.role === "assistant" ? ASSISTANT_WEIGHT : 1;
      ranked.push({ item, score: raw * weight });
    }
    ranked.sort((a, b) => b.score - a.score || b.item.at - a.item.at);
    // Recency never outranks relevance: it only orders a run of near-equal scores.
    for (let start = 0; start < ranked.length && start < limit * 4;) {
      let end = start + 1;
      while (end < ranked.length && ranked[end].score >= ranked[start].score * (1 - TIE)) end++;
      if (end - start > 1) {
        const run = ranked.slice(start, end).sort((a, b) => b.item.at - a.item.at || b.score - a.score);
        ranked.splice(start, end - start, ...run);
      }
      start = end;
    }
    void now;
    return ranked.slice(0, Math.max(0, limit)).map(({ item, score }) => ({
      id: item.id, kind: item.kind, role: item.role, text: item.text, at: item.at, sessionId: item.sessionId, score: Math.round(score * 1000) / 1000,
    }));
  }

  profile({ limit = 12 } = {}) {
    if (!this.#state.enabled) return [];
    return [...this.#items.values()].filter((item) => item.kind === "note")
      .sort((a, b) => b.at - a.at).slice(0, Math.max(0, limit)).map(({ id, text, at }) => ({ id, text, at }));
  }

  forget(target) {
    const wanted = String(target ?? "").trim();
    if (!wanted) return 0;
    let ids = [];
    if (this.#items.has(wanted)) ids = [wanted];
    else {
      const needle = squash(redact(wanted)).toLowerCase();
      ids = [...this.#items.values()].filter((item) => item.text.toLowerCase().includes(needle)).map((item) => item.id);
      if (!ids.length) {
        const terms = [...new Set(words(needle))];
        if (terms.length) ids = [...this.#items.values()].filter((item) => { const have = new Set(words(item.text)); return terms.every((t) => have.has(t)); }).map((item) => item.id);
      }
    }
    if (!ids.length) return 0;
    this.#refresh();
    for (const id of ids) this.#items.delete(id);
    this.#rewrite();
    this.#emit({ type: "removed", ids });
    return ids.length;
  }

  clear() {
    const removed = this.#items.size;
    this.#items.clear();
    this.#state.backfilled = [];
    this.#rewrite(); this.#saveState();
    this.#emit({ type: "cleared" });
    return removed;
  }

  stats() {
    let turns = 0, notes = 0, oldest = 0, newest = 0; const sessions = new Set();
    for (const item of this.#items.values()) {
      if (item.kind === "note") notes++; else turns++;
      if (item.sessionId) sessions.add(item.sessionId);
      if (!oldest || item.at < oldest) oldest = item.at;
      if (item.at > newest) newest = item.at;
    }
    let bytes = 0; try { bytes = statSync(this.#log).size; } catch {}
    return { turns, notes, sessions: sessions.size, bytes, oldest, newest, path: this.#dir };
  }

  // Bring in the transcripts Aesel already wrote. A session is taken once;
  // one that was still open is picked up again only for its new turns, which
  // the content hash sorts out.
  backfill({ transcriptsDir: root = transcriptsDir(), handle = "" } = {}) {
    if (!this.#state.enabled) return { added: 0, sessions: 0 };
    const mine = new Set([...this.#handles, String(handle).replace(/^@/, "").toLowerCase()].filter(Boolean));
    let names = []; try { names = readdirSync(root); } catch { return { added: 0, sessions: 0 }; }
    const done = new Map(this.#state.backfilled.map((entry) => [entry[0], entry[1]]));
    let added = 0, sessions = 0;
    for (const name of names) {
      let meta; try { meta = JSON.parse(readFileSync(join(root, name, "meta.json"), "utf8")); } catch { continue; }
      if (!meta?.session_id || meta.private) continue;
      if (!mine.has(String(meta.handle || "").replace(/^@/, "").toLowerCase())) continue;
      const eventsPath = join(root, name, "events.jsonl");
      let size = 0; try { size = statSync(eventsPath).size; } catch { continue; }
      if (done.get(meta.session_id) === size) continue;
      let here = 0;
      for (const line of readFileSync(eventsPath, "utf8").split("\n")) {
        if (!line.includes('"kind":"user"') && !line.includes('"kind":"assistant"')) continue;
        let event; try { event = JSON.parse(line); } catch { continue; }
        if ((event.kind !== "user" && event.kind !== "assistant") || typeof event.text !== "string") continue;
        if (this.remember({ sessionId: meta.session_id, role: event.kind, text: event.text, at: event.ts, cwd: meta.cwd || "" })) here++;
      }
      done.set(meta.session_id, size);
      if (here) { added += here; sessions++; }
    }
    this.#state.backfilled = [...done];
    this.#saveState();
    return { added, sessions };
  }

  // ── inside ──
  #count(kind) { let n = 0; for (const item of this.#items.values()) if (item.kind === kind) n++; return n; }

  #load() {
    let text = ""; try { text = readFileSync(this.#log, "utf8"); } catch {}
    for (const line of text.split("\n")) {
      if (!line) continue;
      let item; try { item = unseal(this.#keys.data, line); } catch { continue; } // torn tail, or another key
      if (item?.id && typeof item.text === "string") {
        this.#items.set(item.id, item); this.#index(item);
        if (item.kind === "turn" && item.role === "user" && item.sessionId) this.#lastUser.set(item.sessionId, item.text);
      }
    }
  }

  #index(item) {
    const list = words(item.text);
    const counts = new Map();
    for (const word of list) counts.set(word, (counts.get(word) || 0) + 1);
    if (item.ctx) for (const word of new Set(words(item.ctx))) if (!counts.has(word)) counts.set(word, CONTEXT_WEIGHT);
    for (const [word, tf] of counts) {
      let postings = this.#postings.get(word);
      if (!postings) {
        this.#postings.set(word, postings = new Map());
        for (const gram of grams(word)) { let set = this.#gramPostings.get(gram); if (!set) this.#gramPostings.set(gram, set = new Set()); set.add(word); }
      }
      postings.set(item.id, tf);
    }
    this.#lengths.set(item.id, list.length); this.#totalLength += list.length;
  }

  #reindex() {
    this.#postings.clear(); this.#gramPostings.clear(); this.#lengths.clear(); this.#totalLength = 0;
    for (const item of this.#items.values()) this.#index(item);
  }

  #emit(event) { for (const listener of this.#listeners) { try { listener(event); } catch {} } }

  #append(item) {
    this.#items.set(item.id, item); this.#index(item);
    appendFileSync(this.#log, `${seal(this.#keys.data, item)}\n`, { mode: 0o600 });
  }

  // Another open session appends to the same file. Before the file is written
  // whole, take in what it added, so a rewrite here does not drop it.
  #refresh() {
    let text = ""; try { text = readFileSync(this.#log, "utf8"); } catch { return; }
    for (const line of text.split("\n")) {
      if (!line) continue;
      let item; try { item = unseal(this.#keys.data, line); } catch { continue; }
      if (item?.id && typeof item.text === "string" && !this.#items.has(item.id)) { this.#items.set(item.id, item); this.#index(item); }
    }
  }

  #rewrite() {
    this.#reindex();
    const temporary = `${this.#log}.${process.pid}.tmp`;
    try {
      writeFileSync(temporary, [...this.#items.values()].map((item) => `${seal(this.#keys.data, item)}\n`).join(""), { mode: 0o600 });
      renameSync(temporary, this.#log);
    } catch (error) { rmSync(temporary, { force: true }); throw error; }
  }

  #evict() {
    const turns = [...this.#items.values()].filter((item) => item.kind === "turn").sort((a, b) => a.at - b.at);
    // Drop a tenth at once so a full store is not rewritten on every turn.
    const gone = turns.slice(0, Math.max(1, turns.length - Math.floor(TURNS_MAX * 0.9))).map((item) => item.id);
    for (const id of gone) this.#items.delete(id);
    this.#rewrite();
    this.#emit({ type: "removed", ids: gone });
  }

  #saveState() {
    const temporary = `${this.#statePath}.${process.pid}.tmp`;
    try { writeFileSync(temporary, `${JSON.stringify(this.#state)}\n`, { mode: 0o600 }); renameSync(temporary, this.#statePath); }
    catch { rmSync(temporary, { force: true }); }
  }
}

// What a caller gets when the store cannot open (no owner, unwritable home,
// a damaged key): the same surface, doing nothing, with the reason on it.
function disabledMemory(error) {
  return {
    enabled: false, error: String(error?.message || error || "memory is unavailable"),
    setEnabled: () => false, remember: () => null, note: () => null, recall: () => [], profile: () => [],
    forget: () => 0, clear: () => 0, backfill: () => ({ added: 0, sessions: 0 }),
    keyCheck: "", fingerprint: "", keyPhrase: () => "", adoptKey: () => ({ changed: false, reencrypted: 0 }),
    cloud: false, setCloud: () => false, cloudState: () => ({ lastSync: 0, mismatch: false, full: false }), setCloudState: () => {},
    loadSync: () => null, saveSync: () => {}, listen: () => () => {}, ids: () => [], has: () => false, blob: () => "",
    absorb: () => ({ added: 0, bad: 0 }), drop: () => 0,
    stats: () => ({ turns: 0, notes: 0, sessions: 0, bytes: 0, oldest: 0, newest: 0, path: "" }),
  };
}

export function openPersonMemory({ home, owner, handle = "" } = {}) {
  try {
    const who = String(owner || "").trim();
    if (!who) throw new Error("memory needs an owner");
    // An explicit home is taken literally, so a test or a second profile never
    // reaches the real folders through an environment override.
    const config = home ? join(home, ".config", "aesel") : configDir();
    const data = home ? join(home, ".local", "share", "aesel") : dataDir({ home: homedir() });
    const handles = [who, handle].map((name) => String(name).replace(/^@/, "").toLowerCase()).filter(Boolean);
    const { secret, path } = loadKey(config, who.toLowerCase());
    return new PersonMemory({ dir: join(data, "memory", digest(who.toLowerCase())), secret, keyPath: path, handles });
  } catch (error) {
    return disabledMemory(error);
  }
}
