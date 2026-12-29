// Aesel sketch: the AC prompt's word-to-piece path.
// A word the prompt didn't know becomes a small KidLisp drawing of it, with a tune.
// GET ?word=snake → { code, source } (a stored $code and its KidLisp), { near: "slug" } when the word
// is a typo of a real piece (let the help character answer), or { skip: true }.
// With ?agent=1 a sure typo (backend/piece-near.mjs) answers { go: "slug" }, and
// a word that only may be one is the agent's to settle before anything is drawn.
// One generation per word, ever: results (skips included) are cached in Mongo.
// With ?agent=1 the entry may be any short line: one that is not a plain word
// to draw goes to the prompt's agent (backend/aesel-prompt-agent.mjs), which
// calls a tool, and the answer may also be { go: "line" } (run this at the
// prompt) or { say: "text" } (a reply). A drawing the agent asked for under
// another word streams with that word in the X-Sketch-Word header.
// The drawing belongs to the server: it finishes, is stored, logged to the
// prompt corpus and handed to the mime feed even if the tab that asked closes.
// Every drawing sings on the synced AC clock (see sketch-lib.mjs), so visitors
// anywhere hear the same note of the same word at the same UTC second.

import { existsSync, readdirSync } from "fs";
import { join, dirname } from "path";
import { fileURLToPath } from "url";
import { connect } from "../../backend/database.mjs";
import { respond } from "../../backend/http.mjs";
import { handler as storeKidlisp } from "./store-kidlisp.mjs";
import { logPrompt } from "./prompt-log.mjs";
import { freshenFeed } from "../../backend/mime-feed-engine.mjs";
import { safe, musical, tuned, share, streamFrom, glyphAction } from "./sketch-lib.mjs";
import { drawSketch, remixSketch } from "../../backend/aesel-sketch.mjs";
import { CODE, decide, drawable, names } from "../../backend/aesel-prompt-agent.mjs";
import { near } from "../../backend/piece-near.mjs";
import { checkBudget, recordUsage } from "../../backend/ai-budget.mjs";
import { usageBraincells } from "../../backend/aesel-paid-credits.mjs";
import { recordSpend } from "../../backend/braincell-ledger.mjs";

const COLLECTION = "sketches";
const NEW_PER_HOUR = 60; // fresh generations across everyone; cache hits are free
const PER_SOURCE_PER_MIN = 6;
// The house's own account in the free allowance: one day's braincells, the
// same a handle gets, shared by every new word typed at the prompt. A colon
// keeps it apart from any handle.
const HOUSE = "house:prompt";
// Which way of drawing made a stored drawing. A word drawn an older way is
// drawn again the next time it is asked for, and keeps its old drawing if the
// new one cannot be made. 2: thick strokes, ovals, polygons and brush marks.
const DRAWN = 2;
// Which agent decided a stored answer. An answer from an older one is asked again.
const AGENT = 2;
const ENTRY_MAX = 200;

// What a drawing cost, in braincells, off the house's day.
async function meter({ model, usage } = {}, client = "sketch") {
  if (!model || !usage) return;
  const tokens = (usage.input_tokens || 0) + (usage.output_tokens || 0);
  const braincells = usageBraincells({ model, tokens, cost: usage.cost });
  await recordUsage(HOUSE, braincells, { model });
  await recordSpend({ product: "prompt", client, handle: HOUSE, model, braincells, paid: false, usage, provider: "openrouter" });
}

let pieces = [];
try {
  const disks = join(dirname(fileURLToPath(import.meta.url)), "../../public/aesthetic.computer/disks");
  if (existsSync(disks))
    pieces = readdirSync(disks).filter((f) => /\.(mjs|lisp)$/.test(f)).map((f) => f.replace(/\.(mjs|lisp)$/, ""));
} catch {}

// In-memory throttles (lith is long-lived). Sources are never stored.
const sourceBuckets = new Map();
let hourStart = Date.now(), hourCount = 0;
function throttled(source) {
  const now = Date.now();
  const b = sourceBuckets.get(source);
  if (!b || now - b.start > 60000) {
    if (sourceBuckets.size > 10000) sourceBuckets.clear();
    sourceBuckets.set(source, { start: now, count: 1 });
  } else if (++b.count > PER_SOURCE_PER_MIN) return true;
  if (now - hourStart > 3600000) (hourStart = now), (hourCount = 0);
  return hourCount >= NEW_PER_HOUR;
}

// Store a safe drawing as a $code and remember the outcome for the word.
// Only a drawing or the model's own SKIP is final; a rejected or failed
// attempt may try again later, inside the throttles.
// A signed-in maker owns a fresh drawing: it is stored under their handle, so
// the prompt's own handled save finds it instead of minting a twin. Without a
// handle (or if that save is refused) it is stored anonymously, as before.
async function store(source, authorization) {
  const post = (headers, handled) =>
    storeKidlisp({ httpMethod: "POST", headers, body: JSON.stringify({ source, handled }) });
  let stored = authorization ? await post({ authorization }, true) : null;
  if (!(stored?.statusCode >= 200 && stored.statusCode < 300)) stored = await post({}, false);
  const body = typeof stored.body === "string" ? JSON.parse(stored.body) : stored.body;
  return body?.code || null;
}

async function settle(db, word, { program, skip }, authorization) {
  const sketches = db.collection(COLLECTION);
  // KidLisp reads colours as names or bare numbers; rgba(…) strings paint black.
  program = program?.replace(/rgba?\(\s*(\d+)\s*,\s*(\d+)\s*,\s*(\d+)\s*(?:,\s*([\d.]+)\s*)?\)/g, (_, r, g, b, a) =>
    [r, g, b, a !== undefined ? (a <= 1 ? Math.round(a * 255) : a) : null].filter((v) => v !== null).join(" "));
  program = tuned(word, program); // never silent: a missing tune is the word's own
  let code = null;
  const source = `; ${word.replace(/\$/g, "")}\n${program}${glyphAction(word)}`; // a title never names a $code: that would embed it
  if (program && safe(program)) {
    code = await store(source, authorization);
  } else if (program) console.warn(`✏️ sketch rejected for "${word}" (${program.length} chars)`);
  if (code || skip) {
    try {
      await sketches.createIndex({ word: 1 }, { unique: true });
    } catch {}
    const doc = code ? { word, code, source, v: DRAWN, at: new Date() } : { word, skip: true, at: new Date() };
    await sketches.updateOne({ word }, { $set: doc }, { upsert: true });
  }
  if (code) {
    // The $code is a fresh piece on mime, titled with its word.
    await db.collection("kidlisp").updateOne({ code }, { $set: { sketch: word } }).catch(() => {});
    freshenFeed();
  }
  return code ? { code, source } : { skip: true };
}

// The prompt corpus row for this word, written here rather than by the
// prompt, so a closed tab still counts.
const note = (db, word, result) =>
  logPrompt(db, { text: word, kind: result.code ? "sketch" : result.go ? "go" : "word", resolved: !!(result.code || result.go) })
    .catch((err) => console.warn("✏️ sketch log:", err.message));

// Ask the agent what an entry meant, and remember a line to run or a reply
// under the entry. A drawing it asks for is the caller's to make.
// An entry it says to draw as it stands is not marked refused: the drawing decides that.
async function ask(db, entry, draw = true) {
  const decided = await decide(entry, pieces, { draw });
  await meter(decided, "agent").catch(() => {});
  const { model, usage, ...result } = decided;
  const refused = result.draw === entry ? {} : { skip: true };
  await db.collection(COLLECTION).updateOne({ word: entry },
      { $set: { word: entry, ...refused, ...result, agent: AGENT, at: new Date() } }, { upsert: true }).catch(() => {});
  return result;
}

// Draw, store and log a word once, shared by everyone asking for it.
// A word the drawing refuses goes to the agent, when the prompt asked for it.
function start(db, word, silent, old, authorization, agent) {
  return share(word, async (onText) => {
    let result = { skip: true };
    try {
      const drawn = await drawSketch(word, onText);
      await meter(drawn).catch(() => {});
      result = drawn.skip && old ? old : await settle(db, word, drawn, authorization);
      if (!result.code && old) result = old;
      if (drawn.skip && !result.code && agent) {
        const { draw, ...answer } = await ask(db, word, false);
        if (answer.go || answer.say) result = answer;
      }
    } catch (err) {
      console.error("✏️ sketch failed:", err.message);
      if (old) result = old;
      else if (silent) try { result = await settle(db, word, { program: silent }, authorization); } catch {}
    }
    await note(db, word, result);
    return result;
  });
}

// A stored drawing drawn again to a request ("make $6q8 more detailed"), kept
// under the whole entry, so asking the same again answers with the same one.
// Null when there is no such $code.
async function remix(db, entry, code, request, authorization) {
  const kidlisp = db.collection("kidlisp");
  const found = (await kidlisp.findOne({ code }, { projection: { source: 1 } })) ||
    (await kidlisp.findOne({ code: code.toLowerCase() }, { projection: { source: 1 } }));
  const source = found?.source?.slice(0, 4000);
  if (!source) return null;
  return share(entry, async (onText) => {
    let result = { skip: true };
    try {
      const drawn = await remixSketch(source, request, onText);
      await meter(drawn, "remix").catch(() => {});
      if (!drawn.skip) result = await settle(db, entry, drawn, authorization);
    } catch (err) {
      console.error("✏️ remix failed:", err.message);
    }
    await note(db, entry, result);
    return result;
  });
}

// With ?stream=1 a fresh drawing streams as plain text, and the last line is
// `\u0000` + the JSON result. Everything already known answers as JSON.
const END = "\u0000";

export async function handler(event) {
  if (event.httpMethod === "OPTIONS") return respond(204, "");
  if (event.httpMethod !== "GET") return respond(405, { error: "Method not allowed" });

  const query = event.queryStringParameters || {};
  const code = CODE.exec(query.word || "")?.[1]; // as typed: a $code can carry capitals
  let word = (query.word || "").trim().toLowerCase().replace(/\s+/g, " ");
  let agent = !!query.agent && !glyphAction(word);
  if (!glyphAction(word) && !drawable(word) && !(agent && word.length > 1 && word.length <= ENTRY_MAX && /[a-z]/.test(word)))
    return respond(200, { skip: true });

  let database;
  try {
    database = await connect();
    const db = database.db;
    const entry = word;
    const answer = async (result) => (await note(db, entry, result), respond(200, result));
    const authorization = event.headers?.authorization || event.headers?.Authorization;
    const from =
      event.headers?.["x-forwarded-for"]?.split(",")[0]?.trim() || event.headers?.["client-ip"] || "unknown";
    const spent = async () => throttled(from) || (await checkBudget(HOUSE)).exhausted;

    // A slip of a real name. Sure: the prompt goes there (older prompts and
    // AC OS, which send no ?agent, are asked "did you mean"). Not sure: the
    // agent settles it below, and "did you mean" is what is left without one.
    const one = drawable(word) && !word.includes(" ");
    const slip = !glyphAction(word) && (agent || one) ? near(word, names(pieces)) : null;
    if (slip?.sure) return answer(agent ? { go: slip.name } : { near: slip.name });
    const meant = slip?.typo ? { near: slip.name } : { skip: true };
    if (slip?.typo && !agent) return answer(meant);
    const close = !!slip && agent && one;

    // 🤖 A line of several words, one that is no plain word, or a word close
    // to a name is the agent's, unless it has a drawing already. What it
    // decided is kept.
    let counted = false;
    if (agent && (word.includes(" ") || !drawable(word) || close)) {
      let known = await db.collection(COLLECTION).findOne({ word });
      if (!known?.code) {
        if (known?.agent !== AGENT) {
          if (await spent()) return answer(meant);
          counted = true;
          // A word the drawing already refused is not offered to it again.
          // A close word the agent cannot be asked about is still a word to draw.
          known = await ask(db, word, !known?.skip).catch((err) => {
            if (!close || known?.skip) throw err;
            return { draw: word };
          });
        }
        if (known.go) return answer({ go: known.go });
        if (known.say) return answer({ say: known.say });
        if (known.offer) return answer({ offer: known.offer });
        if (known.remix && code) {
          let job = share(word, null);
          if (!job) {
            if (!counted && (await spent())) return answer({ skip: true });
            hourCount += 1;
            job = await remix(db, word, code, known.remix, authorization);
          }
          if (!job) return answer({ say: `There is no $${code} to change.` });
          if (!query.stream) return respond(200, await job.promise);
          return { statusCode: 200, headers: { "Content-Type": "text/plain; charset=utf-8", "Cache-Control": "no-store", "X-Sketch-Word": word }, body: streamFrom(job, END) };
        }
        if (!known.draw) return answer(meant);
        word = known.draw;
        agent = false; // the thing to draw is settled: a refusal there is final
      }
    }

    const sketches = db.collection(COLLECTION);
    // The source rides along so AC OS, which can't fetch $codes, needs one call.
    const cached = await sketches.findOne({ word });
    let silent = null, old = null; // an older drawing from before every sketch sang
    if (cached?.code) {
      const source =
        cached.source ||
        (await db.collection("kidlisp").findOne({ code: cached.code }, { projection: { source: 1 } }))?.source;
      const action = glyphAction(word);
      const hasAction = !action || !!source?.endsWith(action);
      const program = (action && hasAction ? source.slice(0, -action.length) : source)?.replace(/^;.*\n/, "");
      // Older drawings meet today's rules or get drawn again.
      if (!source || safe(program)) {
        if (musical(program || "")) {
          if (hasAction && (cached.v || 1) >= DRAWN) return answer({ code: cached.code, source });
          old = { code: cached.code, source };
        } else silent = program || null;
      }
    }
    // A word the drawing refused: the agent's answer if it has one, or ask it.
    if (cached?.skip) {
      if (!agent) return answer({ skip: true });
      if (cached.agent === AGENT && (cached.go || cached.say)) return answer(cached.go ? { go: cached.go } : { say: cached.say });
      if (cached.agent === AGENT || (await spent())) return answer({ skip: true });
      const { draw, ...said } = await ask(db, word, false);
      return answer(said.go || said.say ? said : { skip: true });
    }

    // Someone else's drawing of this word in progress is joined, not counted.
    let job = share(word, null);
    if (!job) {
      // The house's day of braincells spent stops fresh drawings until midnight UTC.
      if (!counted && (await spent())) {
        // No budget for a fresh drawing: an old silent one still gets its tune.
        return answer(old || (silent ? await settle(db, word, { program: silent }, authorization) : { skip: true }));
      }
      hourCount += 1;
      job = start(db, word, silent, old, authorization, agent);
    }

    if (!query.stream) return respond(200, await job.promise);
    return { statusCode: 200, headers: { "Content-Type": "text/plain; charset=utf-8", "Cache-Control": "no-store", "X-Sketch-Word": word }, body: streamFrom(job, END) };
  } catch (err) {
    console.error("✏️ sketch failed:", err.message);
    return respond(200, { skip: true });
  } finally {
    await database?.disconnect();
  }
}
