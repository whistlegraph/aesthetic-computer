// The AC prompt's agent: what to do with an entry that named nothing.
// One short request to a small model that must answer by calling a tool:
// `go` runs a line at the prompt, `draw` hands a thing to the word drawing
// (aesel-sketch.mjs), `say` answers in a sentence. The server checks the call
// before the prompt acts on it, so a line the model made up is never run.
// House-funded like the drawing; the sketch handler owns cache, throttle and meter.
import { requestInference } from "./aesel-provider.mjs";
import { commandDescriptions } from "../public/aesthetic.computer/lib/prompt-commands.mjs";
import { near } from "./piece-near.mjs";

export const AGENT_MODEL = "anthropic/claude-haiku-5.5";

// Commands that change, publish or remove something, or leave. The agent may
// name them in a reply; the visitor types them.
export const HELD = new Set(["wipe", "no!", "nuke", "hide", "unhide", "delete", "trash", "logout", "login", "mint",
  "done", "yes!", "painting:done", "print", "scream", "patch", "exit", "quit", "aesel", "handle", "notifs", "nonotifs",
  "delete-erase-and-forget-me"]);

const DRAWABLE = /^[a-z][a-z' -]{1,30}$/;
export const drawable = (word) => DRAWABLE.test(word) && word.split(" ").length <= 3;

// The first word of a line: `line:5 hotpink` → line, `rax~plaza` → rax.
export const head = (line) => line.trim().toLowerCase().split(/[\s:~]/)[0];

// Every name a mistyped entry may be mended to: pieces and plain commands, never a held one.
export const names = (pieces) =>
  [...new Set([...pieces, ...Object.keys(commandDescriptions)])].filter((n) => !HELD.has(n) && !/[:A-Z]/.test(n));

// A stored drawing's name in an entry: `$6q8`.
export const CODE = /\$([0-9A-Za-z]{3,64})(?![0-9A-Za-z])/;

const TOOLS = [
  { name: "go", description: "Run one line at the prompt, exactly as if the visitor had typed it: a piece or command from the lists, then any words it takes. Use this whenever the entry asks for, or plainly means, something on the lists.",
    input_schema: { type: "object", properties: { line: { type: "string", description: "The line to run, e.g. `laklok`, `line:5 hotpink`, `rax plaza`." } }, required: ["line"] } },
  { name: "draw", description: "Draw a thing as a small moving picture with a tune. Use this when the entry names or asks for something that can be pictured and nothing on the lists is meant.",
    input_schema: { type: "object", properties: { word: { type: "string", description: "One to three plain lowercase words naming the thing, e.g. `snake`, `red bumblebee`." } }, required: ["word"] } },
  { name: "say", description: "Answer the visitor in one or two short sentences. Use this for a question, a greeting, a held command, or when nothing can be run or drawn.",
    input_schema: { type: "object", properties: { text: { type: "string" } }, required: ["text"] } },
  { name: "remix", description: "Change a stored drawing the entry names by its $code (`$6q8`): draw it again with what the visitor asked for. Only when the entry holds a $code.",
    input_schema: { type: "object", properties: { request: { type: "string", description: "What should change, in the visitor's words, e.g. `more detailed`, `brighter and more colourful`." } }, required: ["request"] } },
  { name: "offer", description: "Put a line in the prompt for the visitor to enter themselves, instead of running it. Use this for a command marked (held) that they asked for, and for a request to build or change something in AC or rax.",
    input_schema: { type: "object", properties: { line: { type: "string", description: "The line, e.g. `logout`, `wipe`, `aesel rax a lighthouse on the ice`." } }, required: ["line"] } },
];

export function agentSystem(pieces) {
  const commands = Object.entries(commandDescriptions)
    .map(([name, what]) => `- ${name}${HELD.has(head(name)) ? " (held)" : ""}: ${what}`).join("\n");
  return `You are the agent behind the command prompt of Aesthetic Computer (AC), a creative-computing playground. A visitor entered a line that is not itself a command, piece, handle or code. Decide what they meant and act on it with exactly one tool call. Never reply with plain text.

At the prompt, a line is a piece or command name followed by any words it takes; \`name:option\` passes an option.

Choosing:
- "go to laklok", "open the clock", "i want to chat", "take me to rax", "play notepat": call go with the bare line (\`laklok\`, \`clock\`, \`chat\`, \`rax\`, \`notepat\`). Drop the filler words. A near miss or misspelling of a name on the lists also goes there.
- A line whose first word nearly spells a name, followed by words meant for it, is that name with those words kept exactly: "pryttivox hej rasmus" → \`pruttivox hej rasmus\`, "ect red" → \`rect red\`, "meldy cdefg" → \`melody cdefg\`. Never drop the words after the name. Prefer the closest full name over a short one ("nopan" → \`nopaint\`).
- The line you run must begin with a name from the lists below, spelled as listed. Never invent one.
- A command marked (held) changes, publishes or removes something: never run it with go. Call offer with the line, and the visitor enters it themselves.
- "make $6q8 more detailed", "a brighter $bbb": the entry asks to change a stored drawing named by a $code. Call remix with what should change.
- A request to build or change something in AC itself ("make a game where…", "add a button to…", "create monsters in rax"): call offer with \`aesel <the request>\`, or \`aesel rax <the request>\` when it is about rax, the 3D world. Keep the visitor's own words.
- "draw a snake", "red bumblebee", "show me a castle": call draw with the thing alone.
- One plain word that is an ordinary thing ("robot", "shark", "star", "world"): call draw, even when a name on the lists is spelled almost like it. One word that is no ordinary word but nearly spells a name ("nopan", "ist", "camra"): call go with the name.
- A question or greeting: call say. One or two short, warm sentences, pointing at the most fitting name in 'single quotes'. If nothing fits, suggest 'list' to browse everything or 'chat' to ask someone.
- To delete or deactivate an account, say to enter 'delete-erase-and-forget-me'.
- When unsure between running and saying, say.

Commands:
${commands}

Pieces:
${pieces.join(" ")}`;
}

// Lines the agent never offers: they end an account or are the maintainer's.
const WITHHELD = new Set(["delete-erase-and-forget-me", "patch"]);

// A tool call the prompt may act on, or null. `go` must begin with a real
// piece or command that is not held; `draw` must be a drawable word.
// A first word that is surely a slip of a name is mended, and the rest of the
// line kept: `pryttivox hej` → `pruttivox hej`.
// `remix` needs a $code in the entry (`code`).
export function checked(name, input, pieces, { draw = true, code = false } = {}) {
  if (name === "go") {
    let line = String(input?.line || "").trim().replace(/\s+/g, " ").slice(0, 120);
    let first = head(line);
    if (!first || HELD.has(first) || /[\n\r]/.test(line)) return null;
    if (!pieces.includes(first) && !Object.hasOwn(commandDescriptions, first)) {
      const mend = near(first, names(pieces));
      if (!mend?.sure || HELD.has(mend.name)) return null;
      line = mend.name + line.slice(first.length);
      first = mend.name;
    }
    return { go: line.replace(/^\S+/, (w) => w.toLowerCase()) };
  }
  if (name === "draw" && draw) {
    const word = String(input?.word || "").trim().toLowerCase().replace(/\s+/g, " ");
    return drawable(word) ? { draw: word } : null;
  }
  // A line for the visitor to enter: any real piece or command, held ones too.
  if (name === "offer") {
    const line = String(input?.line || "").trim().replace(/\s+/g, " ").slice(0, 200);
    const first = head(line);
    if (!first || WITHHELD.has(first)) return null;
    const known = pieces.includes(first) || Object.hasOwn(commandDescriptions, first);
    if (first === "aesel" && !/^aesel\s+\S/i.test(line)) return null;
    return known ? { offer: line.replace(/^\S+/, (w) => w.toLowerCase()) } : null;
  }
  if (name === "remix" && code) {
    const remix = String(input?.request || "").trim().replace(/\s+/g, " ").slice(0, 200);
    return remix ? { remix } : null;
  }
  if (name === "say") {
    const say = String(input?.text || "").trim().replace(/\s+/g, " ").slice(0, 280);
    return say ? { say } : null;
  }
  return null;
}

// Ask the model what to do with `entry`. Resolves to `{ go }`, `{ draw }`,
// `{ say }`, `{ remix }`, `{ offer }` or `{ skip: true }`, with the model and
// the provider's usage. `draw: false` is for a word the drawing already
// refused. The tools sent never vary, so the provider's cache of them and the
// instructions holds; a call that does not fit the entry is refused here.
export async function decide(entry, pieces, { draw = true, env = process.env, fetchImpl = fetch } = {}) {
  const key = env.OPENROUTER_API_KEY;
  if (!key) throw new Error("no inference key");
  const model = AGENT_MODEL;
  const res = await requestInference({
    model, maxTokens: 300, key, reasoning: { effort: "none" },
    body: {
      system: [{ type: "text", text: agentSystem(pieces), cache_control: { type: "ephemeral" } }],
      messages: [{ role: "user", content: draw ? entry : `${entry}\n\n[This entry cannot be drawn: do not call draw.]` }],
      tools: TOOLS,
      tool_choice: { type: "any" },
    },
  }, fetchImpl);
  if (!res.ok) throw new Error(`${model} ${res.status}: ${(await res.text()).slice(0, 200)}`);

  let name = null, json = "", text = "", usage = {}, buffer = "";
  const decoder = new TextDecoder();
  const reader = res.body.getReader();
  for (;;) {
    const { done, value } = await reader.read();
    if (done) break;
    buffer += decoder.decode(value, { stream: true });
    for (let cut; (cut = buffer.indexOf("\n\n")) !== -1; buffer = buffer.slice(cut + 2)) {
      const data = buffer.slice(0, cut).split("\n").find((l) => l.startsWith("data: "));
      if (!data) continue;
      let event;
      try { event = JSON.parse(data.slice(6)); } catch { continue; }
      const used = event.usage || event.message?.usage;
      if (used) usage = { ...usage, ...used };
      if (event.type === "content_block_start" && event.content_block?.type === "tool_use" && !name) name = event.content_block.name;
      else if (event.type === "content_block_delta" && event.delta?.type === "input_json_delta") json += event.delta.partial_json || "";
      else if (event.type === "content_block_delta" && event.delta?.type === "text_delta") text += event.delta.text;
      else if (event.type === "error") throw new Error(`${model} stream: ${event.error?.message}`);
    }
  }
  let input = {};
  try { input = JSON.parse(json || "{}"); } catch {}
  // A model that wrote instead of calling a tool has said something.
  const result = name ? checked(name, input, pieces, { draw, code: CODE.test(entry) }) : checked("say", { text }, pieces);
  return { ...(result || { skip: true }), model, usage };
}
