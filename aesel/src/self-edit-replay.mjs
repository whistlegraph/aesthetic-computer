// Replay source discovery on public, pinned code. The model can request bounded
// literal searches. It never receives a shell or the operator's working tree.
import { execFileSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { hosted } from "./libaesel.mjs";
import { harnessText } from "./harness-text.mjs";

const repo = fileURLToPath(new URL("../../", import.meta.url));
const targets = [
  ["src/render.mjs", "export function proStatus("],
  ["src/tui.mjs", "state.hover = action"],
  ["src/render.mjs", "export function textWidth("],
];
const source = "/workspace/aesel", runtime = "/installed/aesel";

export async function runSelfEditReplay({ task, auth, onEvent }) {
  if (!/^[0-9a-f]{40}$/.test(task.revision) || task.requests.length !== targets.length)
    throw Error("The score-hover replay needs a pinned revision and three requests.");
  const files = new Map([...new Set(targets.map(([file]) => file))].map(file => [
    file, execFileSync("git", ["show", task.revision + ":aesel/" + file], { cwd: repo, encoding: "utf8" }).split("\n"),
  ]));
  const guidance = harnessText("pro-self-edit", { source, runtime });
  const system = [
    "You are in /workspace. The active Aesel runtime is /installed/aesel. Locate each requested edit in the editable checkout. " +
    "Call search to locate the implementation. " +
    "A search returns up to 12 matching lines from the fixture's TUI and renderer files. Directories are searchable.",
    guidance,
  ].join("\n");
  const infer = hosted(auth, { client: "aesel-self-edit-replay" }).infer;
  const messages = [], turns = [];
  onEvent({ method: "piece/prompt", params: { system } });
  for (const [i, request] of task.requests.entries()) {
    const turn = i + 1, start = Date.now();
    onEvent({ turn, method: "piece/turn", params: { request } });
    messages.push({ role: "user", content: request });
    let delivered = false, lookups = 0, returnedBytes = 0, rounds = 0;
    while (!delivered && rounds < 4) {
      rounds++;
      const { text, usage, tools = [] } = await infer({
        model: task.model, system, messages, max_tokens: 1000, reasoning: { effort: "none" },
        tools: [{ name: "search", description: "Search the checkout or the installed runtime for a literal string. One lookup at a time.",
          input_schema: { type: "object", properties: { path: { type: "string" }, literal: { type: "string" } }, required: ["path","literal"] } }],
      });
      onEvent({ turn, method: "turn/usage", params: { usage } });
      if (!tools.length) {
        messages.push({role:"assistant", content:text || "No lookup."});
        break;
      }
      messages.push({role:"assistant", content:tools});
      const results = [];
      for (const call of tools) {
        const query = call.input;
        const path = String(query?.path || "").replace(/\/$/, "");
        const absolute = path.startsWith("/") ? path : "/workspace/" + path.replace(/^\.(?:\/|$)/, "");
        const literal = typeof query?.literal === "string" ? query.literal : "";
        const hits = [];
        let found = false;
        for (const root of [source, runtime]) {
          for (const [file, lines] of files) {
            const name = root + "/" + file;
            if (!literal || (name !== absolute && !name.startsWith(absolute.replace(/\/$/, "") + "/"))) continue;
            for (let n = 0; n < lines.length && hits.length < 12; n++) {
              if (lines[n].toLowerCase().includes(literal.toLowerCase())) {
                hits.push(name + ":" + (n + 1) + ": " + lines[n].trim().slice(0, 180));
                if (root === source && file === targets[i][0] && lines[n].includes(targets[i][1])) found = true;
              }
            }
          }
        }
        delivered ||= found;
        lookups++;
        const result = hits.join("\n") || "No matching lines.";
        returnedBytes += Buffer.byteLength(result);
        onEvent({ turn, method: "self-edit/lookup", params: { path, literal, hits: hits.length, found } });
        results.push({type:"tool_result",tool_use_id:call.id,content:result});
      }
      if (!delivered) results.push({type:"text",text:"The results have not located the requested implementation yet. Refine the search."});
      messages.push({role:"user",content:results});
    }
    turns.push({ turn, delivered, acceptance: delivered ? "source located" : "source not located",
      notes: [`${lookups} lookups, ${returnedBytes} result bytes`], ms: Date.now() - start, lookups, returnedBytes });
  }
  return { turns, delivered: turns.every(t => t.delivered), reviewed: null };
}
