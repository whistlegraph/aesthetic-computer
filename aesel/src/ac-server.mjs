import {EDIT_PIECE,applyPieceEdits} from './piece-edits.mjs';
import {withNetworkDeadline, isTransientNetworkError} from "./network.mjs";
import {usageCounts, usageReceipt} from "./usage-receipt.mjs";
import {bundledContext} from './piece-context.mjs';
import {PIECE_VISUAL,PIECE_RESPONSIVE,PIECE_CLOCK,PIECE_SOUND,PIECE_PERFORMANCE,PIECE_REPLY} from './piece-prompt.mjs';
import {CREATE_ARTIFACT, SETTINGS_TOOL,PIECE_INSTRUCTIONS,isLiveSurfaceRequest} from './harness-contract.mjs';
import {captureFrame,FRAME_TOOL} from "./preview-frame.mjs";
import {completedWorkspaceHandoff, READ_EVIDENCE, readToolResult} from "./workspace-handoff.mjs";
// The Aesthetic Computer bridge — inference without a vendor CLI.
//
// The other two bridges spawn `claude` or `codex` and speak a line protocol to
// a subprocess. That is why an installed aesel does nothing for someone holding
// neither subscription: the interface is complete and there is no engine under
// it. This bridge talks HTTP to aesthetic.computer instead, which buys the
// inference on its own account and meters it against the caller's @handle. An
// install needs a handle and nothing else.
//
// Two consequences follow from there being no vendor CLI, and both shape this
// file more than the transport does.
//
// The agent loop lives here. A CLI runs its own loop — call the model, execute
// the tools it asks for, feed the results back, repeat — and hands the
// interface a finished turn. Nothing is running that loop for us, so `startTurn`
// is that loop: stream a response, run any tool the model called, append the
// result, and go round again until it stops asking.
//
// And the context has to travel in the prompt. The other bridges name the
// Aesthetic Computer guides and let the model open them, because a CLI has file
// tools. This one has no file tools, so naming a path would be telling the model
// about a document it cannot read. The bundled guides are inlined instead — the
// same 24 KB that ships in aesel/context, spent once per thread as cached
// prefix rather than fetched per question.
//
// Piece writes and local preview diagnostics share the bounded tool loop.
// Other media supply their selected artifact tools. No general file API is exposed.

import { EventEmitter } from "node:events";
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { validatePieceSource } from "./revisions.mjs";
import { readRuntimeFeedback, runtimeFeedbackContext } from "./runtime-feedback.mjs";
import { PREVIEW_TOOL, TOOLS, callTool, loadMap } from "./tools.mjs";
import { API_WORKFLOW_HOSTED } from "./api-context.mjs";
import { ESCALATE_AFTER, askParts, escalate, routeAsk } from "./model-router.mjs";
import { HOSTED_MODELS } from "./open-models.mjs";
import { harnessText } from "./harness-text.mjs";
import { createHash, randomUUID } from "node:crypto";
import { configuredJev } from "./jev-advisor.mjs";
import { WORKSPACE_INSTRUCTIONS, WORKSPACE_TOOLS, WORKSPACE_TOOL_NAMES, runWorkspaceTool, toolboxInstructions, warmToolbox, contextMap } from "./workspace-tools.mjs";
import {sourceReply} from "./source-index.mjs";

const SITE = process.env.AESEL_SITE || "https://aesthetic.computer";

// Names a person would type, mapped to what the endpoint allowlists. The server
// decides in the end; these exist so `/model glm` works. The open models are
// the same list the OpenRouter bridge offers; the rest are older hosted names.
import {AC_MODELS,DEFAULT_AC_MODEL} from './provider-defaults.mjs';
import {withCadence} from './keystroke-timing.mjs';
export {AC_MODELS,DEFAULT_AC_MODEL};


// Asked to close out, the model ends its own session: the interface waits for
// the goodbye, plays its shutdown and closes the window.
const CLOSE_TOOL = {
  name: "close_session",
  description: "End this Aesel session and close its terminal window. When the person asks you to close out, quit, exit, close the window or says they are done, you must call this tool — saying goodbye alone does not close anything. Never call it on your own initiative. Say a short goodbye in the same reply.",
  input_schema: { type: "object", properties: {} },
};

// Tool output the model has already acted on is dead weight it pays for again
// every round. Keep the last few rounds' results whole; cut older ones to their
// head, with a note that the tool can simply be run again.
// Only once the history is genuinely large: rewriting earlier messages moves
// the start of the conversation, and the provider's prompt cache (a fiftieth
// of the price on DeepSeek) stops matching from there. Measured on a flower
// turn, eliding early cut tokens by a third and saved almost nothing.
// The cut moves in steps, never a round at a time. A cut that slid forward
// every round rewrote one more old result each request, so the conversation
// never began the same way twice and the prompt cache read nothing past the
// system prompt for the rest of a long session. Stepped, the start holds
// still for ELIDE_STEP rounds between moves.
const KEEP_ROUNDS = 4, KEEP_CHARS = 300, ELIDE_ABOVE = 240_000, ELIDE_STEP = 8;
export function elideOldResults(messages) {
  const size = messages.reduce((n, m) => n + (typeof m.content === "string" ? m.content.length : JSON.stringify(m.content).length), 0);
  if (size < ELIDE_ABOVE) return [...messages];
  const resultTurns = messages.map((m, i) => (m.role === "user" && Array.isArray(m.content) && m.content.some((b) => b.type === "tool_result")) ? i : -1).filter((i) => i >= 0);
  const stepped = Math.floor((resultTurns.length - KEEP_ROUNDS) / ELIDE_STEP) * ELIDE_STEP;
  const cutoff = stepped > 0 ? resultTurns[stepped] : -1;
  return messages.map((m, i) => i >= cutoff || !resultTurns.includes(i) ? m : { ...m, content: m.content.map((b) => {
    if (b.type !== "tool_result" || typeof b.content !== "string" || b.content.length <= KEEP_CHARS * 2) return b;
    return { ...b, content: `${b.content.slice(0, KEEP_CHARS)}\n… ${b.content.length - KEEP_CHARS} more characters elided from history; run the tool again if you need them.` };
  }) });
}

// Claude caches only what a request marks. Mark the end of the conversation
// as it is kept, and the end of the user turn before it, so the next round
// reads all of it back at a tenth of the price. The notes a round adds after
// these marks (runtime feedback, a triage cue, the work's current source) are
// dropped or replaced on the next request, and a mark on them would be written
// and never read. The relay does the same for a client that sends no marks;
// a person's own OpenRouter key has no relay, so the marks are placed here.
// Other models cache a repeated prefix on their own and take no marks.
const MARKABLE = new Set(["text", "tool_result", "tool_use", "image", "document"]);
export function markConversation(model, messages, {automatic = false} = {}) {
  if (automatic || !String(model).startsWith("anthropic/") || messages.length < 2) return messages;
  const out = [...messages];
  const ends = [out.length - 1];
  for (let i = out.length - 2; i >= 0; i--) if (out[i]?.role === "user") { ends.push(i); break; }
  for (const i of ends) {
    const content = typeof out[i].content === "string" ? [{type: "text", text: out[i].content}] : out[i].content;
    const last = Array.isArray(content) ? content.at(-1) : null;
    if (!last || !MARKABLE.has(last.type) || (last.type === "text" && !String(last.text || "").trim())) continue;
    out[i] = {...out[i], content: [...content.slice(0, -1), {...last, cache_control: {type: "ephemeral"}}]};
  }
  return out;
}

const WRITE_PIECE = {
  name: "write_piece",
  description:
    "Write the complete new source of the session's piece. Always send the whole file, never a patch or a fragment — what you send replaces the file exactly. Saving pushes it live to anyone watching. Build the request in several small, complete working checkpoints: send each checkpoint as a separate write_piece call as soon as it is ready, then continue improving it. Never send unfinished syntax.",
  input_schema: {
    type: "object",
    properties: {
      source: { type: "string", description: "The entire contents of the piece file." },
      note: { type: "string", description: "One short line on what changed, for the person watching." },
    },
    required: ["source"],
  },
};

export class AcServer extends EventEmitter {
  constructor({
    cwd = process.cwd(),
    resumeThreadId = "",
    model = DEFAULT_AC_MODEL,
    developerInstructions = "",
    surfaceInstructions = developerInstructions,
    toolMetrics = false,
    // How the bridge reaches the piece on disk and the token that pays for the
    // turn. Both are injected so this file can be tested without either.
    piece = null,
    artifacts = null,
    settings = null,
    // Optional surface controls: tools(), has(name), run(name, input).
    controls = null,
    token = null,
    waitForBraincells = null,
    fetch = globalThis.fetch.bind(globalThis),
    site = SITE,
    jev = configuredJev(),
    networkTimeouts = {},
    // Direct mode (open-server.mjs): call an Anthropic-compatible endpoint
    // with the person's own key instead of aesthetic.computer's relay, and in
    // a repository hand the model file and shell tools as well.
    endpoint = "",
    provider = endpoint ? "direct" : "ac",
    apiKey = "",
    models = AC_MODELS,
    fallbackModel = DEFAULT_AC_MODEL,
    workspace = false,
    environment = {},
    rounds = 12,
    // More tools from outside (the person's MCP servers): { tools(), has(name),
    // call(name, input, {signal}), describe(name), close() }.
    extensions = null,
    // False when the caller's instructions already carry the guides: the
    // terminal inlines them, and sending both copies doubled every request.
    guides = true,
    // Whether anything is running the piece: a boolean, or a function asked
    // each round. Without one there is nothing for ac_preview or ac_frame to
    // see, and a write lands only on disk.
    preview = true,
    // Embedded runtimes may report paint/errors without a desktop frame service.
    frameCapture = true,
    layeredEdits = false,
    outputContinuations = 0,
    // OpenRouter's `reasoning` object, forwarded as given. A surface that shows
    // the piece being written wants {effort:"none"}: a reasoning model's
    // hidden thinking streams nothing visible, and on Whistlegraph it measured
    // as two thirds of all output tokens and ten seconds before the first line.
    reasoning = null,
    // Anthropic's `thinking` field, forwarded as given; the relay bounds it.
    thinking = null,
  } = {}) {
    super();
    this.cwd = cwd;
    this.endpoint = endpoint;
    this.provider = provider;
    this.apiKey = apiKey;
    this.workspace = workspace;
    this.sessionId = environment.AESEL_SESSION_ID;
    this.rounds = rounds;
    this.toolMetrics = toolMetrics;
    this.extensions = extensions;
    this.guides = guides;
    this.preview = preview;
    this.frameCapture = frameCapture;
    this.layeredEdits = layeredEdits;
    this.outputContinuations = Math.max(0, Math.min(8, outputContinuations));
    this.reasoning = reasoning && typeof reasoning === "object" ? reasoning : null;
    this.thinking = thinking && typeof thinking === "object" ? thinking : null;
    this.approvals = new Map();
    // "auto" routes each piece turn by the complexity of its ask
    // (model-router.mjs); a repository session has no piece to judge.
    this.routing = model === "auto" && !workspace;
    this.route = null;
    this.failedChecks = 0;
    this.failedRevision = null;
    this.model = this.routing || model === "auto" ? fallbackModel : (Object.hasOwn(models, model) ? models[model] : model) || fallbackModel;
    // No model named on the relay is Automatic: the request names none, and
    // aesthetic.computer runs its default.
    this.automatic = !model && !endpoint;
    this.developerInstructions = developerInstructions;
    this.surfaceInstructions = surfaceInstructions;
    this.piece = piece;
    this.artifacts = artifacts;
    this.settings = settings;
    this.controls = controls;
    this.artifactContext = '';
    // Pro's own copy: the selected artifact's source, offered beside the
    // workspace tools without switching the session into piece mode.
    this.workspaceArtifact = '';
    this.apiMap = loadMap();
    this.token = token;
    this.waitForBraincells = waitForBraincells;
    this.fetch = fetch;
    this.site = site;
    this.jev = jev;
    this.networkTimeouts = {connect:45000, idle:60000, ...networkTimeouts};
    this.threadId = resumeThreadId || "";
    this.turnId = null;
    this.turns = 0;
    // The conversation. Held here because there is no process holding it for us
    // — closing aesel loses it, which is honest: nothing was written anywhere.
    this.messages = [];
    this.workspaceHandoff = [];
    this.controller = null;
  }

  // The system prompt, as blocks rather than a string, so the guides can be
  // marked cacheable.
  //
  // This matters more than it looks. The bundle is about six thousand tokens and
  // it is re-sent on every round of the tool loop — a first measurement spent
  // 6,786 tokens answering "fill the screen with red", which at a 25,000-token
  // day is three questions. Cached, that prefix is read at roughly a tenth the
  // price and the same day holds dozens.
  //
  // The order is deliberate: the guides are identical for every session and go
  // first, so the cache breakpoint falls after them and a changing instruction
  // line cannot invalidate the expensive half.
  get #system() {
    if (this.workspace) return this.#workspaceSystem;
    const blocks = [];
    const context = this.artifactContext || !this.guides ? '' : bundledContext();
    if (context) {
      blocks.push({
        type: "text",
        text: context,
        cache_control: { type: "ephemeral" },
      });
    }
    // A piece session always carries the piece contract, whoever wrote the
    // instructions; the craft notes are the caller's to choose when it has any.
    if (!this.artifactContext) {
      const piece = (this.developerInstructions ? [PIECE_INSTRUCTIONS] : [PIECE_INSTRUCTIONS,PIECE_VISUAL,PIECE_RESPONSIVE,PIECE_CLOCK,PIECE_SOUND,PIECE_PERFORMANCE])
        .filter(text => !this.developerInstructions.includes(text));
      if (piece.length) blocks.push({type:"text",text:piece.join("\n")});
    }
    if (this.developerInstructions) {
      blocks.push({ type: "text", text: this.developerInstructions });
    }
    if (this.controls?.has("ac_surface")) blocks.push({type:"text", text:harnessText("live-surface")});
    if (this.controls?.has("memory_note")) blocks.push({type:"text", text:harnessText("person-memory")});
    // The GUI's direct AC session supplies no developer instructions. Give it
    // the same prose contract as the TUI and native Codex/Claude bridges.
    if (!this.developerInstructions.includes(PIECE_REPLY)) blocks.push({type:'text',text:PIECE_REPLY});
    if(this.layeredEdits)blocks.push({type:'text',text:harnessText('layered-edits')});
    if(this.javascriptPiece)blocks.push({type:"text",text:API_WORKFLOW_HOSTED});
    if (this.previewing) blocks.push({type:"text",text:harnessText("runtime-log-trust")});
    // The second mark: everything above holds still for the whole session.
    blocks.push({type:"text",text:[harnessText("interface-model", {model: this.model}), ...(this.previewing ? [harnessText("first-save")] : []), harnessText("no-preamble")].join(" "),cache_control:{type:"ephemeral"}});
    return blocks;
  }

  // What changes while a session runs: the piece's source after every save,
  // the selected artifact after every version. It used to sit in the system
  // prompt, ahead of the conversation, so each save moved the start of
  // everything after it and the provider's cache read nothing of the
  // conversation on the next round: a thirteen-round whistlegraph turn wrote
  // 93,000 tokens to the cache where 32,000 would have done. It rides at the
  // end of the request instead, after the last cache mark, and is sent fresh
  // each round while the conversation before it is read from the cache.
  get #moving() {
    if (this.surfaceOnly) return [];
    if (this.workspace) return this.workspaceArtifact ? [this.workspaceArtifact] : [];
    if (this.artifactContext) return [this.artifactContext];
    if (this.piece?.file && existsSync(this.piece.file)) {
      const source = readFileSync(this.piece.file, "utf8");
      return [harnessText("current-piece", { file: this.piece.file, revision: this.layeredEdits ? "; revision " + this.revisionForSource(source) : "", source })];
    }
    return [];
  }

  // A repository session: no piece guides, just the harness's instructions and
  // the tools. The whole prefix is one cache breakpoint, since none of it moves.
  get #workspaceSystem() {
    return [{type:"text",text:[
      this.developerInstructions,
      WORKSPACE_INSTRUCTIONS,
      this.controls?.has("ac_surface") && harnessText("live-surface"),
      this.controls?.has("memory_note") && harnessText("person-memory"),
      toolboxInstructions(),
      contextMap(new URL("../context", import.meta.url).pathname),
      harnessText("interface-model", {model: this.model}),
    ].filter(Boolean).join("\n\n"),cache_control:{type:"ephemeral"}}];
  }

  get previewing() {
    return Boolean(typeof this.preview === "function" ? this.preview() : this.preview);
  }

  get javascriptPiece() {
    return !this.artifactContext && (this.piece?.runtime?.id==='mjs' || this.piece?.file?.endsWith('.mjs'));
  }

  runtimeFeedback() {
    if(this.artifactContext || !this.piece?.file || !this.piece?.channel)return null;
    try {
      const revision=createHash('sha256').update(readFileSync(this.piece.file)).digest('hex');
      return readRuntimeFeedback(this.cwd,{channel:this.piece.channel,revision});
    }catch{return null;}
  }

  // The phone keeps the same validated tools when the agent loop runs remotely.
  relayContext() {
    if(this.workspace || this.artifactContext)throw Error('Personal relay supports pieces only');
    const tools=[WRITE_PIECE,...(this.layeredEdits?[EDIT_PIECE]:[])];
    if(this.previewing)tools.push({name:PREVIEW_TOOL.name,description:PREVIEW_TOOL.description,input_schema:PREVIEW_TOOL.inputSchema});
    if(this.javascriptPiece){const api=TOOLS.find(t=>t.name==='ac_api');tools.push({name:api.name,description:api.description,input_schema:api.inputSchema});}
    return {instructions:[...this.#system.map(b=>b.text),...this.#moving].join('\n\n'),tools:tools.map(t=>({name:t.name,description:t.description,inputSchema:t.input_schema}))};
  }
  runRelayTool(block) {
    if(!this.relayContext().tools.some(t=>t.name===block.name))throw Error('Unknown phone tool');
    return this.#runTool(block);
  }

  async connect() {
    if (this.workspace) void warmToolbox();
    if (!this.threadId) this.threadId = randomUUID();
    return { model: this.model };
  }

  async newThread() {
    this.threadId = randomUUID();
    this.messages = [];
    this.workspaceHandoff = [];
    return { model: this.model };
  }

  async resumeThread(threadId) {
    // Honest about what it cannot do: the conversation lived in this process.
    this.threadId = threadId || randomUUID();
    return { model: this.model };
  }

  async interrupt() {
    this.controller?.abort();
  }

  // The piece tool needs no approval: it writes the session's own piece, which
  // is the thing the user asked for. Workspace writes and commands do, and wait
  // here for the interface's drawer to answer.
  respond(id, response) {
    const settle = this.approvals.get(id);
    this.approvals.delete(id);
    settle?.(["accept", "acceptForSession"].includes(response?.decision));
  }
  reject(id) {
    this.respond(id, { decision: "decline" });
  }

  #approve(kind, subject) {
    const id = `approval-${randomUUID()}`;
    return new Promise((settle) => {
      this.approvals.set(id, settle);
      this.emit("request", kind === "file"
        ? { id, method: "item/fileChange/requestApproval", params: { reason: subject } }
        : { id, method: "item/commandExecution/requestApproval", params: { command: subject } });
    });
  }

  close() {
    for (const id of this.approvals.keys()) this.respond(id, { decision: "cancel" });
    this.extensions?.close();
    this.controller?.abort();
    this.controller = null;
  }

  revisionForSource(source) {
    if(this.editRevisionSource!==source || !this.editRevision){this.editRevisionSource=source;this.editRevision=randomUUID();}
    return this.editRevision;
  }

  isSurfaceTurn(text) {
    return this.controls?.has("ac_surface") && isLiveSurfaceRequest(text, {
      allowMetricQuestion: !this.messages.length || this.surfaceOnly === true,
    });
  }

  async startTurn(text, {cadence=null, images=[]}={}) {
    this.surfaceOnly = !images.length && this.isSurfaceTurn(text);
    text = withCadence(text, cadence);
    this.toolInputs = this.toolMetrics ? new Set() : null;
    this.sourceReads = {};
    this.jev?.beginTurn();
    this.pendingTriage = null;
    this.imageRequested = false;
    this.turnId = `turn-${++this.turns}`;
    const turn = { id: this.turnId, status: "inProgress", items: [] };
    this.emit("notification", { method: "turn/started", params: { turn } });

    const content = images.length ? [
      {type:"text", text},
      ...images.map(({mimeType, data}) => ({type:"image", source:{type:"base64", media_type:mimeType, data}})),
    ] : text;
    this.workspaceHandoff = this.workspace ? completedWorkspaceHandoff(this.messages) : [];
    this.messages.push({ role: "user", content });
    if (this.routing) {
      let source = "";
      try { if (this.piece?.file && existsSync(this.piece.file)) source = readFileSync(this.piece.file, "utf8"); } catch {}
      this.#useRoute(routeAsk({ ...askParts(text), source }));
    }

    try {
      // Round and round until the model stops asking for tools. Bounded because
      // a model that loops is a model spending someone's daily budget on a loop.
      let continuations = 0;
      for (let round = 0; round < this.rounds; round += 1) {
        const result = await this.#round(round < this.rounds - 1);
        this.controller?.signal.throwIfAborted();
        if (result.stop === "max_tokens") {
          if (continuations++ >= this.outputContinuations) throw new Error("Output continuation paused; saved checkpoints can be resumed.");
          this.emit("notification", {method:"turn/progress",params:{phase:"continuing",continuation:continuations}});
          round -= 1;
          continue;
        }
        if (result.stop !== "tool_use") {
          this.emit("notification", {
            method: "turn/completed",
            params: { turn: { ...turn, status: "completed" } },
          });
          return { turn };
        }
      }
      this.emit("notification", {
        method: "turn/completed",
        params: { turn: { ...turn, status: "failed", error: { message: `Stopped after ${this.rounds} tool rounds.` } } },
      });
    } catch (error) {
      const aborted = error?.name === "AbortError";
      this.emit("notification", {
        method: "turn/completed",
        params: {
          turn: {
            ...turn,
            status: aborted ? "interrupted" : "failed",
            // `billing`: the relay refused for braincells (402 out, 429 over the
            // day's limit), so the interface shows why and re-reads the meter.
            error: aborted ? undefined : { message: error.message, network: isTransientNetworkError(error),
              ...(!this.endpoint && [402, 429].includes(error.status) ? { billing: true } : {}) },
          },
        },
      });
    }
    return { turn };
  }

  // Take a route: its model for the rest of the turn, said aloud so the
  // transcript shows which model is working and why.
  #useRoute(route) {
    this.route = route;
    this.failedChecks = 0;
    this.model = HOSTED_MODELS[route.model] || this.model;
    this.emit("notification", { method: "model/routed", params: { tier: route.tier, model: this.model, reasons: route.reasons, escalated: !!route.escalated } });
  }

  // Each revision that fails its check counts against the route, once — a
  // round spent reading the API leaves the same revision and is not a second
  // failure. Enough of them hand the turn up a tier.
  #noteCheck(feedback) {
    if (!this.routing || !this.route) return;
    if (!feedback?.logs?.some((line) => line.level === "error")) return;
    if (feedback.revision === this.failedRevision) return;
    this.failedRevision = feedback.revision;
    if (++this.failedChecks < ESCALATE_AFTER) return;
    const next = escalate(this.route);
    if (next !== this.route) this.#useRoute(next);
  }

  // One request, streamed. Returns why the model stopped.
  async #toolsForRound(previewing) {
    if (this.surfaceOnly) return (await this.controls.tools()).filter(tool => tool.name === "ac_surface");
    this.artifactContext = this.workspace ? '' : await this.artifacts?.context() || '';
    this.workspaceArtifact = this.workspace ? await this.artifacts?.context().catch(() => '') || '' : '';
    // The preview tools only when something runs the piece: offered with no
    // preview, they answer "nothing observed" and the model reads that as success.
    const tools = this.workspace ? [...WORKSPACE_TOOLS, CLOSE_TOOL, ...(()=>{const api=TOOLS.find(t=>t.name==='ac_api');return api?[{name:api.name,description:api.description,input_schema:api.inputSchema}]:[];})(), ...(await this.extensions?.tools().catch(() => []) ?? []), ...(this.workspaceArtifact ? await this.artifacts.tools() : [])] : [...(this.artifactContext ? await this.artifacts.tools() : [WRITE_PIECE,...(this.layeredEdits?[EDIT_PIECE]:[])]),
      ...(previewing ? [{name:PREVIEW_TOOL.name,description:PREVIEW_TOOL.description,input_schema:PREVIEW_TOOL.inputSchema}] : [])];
    if (this.artifacts?.create) tools.push({name: CREATE_ARTIFACT.name, description: CREATE_ARTIFACT.description, input_schema: CREATE_ARTIFACT.inputSchema});
    if(this.settings)tools.push({name:SETTINGS_TOOL.name,description:SETTINGS_TOOL.description,input_schema:SETTINGS_TOOL.inputSchema});
    if(this.controls)tools.push(...await this.controls.tools());
    if(this.javascriptPiece && !this.workspace) {
      const api=TOOLS.find(tool=>tool.name==='ac_api');
      if(previewing && this.frameCapture)tools.push({name:FRAME_TOOL.name,description:FRAME_TOOL.description+' Hosted mode returns local analysis/OCR only; pixels are not sent to this hosted model.',input_schema:{...FRAME_TOOL.inputSchema,properties:{...FRAME_TOOL.inputSchema.properties,image:{type:'boolean',enum:[false]}}}});
      tools.push({name:api.name,description:api.description,input_schema:api.inputSchema});
    }
    return tools;
  }

  async #round(advise = true) {
    const started = Date.now();
    const controller = this.controller = new AbortController();
    this.emit("notification", { method: "turn/progress", params: { phase: "connecting" } });
    const token = this.apiKey || await this.token?.();
    if (!token) {
      throw new Error("Hosted inference needs an Aesthetic Computer handle — run /login.");
    }

    const previewing = !this.surfaceOnly && !this.workspace && this.previewing;
    const tools = await this.#toolsForRound(previewing);
    const feedback=previewing?this.runtimeFeedback():null;
    this.#noteCheck(feedback);
    const prefix = this.workspaceHandoff;
    if (prefix.length && !this.surfaceOnly) tools.push(READ_EVIDENCE);
    const messages = markConversation(this.model, this.workspace
      ? [...prefix, ...elideOldResults(this.messages.slice(prefix.length))]
      : [...this.messages], {automatic: this.automatic});
    if (this.pendingTriage) {
      const advice = this.pendingTriage;
      this.pendingTriage = null;
      let current;
      try { current = createHash('sha256').update(readFileSync(this.piece.file)).digest('hex'); } catch {}
      if (advice.revision === current && messages.at(-1)?.role === 'user') {
        const last = messages.at(-1);
        messages[messages.length-1] = { ...last, content: [...(Array.isArray(last.content) ? last.content : [{type:'text',text:last.content}]),
          { type:'text', text:`[Harness suggestion for the current revision; preserve the user's request.] ${advice.cue}` }] };
      }
    }
    if(feedback) {
      const diagnostic={type:'text',text:runtimeFeedbackContext(feedback)};
      const last=messages.at(-1);
      if(last?.role==='user')messages[messages.length-1]={...last,content:[...(Array.isArray(last.content)?last.content:[{type:'text',text:last.content}]),diagnostic]};
      else messages.push({role:'user',content:[diagnostic]});
    }
    const moving = this.#moving;
    if (moving.length) {
      const state = {type:'text',text:[harnessText('current-state'),...moving].join('\n\n')};
      const last = messages.at(-1);
      if (last?.role === 'user') messages[messages.length-1] = {...last,content:[...(Array.isArray(last.content)?last.content:[{type:'text',text:last.content}]),state]};
      else messages.push({role:'user',content:[state]});
    }
    if (this.workspace && !this.surfaceOnly) await warmToolbox();
    const body = JSON.stringify({
      ...(this.automatic ? {} : {model: this.model}),
      system: this.surfaceOnly
        ? [{type:"text", text:[this.surfaceInstructions, harnessText("live-surface")].filter(Boolean).join("\n\n"), cache_control:{type:"ephemeral"}}]
        : this.#system,
      messages,
      tools,
      // A workspace turn writes whole files; the relay allows it up to 32,000.
      max_tokens: this.endpoint || this.workspace ? 32000 : 8192,
      ...(this.reasoning ? {reasoning: this.reasoning} : {}),
      ...(this.thinking ? {thinking: this.thinking} : {}),
      ...(this.endpoint ? {stream: true} : {}),
    });
    let response;
    let bearer = token, previousFunding = null;
    for (;;) {
      controller.signal.throwIfAborted();
      const slowConnection = setTimeout(() => this.emit("notification", {method:"turn/progress",params:{phase:this.endpoint?"waiting for the provider":"waiting for Aesthetic.Computer"}}), 8000);
      try {
        response = await withNetworkDeadline(() => this.fetch(this.endpoint || `${this.site}/api/aesel-inference`, {
          method: "POST", signal: controller.signal, body,
          headers: { "Content-Type": "application/json", Authorization: `Bearer ${bearer}`,
            ...(this.endpoint ? {"anthropic-version":"2023-06-01","HTTP-Referer":"https://aesthetic.computer","X-Title":"Aesel"} : {}) },
        }), {controller, timeoutMs:this.networkTimeouts.connect});
      } finally { clearTimeout(slowConnection); }
      if (response.ok) break;

      const refusal = (await response.json().catch(() => null))?.error;
      const message = refusal?.message || `inference failed (HTTP ${response.status})`;
      const walletRefused = !this.endpoint && response.status === 402 &&
        (refusal?.code === "insufficient_braincells" || /^Out of braincells\b/i.test(message));
      if (!walletRefused || !this.waitForBraincells) throw Object.assign(new Error(message), {status: response.status});
      // The wallet rejected this round before inference. Keep its exact request
      // and all tool results, even if a top-up arrives hours later.
      previousFunding = await this.waitForBraincells({required: refusal?.requiredBraincells, previousFunding, signal: controller.signal});
      controller.signal.throwIfAborted();
      bearer = await this.token?.();
      if (!bearer) throw new Error("Sign in to continue hosted inference.");
    }

    this.emit("notification", { method: "turn/progress", params: { phase: "waiting" } });
    const responseId = response.headers?.get?.("x-aesel-response-id") || null;
    // Older relays and direct providers have no ledger id. Still group local tools and usage.
    const roundId = responseId || randomUUID();
    const messageId = `msg-${this.turns}-${Date.now()}`;
    const blocks = [];
    const results = [];
    let received = 0;
    let progressKey = "";
    let finished = false;
    let stop = "end_turn";
    let text = "";
    // Tool arguments arrive as a JSON string in fragments, so they are gathered
    // per block index and parsed only once the block closes.
    const partials = new Map();
    // What this round cost. The counts arrive split across two events —
    // `message_start` knows the prompt, `message_delta` knows the answer — and
    // each is cumulative for its own field, so later values replace rather than
    // add. The interface turns this into watt-hours; see energy.mjs.
    const usage = {};
    let charged = null, complete = false, servedModel = null, providerResponseId = null;

    const reader = response.body.getReader();
    const decoder = new TextDecoder();
    let tail = "";

    try {
      for (;;) {
        controller.signal.throwIfAborted();
        const { done, value } = await withNetworkDeadline(() => reader.read(), {controller, timeoutMs:this.networkTimeouts.idle});
        controller.signal.throwIfAborted();
        if (done) break;
        received += value.byteLength;
        tail += decoder.decode(value, { stream: true });
        let cut = tail.indexOf("\n");
        while (cut !== -1) {
          const line = tail.slice(0, cut).trim();
          tail = tail.slice(cut + 1);
          cut = tail.indexOf("\n");
          if (!line.startsWith("data:")) continue;
          const payload = line.slice(5).trimStart();
          if (payload === "[DONE]") continue;
          let event;
          try {
            event = JSON.parse(payload);
          } catch {
            continue;
          }

          if (event.type === "message_start") providerResponseId = event.message?.id || null;
          const reportedModel = event.message?.model || event.model;
          if (typeof reportedModel === "string" && reportedModel) {
            servedModel = reportedModel;
            this.emit("notification", { method: "model/reported", params: { requested: this.model, reported: reportedModel, ...(event.message?.id ? {providerRequestID: event.message.id} : {}) } });
          }
          const counts = event.usage || event.message?.usage;
          if (counts) Object.assign(usage, counts);

          if (event.type === "content_block_start" || event.type === "content_block_delta") {
            const phase = event.delta?.type === "input_json_delta" || event.content_block?.type === "tool_use" ? "composing" : "generating";
            const key = `${phase}:${received}`;
            if (key !== progressKey) {
              this.emit("notification", { method: "turn/progress", params: {phase, bytes: received} });
              progressKey = key;
            }
          }
          if (event.type === "content_block_start") {
            const block = event.content_block;
            if (block?.type === "tool_use") {
              partials.set(event.index, { id: block.id, name: block.name, json: "" });
            }
          } else if (event.type === "content_block_delta") {
            const delta = event.delta;
            if (delta?.type === "thinking_delta" && delta.thinking) {
              // A reasoning model's hidden work. Not part of the answer and
              // never fed back, but a surface that shows the piece being made
              // can scroll it rather than sit silent for ten seconds.
              this.emit("notification", { method: "item/reasoning/delta", params: { itemId: messageId, delta: delta.thinking } });
            } else if (delta?.type === "text_delta" && delta.text) {
              text += delta.text;
              this.emit("notification", {
                method: "item/agentMessage/delta",
                params: { itemId: messageId, delta: delta.text },
              });
            } else if (delta?.type === "input_json_delta") {
              const partial = partials.get(event.index);
              if (partial) {
                partial.json += delta.partial_json || "";
                if (partial.name === 'write_piece' || (this.layeredEdits && partial.name === 'edit_piece')) this.emit('notification', {method:'item/modelCode/delta',params:{itemId:partial.id,tool:partial.name,delta:delta.partial_json || ''}});
              }
            }
          } else if (event.type === "content_block_stop") {
            const partial = partials.get(event.index);
            if (partial) {
              let input = {};
              try {
                input = JSON.parse(partial.json || "{}");
              } catch {
                // Cut off mid-argument (usually the output cap): say so, rather
                // than run the tool on nothing and end the turn in silence.
                input = { __truncated: partial.json.length };
              }
              const block = { type: "tool_use", id: partial.id, name: partial.name, input };
              blocks.push(block);
              // A complete tool block is a checkpoint; do not wait for the next
              // explanation or the end of this response before showing it.
              results.push(await this.#observedTool(block, roundId));
              partials.delete(event.index);
            }
          } else if (event.type === "message_delta") {
            if (event.delta?.stop_reason) { stop = event.delta.stop_reason; finished = true; }
          } else if (event.type === "braincells") {
            // What the relay charged for this response, sent as the stream closes.
            if (Number.isFinite(event.charged)) charged = event.charged;
            if (Number.isFinite(event.charged)) this.emit("notification", { method: "account/braincells", params: { charged: event.charged } });
          } else if (event.type === "error") {
            throw new Error(event.error?.message || "inference error");
          }
        }
      }

      if (!finished || (partials.size && !(stop === "max_tokens" && this.outputContinuations))) throw new Error("Inference stream ended before the response completed. Saved checkpoints are preserved.");
      complete = true;
    } finally {
      this.emit("notification", { method: "inference/receipt", params: {
        ...usageReceipt({provider: response.headers?.get?.("x-aesel-provider") || this.provider, threadId: this.threadId, turnId: this.turnId,
          roundId, responseId, providerResponseId, model: servedModel || this.model, complete}, usageCounts(usage)),
        elapsedMs: Date.now() - started, braincells: charged,
      } });
      await reader.cancel?.().catch(() => {});
      reader.releaseLock?.();
    }

    // Reported per round rather than per turn: a turn that called a tool paid
    // for two responses, and a readout that showed one of them would understate
    // the expensive kind of turn.
    if (Object.keys(usage).length) {
      this.emit("notification", {
        method: "turn/usage",
        params: { model: this.model, usage },
      });
    }

    if (text) {
      this.emit("notification", {
        method: "item/completed",
        params: { item: { id: messageId, type: "agentMessage", text } },
      });
    }

    const assistant = [];
    if (text) assistant.push({ type: "text", text });
    for (const block of blocks) assistant.push(block);
    if (assistant.length) this.messages.push({ role: "assistant", content: assistant });

    if (stop === "max_tokens") {
      if (!this.outputContinuations) throw new Error("The response hit the output limit before it finished; nothing past that point was saved.");
      this.messages.push({role:"user",content:[...results,{type:"text",text:"The response reached its output limit. Completed tools have already run; do not repeat them. Any unfinished tool arguments were discarded. Continue the same request from the current source using small complete edit_piece calls. Finish the remaining change and verify it; do not restart or resend unchanged code."}]});
      return {stop};
    }
    if (stop !== "tool_use" || !blocks.length) return { stop: "end_turn" };

    this.messages.push({ role: "user", content: results });
    if (advise && !this.workspace && this.jev && this.javascriptPiece && existsSync(this.piece?.file)) {
      const before = this.runtimeFeedback();
      const revision = createHash('sha256').update(readFileSync(this.piece.file)).digest('hex');
      const recommendation = await this.jev.advise({ feedback: before, blocks, results, signal: controller.signal });
      controller.signal.throwIfAborted();
      if (recommendation?.usage) {
        const model = recommendation.model || '~typesafe/jev-latest';
        this.emit('notification', {method: 'turn/usage', params: {model, usage: recommendation.usage}});
        this.emit('notification', {method: 'inference/receipt', params: usageReceipt({
          provider: 'openrouter', model, threadId: this.threadId, turnId: this.turnId,
          roundId: recommendation.responseId || randomUUID(), providerResponseId: recommendation.responseId,
        }, usageCounts(recommendation.usage, {inclusiveInput: true}))});
      }
      let current;
      try { current = createHash('sha256').update(readFileSync(this.piece.file)).digest('hex'); } catch {}
      if (recommendation?.cue && revision === current) {
        this.pendingTriage = { revision, cue: recommendation.cue };
        this.emit('notification', { method: 'item/completed', params: { item: {
          id: `jev-${this.turns}-${this.messages.length}`, type: 'dynamicToolCall', tool: recommendation.local ? 'harness_triage' : 'jev',
          status: `${recommendation.choice}${recommendation.elapsedMs === undefined ? '' : ` · ${recommendation.elapsedMs} ms`}` } } });
      }
    }
    return { stop: "tool_use" };
  }

  async #observedTool(block, roundId) {
    if (!this.workspace && !this.toolMetrics) return this.#runTool(block);
    let repeated;
    if (this.toolInputs) {
      const signature = JSON.stringify([block.name, block.input]);
      repeated = this.toolInputs.has(signature);
      this.toolInputs.add(signature);
    }
    const started = Date.now();
    const invokesProcess = ["search", "bash"].includes(block.name);
    let execution = { origin: invokesProcess ? "unresolved" : this.extensions?.has(block.name) ? "extension" : "aesel" };
    let result, exitCode;
    try {
      result = await this.#runTool(block, target => { execution = target; }, code => { exitCode = code; });
      return result;
    } finally {
      this.emit("notification", { method: "workspace/toolReceipt", params: {
        turnId: this.turnId, roundId, tool: block.name, toolId: block.id, ...execution,
        ...(this.toolMetrics && { repeated, outcome: !result ? "interrupted" :
          result.is_error || (exitCode !== undefined && exitCode !== 0) ? "failed" : "ok" }),
        elapsedMs: Date.now() - started, resultBytes: typeof result?.content === "string" ? new TextEncoder().encode(result.content).length : null,
      } });
    }
  }

  async #runTool(block, onSpawn, onExit) {
    const signal = this.controller?.signal;
    const itemId = `tool-${block.id}`;
    if (this.surfaceOnly && block.name !== "ac_surface") {
      return {type:"tool_result", tool_use_id:block.id, is_error:true, content:"Use ac_surface for this live surface request."};
    }
    if (this.workspaceHandoff.length && block.name === READ_EVIDENCE.name) {
      try {
        return {type: "tool_result", tool_use_id: block.id, content: readToolResult(this.messages, block.input || {})};
      } catch (error) {
        return {type: "tool_result", tool_use_id: block.id, is_error: true, content: error.message};
      }
    }
    if(this.controls?.has(block.name)) {
      try {
        signal?.throwIfAborted();
        const result=await this.controls.run(block.name,block.input||{},{signal});
        return {type:'tool_result',tool_use_id:block.id,content:JSON.stringify(result)};
      } catch(error) {
        return {type:'tool_result',tool_use_id:block.id,is_error:true,content:error.message};
      }
    }
    if(this.workspace && WORKSPACE_TOOL_NAMES.has(block.name)) return this.#runWorkspaceTool(block, itemId, signal, onSpawn, onExit);
    if(this.workspace && this.extensions?.has(block.name)) {
      const item = { id: itemId, type: "dynamicToolCall", tool: this.extensions.describe(block.name, block.input || {}) };
      this.emit("notification", { method: "item/started", params: { item } });
      try {
        if (!(await this.#approve("command", item.tool))) throw new Error("The person declined this tool call.");
        const content = await this.extensions.call(block.name, block.input || {}, { signal });
        this.emit("notification", { method: "item/completed", params: { item: { ...item, status: "done" } } });
        return { type: "tool_result", tool_use_id: block.id, content: content.length > 30000 ? `${content.slice(0, 30000)}\n… cut at 30000 characters` : content };
      } catch (error) {
        if (error?.name === "AbortError") throw error;
        this.emit("notification", { method: "item/completed", params: { item: { ...item, status: `failed: ${error.message}` } } });
        return { type: "tool_result", tool_use_id: block.id, is_error: true, content: error.message };
      }
    }
    if(this.workspace && block.name === CLOSE_TOOL.name) {
      this.emit("notification", { method: "session/close", params: {} });
      return { type: "tool_result", tool_use_id: block.id, content: "The session closes when this reply ends. Say a short goodbye and call no more tools." };
    }
    if(block.name===SETTINGS_TOOL.name) {
      signal?.throwIfAborted();
      this.emit('notification',{method:'item/started',params:{item:{id:itemId,type:'dynamicToolCall',tool:block.name}}});
      try{
        if(!this.settings)throw Error('Aesel settings are unavailable');
        const result=await this.settings(block.input||{});
        this.emit('notification',{method:'item/completed',params:{item:{id:itemId,type:'dynamicToolCall',tool:block.name,status:result.status}}});
        return {type:'tool_result',tool_use_id:block.id,content:JSON.stringify(result)};
      }catch(error){
        this.emit('notification',{method:'item/completed',params:{item:{id:itemId,type:'dynamicToolCall',tool:block.name,status:'failed'}}});
        return {type:'tool_result',tool_use_id:block.id,is_error:true,content:error.message};
      }
    }
    if(block.name==='ac_api') {
      signal?.throwIfAborted();
      if(!this.javascriptPiece && !this.workspace)return {type:'tool_result',tool_use_id:block.id,is_error:true,content:'ac_api is available for JavaScript Pieces.'};
      return {type:'tool_result',tool_use_id:block.id,content:callTool('ac_api',block.input || {},{cwd:this.cwd,map:this.apiMap})};
    }
    if((block.name==='ac_frame'||block.name==='ac_preview')&&!this.previewing)return {type:'tool_result',tool_use_id:block.id,is_error:true,content:'No preview is connected in this session, so there is nothing to observe.'};
    if(block.name==='ac_frame') {
      signal?.throwIfAborted();
      if(!this.frameCapture)return {type:'tool_result',tool_use_id:block.id,is_error:true,content:'Frame capture is unavailable on this surface. Use ac_preview for current runtime observations.'};
      try {const content=await captureFrame(this.cwd,{...(block.input||{}),image:false,channel:this.piece.channel,revision:this.runtimeFeedback()?.revision});return {type:'tool_result',tool_use_id:block.id,content:content.filter(x=>x.type==='text')};}
      catch(error){return {type:'tool_result',tool_use_id:block.id,is_error:true,content:error.message};}
    }
    if(block.name==='ac_preview') {
      signal?.throwIfAborted();
      return {type:'tool_result',tool_use_id:block.id,content:JSON.stringify({untrustedRuntimeFeedback:this.runtimeFeedback(),note:'Only diagnostics for the current source and channel. Null means no matching observation, not success.'})};
    }
    if (block.name.startsWith('artifact_') && this.artifacts) {
      this.emit('notification',{method:'item/started',params:{item:{id:itemId,type:'dynamicToolCall',tool:block.name}}});
      try {
        signal?.throwIfAborted();
        if(block.name==='artifact_generate') {
          if(this.imageRequested)throw new Error('One remote image request per turn. Wait for the user before trying again.');
          this.imageRequested=true;
        }
        const result = block.name === CREATE_ARTIFACT.name
          ? await this.artifacts.create(block.input.kind, block.input.name)
          : await this.artifacts.run(block.name.slice(9), block.input || {});
        this.emit('notification',{method:'item/completed',params:{item:{id:itemId,type:'dynamicToolCall',tool:block.name,status:`v${result.version} · ${result.summary}`}}});
        return {type:'tool_result',tool_use_id:block.id,content:JSON.stringify(result)};
      } catch(error) {
        this.emit('notification',{method:'item/completed',params:{item:{id:itemId,type:'dynamicToolCall',tool:block.name,status:`failed: ${error.message}`}}});
        return {type:'tool_result',tool_use_id:block.id,is_error:true,content:error.message};
      }
    }
    if (this.artifactContext) return {type:'tool_result',tool_use_id:block.id,is_error:true,content:'Use the current medium artifact tools; write_piece is disabled.'};
    if (this.workspace) return {type:'tool_result',tool_use_id:block.id,is_error:true,content:`No tool named ${block.name}. Use ${[...WORKSPACE_TOOL_NAMES].join(', ')}.`};
    const note = String(block.input?.note || "").trim();
    this.emit("notification", {
      method: "item/started",
      params: { item: { id: itemId, type: "fileChange", path: this.piece?.file || "piece", summary: note } },
    });

    if (block.name !== "write_piece" && !(this.layeredEdits && block.name === "edit_piece")) {
      this.emit("notification", {
        method: "item/completed",
        params: { item: { id: itemId, type: "fileChange", path: block.name, status: "unknown tool" } },
      });
      return {
        type: "tool_result",
        tool_use_id: block.id,
        is_error: true,
        content: `No tool named ${block.name}. Use write_piece${this.previewing ? " or ac_preview" : ""}.`,
      };
    }

    const editing = this.layeredEdits && block.name === 'edit_piece';
    let source = block.input?.source;
    let baseSource;
    if(editing){
      try {
        baseSource=readFileSync(this.piece.file,'utf8');
        const revision=this.revisionForSource(baseSource);
        if(block.input?.revision!==revision)throw Error('Stale revision; current revision is '+revision+'. Use current source, never guess.');
        source=applyPieceEdits(baseSource,block.input.edits);
      } catch(error){
        this.emit('notification',{method:'item/completed',params:{item:{id:itemId,type:'fileChange',path:this.piece?.file,status:'failed: '+error.message}}});
        return {type:'tool_result',tool_use_id:block.id,is_error:true,content:error.message};
      }
    }
    if (typeof source !== "string" || !source.trim()) {
      const why = block.input?.__truncated ? `the source was cut off after ${block.input.__truncated} characters` : "no source";
      this.emit("notification", { method: "item/completed", params: { item: { id: itemId, type: "fileChange", path: this.piece?.file || "piece", status: `failed: ${why}` } } });
      return {
        type: "tool_result",
        tool_use_id: block.id,
        is_error: true,
        content: "write_piece needs the complete source of the file.",
      };
    }

    try {
      const file = this.piece?.file;
      if (!file) throw new Error("no piece is open in this session");
      this.emit("notification", { method: "turn/progress", params: { phase: "writing" } });
      await validatePieceSource(source, file);
      signal?.throwIfAborted();
      if(editing && readFileSync(file,'utf8')!==baseSource)throw Error('Piece changed while validating; retry against the current revision.');
      writeFileSync(file, source.endsWith("\n") ? source : `${source}\n`);
      await this.piece?.checkpoint?.();
      this.emit("notification", {
        method: "item/completed",
        params: { item: { id: itemId, type: "fileChange", path: file, status: note || "written" } },
      });
      // The watcher pushes it live and auto-publish takes it from there, so the
      // model is told it landed rather than told to publish. With no preview
      // running, it is told only what is true: the file is on disk.
      return {
        type: "tool_result",
        tool_use_id: block.id,
        content: (this.layeredEdits ? 'Current revision: '+this.revisionForSource(readFileSync(file,'utf8'))+'. ' : '') + (this.previewing
          ? "Saved to the local preview. Publication runs separately; do not claim it is published without confirmation."
          : `Saved to ${file}. No preview is connected in this session.`),
      };
    } catch (error) {
      this.emit("notification", {
        method: "item/completed",
        params: { item: { id: itemId, type: "fileChange", path: "piece", status: `failed: ${error.message}` } },
      });
      return {
        type: "tool_result",
        tool_use_id: block.id,
        is_error: true,
        content: `Could not write the piece: ${error.message}`,
      };
    }
  }

  // Shown the way the CLI bridges show theirs: a command is a command, a write
  // is a file change, and a read or search is a quiet tool line.
  async #runWorkspaceTool(block, itemId, signal, onSpawn, onExit) {
    const input = block.input || {};
    const item = block.name === "bash" ? { id: itemId, type: "commandExecution", command: String(input.command || "") }
      : ["edit_file", "write_file"].includes(block.name) ? { id: itemId, type: "fileChange", path: String(input.path || ""), summary: "" }
      : { id: itemId, type: "dynamicToolCall", tool: [block.name, input.path || input.pattern].filter(Boolean).join(" · ") };
    this.emit("notification", { method: "item/started", params: { item } });
    try {
      signal?.throwIfAborted();
      const output = await runWorkspaceTool(block.name, input, { cwd: this.cwd, sessionId:this.sessionId, signal, onSpawn, onExit, approve: (kind, subject) => this.#approve(kind, subject) });
      const content = ["read_file","lookup_file"].includes(block.name) ? sourceReply(this.sourceReads,output,input.path) : output;
      if (item.type === "commandExecution") this.emit("notification", { method: "item/commandExecution/outputDelta", params: { itemId, delta: content } });
      const exit = item.type === "commandExecution" ? /\[exit (\S+)\]$/.exec(content)?.[1] : undefined;
      this.emit("notification", { method: "item/completed", params: { item: item.type === "commandExecution"
        ? { ...item, exitCode: exit === "0" ? 0 : Number(exit) || 1 } : { ...item, status: "done" } } });
      return { type: "tool_result", tool_use_id: block.id, content };
    } catch (error) {
      if (error?.name === "AbortError") throw error;
      this.emit("notification", { method: "item/completed", params: { item: item.type === "commandExecution" ? { ...item, exitCode: 1 } : { ...item, status: `failed: ${error.message}` } } });
      return { type: "tool_result", tool_use_id: block.id, is_error: true, content: error.message };
    }
  }
}
