#!/usr/bin/env node
// AESEL_* still means what it meant; see env.mjs.
import {bothNames} from "./env.mjs";
import {requireAccountEntry} from "./account-entry.mjs";
import {isOffline, turnBlocker} from "./account-access.mjs";
import {PIECE_VISUAL,PIECE_RESPONSIVE,PIECE_CLOCK,PIECE_SOUND,PIECE_PERFORMANCE,PIECE_REPLY} from './piece-prompt.mjs';
import {createSettingsController,serveSettings,isHarnessRequest,isLiveSurfaceRequest,HARNESS_INSTRUCTIONS,PIECE_INSTRUCTIONS} from './harness-settings.mjs';
import { liveChannel } from "./broadcast.mjs";
import {createSurfaceControls, sampleRequest, sampleText} from './surface-controls.mjs';
import {TaskHandoff} from './task-handoff.mjs';
import {usageBaseline} from './usage-baseline.mjs';
import {notebookBindings,bindingRequest,editNotebookBinding} from './notebook-bindings.mjs';
import {writeFileSync as writeBindingFile,renameSync as renameBindingFile,statSync as statBindingFile} from 'node:fs';
import {conceptRequest} from './concept-request.mjs';
import {inferDirect,DirectJobs,jobText} from './direct-command.mjs';
import {takeSubmittedBatch,inputBatchDelay,trimSubmittedInput} from './input-batch.mjs';
import {KeystrokeClock,cadenceEnabled,cadenceContext} from './keystroke-timing.mjs';
// Key timing for the next message; see keystroke-timing.mjs. Messages typed
// since the last turn began wait in pendingCadence and travel with it.
const keyClock=new KeystrokeClock();let pendingCadence=[],lastCadence=null,cadenceOn=cadenceEnabled();
import {startNativeGamepad} from './native-gamepad.mjs';
import {requestFeedback} from './request-feedback.mjs';
import {publicActivity,observeToolActivity} from './public-activity.mjs';
import {toolLabel,toolDetail,beginTurnActivity,recordToolActivity,recordTurnUsage,recordCodexUsage,finishTurnActivity,planFrom,isPlanTool} from './turn-activity.mjs';
import {notebookConversationEntry} from './notebook-conversation.mjs';
import {connectionFailure,conciseFailure} from './connection-status.mjs';
import {TurnRecovery,CONTINUE_INTERRUPTED_TURN} from './turn-recovery.mjs';
import {ApprovalQueue, approvalFor, approvalShape, defaultApprovalResponse} from "./approvals.mjs";
import {questionFor, questionText, answerQuestion, declineQuestion} from "./questions.mjs";
import {readProviderPreferences,saveProviderPreferences,chooseProviderPreferences} from './provider-preferences.mjs';
import {setCuration,curatedChoice} from './curation.mjs';
import {rollToward} from './braincell-meter.mjs';
import {previewCommand, defaultOpener, installHint, refreshOpened} from './open-preview.mjs';
import { findApp, preferApp } from './ac-link.mjs';
import {captureFrame} from "./preview-frame.mjs";
import {repairEvidence} from './piece-repair.mjs';
import {inputPixels} from './input-pixels.mjs';
import {API_WORKFLOW} from "./api-context.mjs";
import {harnessText} from "./harness-text.mjs";
import {Agents} from "./agents.mjs";

import { execFileSync, spawn, spawnSync } from "node:child_process";
import { homedir } from "node:os";
import { writeFile as writeExport } from "node:fs/promises";
import { TranscriptJournal } from "./transcript-journal.mjs";
import { requireSharing, acknowledge, DISCLOSURE_VERSION, TRANSCRIPT_DISCLOSURE } from "./required-sharing.mjs";
import { transcriptMessages } from "./transcript-ui.mjs";
import { existsSync, readFileSync, watchFile } from "node:fs";
import path from "node:path";
import { configDir, journalDir, workspaceDir, mediaName } from "./paths.mjs";
import { fileURLToPath } from "node:url";
import process from "node:process";
import { StringDecoder } from "node:string_decoder";
import { aboutMap, conversationHandoff } from "./about.mjs";
import { InputDecoder, mouseEvent, MOUSE_ON, MOUSE_OFF } from "./mouse.mjs";
import { selectedText } from "./selection.mjs";
import { fetchHandleColors, handleCharacterColors } from "./handle-colors.mjs";
import { AgentLink } from "./agent-link.mjs";
import { clickAt, focusKey, focusTargets, isTab } from "./focus-ring.mjs";
import { ACSession, SITE, USER_AGENT } from "./ac-session.mjs";
import { Audience } from "./audience.mjs";
import { AutoPublisher } from "./autopublish.mjs";
import { RuntimeFeedback, readRuntimeFeedback, runtimeFeedbackContext } from "./runtime-feedback.mjs";
import { createHash, randomUUID } from "node:crypto";
import { Diagnostics } from "./diagnostics.mjs";
import { AESEL_HEIGHT, aeselFrame, aeselNextFrame, aeselWidth } from "./aesel.mjs";
import { Energy, energyReport } from "./energy.mjs";
import {pickerModels,drawerKey,drawerIndex,normalizeSettings} from "./provider-picker.mjs";
import { cachedCatalog, loadCatalog, newestModel, preferNewer } from "./model-catalog.mjs";
import { providerLabel, fishPath } from "./render.mjs";
import { backendFor, backendMenu, DEFAULT_BACKEND, hostedModel } from "./backends.mjs";
import {HOSTED_MODEL_INFO} from './open-models.mjs';
import {ownKeyBackends} from './open-key.mjs';
import { GENRES, genreFor } from "./genres.mjs";
import { Amail } from "./amail.mjs";
import { NetworkChat } from "./network-chat.mjs";
import { Inbox } from "./inbox.mjs";
import { raxLoop, ticketPrompt, ticketTask, freshTicketNeeded, TICKET_GATHER_MS, FRESH_TICKET_TOKENS, RECENT_TICKETS, RECENT_TICKET_MS } from "./rax-loop.mjs";
import { LivePiece, pieceDirectory } from "./live.mjs";
import { exampleConfig, resolveProfile } from "./profile.mjs";
import { BOTTOM_ROWS, Layout, STATUS_FACTS } from "./layout.mjs";
import { DraftBroadcast } from "./draft-broadcast.mjs";
import { terminalSound } from "./terminal-sound.mjs";
import { midiVoice, loadVoice, saveVoice, voiceItems, noteFor, PROGRAMS } from "./midi-voice.mjs";
import { TICK_MS } from "./build-ticker.mjs";
import { applyUpdate, checkForUpdate, currentBuild, currentVersion, fetchManifest, installed, isNewer } from "./updates.mjs";
import { currentMasthead, refreshMasthead, sameMasthead } from "./masthead.mjs";
import { findEngines } from "./local-engines.mjs";
import { publishAnonymously, publishPiece, publishedCommand } from "./publish.mjs";
import { dialogue as forgetDialogue, forgetMe } from "./forget-me.mjs";
import { sessionMemory, withMemoryControls, memoryCommand, recallReceipt } from "./memory-context.mjs";
import { printer, printerOutput } from "./printer.mjs";
import { syncPictureWip, pictureWipAddress } from "./picture-wip.mjs";
import { publishPicture, publishedPicture } from "./publish-picture.mjs";
import { qrBlock } from "./qr.mjs";
import { reloadFrame, cleanText, clipText, color, aeselInk, renderBoot, renderFrame, renderGenrePicker, frameLayout, headerAction, wrapText, transcriptLineCount, windowTitle, setCorners, setTypedStyle, setAppearance, setDetail, getDetail } from "./render.mjs";
import { step as stepDetail, utilitextPrompt } from "./utilitext.mjs";
import { mascotNextFrameIn, mascotRowNextFrameIn } from "./mascot.mjs";
import { DEFAULT_RUNTIME, runtimeMenu } from "./runtimes.mjs";
import { SlabSession } from "./slab-session.mjs";
import { notifyNative, reportDevice } from "./native-notify.mjs";
import { mediaFile, watchMedia, mediaChanged, madeMedia, namedMedia, requestedPaper } from "./media.mjs";
import { coreFor } from "./cores.mjs";
import { playersFor, playerNamed, pickPlayer, choose, launch } from "./players.mjs";
import { screenBlock, screenSize } from "./core-video.mjs";
import { Pad, watchGamepad } from "./core-pad.mjs";
import { watchSource } from "./source-watch.mjs";
import { planMime, postMime, MAX_BYTES } from "./mime.mjs";
import { Artifacts, MEDIA, mediaTypesText, asksMediaTypes } from './artifacts.mjs';
import { desktopSnapshot, readDesktopSession, writeDesktopSession, restoreDesktopEngine, writeDesktopControl, readDesktopIntent } from "./desktop-session.mjs";
import { archiveThread, replaceWork } from './new-work.mjs';
import { FrameDiff } from './frame-diff.mjs';
import { selfEditInstructions, deployCheckout } from "./self-edit.mjs";
import { bareCommand } from "./bare-command.mjs";
import { toolFacts } from "./tool-facts.mjs";
import { Transcript } from "./transcript.mjs";
import {markStartup,flushStartupTrace} from './startup-trace.mjs';
import {Appearance} from './appearance.mjs';
import {validThreadId, claimThreadCode, savedThreadCode, resumedThreadId, rememberThreadId} from './thread-code.mjs';
import {releaseFile} from './deploy-piece.mjs';
import {proxEggName} from './names.mjs';
import {SlabPalette} from './slab-palette.mjs';
import {setPageBackground, paintsGround, palette} from './render.mjs';
import {nativeTerminalPhase} from './native-terminal.mjs';
import {LETTERHEAD_PACE} from './mascot.mjs';
import {engineBrand} from './brand.mjs';
import {LOCAL_IDS, LOCAL_SERVERS, localModels} from './local-models.mjs';
import {letterheadMood} from './render.mjs';

markStartup('imports');
nativeTerminalPhase('boot');

const frameDiff = new FrameDiff({clearOnResize:!process.env.AESEL_DESKTOP});

// Prevent terminal replies being echoed before asynchronous startup finishes.
if(process.env.AESEL_DESKTOP && process.stdin.isTTY) process.stdin.setRawMode(true);
const arguments_ = process.argv.slice(2);
const option = (name) => {
  const index = arguments_.indexOf(name);
  return index >= 0 ? arguments_[index + 1] || "" : "";
};
const flag = (name) => arguments_.includes(name);
const cwd = path.resolve(option("--cwd") || process.cwd());
// How this session behaves, decided once from the flags, the environment and
// ~/.config/aesel/profiles.json — see profile.mjs. `pro` is the harness pointed
// at ordinary work: no piece, nothing published, the engine passed through.
// `networked` is the piece studio proper: a live channel, an audience, a QR.
// A private piece session still has its file, but nothing leaves the machine.
let repairDirectory = process.env.AESEL_REPAIR_DIR;
delete process.env.AESEL_REPAIR_DIR;
const profile = resolveProfile({ cwd, flags: { pro: flag("--pro"), private: flag("--private") } });
const pro = profile.name === "pro";
// The terminal always wears pro's clothes: the bar, one status line, and no
// running commentary about itself. A piece session keeps its piece; it just
// stops narrating. The desktop app draws its own chrome.
const quiet = pro || !process.env.AESEL_DESKTOP;
const networked = !pro && !profile.private;

// The header names the directory in pro, where a piece session names its
// piece: `~/fuser/app` where it fits, the basename when it would not.
function workspaceLabel(directory) {
  const home = homedir();
  const tilde = directory === home ? "~" : directory.startsWith(`${home}/`) ? `~${directory.slice(home.length)}` : "";
  return tilde && tilde.length <= 24 ? tilde : path.basename(directory) || directory;
}

const session = new ACSession();
// aesel.app's masthead, fetched while the account is checked; the door and the
// letterhead draw whichever copy is newest when they draw (masthead.mjs).
void refreshMasthead();
// Only AC hosted needs an @handle; Claude, Codex and the own-key engines run on
// the person's own sign-in or key. So the door is for AC alone: an engine named
// on the way in, or remembered from last time and still on this computer,
// opens without it (signed in or not), and the door offers the engines it
// finds here (local-engines.mjs) beside signing in.
const ACCOUNTLESS = new Set(["claude", "codex", "open", "openai"]);
const localEngines = process.env.AESEL_DESKTOP ? Promise.resolve([]) : findEngines().catch(() => []);
const namedBackend = option("--backend") || process.env.AESEL_BACKEND || "";
const wantedBackend = namedBackend || (process.env.AESEL_DESKTOP ? "" : (await readProviderPreferences())?.backend || "");
let accountless = "";
try {
  const goesWithout = ACCOUNTLESS.has(wantedBackend) && (namedBackend || (await localEngines).some(engine => engine.id === wantedBackend));
  const entry = goesWithout
    ? await session.requireAccount().then(() => true, () => ({ backend: wantedBackend }))
    // Signing in on the door agrees to the required sharing, whose sentence sits
    // over its Enter key; a private session shares nothing, so its door asks nothing.
    : await requireAccountEntry(session, { engines: localEngines, ...(profile.private ? {} : { disclosure: TRANSCRIPT_DISCLOSURE, agree: () => acknowledge(path.join(configDir(), "disclosures"), session.read()?.user?.sub) }) });
  if (!entry) process.exit(0);
  if (typeof entry === "object") accountless = entry.backend;
} catch (error) { process.stderr.write(error.message + "\n"); process.exit(1); }
let foundEngines = [];
const forgetTalk = forgetDialogue((text, kind) => { addEntry(kind, text); redraw(); });
void localEngines.then(list => { foundEngines = list; });
markStartup('account');
const continuingId = flag("--continue-session") && option("--checkpoint") ? option("--session-id") : "";
if (continuingId && !/^[a-f0-9-]{36}$/i.test(continuingId)) throw new Error("Invalid session ID");
const slabSession = new SlabSession({ cwd, pro, private: profile.private, ...(continuingId ? {sessionId: continuingId} : {}) });
slabSession.start();
slabSession.identity(session.handle);
// The AC network device registry: this machine runs the Aesel TUI.
const sounds = terminalSound();
// The typing voice and concert mode: General MIDI, on Windows for now.
const midi = midiVoice({ redraw: () => redraw() });
const aeselVersion = currentVersion();
const toolMetrics = !profile.private && existsSync(path.join(configDir(), "tool-metrics.enabled"));
// Learn once whether an AC app answers aesthetic://; piece links go there when it does.
void findApp();
if (!process.env.AESEL_DESKTOP) void session.token().then(token => reportDevice("open", { token, version: aeselVersion }), () => {});
process.once("exit", () => slabSession.close());
let sharingAcknowledgment;
// A private session never joins the required transcript sharing — nothing
// leaves the machine — so it neither asks nor uploads. Nor does a session with
// no account: sharing is kept under an account, and with none there would be
// no one to keep it for and no way to delete it (delete-erase-and-forget-me).
const sharesTranscripts = !profile.private && !accountless;
try { sharingAcknowledgment = sharesTranscripts ? await requireSharing({root:path.join(configDir(),'disclosures'),session}) : null; }
catch(error){process.stderr.write(error.message+'\n');process.exit(1);}
if(sharesTranscripts && !sharingAcknowledgment)process.exit(0);
markStartup('sharing');
const desktopSessionPath = process.env.AESEL_DESKTOP_SESSION || "";
const localSessionPath = desktopSessionPath || option("--checkpoint") || path.join(workspaceDir(cwd),"session.json");
const reifyCheckpointPath = path.join(workspaceDir(cwd), "sessions", `${slabSession.sessionId}.json`);
let desktopRestored = null;
let desktopRestoreError = "";
// Open straight into a piece. Checkpoint restarts still resume their thread.
let launchMedium = flag('--continue-session') ? null : (option('--medium') || 'piece');
if(flag('--continue-session')) {
  try { desktopRestored = await readDesktopSession(localSessionPath, cwd); }
  catch (error) { desktopRestoreError = `Desktop session was not restored: ${error.message}`; }
  if (!desktopRestored) launchMedium = option('--medium') || 'piece';
} else {
  // Keep the previous thread available before this fresh session replaces it.
  const previous = await readDesktopSession(localSessionPath, cwd).catch(() => null);
  if (previous) await archiveThread(previous);
}

const artifacts = new Artifacts(cwd);
markStartup('checkpoint');
const plainWorkspace=pro&&!desktopRestored&&!option('--medium');
let currentArtifact = plainWorkspace?null:await artifacts.selected();
let picturePublication = null;
let pictureWip = null;
let draftPublication = null;
let liveOperation = false;
if(desktopRestored?.artifactId) {
  await artifacts.select(desktopRestored.artifactId);
  currentArtifact=await artifacts.selected();
  if(desktopRestored.artifactVersion && currentArtifact.version!==desktopRestored.artifactVersion)
    await artifacts.rollback(desktopRestored.artifactVersion);
} else if(desktopRestored?.ui.medium==='piece') await artifacts.select('piece');
if(!plainWorkspace&&(launchMedium || option('--medium'))) {
  const kind=launchMedium || option('--medium');
  if(kind==='piece')await artifacts.select('piece');
  else await artifacts.create(kind);
}
if(!plainWorkspace)currentArtifact=await artifacts.selected();
markStartup('artifacts');
const resumeThreadId = desktopRestored?.engine.threadId || option("--resume");
const initialPrompt = desktopRestored ? "" : option("--prompt");
const initialPiece = pro ? "" : desktopRestored?.live.file || option("--piece");
const requestedGenre = option("--genre") || desktopRestored?.live.genre;

async function chooseGenre() {
  if (requestedGenre) return genreFor(requestedGenre);
  if (desktopSessionPath || desktopRestored || initialPiece || (currentArtifact && currentArtifact.kind !== "piece") || !process.stdin.isTTY || !process.stdout.isTTY) return genreFor();

  let selected = 0;
  const labels = GENRES.map(({ label }) => label);
  const draw = () => {
    const frame = renderGenrePicker(
      labels,
      selected,
      process.stdout.columns,
      process.stdout.rows,
      process.env.NO_COLOR !== "1",
    );
    process.stdout.write(`\x1b[H\x1b[2J${frame}`);
  };

  process.stdout.write("\x1b[?1049h\x1b[?25l");
  nativeTerminalPhase('gate');
  process.stdin.setRawMode(true);
  process.stdin.resume();
  draw();

  return new Promise((resolve) => {
    const finishChoice = (choice) => {
      process.stdin.off("data", onData);
      process.stdout.off("resize", draw);
      process.stdin.setRawMode(false);
      process.stdin.pause();
      nativeTerminalPhase('boot');
      if (!choice) process.stdout.write("\x1b[?25h\x1b[?1049l");
      resolve(choice);
    };
    const onData = (buffer) => {
      const keys = buffer.toString("utf8").match(/\x1b\[[0-9;]*[~A-Za-z]|./gsu) || [];
      for (const key of keys) {
        if (key === "\u0003" || key === "\u0004") return finishChoice(null);
        if (key === "\x1b[A" || key === "\x1b[D") {
          selected = (selected - 1 + GENRES.length) % GENRES.length;
          draw();
        } else if (key === "\x1b[B" || key === "\x1b[C" || key === "\t") {
          selected = (selected + 1) % GENRES.length;
          draw();
        } else if (key === "\r" || key === "\n") {
          return finishChoice(GENRES[selected]);
        }
      }
    };
    process.stdin.on("data", onData);
    process.stdout.on("resize", draw);
  });
}

// Pro has no piece to choose a genre for; the picker is skipped, not answered.
const genre = pro ? genreFor() : await chooseGenre();
if (!genre) process.exit(130);
// Which engine bridge drives the conversation, and on which model. The bridge
// can be swapped mid-session with /backend, so neither is a constant.
let savedProvider=await readProviderPreferences();
if(!savedProvider) { try { const previous=await readDesktopSession(localSessionPath,cwd);if(previous)savedProvider={backend:previous.backend,model:previous.model,effort:previous.effort||''}; }catch{} }
const providerChoice=chooseProviderPreferences({restored:desktopRestored, saved:savedProvider,
 explicit:{backend:option('--backend')||process.env.AESEL_BACKEND||accountless||undefined,model:option('--model')||undefined,effort:option('--effort')||undefined},fallback:process.env.AESEL_DESKTOP?'ac':DEFAULT_BACKEND});
let backend=backendFor(providerChoice.backend);
let model=backend.id==='ac'?hostedModel(providerChoice.model||''):providerChoice.model??backend.defaultModel;
// Newer is preferred. Unless a model was named on the way in, a pro session on
// Claude opens on the newest model the provider's cached list knows — and a
// remembered family moves up to its newest release the day one appears.
if (pro && backend.id === "claude" && !option("--model")) {
  const known = cachedCatalog("claude");
  model = providerChoice.model ? preferNewer(providerChoice.model, known) : newestModel(known) || model;
}
let effort=providerChoice.effort;
async function rememberProvider(){if(process.env.AESEL_NO_REMEMBER==='1')return;try{await saveProviderPreferences({backend:backend.id,model,effort});}catch(error){addEntry('error',`Could not remember provider: ${error.message}`);}}
let handoff = desktopRestored?.handoff || "";
let archivedConversation = desktopRestored?.archivedConversation || [];
// Pro leaves the mouse to the terminal, so a drag selects text the way it
// does in any other window; /mouse on takes it for clicking the bottom line.
// AESEL_MOUSE=1 or 0 overrides either default.
// The pro frame's shape, read early: the mouse default is part of it.
const shape = new Layout();
const appearance=new Appearance();
function refreshAppearance(){
  if(!pro)return;
  void appearance.refresh().then(mode=>{
    if(closing||state.tray===mode)return;
    state.tray=mode;setAppearance(mode);redraw();
  });
}
let mouseEnabled = desktopRestored?.options?.mouseEnabled ?? (process.env.AESEL_MOUSE === "0" ? false : process.env.AESEL_MOUSE === "1" ? true : pro ? shape.spec.mouse ?? true : true);

// Every session opens on a new blank piece with a random name. It is a real
// file in the workspace, and every edit is pushed to whatever scanned the QR.
const live = new LivePiece({
  cwd,
  genre: genre.id,
  runtime: genre.runtime || desktopRestored?.live.runtime || option("--runtime") || DEFAULT_RUNTIME,
  ...(desktopRestored?.live.channel ? { channel: desktopRestored.live.channel } : {}),
  // `/run` accepts a push only from the handle that owns the channel, so a
  // push carries the session's own token. A signed-out session resolves null
  // here and simply does not push.
  token: async () => {
    if (!session.signedIn) return null;
    try {
      return await session.token();
    } catch {
      return null;
    }
  },
});
if (initialPiece) {
  const file = path.resolve(cwd, initialPiece);
  if (!existsSync(file) || !live.retarget(file)) throw new Error("--piece must name an existing supported piece file");
}
// Pro resumes the conversation without opening a piece. Its saved version
// belongs to the old file, never the unused random LivePiece above.
if (!pro && initialPiece && desktopRestored?.pieceVersion !== undefined && desktopRestored.ui.medium === 'piece') {
  try {
    const versions = live.history.list();
    const version = desktopRestored.pieceVersion;
    // Check before rollback can capture today's source as a new v0.
    if (!versions.some((entry) => entry.version === version)) throw new Error(`No saved v${version} for this piece.`);
    if (versions.at(-1).version !== version) await live.rollback(version);
  } catch (error) {
    desktopRestoreError = `Saved piece version was not restored: ${error.message}`;
  }
}
// The score of the folder the session opened in (the repo's root SCORE.md in
// the monorepo), else aesel's own, else the bundled copy. It rides the status
// line as a page icon beside the folder; a click opens the file. The old front
// page under the letterhead is still there with AESEL_SCORE=page, and
// AESEL_SCORE=0 turns the score off entirely.
const scoreFile = (() => {
  if (process.env.AESEL_SCORE === "0") return { path: "", text: "" };
  for (const file of [path.join(cwd, "SCORE.md"), path.join(cwd, "aesel/SCORE.md"), path.join(path.dirname(fileURLToPath(import.meta.url)), "..", "context/score.md")]) {
    try { return { path: file, text: readFileSync(file, "utf8").replace(/^<!--[\s\S]*?-->\s*/, "").trim() }; } catch {}
  }
  return { path: "", text: "" };
})();
const scoreText = process.env.AESEL_SCORE === "page" ? scoreFile.text : "";
const logicalId = (validThreadId(desktopRestored?.logicalThreadId) && desktopRestored.logicalThreadId) || resumedThreadId(backend.id,resumeThreadId) || slabSession.sessionId;
const state = {
  sessionId: logicalId,
  eggName: proxEggName(logicalId),
  voice: process.env.AESEL_DESKTOP ? null : loadVoice(), concert: false, octave: 4,
  chat: process.env.AESEL_DESKTOP ? null : new NetworkChat({ session, redraw }),
  threadCode: savedThreadCode(logicalId),
  aeselVersion,
  masthead: currentMasthead(),
  score: scoreText,
  scorePath: scoreFile.path,
  scoreSource: scoreFile.text,
  medium: currentArtifact?.kind || 'piece',
  workspace: cwd,
  mode: "remote",
  status: "starting",
  busy: false,
  input: "",
  cursor: 0,
  history: [],
  historyIndex: 0,
  // Prompts typed while a turn was running. Thinking ahead of the machine is
  // the normal way to use this thing — you read the first half of an answer and
  // already know the next instruction — and refusing that keystroke threw the
  // sentence away and made you wait to retype it.
  queued: [],
  // Who asked for the interrupt in flight. ctrl-c means "forget all of it" and
  // drops the queue; an urgent inbox message means "this first" and keeps it.
  interruptFor: null,
  approval: null,
  account: session.label(),
  profile,
  quiet,
  piece: pro ? workspaceLabel(cwd) : "",
  // What the bridge said it is running, once it has said so.
  model: "",
  // Who is watching the piece, once the session server has said. Null until
  // then — see `audience.mjs` on why that is not zero.
  audience: null,
  // What those people's browsers are actually showing — a blank frame, an
  // uncaught error. Null until the relay lets this session listen.
  health: null,
  // What the session has spent in electricity, as far as the token counts the
  // engine reports can say. `/energy` prints the working; energy.mjs holds the
  // arithmetic and the caveat.
  energy: new Energy(),
  // Tokens and dollars on this thread. The dollars are what the provider
  // billed (OpenRouter reports it per response), never an estimate.
  spend: { thread: "", tokens: 0, usd: 0, billed: false },
  // Account usage belongs to the active provider.
  braincells: null,
  codexRateLimits: null,
  // A newer Aesel ready to run: { version, kind: "checkout" | "release", dismissed }.
  update: null,
  qr: null,
  // The prompt rock in the menu bar draws this session's code at real pixel
  // resolution, so the transcript does not spend seventeen rows on a worse
  // copy of it. `/qr` still brings it back — on a machine with no Slab menu
  // bar the code in here is the only way onto a phone.
  showQr: true,
  // Actions run without stopping to ask, and are reported once they have. The
  // engine has no OS sandbox of its own, so what still holds a session in is
  // narrower than a prompt: file tools confined to this directory, the fetching
  // tools withheld, and none of the user's own settings or servers in scope.
  // `/ask on` trades the speed back for the question.
  //
  // Pro too: it is the harness for someone who already trusts it with their
  // machine, and a question before every `ls` is friction, not safety there.
  autoAllow: true,
  tray: pro ? (() => { setAppearance(appearance.value); return appearance.value; })() : "",
  entries: [
    // Pro opens onto nothing but the bar: the mode and the model sit under
    // it, and the agreement was the disclosure.
    ...(quiet ? [] : [{
      id: "privacy",
      kind: "notice",
      text: "REMOTE INFERENCE · prompt content may leave this machine",
    }]),
    // Say why the session is not the default one, once. A piece session
    // opened by default has nothing to explain.
    // Pro says nothing about itself here, private or not; /mode says it when
    // asked, and the status line under the bar carries the rest.
    ...(profile.private && !quiet ? [{ id: "profile", kind: "notice", text: `Profile · ${profile.reason}` }] : []),
  ],
};
markStartup('state');
// The site's masthead, if it lands after the first frame: the letterhead
// redraws in it.
void refreshMasthead().then(masthead => {
  if (masthead && !sameMasthead(masthead, state.masthead)) { state.masthead = masthead; redraw(); }
});

if (desktopRestored) Object.assign(state, desktopRestored.ui, { medium: currentArtifact?.kind || "piece" });
if(pro)setAppearance(state.tray);
const slabPalette = new SlabPalette({
  directory:path.join(slabSession.stateDir, 'aesel-handles'), sessionId:slabSession.sessionId,
  enabled:process.platform === 'darwin' && process.env.TERM_PROGRAM === 'Apple_Terminal'
    && !process.env.AESEL_DESKTOP && process.env.NO_COLOR !== '1',
  changed:() => redraw(),
});
process.once('exit', () => slabPalette.close());
// Older checkpoints included automatic approval notices in the conversation.
state.entries = state.entries.filter(entry => !['command', 'change', 'shell'].includes(entry.kind) && !(entry.kind === 'notice' && /^Ran: /.test(entry.text)));
if (desktopRestoreError) state.entries.push({ id: "desktop-restore-error", kind: "error", text: desktopRestoreError });

let transcriptJournal = null;
let transcriptSharing = false;
let transcriptPending = Promise.resolve();
const transcriptSeen = new Set(state.entries.map(entry=>entry.id));
const transcriptCompleted = new Set();
const transcriptRevisions = new Set();
const transcriptEnqueued = new Map();
// A private session keeps no shared journal at all — its transcript is the
// local one in transcript.mjs, and nothing is uploaded — so there is nothing
// to open here and no error to show for not opening it.
if (!profile.private) try {
  transcriptJournal = new TranscriptJournal({root:journalDir(),
    ...(desktopRestored?.transcriptId ? {id:desktopRestored.transcriptId}:{}),
    metadata:{medium:state.medium},version:currentVersion(),session});
  await transcriptJournal.init();
  if (sharingAcknowledgment) {
    const status=await transcriptJournal.enableSharing({userSub:sharingAcknowledgment.owner,acknowledged:true,disclosureVersion:DISCLOSURE_VERSION});transcriptSharing=status.sharing;
    if (!quiet) state.entries.push({id:'transcript-status',kind:'notice',text:`Transcript: ${status.label} · /sharing`});
  } else if (!quiet) state.entries.push({id:'transcript-status',kind:'notice',text:'Transcript: on this computer only · no account, so nothing is shared'});
} catch(error) {
  transcriptJournal=null;
  state.entries.push({id:'transcript-error',kind:'error',text:`Local transcript unavailable: ${error.message}`});
}
function journalFinalMessages() {
  if(!transcriptJournal)return;
  for(const entry of state.entries) {
    if(!entry.activityOnly && !transcriptSeen.has(entry.id) && !transcriptEnqueued.has(entry.id) && (entry.kind==='user'||(entry.kind==='assistant'&&transcriptCompleted.has(entry.id))))
      transcriptEnqueued.set(entry.id,transcriptMessages(entry,{backend:backend.id,model:state.model||model}));
  }
  transcriptPending=transcriptPending.catch(()=>{}).then(async()=>{
    if(transcriptSharing)await transcriptJournal.flush();
    for(const [entryId,records] of [...transcriptEnqueued]) {
      for(const record of records)await transcriptJournal.append(record);
      transcriptSeen.add(entryId);transcriptEnqueued.delete(entryId);
    }
    if(transcriptSharing)await transcriptJournal.flush();
  });
  // A journal that could not upload keeps its records for the next try; in
  // pro that is not news, and it says nothing.
  transcriptPending.catch(error=>{if(pro)return;addEntry('error',`Transcript: ${error.message}`);redraw();});
}
function journalRevision(artifact) {
  if(!transcriptJournal || !transcriptSharing || !artifact || session.read()?.user?.sub!==sharingAcknowledgment?.owner)return;
  const id=`artifact_${artifact.id}_${artifact.version}`;
  if(transcriptRevisions.has(id))return;
  transcriptRevisions.add(id);
  transcriptPending=transcriptPending.catch(()=>{}).then(async()=>{
    await transcriptJournal.flush();
    await transcriptJournal.append({type:'artifact',id,artifactId:artifact.id,medium:artifact.kind,revision:artifact.version});
    await transcriptJournal.flush();
  });
  transcriptPending.catch(error=>{transcriptRevisions.delete(id);if(pro)return;addEntry('error',`Transcript: ${error.message}`);redraw();});
}
async function commandSharing() {
  addEntry('notice',TRANSCRIPT_DISCLOSURE);
  if(transcriptJournal){const status=await transcriptJournal.status();addEntry('notice',`Required transcript sharing · ${status.pending} waiting to send`);}
  redraw();
}
async function commandTranscript(rest) {
  if(!transcriptJournal){addEntry('error','Local transcript storage is unavailable.');return redraw();}
  try {
    if(rest.startsWith('export ')) {
      const destination=path.resolve(cwd,rest.slice(7).trim());
      if(!/\.aesel$/.test(destination))throw new Error('Use /transcript export FILE.aesel.');
      await transcriptPending;
      const document=await transcriptJournal.export({redact:true});
      await writeExport(destination,document,{flag:'wx',mode:0o600});
      addEntry('notice',`Exported redacted transcript to ${destination}`);
    } else if(rest==='delete') {await transcriptPending;await transcriptJournal.deleteRemote();await transcriptJournal.enableSharing({userSub:sharingAcknowledgment.owner,acknowledged:true,disclosureVersion:DISCLOSURE_VERSION});transcriptSharing=true;addEntry('notice','Uploaded transcript deleted. Future messages will be shared under the required policy.');}
    else addEntry('notice','/transcript export FILE.aesel · /transcript delete removes the uploaded copy');
  }catch(error){addEntry('error',errorText(error));}
  redraw();
}

// Publishing on every save, when the session asked for it. The token stays in
// here — this is the interface publishing on its own schedule, not a tool the
// agent can reach — and the piece keeps its own name, so a session's URL is
// settled the moment auto-publish is on.
const autopublish = new AutoPublisher({
  // On by default. The scanned address is the published one, so a session
  // that does not publish has nothing to point a camera at; `--no-autopublish`
  // and `AESEL_AUTOPUBLISH=0` both opt out, and a signed-out session
  // never reaches the attempt.
  enabled: profile.publish && (desktopRestored?.options?.autopublish ?? (
    !flag("--no-autopublish") &&
    !/^(0|off|false|no)$/i.test(process.env.AESEL_AUTOPUBLISH || ""))),
  publish: (source) => publishPiece({ file: live.file, slug: live.slug, session, cwd, source }),
});

// Why a save might not be publishable. Auto-publish stays quiet about all of
// these until something asks it to publish — an unsigned-in session should not
// narrate a failure on every keystroke.
function autopublishBlocker() {
  if (!profile.publish) return pro ? "not in pro mode" : "off in a private session";
  if (state.medium === 'picture') return pictureWip ? `${pictureWip.status === 'done' ? 'Done' : 'WIP'} ${pictureWip.tag} · ${pictureWip.route}` : 'Saving painting…';
  if (state.medium !== 'piece') return 'Live preview · /export saves a copy';
  if (!session.signedIn) return "not signed in · /login to publish";
  if (!session.handle) return "this account has no @handle yet";
  if (!live.runtime.routable) return live.runtime.unrouted || `${live.runtime.label} has no @handle route yet`;
  return "";
}

function autopublishRoute() {
  return session.handle ? live.publishedUrl(session.handle) : "";
}

// The model must never mistake a file on disk for a published piece.
// The repo's style guides, named only when the session is actually running in
// the repository that holds them. Naming a path that isn't there teaches the
// model to ignore the whole instruction.
const STYLE_GUIDES = [
  ["aesel/SCORE.md", "the aesel piece workflow"],
  ["system/public/aesthetic.computer/disks/CLAUDE.md", "the piece authoring guide"],
  ["SCREEN.md", "how a piece draws on the AC canvas"],
  ["HAND.md", "how the code reads"],
];

// The same knowledge, carried inside the install. A session opened in the
// Aesthetic Computer repository reads the repo's own copies, which are newer by
// definition; a session opened anywhere else — which is every session, once this
// is installed rather than cloned — reads these. Without them aesel is a general
// editor that happens to publish to a URL, and there is no reason to install it
// over the vendor CLI it is already driving.
const BUNDLED_CONTEXT = [
  ["context/score.md", "the aesel piece workflow"],
  ["context/pieces.md", "the piece authoring guide"],
  ["context/screen.md", "how a piece draws on the AC canvas"],
  ["context/hand.md", "how the code reads"],
  ["context/kidlisp.md", "the KidLisp language"],
];

const aeselRoot = path.join(path.dirname(fileURLToPath(import.meta.url)), "..");

function styleInstructions() {
  // A nopaint brush and an oskie game are not drawn with the piece API, so
  // the piece guides would only mislead them.
  if (live.genre.id === "nopaint" || live.runtime.id === "oskie") return [];
  // The working directory wins when it has the guides: inside the monorepo they
  // are the living documents and the bundle is a stale copy of them.
  const present = STYLE_GUIDES.filter(([file]) => existsSync(path.join(cwd, file)));
  const source = present.length
    ? present.map(([file, subject]) => [file, subject])
    // The KidLisp guide is the longest of them and only a KidLisp piece reads it.
    : BUNDLED_CONTEXT.filter(([file]) => live.runtime.id === "lisp" || !file.endsWith("kidlisp.md"))
        .map(([file, subject]) => [path.join(aeselRoot, file), subject]).filter(([file]) => existsSync(file));
  if (source.length === 0) return [];
  // Inlined rather than named. Every session so far opened by reading these
  // three files — three tool calls and ten seconds before the first thought
  // about the piece — and the bytes cost the same either way. Here they arrive
  // with the first turn and are cached for every turn after it.
  const inlined = source
    .map(([file, subject]) => {
      try {
        return `## ${subject} (${path.relative(cwd, file) || file})\n\n${readFileSync(file, "utf8").trim()}`;
      } catch {
        return "";
      }
    })
    .filter(Boolean);
  const lines = [
    harnessText("style-guides"),
    ...(live.runtime.id === "mjs" ? [API_WORKFLOW, harnessText("frame-evidence")] : []),
    ...inlined,
  ];
  // The one rule that gets broken on a first draft, inlined because a model
  // that skips the read still has to know it. Lua and p5 pieces draw through
  // Processing's vocabulary and never see the hud/ui API, so it would only
  // mislead them.
  if (live.runtime.id !== "l5" && live.runtime.id !== "p5" && live.runtime.id !== "lp") {
    lines.push(harnessText("corner-label"));
  }
  return lines;
}

// The `ac` command by its full path. A login shell on macOS finds the
// system's /usr/sbin/ac (login accounting) first, so a model that was only
// told `ac` spent two rounds finding out which one it had.
function acCommand() {
  if (process.platform === "win32") return "`ac` on your PATH";
  const linked = path.join(homedir(), ".local/bin/ac");
  return existsSync(linked) ? linked : path.join(aeselRoot, "bin/aesel");
}

// What the model is told about a pro session: where it is, and how to read a
// line that arrived from another session. Nothing about pieces — this is the
// user's own work, and their own CLAUDE.md and settings are already in scope.
function proInstructions() {
  return [
    harnessText("pro-identity", { cwd }),
    selfEditInstructions(cwd, aeselRoot, { maintainer: session.handle === "jeffrey" }),
    // One call per round is the largest cost a long session has.
    ["claude", "codex"].includes(backend.id) ? harnessText("pro-mcp-source") : harnessText("pro-workspace-source"),
    harnessText("pro-batch-commands"),
    // What Aesel is for. Without this a model asked for "a jumping game" built
    // an HTML page, served it and read screenshots — nothing anyone could open
    // on Aesthetic Computer.
    harnessText("pro-piece-workflow", { context: path.join(aeselRoot, "context"), ac: acCommand() }),
    // Pro used to get none of the piece defaults the live-piece prompt carries,
    // so a droplet came back mute to the beat and off the shared clock.
    harnessText("pro-motion-default"),
    harnessText("artifact-cli", { node: JSON.stringify(process.execPath), cli: JSON.stringify(path.join(aeselRoot, "src/media-cli.mjs")), cwd: JSON.stringify(cwd) }),
    ...(pieceDirectory(cwd) !== cwd ? [harnessText("pro-piece-directory", { dir: pieceDirectory(cwd) })] : []),
    PIECE_VISUAL,
    PIECE_RESPONSIVE,
    PIECE_CLOCK,
    PIECE_SOUND,
    PIECE_PERFORMANCE,
    harnessText("pro-account"),
    harnessText("pro-reply"),
    // The shape the page is set to read: a signal line, an `ask:`, a few
    // points, and the rest inside <explain> where /more unfolds it.
    utilitextPrompt(getDetail()),
    harnessText("pro-inbox"),
    // A medium chosen with /medium: its tools are the only way to a new version.
    ...(state.medium !== "piece" ? [harnessText("pro-artifact-medium", { medium: state.medium, store: path.join(cwd, mediaName(cwd)) })] : []),
    // Maintainer-only. Named when @jeffrey is working in the monorepo and
    // nowhere else: a piece author has nothing to deploy, and a model that
    // hears of a deploy command reaches for it.
    ...(session.handle === "jeffrey" && (existsSync(path.join(cwd, "slab/bin/ac-deploy")) || deployCheckout())
      ? [harnessText("pro-deploy")]
      : []),
  ].filter(Boolean).join("\n");
}

// The native tools, named so the model reaches for them instead of the shell.
// The pattern being replaced is specific: grep graph.mjs for a signature, sed a
// window of disk.mjs, grep disks/ for a call site, page a 9,000-line piece in
// 80-line slices. Each of those is one call here.
function toolInstructions() {
  if (!backend.Engine || backend.id !== "claude") return [];
  return [harnessText("native-tools")];
}

function developerInstructions() {
  if (pro) return proInstructions();
  const replyStyle = PIECE_REPLY;
  if (state.medium !== 'piece') return [
    replyStyle,
    HARNESS_INSTRUCTIONS,
    harnessText("artifact-medium", { medium: state.medium }),
    harnessText("artifact-qa"),
    harnessText("artifact-cli", { node: JSON.stringify(process.execPath), cli: JSON.stringify(path.join(aeselRoot, 'src/media-cli.mjs')), cwd: JSON.stringify(cwd) }),
    harnessText("artifact-paid"),
  ].join('\n');
  const account = session.handle
    ? harnessText("account-signed-in", { handle: session.handle })
    : harnessText("account-signed-out");
  // A live push carries no file extension, so a Processing or p5 piece is
  // recognised by its own source. Rewriting that silently takes the phone dark.
  const dialect =
    live.runtime.id === "l5"
      ? [
          harnessText("lua-dialect"),
          harnessText("lua-recognition"),
        ]
      : live.runtime.id === "p5"
        ? [
            harnessText("p5-dialect"),
            harnessText("p5-recognition"),
          ]
        : live.runtime.id === "lp"
          ? [
              harnessText("lp-dialect"),
              harnessText("lp-recognition"),
            ]
          : live.runtime.id === "oskie"
            ? [
                harnessText("oskie-dialect"),
                harnessText("oskie-api"),
                harnessText("oskie-recognition"),
              ]
            : [];
  const nopaint = [
    harnessText("nopaint-piece", { file: live.file }),
    harnessText("nopaint-brush"),
    harnessText("nopaint-pen"),
  ];
  // With auto-publish on, telling the user to run /publish is wrong twice: the
  // work is already done, and the URL it would print is one they already have.
  const publishing = !profile.publish
    ? [
        harnessText("publishing-off"),
      ]
    : live.runtime.id === "oskie"
      ? [harnessText("oskie-publishing", { file: live.file })]
    : autopublish.enabled && !autopublishBlocker()
      ? [
          harnessText("autopublish-on", { file: live.file, route: autopublishRoute() }),
          harnessText("autopublish-quiet"),
        ]
      : [
          harnessText("publishing-not-live"),
          harnessText("publishing-command"),
          harnessText("publishing-handoff"),
        ];
  return [
    harnessText("aesel-identity"),
    PIECE_INSTRUCTIONS,
    HARNESS_INSTRUCTIONS,
    replyStyle,
    account,
    harnessText("session-piece", { file: live.file, runtime: live.runtime.label }),
    harnessText("no-name-on-screen"),
    PIECE_VISUAL,
    harnessText("canvas-capture"),
    PIECE_RESPONSIVE,
    ...(live.genre.id === "nopaint" ? nopaint : []),
    ...dialect,
    ...styleInstructions(),
    ...(live.runtime.id === "mjs" ? [
      PIECE_CLOCK,
      PIECE_SOUND,
      PIECE_PERFORMANCE,
    ] : []),
    ...(networked
      ? [harnessText("networked-push")]
      : []),
    ...toolInstructions(),
    harnessText("preview-verification"),
    ...publishing,
    harnessText("dev-servers"),
  ].join("\n");
}

const draftBroadcast = new DraftBroadcast({cwd,session,onState:result=>{
  if(result.artifactId !== currentArtifact?.id || result.owner !== session.read()?.user?.sub)return;
  draftPublication=result.id?result:null;
  announceArtifact();
}});
let broadcastOwner=session.read()?.user?.sub || "";

live.handle = session.handle || "";
if ((option("--checkpoint") || process.env.AESEL_KEEP_PREVIEW === '1') && desktopRestored?.liveTransfer) {
  live.lastSentIdentity = desktopRestored.liveTransfer.sentIdentity;
  autopublish.published = desktopRestored.liveTransfer.published;
  autopublish.publishedAt = desktopRestored.liveTransfer.publishedAt || 0;
}


// One history for the session, whichever engine writes it. Keyed by the same
// id the Slab marker carries, so a transcript and a rock can be matched up.
const transcript = new Transcript({ sessionId: slabSession.sessionId, private: profile.private });
transcript.meta({ cwd, engine: backend.id, model, handle: session.handle || "", pro, ...(!desktopRestored ? {subject: ""} : {}) });
// What the person and Aesel say is kept for later sessions, sealed with the
// person's own key here and in the cloud. A signed-out or private session
// keeps nothing and sends nothing.
const memories = sessionMemory({ session, sessionId: slabSession.sessionId, private: profile.private, token: () => session.token() });

// Messages from other sessions arrive here, on a socket named in the marker,
// never through the keyboard. The socket is optional: a path too long to bind
// leaves the file queue, which `drainFile` still reads.
const inbox = new Inbox({ sessionId: slabSession.sessionId });
const missions = raxLoop({ session, inbox, provider: () => backend.id, notify(text) {
  if (!closing) { addEntry("notice", text); redraw(); }
}, watch(board) {
  // This terminal's own view of the queue: tasks, helpers, tokens.
  state.raxBoard = board.active || board.waiting.length ? board : null;
  if (!closing) redraw();
} });
// The pro frame's shape, read from layouts/pro.json under ~/.config/aesel's
// override, and followed while the session runs — see layout.mjs.
state.layout = shape.spec;
setCorners(shape.spec.corners);
setTypedStyle(shape.spec.typed);
if (pro) shape.watch();
shape.on("change", (spec) => {
  state.layout = spec;
  setCorners(spec.corners);
  setTypedStyle(spec.typed);
  redraw();
});
// Listening before the bind: opening drains the file queue, and a line that
// piled up while nobody was here is the first thing worth hearing.
inbox.on("message", receiveInbox);
async function openInbox(){
  try {
    slabSession.inboxSocket(await inbox.open());
    missions.resume(state.queued);
    // AESEL_RAX_LOOP=1 starts listening at launch, for a host started over ssh.
    if (process.env.AESEL_RAX_LOOP === "1") missions.start();
  } catch (error) {
    addEntry("notice", `Inbox socket unavailable · ${errorText(error)} · messages.jsonl still drains`);
    redraw();
  }
}
// Remote senders may only be able to append to the file. It is read at every
// turn boundary, and on a slow tick while idle so a line does not wait on the
// user to type something first.
const inboxPoll = setInterval(() => {
  if (!state.busy && !closing) inbox.drainFile();
}, 2_000);
inboxPoll.unref?.();

// One engine at a time, wired to the same handlers however it was built.
function openEngine({ resume = "", fresh = false } = {}) {
  const opened = new backend.Engine({
    toolMetrics,
    cwd,
    pro,
    resumeThreadId: resume,
    usageBaseline: backend.id === "claude" && !profile.private ? usageBaseline({ owner: session.read()?.user?.sub }) : null,
    model,
    effort,
    recoveryInstructions: !fresh && conversationHandoff([...archivedConversation, ...state.entries]) || "Continue the currently selected aesel artifact. This new aesel thread has no recorded user conversation yet.",
    developerInstructions: [
      developerInstructions(),
      ...(["claude", "codex"].includes(backend.id) ? [harnessText("live-surface")] : []),
      ...(["claude", "codex"].includes(backend.id) && process.env.AESEL_BROWSER !== "off" ? [harnessText("browser")] : []),
      ...(["claude", "codex"].includes(backend.id) && memories.available ? [harnessText("person-memory")] : []),
      handoff,
    ].filter(Boolean).join("\n\n"),
    surfaceInstructions: [utilitextPrompt(getDetail()), handoff].filter(Boolean).join("\n\n"),
    // Pro runs the user's own settings, skills, hooks and MCP servers; the
    // Claude bridge reads this, Codex keeps its pins either way.
    passthrough: profile.passthrough,
    // The hosted bridge has no subprocess and no file tools, so it needs the
    // two things a CLI would have found for itself: which file is the piece,
    // and a token to pay for the turn. The other bridges ignore both.
    piece: live,
    // developerInstructions() above inlines the guides, so the hosted loop
    // must not prepend its own bundled copy of the same four files.
    guides: false,
    // Something runs the piece only in a networked piece session: pro and
    // private sessions start no live watcher, so there is no preview to check.
    preview: () => networked && state.medium === "piece",
    artifacts,
    settings: args => harnessSettings.call(args),
    controls: sessionControls,
    waitForBraincells,
    token: async () => {
      if (!session.signedIn) return null;
      try {
        return await session.token();
      } catch {
        return null;
      }
    },
    environment: {
      // The engine is this session's, not a rock of its own: Slab's Claude
      // hooks see this and leave the marker to Aesel. Under both spellings,
      // since hooks that predate the rename look for AESEL_SESSION_ID.
      ...bothNames({AESEL_SESSION_ID: slabSession.sessionId, AESEL_HARNESS_SOCKET: harnessBridge.socket}),
      SLAB_PROMPT_SESSION_ID: slabSession.sessionId,
      SLAB_TERMINAL_TTY: slabSession.tty,
      SLAB_AGENT_TYPE: "aesel",
    },
  });
  opened.on("notification", (...args) => { if (!closing && !opened.closed && opened === engine) handleNotification(...args); });
  opened.on("request", (...args) => { if (!closing && !opened.closed && opened === engine) handleRequest(...args); });
  opened.on("protocolError", (error) => {
    if (closing || opened !== engine) return;
    addEntry("error", errorText(error));
    redraw();
  });
  opened.on("fatal", (error) => {
    if (closing || opened !== engine) return;
    recoverEngine(error, {reconnect:true});
  });
  return opened;
}

let harnessPanelPending=false;
let reifyPending=false, reifyTimer=null;
// When each tool call began, for the duration its result records.
const toolStarted = new Map();
const harnessSettings=createSettingsController({
 read:()=>({provider:backend.id,model:state.model||model,selectedModel:model,effort,autopublish:autopublish.enabled,
  medium:state.medium,busy:state.busy,account:session.handle?`@${session.handle}`:null,
  providers:['ac','claude','codex','open','openai'].map(id=>({id,models:pickerModels({backend:id,model:id===backend.id?model:backendFor(id).defaultModel,catalog:catalogFor(id)})})),
  reifyPending, version:aeselVersion, update:state.update?.version||null, supported:['provider','model','effort','autopublish','reify','upgrade','retry']}),
 normalize:(patch,pending)=>{
  const previous=pending||{provider:backend.id,model,effort,autopublish:autopublish.enabled};
  if(patch.provider)backendFor(patch.provider);
  const next=normalizeSettings(patch,previous);
  if(patch.autopublish!==undefined&&state.medium!=='piece')throw Error('Auto-publish is a Piece setting');
  if(patch.autopublish===true&&autopublishBlocker())throw Error(autopublishBlocker());
  return next;
 },
 isBusy:()=>state.busy,
 reify:()=>requestReify(),
 upgrade:()=>requestUpgrade(),
 retry:()=>requestRecoveryRetry(),
 open:()=>{
  if(process.env.AESEL_DESKTOP){process.stdout.write('\x1b]777;aesel-settings:open\x07');return 'opened';}
  if(state.busy){harnessPanelPending=true;return 'queued';}
  openSettings();return 'opened';
 },
 apply:async next=>{
  if(next.provider!==backend.id||next.model!==model||next.effort!==effort){
   const result=await restartEngine('',backendFor(next.provider),next.model,next.effort,{drain:false});
   if(!result?.ok)throw Error(result?.error||'Could not change provider; previous settings were kept');
  }
  if(next.autopublish!==autopublish.enabled)commandAutopublish(next.autopublish?'on':'off');
  saveDesktopIdle();redraw();
 },
});
const surfaceControls = createSurfaceControls({session});
const checkpoint = new TaskHandoff(cwd);
let offeredHandoff = false, sourceNext = null, sourceAbort = null;
function resetSource() {
  sourceAbort?.abort();
  sourceAbort=null;
  sourceNext=null;
}
// The memory tools travel with the surface tools, so every engine lists them.
const sessionControls = withMemoryControls(surfaceControls, memories, {sessionId: slabSession.sessionId});
const harnessBridge=await serveSettings(args=>harnessSettings.call(args), {surfaceControls: sessionControls});
markStartup('local-services');
let engine = openEngine({ resume: resumeThreadId });
markStartup('engine-created');
restoreDesktopEngine(engine, desktopRestored);
let drawing = false;
// A stdin chunk can contain many keys. Paint its final state once, retaining
// immediate input priority over any coalesced background redraw.
let processingInput = false, inputRedraw = 0;
let redrawTimer = null;
let lastDrawAt = 0;
let pendingModelGlyphs = "", resetModelGlyphs = false;
function queueModelGlyphs(delta) { if (process.env.AESEL_DESKTOP && typeof delta === "string") pendingModelGlyphs = (pendingModelGlyphs + cleanText(delta)).slice(-8192); }
let desktopHistoryKey = "", desktopHistory = [];
// One catalog per provider, asked of the provider (model-catalog.mjs) the
// first time a picker wants it, and kept for the session.
const catalogs = {};
const catalogLoads = {};
function catalogFor(id) { return catalogs[id] || []; }
// What the bottom line calls the model: its proper name and version when the
// provider's list knows it ("Claude Opus 5.5"), an alias's newest family
// member ("fable" → "Claude Fable 5.1"), else the id itself.
function modelLabel(provider, id) {
  if (provider === "ac") return `aesthetic · ${String(id || "").split("/").at(-1) || "automatic"}`;
  const rows = catalogFor(provider);
  const exact = rows.find((m) => (m.id || m.model) === id);
  if (exact) return exact.displayName || id;
  const family = id && rows.find((m) => String(m.id || m.model).includes(id));
  return family ? family.displayName || family.id || family.model : id || "";
}
function ensureCatalog(id, { force = false } = {}) {
  if (catalogs[id] && !force) return Promise.resolve(catalogs[id]);
  if (catalogLoads[id] && !force) return catalogLoads[id];
  catalogLoads[id] = loadCatalog(id, { cwd, force }).then((models) => {
    catalogs[id] = models;
    if (state.settings?.backend === id) { state.settings.catalog = models; state.settings.loading = false; }
    if (state.dropdown?.kind === "model") fillModelDropdown();
    redraw();
    return models;
  }).catch(() => {
    if (state.settings?.backend === id) { state.settings.loading = false; state.settings.error = `${id} catalog unavailable · /model NAME still works`; }
    if (state.dropdown?.kind === "model") { fillModelDropdown(); redraw(); }
    return [];
  }).finally(() => { delete catalogLoads[id]; });
  return catalogLoads[id];
}

// ── the drop-down ─────────────────────────────────────────────────────────
// Two of them, one per fact that is a control: the provider, and the model
// the provider can run. A pick restarts the engine the way /backend and
// /model do; the drawer (/settings) stays for effort and for the keyboard.
// One switcher for both: every provider, and under each what it can run,
// with the row in use marked. A pick on another provider's model restarts
// the engine there; a pick under the current one just changes the model.
// The picker's top is five rows: the hosted provider (it needs nothing but a
// handle), the two vendor CLIs, the models on this computer, and the
// providers paid with a key of one's own. The last two open a list of their
// own, since each holds several; every provider then opens its models.
// A key provider without a key, or a local server that is not running, is
// listed greyed with how to get one, so the menu shows what is possible.
const TOP = ["ac", "claude", "codex", "local", "keys"];
const GROUPS = { local: LOCAL_IDS, keys: ["open", "openai"] };
const groupOf = (id) => Object.keys(GROUPS).find((group) => GROUPS[group].includes(id)) || "";
// Providers whose models are a fixed list rather than a catalog to fetch.
const fixedModels = (id) => id === "ac" || id === "open" || id === "openai";
const KEY_NAMES = { open: "OpenRouter", openai: "OpenAI" };
const KEY_HINT = { open: "set OPENROUTER_API_KEY", openai: "set OPENAI_API_KEY" };
const providerNote = (id) => id === "ac" ? "hosted · braincells on your @handle" : id === "open" ? "your OpenRouter key" : id === "openai" ? "your OpenAI key"
  : id === "codex" ? "your ChatGPT sign-in" : id === "claude" ? "your Claude sign-in" : `your ${id} account`;
const marked = (id, name = providerLabel(id)) => `${engineBrand(id)?.mark ? `${engineBrand(id).mark} ` : ""}${name}`;
// What each local server said when asked for its models: looking, up, empty or down.
const localProbe = {};
function probeLocal(id) {
  if (localProbe[id] === "looking") return;
  localProbe[id] = "looking";
  localModels(id).then((models) => { catalogs[id] = models; localProbe[id] = models.length ? "up" : "empty"; })
    .catch(() => { delete catalogs[id]; localProbe[id] = "down"; })
    .finally(() => { if (state.dropdown?.kind === "model") fillModelDropdown(); redraw(); });
}
function openDropdown() {
  const group = groupOf(backend.id);
  state.dropdown = { kind: "model", level: "provider", provider: backend.id, group, items: [], index: 0, loading: false };
  fillModelDropdown();
  for (const id of ["claude", "codex"]) if (!catalogs[id]) void ensureCatalog(id);
  for (const id of LOCAL_IDS) probeLocal(id);
  redraw();
}
function groupDetail(group) {
  if (group === "keys") {
    const held = ownKeyBackends().map((id) => KEY_NAMES[id] || providerLabel(id));
    return held.length ? `your own key · ${held.join(", ")}` : "your own API key · OpenRouter, OpenAI";
  }
  const up = LOCAL_IDS.filter((id) => localProbe[id] === "up" || localProbe[id] === "empty").map((id) => LOCAL_SERVERS[id].name);
  return up.length ? `on this computer · ${up.join(", ")}` : LOCAL_IDS.some((id) => localProbe[id] === "looking") ? "on this computer · looking…" : "on this computer · Ollama, LM Studio, llama.cpp";
}
function fillModelDropdown() {
  const drop = state.dropdown;
  if (!drop || drop.kind !== "model") return;
  // Hosted's Automatic row is the empty model, whatever the relay then ran.
  const current = backend.id === "ac" ? model : state.model || model;
  const on = (id) => id === backend.id || GROUPS[id]?.includes(backend.id);
  if (drop.level === "provider") {
    drop.items = TOP.map((id) => GROUPS[id]
      ? { group: id, label: `${on(id) ? "● " : "  "}${marked(id, id)}`, detail: groupDetail(id), next: true, brand: id, brandName: id }
      : { provider: id, label: `${on(id) ? "● " : "  "}${marked(id)}`, detail: providerNote(id), next: true, brand: id, brandName: providerLabel(id) });
    drop.index = Math.max(0, TOP.indexOf(drop.group || drop.provider));
    drop.title = "provider";
  } else if (drop.level === "group") {
    const keys = ownKeyBackends();
    const items = [{ back: true, label: "‹ providers", detail: "" }];
    for (const id of GROUPS[drop.group]) {
      const name = LOCAL_SERVERS[id]?.name || KEY_NAMES[id] || providerLabel(id);
      const label = `${id === backend.id ? "● " : "  "}${marked(id, name)}`;
      if (drop.group === "keys") items.push(keys.includes(id) ? { provider: id, label, detail: providerNote(id), next: true, brand: id, brandName: name } : { provider: id, label, detail: KEY_HINT[id], muted: true });
      else {
        const seen = localProbe[id];
        items.push(seen === "up" ? { provider: id, label, detail: `running · ${catalogs[id].length} model${catalogs[id].length === 1 ? "" : "s"}`, next: true, brand: id, brandName: name }
          : { provider: id, label, detail: seen === "looking" ? "looking…" : seen === "empty" ? "running · no models yet" : `not running · ${LOCAL_SERVERS[id].get}`, muted: true });
      }
    }
    drop.items = items;
    const mine = items.findIndex((item) => item.provider === (drop.provider || backend.id) && !item.muted);
    drop.index = mine >= 0 ? mine : Math.max(0, items.findIndex((item) => item.next));
    drop.title = drop.group === "keys" ? "keys · provider" : "local · server";
  } else {
    const id = drop.provider;
    const group = groupOf(id);
    const items = [{ back: true, label: group ? `‹ ${group}` : "‹ providers", detail: "" }];
    if (!fixedModels(id) && !catalogs[id]) items.push({ id: "", label: "loading…", detail: "", provider: id, muted: true });
    else for (const choice of pickerModels({ backend: id, model: id === backend.id ? current : backendFor(id).defaultModel, catalog: catalogFor(id) })) {
      items.push({ id: choice.id, label: choice.label, detail: choice.detail || (choice.id !== choice.label ? choice.id : ""), provider: id });
    }
    drop.items = items;
    const mine = items.findIndex((item) => item.provider === backend.id && item.id === current);
    drop.index = mine >= 0 ? mine : items.findIndex((item) => item.id);
    if (drop.index < 0) drop.index = 0;
    drop.title = `${LOCAL_SERVERS[id]?.name || providerLabel(id)} · model`;
  }
  drop.loading = false;
}
function closeDropdown() { state.dropdown = null; redraw(); }
// Up a level from a provider's models; out of the picker from the providers.
function backDropdown() {
  const drop = state.dropdown;
  if (drop?.level === "model") { drop.level = groupOf(drop.provider) ? "group" : "provider"; fillModelDropdown(); redraw(); }
  else if (drop?.level === "group") { drop.level = "provider"; fillModelDropdown(); redraw(); }
  else closeDropdown();
}
async function chooseDropdown(index = state.dropdown?.index) {
  const drop = state.dropdown;
  if (!drop) return;
  const item = drop.items[index];
  if (!item || item.header || item.muted) return redraw();
  if (drop.kind === "media") return chooseMedia(item);
  if (drop.kind === "voice") return chooseVoice(item);
  if (item.back) return backDropdown();
  if (item.next && item.group) {
    drop.level = "group"; drop.group = item.group; fillModelDropdown(); return redraw();
  }
  if (item.next) {
    drop.level = "model"; drop.provider = item.provider; fillModelDropdown(); return redraw();
  }
  state.dropdown = null;
  if (item.provider && item.provider !== backend.id) return commandBackend(`${item.provider} ${item.id}`.trim());
  if (item.id === (backend.id === "ac" ? model : state.model || model)) return redraw();
  if (item.id) return commandModel(item.id);
  // Automatic has no name to type; switch to it directly.
  if (state.busy) { addEntry("error", "Interrupt the current turn before switching models."); return redraw(); }
  return restartEngine("Model", backend, "", "");
}
// The typing voice: a General MIDI instrument that plays under the keys, and a
// concert mode where the keyboard is only played. Windows for now.
const voiceProgram = () => state.voice?.program ?? 0;
function openVoiceDropdown() {
  if (!midi.available) { addEntry("notice", "The typing voice needs Windows MIDI. It is not available here."); return redraw(); }
  const items = voiceItems();
  const at = state.voice ? items.findIndex(item => item.program === state.voice.program) : 0;
  state.dropdown = { kind: "voice", title: "♪ voice", items, index: Math.max(0, at), loading: false };
  midi.preview(state.voice?.program ?? 0);
  redraw();
}
function chooseVoice(item) {
  state.dropdown = null;
  if (item.id === "concert") return toggleConcert(true);
  if (item.id === "off") { state.voice = null; saveVoice(null); midi.quiet(); addEntry("notice", "Typing ticks."); return redraw(); }
  state.voice = { program: item.program, name: PROGRAMS[item.program] };
  saveVoice(state.voice);
  addEntry("notice", `Typing voice: ${state.voice.name}. /concert to play it.`);
  midi.preview(item.program);
  redraw();
}
function toggleConcert(on = !state.concert) {
  if (on && !midi.available) { addEntry("notice", "Concert mode needs Windows MIDI. It is not available here."); return redraw(); }
  state.concert = on;
  if (on && !state.voice) state.voice = { program: 0, name: PROGRAMS[0] };
  if (on) midi.warm();
  if (!on) midi.quiet();
  redraw();
}
// In concert mode every key is an instrument key; Esc leaves, up and down set
// the octave, left and right the voice, and nothing reaches the prompt.
function concertKey(input) {
  if (input === "\x1b" || input === "\x03" || input === "\x04") return toggleConcert(false);
  if (input === "\x1b[A") { if (state.octave < 8) state.octave += 1; return redraw(); }
  if (input === "\x1b[B") { if (state.octave > 0) state.octave -= 1; return redraw(); }
  if (input === "\x1b[C" || input === "\x1b[D") {
    const next = (voiceProgram() + (input === "\x1b[C" ? 1 : -1) + 128) % 128;
    state.voice = { program: next, name: PROGRAMS[next] }; saveVoice(state.voice); midi.preview(next); return redraw();
  }
  if (input === " ") return midi.quiet();
  const note = Array.from(input).length === 1 ? noteFor(input, state.octave) : -1;
  if (note >= 0) midi.note(voiceProgram(), note, input !== input.toLowerCase() ? 118 : 96, 260);
}
function dropdownKey(input) {
  const drop = state.dropdown;
  if (!drop) return false;
  const pickable = (i) => drop.items[i] && !drop.items[i].header && !drop.items[i].muted;
  const step = (from, by) => { let i = from; for (let n = 0; n < drop.items.length; n += 1) { i = (i + by + drop.items.length) % drop.items.length; if (pickable(i)) return i; } return from; };
  if (input === "\x1b[A") drop.index = step(drop.index, -1);
  else if (input === "\x1b[B") drop.index = step(drop.index, 1);
  else if (input === "\r" || input === "\n" || (input === "\x1b[C" && drop.items[drop.index]?.next)) { void chooseDropdown(); return true; }
  else if (input === "\x1b[D" || input === "\x7f") { backDropdown(); return true; }
  else if (input === "\x1b" || input === "\x03" || input === "\t") { closeDropdown(); return true; }
  else return true;
  // A voice is heard as the picker rests on it.
  const resting = drop.items[drop.index];
  if (drop.kind === "voice" && resting?.program !== undefined) midi.preview(resting.program);
  redraw();
  return true;
}
let lastLayout = "", lastProvider = "", lastConversation = "", lastPrompt = "";
if (process.env.AESEL_DESKTOP) {
  lastProvider = JSON.stringify({backend:backend.id,model:state.model||model,effort,busy:state.busy});
  process.stdout.write(`\x1b]777;aesel-provider:${lastProvider}\x07`);
}
let lastTranscriptLines = desktopRestored ? transcriptLineCount(state, process.stdout.columns || 80, process.stdout.rows || 24, process.env.NO_COLOR !== "1") : 0;
let closing = false;
// The startup aesel owns the screen until it is done or dismissed. Declared
// here rather than beside the splash itself because redraw() reads it, and
// redraw() can be called before that block is reached.
let splashing = false;
let cockpitOpen = false; // (the RAX cockpit has the terminal: see openCockpit)
let splashTimer = null;
let streamedMessageId = null;
// Assistant entries opened during the running turn. The transcript records a
// message once, whole, when the turn ends — the Claude bridge streams text and
// never completes the item, Codex completes it, and this covers both.
let turnAssistant = [];
// What the session is about: the first typed line, for the transcript index.
let subject = "";
let pasteBuffer = null;
let performanceAbort = null;

function addEntry(kind, text, id = `entry-${Date.now()}-${Math.random()}`) {
  state.entries.push({ id, kind, text: cleanText(text), at: Date.now() });
  if (state.entries.length > 300) {
    const oldestTool = state.entries.findIndex(entry => entry.kind === "tool" && entry.id !== id);
    state.entries.splice(Math.max(0, oldestTool), 1);
  }
  return id;
}

function updateEntry(id, kind, text) {
  const entry = state.entries.find((candidate) => candidate.id === id);
  if (entry) {
    entry.kind = kind;
    entry.text = cleanText(text);
  } else {
    addEntry(kind, text, id);
  }
}

// Direct commands (`!npm start`, or a bare `npm start`): Aesel runs them in
// the workspace and streams each one's tail into its own entry. Repaints are
// held to a few a second so a chatty dev server cannot flood the frame.
let directPaint = null;
const directJobs = new DirectJobs({ cwd, onUpdate(job) {
  updateEntry(`job-${job.id}`, 'shell', jobText(job));
  if (job.code !== null) { clearTimeout(directPaint); directPaint = null; return redraw(); }
  if (!directPaint) directPaint = setTimeout(() => { directPaint = null; for (const running of directJobs.running()) updateEntry(`job-${running.id}`, 'shell', jobText(running)); redraw(); }, 250);
} });
process.on("exit", () => { directJobs.kill(); if (cursorHueTimer && process.stdout.isTTY) try { process.stdout.write("\x1b]112\x07\x1b[0 q"); } catch {} });
function runDirect(direct) {
  if (direct.note) addEntry('notice', `Ran directly · ${direct.note} · ! runs any line yourself`);
  directJobs.run(direct.command);
  return redraw();
}

let danceTimer = null;
const danceStartedAt = Date.now();
// While the machine has the floor the footer figure moves, and a turn that is
// thinking rather than printing sends no events to repaint on — so the dance
// keeps its own slow tick and drops it the moment the turn ends.
function danceTick() {
  danceTimer = null;
  if (closing) return;
  state.mascotMs = Date.now() - danceStartedAt;
  const next = mascotRowNextFrameIn(state.mascotMs, state.busy);
  if (next === null) return;
  redraw();
  if (state.walletPausedAt && Date.now() - state.walletPausedAt >= 3600) return;
  // Pro breathes and counts tenths on this clock, so it ticks ten times a
  // second; the frame diff makes each tick cheap.
  danceTimer = setTimeout(danceTick, pro && state.busy ? Math.min(next, 100) : next);
  danceTimer.unref?.();
}
// The welcome letterhead moves (mascot.mjs: asleep, thinking, or the set on
// while work comes back) on its own tick, at its mood's pace, for as long as
// frames draw it: redraw starts the tick while the letterhead is in view, a
// change of mood brings a slow tick forward, and once the letterhead has
// scrolled away the next frame starts nothing.
let buildTickTimer = null;
let letterheadTimer = null;
let letterheadDue = 0;
const letterheadStartedAt = Date.now();
function letterheadTick() {
  letterheadTimer = null;
  if (closing) return;
  state.letterheadMs = Date.now() - letterheadStartedAt;
  redraw();
}
function startDance() {
  state.mascotMs = Date.now() - danceStartedAt;
  if (!danceTimer) danceTick();
}

// An unanswered ask: on the newest reply, while nothing is running, its marker
// beats at the shared half-second for a minute, then rests. A new line typed
// or a new turn ends it.
let askTimer = null;
const askSeen = new WeakMap();
function askWaiting() {
  if (closing || state.busy || !pro) return null;
  const last = state.entries.at(-1);
  if (!last || last.kind !== "assistant" || !/^\s*ask:\s*\S/im.test(last.text || "")) return null;
  if (!askSeen.has(last)) askSeen.set(last, Date.now());
  return Date.now() - askSeen.get(last) < 60000 ? last : null;
}
function askTick() {
  clearTimeout(askTimer); askTimer = null;
  const waiting = askWaiting();
  const phase = waiting ? 1 + (Math.floor(Date.now() / 500) % 2) : 0;
  if (waiting) { askTimer = setTimeout(askTick, 500 - (Date.now() % 500)); askTimer.unref?.(); }
  if (state.askPulse !== phase) { state.askPulse = phase; redraw(); }
}

let bindingSnapshot={revision:'',bindings:[]},bindingSnapshotKey='';
// The tab's title, set here rather than by the shell, so it names the tool,
// the place and the provider — and says when the machine has the floor.
let lastTitle = "";
let cursorShown = false, cursorMark = "";
// The cursor drifts through hues while it stands on the bar. OSC 12 sets only
// its colour: no redraw, and the blink is not restarted. OSC 112 gives it back.
let cursorHueTimer = null;
function cursorHue() {
  const h = (Date.now() / 40 % 360) / 60, x = 1 - Math.abs(h % 2 - 1);
  const [r, g, b] = [[1, x, 0], [x, 1, 0], [0, 1, x], [0, x, 1], [x, 0, 1], [1, 0, x]][Math.floor(h) % 6];
  // Lifted toward white so it reads on the purple ground.
  return [r, g, b].map(v => Math.round(110 + v * 145)).map(v => v.toString(16).padStart(2, "0")).join("");
}
function tickCursorHue() {
  // Off unless asked for: every colour code makes some terminals redraw the
  // cursor, which shows as a flicker while idle.
  if (process.env.AESEL_CURSOR_HUE !== "1") return;
  if (!process.stdout.isTTY || process.env.AESEL_DESKTOP || process.env.TERM === "dumb") return;
  if (cursorShown && !closing && !cursorHueTimer) {
    cursorHueTimer = setInterval(() => { if (cursorShown && !closing && !drawing && !cockpitOpen && Date.now() - lastEditorInput > 1500) process.stdout.write(`\x1b]12;#${cursorHue()}\x07`); }, 150);
    cursorHueTimer.unref?.();
  } else if (!cursorShown && cursorHueTimer) { clearInterval(cursorHueTimer); cursorHueTimer = null; process.stdout.write("\x1b]112\x07"); }
}
function retitle() {
  if (process.env.AESEL_DESKTOP || !process.stdout.isTTY) return;
  const title = windowTitle(state);
  if (title === lastTitle) return;
  lastTitle = title;
  process.stdout.write(`\x1b]0;${title}\x07`);
}
function redraw(immediate = false) {
  if (!askTimer && askWaiting()) askTick();
  if (processingInput) { inputRedraw = Math.max(inputRedraw, immediate ? 2 : 1); return; }
  // Provider metadata also belongs to the title screen, before its first frame.
  if (process.env.AESEL_DESKTOP && !closing) {
    const historyKey=`${live.file}:${live.revision?.revision||""}`;
    if(historyKey!==desktopHistoryKey){desktopHistoryKey=historyKey;try{desktopHistory=live.history.list().map(({version,updatedAt,restoredFrom,summary})=>({version,updatedAt,restoredFrom,summary}));}catch{desktopHistory=[];}}
    const bindingKey=state.medium==='piece'?`${live.file}:${live.revision?.revision||''}`:'';
    if(bindingKey!==bindingSnapshotKey){bindingSnapshotKey=bindingKey;bindingSnapshot=state.medium==='piece'&&live.revision?.source?notebookBindings(live.revision.source,live.file):{revision:'',bindings:[]};}
    const provider = JSON.stringify({status:state.status,mode:state.mode,activity:publicActivity(state),notice:state.entries.findLast(e=>e.kind==='notice')?.text||'',feedPending:!!state.feedPending,notebookBindings:bindingSnapshot,backend:backend.id,model:state.model||model,effort,busy:state.busy,selectedModel:model,models:pickerModels({backend:backend.id,model,catalog:catalogFor(backend.id)||[]}),versions:desktopHistory});
    if (provider !== lastProvider) { lastProvider = provider; process.stdout.write(`\x1b]777;aesel-provider:${provider}\x07`); }
  }
  if (closing || drawing || splashing || cockpitOpen) return;
  // Stream bursts coalesce at 60 Hz; editing the prompt paints immediately.
  const remaining = immediate ? 0 : 16 - (Date.now() - lastDrawAt);
  if (remaining > 0) {
    if (!redrawTimer) redrawTimer = setTimeout(() => { redrawTimer = null; redraw(); }, remaining);
    return;
  }
  clearTimeout(redrawTimer); redrawTimer = null;
  lastDrawAt = Date.now();
  drawing = true;
  try {
    // At the latest reply only the visible rows need layout. Counting the
    // entire history is needed solely to keep a scrolled viewport anchored.
    if (state.scrollOffset) {
      const count = transcriptLineCount(state, process.stdout.columns || 80, process.stdout.rows || 24, process.env.NO_COLOR !== "1");
      state.scrollOffset = Math.max(0, state.scrollOffset + count - lastTranscriptLines);
      lastTranscriptLines = count;
    }
    state.mascotMs = Date.now() - danceStartedAt;
    state.providerSettings={backend:backend.id,model:state.model||model,effort};
    state.codexRateLimits = backend.id === "codex" ? engine.rateLimits : null;
    state.modelLabel = modelLabel(backend.id, state.model || model);
    state.canPrinter = !process.env.AESEL_DESKTOP && !state.busy && !state.approval && !state.question &&
      !state.about && !state.settings && Boolean(printerOutput(currentPrinterSource()));
    state.canRax = !process.env.AESEL_DESKTOP && Boolean(process.stdin.isTTY) && !state.busy && !state.approval && !state.question && !state.about && !state.settings;
    retitle();
    if (process.env.AESEL_DESKTOP) {
      const prompt=JSON.stringify({text:state.input,cursor:state.cursor,status:state.status,activity:publicActivity(state),feedback:state.busy?requestFeedback(state):state.queued.length?'Gathering your messages':'',hidden:!!(state.approval||state.settings||state.about)});
      if(prompt!==lastPrompt){lastPrompt=prompt;process.stdout.write(`\x1b]777;aesel-prompt:${prompt}\x07`);}
      if(pendingModelGlyphs || resetModelGlyphs){process.stdout.write(`\x1b]777;aesel-output-stream:${JSON.stringify({delta:pendingModelGlyphs,reset:resetModelGlyphs})}\x07`);pendingModelGlyphs="";resetModelGlyphs=false;}
      const conversation=JSON.stringify({hidden:!!(state.settings||state.about),entries:state.entries.filter(e=>notebookConversationEntry(e)&&e.id!=='feed-registration'&&!(e.kind==='error'&&(connectionFailure(e.text)||/^Live push failed: Incomplete or invalid JavaScript/.test(e.text)))&&(e.id!=='autopublish'||e.kind==='error')).map(e=>({id:e.id,kind:e.kind,at:e.at,text:e.kind==='error'?conciseFailure(e.text):e.text}))});
      if(conversation!==lastConversation){lastConversation=conversation;process.stdout.write(`\x1b]777;aesel-conversation:${conversation}\x07`);}
    }
    const voiceView = { heldNotes: midi.held, voiceAvailable: midi.available && !process.env.AESEL_DESKTOP };
    const view = process.env.AESEL_DESKTOP && !state.settings && !state.about ? {...state,...voiceView,desktop:true,entries:[],desktopProsePrompt:!state.approval} : {...state,...voiceView,desktop:!!process.env.AESEL_DESKTOP};
    setPageBackground(slabPalette.background);
    const frame = renderFrame(view, process.stdout.columns, process.stdout.rows, process.env.NO_COLOR !== "1");
    // The renderer says where the bar's cursor cell is, and what plain words
    // stand on each transcript row, on the copy it was given.
    state.voiceAvailable = voiceView.voiceAvailable; // Hit-test the same status layout we drew.
    state.cursorCell = view.cursorCell || null;
    state.topUpHits = view.topUpHits;
    state.askHits = view.askHits || [];
    state.approvalHits = view.approvalHits || [];
    if (view.pageRows) state.pageRows = view.pageRows;
    if (view.letterhead?.length && !closing) {
      const pace = LETTERHEAD_PACE[letterheadMood(view)];
      if (letterheadTimer && letterheadDue - Date.now() > pace) { clearTimeout(letterheadTimer); letterheadTimer = null; }
      if (!letterheadTimer) { letterheadDue = Date.now() + pace; letterheadTimer = setTimeout(letterheadTick, pace); letterheadTimer.unref?.(); }
    }
    // The build ticker on the status bar steps a cell at a time (build-ticker.mjs):
    // one more frame while it is in view, on its own beat, never a second timer.
    if (view.buildTicking && !closing && !buildTickTimer && process.env.AESEL_TICKER !== "off") {
      buildTickTimer = setTimeout(() => { buildTickTimer = null; if (!closing) redraw(); }, TICK_MS - Date.now() % TICK_MS);
      buildTickTimer.unref?.();
    }
    const output = frameDiff.update(frame, process.stdout.columns);
    if (process.env.AESEL_DESKTOP) {
      const layout = JSON.stringify(frameLayout(state, process.stdout.rows));
      if (layout !== lastLayout) { lastLayout = layout; process.stdout.write(`\x1b]777;aesel-layout:${layout}\x07`); }
    }
    // One write per frame: cursor hidden while rows are painted, shown once at
    // the bar, all inside a synchronized update (DEC 2026). Separate writes let
    // Windows terminals flash the cursor at every row the frame passes.
    // Pro leaves the terminal's own cursor on the bar, blinking as it does
    // everywhere else; every other mode hides it and paints its own.
    let tail = "";
    // Hiding and showing the cursor restarts its blink, so typing (a frame per
    // key) made it flicker. Only a large repaint, or a cursor not on screen
    // yet, hides it; a small frame paints and moves it, still shown.
    const cursorMoved = (state.cursorCell ? state.cursorCell.row + ":" + state.cursorCell.col : "") !== cursorMark;
    // The input cursor is painted into the bar (render.mjs), so the terminal's
    // own stays hidden and is never toggled per frame, which is what flickered.
    // AESEL_REAL_CURSOR=1 brings the terminal cursor back.
    const realCursor = process.env.AESEL_REAL_CURSOR === "1";
    const hide = !cursorShown || (output && output.length > 1500);
    if (realCursor && state.cursorCell && !process.env.AESEL_DESKTOP) tail = `\x1b[${state.cursorCell.row};${state.cursorCell.col}H${hide ? "\x1b[2 q\x1b[?25h" : ""}`; // steady block (DECSCUSR)
    else if (cursorShown) tail = "\x1b[?25l";
    if (output) process.stdout.write(process.env.AESEL_DESKTOP ? output + tail : "\x1b[?2026h" + (realCursor && hide ? "\x1b[?25l" : "") + output + tail + "\x1b[?2026l");
    // An idle frame with nothing to paint writes nothing: re-sending the same
    // cursor position makes some terminals restart the blink.
    else if (tail && (hide || cursorMoved)) process.stdout.write(tail);
    cursorMark = state.cursorCell ? state.cursorCell.row + ":" + state.cursorCell.col : "";
    cursorShown = realCursor && Boolean(state.cursorCell);
    tickCursorHue();
  } finally {
    drawing = false;
  }
}

let desktopPending = null;
let desktopAnnounced = null;
let finishing = false, quitVia = "";
let desktopTimer = null;
let desktopHandoff = false;
let desktopSave = Promise.resolve();
let codeTimer;
async function registerThread() {
  clearTimeout(codeTimer);
  const id=state.sessionId;
  if(state.threadCode)return;
  try {
    const code=await claimThreadCode(session,id,state.eggName);
    if(state.sessionId===id){state.threadCode=code;redraw();}
  } catch {
    if(state.sessionId===id && !closing)codeTimer=setTimeout(registerThread,30000).unref();
  }
}
function copyThreadId() {
  return copyText(state.threadCode ? '&'+state.threadCode : state.sessionId, state.threadCode ? 'thread code copied' : 'session ID copied');
}
function captureDesktop() {
  return { logicalThreadId:state.sessionId, recovery:recoveryRequest&&(turnRecovery.active||turnRecovery.providerWaiting||recoveryPaused)?{...recoveryRequest,cadence:undefined}:null, slab:slabSession.snapshot(), publicationVersions:[...pieceVersions], liveTransfer:{sentIdentity:live.lastSentIdentity,published:autopublish.published,publishedAt:autopublish.publishedAt}, ...(live.revision?.version!==undefined?{pieceVersion:live.revision.version}:{}), ...(currentArtifact?{artifactId:currentArtifact.id,artifactVersion:currentArtifact.version}:{}), ...desktopSnapshot({ cwd, backend: backend.id, effort, model, live, state,
    options: { autopublish: autopublish.enabled, mouseEnabled }, engine, handoff, archivedConversation }), ...(transcriptJournal ? {transcriptId:transcriptJournal.header.id}:{}) };
}
function saveDesktopIdle() {
  if (desktopHandoff || closing || finishing) return;
  const snapshot = captureDesktop();
  desktopSave = desktopSave.catch(() => {}).then(() => writeDesktopSession(localSessionPath, snapshot));
  desktopSave.catch((error) => { addEntry("error", `Desktop state could not be saved: ${error.message}`); redraw(); });
}
async function requestDesktop(action) {
  if (!desktopSessionPath || !process.env.AESEL_DESKTOP_CONTROL) {
    addEntry("notice", "Desktop restart/update requires the desktop host."); return redraw();
  }
  if (desktopHandoff || closing) return;
  desktopPending = action;
  if (turnRecovery.active || state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) {
    if (!desktopTimer) {
      if (desktopAnnounced !== action) {
        desktopAnnounced = action;
        // Routine restart scheduling stays out of the conversation.
      }
      desktopTimer = setTimeout(() => { desktopTimer = null; void requestDesktop(desktopPending); }, 300);
      desktopTimer.unref?.();
    }
    return redraw();
  }
  clearTimeout(desktopTimer); desktopTimer = null;
  desktopHandoff = true;
  try {
    // Account for the last edit even if the file watcher's debounce has not fired.
    if (state.medium === "piece" && !autopublishBlocker()) {
      if (live.ahead) await live.push();
      if (autopublish.enabled) {
        autopublish.note(live.source());
        const needed = autopublish.pending;
        const published = await autopublish.flush();
        if (needed && !published) throw new Error("The last save did not publish. Retry after the upload succeeds.");
        if (autopublish.published !== live.source()) throw new Error("The piece changed during upload. Retry restart after it settles.");
      }
    }
    if (turnRecovery.active || state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) throw new Error("New work started while preparing restart; try again when idle.");
    process.stdin.pause();
    await transcriptPending.catch(() => {});
    await desktopSave.catch(() => {});
    await writeDesktopControl({ sessionPath: desktopSessionPath, controlPath: process.env.AESEL_DESKTOP_CONTROL, snapshot: captureDesktop(), action });
    desktopPending = null;
    await finish(75, "handoff");
  } catch (error) {
    desktopPending = null;
    desktopAnnounced = null;
    desktopHandoff = false;
    process.stdin.resume();
startNativeGamepad();
    addEntry("error", `Desktop ${action} stopped: ${error.message}`);
    redraw();
  }
}

// Closing out: the screen folds away like an old set switching off, the
// session ends, and the Terminal window it lived in goes with it.
let closeAfterTurn = false;
async function closeOut() {
  if (closing || finishing) return;
  if (!desktopSessionPath) {
    await shutdownAnimation();
    closeWindowAfterExit();
  }
  return finish(0, "close-out");
}

async function shutdownAnimation() {
  const columns = process.stdout.columns || 80, rows = process.stdout.rows || 24;
  const tick = () => new Promise((resolve) => setTimeout(resolve, 28));
  const middle = Math.floor(rows / 2);
  const band = (height, width, color) => {
    let out = "\x1b[0m\x1b[2J";
    const top = middle - Math.floor(height / 2), left = Math.floor((columns - width) / 2);
    for (let y = Math.max(0, top); y < Math.min(rows, top + height); y += 1) {
      out += `\x1b[${y + 1};${left + 1}H\x1b[48;5;${color}m${" ".repeat(width)}`;
    }
    process.stdout.write(out + "\x1b[0m");
  };
  // Tall to thin, pink to white: the picture drawing in to one bright line.
  for (let h = rows; h > 1; h = Math.floor(h * 0.55)) { band(h, columns, h > rows / 3 ? 213 : 225); await tick(); }
  // The line pulls in to a point.
  for (let w = columns; w > 2; w = Math.floor(w * 0.6)) { band(1, w, 231); await tick(); }
  band(1, 2, 231); await tick(); await tick();
  band(1, 1, 250); await tick(); await tick();
  process.stdout.write("\x1b[0m\x1b[2J\x1b[H");
  await new Promise((resolve) => setTimeout(resolve, 120));
}

// The window outlives the process that asks for it to close, so a detached
// shell closes it a moment after we have exited. Terminal.app only; elsewhere
// the session simply ends.
function closeWindowAfterExit() {
  const tty = slabSession.tty;
  if (process.env.TERM_PROGRAM !== "Apple_Terminal" || !tty) return;
  const dev = `/dev/${tty.replace(/^\/dev\//, "")}`;
  const script = `tell application "Terminal" to repeat with w in windows
repeat with t in tabs of w
try
if (tty of t) is "${dev}" then close w saving no
end try
end repeat
end repeat`;
  spawn("/bin/sh", ["-c", `sleep 0.7; /usr/bin/osascript -e '${script.replace(/'/g, "'\\''")}'`], { detached: true, stdio: "ignore" }).unref();
}

// A pro session makes pieces and publishes them with `ac publish`, which
// reports a successful publish. Ordinary command output can contain piece
// URLs too, especially when reading source or running the repository's tests.
const pieceVersions = new Map(desktopRestored?.publicationVersions || []);
// What the turn in flight has taken, for the line that closes it.
function notePublished(item) {
  const publication = publishedCommand(item, session.handle);
  if (!publication) return;
  const { handle, slug } = publication;
  const version = (pieceVersions.get(slug) || 0) + 1;
  pieceVersions.set(slug, version);
  state.pieceSlug = slug;
  // A published piece outranks whatever media the tools touched on the way
  // there — often the piece's own check screenshot — so the card plays it.
  unwatchMedia();
  state.media = null;
  if (!profile.private) slabSession.artifact("piece", null);
  redraw();
  slabSession.live(`${slug}.mjs`, `aesthetic.computer/@${handle}/${slug}`, `${handle}/${slug}`, { source: "publication" });
  slabSession.published();
  slabSession.revision({ version, revision: "", updatedAt: new Date().toISOString() });
}

// Read the account's braincells: what is left of today's free allowance plus
// what was bought. Quietly keeps the last number when the site can't be reached.
let braincellsAt = 0, readingBraincells = false;
let walletWait = null;
const walletOwner = () => session.read()?.user?.sub;
let meterOwner = walletOwner();

// Out of braincells, the pause offers the ways on: buy more, or go on with an
// engine already on this computer (local-engines.mjs), which the person's own
// sign-in or key pays for. Doing nothing waits for a top-up or for the
// allowance to come back at midnight UTC. Each is a number, taken while
// nothing is typed.
const BRAINCELLS_PAGE = "https://aesthetic.computer/braincells/";
function walletChoices() {
  return [{ label: "buy more braincells", buy: true },
    ...foundEngines.map(engine => ({ label: `go on with ${engine.name}, ${/key/.test(engine.how) ? "your key pays" : "your plan pays"}`, engine }))];
}
async function takeWalletChoice(choice) {
  if (choice.buy) return openOutside(BRAINCELLS_PAGE, "the braincells page");
  const next = backendFor(choice.engine.id);
  const last = [...state.entries].reverse().find(entry => entry.kind === "user")?.text || "";
  await engine.interrupt().catch(() => {});
  for (let i = 0; i < 40 && state.busy; i++) await new Promise(resolve => setTimeout(resolve, 100));
  const result = await restartEngine("", next, next.defaultModel, "", { drain: false });
  if (!result?.ok) return;
  addEntry("notice", `On ${choice.engine.name} now, ${choice.engine.how}: no braincells spent.${last ? " Your last message goes again." : ""}`);
  if (last) enqueueUserMessage(last); else redraw();
}

async function waitForBraincells({required, previousFunding, signal}) {
  signal.throwIfAborted();
  const owner = walletOwner();
  let baseline = previousFunding?.purchased ?? 0;
  let freeBaseline = previousFunding?.remaining ?? 0;
  state.walletChoices = walletChoices().map(choice => choice.label);
  state.walletPausedAt = Date.now();
  state.status = "waiting for braincells";
  slabSession.awaitingInput(state.status);
  redraw();
  let abort;
  try {
    const funding = await new Promise((resolve, reject) => {
      abort = () => reject(signal.reason);
      signal.addEventListener("abort", abort, {once:true});
      walletWait = ({remaining, purchased}) => {
        // A legacy relay omits the hold size. Try a positive balance once,
        // then require a rise before retrying the same refused request.
        const increased = purchased > baseline;
        const funded = Number.isSafeInteger(required) && required > 0
          ? purchased >= required && (!previousFunding || increased) : increased;
        baseline = Math.min(baseline, purchased);
        if (remaining > freeBaseline || funded) resolve({remaining, purchased});
        freeBaseline = Math.min(freeBaseline, remaining);
      };
      braincellsAt = 0;
      void refreshBraincells();
    });
    signal.throwIfAborted();
    if (walletOwner() !== owner) throw new DOMException("Account changed", "AbortError");
    state.status = "connecting";
    slabSession.working();
    return funding;
  } finally {
    signal.removeEventListener("abort", abort);
    walletWait = null;
    state.walletPausedAt = null;
    if (state.busy && !finishing) startDance();
    redraw();
  }
}
// The meter rolls to a new balance rather than jumping, so a charge is seen
// leaving. `state.braincells` is what is drawn; `braincellsHeld` is the truth.
let braincellsHeld = null, braincellsRoll = null;
function setBraincells(total) {
  if (braincellsHeld === total) return;
  braincellsHeld = total;
  if (!Number.isFinite(state.braincells) || !process.stdout.isTTY) { state.braincells = total; return redraw(); }
  braincellsRoll ||= setInterval(() => {
    state.braincells = rollToward(state.braincells, braincellsHeld);
    if (state.braincells === braincellsHeld) { clearInterval(braincellsRoll); braincellsRoll = null; }
    redraw();
  }, 40);
  braincellsRoll.unref?.();
}
async function refreshBraincells() {
  if (closing || finishing || readingBraincells || backend.id !== "ac" || !session.signedIn || Date.now() - braincellsAt < 3000) return;
  const owner = walletOwner(), wait = walletWait, source = engine;
  readingBraincells = true;
  braincellsAt = Date.now();
  try {
    const token = await session.token();
    const response = await fetch(`${SITE}/api/aesel-credits`, { headers: { Authorization: `Bearer ${token}`, "User-Agent": USER_AGENT }, signal: AbortSignal.timeout(15000) });
    if (!response.ok) return;
    const body = await response.json();
    if (closing || finishing || source !== engine || owner !== walletOwner() || wait !== walletWait) return;
    if (![body.remaining, body.purchased].every(Number.isFinite)) return;
    setBraincells(body.remaining + body.purchased);
    wait?.(body);
    // A curator's menu: lock the picker to it and move onto its default when
    // the current model is not on it (Automatic included). Idle only.
    const menu = setCuration(body.curation);
    if (menu && backend.id === "ac" && curatedChoice(model) !== model && !state.busy) await restartEngine("Curated model", backend, curatedChoice(model));
  } catch {} finally { readingBraincells = false; }
}

// Become the new code without closing the window: shut down as a quit would,
// then replace this process with a fresh one on the same thread. Windows has
// no execve (Node 24 defines it and throws), so there the new code runs as a
// child on the same console and this process exits with its code.
const canReify = process.platform === "win32" || typeof process.execve === "function";
function becomeNewCode(argv) {
  if (process.platform !== "win32") return process.execve(process.execPath, [process.execPath, ...argv], process.env);
  const child = spawnSync(process.execPath, argv, { stdio: "inherit", env: process.env, windowsHide: false });
  process.exit(child.status ?? 1);
}
let restartArgs = null, updateReload = false;
function requestReify({ update = false } = {}) {
  updateReload ||= update;
  if (desktopSessionPath) { void requestDesktop("restart"); return "queued"; }
  if (closing || finishing) throw new Error("Aesel is already closing");
  if (!canReify) throw new Error("This Node version cannot reify in place");
  reifyPending = true;
  const attempt = async () => {
    reifyTimer = null;
    if (!reifyPending || closing || finishing) return;
    if (windowBusy()) {
      reifyTimer = setTimeout(attempt, 150); return;
    }
    await restartInPlace();
  };
  // Return the control response before replacing an idle process. During a
  // turn this waits for its final message; queued prompts stay behind reify.
  if (!reifyTimer) reifyTimer = setTimeout(attempt, 150);
  return "queued";
}
// Upgrade: what /update does, for an agent. Answers at once and finishes behind
// the reply — an install waits for a quiet window, downloads, then reifies.
//   queued  an install or a restart onto pulled code is on its way
//   current nothing newer than what is running
//   behind  a checkout whose release is out: it needs a git pull first
async function requestUpgrade() {
  if (desktopSessionPath) return void requestDesktop("update"), "queued";
  if (closing || finishing) throw new Error("Aesel is already closing");
  if (autoUpdating || reifyPending) return "queued";
  if (isNewer(currentVersion(), aeselVersion)) return requestReify({update:true});
  if (installed()) {
    const update = await checkForUpdate({ force: true });
    if (!update) return isNewer(currentVersion(), aeselVersion) ? requestReify({update:true}) : "current";
    void autoUpdate(update, { asked: true });
    return "queued";
  }
  return state.update?.kind === "behind" ? "behind" : "current";
}
// `/reify watch`: every save under src/ reifies the window onto the new code.
// The flag rides in the environment, which execve hands to the next process,
// so the watch outlives the reify it causes. A save that fails the reify
// check is reported and the window keeps running; the next save tries again.
let stopSourceWatch = null;
const reifyWatching = () => !!stopSourceWatch;
function setReifyWatch(on) {
  stopSourceWatch?.(); stopSourceWatch = null;
  if (on) stopSourceWatch = watchSource(fileURLToPath(new URL(".", import.meta.url)), (files) => {
    if (reifyPending) return;
    flash(`${files[0]}${files.length > 1 ? ` +${files.length - 1}` : ""} saved · reifying`);
    try { requestReify({update:true}); } catch (error) { addEntry("error", errorText(error)); redraw(); }
  });
  if (on && !stopSourceWatch) addEntry("error", "Cannot watch aesel/src on this system");
  if (stopSourceWatch) process.env.AESEL_REIFY_WATCH = "1"; else delete process.env.AESEL_REIFY_WATCH;
}

async function restartInPlace() {
  if (turnRecovery.active || state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) {
    flash("wait for this turn and uploads to finish, then /restart");
    return redraw();
  }
  if (!canReify) {
    addEntry("error", "This Node version cannot restart in place. Upgrade Node, then reopen Aesel.");
    return redraw();
  }
  try {
    execFileSync(process.execPath, ["--experimental-vm-modules", "--no-warnings",
      fileURLToPath(new URL("../bin/reify-check.mjs", import.meta.url)),
      fileURLToPath(new URL(".", import.meta.url))], {timeout: 15000, stdio: ["ignore", "pipe", "pipe"]});
  } catch (error) {
    reifyPending = false;
    addEntry("error", `Reify stopped: ${cleanText(error.stderr?.toString() || error.message)}`);
    redraw(); drainQueue(); return;
  }
  // The window comes back as it is now, not as it was launched: the provider
  // and model chosen since, the thread, draft, and selected artifact. finish
  // saves that snapshot before replacing the process. Never replay --prompt.
  const replaced = new Set(["--resume", "--backend", "--model", "--effort", "--prompt", "--piece", "--medium", "--genre", "--runtime", "--checkpoint", "--session-id"]);
  const args = arguments_.filter((a, i, all) => a !== "--continue-session" && !replaced.has(a) && !replaced.has(all[i - 1]));
  args.push("--continue-session", "--checkpoint", reifyCheckpointPath, "--session-id", slabSession.sessionId);
  args.push("--backend", backend.id);
  if (model) args.push("--model", model);
  if (engine.threadId) args.push("--resume", engine.threadId);
  // The room that was open comes back open (read below, beside the watch).
  if (state.chat?.open) process.env.AESEL_REIFY_ROOM = state.chat.room; else delete process.env.AESEL_REIFY_ROOM;
  restartArgs = args;
  return finish(0, "reify");
}

function interruptTurn() {
  if (performanceAbort) return performanceAbort.abort();
  state.interruptFor="user";turnRecovery.reset();
  state.status = "interrupting";
  redraw();
  engine.interrupt().catch((error) => {
    if(state.status!=='interrupting')return;
    engine.close();engine.turnId=null;recoveryNeedsReconnect=true;
    cancelRecovery();addEntry('notice',`Connection stopped: ${conciseFailure(error)}`);redraw();
  });
}

// `via` names what asked for the close (a key, a command, a signal); it goes in
// the transcript's closed event, so a quit nobody meant can be traced.
async function finish(code = 0, via = "") {
  if (closing || finishing) return;
  finishing = true;
  quitVia = via;
  directJobs.kill();
  if(turnRecovery.active)cancelRecovery();
  clearTimeout(reifyTimer); reifyTimer = null;
  clearTimeout(desktopTimer); desktopTimer = null;
  if (code !== 75) {
    try {
      if (state.busy) {
        if (!engine.turnId) throw new Error("Wait for the current operation before quitting.");
        await new Promise((resolve, reject) => {
          const done = (error) => { clearTimeout(timer); engine.off("notification", listener); error ? reject(error) : resolve(); };
          const listener = ({ method }) => { if (method === "turn/completed") done(); };
          const timer = setTimeout(() => done(new Error("The current turn has not stopped yet; retry quit when idle.")), 5000);
          engine.on("notification", listener);
          // A quit stops the turn but is not a decision about the follow-ups
          // typed behind it: they stay queued, are saved, and resume sends them.
          state.interruptFor = "quit";
          Promise.resolve(engine.interrupt()).catch(done);
        });
      }
      process.stdin.pause();
      if (restartArgs && autopublish.pending) {
        if (!await autopublish.flush()) throw new Error("The last save did not publish; it must finish before reifying.");
      }
      await transcriptPending.catch(() => {});
      await desktopSave.catch(() => {});
      const snapshot = captureDesktop();
      await writeDesktopSession(localSessionPath, snapshot);
      if (restartArgs && reifyCheckpointPath !== localSessionPath) await writeDesktopSession(reifyCheckpointPath, snapshot);
      if(desktopSessionPath) process.stdout.write('\x1b]777;aesel-phase:closing\x07');
    } catch (error) {
      addEntry("error", `Cannot ${restartArgs ? "reify" : "quit"} safely: session state could not be saved (${error.message}).`);
      finishing = false;
      if (state.interruptFor === "quit") state.interruptFor = null;
      restartArgs = null; reifyPending = false;
      process.stdin.resume();
startNativeGamepad();
      redraw(); return;
    }
  }
  await transcriptPending.catch(() => {});
  closing = true;
  state.amail?.dispose();
  state.chat?.close();
  slabPalette.close();
  turnRecovery.reset();clearTimeout(reconnectTimer);
  performanceAbort?.abort();
  resetSource();
  session.unwatch();
  const pending = autopublish.pending || autopublish.running;
  live.unwatch();
  audience.close();
  clearInterval(inboxPoll);
  missions.close(Boolean(restartArgs));
  // Both before the marker goes: a sender that finds the socket path in a
  // marker and no marker at all should be told the same thing — nobody home.
  await inbox.close().catch(() => {});
  await Promise.resolve(memories.flush(1500)).catch(() => {}); memories.close();
  sounds.close();
  midi.close();
  shape.close();
  slabSession.close({preserve: Boolean(restartArgs)});
  transcript.event("engine", { status: "closed", engine: backend.id, model: state.model || model,
    // Why it closed, so a reader does not take a reify for a crash.
    reason: restartArgs ? "reify" : code === 143 ? "terminated" : code === 75 ? "handoff" : code ? "error" : "quit", code, ...(quitVia ? { via: quitVia } : {}) });
  transcript.close();
  engine.close();
  surfaceControls.close();
  // Bounded: the screen is still the alt-screen here with the keys off, so a
  // bridge that never closes would read as a frozen terminal.
  await Promise.race([Promise.resolve(harnessBridge.close()).catch(() => {}), new Promise(resolve => setTimeout(resolve, 1500).unref())]);
  draftBroadcast.close();
  if (restartArgs && updateReload && frameDiff.lines?.length && !desktopSessionPath && process.env.TERM !== "dumb") {
    for (let phase = 0; phase < 4; phase++) {
      const frame = reloadFrame(frameDiff.lines, frameDiff.columns, phase, process.env.NO_COLOR !== "1");
      process.stdout.write("\x1b[?25l" + frame.split("\n").map((row,i) => "\x1b[" + (i+1) + ";1H" + row).join(""));
      await new Promise(resolve => setTimeout(resolve, 65));
    }
  }
  if (!restartArgs) process.stdin.setRawMode(false);
  process.stdin.pause();
  if(!desktopSessionPath) process.stdout.write(MOUSE_OFF + "\x1b[?2004l\x1b[0 q\x1b]112\x07\x1b[?25h\x1b[?1049l");
  process.exitCode = code;
  // The last save has to land. Quitting a second after an edit would otherwise
  // drop it — auto-publish coalesces, and the timer it was waiting on dies with
  // the process. This runs after the screen is handed back, so it prints as
  // ordinary terminal output rather than into a frame that is already gone.
  if (pending) {
    process.stdout.write("publishing the last save…\n");
    try {
      const result = await autopublish.flush();
      process.stdout.write(result ? `${result.route}\n` : "the last save did not publish\n");
    } catch {
      process.stdout.write("the last save did not publish\n");
    }
  }
  // The blank goes last: an untouched piece is deleted, and deleting it before
  // a flush would publish an empty file or nothing at all.
  // Keep the saved thread’s piece, including an untouched blank, resumable.
  // All durable saves/uploads above have settled; sockets must not delay desktop exit.
  if(desktopSessionPath) process.exit(code);
  // A terminal session leaves once its loop drains. A handle left open (a
  // child slow to die, a socket) must not keep a quit process alive behind
  // the shell prompt, so this unref'd timer ends it if the loop has not.
  if (!restartArgs) setTimeout(() => process.exit(code), 2000).unref();
  if (restartArgs && canReify) {
    if (repairDirectory) process.env.AESEL_REPAIR_DIR = repairDirectory;
    becomeNewCode([...process.execArgv, fileURLToPath(new URL('./launch.mjs',import.meta.url)), ...restartArgs]);
  }
}

function errorText(error) {
  return cleanText(error?.message || error || "unknown error");
}

// Track the piece under work from the files the agent touches. The QR code
// addresses the channel rather than the file, so it stays valid across a
// retarget; only the name in the header changes.
function notePiece(file) {
  // Pro has no piece to follow: the header names the directory and stays put.
  if (state.medium !== "piece" || !file) return;
  if (pro) {
    if (/\.(mjs|lisp)$/i.test(file)) state.editedPiece = path.resolve(cwd, file);
    return;
  }
  // A private session follows the file but does not watch it — watching is
  // what pushes, and nothing leaves the machine.
  if (live.retarget(file) && networked) live.watch(liveError);
  state.piece = `${live.slug}${live.runtime.extension}`;
  // Editing the piece brings focus back to it from the last file made.
  if (path.resolve(cwd, file) === live.file) blurMedia();
}

let recoveryRequest=desktopRestored?.recovery||null,recoveryNeedsReconnect=false,recoveryPaused=Boolean(recoveryRequest);
const completedTurns=new Set();
if(recoveryPaused)state.recoveryNotice='Recovery paused · /retry';
const turnRecovery=new TurnRecovery({
  changed:notice=>{state.recoveryNotice=notice;redraw();},
  exhausted:error=>{
    recoveryPaused=true;state.busy=false;state.status='failed';
    updateEntry('engine-recovery','error',`Connection recovery paused: ${conciseFailure(error)} · /retry to continue`);
    missions.board.phase("paused");
    slabSession.awaitingInput('connection recovery paused');saveDesktopIdle();redraw();
  },
  stalled:()=>recoverEngine(new Error('The provider connection timed out.'),{reconnect:true}),
  run:async({isCurrent})=>{
    if(closing||finishing||!isCurrent())return;
    if(recoveryNeedsReconnect){
      const result=await restartEngine('Connection',backend,model,effort,{drain:false,recovering:true});
      if(!result?.ok)throw result?.cause||new Error(result?.error||'Could not reconnect');
      recoveryNeedsReconnect=false;
    }
    if(!isCurrent()||closing||finishing)return;
    const request=recoveryRequest;
    if(request){
      const text=request.accepted ? CONTINUE_INTERRUPTED_TURN : request.submitted
        ? `${CONTINUE_INTERRUPTED_TURN}\nThe interrupted request was: ${request.text}` : request.text;
      await startTurn(text,{from:request.from,recovery:true});
    }else{state.status='ready';state.busy=false;setImmediate(drainQueue);}
  },
});
function recoverEngine(error,{reconnect=false}={}){
  missions.board.phase("retrying");
  if(closing||finishing)return;
  if (backend.id === "codex" && /thread (?:not found|.*already has an active writer)/i.test(error?.message || "")) {
    engine.threadId = null; // A new provider thread receives the checkpoint conversation.
    if (recoveryRequest && !recoveryRequest.accepted) recoveryRequest.submitted = false;
  }
  recoveryNeedsReconnect ||= reconnect;
  recoveryPaused=false;
  // A terminal failure cannot keep the spinner or an approval drawer alive.
  state.busy=false;state.status='reconnecting';engine.turnId=null;
  approvalQueue.pending=[];state.approval=null;
  state.activityTools?.clear();state.toolsNow?.clear();state.toolNow='';
  state.activityStage='';state.activityText='';state.activityIntent='';
  if(reconnect)engine.close();
  slabSession.awaitingInput('reconnecting');
  turnRecovery.schedule(error);saveDesktopIdle();redraw();
}
function cancelRecovery(){
  missions.board.phase('paused');
  if(turnRecovery.active&&state.busy){engine.close();recoveryNeedsReconnect=true;}
  turnRecovery.reset();recoveryPaused=true;state.recoveryNotice='Recovery stopped · /retry';
  state.busy=false;state.status='ready';slabSession.interrupted();saveDesktopIdle();redraw();
}
function requestRecoveryRetry(){
  if(state.busy&&!turnRecovery.providerWaiting)throw Error('Wait for the current turn, or stop it before retrying.');
  if(turnRecovery.active)return 'queued';
  if(!recoveryRequest)throw Error('There is no interrupted request to retry.');
  const reconnect=turnRecovery.providerWaiting||recoveryNeedsReconnect||engine.closed;
  turnRecovery.reset();recoveryPaused=false;
  recoverEngine(new Error('Connection lost'),{reconnect});return 'queued';
}

let reconnectTimer=null,reconnectDelay=3000,hostOffline=false;
function lostConnection(error){
  if(!connectionFailure(error))return false;
  state.connectionNotice='offline · changes kept locally';
  if(!reconnectTimer&&!closing){reconnectTimer=setTimeout(checkConnection,reconnectDelay);reconnectTimer.unref();}
  redraw();return true;
}
async function checkConnection(){
  reconnectTimer=null;if(closing)return;
  try{
    if(hostOffline)throw Error('internet disconnected');
    const response=await fetch(`${SITE}/`,{method:'HEAD',headers:{'User-Agent':USER_AGENT},signal:AbortSignal.timeout(5000)});if(!response.ok)throw Error('network error');
    state.connectionNotice='';reconnectDelay=3000;
    if(networked&&state.medium==='piece'&&!liveOperation){if(live.ahead)await live.push();if(autopublish.enabled&&!autopublishBlocker()){autopublish.note(live.source());await autopublish.flush();}}
    redraw();drainQueue();
  }catch(error){if(connectionFailure(error)){reconnectDelay=Math.min(60000,reconnectDelay*2);lostConnection(error);}else{liveError(error);redraw();drainQueue();}}
}
function liveError(error) {
  if(lostConnection(error))return;
  if(/Incomplete or invalid JavaScript/.test(errorText(error))){try{selectRuntimeFeedback();runtimeFeedback.log({level:'error',text:conciseFailure(error)});}catch{}state.previewNotice='editing · previous preview kept';redraw();return;}
  updateEntry('live-error','error',conciseFailure(error));redraw();
}

// One line in the transcript, rewritten in place. Auto-publish runs on its own
// every few seconds for a whole session; it does not get to push the
// conversation off the screen doing it.
const AUTOPUBLISH_ENTRY = "autopublish";

autopublish.on("start", () => {
  if (!quiet) updateEntry(AUTOPUBLISH_ENTRY, "publish", `Publishing ${live.slug}…`);
  redraw();
});

autopublish.on("published", (result) => {
  if(result.verified){slabSession.published();state.connectionNotice='';}
  state.feedPending=!!result.registration?.error;state.entries=state.entries.filter(e=>e.id!=='feed-registration');
  // The terminal says it once, on the status line, and lets it go.
  if (quiet) { flash(`published ${result.version ? `v${result.version} ` : ""}· ${String(result.route || "").replace(/^https?:\/\//, "")}`); return redraw(); }
  updateEntry(
    AUTOPUBLISH_ENTRY,
    "publish",
    `${result.route} · auto${result.verified ? "" : " · uploaded, not yet readable"}`,
  );
  redraw();
});

autopublish.on("failed", (error) => {
  if(lostConnection(error))return;
  updateEntry(AUTOPUBLISH_ENTRY, 'error', `Publish: ${conciseFailure(error)}`);
  redraw();
});

// Who is watching. The channel is the piece's public route once a handle has
// resolved, which is the same name the published address carries — so the count
// is of people at the address on the splash, not of some private side channel.
const audience = new Audience({ channel: live.channel });

audience.on("change", (report) => {
  if (state.medium !== "piece") return;
  state.audience = report;
  redraw();
});

// What the piece looks like from inside the browsers running it. Rides the
// audience's socket — one connection, two readouts.
const runtimeFeedback=new RuntimeFeedback(cwd);
function selectRuntimeFeedback(){
  if(state.medium!=='piece')return;
  runtimeFeedback.select({channel:live.channel,revision:createHash('sha256').update(live.source()).digest('hex'),version:live.revision?.version ?? state.pieceVersion ?? 0,piece:live.file});
}
const health = new Diagnostics({
  channel: live.channel,
  token: async () => {
    if (!session.signedIn) return null;
    try {
      return await session.token();
    } catch {
      return null;
    }
  },
});

audience.on("open", () => {
  health.attach((type, content) => audience.send(type, content)).catch(() => {});
});
audience.on("message", (message) => health.receive(message));

health.on("change", (report) => {
  if (state.medium !== "piece") return;
  state.health = report;
  selectRuntimeFeedback();runtimeFeedback.frame(report.frame);
  redraw();
});

// An error from the piece is news, so it goes in the transcript rather than
// only into a counter the user has to notice.
health.on("log", (line) => {
  if (state.medium !== "piece") return;
  selectRuntimeFeedback();runtimeFeedback.log(line);
  if(line.level!=="error")return;
  if(!lostConnection(line.text))updateEntry("piece-error","error",`Piece: ${conciseFailure(line.text)}`);
  redraw();
});

// Follow the piece: a sign-in turns the fallback channel into `@handle/slug`,
// and a rename or a retarget moves it again.
function refreshAudience() {
  if (state.medium !== "piece") return;
  audience.watch(live.channel);
  health.watch(live.channel).catch(() => {});
}

function refreshQr() {
  if (state.medium !== 'piece') {
    if (picturePublication?.handle !== session.handle) picturePublication = null;
    const address = artifactShareAddress();
    state.qr = null;
    slabSession.live(currentArtifact?.name || '', address);
    return;
  }
  state.qr = null;
  // The rock in the menu bar carries the same address. `/qr` hides the code in
  // here, not out there — the rock is a different surface with its own room,
  // and hiding one is no reason to blank the other.
  slabSession.live(`${live.slug}${live.runtime.extension}`, live.scanUrl, live.channel);
  if (process.env.AESEL_KEEP_PREVIEW === '1' && desktopRestored?.liveTransfer?.publishedAt && desktopRestored?.live?.file === live.file) slabSession.published();
  selectRuntimeFeedback();
  // The scanned address and the watched channel are the same name, so whatever
  // moved one moved the other.
  refreshAudience();
}

function toolBufferLine(item, status) {
  let label = toolLabel(item);
  if (item.type === "fileChange" || (item.type === "mcpToolCall" && item.server)) label = toolDetail(item);
  if (item.type === "commandExecution" && label === "running a command") {
    const command = toolDetail(item).replace(/^\$ /, "");
    const executable = command.match(/^(?:[\w./-]+\/)?([\w.-]+)(?:\s|$)/)?.[1];
    if (executable) label += " · " + executable;
  }
  const mark = status === "running" ? "› " : status === "failed" ? "× " : "✓ ";
  const exit = status === "failed" && Number.isInteger(item.exitCode) ? " · exit " + item.exitCode : "";
  return mark + clipText(cleanText(label), 100) + exit;
}
function itemSummary(item) {
  if (!item) return null;
  if (item.type === "commandExecution") return { kind: "command", text: item.command };
  if (item.type === "fileChange") {
    const paths = (item.changes || []).map((change) => change.path).filter(Boolean);
    if (item.path) paths.push(item.path);
    for (const file of paths) notePiece(file);
    return { kind: "change", text: paths.join(", ") || "workspace files" };
  }
  if (item.type === "mcpToolCall") return { kind: "command", text: `${item.server} · ${item.tool}` };
  if (item.type === "dynamicToolCall") return { kind: "command", text: item.tool };
  return null;
}

// Focus: the card shows whatever was made last. The png a brush just wrote,
// the mp4 ffmpeg just finished, the filename under it; then the piece again
// once the agent edits the piece (notePiece), or the artifact once it makes
// a new revision (announceArtifact). Every tool call is read twice, when it
// starts and when it ends, because the file a command is about to write only
// exists once it has run; a command's file counts only if it was written
// during the call. A pin holds the card against all of it. A private
// session keeps the file to itself; the status line still names it.
const mediaStarts = new Map();
function noteMedia(item, done = false) {
  if (!item?.id) return;
  const since = mediaStarts.get(item.id) ?? Date.now();
  if (done) mediaStarts.delete(item.id); else mediaStarts.set(item.id, since);
  focusMedia(madeMedia(item, cwd, since), "tool-input");
}
// A typed message that names a file the card has shown ("swap to the webp")
// turns the card to it before the turn starts.
function noteNamedMedia(text) {
  focusMedia(namedMedia(text, state.mediaRecent, cwd), "named");
}
function focusMedia(next, source) {
  if (state.media?.source === "pinned" || !mediaChanged(state.media, next)) return;
  state.media = { ...next, source, version: (state.media?.version || 0) + 1 };
  rememberMedia(next);
  transcript.event("media", { path: next.path, mime: next.mime, kind: next.kind });
  if (profile.private) return;
  // A borrowed `/preview notepat` holds against the tools, not against asking.
  if (source === "named") slabSession.preview("");
  slabSession.artifact(next.kind, { path: next.path, mime: next.mime, name: next.name, version: state.media.version, artifactId: slabSession.sessionId });
}
// Hand the card back to the piece or artifact: focus left the file.
function blurMedia() {
  if (!state.media || state.media.source === "pinned") return;
  state.media = null;
  if (!profile.private) slabSession.artifact("piece", null);
}

// A file pinned with `/preview out/track.mp3` holds the card until a bare
// `/preview`, whatever the tools touch meanwhile, and every write to it — a
// render finishing — reloads the card. Survives a reify: the pin is in
// state.media and the watch is taken up again at start.
let unwatchMedia = () => {};
function pinMedia(media) {
  unwatchMedia();
  state.media = { ...media, source: "pinned", version: (state.media?.version || 0) + 1 };
  rememberMedia(media);
  const show = () => {
    if (profile.private) return;
    const { kind, path, mime, name, version } = state.media;
    slabSession.artifact(kind, { path, mime, name, version, artifactId: slabSession.sessionId });
  };
  show();
  unwatchMedia = watchMedia(media, (next) => {
    if (state.media?.source !== "pinned" || state.media.path !== next.path) return;
    state.media = { ...next, source: "pinned", version: state.media.version + 1 };
    show();
    redraw();
  });
}
// `/play` runs a built file in its core and draws the screen in the column
// the scan code uses. The core is loaded on first use, so a session that
// never plays pays nothing. The machine runs at its own frame rate and the
// terminal is drawn a third as often; a build that rewrites the file starts
// a fresh machine.
const PLAY_DRAW_MS = 50;
let playing = null;
function stopPlaying() {
  if (!playing) return false;
  if (playing.timer) clearInterval(playing.timer);
  playing.unwatch();
  playing.unpad?.();
  playing.stream?.stop();
  playing = null;
  state.screen = null;
  return true;
}
async function startPlaying(file) {
  stopPlaying();
  const { Console } = await import("./cores.mjs");
  const machine = await Console.open(file);
  const { core } = machine;
  let last = Date.now(), owed = 0;
  const draw = () => {
    // The transcript keeps at least 24 columns; the screen takes what is left, up to its own width.
    const room = screenSize(core.width, core.height, Math.min(core.width, Math.floor((process.stdout.columns || 80) * 0.5)), Math.max(1, (process.stdout.rows || 24) - 8));
    state.screen = screenBlock(machine.frame(), core.width, core.height, room.columns, room.rows);
    redraw();
  };
  const tick = () => {
    const now = Date.now();
    owed += ((now - last) / 1000) * core.fps;
    last = now;
    // After a stall the machine skips ahead no further than a tenth of a second.
    const frames = Math.min(Math.floor(owed), Math.ceil(core.fps / 10));
    owed = Math.min(owed - frames, 1);
    if (frames > 0) {
      // Buttons are settled a frame at a time, so a tap ends on its frame.
      for (let i = 0; i < frames; i++) { machine.hold(pad.held(machine.frames)); machine.step(1); }
      draw();
    }
  };
  const pad = new Pad(core.buttons);
  const unpad = watchGamepad((pads) => pad.report(pads));
  const watched = { path: machine.file, name: path.basename(machine.file), mtimeMs: 0 };
  const unwatch = watchMedia(watched, () => {
    machine.reload().then((fresh) => { if (fresh && playing?.machine === machine) draw(); })
      .catch((error) => { addEntry("error", `Play: ${errorText(error)}`); stopPlaying(); redraw(); });
  });
  const timer = setInterval(tick, PLAY_DRAW_MS);
  timer.unref?.();
  // Keys go to the machine from the start; Esc gives them back to the prompt.
  playing = { machine, timer, unwatch, pad, unpad, keys: true };
  draw();
  return machine;
}

// A kind with no core here plays in an app the machine has: a video in
// QuickTime or VLC. The app is opened once in front, then again behind the
// terminal each time the file is written, which is how a new render is shown.
async function startPlayingOutside(media, wanted) {
  stopPlaying();
  const player = await pickPlayer(media.kind, wanted);
  if (wanted) await choose(media.kind, player.id);
  if (player.here) {
    // The film loops in the side column. A new render starts the stream over.
    const { openStream } = await import("./core-stream.mjs");
    const session = { file: media.path, unwatch: () => {}, stream: null, timer: null };
    const open = async () => {
      session.stream?.stop();
      session.stream = await openStream(media.path, { onEnd: () => { if (playing === session) { stopPlaying(); addEntry("notice", `${media.name} stopped playing`); redraw(); } } });
    };
    await open();
    session.timer = setInterval(() => {
      const { stream } = session, frame = stream.next();
      if (!frame) return;
      const room = screenSize(stream.width, stream.height, Math.min(stream.width, Math.floor((process.stdout.columns || 80) * 0.5)), Math.max(1, (process.stdout.rows || 24) - 8));
      state.screen = screenBlock(frame, stream.width, stream.height, room.columns, room.rows);
      redraw();
    }, 1000 / session.stream.fps);
    session.timer.unref?.();
    session.unwatch = watchMedia(media, () => { if (playing === session) open().catch((error) => { addEntry("error", `Play: ${errorText(error)}`); stopPlaying(); redraw(); }); });
    playing = session;
    return player;
  }
  launch(player, media.path);
  const unwatch = watchMedia(media, (next) => { if (playing?.file === media.path) launch(player, next.path, { quiet: true }); });
  playing = { file: media.path, unwatch };
  return player;
}

// The files this session’s card has shown, newest first.
function rememberMedia(media) {
  const recent = (state.mediaRecent || []).filter((path) => path !== media.path);
  state.mediaRecent = [media.path, ...recent].slice(0, 8);
}
// Right-click the media name for the files the card has shown, to put one back on it
// and keep it there, then what can be done with the one showing now.
function openMediaDropdown() {
  const current = state.media?.path;
  const paths = [...new Set([current, ...(state.mediaRecent || [])].filter(Boolean))];
  const files = paths.map((file) => mediaFile(file, cwd)).filter(Boolean);
  const items = files.map((media) => ({
    file: media.path,
    label: `${media.path === current ? "● " : "  "}${media.glyph} ${media.name}`,
    detail: fishPath(path.dirname(media.path)),
  }));
  if (state.subject) items.push({ act: "unsubject", label: "  ✕ not about it", detail: `the next message drops ${state.subject.name}` });
  if (current && mediaFile(current, cwd)) {
    if (state.media.source === "pinned") items.push({ act: "unpin", label: "  ⊘ unpin", detail: "the card follows the tools again" });
    else items.push({ act: "pin", file: current, label: "  ⦿ pin", detail: "hold it on the card, reload on every write" });
    // Public, so it asks once more before anything leaves the machine.
    if (session.handle && (state.media.size || 0) <= MAX_BYTES) items.push({ act: "mime", label: "  ⇪ post to mime.ac", detail: `public, as @${session.handle}` });
    items.push(
      { act: "open", label: "  ↗ open", detail: "in its own app" },
      { act: "reveal", label: "  ⌕ reveal", detail: "in Finder" },
      { act: "copy", label: "  ⧉ copy path", detail: "" },
    );
  }
  state.dropdown = { kind: "media", title: "media", items, index: Math.max(0, items.findIndex((item) => item.file === current && !item.act)), loading: false };
  redraw();
}
function chooseMedia(item) {
  const current = state.media?.path;
  if (item.act === "mime" && current) {
    state.dropdown = { kind: "media", title: "post to mime.ac?", index: 0, loading: false, items: [
      { act: "mime-yes", file: current, label: `  ⇪ yes, post ${path.basename(current)}`, detail: `public on mime.ac as @${session.handle}` },
      { act: "cancel", label: "  cancel", detail: "" },
    ] };
    return redraw();
  }
  state.dropdown = null;
  if (item.act === "mime-yes") { void postToMime(item.file); return redraw(); }
  if (item.act === "cancel") return redraw();
  if (item.file && (!item.act || item.act === "pin")) {
    const media = mediaFile(item.file, cwd);
    if (!media) { addEntry("error", `${path.basename(item.file)} is gone`); return redraw(); }
    slabSession.preview("");
    pinMedia(media);
    // Picking a file is also saying what the next message is about, so the
    // message can be short: "louder in the lift".
    if (!item.act) state.subject = { path: media.path, name: media.name, glyph: media.glyph, mime: media.mime };
    flash(item.act ? `${media.name} pinned · reloads on every write` : `next message is about ${media.name} · backspace drops it`);
  } else if (item.act === "unsubject") {
    state.subject = null;
  } else if (item.act === "unpin") {
    unpinMedia();
    flash("unpinned");
  } else if (current && item.act === "open") {
    openOutside(current, state.media.name);
  } else if (current && item.act === "reveal") {
    const child = spawn("open", ["-R", current], { stdio: "ignore", detached: true });
    child.on("error", (error) => { addEntry("error", errorText(error)); redraw(); });
    child.unref();
  } else if (current && item.act === "copy") {
    const child = spawn("pbcopy", [], { stdio: ["pipe", "ignore", "ignore"] });
    child.on("error", (error) => { addEntry("error", errorText(error)); redraw(); });
    child.stdin.end(current);
    flash("path copied");
  }
  return redraw();
}
// The confirmed post: the file as an opening post on mime.ac, the thread's
// address in the transcript, where it can be opened or copied.
async function postToMime(file) {
  let plan;
  try { plan = planMime(file); } catch (error) { addEntry("error", errorText(error)); return redraw(); }
  flash(`posting ${plan.name} to mime.ac…`, 8000);
  redraw();
  try {
    const posted = await postMime(plan, { session });
    addEntry("notice", `Posted ${plan.name} to mime.ac as @${session.handle} · ${posted.board}\n${posted.url}`);
    transcript.event("mime", { path: plan.path, code: posted.code, board: posted.board });
  } catch (error) {
    addEntry("error", `mime.ac: ${errorText(error)}`);
  }
  redraw();
}
function unpinMedia() {
  unwatchMedia();
  unwatchMedia = () => {};
  if (state.media?.source !== "pinned") return false;
  state.media = null;
  if (!profile.private) slabSession.artifact("piece", null);
  return true;
}

function restoreThread(thread) {
  const restored = [];
  for (const turn of thread?.turns || []) {
    const finalMessage=(turn.items||[]).filter(item=>item.type==="agentMessage").at(-1);
    for (const item of turn.items || []) {
      if (item.type === "userMessage") {
        const text = (item.content || [])
          .filter((content) => content.type === "text")
          .map((content) => content.text)
          .join("\n");
        if (text) restored.push({ id: item.id, kind: "user", text: cleanText(text) });
      } else if (item.type === "agentMessage" && item.text) {
        restored.push({ id: item.id, kind: "assistant", text: cleanText(item.text), activityOnly:item!==finalMessage });
      } else if (item.type === "fileChange") {
        for (const change of item.changes || []) notePiece(change.path);
      }
    }
  }
  state.entries.push(...restored.slice(-80));
  return restored.length;
}

function handleNotification({ method, params = {} }) {
  if (method === "account/rateLimits/updated" || method === "account/updated") {
    redraw();
    return;
  }
  state.lastRequestEventAt = Date.now();
  const eventTurn=params.turnId||params.turn?.id;
  if(method!=='turn/started'&&method!=='thread/tokenUsage/updated'&&eventTurn&&completedTurns.has(eventTurn))return;
  if (['item/agentMessage/delta','item/started','item/completed'].includes(method)||(method==='turn/progress'&&params.bytes>0)) turnRecovery.progress();
  if (method === "serverRequest/resolved") {
    approvalQueue.resolve(params.requestId, engine);
    showPendingApproval();
    return;
  }
  switch (method) {
    case "thread/started":
      missions.board.child(params.thread);
      break;
    case "thread/status/changed":
      missions.board.thread(params.threadId, params.status?.type);
      break;
    case "turn/started":
      sounds.play("think", -.18);
      if(recoveryRequest)recoveryRequest.accepted=true;
      completedTurns.delete(params.turn?.id);
      missions.board.started();
      beginTurnActivity(state, params.turn?.id || engine.turnId || randomUUID(), engine.threadId || '');
      pendingModelGlyphs="";resetModelGlyphs=true;
      state.activityText="";state.activityIntent="";state.activityStage="";state.activityMessageId=null;state.activityTools?.clear();state.toolsNow?.clear();state.toolNow="";
      state.requestStartedAt ||= Date.now();
      state.busy = true;
      startDance();
      state.status = "waiting";
      state.progressBytes = 0;
      engine.turnId = params.turn?.id || engine.turnId;
      slabSession.working();
      transcript.event("turn", { status: "started", id: engine.turnId || "", ...(toolMetrics && { engine: backend.id, version: aeselVersion }) });
      break;
    case "session/close":
      closeAfterTurn = true;
      break;
    case "workspace/toolReceipt":
      transcript.event("tool_receipt", params);
      break;
    case "inference/receipt":
      transcript.event("response_receipt", params);
      break;
    case "account/braincells":
      // The relay's own charge for the response that just ended.
      if (Number.isFinite(braincellsHeld) && Number.isFinite(params.charged)) setBraincells(Math.max(0, braincellsHeld - params.charged));
      break;
    case "turn/usage": {
      state.energy.add(params.model || state.model || model, params.usage);
      recordTurnUsage(state, params.usage || {}, params.lastInput);
      missions.board.usage(state.turnActivity);
      break;
    }
    case "thread/tokenUsage/updated": {
      const receipt = recordCodexUsage(state, params, params.model || state.model || model);
      if (receipt) {
        state.energy.add(receipt.model, receipt);
        missions.board.usage(state.turnActivity);
        transcript.event("response_receipt", receipt);
      }
      break;
    }
    case "turn/progress":
      state.status = params.phase || "working";
      if (["connecting", "waiting", "composing"].includes(state.status)) {
        if (state.activityText) state.activityIntent = state.activityText;
        state.activityText = "";
      }
      state.progressBytes = params.bytes || state.progressBytes || 0;
      break;
    case "item/modelCode/delta":
      queueModelGlyphs(params.delta);
      break;
    case "item/agentMessage/delta":
      queueModelGlyphs(params.delta);
      state.status = "generating";
      if (!streamedMessageId || streamedMessageId !== params.itemId) {
        streamedMessageId = params.itemId;
        addEntry("assistant", "", params.itemId);
        turnAssistant.push(params.itemId);
      }
      {
        const entry = state.entries.find((candidate) => candidate.id === params.itemId);
        if (entry) {entry.text += cleanText(params.delta);entry.activityOnly=true;state.activityMessageId=entry.id;state.activityText=entry.text;}
      }
      break;
    case "item/started": {
      missions.board.worker(params.item, false);
      observeToolActivity(state, method, params.item);
      noteMedia(params.item);
      if (process.env.AESEL_DESKTOP && /(?:^|__)ac_frame(?:$|\s)/.test(String(params.item?.tool || ""))) process.stdout.write('\x1b]777;aesel-camera:request\x07');
      state.status = "tool";
      if (params.item?.type === "fileChange") state.status = "writing";
      if (isPlanTool(params.item)) state.plan = planFrom(params.item.input?.todos, state.plan);
      const summary = itemSummary(params.item);
      if (summary) {
        recordToolActivity(state, params.item, false, {detail: pro});
        if (!process.env.AESEL_DESKTOP && params.item.id) updateEntry("tool-"+params.item.id,"tool",toolBufferLine(params.item,"running"));
        if (params.item.id) toolStarted.set(params.item.id, Date.now());
        transcript.event("tool_call", { id: params.item.id, name: summary.kind, ...(toolMetrics && { itemType: params.item.type }), input: summary.text });
      }
      break;
    }
    case "item/completed": {
      missions.board.worker(params.item, true);
      noteMedia(params.item, true);
      const item = params.item;
      if (pro) {
        notePublished(item);
        // A workspace adopts the medium its own turn created. Other sessions
        // in this directory may use the same artifact store.
        if (item?.tool?.endsWith('artifact_create') || /media-cli\.mjs["']?\s+create\b/.test(item?.command || '')) followCreatedArtifact = true;
      }
      observeToolActivity(state, method, item);
      if (item?.type === "agentMessage") { updateEntry(item.id, "assistant", item.text); transcriptCompleted.add(item.id);if (!turnAssistant.includes(item.id)) turnAssistant.push(item.id);const entry=state.entries.find(e=>e.id===item.id);if(entry){entry.activityOnly=state.busy;state.activityMessageId=entry.id;state.activityText=entry.text;} }
      const summary = itemSummary(item);
      if (summary) {
        let suffix = "";
        if (item.type === "commandExecution") {
          suffix = item.exitCode === null || item.exitCode === 0 ? " · done" : ` · exit ${item.exitCode}`;
        } else if (item.status) {
          suffix = ` · ${item.status}`;
        }
        recordToolActivity(state, item, true, {detail: pro});
        const outcome = item.error || item.isError || String(item.status || "").startsWith("failed") || (Number.isFinite(item.exitCode) && item.exitCode !== 0) ? "failed"
          : item.exitCode === 0 || ["done","completed","success"].includes(item.status) ? "ok" : null;
        checkpoint.observe(item, outcome);
        if (!process.env.AESEL_DESKTOP && item.id) updateEntry("tool-"+item.id,"tool",toolBufferLine(item,outcome==="failed"?"failed":"done"));
        transcript.event("tool_result", { id: item.id, name: summary.kind, ...(toolMetrics && { itemType: item.type, outcome }), summary: `${summary.text}${suffix}`, ...toolFacts(item, toolStarted.get(item.id)) });
        toolStarted.delete(item.id);
      }
      break;
    }
    case "item/commandExecution/outputDelta":
      // Raw output remains in the provider's log, outside the conversation.
      break;
    case "turn/plan/updated":
      state.plan = planFrom(params.plan, state.plan);
      break;
    case "turn/completed": {
      keyClock.ready();
      state.question = null;
      // A finished plan has said what it had to; an unfinished one stays pinned.
      if (state.plan?.every(step => step.status === 'done')) state.plan = null;
      if (!params.turn?.error && (params.turn?.status || "completed") === "completed") sounds.play("done", .18);
      const completedId=params.turn?.id||engine.turnId;
      if(completedId){completedTurns.add(completedId);if(completedTurns.size>32)completedTurns.delete(completedTurns.values().next().value);}
      turnRecovery.progress();
      // Some bridges put usage only on completion. Do not add it twice if
      // streamed usage already measured this turn.
      if (params.turn?.usage && !state.turnActivity?.metered) {
        state.energy.add(params.turn.model || state.model || model, params.turn.usage);
        recordTurnUsage(state, params.turn.usage);
      }
      // A Claude result can price the turn without pricing every model.
      if (params.turn?.costScope === "turn" && Number.isFinite(params.turn.costUSD) && state.turnActivity) {
        state.spend.usd += params.turn.costUSD - state.turnActivity.usd;
        state.spend.billed = true;
        state.turnActivity.usd = params.turn.costUSD;
        state.turnActivity.pricedReports = 1;
        state.turnActivity.unpricedReports = 0;
      }
      if (state.turnActivity && Number.isFinite(params.turn?.reasoningTokens)) {
        state.turnActivity.reasoning = Math.max(state.turnActivity.reasoning, params.turn.reasoningTokens);
      }
      // Refused for braincells: the meter is stale by definition, so re-read it now.
      if (params.turn?.error?.billing) braincellsAt = 0;
      void refreshBraincells();
      // Asked to close out: let the goodbye land, then shut down.
      if (closeAfterTurn) setTimeout(() => void closeOut(), 900);
      const finalReply=state.entries.find(e=>e.id===state.activityMessageId);if(finalReply)delete finalReply.activityOnly;
      checkpoint.finish(finalReply?.text, params.turn?.status || "completed");
      missions.board.usage(state.turnActivity);
      const usageReceipt = finishTurnActivity(state, params.turn?.status || 'completed');
      if (usageReceipt && !process.env.AESEL_DESKTOP) state.entries.push(usageReceipt);
      if (pro && !offeredHandoff && checkpoint.task && !state.queued.length && state.turnActivity?.lastInput > FRESH_TICKET_TOKENS) {
        offeredHandoff = true;
        addEntry("notice", "Switching tasks? /handoff [next check] opens a fresh thread with a short record of this work.");
      }
      state.activityText="";state.activityIntent="";state.activityStage="";state.activityMessageId=null;state.activityTools?.clear();state.toolsNow?.clear();state.toolNow="";
      state.busy = false;
      state.status = params.turn?.status === "failed" ? "failed" : "ready";
      engine.turnId = null;
      if(streamedMessageId)transcriptCompleted.add(streamedMessageId);
      streamedMessageId = null;
      const failure = params.turn?.error;
      // A braincell refusal is the relay's own sentence; show it whole.
      if (failure?.billing) addEntry("error", failure.message);
      else if (failure&&!connectionFailure(failure)) addEntry("error", conciseFailure(failure.message||JSON.stringify(failure)));
      if (params.turn?.status === "interrupted") slabSession.interrupted();
      else if (params.turn?.status === "failed") slabSession.awaitingInput("aesel turn failed");
      else slabSession.complete();
      // Native notification when the terminal is not frontmost. Short turns stay
      // quiet: if it finished in seconds you were probably still looking.
      if (!process.env.AESEL_DESKTOP && params.turn?.status !== "interrupted") {
        if (params.turn?.status === "failed") void notifyNative({ title: "Aesel stopped with a problem", body: failure?.message || "The turn failed.", kind: "failed" });
        else if (Date.now() - (state.turnActivity?.startedAt || state.requestStartedAt || Date.now()) >= 8000) void notifyNative({ title: "Aesel is done", body: finalReply?.text || "", kind: "done" });
      }
      // The turn's words, whole, now that there are no more of them.
      for (const id of turnAssistant) {
        const entry = state.entries.find((candidate) => candidate.id === id);
        if (entry?.text) { transcript.event("assistant", { text: entry.text, final: id === turnAssistant.at(-1) }); memories.remember("assistant", entry.text, { cwd }); }
      }
      turnAssistant = [];
      transcript.event("turn", {
        status: params.turn?.status || "completed",
        id: completedId || "",
        ...(toolMetrics && state.turnActivity && {
          tokens: state.turnActivity.metered ? state.turnActivity.tokens : null,
          costUSD: state.turnActivity.pricedReports ? state.turnActivity.usd : null,
          partiallyPriced: Boolean(state.turnActivity.pricedReports && state.turnActivity.unpricedReports),
        }),
        ...(Number.isFinite(params.turn?.costUSD) && {costUSD: params.turn.costUSD}),
        ...(Number.isFinite(params.turn?.reasoningTokens) && {reasoningTokens:params.turn.reasoningTokens}),
        ...(params.turn?.costScope === "turn" && {costScope:"turn", counterScope:params.turn.counterScope, counterUSD:params.turn.counterUSD}),
        ...(failure ? { error: failure.message || JSON.stringify(failure) } : {}),
      });
      // Whatever the turn wrote goes out now rather than on the coalescing
      // timer. An interrupted turn publishes too — the user stopped the agent,
      // not the file, and what is on disk is still what they are looking at.
      publishTurn();
      if(state.medium==='piece'&&!failure&&params.turn?.status!=='interrupted'){
        const reply=state.entries.filter(entry=>entry.kind==='assistant').at(-1)?.text?.trim();
        if(reply&&!/^(?:I[’']ll|I will|Let me|Understood|Sure)\b/i.test(reply))try{
          if(live.revision?.revision===createHash('sha256').update(live.source()).digest('hex')&&live.history.annotate(live.revision.version,reply,live.revision.revision))desktopHistoryKey='';
        }catch{}
      }

      // An interrupt is a decision about everything you were going to say, not
      // just the turn that was running, so ctrl-c drops the queue with it. An
      // urgent inbox line interrupts to go first, not to cancel the rest.
      const forInbox = state.interruptFor === "inbox", stoppedByUser=state.interruptFor === "user", forQuit = state.interruptFor === "quit";
      state.interruptFor = null;
      if (params.turn?.status === "interrupted" && state.queued.length && !forInbox && !forQuit) {
        const dropped = state.queued.length;
        missions.board.dropQueue();
        state.queued.length = 0;
        for (const entry of state.entries) delete entry.awaitingTurn;
        addEntry("notice", `Stopped · ${dropped} follow-up messages were not sent.`);
      }
      if(failure&&connectionFailure(failure)&&!stoppedByUser) {
        recoverEngine(failure);
      }else{
        const result = params.turn?.status;
        missions.board.finish(result === "interrupted" ? "stopped" : failure || result === "failed" ? "failed" : "done");
        turnRecovery.reset();recoveryPaused=false;recoveryRequest=null;
      }
      journalFinalMessages();
      saveDesktopIdle();
      if(harnessSettings.pending||harnessPanelPending){
        // Let the provider finish returning its tool result before replacing it.
        state.busy=true;
        setImmediate(async()=>{
          state.busy=false;
          try{await harnessSettings.flush({cancel:params.turn?.status!=='completed'});}
          catch(error){addEntry('error',`Settings unchanged: ${errorText(error)}`);}
          if(harnessPanelPending){harnessPanelPending=false;openSettings();}
          redraw();if(!desktopPending&&!finishing)drainQueue();
        });
      }else if (!desktopPending && !finishing) drainQueue();
      // Lines that landed in the inbox file while the turn ran queue behind
      // whatever the drain just started.
      inbox.drainFile();
      break;
    }
    case "warning":
      addEntry("notice", params.message || "Engine warning");
      break;
    case "error": {
      const failure=params.error||new Error('Engine error');
      if(params.willRetry){
        if(connectionFailure(failure))turnRecovery.providerRetry();
        else updateEntry('engine-warning','notice',conciseFailure(failure));
      }else if(state.busy||engine.turnId){
        // Some providers emit an error without a following completion.
        handleNotification({method:'turn/completed',params:{turn:{id:params.turnId||engine.turnId,status:'failed',error:failure}}});
      }else if(connectionFailure(failure))recoverEngine(failure);
      else {state.status='failed';addEntry('error',conciseFailure(failure));}
      break;
    }
  }
  // Text already arrived from the engine. Paint it now; footer/tool updates
  // can wait for the next coalesced frame.
  redraw(method === "item/agentMessage/delta");
}

const approvalQueue = new ApprovalQueue();

let notifiedApproval = null;
function showPendingApproval() {
  const pending = approvalQueue.current;
  missions.board.phase(pending ? "approval" : "working");
  state.approval = pending ? {id:pending.id, method:pending.method, subject:pending.subject, keys:Object.keys(pending.responses).filter(key=>["y","a","n"].includes(key)), choicesText:pending.choicesText} : null;
  if (state.approval) {
    slabSession.awaitingInput("aesel needs approval");
    if (!process.env.AESEL_DESKTOP && notifiedApproval !== pending.id) { notifiedApproval = pending.id; void notifyNative({ title: "Aesel needs your approval", body: pending.subject || "", kind: "approval" }); }
    state.status = "approval";
  } else {
    slabSession.resumeWork();
    state.status = state.busy ? "working" : "ready";
  }
  redraw();
}

function handleRequest(request) {
  if (process.env.AESEL_APPROVAL_DEBUG === "1" && (request.method === "mcpServer/elicitation/request" || request.method === "item/tool/requestUserInput")) {
    addEntry("notice", `Approval request shape: ${JSON.stringify(approvalShape(request))}`);
  }
  const question = questionFor(request);
  if (question) return askQuestion(question);
  const approval = approvalFor(request);
  if (!approval) {
    addEntry("error", `Unsupported engine request: ${request.method}`);
    engine.reject(request.id, -32601, `aesel does not support ${request.method} yet`);
    redraw();
    return;
  }
  // Every tool/provider follows the same default YOLO preference as edits/commands.
  // Opening an app or a file with `open` is allowed without asking: it hands
  // something to the desktop and changes nothing here.
  const opensApp = pro && approval.kind === "command" && /(^|\s|["'])open\s+(-a\s+|\S)/.test(approval.subject || "");
  const automatic = (state.autoAllow || opensApp) && defaultApprovalResponse(request);
  if (automatic) {
    engine.respond(request.id, automatic);
    transcript.event("approval", { subject: approval.subject, decision: opensApp ? "open" : "auto" });
    // Automatic approval is activity, not a conversation message.
    redraw();
    return;
  }
  approvalQueue.enqueue(request, engine);
  if (!pro) addEntry(approval.kind === "unsupported" ? "error" : "notice", approval.subject);
  state.approvalIndex = 0;
  showPendingApproval();
}

// A question is asked in the transcript and answered at the prompt; auto-allow
// never answers one, because a question has no safe default.
function askQuestion(question) {
  if (state.question) settleQuestion(declineQuestion(state.question));
  state.question = {...question, owner: engine};
  showQuestion();
  if (!process.env.AESEL_DESKTOP) void notifyNative({ title: "Aesel has a question", body: question.questions[0]?.question || "", kind: "approval" });
  slabSession.awaitingInput('question');
}

function showQuestion() {
  const q = state.question;
  q.entryId = addEntry("notice", questionText(q.questions[q.index], q.index + 1, q.questions.length));
  state.status = "question";
  redraw();
}

function settleQuestion(response) {
  const q = state.question;
  state.question = null;
  if (!q || q.owner !== engine) return;
  engine.respond(q.id, response);
  transcript.event("approval", { subject: q.questions.map(x => x.question).join(' / '), decision: response.decision === 'decline' || (response.answers && !Object.keys(response.answers).length) ? 'declined' : 'answered' });
  slabSession.resumeWork();
  state.status = state.busy ? "working" : "ready";
}

function answerTypedQuestion(text) {
  addEntry('user', text);
  const response = answerQuestion(state.question, text);
  if (response) { settleQuestion(response); return redraw(); }
  showQuestion();
}

function answerApproval(character) {
  if (!state.approval) return false;
  const answer = approvalQueue.answer(character, engine);
  if (!answer) {
    if (!approvalQueue.current) showPendingApproval();
    return true;
  }
  engine.respond(answer.approval.id, answer.response);
  const key = character.toLowerCase();
  const result = key === "n" ? (answer.approval.kind === "unsupported" ? "Dismissed unsupported request" : "Denied") : key === "\u0003" ? "Cancelled" : "Allowed";
  if (pro) flash(`${result.toLowerCase()} · ${clipText(answer.approval.subject, 60)}`);
  else addEntry("notice", `${result}: ${answer.approval.subject}`);
  transcript.event("approval", { subject: answer.approval.subject, decision: result });
  showPendingApproval();
  if (key === "\u0003" && !state.approval) slabSession.interrupted();
  return true;
}

// ── account + publish commands ──────────────────────────────────────────

// The address on the rock is the piece's published address, so it has to exist
// before anyone scans it — including in the first seconds of a session, before
// a single edit. Publishing the blank is what makes the code on the rock point
// at a page instead of a 404.
//
// It cannot run at startup: the handle arrives asynchronously, and without one
// there is no route to publish to. So it is armed here instead and fires on
// whichever comes first — a session that was already signed in, or the moment a
// sign-in resolves.
let blankPublished = false;

function publishBlankOnce() {
  if (blankPublished) return;
  if (!autopublish.enabled || autopublishBlocker()) return;
  blankPublished = true;
  autopublish.note(live.source());
  autopublish.flush().then(result => { if (!result) blankPublished = false; });
}

// A turn is the natural moment to publish. Mid-turn the agent may write a file
// five times in ten seconds, so the coalescing window is doing real work and
// should be left alone; but once the turn is over the file is as finished as it
// is going to get, and waiting out the rest of `minGap` only means the address
// the user is about to open still answers with the previous version.
function publishTurn() {
  if (!autopublish.enabled || autopublishBlocker()) return;
  // The file watcher debounces its own save notice, so a write from the last
  // moments of the turn may not have been noted yet. Read it here instead of
  // racing that timer.
  autopublish.note(live.source());
  // Failures already reach the transcript through the `failed` event.
  autopublish.flush().catch(() => {});
}

let coloredAccount='';
const agentLink = new AgentLink({ onchange: (agents) => { state.agents = agents; redraw(); } });
function refreshAccount(announce = false) {
  const previous = state.account;
  state.account = session.label();
  if (state.amail && state.amail.owner !== walletOwner()) closeAmail();
  agentLink.watch(state.account.startsWith("@") ? state.account : null);
  if(coloredAccount!==state.account){
    coloredAccount=state.account;const account=state.account;
    state.handleColors=account.startsWith('@')?handleCharacterColors(account):null;
    state.profileInfo=null;
    // The latest mood, for the hover card on the handle. Quiet on failure.
    if(account.startsWith('@'))fetch(`https://aesthetic.computer/api/profile/${encodeURIComponent(account)}`).then(r=>r.ok?r.json():null).then(info=>{if(info?.mood?.mood&&state.account===account){state.profileInfo={mood:{text:String(info.mood.mood).slice(0,240),when:info.mood.when}};redraw();}}).catch(()=>{});
    if(account.startsWith('@'))fetchHandleColors(account).then(colors=>{if(state.account===account){state.handleColors=colors;slabSession.identity(session.handle,colors);redraw();}}).catch(()=>{});
  }
  const nextBroadcastOwner=session.read()?.user?.sub || '';
  if(broadcastOwner!==nextBroadcastOwner){draftBroadcast.suspend();broadcastOwner=nextBroadcastOwner;draftPublication=null;if(currentArtifact)announceArtifact();}
  slabSession.identity(session.handle,state.handleColors);
  live.handle = session.handle || "";
  publishBlankOnce();
  if (announce && previous !== state.account) {
    addEntry("notice", session.signedIn ? `Signed in as ${state.account}` : "Signed out");
  }
}

async function commandLogin() {
  if (session.signingIn) {
    addEntry("notice", "A sign-in is already waiting on the browser.");
    return redraw();
  }
  const id = addEntry("notice", "Starting sign-in…");
  redraw();
  // The piece's code gives up its corner to the sign-in code, and gets it back.
  const pieceQr = state.qr;
  try {
    // A link any device can finish: scan it with a phone, or use the browser
    // it opens here. Where the account service has no such link, the browser
    // on this machine is the only way in.
    let handle = await session.loginDevice?.({
      onCode: ({ url, code }) => {
        try { state.qr = qrBlock(url); } catch {}
        updateEntry(id, "notice", `Scan to sign in on your phone, or sign in at ${url}${code ? ` · code ${code}` : ""}`);
        redraw();
      },
    });
    if (handle === undefined) handle = await session.login({
      onUrl: (url) => {
        updateEntry(id, "notice", `Sign in at ${url}`);
        redraw();
      },
    });
    refreshAccount();
    updateEntry(
      id,
      "notice",
      handle
        ? `Signed in as @${handle}`
        : "Signed in · you have no handle yet. Type /handle <name> to claim one — it is what pays for hosted inference and what your pieces publish under.",
    );
  } catch (error) {
    updateEntry(id, "error", `Sign-in failed: ${errorText(error)}`);
  } finally { state.qr = pieceQr; }
  redraw();
}

function commandLogout() {
  const removed = session.logout();
  refreshAccount();
  addEntry("notice", removed ? "Signed out" : "Already signed out");
  return finish(0, "/logout");
}

function commandAutopublish(argumentText) {
  const word = argumentText.trim().toLowerCase();
  if (word && !/^(on|off|yes|no|true|false|1|0)$/.test(word)) {
    addEntry("error", "Usage: /autopublish [on|off]");
    return redraw();
  }
  const wanted = word ? /^(on|yes|true|1)$/.test(word) : !autopublish.enabled;
  autopublish.set(wanted);
  const blocker = autopublishBlocker();
  if (!wanted) {
    addEntry("notice", "Auto-publish off · /publish puts the piece live");
  } else if (blocker) {
    addEntry("notice", `Auto-publish on · nothing will publish yet: ${blocker}`);
  } else {
    addEntry("notice", `Auto-publish on · every save goes to ${autopublishRoute()}`);
    // Turning it on mid-session should publish what is already written, not
    // wait for the next keystroke to notice the piece exists. That includes an
    // untouched blank: the point of publishing is that the address answers.
    blankPublished = true;
    autopublish.note(live.source());
  }
  // How publishing works is part of the developer instructions, and those are
  // written once when the thread opens. A mid-session toggle is real
  // immediately for the interface and only reaches the model on a new thread —
  // say so, rather than letting it keep recommending /publish for a piece that
  // is already live.
  addEntry("notice", "The model is told when a thread opens · /new to tell it now");
  return redraw();
}

let manualPublishInFlight = false;
async function commandPublish(argumentText) {
  if (state.medium === "picture") return commandPublishPicture(argumentText);
  if (manualPublishInFlight || liveOperation || autopublish.running || state.status === "restoring") {
    addEntry("notice", "Wait for the current upload or rollback to finish before publishing.");
    return redraw();
  }
  const [file = live.file, slug = ""] = argumentText.split(/\s+/).filter(Boolean);
  if (!file) {
    addEntry("error", "Usage: /publish <file> [slug] — no piece has been touched yet.");
    return redraw();
  }
  if (!session.signedIn) return publishWithoutAccount(file);
  manualPublishInFlight = true;
  const id = addEntry("publish", `Publishing ${path.basename(file)}…`);
  redraw();
  try {
    const result = await publishPiece({
      file,
      slug,
      session,
      cwd,
      onStep: (step) => {
        updateEntry(id, "publish", `Publishing ${path.basename(file)} · ${step}…`);
        redraw();
      },
    });
    notePiece(result.path);
    if(result.verified){slabSession.published();state.connectionNotice='';}
  state.feedPending=!!result.registration?.error;state.entries=state.entries.filter(e=>e.id!=='feed-registration');
    updateEntry(id, "publish", `${result.route}${result.verified ? "" : " · uploaded, not yet readable"}`);
  } catch (error) {
    updateEntry(id, "error", `Publish failed: ${errorText(error)}`);
  } finally {
    manualPublishInFlight = false;
  }
  redraw();
}

function currentPrinterSource() {
  if (state.media) return state.media.path;
  if (state.medium === "piece") return pro ? state.editedPiece : live.file;
  const preview = currentArtifact?.revision?.preview;
  return preview?.path ? path.join(currentArtifact.root, preview.path) : "";
}

// The RAX cockpit (rax-cockpit.mjs, 2026-12-09): fly your own drone in rax
// from a screen of its own. Aesel steps aside while it runs in this terminal
// (no keys, no frames, no mouse), and comes back as it was.
async function openCockpit() {
  if (cockpitOpen) return;
  if (process.env.AESEL_DESKTOP || !process.stdin.isTTY) { addEntry("notice", "The RAX cockpit is a terminal screen: run /fly in Aesel in a terminal"); return redraw(); }
  if (state.busy) return flash("the RAX cockpit opens once this turn is done");
  cockpitOpen = true;
  clearTimeout(redrawTimer); redrawTimer = null;
  process.stdin.off("data", handleKeys);
  process.stdin.pause();
  // (Raw mode stays on: the cockpit takes the terminal as it is, so Ctrl-C
  // never signals both of us, and leaves it that way.)
  process.stdout.write(MOUSE_OFF + "\x1b[?2004l");
  try {
    const child = spawn(process.execPath, [path.join(aeselRoot, "src/rax-cockpit.mjs")], { stdio: "inherit", env: process.env });
    const code = await new Promise((resolve) => { child.on("exit", resolve); child.on("error", () => resolve(1)); });
    if (code) addEntry("error", `The RAX cockpit stopped (exit ${code})`);
  } finally {
    cockpitOpen = false;
    state.hover = "";
    process.stdin.setRawMode(true);
    process.stdin.on("data", handleKeys);
    process.stdin.resume();
    process.stdout.write("\x1b[?1049h\x1b[?25l\x1b[?2004h" + (mouseEnabled ? MOUSE_ON : ""));
    cursorShown = false;
    frameDiff.reset();
    lastLayout = ""; lastProvider = ""; lastConversation = ""; lastPrompt = "";
    redraw(true);
  }
}

function commandPrinter(argumentText = "") {
  const source = currentPrinterSource();
  if (!printerOutput(source)) { addEntry("notice", "Choose a piece or supported media file to make a printer from."); return redraw(); }
  const name = argumentText.trim().split(/\s+/)[0] || null;
  try {
    const asks = state.entries.filter((entry) => entry.kind === "user").map((entry) => entry.text);
    const made = printer(name, { source, asks, cwd });
    const at = path.relative(cwd, made.harness.dir) || made.harness.dir;
    // The printer gets a window of its own, where its jobs arrive.
    const opened = process.platform === "darwin" && !process.env.AESEL_NO_PRINTER_WINDOW;
    if (opened) spawn("open", [made.on], { stdio: "ignore", detached: true }).unref();
    addEntry("notice", `New printer ${made.harness.name}${made.code ? ` · ${made.code}` : ""}: ${at}/\n${opened
      ? `It is on in its own window. Print from any app and choose “${made.harness.name} printer”.`
      : `Switch it on with ./${at}/${made.harness.name} --serve`}\nEdit ${at}/prompt.md to change what it prints.`);
  } catch (error) { addEntry("error", `Printer failed: ${errorText(error)}`); }
  return redraw();
}

// Signed out, /publish posts the piece the way the web prompt posts an
// anonymous one: public at a short code, and owned by no account, so it cannot
// be taken down later. The first /publish says so; a second, within a minute,
// posts it.
let anonymousPublishArmed = null;
async function publishWithoutAccount(file) {
  if (anonymousPublishArmed?.file !== file || Date.now() - anonymousPublishArmed.at > 60_000) {
    anonymousPublishArmed = { file, at: Date.now() };
    addEntry("notice", `Not signed in, so ${path.basename(file)} would be posted anonymously: public at aesthetic.computer/CODE, and with no account no one can take it down later. Type /publish again to post it, or /login to publish under your @handle.`);
    return redraw();
  }
  anonymousPublishArmed = null;
  manualPublishInFlight = true;
  const id = addEntry("publish", `Posting ${path.basename(file)} anonymously…`);
  redraw();
  try {
    const result = await publishAnonymously({ file, cwd });
    updateEntry(id, "publish", `${result.url}${result.reused ? " · already posted, same code" : ""} · anonymous`);
  } catch (error) {
    updateEntry(id, "error", `Posting failed: ${errorText(error)}`);
  } finally {
    manualPublishInFlight = false;
    redraw();
  }
}

async function commandPublishPicture(argumentText) {
  if (argumentText.trim()) { addEntry('notice','/done finishes the accepted painting and locks its #code. Further painting starts a new copy.');return redraw(); }
  if (state.busy || manualPublishInFlight || autopublish.running || state.status === 'restoring') { addEntry('notice','Wait for the current operation before publishing.');return redraw(); }
  manualPublishInFlight=true;
  const id=addEntry('publish','Finishing painting…');redraw();
  try {
    const result=await publishPicture({artifacts,session,onStep:step=>{updateEntry(id,'publish',`${step}…`);redraw();}});
    await syncArtifact();
    updateEntry(id,'publish',`Done ${result.tag} · ${result.route} · further edits start a new copy`);
  } catch(error) { updateEntry(id,'error',`Painting publish failed: ${errorText(error)}`); }
  finally { manualPublishInFlight=false; }
  redraw();
}

// ── engine commands ─────────────────────────────────────────────────────

function engineLabel() {
  return `${backend.label} · ${state.model || model || backend.modelSource} · ${effort || "default"} effort`;
}

// Provider thread IDs cannot cross engines; carry recent conversation and
// keep the old connection available until the replacement connects.
async function restartEngine(note, nextBackend = backend, nextModel = model, nextEffort = nextBackend === backend ? effort : "", {drain=true,recovering=false}={}) {
  if(nextBackend.id==='ac'){
    if(nextModel&&!hostedModel(nextModel)){addEntry("error",`AC hosted runs ${Object.keys(HOSTED_MODEL_INFO).join(", ")}, or Automatic.`);return redraw();}
    nextModel=curatedChoice(hostedModel(nextModel));
  }
  if (nextBackend.id !== "ac" && nextBackend.models && !Object.hasOwn(nextBackend.models, nextModel)
      && !Object.values(nextBackend.models).includes(nextModel)) {
    addEntry("error", "Unknown hosted model. Use /model to see available choices.");
    return redraw();
  }
  let switchError=null;
  const previousBackend = backend, previousModel = model, previousLabel = state.model, previousEffort = effort;
  const previousHandoff = handoff;
  backend = nextBackend;
  model = nextModel;
  effort = nextEffort;
  state.status = "starting";
  state.busy = true;
  redraw();
  const previous = engine;
  if(recovering)previous.close();
  try {
    // A Claude thread is only on disk once a turn has run; resuming a thread
    // that never had one is answered with an error the CLI prints before it
    // exits. Engines that do not count turns resume as they always have.
    const resumable = nextBackend.id === previousBackend.id && nextBackend.id !== "ac" && previous.turns !== 0;
    // Keep the prefix stable on a native resume. Claude has a separate
    // recovery prompt if its saved conversation is missing. AC copies its
    // existing messages. Other backends need a portable conversation.
    const kept = (resumable && previous.threadId && ["claude","codex"].includes(nextBackend.id)) ||
      (nextBackend.id === "ac" && previousBackend.id === "ac");
    if (!kept) handoff = conversationHandoff([...archivedConversation, ...state.entries]) || previousHandoff;
    engine = openEngine({resume: resumable ? previous.threadId : ""});
    if(nextBackend.id === "ac" && previousBackend.id === "ac") { engine.messages = structuredClone(previous.messages); engine.turns = previous.turns; }
    const connection = await engine.connect();
    previous.close();
    slabSession.connected(engine.threadId, backend.id);
    rememberThreadId(backend.id,engine.threadId,state.sessionId);
    state.model = connection?.model || model;
    await rememberProvider();
    saveDesktopIdle();
    // Provider and model changes are reflected in settings, not chat.
    state.status = "ready";
    void refreshBraincells();
    transcript.meta({ engine: backend.id, model: state.model });
    transcript.event("engine", { status: "restarted", engine: backend.id, model: state.model, thread: engine.threadId });
  } catch (error) {
    switchError=error;
    const failed = engine;
    engine = previous;
    if (failed !== previous) failed.close();
    backend = previousBackend;
    model = previousModel;
    effort = previousEffort;
    state.model = previousLabel;
    handoff = previousHandoff;
    if(!recovering)addEntry("error", errorText(error));
    state.status = recovering ? "offline" : "ready";
  }
  state.busy = false;
  redraw();
  if(drain)drainQueue();
  return switchError?{ok:false,error:errorText(switchError),cause:switchError}:{ok:true};
}

function openSettings(row=0) {
  if(state.busy){addEntry("notice","Interrupt the current turn before changing model settings.");return redraw();}
  state.scrollOffset=0;
  state.settings={backend:backend.id,model,effort,row,catalog:catalogFor(backend.id),loading:!catalogs[backend.id]&&backend.id!=='ac'};
  state.settings.index=drawerIndex(state.settings);
  redraw();
  if(backend.id!=='ac')void ensureCatalog(backend.id);
}

async function commandBackend(rest) {
  if (!rest) return pro ? openDropdown() : openSettings();
  if (state.busy) {
    addEntry("error", "Interrupt the current turn before switching engines.");
    return redraw();
  }
  const [wanted, wantedModel = ""] = rest.split(/\s+/).filter(Boolean);
  let next;
  try {
    next = backendFor(wanted);
  } catch (error) {
    addEntry("error", errorText(error));
    return redraw();
  }
  return restartEngine("Engine", next, wantedModel || next.defaultModel);
}

async function commandModel(rest) {
  if (!rest && pro) return openDropdown();
  if (!rest) return openSettings(1);
  if (state.busy) {
    addEntry("error", "Interrupt the current turn before switching models.");
    return redraw();
  }
  return restartEngine("Model", backend, rest.split(/\s+/)[0], "");
}

function artifactShareAddress() {
  if(state.medium==='picture')return pictureWip?.scanUrl || '';
  if(draftPublication?.id && draftPublication.owner===session.read()?.user?.sub && draftPublication.artifactId===currentArtifact?.id)
    return draftPublication.scanUrl || draftPublication.route?.replace(/^https:\/\//,'') || '';
  return state.medium==='picture'?picturePublication?.scanUrl || '':'';
}
let artifactShown='';
function announceArtifact() {
  if(!currentArtifact)return;
  const address=artifactShareAddress();
  state.qr = null;
  const preview=currentArtifact.revision.preview;
  // A new revision takes focus back from the last file the tools made; the
  // heartbeat re-announcing the same one leaves that file on the card.
  const shown=`${currentArtifact.id}:${currentArtifact.version}`;
  if (shown !== artifactShown) {
    artifactShown = shown;
    if (state.media?.source !== 'pinned') {
      const {hashes} = currentArtifact.revision;
      const file = currentArtifact.kind === 'picture' && preview && hashes['composite.png'] === hashes[preview.path]
        ? 'composite.png' : preview?.path;
      const media = file && mediaFile(path.join(currentArtifact.root, file), cwd);
      state.media = media ? {...media, source: 'artifact', version: currentArtifact.version} : null;
      if (media) rememberMedia(media);
    }
  }
  if(!state.media || state.media.source === 'artifact')slabSession.artifact(currentArtifact.kind,preview?{...preview,path:path.join(currentArtifact.root,preview.path),version:currentArtifact.version,artifactId:currentArtifact.id,sourceAhead:Boolean(currentArtifact.revision.sourceAhead),publicCode:pictureWip?.code || picturePublication?.code || '',liveId:draftPublication?.id || ''}:{liveId:draftPublication?.id || '',artifactId:currentArtifact.id,version:currentArtifact.version});
  slabSession.live(currentArtifact.name,address);
  slabSession.revision({version:currentArtifact.version,revision:currentArtifact.id,updatedAt:currentArtifact.revision.createdAt});
  redraw();
}
async function syncArtifact() {
  const previousMedium=state.medium;
  currentArtifact=await artifacts.selected();state.medium=currentArtifact?.kind || 'piece';
  if(currentArtifact){
    live.unwatch();audience.watch('');health.watch('').catch(()=>{});
    state.health=null;state.audience=null;state.piece=currentArtifact.name;state.pieceVersion=currentArtifact.version;
    picturePublication=await publishedPicture({artifacts,handle:session.handle});
    pictureWip=null;
    if(currentArtifact.kind==='picture') {
      const selectedId=currentArtifact.id;
      syncPictureWip({artifacts,session}).then(result=>{
        if(currentArtifact?.id!==selectedId)return;
        pictureWip=pictureWipAddress(result.record);announceArtifact();
      }).catch(error=>{addEntry('error',`Painting save: ${errorText(error)}`);redraw();});
    }
    draftPublication=currentArtifact.kind!=='picture' && session.signedIn && session.handle ? await draftBroadcast.reserve({artifactId:currentArtifact.id,kind:currentArtifact.kind}) : null;
    announceArtifact();
    journalRevision(currentArtifact);
    // Keep a file the person has open in their own viewer on the newest version.
    if(currentArtifact.revision.preview)refreshOpened(artifacts.root,currentArtifact,path.join(currentArtifact.root,currentArtifact.revision.preview.path)).catch(()=>{});
    if(draftPublication && currentArtifact.revision.preview){
      const selectedId=currentArtifact.id;
      try {
        const preview=await artifacts.preview();
        if(preview.artifactId===selectedId)draftBroadcast.automatic(preview,{kind:state.medium}).catch(error=>{addEntry('error',`Live preview: ${errorText(error)}`);redraw();});
      }catch(error){addEntry('error',`Live preview: ${errorText(error)}`);}
    }
  }else{
    artifactShown = '';
    if (state.media?.source === 'artifact') state.media = null;
    picturePublication=null;pictureWip=null;draftPublication=null;
    state.piece=`${live.slug}${live.runtime.extension}`;state.pieceVersion=live.revision?.version || 0;
    slabSession.artifact('piece',null);
    if(previousMedium!=='piece'){live.watch(liveError);audience.start();}
    refreshQr();
  }
  redraw();
}

async function commandNew(nextCheck) {
  // /new is only a new thread: the piece, preview and published address stay.
  if (state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) {
    addEntry('notice','Wait for the current turn and uploads before starting a new thread.'); return redraw();
  }
  const carry = nextCheck !== undefined;
  let context = "";
  if (carry) {
    let head;
    try { head = execFileSync("git", ["rev-parse", "--short=12", "HEAD"], { cwd, timeout: 800, encoding:"utf8", stdio:["ignore","pipe","ignore"] }).trim(); } catch {}
    const next = nextCheck || state.plan?.find(step => step.status !== "done")?.text;
    context = checkpoint.render({ head, next, sample: surfaceControls.lastSample() });
    if (!context) { addEntry("notice", "No task recorded yet. Supply the next check after /handoff."); return redraw(); }
  }
  const previousEngine=engine, previousHandoff=handoff, previousArchive=archivedConversation;
  let candidate;
  state.busy=true;state.status='starting';redraw();
  try {
    if(autopublish.pending && !await autopublish.flush()) throw new Error('The last save did not publish; retry after the upload succeeds.');
    await transcriptPending;
    await replaceWork({
      archive:()=>archiveThread(captureDesktop()),
      prepare:async()=>{ handoff=context;archivedConversation=[]; },
      connect:async()=>{ candidate=openEngine({fresh:true});await candidate.connect();return candidate; },
      discard:async()=>candidate?.close(),
      restore:async()=>{ handoff=previousHandoff;archivedConversation=previousArchive; },
      accept:async next=>{engine=next;previousEngine.close();},
    });
    state.sessionId=randomUUID();state.eggName=proxEggName(state.sessionId);state.threadCode='';
    rememberThreadId(backend.id,engine.threadId,state.sessionId);void registerThread();
    state.entries=carry ? state.entries.filter(entry => entry.awaitingTurn) : [];
    if (carry) addEntry("notice", "Fresh thread · task handoff ready" + (nextCheck ? " · " + nextCheck.slice(0, 140) : ""));
    else {
      missions.board.dropQueue();
      state.input='';state.cursor=0;state.queued=[];
      checkpoint.clear();surfaceControls.clearSamples();recentTickets=[];
    }
    state.turnActivity=null;offeredHandoff=false;resetSource();state.scrollOffset=0;state.plan=null;
    slabSession.connected(engine.threadId, backend.id);
    saveDesktopIdle();
  } catch(error) { addEntry('error',errorText(error)); }
  finally { state.busy=false;state.status='ready';redraw();if(carry)drainQueue(); }
}

async function commandMedium(rest) {
  if (!rest) { addEntry('notice',`Medium: ${state.medium}\n/medium picture · /medium sound · /medium piece · /medium paper · /medium gameboy · /medium nes · /medium whistlegraph\nAdd a name to create a new artifact; /artifacts lists existing work.`); return redraw(); }
  if(state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending){addEntry('notice','Wait for the current turn and uploads before changing medium.');return redraw();}
  const [kind,...words]=rest.split(/\s+/); const name=words.join(' ');
  if(!MEDIA.includes(kind)){addEntry('error',`Choose ${MEDIA.join(', ')}.`);return redraw();}
  state.busy=true;state.status='opening';redraw();
  try {
    if(autopublish.pending) { const sent=await autopublish.flush(); if(!sent)throw new Error('The last save did not publish; retry after the upload succeeds.'); }
    if(kind==='piece')await artifacts.select('piece');
    else { const project=await artifacts.read();const existing=project.artifacts.filter(a=>a.kind===kind).at(-1); if(existing&&!name)await artifacts.select(existing.id);else await artifacts.create(kind,name); }
    await syncArtifact();
  }catch(error){addEntry('error',errorText(error));state.busy=false;state.status='ready';return redraw();}
  state.busy=false;
  return restartEngine('Medium');
}

async function artifactOperation(work) {
  if(state.busy){addEntry('notice','Wait for the current operation to finish.');return redraw();}
  state.busy=true;state.status='rendering';redraw();
  try { const result=await work();await syncArtifact();addEntry('notice',`v${result.version} · ${result.summary || 'Updated'}`); }
  catch(error){addEntry('error',errorText(error));}
  finally{state.busy=false;state.status='ready';redraw();drainQueue();}
}

async function commandPerformance(rest) {
  if (state.medium !== "piece") { addEntry("notice", "Headless performance measures Piece logic. Select /medium piece first."); return redraw(); }
  if (state.busy) { addEntry("notice", "Wait for the current turn before benchmarking."); return redraw(); }
  performanceAbort = new AbortController();
  state.busy = true;
  state.status = "benchmarking";
  const id = addEntry("notice", `Measuring ${state.piece} · headless logic…`);
  redraw();
  try {
    const { benchmarkPiece } = await import("./perf.mjs");
    const result = await benchmarkPiece({ file: live.file, frames: rest ? Number(rest) : 600, signal: performanceAbort.signal });
    const calls = Object.entries(result.drawCalls).map(([name, count]) => `${Number(count).toFixed(1)} ${name}`).join(" · ");
    updateEntry(id, "notice", `Headless logic · ${result.msPerFrame.toFixed(3)} ms/frame · ${result.frames} frames at ${result.width}×${result.height}\nPer frame: ${calls}\nExcludes browser rendering, rasterization and display latency.`);
  } catch (error) { updateEntry(id, "error", errorText(error)); }
  finally { performanceAbort = null; state.busy = false; state.status = "ready"; }
  redraw();
  drainQueue();
}

async function commandSample(rest) {
  if (state.busy) { addEntry("notice", "Wait for the current turn before sampling."); return redraw(); }
  performanceAbort = new AbortController();
  state.busy = true; state.status = "sampling";
  const id = addEntry("notice", "Waiting for a Rax frame sample…");
  redraw();
  try {
    const result = await surfaceControls.run("ac_surface", sampleRequest(rest), { signal: performanceAbort.signal });
    updateEntry(id, "notice", sampleText(result));
  } catch (error) {
    if (performanceAbort.signal.aborted) updateEntry(id, "notice", "Sample cancelled.");
    else updateEntry(id, "error", errorText(error));
  } finally {
    performanceAbort = null; state.busy = false; state.status = "ready";
    redraw(); drainQueue();
  }
}

// Start the next queued line, if the turn that just ended left one. Routed back
// through the same path a typed line takes, so a queued `/command` still behaves
// like a command rather than becoming a prompt.
let inputBatchTimer=null,lastSubmittedInputAt=0,drainingInput=false;
function drainQueue() {
  if (ticketGather) { clearTimeout(ticketGather); ticketGather = null; }
  if (turnRecovery.active || recoveryPaused || drainingInput || ticketsStarting || state.update?.kind === "installing" || state.busy || ['connecting','offline','reconnecting'].includes(state.status) || hostOffline || !state.queued.length || desktopHandoff || finishing || reifyPending) return;
  // An inbox line was never typed: it was shown when it arrived, stays out of
  // the history, and goes to the engine on its own rather than in a batch.
  if (state.queued[0]?.inbox) {
    // Rax tickets waiting together leave together: one turn, one deploy.
    if (state.queued[0].ticketId) return void startTickets();
    const next = state.queued.shift();
    return void startTurn(next.text, { from: next.from }).catch((error) => {
      addEntry("error", errorText(error));
      redraw();
    });
  }
  clearTimeout(inputBatchTimer);
  const delay=inputBatchDelay(lastSubmittedInputAt);
  if(delay>0){inputBatchTimer=setTimeout(()=>{inputBatchTimer=null;drainQueue();},delay);return;}
  const batch=takeSubmittedBatch(state.queued);
  // Submitted follow-ups form one continuation; leave the editor draft untouched.
  drainingInput=true;
  submitInput(batch.join("\n"),batch).catch(error=>{addEntry("error",errorText(error));redraw();})
    .finally(()=>{drainingInput=false;drainQueue();});
}

// A message from another session. Shown at once; started at once if the
// machine is free, otherwise queued — at the front, with the running turn
// interrupted, when the sender said it could not wait.
function receiveInbox(message) {
  const from = message.from || "unknown";
  state.entries.push({ id: `inbox-${message.id}`, kind: "inbox", from, text: cleanText(message.text) });
  transcript.event("inbox", { from, id: message.id, urgency: message.urgency, text: message.text });
  const line = { inbox: true, from, text: message.stamped };
  if (missions.board.waiting(message.id)) line.ticketId = message.id;
  if (message.urgency === "urgent" && state.busy) {
    state.queued.unshift(line);
    state.interruptFor = "inbox";
    addEntry("notice", `Urgent · inbox from ${from} · interrupting`);
    // A question still on the screen is cancelled the way ctrl-c cancels it,
    // which is what interrupts that turn; an interrupt under a live prompt
    // would leave it pointing at a turn that no longer exists.
    if (state.approval) answerApproval("\u0003");
    else engine.interrupt().catch((error) => addEntry("error", errorText(error)));
    state.status = "interrupting";
  } else if (state.busy || !["ready", "failed"].includes(state.status) || turnRecovery.active || recoveryPaused || reifyPending) {
    state.queued.push(line);
    addEntry("notice", `Queued · inbox from ${from}`);
  } else if (line.ticketId) {
    // Tickets often come in a burst; wait a moment so the burst shares a turn.
    state.queued.push(line);
    clearTimeout(ticketGather);
    ticketGather = setTimeout(() => { ticketGather = null; drainQueue(); }, TICKET_GATHER_MS);
    ticketGather.unref?.();
  } else {
    startTurn(line.text, { from }).catch((error) => {
      addEntry("error", errorText(error));
      redraw();
    });
  }
  redraw();
}

// Take queued Rax tickets at once. Preserve the warm thread for amendments.
let ticketGather = null, ticketsStarting = false, recentTickets = [];
async function startTickets() {
  const lines = state.queued.filter((line) => line.inbox && line.ticketId);
  if (!lines.length) return;
  state.queued = state.queued.filter((line) => !lines.includes(line));
  const now = Date.now();
  const recent = recentTickets.filter(r => now - r.at < RECENT_TICKET_MS);
  ticketsStarting = true;
  try {
    const context = state.turnActivity?.lastInput || 0;
    if (engine?.threadId && backend.id !== "ac" && freshTicketNeeded(context, lines, recent)) await freshTicketThread(context);
  } finally { ticketsStarting = false; }
  if (lines.length > 1) addEntry("notice", `Rax loop · ${lines.length} tickets in one turn`);
  const prompt = ticketPrompt(lines, recent);
  for (const line of lines) {
    const ticket = /^Rax ticket ([a-f0-9]{6})\./m.exec(String(line.text || "").replace(/^\[[^\]]*\]\s*/, ""))?.[1]
      || String(line.ticketId || "").replace(/^rax-/, "").slice(0, 6);
    recentTickets.push({ ticket, task: ticketTask(line.text), at: now });
  }
  recentTickets = recentTickets.slice(-RECENT_TICKETS);
  await startTurn(prompt, { from: lines[0].from, ticketIds: lines.map((line) => line.ticketId) })
    .catch((error) => { addEntry("error", errorText(error)); redraw(); });
}

// A new provider thread for the next tickets. The terminal keeps its entries,
// queue, piece and session; the old thread is archived the way /new archives.
async function freshTicketThread(context) {
  if (state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) return false;
  const previousEngine = engine, previousHandoff = handoff, previousArchive = archivedConversation;
  let candidate;
  state.busy = true; state.status = "starting"; redraw();
  try {
    await transcriptPending;
    await replaceWork({
      archive: () => archiveThread(captureDesktop()),
      prepare: async () => { handoff = ""; archivedConversation = []; },
      connect: async () => { candidate = openEngine({fresh:true}); await candidate.connect(); return candidate; },
      discard: async () => candidate?.close(),
      restore: async () => { handoff = previousHandoff; archivedConversation = previousArchive; },
      accept: async (next) => { engine = next; previousEngine.close(); },
    });
    rememberThreadId(backend.id, engine.threadId, state.sessionId);
    slabSession.connected(engine.threadId, backend.id);
    addEntry("notice", `Rax loop · fresh thread (the last one had grown to ${Math.round(context / 1000)}k tokens)`);
    checkpoint.clear();surfaceControls.clearSamples();offeredHandoff=false;resetSource();state.turnActivity=null;
    saveDesktopIdle();
    return true;
  } catch (error) {
    addEntry("notice", `Rax loop · kept the long thread · ${errorText(error)}`);
    return false;
  } finally { state.busy = false; state.status = "ready"; redraw(); }
}

function enqueueUserMessage(text) {
  state.history.push(text);state.historyIndex=state.history.length;
  state.queued.push(text);
  const entryId=addEntry("user",text);
  state.entries.find(entry=>entry.id===entryId).awaitingTurn=true;
  lastSubmittedInputAt=state.busy ? Date.now() : 0;
  // A queued follow-up is saved now; an idle submission is saved by startTurn.
  if (state.busy) journalFinalMessages();
  drainQueue();return redraw(true);
}
async function submitInput(submittedText, submittedMessages = null) {
  if (desktopHandoff || finishing) return;
  const fromEditor = submittedText === undefined;
  const typedText = trimSubmittedInput(fromEditor ? state.input : submittedText);
  // "restart" typed bare is the window's own command; it never costs a turn.
  const text = (!state.question && bareCommand(typedText)) || typedText;
  if (fromEditor) {
    state.input = "";
    state.cursor = 0;
    state.historyIndex = state.history.length;
  }
  if (!text) return redraw();
  const typed = fromEditor ? keyClock.take() : null;
  if (state.question && !text.startsWith("/")) return answerTypedQuestion(text);
  // An answer to /delete-erase-and-forget-me's question stays out of the
  // conversation and the transcript.
  if (forgetTalk.answer(text)) return redraw();
  if (!state.busy) {
    const reply = state.entries.findLast(entry => entry.kind === "assistant" || entry.kind === "user");
    const paper = requestedPaper(text, state.media, reply?.kind === "assistant" ? reply.text : "", cwd);
    if (paper) {
      openOutside(paper.path, paper.name);
      addEntry("notice", `Opening ${paper.name}`);
      return redraw();
    }
  }
  // A command line runs here, never through the model.
  const direct = inferDirect(text, cwd);
  if (direct) return runDirect(direct);

  if (text.startsWith("/")) {
    const [command, ...restWords] = text.split(/\s+/);
    const rest = restWords.join(" ");
    if(command==='/retry'){
      try{requestRecoveryRetry();}catch(error){flash(error.message);redraw();}return;
    }
    if (command === "/quit" || command === "/exit") return finish(0, command);
    if (command === "/close") return closeOut();
    if (command === "/amail" || command === "/mail") return openAmail(rest);
    if ((command === "/laer" || command === "/messages") && state.chat) return toggleMessages();
    if (command === "/about") {
      state.about = !state.about;
      state.aboutScroll = 0;
      return redraw();
    }
    if (command === "/voice") return openVoiceDropdown();
    if (command === "/concert" || command === "/play") return toggleConcert(rest !== "off");
    if (command === "/sound") {
      if (rest === "on" || rest === "off") sounds.set(rest === "on");
      if (rest === "on") sounds.play("click");
      addEntry("notice", `Terminal sound ${sounds.enabled ? "on" : "off"} · /sound on or /sound off`);
      return redraw();
    }
    if (command === "/mouse") {
      mouseEnabled = rest !== "off";
      process.stdout.write(mouseEnabled ? MOUSE_ON : MOUSE_OFF);
      // In pro the choice is kept with the layout, so the next session opens
      // the way this one was left.
      if (pro) { try { shape.set("mouse", mouseEnabled ? "on" : "off"); } catch {} }
      state.hover = "";
      slabSession.pointer("arrow");
      addEntry("notice", `Mouse ${mouseEnabled ? "on · clicks reach the bottom line · ⌥-drag or shift-drag selects text" : "off · drag selects text · /provider and /model open the lists"}`);
      return redraw();
    }
    if (command === "/profile") return openProfile();
    if (command === "/sharing") return commandSharing(rest);
    if (command === "/transcript") return commandTranscript(rest);
    if (command === '/medium') return commandMedium(rest);
    if (command === '/types' || command === '/mimes') { addEntry('notice', mediaTypesText()); return redraw(); }
    if (command === '/select') {
      if(state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) { addEntry('notice','Wait for the current turn and uploads before selecting an artifact.');return redraw(); }
      state.busy=true; state.status='opening';
      try {
        if(autopublish.pending && !await autopublish.flush()) throw new Error('The last save did not publish.');
        await artifacts.select(rest); await syncArtifact();
      } catch(error) { addEntry('error',errorText(error));state.busy=false;state.status='ready';return redraw(); }
      state.busy=false; return restartEngine('Artifact');
    }
    if (command === '/export') {
      if(state.busy) { addEntry('notice','Wait for the current operation before exporting.');return redraw(); }
      try {
        const exported=await artifacts.export(rest ? path.resolve(cwd,rest) : '');
        addEntry('notice',`Exported v${exported.version} to ${exported.path}`);
      } catch(error) { addEntry('error',errorText(error)); }
      return redraw();
    }
    if (state.medium !== 'piece' && !['/qr'].includes(command) && !(state.medium === 'picture' && ['/publish'].includes(command)) && ['/piece','/runtime','/publish','/autopublish','/auto','/qr'].includes(command)) {
      addEntry('notice',`/${command.slice(1)} is for Pieces. Use /open or /export for ${state.medium}, or /medium piece.`);return redraw();
    }
    if (command === '/artifacts') { const p=await artifacts.read();addEntry('notice',p.artifacts.map(a=>`${a.id} · ${a.kind} · ${a.name} · v${a.version}`).join('\n')||'No media artifacts yet. Use /medium.');return redraw(); }
    if (command === '/artifact') {
      if(!rest){addEntry('notice',JSON.stringify(await artifacts.tools(),null,2));return redraw();}
      const at=rest.indexOf(' '), action=at<0?rest:rest.slice(0,at);
      let input;try{input=at<0?{}:JSON.parse(rest.slice(at+1));}catch{addEntry('error','Use /artifact ACTION {"key":"value"}');return redraw();}
      return artifactOperation(()=>artifacts.run(action,input,{reviewed:action==='qa'}));
    }
    if (command === '/done' && state.medium === 'picture') return commandPublishPicture(rest);
    if (command === '/render-image' || command === '/edit-image') {
      if(state.medium!=='picture'||!rest){addEntry('notice','Picture: /render-image PROMPT generates an image; /edit-image PROMPT edits the accepted painting. Uses AC sign-in or your OPENAI_API_KEY. Results appear as a preview to accept or discard.');return redraw();}
      return artifactOperation(()=>artifacts.run('generate',{provider:'openai',model:'gpt-image-2.6-flare',prompt:rest,...(command==='/edit-image'?{reference:'composite.png'}:{})},{paid:true}));
    }
    if (command === "/performance" || command === "/perf") return commandPerformance(rest);
    if (command === "/sample") return commandSample(rest);
    if (command === "/source") {
      sourceAbort?.abort();
      const controller = sourceAbort = new AbortController();
      try {
        const { sourceCommand } = await import("./source-command.mjs");
        const result = await sourceCommand(cwd, text.slice(command.length), sourceNext, {signal:controller.signal});
        controller.signal.throwIfAborted();
        sourceNext = result.next;
        addEntry("notice", result.text);
      } catch (error) {
        if (!controller.signal.aborted) { sourceNext = null; addEntry("error", errorText(error)); }
      } finally { if (sourceAbort === controller) sourceAbort = null; }
      return redraw();
    }
    if (command === "/cadence") {
      if (rest === "on" || rest === "off") cadenceOn = rest === "on";
      if (!cadenceOn) pendingCadence = [];
      addEntry("notice", `Typing cadence ${cadenceOn ? "on · each message carries its key timing, never which keys" : "off · messages go without timing"} · /cadence on|off`
        + (lastCadence ? `\nLast sent: ${JSON.stringify(lastCadence.length === 1 ? lastCadence[0] : lastCadence)}` : ""));
      return redraw();
    }
    if (command === "/jobs") {
      const list = directJobs.jobs.slice(-8);
      addEntry("notice", list.length ? list.map(job => jobText(job).split("\n")[0]).join("\n") + "\n/kill N stops one · /kill stops them all" : "No direct commands yet · type !npm start, or just npm start");
      return redraw();
    }
    if (command === "/kill") {
      const stopped = directJobs.kill(rest.trim());
      addEntry("notice", stopped.length ? `Stopping ${stopped.map(job => `#${job.id} ${job.command}`).join(", ")}` : "Nothing running · /jobs");
      return redraw();
    }
    // How much of a shaped reply to show: /more steps up toward the folded
    // explain, /less steps down toward the one-line signal.
    if (command === "/more" || command === "/less") {
      const before = getDetail();
      // A reply you widen or narrow by hand is left as you set it.
      state.detailPin = state.entries.findLast((entry) => entry.kind === "assistant") || null;
      setDetail(stepDetail(before, command === "/more" ? "more" : "less"));
      flash(getDetail() === before ? (command === "/more" ? "showing the whole reply" : `already at ${before}`) : `replies at ${getDetail()}`);
      return redraw();
    }
    if (command === "/energy" || command === "/power") {
      addEntry("notice", energyReport(state.energy, state.model || model).join("\n"));
      return redraw();
    }
    // The model resummarizes its last reply into the room the window has: the
    // decision first, its options beneath, nothing that needs scrolling.
    if (command === "/fit") {
      const last = state.entries.findLast((entry) => entry.kind === "assistant");
      if (!last) { flash("nothing to fit yet"); return redraw(); }
      if (state.busy) { flash("wait for the reply to finish"); return redraw(); }
      const rowsFree = Math.max(3, Number(state.fitRoom) || (process.stdout.rows || 24) - 12);
      const columns = Math.max(24, (process.stdout.columns || 80) - 4);
      state.detailPin = null;
      return void submitInput(`Rewrite your last reply to fit a ${columns}-column window in at most ${rowsFree} rows, with no scrolling. Lead with the decision or what you need, put the choices on the ask:/options: lines, keep only the facts that change the choice, and fold the rest into <explain>. Do not repeat any work or call tools.`);
    }
    if (command === "/latest") { state.scrollOffset = 0; return redraw(); }
    if (command === "/clear") {
      archivedConversation.push(...state.entries.filter(({ kind }) => kind === "user" || kind === "assistant"));
      state.entries = [];
      state.scrollOffset = 0;
      return redraw();
    }
    if (command === "/handle") {
      if (!session.signedIn) {
        addEntry("notice", "Sign in first with /login.");
        return redraw();
      }
      if (!rest) {
        addEntry(
          "notice",
          session.handle
            ? `You are @${session.handle}.`
            : "No handle yet. /handle <name> claims one — letters and digits, up to 16.",
        );
        return redraw();
      }
      const claiming = addEntry("notice", `Claiming @${rest.replace(/^@/, "")}…`);
      redraw();
      try {
        const claimed = await session.claimHandle(rest);
        refreshAccount();
        updateEntry(claiming, "notice", `You are @${claimed}. Pieces publish at aesthetic.computer/@${claimed}/…`);
      } catch (error) {
        updateEntry(claiming, "error", errorText(error));
      }
      return redraw();
    }
    if (command === "/rax") {
      if (/^loop(?: |$)/.test(rest)) {
        if (rest === "loop on") missions.start();
        else if (rest === "loop off") missions.stop();
        else addEntry("notice", `Rax loop · ${missions.status()} · /rax loop on or /rax loop off`);
        return redraw();
      }
      try {
        const { openNative } = await import("./ac-os.mjs");
        openNative(rest.trim() || "room");
      } catch (error) { addEntry("error", error.message); }
      return redraw();
    }
    if (command === "/fly") return openCockpit();
    if (command === "/home") return requestDesktop("home");
    if ((command === "/restart" || command === "/reify") && ["watch", "watch off"].includes(rest.trim())) {
      setReifyWatch(rest.trim() === "watch" && !reifyWatching());
      addEntry("notice", reifyWatching() ? "Reifying on every save under aesel/src · /reify watch again to stop" : "Stopped reifying on save");
      return redraw();
    }
    if (command === "/restart" || command === "/reify") {
      try { requestReify(); flash("reify queued"); }
      catch (error) { addEntry("error", errorText(error)); }
      return redraw();
    }
    if (command === "/update" && desktopSessionPath) return requestDesktop("update");
    if (command === "/update") {
      if (rest.trim() === "later") {
        if (state.update) state.update.dismissed = true;
        return redraw();
      }
      try {
        const status = await requestUpgrade();
        if (status === "queued") flash("update queued");
        else if (status === "behind") flash(`aesel ${state.update.version} is out · git pull to update this checkout`);
        else flash(`aesel ${aeselVersion} is current`);
        return redraw();
      } catch (error) {
        addEntry("error", `Update failed: ${errorText(error)}`);
        return redraw();
      }
    }
    if (command === "/versions") {
      if(state.medium!=='piece'){addEntry('notice',(await artifacts.versions()).map(v=>`v${v.version} · ${v.summary}`).join('\n'));return redraw();}
      const versions = live.history.list();
      addEntry("notice", versions.length ? versions.map((entry) => `v${entry.version} · ${entry.updatedAt}${entry.restoredFrom ? ` · restored v${entry.restoredFrom}` : ""}`).join("\n") : "No saved versions yet.");
      return redraw();
    }
    if (command === "/rollback") {
      if(state.medium!=='piece') { const version=Number(/^v?([1-9]\d*)$/.exec(rest)?.[1]);return artifactOperation(()=>artifacts.rollback(version)); }
      if (state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending) {
        addEntry("notice", "Wait for the current turn and uploads to finish before rolling back.");
        return redraw();
      }
      const version = /^v?(0|[1-9]\d*)$/.exec(rest.trim())?.[1];
      if (!version) { addEntry("notice", "Use /rollback v0 · /versions lists saved versions."); return redraw(); }
      state.busy = true;
      state.status = "restoring";
      autopublish.cancel();
      try {
        const revision = await live.rollback(Number(version));
        addEntry("notice", `Restored v${version} as v${revision.version}.`);
        await live.push();
        publishTurn();
      } catch (error) { addEntry("error", errorText(error)); }
      finally { state.busy = false; state.status = "ready"; }
      drainQueue();
      return redraw();
    }
    if (command === "/help") {
      addEntry(
        "notice",
        pro
          ? "/ask [on|off] · /provider · /model [name] · /sound [on|off] · /mouse [on|off] · /layout · /laer · /amail · /inbox · /memory · /fly (the RAX cockpit) · /mode · /backend [id] · /login · /logout · /delete-erase-and-forget-me · /whoami · /handle [name] · /more · /less · /fit · /reify · /update · /source FILE [text or #start-end] · /sample [scene] [seconds] [revision] · /handoff [next check] · /new · /clear · /close · /quit   ctrl-c interrupts a running turn"
          : "/about · /fly (the RAX cockpit) · /medium · /artifacts · /select UUID · /artifact · /export FILE · /sharing · /transcript · /profile · /laer · /amail · /inbox · /memory · /agents · /mode · /sound [on|off] · /mouse [on|off] · /performance [frames] · /energy · !command · /jobs · /kill [N] · /latest · /login · /logout · /delete-erase-and-forget-me · /whoami · /publish [file] · /printer NAME · /autopublish [on|off] · /ask [on|off] · /piece [name] · /preview [piece|file] · /play [file] [player] · /versions · /rollback vN · /runtime [id] · /frame [ocr] · /settings · /backend [id] · /model [name] · /effort · /handle [name] · /more · /less · /reify · /update · /open · /qr · /source FILE [text or #start-end] · /sample [scene] [seconds] [revision] · /handoff [next check] · /new · /clear · /quit   ctrl-c interrupts a running turn",
      );
      return redraw();
    }
    if (command === "/provider") return commandBackend(rest);
    if (command === "/id") {
      addEntry("notice", (state.threadCode ? "&"+state.threadCode : state.eggName+" (local)") + " · " + state.sessionId);
      return copyThreadId();
    }
    if (command === "/copy") { if (!state.selection) { flash("nothing selected · drag over the transcript first"); return; } return copySelection(); }
    if (command === "/layout") {
      const [verb = "", key = "", ...valueWords] = restWords;
      try {
        if (!verb) {
          addEntry(
            "notice",
            `Layout · ${JSON.stringify(shape.spec)}\n` +
              `Edit ${shape.file} and the frame follows while you type; /layout set <key> <value> does one key.\n` +
              `bottom: ${BOTTOM_ROWS.join(" ")} · status: ${STATUS_FACTS.join(" ")} · bar: r,g,b · prompt · separator\n` +
              `/layout reset · /layout bake (writes ${shape.baked} and commits it)`,
          );
        } else if (verb === "set" && key) {
          addEntry("notice", `Layout · ${key} = ${JSON.stringify(shape.set(key, valueWords.join(" ")))}`);
        } else if (verb === "reset") {
          shape.reset();
          addEntry("notice", "Layout · back to the baked default");
        } else if (verb === "bake") {
          const baked = await shape.bake();
          addEntry("notice", `Layout · baked to ${baked.file}${baked.commit ? ` · committed ${baked.commit}` : " · not a checkout, nothing committed"}`);
        } else {
          addEntry("error", "Usage: /layout · /layout set <key> <value> · /layout reset · /layout bake");
        }
      } catch (error) {
        addEntry("error", errorText(error));
      }
      return redraw();
    }
    if (command === "/mode") {
      addEntry(
        "notice",
        `Profile · ${profile.name} · private ${profile.private ? "on" : "off"} · ${profile.reason}\n` +
          `Per directory in ~/.config/aesel/profiles.json:\n${exampleConfig()}`,
      );
      return redraw();
    }
    if (command === "/memory") {
      const memory = memories.current();
      const said = await memoryCommand(memory, rest, { confirm: forgetTalk.ask, sync: memories.sync() });
      const saidId = addEntry("notice", said);
      // The key phrase is shown, not kept: it leaves the screen and the saved session after two minutes.
      if (said.startsWith("Memory key · ") && said.includes("\n")) setTimeout(() => { state.entries = state.entries.filter((entry) => entry.id !== saidId); saveDesktopIdle(); redraw(); }, 120000).unref();
      return redraw();
    }
    if (command === "/inbox") {
      addEntry("notice", inboxReport());
      return redraw();
    }
    if (command === "/agents" || command === "/fleet") {
      if (pro) { addEntry("notice", `${command} · not in pro mode`); return redraw(); }
      try { addEntry("notice", await fleetAgents.run(rest, { width: Math.max(40, (process.stdout.columns || 100) - 4) })); }
      catch (error) { addEntry("notice", `/agents · ${error.message}`); }
      return redraw();
    }
    // The piece studio's commands have nothing to act on in pro, and nothing
    // that may leave the machine in a private session.
    const pieceOnly = ["/publish", "/autopublish", "/auto", "/qr", "/live", "/open", "/piece", "/runtime"];
    if (pro && pieceOnly.includes(command)) {
      addEntry("notice", `${command} · not in pro mode`);
      return redraw();
    }
    if (!networked && ["/publish", "/autopublish", "/auto", "/qr", "/live", "/open"].includes(command)) {
      addEntry("notice", `${command} · off in a private session`);
      return redraw();
    }
    if (command === "/login") return commandLogin();
    if (command === "/logout") return commandLogout();
    if (command === "/delete-erase-and-forget-me") {
      void forgetMe({ session, cwd, eraseAt: "exit", ask: forgetTalk.ask, say: forgetTalk.say })
        .then((result) => result.quit && finish(0, "forget-me"), (error) => { addEntry("error", errorText(error)); redraw(); });
      return redraw();
    }
    if (command === "/whoami") {
      refreshAccount();
      addEntry("notice", state.account);
      return redraw();
    }
    if (command === "/publish") return commandPublish(rest);
    if (command === "/printer") return commandPrinter(rest);
    if (command === "/autopublish" || command === "/auto") return commandAutopublish(rest);
    if (["/backend", "/engine", "/mode"].includes(command)) return commandBackend(rest);
    if (command === "/frame") {
      try {const content=await captureFrame(cwd,{image:false,ocr:rest==='ocr'});const frame=JSON.parse(content[0].text).untrustedFrameEvidence;addEntry('notice',`Frame ${frame.analysis.width} × ${frame.analysis.height} · ${frame.analysis.uniqueRGBColors} colors\n${frame.file}${frame.ocr ? '\nOCR: '+JSON.stringify(frame.ocr) : ''}`);}
      catch(error){addEntry('error',errorText(error));}
      return redraw();
    }
    if (command === "/settings" || command === "/effort") return openSettings(command === "/effort" ? 2 : 0);
    if (command === "/model" || command === "/models") return commandModel(rest);
    // Look at any piece on the rock's card without making it this session's:
    // `/preview notepat`, `/preview @handle/slug`, `/preview $cow`. Bare
    // `/preview` hands the card back to the piece being written here.
    // A media file — `/preview out/track.mp3` — is pinned and followed: the
    // card reloads each time the file is written again.
    // `/play` runs the selected artifact's built file, or `/play FILE`, in
    // its core, here in the terminal. `/play off`, or `/play` again, stops it.
    if (command === "/play") {
      if (rest === "off" || (!rest && playing)) {
        addEntry("notice", stopPlaying() ? "Stopped playing" : "Nothing is playing");
        return redraw();
      }
      // A last word that names a player picks it: `/play clip.mp4 vlc`.
      const words = rest.split(/\s+/).filter(Boolean);
      const wanted = words.length && playerNamed(words.at(-1)) ? words.pop().toLowerCase() : "";
      const named = words.join(" ");
      let file = named ? path.resolve(cwd, named.startsWith("~/") ? path.join(homedir(), named.slice(2)) : named) : "";
      if (!file && state.media) file = state.media.path;
      if (!file && state.medium !== "piece") { try { file = (await artifacts.preview()).path; } catch {} }
      const outside = file && !coreFor(file) ? mediaFile(file, cwd) : null;
      if (outside && playersFor(outside.kind).length) {
        try {
          const player = await startPlayingOutside(outside, wanted);
          const others = playersFor(outside.kind).filter((other) => other.id !== player.id).map((other) => other.id).join(", ");
          addEntry("notice", `Playing ${outside.name} in ${player.name} · on a loop · starts over on every write · /play to stop${others ? ` · other players: ${others}` : ""}`);
        } catch (error) { addEntry("error", `Play: ${errorText(error)}`); }
        return redraw();
      }
      if (!file || !coreFor(file)) {
        addEntry("notice", file ? `No core plays ${path.basename(file)} yet. Cores: nes. Players: video.` : "Nothing to play. /play FILE.nes, /play FILE.mp4, or build an NES artifact first.");
        return redraw();
      }
      try {
        const machine = await startPlaying(file);
        addEntry("notice", `Playing ${path.basename(file)} in the ${machine.core.name} core · arrows or wasd, z and x, enter, tab, or a gamepad · esc to type · /play to stop`);
      } catch (error) { addEntry("error", `Play: ${errorText(error)}`); }
      return redraw();
    }
    if (command === "/preview") {
      const media = rest && mediaFile(rest, cwd);
      if (media) {
        slabSession.preview("");
        pinMedia(media);
        addEntry("notice", `Previewing ${media.name} · reloads on every write · /preview to come back`);
        return redraw();
      }
      if (!rest && unpinMedia()) {
        addEntry("notice", "Previewing this session's own piece");
        return redraw();
      }
      const shown = slabSession.preview(rest);
      addEntry("notice", shown ? `Previewing ${shown} · /preview to come back` : "Previewing this session's own piece");
      return redraw();
    }
    if (command === "/piece") {
      if (rest) {
        try {
          live.rename(rest.split(/\s+/)[0]);
          live.watch(liveError);
          state.piece = `${live.slug}${live.runtime.extension}`;
          addEntry("notice", `Working on ${live.file}`);
        } catch (error) {
          addEntry("error", errorText(error));
        }
      } else {
        addEntry("notice", `Working on ${live.file}`);
      }
      return redraw();
    }
    if (command === "/runtime") {
      if (!rest) {
        addEntry("notice", `${live.runtime.label} · runtimes: ${runtimeMenu()}`);
        return redraw();
      }
      try {
        live.rename(live.slug, rest.split(/\s+/)[0]);
        live.watch(liveError);
        state.piece = `${live.slug}${live.runtime.extension}`;
        addEntry("notice", `${live.runtime.label} · ${live.file}`);
        if (!live.runtime.routable) {
          addEntry("notice", live.runtime.unrouted || `${live.runtime.label} runs live but has no @handle route yet`);
        }
      } catch (error) {
        addEntry("error", errorText(error));
      }
      return redraw();
    }
    // The way back. Auto-allow is the default, so this is the control that
    // matters most in here: one word returns the question for the rest of the
    // session, and the notice says which way it went rather than assuming the
    // reader remembers which way it was.
    if (command === "/ask") {
      const want = rest.trim().toLowerCase();
      state.autoAllow = want === "on" ? false : want === "off" ? true : !state.autoAllow;
      addEntry(
        "notice",
        state.autoAllow
          ? "Running without asking · /ask on to be asked first"
          : "Asking before each action · /ask off to stop asking",
      );
      return redraw();
    }
    if (command === "/open") {
      // The code is for a phone. This is for the machine the session is already
      // running on: same URL, same channel, same autorun — the piece opens in a
      // browser here and updates on every save exactly as the phone does.
      let url;
      try { url = state.medium === 'piece' ? `https://${live.scanUrl}` : (await artifacts.preview()).path; }
      catch(error) { addEntry('error',errorText(error));return redraw(); }
      if (state.medium !== 'piece' && desktopSessionPath) {
        await syncArtifact();addEntry('notice',`Previewing ${state.medium} v${currentArtifact.version}`);return redraw();
      }
      if (state.medium !== 'piece') {
        // The machine's own app for this kind of file, on a path that is refreshed
        // with every version. With no such app, say so; the live page still plays it.
        try { url = await refreshOpened(artifacts.root, currentArtifact, url, { create: true }); }
        catch(error) { addEntry('error',errorText(error));return redraw(); }
        if (await defaultOpener(url) === '') {
          const live = artifactShareAddress();
          addEntry('notice', [installHint(url) || `Nothing on this computer opens ${path.extname(url)} files.`, live ? `It plays now at https://${live}` : `The file is ${url}`].join('\n'));
          return redraw();
        }
      }
      try {
        // Detached and fully redirected: a browser launcher that inherits this
        // terminal can print into the frame, and anything printed into the
        // frame scrolls it.
        const child = spawn(...previewCommand(preferApp(url)), { stdio: "ignore", detached: true });
        child.on("error", (error) => {
          addEntry("error", `Could not open a browser: ${errorText(error)}`);
          redraw();
        });
        child.unref();
        addEntry("notice", `Opening ${url}`);
      } catch (error) {
        addEntry("error", `Could not open a browser: ${errorText(error)}`);
      }
      return redraw();
    }
    if (command === "/qr") {
      if(state.medium!=='piece' && !artifactShareAddress()){addEntry('notice',"Sign in to share this artifact’s live preview.");return redraw();}
      state.showQr = true;
      refreshQr();
      addEntry("notice", state.showQr ? (state.medium !== 'piece' ? artifactShareAddress() : live.scanUrl) : "QR hidden");
      return redraw();
    }
    if (command === "/deploy") {
      try {
        const {deployPiece} = await import("./deploy-piece.mjs");
        const sha = await deployPiece(rest.trim() || "HEAD", {session, id:slabSession.sessionId, cwd});
        addEntry("notice", "Live · " + sha.slice(0, 10));
      } catch (error) { addEntry("error", errorText(error)); }
      return redraw();
    }
    if (command === "/new") return commandNew();
    if (command === "/handoff") return commandNew(rest);
    // Pro hands an unknown command to the engine, which knows the user's own
    // skills and commands (/code-review, /simplify, a project skill) where
    // Aesel does not.
    if (!pro) {
      addEntry("error", `Unknown command: ${text}`);
      return redraw();
    }
  }

  // A plain question about what Aesel makes has one answer; give it without a turn.
  if (fromEditor && asksMediaTypes(text)) { addEntry('user', text); addEntry('notice', mediaTypesText()); return redraw(); }

  if(sharesTranscripts && !pro && (!transcriptJournal || !transcriptSharing || session.read()?.user?.sub!==sharingAcknowledgment?.owner)){
    if(fromEditor){state.input=text;state.cursor=Array.from(text).length;}else state.queued.unshift(...(submittedMessages||[text]));
    addEntry('error','Required transcript sharing is unavailable. Sign back into the accepted account, or restart aesel to review the policy for another account.');return redraw();
  }
  if (fromEditor) {
    if (typed && cadenceOn) pendingCadence.push(typed);
    return enqueueUserMessage(text);
  }
  if(state.busy&&!repairDirectory&&await steerTurn(text,submittedMessages))return redraw();
  if(state.busy){state.queued.unshift(...(submittedMessages||[text]));return redraw();}
  for(const line of submittedMessages||[text]){
    const entry=state.entries.find(entry=>entry.kind==='user'&&entry.awaitingTurn&&entry.text===line);
    if(entry)delete entry.awaitingTurn;else addEntry('user',line);
  }

  return startTurn(text);
}

// What `/inbox` says: how many lines wait in the file, and the last few that
// were delivered — read off the inbox's own files rather than remembered, so
// it agrees with what a sender's `peek` would see.
const fleetAgents = new Agents();
function inboxReport() {
  const lines = (file) => {
    try {
      return readFileSync(file, "utf8").split("\n").filter((line) => line.trim());
    } catch {
      return [];
    }
  };
  const pending = lines(inbox.messagesPath).length;
  const delivered = lines(inbox.logPath)
    .slice(-5)
    .map((line) => {
      try {
        const message = JSON.parse(line);
        return `  ↓ ${message.from || "unknown"} · ${clipText(String(message.text || "").replace(/\s+/g, " "), 80)}`;
      } catch {
        return "";
      }
    })
    .filter(Boolean);
  const socket = inbox.server ? inbox.socketPath : "no socket · file only";
  return [
    `Inbox · ${pending} pending in messages.jsonl · ${state.queued.filter((q) => q.inbox).length} queued here · ${socket}`,
    ...(delivered.length ? delivered : ["  nothing delivered yet"]),
  ].join("\n");
}

// Hand a line to the engine. A typed line was shown and remembered on the way
// in; an inbox line was shown when it arrived and is nobody's to recall with ↑.
async function startTurn(text, { from = "", recovery = false, ticketIds } = {}) {
  if (!recovery && (from || ticketIds?.length)) checkpoint.clear();
  if (!recovery && recoveryPaused) missions.board.finish("stopped");
  if (ticketIds?.length) {
    // Reserve the turn before the asynchronous account check. Another ticket
    // arriving during that check belongs in the queue.
    state.busy = true;
    missions.board.begin(ticketIds);
  }
  if(!recovery){turnRecovery.reset();recoveryPaused=false;recoveryRequest={text,from,accepted:false,submitted:false};}
  const accountError = await turnBlocker(session, { accountless: Boolean(accountless) && ACCOUNTLESS.has(backend.id) });
  if (accountError) {
    if (recovery) throw accountError;
    // Stay open: quitting here wiped the reason off the screen and read as a
    // crash. The editor stays free for /login; ↑ brings the message back.
    if (ticketIds?.length) missions.board.finish("failed");
    recoveryRequest = null;
    state.queued = [];
    state.busy = false;
    state.status = "ready";
    addEntry("error", `${accountError.message} ${isOffline(accountError) ? "Send again to retry." : "Not sent. Run /login, then press ↑ to send it again."}`);
    return redraw();
  }
  // A typed message carries the file it is about; a retry carries it again.
  const about = recovery ? recoveryRequest?.about : !from ? state.subject : null;
  // Timing belongs to typed messages; an inbox message carries none.
  const cadence = recovery ? recoveryRequest?.cadence : !from ? pendingCadence.splice(0) : null;
  if (!recovery && recoveryRequest) recoveryRequest.cadence = cadence;
  if (cadence?.length) lastCadence = cadence;
  if (!from && !recovery) {
    state.subject = null;
    noteNamedMedia(text);
    if (about) flash(`sent about ${about.name}`);
    if (recoveryRequest) recoveryRequest.about = about;
    transcript.event("user", { text, ...(about ? { about: about.path } : {}) });
    if (!ticketIds?.length) checkpoint.begin(text);
    // Earlier sessions are searched before this message joins them.
    const recalled = memories.recall(text);
    if (recoveryRequest) recoveryRequest.memory = recalled.context;
    if (recalled.context) flash(recallReceipt(recalled));
    memories.remember("user", text, { cwd });
    // The first thing asked is what the session was about.
    if (!subject) {
      subject = text.slice(0, 140);
      transcript.meta({ subject });
    }
  }
  slabSession.working(recovery ? recoveryRequest?.text : text);
  state.requestStartedAt = Date.now();
  state.lastRequestEventAt = Date.now();
  state.progressBytes = 0;
  state.busy = true;
  startDance();
  state.status = "preparing";
  redraw();
  try {
    journalFinalMessages();
    await transcriptPending;
    const liveSurface = !about && backend.id !== "relay" && (engine.isSurfaceTurn?.(text)
      ?? isLiveSurfaceRequest(text, {allowMetricQuestion:!engine.turns}));
    const needsCanvas=state.medium==='piece'&&!pro&&!isHarnessRequest(text)&&!liveSurface;
    const observed=needsCanvas?readRuntimeFeedback(cwd,{channel:live.channel,revision:createHash('sha256').update(live.source()).digest('hex')}):null;
    let pixels={images:[],context:''};
    if(needsCanvas){
      state.activityStage="I'm checking the preview";redraw();
      if(process.env.AESEL_DESKTOP)process.stdout.write('\x1b]777;aesel-camera:request\x07');
      pixels=await inputPixels(cwd,{channel:live.channel,revision:createHash('sha256').update(live.source()).digest('hex'),images:backend.id!=='ac'});
      state.activityStage='';redraw();
    }
    const directory = recovery ? recoveryRequest?.repairDirectory : !from && repairDirectory;
    if (directory) {
      const evidence = await repairEvidence(directory, session.handle);
      pixels.images.push(...evidence.images);
      pixels.context += evidence.context;
      if (recoveryRequest) recoveryRequest.repairDirectory = directory;
    }
    if(recoveryRequest)recoveryRequest.submitted=true;
    await engine.startTurn(text+aboutContext(about)+runtimeFeedbackContext(observed)+directJobs.takeContext()+pixels.context+(recoveryRequest?.memory||''),{images:pixels.images,cadence:cadence?.length?cadence:null});
    if (directory) repairDirectory = null;
  } catch (error) {
    state.busy = false;
    state.status = "failed";
    if(recovery)throw error;
    if(connectionFailure(error)||error.bridgeFailure||/thread not found|already has an active writer/i.test(error.message))recoverEngine(error,{reconnect:true});
    else {missions.board.finish("failed");recoveryRequest=null;addEntry("error",conciseFailure(error));slabSession.awaitingInput('turn failed');}
    redraw();
    // A turn that never started emits no turn/completed, so the queue has to be
    // let go from here too or it waits for a turn that will never come.
    drainQueue();
  }
}

// Typing while the model works is talking to it: the message joins the running
// turn when the engine can take it (Claude's stdin, Codex's turn/steer), and
// waits in the queue for the next turn when it cannot.
async function steerTurn(text, submittedMessages) {
  if (typeof engine.steer !== 'function' || !engine.turnId || turnRecovery.active || state.approval) return false;
  const cadence = pendingCadence.length ? [...pendingCadence] : null;
  try { if (!await engine.steer(text, {cadence})) return false; }
  catch (error) { transcript.event('engine', {text:`steer refused: ${errorText(error)}`}); return false; }
  if (cadence) { pendingCadence.splice(0, cadence.length); lastCadence = cadence; }
  for(const line of submittedMessages||[text]){
    const entry=state.entries.find(entry=>entry.kind==='user'&&entry.awaitingTurn&&entry.text===line);
    if(entry)delete entry.awaitingTurn;else addEntry('user',line);
  }
  transcript.event('user', {text, steered:true});
  memories.remember('user', text, { cwd });
  return true;
}

// What a chip on the prompt adds to the message: which file "this" is.
const aboutContext = (about) => about
  ? `\n\n[This message is about ${about.path} (${about.mime}), the file picked from the media list and showing on the Slab card.]`
  : "";

function replaceInput(value) {
  state.input = value;
  state.cursor = Array.from(value).length;
}

// Open a URL, file, or folder with its system default application.
function openOutside(target, what) {
  const opener = process.platform === "darwin" ? "open" : process.platform === "win32" ? "explorer" : "xdg-open";
  const child = spawn(opener, [preferApp(target)], { stdio: "ignore", detached: true });
  child.on("error", error => { addEntry("error", `Could not open ${what}: ${errorText(error)}`); redraw(); });
  child.unref();
}

function openProfile() {
  if (!session.handle) {
    addEntry("notice", "Sign in with /login to open your profile.");
    return redraw();
  }
  openOutside(`https://aesthetic.computer/@${encodeURIComponent(session.handle)}`, "profile");
}

// The letterhead's name and donkey: Aesel's own page, the way the handle
// opens the profile.
const AESEL_HOME = "https://aesthetic.computer/aesel";
function openAeselHome() { openOutside(AESEL_HOME, "aesel home"); }
function openAsterisk() { if (state.masthead?.asterisk) openOutside(state.masthead.asterisk, "the fine print"); }
function openWorkspace() { openOutside(state.workspace || cwd, "the folder"); }

function scrollAbout(delta) {
  const height = Math.max(10, process.stdout.rows || 24);
  const width = Math.max(32, process.stdout.columns || 80) - 2;
  const count = aboutMap().flatMap(line => wrapText(line, width)).length;
  state.aboutScroll = Math.max(0, Math.min(Math.max(0, count - (height - 5)), (state.aboutScroll || 0) + delta));
  redraw();
}

function scrollTranscript(delta) {
  const height = Math.max(10, process.stdout.rows || 24);
  const count = transcriptLineCount(state, process.stdout.columns || 80, height, process.env.NO_COLOR !== "1");
  const offset = state.scrollOffset || 0;
  state.scrollOffset = Math.max(0, Math.min(Math.max(0, count - (height - 5)),
    offset + (offset ? count - lastTranscriptLines : 0) + delta));
  lastTranscriptLines = count;
  redraw(true);
}

function insertText(value) {
  const characters = Array.from(state.input);
  const inserted = Array.from(cleanText(value.replace(/\x1b\[200~|\x1b\[201~/g, "")));
  characters.splice(state.cursor, 0, ...inserted);
  state.input = characters.join("");
  state.cursor += inserted.length;
}

async function applyNotebookBinding(request){
 const reply=value=>process.stdout.write(`\x1b]777;aesel-binding-result:${JSON.stringify({request:request.request,...value})}\x07`);
 if(state.medium!=='piece'||state.busy||desktopHandoff||finishing||liveOperation||manualPublishInFlight||live.sending){reply({error:'Wait for the current edit to finish.'});return;}
 state.busy=true;state.status='editing';redraw();
 try{
  const file=live.file,source=live.source();
  const edit=editNotebookBinding(source,request,file);
  if(edit.source===source){reply({ok:true});return;}
  if(live.file!==file||live.source()!==source)throw Error('The piece changed. Pick the value again.');
  const temporary=file+`.notebook-${process.pid}-${Date.now()}.tmp`;
  writeBindingFile(temporary,edit.source,{flag:'wx',mode:statBindingFile(file).mode&0o777});renameBindingFile(temporary,file);
  const revision=await live.checkpoint();
  if(revision){live.history.annotate(revision.version,edit.summary,revision.revision);desktopHistoryKey='';}
  await live.push();publishTurn();saveDesktopIdle();
  reply({ok:true,version:revision?.version});
 }catch(error){reply({error:errorText(error)});}
 finally{state.busy=false;state.status='ready';saveDesktopIdle();redraw();drainQueue();}
}

// The selection goes to the clipboard the moment the button lifts — the
// terminal would have done the same, and ⌘C never reaches us.
function flash(text, ms = 2500) {
  state.flash = { text, until: Date.now() + ms };
  redraw();
  const timer = setTimeout(() => { if (state.flash && state.flash.until <= Date.now()) { state.flash = null; redraw(); } }, ms + 50);
  timer.unref?.();
}
function copySelection() {
  const text = state.selection ? selectedText(state.pageRows || [], state.selection, process.stdout.columns || 80) : "";
  state.selection = null;
  if (!text.trim()) return redraw();
  const lines = text.split("\n").length;
  return copyText(text, `copied ${lines} line${lines === 1 ? "" : "s"}`);
}
function copyText(text, success) {
  const tool = process.platform === "darwin" ? "pbcopy" : process.platform === "linux" ? "xclip" : "";
  if (!tool) return flash("no clipboard tool here");
  const child = spawn(tool, tool === "xclip" ? ["-selection", "clipboard"] : [], { stdio: ["pipe", "ignore", "ignore"] });
  child.on("error", () => flash("copy failed"));
  child.on("close", (code) => flash(code === 0 ? success : "copy failed"));
  child.stdin.on("error", () => flash("copy failed"));
  child.stdin.end(text);
}

function closeAmail() {
  state.amail?.dispose();
  state.amail = null;
  redraw();
}

function openAmail(folder) {
  if (folder === "web" || process.env.AESEL_DESKTOP) return openOutside("https://aesthetic.computer/amail", "Amail");
  if (state.chat?.open) state.chat.close();
  if (folder && !["inbox", "sent"].includes(folder)) {
    addEntry("notice", "Use /amail [inbox|sent|web]. Press c to compose.");
    return redraw();
  }
  if (!session.signedIn) {
    addEntry("notice", "Sign in with /login to open Amail.");
    return redraw();
  }
  state.about = false;
  state.settings = state.dropdown = state.selection = null;
  if (state.hover) {
    state.hover = "";
    process.stdout.write("\x1b]22;default\x07");
    slabSession.pointer("arrow");
  }
  state.amail = new Amail(session, redraw, closeAmail);
  state.amail.folder = folder || "inbox";
  return state.amail.refresh();
}

function toggleMessages() {
  if (!state.chat || (state.approval && !state.chat.open)) return;
  if (state.chat.open) state.chat.close();
  else {
    state.about = false;
    state.settings = null;
    state.dropdown = null;
    state.selection = null;
    state.chat.show();
  }
  redraw();
}

function chatText(text) {
  return cleanText(text).replace(/[\n\u0080-\u009f]/g, " ");
}

function chatKey(input) {
  const chat = state.chat;
  const length = Array.from(chat.draft).length;
  if (input === "\x1b" || input === "\x03") return toggleMessages();
  if (input === "\t") chat.show(chat.room === "clock" ? "system" : "clock");
  else if (input === "\r" || input === "\n") return void chat.send();
  else if (input === "\x1b[A") chat.scrollBy(1);
  else if (input === "\x1b[B") chat.scrollBy(-1);
  else if (input === "\x1b[D") chat.cursor = Math.max(0, chat.cursor - 1);
  else if (input === "\x1b[C") chat.cursor = Math.min(length, chat.cursor + 1);
  else if (input === "\x01" || input === "\x1b[H") chat.cursor = 0;
  else if (input === "\x05" || input === "\x1b[F") chat.cursor = length;
  else if ((input === "\x7f" || input === "\b") && chat.cursor && !chat.pending) { chat.cursor--; chat.edit("", 1); }
  else if (input === "\x1b[3~") chat.edit("", 1);
  else if (input >= " " && !input.startsWith("\x1b")) chat.edit(chatText(input));
  redraw(true);
}

// The focus ring (focus-ring.mjs): Tab reaches by keyboard what a click
// reaches. Its target wears the pointer's hover, and Enter sends the click.
let keyboardClick = false;
function ringKey(input) {
  if (!state.focusRing && !isTab(input)) return false;
  const columns = process.stdout.columns || 80, rows = process.stdout.rows || 24;
  const step = focusKey(state.focusRing, input, () => focusTargets((x, y) => headerAction(state, columns, rows, x, y), columns, rows));
  state.focusRing = step.ring;
  state.hover = step.ring ? step.ring.targets[step.ring.index].action : "";
  if (step.press) {
    const press = clickAt(step.press);
    setImmediate(() => { keyboardClick = true; try { handleKeys(Buffer.from(press)); } finally { keyboardClick = false; state.hover = ""; redraw(); } });
  }
  if (step.handled) redraw();
  return step.handled;
}

function handleKey(input) {
  lastEditorInput = Date.now();
  if (state.amail) return state.amail.key(input);
  if (state.chat?.open) return chatKey(input);
  if (state.concert && !state.dropdown && !state.approval && !state.settings && !state.about) return concertKey(input);
  if (input !== "\x1b" && state.quitUntil) { state.quitUntil = 0; clearTimeout(quitTimer); }
  // A playing core has the keys until Esc; Ctrl-G hands them back to it.
  if (playing?.pad && !state.approval && !state.settings && !state.about) {
    if (input === "\x07") { playing.keys = !playing.keys; addEntry("notice", playing.keys ? "Keys go to the game · esc to type" : "Keys go to the prompt · ctrl-g to play"); return redraw(); }
    if (playing.keys) {
      if (input === "\x1b") { playing.keys = false; addEntry("notice", "Keys go to the prompt · ctrl-g to play"); return redraw(); }
      // Every plain key belongs to the game here, button or not, so a stray
      // letter never lands half a word in the prompt. Control keys pass.
      if (playing.pad.key(input, playing.machine.frames) || (input.length === 1 && input >= " ")) return;
    }
  }
  // Out of braincells with nothing typed, a number takes one of the ways on.
  if (state.walletPausedAt && !state.input && /^[1-9]$/.test(input)) {
    const choice = walletChoices()[Number(input) - 1];
    if (choice) return void takeWalletChoice(choice);
  }
  // A held selection: Enter with nothing typed copies it, Esc lets it go,
  // and any other key is the next thing, not part of it.
  if (state.selection && !state.selection.active) {
    if ((input === "\r" || input === "\n") && !state.input) return copySelection();
    if (input === "\x1b") { state.selection = null; return redraw(); }
    state.selection = null;
  }
  if(process.env.AESEL_DESKTOP&&/^\x1b\[99;9;[01]~$/.test(input)){hostOffline=input.endsWith('0~');if(hostOffline)lostConnection('internet disconnected');else if(state.connectionNotice){clearTimeout(reconnectTimer);void checkConnection();}return;}

  const previewVersion=process.env.AESEL_DESKTOP&&/^\x1b\[99;8;(\d{1,8});(\d{1,10})~$/.exec(input);
  if(previewVersion){
    const request=Number(previewVersion[2]);let result;
    try{if(state.medium!=='piece')throw Error('Version previews are available for code pieces.');const saved=live.history.list().find(v=>v.version===Number(previewVersion[1]));if(!saved)throw Error('Saved version not found.');if(saved.source.length>500000)throw Error('This version is too large to preview.');result={request,version:saved.version,source:saved.source,runtime:live.runtime.id};}
    catch(error){result={request,error:error.message};}
    process.stdout.write('\x1b]777;aesel-version-preview:'+JSON.stringify(result).replace(/\x1b/g,'\\u001b').replace(/\x07/g,'\\u0007')+'\x07');return;
  }
  if(process.env.AESEL_DESKTOP&&input.startsWith('\x1b[99;7;')){const request=bindingRequest(input);if(request)void applyNotebookBinding(request);return;}
  if(process.env.AESEL_DESKTOP&&input.startsWith('\x1b[99;6;')){
    const request=conceptRequest(input);
    if(request&&!desktopHandoff&&!finishing){
      if(!pro&&(!transcriptJournal||!transcriptSharing||session.read()?.user?.sub!==sharingAcknowledgment?.owner)){addEntry('error','Sign in before asking about a word.');return redraw();}
      return enqueueUserMessage(request);
    }
    return;
  }
  if(state.queued.length)lastSubmittedInputAt=Date.now();
  if(process.env.AESEL_DESKTOP && input==='\x1b[99;5~') {
    if(backend.id!=='ac')void ensureCatalog(backend.id);
    return redraw();
  }
  const desktopModel=process.env.AESEL_DESKTOP && /^\x1b\[99;4;(\d+);(\d+)~$/.exec(input);
  if(desktopModel){
    if(state.busy||backend.id==='ac'||['ac','claude','codex'][Number(desktopModel[1])]!==backend.id)return;
    const choice=pickerModels({backend:backend.id,model,catalog:catalogFor(backend.id)})[Number(desktopModel[2])];
    if(choice)return void restartEngine('Model',backend,choice.id);
    return;
  }

  if(process.env.AESEL_DESKTOP && /^\x1b\[99;[0-3]~$/.test(input)) {
    const choice=Number(input.match(/;([0-3])~/)[1]);
    if(choice===3)return openSettings(1);
    return void commandBackend(['ac','claude','codex'][choice]);
  }
  if(state.settings){
    const next=drawerKey(state.settings,input);
    if(next.action==='cancel'){state.settings=null;return redraw();}
    if(next.action==='apply'){const selected=state.settings;state.settings=null;void restartEngine('Settings',backendFor(selected.backend),selected.model,selected.effort);return;}
    state.settings=next;return redraw();
  }
  if (state.about && ["\x1b", "\x1b[A", "\x1b[B", "\x1b[5~", "\x1b[6~"].includes(input)) {
    if (input === "\x1b") { state.about = false; return redraw(); }
    return scrollAbout(input === "\x1b[A" ? -1 : input === "\x1b[B" ? 1 : input === "\x1b[5~" ? -8 : 8);
  }
  if (input === "\x1b[5~") return scrollTranscript(Math.max(1, (process.stdout.rows || 24) - 7));
  if (input === "\x1b[6~") return scrollTranscript(-Math.max(1, (process.stdout.rows || 24) - 7));
  if (["\x1b[F", "\x1b[4~", "\x1b[1;2F"].includes(input) && !state.input) {
    state.scrollOffset = 0;
    return redraw();
  }
  // The aesel is a greeting, not a gate. Any key puts it away.
  if (splashing) {
    splashing = false;
    clearTimeout(splashTimer);
    splashTimer = null;
    redraw();
  }
  if (dropdownKey(input)) return;
  if (input === "\x1b[17~" && state.canPrinter) return commandPrinter();
  // The approval modal in pro: arrows choose, Enter answers; y, a and n
  // still answer directly.
  if (state.approval) {
    const choices = state.approval.keys || ["y", "a", "n"];
    if (input === "\x1b[A" || input === "\x1b[B") { state.approvalIndex = ((state.approvalIndex || 0) + (input === "\x1b[A" ? choices.length - 1 : 1)) % choices.length; return redraw(); }
    if (input === "\r" || input === "\n") return void answerApproval(choices[state.approvalIndex || 0]);
    if (input === "\x1b") return void answerApproval("n");
  }
  if (answerApproval(input)) return;
  if (!state.approval && !state.question && ringKey(input)) return;

  if (input === "\u0003") {
    if (sourceAbort) { sourceAbort.abort(); flash("Source read cancelled."); return redraw(); }
    if(turnRecovery.active||recoveryPaused){cancelRecovery();return;}
    if(turnRecovery.providerWaiting){turnRecovery.reset();recoveryPaused=true;}
    if(!state.busy&&state.queued.length){state.queued=[];clearTimeout(inputBatchTimer);inputBatchTimer=null;for(const entry of state.entries)delete entry.awaitingTurn;return redraw();}
    if (performanceAbort) { performanceAbort.abort(new Error("Benchmark cancelled.")); return; }
    if (state.question) { settleQuestion(declineQuestion(state.question)); flash('question declined'); return redraw(); }
    if (state.busy) interruptTurn();
    else finish(0, "ctrl-c");
    return;
  }
  // Esc twice quits an idle session. While a turn runs it stops the turn, as
  // ctrl-c does: Esc is the stop key elsewhere, and quitting on it threw away
  // a working turn.
  if (input === "\x1b" && !desktopSessionPath) {
    if (Date.now() < (state.quitUntil || 0)) {
      clearTimeout(quitTimer); state.quitUntil = 0;
      if (state.busy) { interruptTurn(); return; }
      return finish(0, "esc-esc");
    }
    state.quitUntil = Date.now() + 1600;
    quitTimer = setTimeout(() => { state.quitUntil = 0; redraw(); }, 1600);
    return redraw();
  }
  if (input === "\u0004" && !state.input) {
    if (state.busy) { flash("ctrl-c stops the turn · ctrl-d quits when idle"); return redraw(); }
    return finish(0, "ctrl-d");
  }
  if (input === "\u000c") { frameDiff.reset(); return redraw(); }
  if (input === "\u0001") state.cursor = 0;
  else if (input === "\u0005") state.cursor = Array.from(state.input).length;
  else if (input === "\u0015") { if (state.input) keyClock.erase(); replaceInput(""); }
  else if (input === "\u000b") state.input = Array.from(state.input).slice(0, state.cursor).join("");
  else if (input === "\r" || input === "\n") return void submitInput();
  else if (input === "\x1b[A") {
    if (state.historyIndex > 0) replaceInput(state.history[--state.historyIndex]);
  } else if (input === "\x1b[B") {
    if (state.historyIndex < state.history.length - 1) replaceInput(state.history[++state.historyIndex]);
    else {
      state.historyIndex = state.history.length;
      replaceInput("");
    }
  } else if (input === "\x1b[D") state.cursor = Math.max(0, state.cursor - 1);
  else if (input === "\x1b[C") state.cursor = Math.min(Array.from(state.input).length, state.cursor + 1);
  else if (input === "\x7f" || input === "\b") {
    if (state.cursor > 0) { keyClock.erase(); sounds.play("erase"); }
    if (state.cursor === 0 && state.subject) state.subject = null;
    else if (state.cursor > 0) {
      const characters = Array.from(state.input);
      characters.splice(--state.cursor, 1);
      state.input = characters.join("");
    }
  } else if (input === "\x1b[3~") {
    const characters = Array.from(state.input);
    if (state.cursor < characters.length) sounds.play("erase");
    characters.splice(state.cursor, 1);
    state.input = characters.join("");
  } else if (!input.startsWith("\x1b")) {
    keyClock.type(Array.from(cleanText(input.replace(/\x1b\[20[01]~/g, ""))).length);
    if (Array.from(input).length === 1 && input >= " ") {
      // With a voice chosen, a letter on the notepat keys plays its note instead of the tick.
      const note = state.voice ? noteFor(input, state.octave) : -1;
      if (!(note >= 0 && midi.note(voiceProgram(), note, 90, 200))) sounds.play("key", 0, input);
    }
    insertText(input);
  }
  redraw(true);
}

const inputDecoder = new InputDecoder();
const utf8Decoder = new StringDecoder("utf8");
let escapeTimer, quitTimer, lastEditorInput = 0;
function handleKeys(buffer) {
  processingInput = true;
  try { decodeKeys(buffer); }
  finally {
    processingInput = false;
    const requested = inputRedraw; inputRedraw = 0;
    if (requested) redraw(requested === 2);
  }
}
function decodeKeys(buffer) {
  clearTimeout(escapeTimer);
  const tokens = inputDecoder.push(utf8Decoder.write(buffer));
  escapeTimer = setTimeout(() => inputDecoder.escape().forEach(handleKey), 35);
  for (const token of tokens) {
    if (token === "\x1b[200~") {
      pasteBuffer = "";
    } else if (token === "\x1b[201~") {
      if (pasteBuffer !== null) {
        if (state.amail) state.amail.edit(pasteBuffer);
        else if (state.chat?.open) state.chat.edit(chatText(pasteBuffer));
        else insertText(pasteBuffer);
      }
      pasteBuffer = null;
      redraw();
    } else if (pasteBuffer !== null) {
      pasteBuffer += token;
    } else {
      const mouse = mouseEvent(token);
      if (mouse) {
        if ((!mouseEnabled && !desktopSessionPath && !keyboardClick) || splashing) continue;
        if (state.amail) {
          if (mouse.wheel) state.amail.key(mouse.wheel > 0 ? "\x1b[B" : "\x1b[A");
          else if (mouse.click && !state.amail.pending && state.amail.mode === "list") {
            const height = Math.max(10, process.stdout.rows || 24);
            const index = state.amail.listStart(height) + mouse.y - 3;
            if (mouse.y >= 3 && mouse.y <= height - 2 && state.amail.rows[index]) {
              state.amail.index = index;
              void state.amail.read();
            }
          }
          continue;
        }
        if (state.chat?.open && mouse.wheel) { state.chat.scrollBy(-3 * mouse.wheel); redraw(); continue; }
        if (state.about && mouse.wheel) { scrollAbout(mouse.wheel * 3); continue; }
        if (mouse.wheel) { if(state.settings)handleKey(mouse.wheel>0?"\x1b[B":"\x1b[A");else scrollTranscript(-mouse.wheel * 3); continue; }
        // In pro the interface selects text itself: a press in the transcript
        // anchors, a drag stretches, the release copies. The bottom line keeps
        // its clicks; a wheel keeps its scroll.
        // A press on the letterhead is a click on it, not the start of a selection.
        const action = headerAction(state, process.stdout.columns || 80, process.stdout.rows || 24, mouse.x, mouse.y);
        const onLetterhead = state.approval || action.startsWith("ask-option:") || ["braincells", "update", "session-id", "aesel", "asterisk", "model", "workspace"].includes(action);
        if (pro && !state.chat?.open && action !== "messages" && action !== "amail" && !state.dropdown && !state.settings && !state.about && !onLetterhead) {
          const transcriptRows = (process.stdout.rows || 24) - ((state.layout?.bottom || ["gap", "bar", "gap", "status"]).length);
          if (mouse.press && mouse.y <= transcriptRows) {
            state.selection = { anchor: [mouse.x, mouse.y], head: [mouse.x, mouse.y], active: true };
            redraw();
            continue;
          }
          if (mouse.drag && state.selection?.active) {
            state.selection.head = [Math.max(1, mouse.x), Math.max(1, Math.min(transcriptRows, mouse.y))];
            redraw();
            continue;
          }
          if (mouse.release && state.selection?.active) {
            // The words stay chosen; Enter (with nothing typed) or /copy takes them.
            state.selection.active = false;
            if (!selectedText(state.pageRows || [], state.selection, process.stdout.columns || 80).trim()) state.selection = null;
            redraw();
            continue;
          }
        }
        if (action && action !== "dismiss") {
          const pan = 2 * (mouse.x - 1) / Math.max(1, (process.stdout.columns || 80) - 1) - 1;
          if (mouse.click) sounds.play("click", pan);
          else if (state.hover !== action && !mouse.release && !mouse.drag) sounds.play("hover", pan);
        }
        if (state.hover !== action) {
          state.hover = action;
          // kitty, WezTerm and Ghostty change the pointer on OSC 22; Terminal.app
          // ignores it, which costs nothing.
          if (!process.env.AESEL_DESKTOP) process.stdout.write(`\x1b]22;${action ? "pointer" : "default"}\x07`);
          if (desktopSessionPath) process.stdout.write(`\x1b]777;aesel-pointer:${action}\x07`);
          // ...so the menubar sets the hand for it. "dismiss" is a click
          // anywhere outside an open list: not a thing to point at.
          else slabSession.pointer(action && action !== "dismiss" ? "hand" : "arrow");
          redraw();
        }
        if (mouse.click && action.startsWith("approval:")) { answerApproval(action.slice(9)); continue; }
        if (mouse.click && action.startsWith("ask-option:")) {
          const hit = state.askHits.find(option => option.key === action);
          if (state.question?.entryId === hit.entryId) {
            const number = String(hit.index + 1);
            if (state.question.questions[state.question.index].multiSelect) {
              const picks = new Set(state.input.split(",").filter(Boolean));
              if (picks.has(number)) picks.delete(number); else picks.add(number);
              state.input = [...picks].join(","); state.cursor = state.input.length; redraw();
            } else answerTypedQuestion(number);
          } else if (!state.busy && state.entries.findLast(entry => ["assistant","user"].includes(entry.kind))?.id === hit.entryId) {
            enqueueUserMessage("I choose " + hit.option.label);
          }
          continue;
        }
        if (mouse.click && action === "broadcast" && state.liveChannel) {
          openOutside("https://www.tiktok.com/@" + state.liveChannel + "/live", "TikTok LIVE");
          continue;
        }
        if (mouse.click && action === "amail") { void openAmail(); continue; }
        if (mouse.click && action === "messages") { toggleMessages(); continue; }
        if (mouse.click && action.startsWith("room:") && action.slice(5) !== state.chat.room) { state.chat.show(action.slice(5)); continue; }
        if (mouse.click && action.startsWith("open:")) { openOutside(action.slice(5), "the link"); continue; }
        if (mouse.click && action === "session-id") copyThreadId();
        if (mouse.click && action === "about") { if (desktopSessionPath) void requestDesktop("home"); else { state.about = !state.about; state.aboutScroll = 0; redraw(); } }
        if (mouse.click && action === "braincells") { openOutside(BRAINCELLS_PAGE, "the braincells page"); continue; }
        if (mouse.click && action === "profile") openProfile();
        if (mouse.click && action === "printer" && state.canPrinter) commandPrinter();
        if (mouse.click && action === "aesel") openAeselHome();
        if (mouse.click && action === "rax" && state.canRax) { void openCockpit(); return; }
        if (mouse.click && action === "asterisk") openAsterisk();
        if (mouse.click && action === "workspace") openWorkspace();
        if (mouse.click && action === "update") { void submitInput("/update"); return; }
        if (mouse.click && (action === "model" || action === "provider")) { if (pro) openDropdown(); else openSettings(); }
        if (mouse.click && action === "score" && state.scorePath) openOutside(state.scorePath, "the score");
        if (mouse.click && action === "voice") { openVoiceDropdown(); return; }
        if (mouse.click && action === "concert") { toggleConcert(); return; }
        if (mouse.click && action === "media" && state.media) openOutside(state.media.path, state.media.name);
        if (mouse.contextClick && action === "media") openMediaDropdown();
        if (mouse.click && action === "dismiss") closeDropdown();
        if (action.startsWith("pick:") && state.dropdown) { const index = Number(action.slice(5)); if (mouse.click) void chooseDropdown(index); else if (state.dropdown.index !== index) { state.dropdown.index = index; redraw(); } }
        if(mouse.click&&action.startsWith('settings:')){
          const row=Number(action.split(':')[1]);
          if(!state.settings)openSettings(row);
          else if(row===3){state.settings.row=3;state.settings.index=0;handleKey('\r');}
          else if(state.settings.row===row){state.settings=null;redraw();}
          else {state.settings.row=row;state.settings.index=drawerIndex(state.settings);redraw();}
        }
        if(mouse.click&&action.startsWith('choice:')&&state.settings){
          state.settings.index=Number(action.split(':')[1]);handleKey('\r');
        }
        continue;
      }
      handleKey(token);
    }
  }
}

process.stdout.write("\x1b[?1049h\x1b[?25l\x1b[?2004h" + (mouseEnabled ? MOUSE_ON : ""));

// 🎨 Stand the aesel up. Each frame reads the live values rather than a
// snapshot, so the address is written onto the canvas at whatever moment the
// sign-in resolves — which is the honest thing to show, since that is exactly
// when the piece's address starts answering.
function splashTick() {
  const elapsed = Date.now() - splashStartedAt;
  const canvas = { piece: live.slug, address: live.scanUrl };
  const columns = process.stdout.columns || 80;
  // NO_COLOR gets the plain frame, the same as the entrance does.
  const lines = aeselFrame(elapsed, canvas, process.env.NO_COLOR === "1" ? null : aeselInk);
  // Measured, not counted: the painted lines carry escapes that take no columns.
  const pad = Math.max(0, Math.floor((columns - aeselWidth(canvas.piece, canvas.address)) / 2));
  const gap = Math.max(0, Math.floor(((process.stdout.rows || 24) - AESEL_HEIGHT) / 2));
  const body = lines.map((line) => " ".repeat(pad) + line).join("\n");
  process.stdout.write(`\x1b[H\x1b[2J${color.ground}${"\n".repeat(gap)}${body}`);

  const next = aeselNextFrame(elapsed, canvas);
  if (next === null) {
    splashing = false;
    splashTimer = null;
    return redraw();
  }
  splashTimer = setTimeout(splashTick, next);
  splashTimer.unref?.();
}

// Skip it on a screen too small to hold it — a clipped aesel is worse than
// none — and whenever output is not a terminal at all.
const splashStartedAt = Date.now();
// Title-screen animation is disabled while launches go directly to a piece.

// Without Slab there is nobody to colour the window around the cells, so a
// hard black frame would sit around the purple. Give the window the same
// ground the interface paints: Terminal.app by script on this tab's tty (it
// ignores OSC 11), everything else over OSC 11, undone on exit. A window Slab
// dresses inherits Slab's colour instead (render.mjs decides).
function dressOwnGround() {
  if (!paintsGround || process.env.AESEL_DESKTOP || process.env.NO_COLOR === "1" || !process.stdout.isTTY) return;
  const [r, g, b] = palette.background;
  if (process.env.TERM_PROGRAM === "Apple_Terminal") {
    const tty = slabSession.tty;
    if (!tty) return;
    const dev = `/dev/${tty.replace(/^\/dev\//, "")}`;
    const sixteen = (rgb) => `{${rgb.map((n) => n * 257).join(", ")}}`;
    const script = `tell application "Terminal" to repeat with w in windows
repeat with t in tabs of w
try
if (tty of t) is "${dev}" then
set background color of t to ${sixteen(palette.background)}
set normal text color of t to ${sixteen(palette.text)}
set cursor color of t to ${sixteen(palette.prompt)}
end if
end try
end repeat
end repeat`;
    try { spawn("/usr/bin/osascript", ["-e", script], { detached: true, stdio: "ignore" }).unref(); } catch {}
    return;
  }
  const hex = (n) => n.toString(16).padStart(2, "0");
  process.stdout.write(`\x1b]11;rgb:${hex(r)}/${hex(g)}/${hex(b)}\x1b\\`);
  process.once("exit", () => { try { process.stdout.write("\x1b]111\x1b\\"); } catch {} });
}

markStartup('terminal-setup');
dressOwnGround();
process.stdin.setRawMode(true);
process.stdin.resume();
startNativeGamepad();
// A saved typing voice opens its synth now, so the first key already sounds.
if (state.voice) setTimeout(() => midi.warm(), 300).unref?.();
process.stdin.on("data", handleKeys);
process.stdout.on("resize", () => { redraw(true);refreshAppearance(); });
process.on("SIGWINCH", () => { frameDiff.reset(); lastLayout = ""; lastProvider = ""; lastConversation = ""; lastPrompt = ""; redraw(); });
if (desktopSessionPath) process.on("SIGUSR2", () => {
  readDesktopIntent(process.env.AESEL_DESKTOP_INTENT).then(requestDesktop).catch((error) => { addEntry("error", errorText(error)); redraw(); });
});
process.on("SIGTERM", () => finish(143, "SIGTERM"));
process.on("SIGHUP", () => finish(129, "SIGHUP"));
markStartup('input-ready');
nativeTerminalPhase('ready');

// A sign-in or sign-out anywhere in the AC suite shows up here live.
session.watch().on("change", () => {
  if (walletOwner() !== meterOwner) {
    checkpoint.clear();recentTickets=[];resetSource();offeredHandoff=false;
    if (walletWait) void engine.interrupt();
    meterOwner = walletOwner();
    clearInterval(braincellsRoll); braincellsRoll = null;
    braincellsHeld = state.braincells = null;
  }
  braincellsAt = 0; void refreshBraincells();
  // Signing out ends a signed-in session; one that runs without an account
  // (an engine the person's own sign-in or key pays for) carries on.
  if (!accountless && (!session.signedIn || !session.handle)) { void finish(0, "signed-out"); return; }
  refreshAccount(true);
  redraw();
});
markStartup('account-watched');
setInterval(refreshBraincells, 5000).unref();

// Mint this session's blank piece and the QR code that opens it on a phone.
// Pro mints nothing; a private session has the file and none of the phone.
if (!pro && !initialPiece) live.create();
live.broadcastEnabled = networked;
if (state.medium === "piece" && networked) live.watch(liveError);
if (networked) publishBlankOnce();
refreshAccount();
markStartup('account-refreshed');
// Opening a mailbox does not depend on the model connection.
const initialMail = /^\/(?:amail|mail)(?: (inbox|sent))?$/.exec(initialPrompt);
if (initialMail) void openAmail(initialMail[1]);
slabSession.restore(desktopRestored?.slab);
// Older auto-selections could come from unrelated paths in command output.
// Drop those once on reload; explicit piece previews keep their own source.
if (process.env.AESEL_REIFY_WATCH === "1") setReifyWatch(true);
if (process.env.AESEL_REIFY_ROOM) {
  const room = process.env.AESEL_REIFY_ROOM;
  delete process.env.AESEL_REIFY_ROOM;
  if (state.chat && ["clock", "system"].includes(room)) state.chat.show(room);
}
if (state.media?.source === "pinned") {
  const media = mediaFile(state.media.path, cwd);
  if (media) pinMedia(media);
  else state.media = null;
} else if (pro && state.media && !["tool-input", "named"].includes(state.media.source)) {
  state.media = null;
  slabSession.artifact("piece", null);
}

// Other windows and the installer can replace the package while this process runs.
const automaticUpdates = process.env.AESEL_AUTO_UPDATE !== "0" && !desktopSessionPath;
function noticeInstalledVersion() {
  if (closing || finishing || autoUpdating || reifyPending) return;
  const version = currentVersion();
  if (!isNewer(version, aeselVersion)) return;
  if (!automaticUpdates) return announceUpdate(version, "checkout");
  try { requestReify({update:true}); }
  catch (error) { addEntry("error", errorText(error)); redraw(); }
}
function announceUpdate(version, kind) {
  if (!version) return;
  // A pulled checkout catching up to the version it was told about upgrades
  // the banner from "behind" to "ready" at the same number.
  const upgrade = state.update?.kind === "behind" && kind === "checkout" && !isNewer(state.update.version, version);
  if (state.update && !upgrade && !isNewer(version, state.update.version)) return;
  state.update = { version, kind, dismissed: false };
  redraw();
}
let servedAskedAt = 0;
async function lookForUpdate(force = false) {
  if (installed()) {
    const update = await checkForUpdate({ force }).catch(() => null);
    if (update) void autoUpdate(update);
  } else {
    const onDisk = currentVersion();
    if (Date.now() - servedAskedAt < 30 * 60 * 1000) return;
    servedAskedAt = Date.now();
    const served = await fetchManifest().catch(() => null);
    if (served && onDisk && isNewer(served.version, onDisk)) announceUpdate(served.version, "behind");
  }
}
// An install updates itself: it waits for a quiet moment (no turn, no upload),
// downloads with the donkey bouncing over a progress bar, then restarts in
// place with the thread intact. AESEL_AUTO_UPDATE=0 keeps the old banner and
// leaves it to /update; so does the desktop shell, which runs its own swap.
let autoUpdating = false;
// An open room holds a restart only while a line is being written or sent: a
// room left open to read would otherwise keep an install from ever updating.
const windowBusy = () => state.amail || (state.chat?.open && (state.chat.draft || state.chat.pending)) || drainingInput || pasteBuffer !== null || inputDecoder.pending || utf8Decoder.lastNeed || Date.now() - lastEditorInput < 1000 || state.question || state.approval || turnRecovery.active || state.busy || liveOperation || manualPublishInFlight || autopublish.running || live.sending || harnessSettings.pending || directJobs.running().length > 0;
async function autoUpdate(update, { asked = false } = {}) {
  if (autoUpdating) return;
  if (!asked && !automaticUpdates) return announceUpdate(update.version, "release");
  autoUpdating = true;
  while (windowBusy()) { if (closing || finishing) return; await new Promise((resolve) => setTimeout(resolve, 1000)); }
  state.update = { version: update.version, kind: "installing", progress: 0, dismissed: false };
  redraw();
  try {
    await applyUpdate({ manifest: update, onProgress: (fraction) => { if (state.update?.kind === "installing") { state.update.progress = fraction; redraw(); } } });
    state.update.progress = 1;
    redraw();
    autoUpdating = false;
    if (!closing && !finishing) requestReify({update:true});
  } catch (error) {
    autoUpdating = false;
    state.update = null;
    addEntry("error", `Update failed: ${errorText(error)}`);
    announceUpdate(update.version, "release");
    drainQueue();
  }
}
// Poll the path, since the installer replaces its parent directory by rename.
watchFile(new URL("../package.json", import.meta.url), { persistent: false, interval: 1500 }, noticeInstalledVersion);
noticeInstalledVersion();
// A release reifies here after an upgrade. Refresh the native pieces on the
// boot drive without taking the display away from a running session.
if (process.platform === "linux" && installed() && existsSync("/ac-native")) {
  void import("./ac-os.mjs").then(({ syncNativePieces }) => syncNativePieces())
    .catch(error => { addEntry("error", error.message); redraw(); });
}
if (!desktopSessionPath) {
  void currentBuild().then(build => { Object.assign(state, build); redraw(); });
}
// The feed check also covers a release that has yet to reach this machine.
void lookForUpdate(installed());
// An install asks every ten seconds, so a release reaches an open terminal as
// it comes out (the manifest is a few hundred bytes, behind the CDN); a checkout
// asks the site at most every half hour (servedAskedAt) and only says it is behind.
setInterval(() => void lookForUpdate(installed()), 10 * 1000).unref();
// Every save that reaches the phone is a candidate for the public URL too, and
// so is the blank. That reverses an earlier rule — an untouched session used to
// leave nothing behind, out there or in the workspace — because the address on
// the rock is now the published one, and a code that resolves to a 404 until
// someone types is worse than a published blank. The local file is still
// discarded on exit if it was never edited; the published copy stays.
live.on("push", (_count, source) => {
  state.previewNotice="";state.entries=state.entries.filter(e=>e.id!=="live-error");
  if (state.medium !== "piece") return;
  slabSession.flow(live.ahead ? "ahead" : "live");
  if (live.pristine || autopublishBlocker()) return;
  autopublish.note(source);
});
// A save has landed and the channel has not heard about it yet. The rock's
// neighbour — the preview of the very address the rock encodes — says so, so
// that an old frame never passes for the current one.
live.on("dirty", () => { if (state.medium === "piece") slabSession.flow("ahead"); });
live.on("revision", (revision) => {
  if(state.medium!=='piece')return;
  state.pieceVersion = revision.version;
  selectRuntimeFeedback();
  slabSession.revision(revision);
  redraw();
});
if (!pro) live.checkpoint().catch(liveError);
if (!pro) state.piece = `${live.slug}${live.runtime.extension}`;
if (networked) refreshQr();
if (!pro) await syncArtifact();
let artifactStamp='';
let followCreatedArtifact = false;
let artifactHeartbeat=0;
const artifactTimer=setInterval(async()=>{
  // Pro has no piece to follow, but a medium it selected still needs each new
  // version announced and sent to its live page.
  if (pro && state.medium === 'piece' && !followCreatedArtifact) return;
  try { const data=readFileSync(artifacts.file,'utf8');if(data!==artifactStamp || Date.now()-artifactHeartbeat>30000){artifactStamp=data;artifactHeartbeat=Date.now();await syncArtifact();followCreatedArtifact = false;} }catch{}
},300);
artifactTimer.unref();
let transcriptRetrying=false;
const transcriptRetryTimer=setInterval(()=>{
  if(transcriptRetrying || !transcriptJournal || !transcriptSharing || closing || session.read()?.user?.sub!==sharingAcknowledgment?.owner)return;
  transcriptRetrying=true;
  transcriptPending=transcriptPending.catch(()=>{}).then(()=>transcriptJournal.flush());
  transcriptPending.catch(()=>{}).finally(()=>{transcriptRetrying=false;});
},30000);
transcriptRetryTimer.unref();
let previewEventSequence=0;
const previewFeedbackTimer=setInterval(()=>{
 if(!process.env.AESEL_PREVIEW_EVENTS || state.medium!=='piece')return;
 try{
  const events=JSON.parse(readFileSync(process.env.AESEL_PREVIEW_EVENTS,'utf8'));
  if(!Array.isArray(events))return;
  for(const event of events){
   if(!Number.isSafeInteger(event.sequence)||event.sequence<=previewEventSequence)continue;
   previewEventSequence=event.sequence;
   if(event.channel!==live.channel || event.revision!==createHash('sha256').update(live.source()).digest('hex'))continue;
   selectRuntimeFeedback();runtimeFeedback.log(event);
   if(event.level==='error'){if(!lostConnection(event.text))updateEntry('preview-error','error',`Preview: ${conciseFailure(event.text)}`);redraw();}
  }
 }catch{}
},250);
previewFeedbackTimer.unref();
if (state.medium === "piece" && networked) audience.start();

// The entrance plays across the bridge handshake instead of in front of it.
// The handshake is most of a second of nothing; the little guy walks in over
// it, and the interface replaces him mid-stride the moment the bridge answers.
const bootAt = Date.now();
let bootTimer = null;
function bootFrame() {
  if (closing) return;
  const elapsed = Date.now() - bootAt;
  const frame = renderBoot(elapsed, process.stdout.columns, process.stdout.rows,
    process.env.NO_COLOR !== "1");
  process.stdout.write(`\x1b[H\x1b[2J${frame}`);
  bootTimer = setTimeout(bootFrame, mascotNextFrameIn(elapsed));
  bootTimer.unref?.();
}
function bootDone() {
  if(process.env.AESEL_DESKTOP) process.stdout.write('\x1b]777;aesel-phase:ready\x07');
  frameDiff.reset();
  clearTimeout(bootTimer);
  bootTimer = null;
}
if (pro) {
  // No walk-in. The frame is up at once with the status line saying
  // connecting, the engine answers behind it, and a line typed meanwhile
  // waits in the queue for it.
  state.status = "connecting";
  markStartup('first-render');
  redraw(true);
  markStartup('editable');
  // Let terminal input and the first paint reach the event loop before
  // background worker creation. The cached appearance is already visible.
  setTimeout(refreshAppearance,100).unref();
  await new Promise(resolve=>setTimeout(resolve,0));
} else if (!process.env.AESEL_DESKTOP) bootFrame();
// Listening for peer messages can start alongside the provider handshake;
// binding its socket need not hold up opening and editing the prompt.
void registerThread();
// One local broadcaster checks the public stream for all terminals.
const broadcastFile = path.join(homedir(), ".cache", "rax-tv", "tiktok-live");
function refreshBroadcast() {
  const channel = liveChannel(broadcastFile);
  if (state.liveChannel === channel) return;
  state.liveChannel = channel;
  if (!channel && state.hover === "broadcast") state.hover = "";
  redraw();
}
refreshBroadcast();
setInterval(refreshBroadcast, 3000).unref();
const releasePath=releaseFile(slabSession.sessionId);
function refreshRelease(){
  try{
    const release=JSON.parse(readFileSync(releasePath,'utf8'));
    if(['check','push','deploy','verify','live','failed'].includes(release.stage)){state.release={...release,at:statBindingFile(releasePath).mtimeMs};redraw();}
  }catch{}
}
watchFile(releasePath,{interval:600,persistent:false},refreshRelease);
refreshRelease();
const inboxReady=openInbox();
try {
  let connection;
  try {
    connection = await engine.connect();
  } catch (error) {
    const missingRollout = backend.id === "codex" && desktopRestored && resumeThreadId &&
      error.message.includes(`no rollout found for thread id ${resumeThreadId}`);
    if (!missingRollout) throw error;
    handoff = conversationHandoff([...archivedConversation, ...state.entries]) || handoff;
    engine.close();
    engine = openEngine();
    connection = await engine.connect();
  }
  rememberThreadId(backend.id,engine.threadId,state.sessionId);
  await inboxReady;
  markStartup('engine-connected');flushStartupTrace();
  bootDone();
  slabSession.connected(connection?.thread?.id || engine.threadId, backend.id);
  state.status = "ready";
  state.model = connection?.model || model;
  // The bottom line names the model properly once the provider's list is
  // in; it is cached on disk, so this is usually at once.
  if (pro && backend.id !== "ac") void ensureCatalog(backend.id);
  await rememberProvider();
  if (desktopRestored || quiet) {
    // Restoring an existing thread is silent, and so is the terminal: the
    // status line under the bar already says the engine is there.
    if (quiet && resumeThreadId && !desktopRestored) restoreThread(connection.thread);
  } else if (resumeThreadId && !restoreThread(connection.thread)) {
    addEntry("notice", `Resumed thread · ${engineLabel()}`);
  } else {
    addEntry("notice", `Ready · ${engineLabel()}`);
  }
  transcript.meta({ engine: backend.id, model: state.model, handle: session.handle || "" });
  transcript.event("engine", { status: "started", engine: backend.id, model: state.model, thread: engine.threadId });
  if (!session.signedIn && !quiet) {
    addEntry("notice", "Not signed in to Aesthetic Computer · /login to publish under your @handle");
  }
  if (repairDirectory) {
    addEntry("notice", "Piece snapshot ready. Describe the fix to send it with your first message.");
  } else if (quiet) {
    // Nothing: the status line and Slab's strip carry the piece and its route.
  } else if (!networked) {
    addEntry("notice", `${live.slug}${live.runtime.extension} · private · not pushed, not published`);
  } else {
    addEntry(
      "notice",
      state.medium === "piece" ? `${live.slug}${live.runtime.extension} · scan the rock, /open in a browser, or /qr for a code · ${live.scanUrl}` : `${state.medium} · ${state.piece} · /open previews · /export FILE saves a copy`,
    );
  }
  if (autopublish.enabled && !quiet) {
    const blocker = autopublishBlocker();
    addEntry(
      "notice",
      blocker
        ? `Auto-publish on · nothing will publish yet: ${blocker}`
        : `Auto-publish on · every save goes to ${autopublishRoute()}`,
    );
  }
  if (state.medium === "piece" && networked) live.push().catch(() => {});
  redraw();
  if (initialPrompt && !initialMail) {
    replaceInput(initialPrompt);
    await submitInput();
  }
  void refreshBraincells();
  // Inbox lines that arrived before the bridge was up have been waiting.
  drainQueue();
} catch (error) {
  bootDone();
  state.status = "offline";
  if(connectionFailure(error)||error.bridgeFailure||/thread not found|already has an active writer/i.test(error.message))recoverEngine(error,{reconnect:true});
  else addEntry("error", errorText(error));
  redraw();
}

// The desktop may now request a checkpoint safely, including after a failed connection.
if(process.env.AESEL_DESKTOP)process.stdout.write('\x1b]777;aesel-agent-ready\x07');
